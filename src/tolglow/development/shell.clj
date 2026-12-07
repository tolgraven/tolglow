(ns tolglow.development.shell
  "Interactive Studio terminal sessions: the operator's own login shell in an
  owned workspace repository, optionally attached to a tmux session, window or
  pane. When Tolglow itself runs from a container image, the same shell is that
  container's shell; no further container is started.

  Construction is inert. The browser selects a workspace, repository and an
  optional validated tmux target, never an executable, path or environment.
  Studio operators can already evaluate Clojure in this JVM through the REPL
  route, so a shell for that operator adds no authority; listener exposure
  follows the Studio :auth/:trusted-lan? rules. PTYs, output and cleanup are owned."
  (:require [tolglow.development.observation :as observation]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [tolglow.development.workspace :as workspace])
  (:import [java.nio.file Files Paths LinkOption]
           [java.nio.charset StandardCharsets]
           [java.io BufferedReader InputStreamReader OutputStreamWriter]
           [java.util Base64 UUID]
           [java.util.concurrent TimeUnit ArrayBlockingQueue]))

(defn- fail! [code message] (throw (ex-info message {:terminal/error code})))

(defn- bounded-int? [x lo hi] (and (integer? x) (<= lo x hi)))

(defn- encode [bytes] (.encodeToString (Base64/getEncoder) ^bytes bytes))

(defn- decode [value]
  (when-not (and (string? value) (<= (count value) 87384)) (fail! :invalid-input "Input must be bounded base64 bytes"))
  (try (let [bytes (.decode (Base64/getDecoder) ^String value)]
         (when (> (alength bytes) 65536) (fail! :input-limit "Terminal input exceeds 64 KiB")) bytes)
       (catch IllegalArgumentException _ (fail! :invalid-input "Invalid base64 terminal bytes"))))

(defn- executable-file? [path]
  (and (string? path) (str/starts-with? path "/") (not (re-find #"[\x00-\x1f]" path))
       (let [f (io/file path)] (and (.isFile f) (.canExecute f)))))

(defn container-environment
  "Whether this JVM runs inside a container image. Docker writes /.dockerenv and
  Podman /run/.containerenv; either makes the login shell the container's shell."
  ([] (container-environment #(.exists (io/file %))))
  ([exists?] (if (some exists? ["/.dockerenv" "/run/.containerenv"]) :container :host)))

(defn- run-lookup [argv]
  (try (let [result (workspace/run-trusted-process! {:argv argv :cwd "/" :timeout-ms 2000 :max-output-bytes 4096})]
         (when (= 0 (:exit-code result)) (:output result)))
       (catch Exception _ nil)))

(defn login-shell
  "The user's login shell as the account database records it, so `chsh` takes
  effect: Directory Services on macOS, the passwd database elsewhere, then
  $SHELL, then /bin/sh. Only an absolute executable path is accepted.
  `lookup` takes an argv and returns its standard output or nil."
  ([] (login-shell {}))
  ([{:keys [user os-name env lookup]
     :or {user (System/getProperty "user.name") os-name (System/getProperty "os.name")
          env (System/getenv) lookup run-lookup}}]
   (let [safe-user? (and (string? user) (re-matches #"[A-Za-z0-9_.][A-Za-z0-9_.@-]{0,63}" user))
         recorded (when safe-user?
                    (if (str/starts-with? (str os-name) "Mac")
                      (some->> (lookup ["/usr/bin/dscl" "." "-read" (str "/Users/" user) "UserShell"])
                               (re-find #"UserShell:\s*(\S+)") second)
                      (some-> (lookup ["getent" "passwd" user]) str/trim (str/split #":" -1) (get 6))))
         [path source] (some (fn [[path source]] (when (executable-file? path) [path source]))
                             [[recorded :account] [(get env "SHELL") :environment] ["/bin/sh" :fallback]])]
     (when-not path (fail! :shell-unavailable "No executable login shell was found"))
     {:path path :source source :name (.getName (io/file ^String path))})))

(def ^:private tmux-name #"[A-Za-z0-9_.-]{1,64}")

(defn launch-selection
  "Validate a browser launch selection: {:kind :shell} or
  {:kind :tmux :session s :window w :pane p}; window and pane are optional."
  [selection]
  (let [{:keys [kind session window pane]} (or selection {:kind :shell})
        kind (keyword kind)
        named? #(or (nil? %) (and (string? %) (re-matches tmux-name %)))]
    (case kind
      :shell {:kind :shell}
      :tmux (if (and (string? session) (re-matches tmux-name session) (named? window) (named? pane))
              (cond-> {:kind :tmux :session session} window (assoc :window window) pane (assoc :pane pane))
              (fail! :invalid-launch "tmux session, window and pane names must match [A-Za-z0-9_.-]{1,64}"))
      (fail! :invalid-launch "Terminal launch must be :shell or :tmux"))))

(defn- quoted-path [path]
  (when (re-find #"['\\\x00-\x1f]" path) (fail! :resource-unavailable "Packaged script path cannot be quoted safely"))
  (str "'" path "'"))

(defn bridge-argv
  "The bridge request for a resolved shell, launch and cwd. argv[0] carries the
  login(1) dash so zsh, bash, fish and dash all read their login profile; tmux
  runs through that login shell so it resolves on the login PATH."
  [{:keys [path name]} launch cwd tmux-script extra-env]
  {:executable path
   :argv (if (= :tmux (:kind launch))
           [(str "-" name) "-c" (str "exec /bin/sh " (quoted-path tmux-script))]
           [(str "-" name)])
   :cwd cwd
   :unset ["TMUX" "TMUX_PANE"]
   :env (merge extra-env
               {"TERM" "xterm-256color" "COLORTERM" "truecolor" "TERM_PROGRAM" "tolglow"
                "TOLGLOW_TERMINAL_CWD" cwd}
               (when (= :tmux (:kind launch))
                 (cond-> {"TOLGLOW_TMUX_SESSION" (:session launch)}
                   (:window launch) (assoc "TOLGLOW_TMUX_WINDOW" (:window launch))
                   (:pane launch) (assoc "TOLGLOW_TMUX_PANE" (:pane launch)))))})

(defn create-manager
  "Construct an inert service. resolve-workspace takes a workspace ID and returns
  workspace/runtime-paths data. shell, python and environment are trusted host
  options, never HTTP fields; environment adds variables to every session."
  [{:keys [resolve-workspace shell python max-sessions output-bytes environment]
    :or {python "/usr/bin/python3" max-sessions 4 output-bytes 1048576 environment {}}}]
  (when-not (and (ifn? resolve-workspace) (string? python) (bounded-int? max-sessions 1 8)
                 (bounded-int? output-bytes 4096 8388608) (map? environment)
                 (every? #(and (string? (key %)) (string? (val %))) environment)
                 (or (nil? shell) (executable-file? shell)))
    (fail! :invalid-options "Shell service needs a trusted resolver and bounded configuration"))
  {:resolve-workspace resolve-workspace :shell shell :python python :environment environment
   :max-sessions max-sessions :output-bytes output-bytes :lock (Object.)
   :environment-kind (container-environment)
   :state (atom {:closed? false :sessions {} :resources {}})})

(defn- resource-file! [manager resource]
  (locking (:lock manager)
    (when (:closed? @(:state manager)) (fail! :closed "Shell manager is closed"))
    (or (get-in @(:state manager) [:resources resource])
        (if-let [url (io/resource (str "tolglow/terminal/" resource))]
          (if (= "file" (.getProtocol url))
            (str (io/file url))
            (let [suffix (subs resource (str/last-index-of resource "."))
                  path (Files/createTempFile "tolglow-terminal-" suffix (make-array java.nio.file.attribute.FileAttribute 0))]
              (try
                (with-open [input (io/input-stream url) output (io/output-stream (.toFile path))]
                  (io/copy input output))
                (swap! (:state manager) assoc-in [:resources resource] (str path))
                (str path)
                (catch Throwable error (Files/deleteIfExists path) (throw error)))))
          (fail! :resource-unavailable (str "Packaged terminal resource " resource " is unavailable"))))))

(defn- python-executable [manager]
  (if (executable-file? (:python manager)) (:python manager)
      (or (some #(when (executable-file? %) %) ["/usr/bin/python3" "/opt/homebrew/bin/python3" "/usr/local/bin/python3"])
          (fail! :bridge-unavailable "Python 3 is required for the terminal PTY transport"))))

(defn- shell-of [manager]
  (if-let [path (:shell manager)]
    {:path path :source :configured :name (.getName (io/file ^String path))}
    (login-shell)))

(defn availability
  "Bounded, process-free probe of what open! would run."
  [manager]
  (try (let [shell (shell-of manager)]
         {:available? true :kind :login-shell :environment (:environment-kind manager)
          :shell (:path shell) :shell-source (:source shell)
          :tmux? (boolean (some #(executable-file? (str % "/tmux"))
                                (concat (str/split (or (System/getenv "PATH") "") #":")
                                        ["/opt/homebrew/bin" "/usr/local/bin" "/usr/bin"])))})
       (catch Exception error
         {:available? false :kind :login-shell :environment (:environment-kind manager)
          :code (or (:terminal/error (ex-data error)) :shell-unavailable) :message (.getMessage error)})))

(defn- repository-cwd [manager workspace-id repo]
  (when (:closed? @(:state manager)) (fail! :closed "Shell manager is closed"))
  (when-not (and (string? workspace-id) (re-matches #"[a-zA-Z0-9][a-zA-Z0-9_-]{0,63}" workspace-id))
    (fail! :invalid-workspace "Invalid workspace identity"))
  (let [data ((:resolve-workspace manager) workspace-id)
        repos (:repositories data)
        repo (or repo (first (sort (keys repos))))
        path (or (get-in repos [repo :path]) (fail! :unknown-repository "Unknown paired repository"))
        p (Paths/get ^String path (make-array String 0))]
    (when-not (and (= workspace-id (:workspace-id data)) (.isAbsolute p)
                   (= p (.toRealPath p (make-array LinkOption 0))) (Files/isDirectory p (make-array LinkOption 0)))
      (fail! :invalid-directory "Terminal directory must be an owned canonical repository worktree"))
    [repo path]))

(defn- public-session [session]
  (select-keys session [:session-id :workspace-id :repo :cwd :state :rows :cols :exit-code :error
                        :started-at-ms :closed-at-ms :cursor :first-cursor :launch :shell]))

(defn status [manager]
  {:closed? (:closed? @(:state manager)) :kind :login-shell :environment (:environment-kind manager)
   :sessions (mapv public-session (sort-by :started-at-ms (vals (:sessions @(:state manager)))))})

(defn- session [manager id]
  (or (get-in @(:state manager) [:sessions id]) (fail! :unknown-session "Unknown owned terminal session")))

(defn- append-output [session bytes capacity]
  (let [n (alength ^bytes bytes) end (+ (:cursor session) n)
        chunks (conj (:chunks session) {:start (:cursor session) :bytes bytes})
        cutoff (max 0 (- end capacity))
        chunks (vec (drop-while #(<= (+ (:start %) (alength ^bytes (:bytes %))) cutoff) chunks))
        first-chunk (first chunks)
        chunks (if (and first-chunk (< (:start first-chunk) cutoff))
                 (assoc chunks 0 {:start cutoff :bytes (java.util.Arrays/copyOfRange ^bytes (:bytes first-chunk)
                                                                                    (int (- cutoff (:start first-chunk))) (alength ^bytes (:bytes first-chunk)))}) chunks)]
    (assoc session :chunks chunks :cursor end :first-cursor (or (:start (first chunks)) end))))

(defn- send! [session message]
  (let [queue ^ArrayBlockingQueue (:input-queue session)]
    (when-not queue (fail! :not-running "Terminal is not ready for input"))
    (when-not (.offer queue message) (fail! :input-capacity "Terminal input queue is full; wait for the reader"))))

(defn- reserve-session! [manager initial]
  (locking (:lock manager)
    (when (:closed? @(:state manager)) (fail! :closed "Shell manager is closed"))
    (when (>= (count (filter #(#{:starting :running} (:state %)) (vals (:sessions @(:state manager))))) (:max-sessions manager))
      (fail! :capacity "Terminal session capacity is full"))
    (swap! (:state manager) update :sessions
           (fn [sessions] (let [active (filter #(#{:starting :running} (:state (val %))) sessions)
                                retired (take-last (- 31 (count active)) (sort-by (comp :started-at-ms val)
                                                                               (remove #(#{:starting :running} (:state (val %))) sessions)))]
                            (assoc (into {} (concat active retired)) (:session-id initial) initial))))))

(defn- reader-thread [manager id ^Process process ^Thread input-thread]
  (Thread.
   (fn []
     (try (with-open [lines (BufferedReader. (InputStreamReader. (.getInputStream process) StandardCharsets/UTF_8))]
            (loop []
              (when-let [line (.readLine lines)]
                (when (> (count line) 131072) (fail! :bridge-output "PTY transport exceeded its line limit"))
                (let [event (json/read-str line :key-fn keyword)]
                  (case (:kind event)
                    "output" (let [bytes (decode (:data event))]
                               (swap! (:state manager) update-in [:sessions id] append-output bytes (:output-bytes manager)))
                    "exit" (swap! (:state manager) update-in [:sessions id]
                                  #(cond-> (assoc % :exit-code (:exit-code event)) (not= :closed (:state %)) (assoc :state :exited)))
                    nil))
                (recur))))
          (catch Exception error
            (swap! (:state manager) update-in [:sessions id]
                   #(cond-> (assoc % :error (.getMessage error)) (not= :closed (:state %)) (assoc :state :exited))))
          (finally
            (when (.isAlive process) (.destroyForcibly process))
            (.interrupt input-thread)
            (swap! (:state manager) update-in [:sessions id]
                   #(cond-> % (#{:starting :running} (:state %)) (assoc :state :exited))))))
   (str "tolglow-terminal-" id)))

(defn open!
  "Open the operator's login shell (or its tmux attachment) on a real PTY in an
  owned repository worktree. Explicit operation; status/snapshot calls never open it."
  [manager {:keys [workspace-id repo rows cols launch] :or {rows 24 cols 80}}]
  (when-not (and (bounded-int? rows 2 200) (bounded-int? cols 2 500)) (fail! :invalid-size "Invalid terminal dimensions"))
  (let [launch (launch-selection launch)
        [repo cwd] (repository-cwd manager workspace-id repo)
        shell (shell-of manager)
        bridge (resource-file! manager "pty_bridge.py")
        tmux-script (when (= :tmux (:kind launch)) (resource-file! manager "tmux_attach.sh"))
        request (assoc (bridge-argv shell launch cwd tmux-script (:environment manager)) :rows rows :cols cols)
        id (str (UUID/randomUUID))]
    (reserve-session! manager {:session-id id :workspace-id workspace-id :repo repo :cwd cwd :rows rows :cols cols
                               :launch launch :shell (:path shell)
                               :state :starting :started-at-ms (System/currentTimeMillis) :chunks [] :cursor 0 :first-cursor 0})
    (try
      (let [process (.start (doto (ProcessBuilder. ^java.util.List [(python-executable manager) bridge (json/write-str request)])
                              (.directory (io/file cwd))))
            writer (OutputStreamWriter. (.getOutputStream process) StandardCharsets/UTF_8)
            input-queue (ArrayBlockingQueue. 8)
            input-thread (Thread. (fn []
                                    (try (loop [] (let [message (.take input-queue)]
                                                   (.write writer (str (json/write-str message) "\n")) (.flush writer)
                                                   (when-not (= "close" (:op message)) (recur))))
                                         (catch InterruptedException _)
                                         (catch Exception _)))
                                  (str "tolglow-terminal-input-" id))
            reader (reader-thread manager id process input-thread)]
        (locking (:lock manager)
          (when (or (:closed? @(:state manager)) (= :closed (:state (session manager id))))
            (.destroyForcibly process)
            (throw (InterruptedException. "Terminal opening was cancelled")))
          (swap! (:state manager) update-in [:sessions id] assoc :state :running :process process :writer writer
                 :input-queue input-queue :input-thread input-thread)
          (.setDaemon input-thread true) (.start input-thread)
          (.setDaemon reader true) (.start reader))
        (public-session (session manager id)))
      (catch Throwable error
        (swap! (:state manager) update-in [:sessions id]
               #(cond-> (assoc % :error (.getMessage error)) (not= :closed (:state %)) (assoc :state :exited)))
        (throw error)))))

(defn input! [manager id data]
  (let [s (session manager id) bytes (decode data)]
    (when-not (= :running (:state s)) (fail! :not-running "Terminal is not running"))
    (send! s {:op "input" :data (encode bytes)}) {:accepted-bytes (alength bytes)}))

(defn resize!
  "Queue a PTY resize. The bridge applies it before any later queued input, so
  input accepted after this returns observes the new size."
  [manager id rows cols]
  (when-not (and (bounded-int? rows 2 200) (bounded-int? cols 2 500)) (fail! :invalid-size "Invalid terminal dimensions"))
  (let [s (session manager id)]
    (when-not (= :running (:state s)) (fail! :not-running "Terminal is not running"))
    (send! s {:op "resize" :rows rows :cols cols})
    (swap! (:state manager) update-in [:sessions id] assoc :rows rows :cols cols)
    (public-session (session manager id))))

(defn- output-page [s cursor]
  (when-not (and (integer? cursor) (<= 0 cursor (:cursor s))) (fail! :invalid-cursor "Cursor is outside this terminal's byte history"))
  (let [start (max cursor (:first-cursor s)) end (min (:cursor s) (+ start 65536))
        out (java.io.ByteArrayOutputStream.)]
    (doseq [{:keys [start bytes]} (:chunks s)
            :let [left (max 0 (- (max cursor (:first-cursor s)) start)) right (min (alength ^bytes bytes) (- end start))]
            :when (> right left)]
      (.write out ^bytes bytes (int left) (int (- right left))))
    (assoc (public-session s) :data (encode (.toByteArray out)) :cursor end :available-cursor (:cursor s)
           :dropped? (< cursor (:first-cursor s)))))

(defn read-output
  "Read at most 64 KiB from an absolute byte cursor. dropped? reports overwritten
  history; cursor is the next read position. Bytes may split UTF-8/ANSI sequences,
  which the browser terminal's streaming byte input handles. Calls never consume another reader."
  [manager id cursor]
  (output-page (session manager id) cursor))

(defn output-source [manager [_ workspace repo id cursor :as query]]
  (if (and manager (= 5 (count query)) (string? workspace) (<= 1 (count workspace) 64)
           (#{:tolglow :afterglow} repo) (string? id) (<= 1 (count id) 128)
           (integer? cursor) (<= 0 cursor Long/MAX_VALUE))
    (let [select (fn [state]
                   (let [session (get-in state [:sessions id])]
                     (when (and (= workspace (:workspace-id session)) (= repo (:repo session))) session)))]
      (if (select @(:state manager))
        (observation/selected (:state manager) select #(when % (output-page % cursor)))
        observation/unavailable))
    observation/unavailable))

(defn close-session!
  "Hang up the shell. A tmux attachment detaches; its session keeps running."
  [manager id]
  (let [s (locking (:lock manager)
            (let [s (session manager id)]
              (swap! (:state manager) update-in [:sessions id] assoc :state :closed :closed-at-ms (System/currentTimeMillis))
              s))]
    (when (:writer s) (try (send! s {:op "close"}) (catch Exception _)))
    (when-let [^Process p (:process s)] (when-not (.waitFor p 2000 TimeUnit/MILLISECONDS) (.destroyForcibly p)))
    (when-let [^Thread t (:input-thread s)] (.interrupt t))
    (public-session (session manager id))))

(defn close! [manager]
  (locking (:lock manager) (swap! (:state manager) assoc :closed? true))
  (doseq [[id s] (:sessions @(:state manager)) :when (#{:starting :running} (:state s))] (close-session! manager id))
  (doseq [[resource path] (:resources @(:state manager))]
    (Files/deleteIfExists (.toPath (io/file ^String path)))
    (swap! (:state manager) update :resources dissoc resource))
  {:closed? true})

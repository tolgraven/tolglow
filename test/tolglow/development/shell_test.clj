(ns tolglow.development.shell-test
  "Real PTY sessions through the production bridge: the account's login shell,
  login argv0, resize ordering, byte history and tmux create-then-reuse on a
  private tmux server. No Docker is involved."
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [tolglow.development.shell :as shell]
            [tolglow.development.workspace :as workspace]
            [tolglow.development.workspace-test :as fixtures])
  (:import [java.util Base64]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute]))

(defn- encode [s] (.encodeToString (Base64/getEncoder) (.getBytes ^String s StandardCharsets/UTF_8)))

(defn- output-bytes ^bytes [response] (.decode (Base64/getDecoder) ^String (:data response)))

(defn- decoded [response] (String. (output-bytes response) StandardCharsets/UTF_8))

(defn- poll [f pred timeout-ms]
  (let [deadline (+ (System/nanoTime) (* timeout-ms 1000000))]
    (loop [] (let [value (f)] (if (or (pred value) (> (System/nanoTime) deadline)) value
                                (do (Thread/sleep 20) (recur)))))))

(defn- executable [& candidates] (first (filter #(.canExecute (io/file %)) candidates)))

(def ^:private bash (executable "/bin/bash" "/usr/bin/bash"))

(def ^:private python (executable "/usr/bin/python3" "/usr/local/bin/python3" "/opt/homebrew/bin/python3"))

(defn- with-shell [options f]
  (fixtures/with-workspace {}
    (fn [{:keys [manager] :as fixture}]
      (workspace/create! manager {:id "lighting"})
      (let [service (shell/create-manager (merge {:resolve-workspace #(workspace/runtime-paths manager %)
                                                  :python python} options))]
        (try (f (assoc fixture :shell service :paths (workspace/runtime-paths manager "lighting")))
             (finally (shell/close! service)))))))

(deftest account-shell-wins-over-the-environment-and-invalid-entries-fall-back
  (let [calls (atom [])
        lookup (fn [result] (fn [argv] (swap! calls conj argv) result))]
    (is (= {:path bash :source :account :name "bash"}
           (shell/login-shell {:user "joen" :os-name "Mac OS X" :env {"SHELL" "/bin/sh"}
                               :lookup (lookup (str "UserShell: " bash "\n"))})))
    (is (= ["/usr/bin/dscl" "." "-read" "/Users/joen" "UserShell"] (last @calls)))
    (is (= {:path bash :source :account :name "bash"}
           (shell/login-shell {:user "joen" :os-name "Linux" :env {"SHELL" "/bin/sh"}
                               :lookup (lookup (str "joen:x:1000:1000:Joen:/home/joen:" bash "\n"))})))
    (is (= ["getent" "passwd" "joen"] (last @calls)))
    (is (= :environment (:source (shell/login-shell {:user "joen" :os-name "Linux" :env {"SHELL" bash}
                                                     :lookup (lookup "joen:x:1:1::/home/joen:/no/such/shell")}))))
    (is (= :fallback (:source (shell/login-shell {:user "joen" :os-name "Linux" :env {} :lookup (lookup nil)}))))
    (reset! calls [])
    (is (= :environment (:source (shell/login-shell {:user "-rf ../x" :os-name "Linux" :env {"SHELL" bash}
                                                     :lookup (lookup nil)}))))
    (is (empty? @calls) "An unsafe user name is never passed to a lookup command")))

(deftest container-detection-and-launch-validation
  (is (= :container (shell/container-environment #{"/.dockerenv"})))
  (is (= :container (shell/container-environment #{"/run/.containerenv"})))
  (is (= :host (shell/container-environment #{})))
  (is (= {:kind :shell} (shell/launch-selection nil)))
  (is (= {:kind :tmux :session "main" :window "studio" :pane "logs"}
         (shell/launch-selection {:kind "tmux" :session "main" :window "studio" :pane "logs"})))
  (doseq [bad [{:kind :tmux} {:kind :tmux :session "a b"} {:kind :tmux :session "x;rm -rf ~"}
               {:kind :tmux :session "ok" :window "$(id)"} {:kind :tmux :session (apply str (repeat 65 "a"))}
               {:kind :docker}]]
    (is (thrown? clojure.lang.ExceptionInfo (shell/launch-selection bad)) (pr-str bad))))

(deftest bridge-request-uses-login-argv0-and-passes-tmux-names-only-as-environment
  (let [login {:path "/bin/zsh" :name "zsh"}
        plain (shell/bridge-argv login {:kind :shell} "/w/tolglow" nil {})
        tmux (shell/bridge-argv login {:kind :tmux :session "main" :window "w1"} "/w/tolglow" "/r/tmux_attach.sh" {})]
    (is (= {:executable "/bin/zsh" :argv ["-zsh"] :cwd "/w/tolglow"} (select-keys plain [:executable :argv :cwd])))
    (is (= ["TMUX" "TMUX_PANE"] (:unset plain)))
    (is (= ["-zsh" "-c" "exec /bin/sh '/r/tmux_attach.sh'"] (:argv tmux)))
    (is (= {"TOLGLOW_TMUX_SESSION" "main" "TOLGLOW_TMUX_WINDOW" "w1"}
           (select-keys (:env tmux) ["TOLGLOW_TMUX_SESSION" "TOLGLOW_TMUX_WINDOW" "TOLGLOW_TMUX_PANE"])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (shell/bridge-argv login {:kind :tmux :session "s"} "/w" "/tmp/it's.sh" {})))))

(deftest construction-and-status-are-inert-and-unowned-requests-fail-before-a-process
  (let [calls (atom 0)
        service (shell/create-manager {:resolve-workspace (fn [id] (swap! calls inc)
                                                            {:workspace-id id :repositories {:tolglow {:path "/etc/../etc"}}})})]
    (try
      (is (empty? (:sessions (shell/status service))))
      (is (zero? @calls))
      (is (thrown? clojure.lang.ExceptionInfo (shell/open! service {:workspace-id "../escape"})))
      (is (thrown? clojure.lang.ExceptionInfo (shell/open! service {:workspace-id "valid" :rows 0})))
      (is (thrown? clojure.lang.ExceptionInfo (shell/open! service {:workspace-id "valid"})) "Non-canonical cwd")
      (is (thrown? clojure.lang.ExceptionInfo (shell/open! service {:workspace-id "valid" :launch {:kind :tmux :session "a;b"}})))
      (is (thrown? clojure.lang.ExceptionInfo (shell/input! service "missing" "aGVsbG8=")))
      (is (empty? (:sessions (shell/status service))))
      (finally (shell/close! service)))))

(deftest packaged-resources-are-extracted-lazily-and-cleaned-up
  (let [source (slurp (io/resource "tolglow/terminal/pty_bridge.py"))
        archive (java.io.File/createTempFile "tolglow-pty-fixture-" ".jar")
        service (shell/create-manager {:resolve-workspace identity})]
    (try
      (with-open [jar (java.util.jar.JarOutputStream. (io/output-stream archive))]
        (.putNextEntry jar (java.util.jar.JarEntry. "tolglow/terminal/pty_bridge.py"))
        (.write jar (.getBytes source "UTF-8"))
        (.closeEntry jar))
      (let [resource (java.net.URL. (str "jar:" (.toURL (.toURI archive)) "!/tolglow/terminal/pty_bridge.py"))
            path (with-redefs [io/resource (constantly resource)] (#'shell/resource-file! service "pty_bridge.py"))]
        (is (= source (slurp path)))
        (is (= path (#'shell/resource-file! service "pty_bridge.py")))
        (shell/close! service)
        (is (not (.exists (io/file path)))))
      (finally (shell/close! service) (.delete archive)))))

(deftest output-ring-keeps-byte-cursors-with-bounded-overwrite
  (let [append-output (deref #'shell/append-output)
        bytes (byte-array (range 20))
        s (-> {:session-id "one" :state :running :chunks [] :cursor 0 :first-cursor 0}
              (append-output bytes 16) (append-output bytes 16))
        service {:state (atom {:sessions {"one" s}})}
        result (shell/read-output service "one" 0)]
    (is (= 40 (:cursor result)))
    (is (= 24 (:first-cursor result)))
    (is (:dropped? result))
    (is (= (vec (range 4 20)) (vec (output-bytes result))))
    (is (= "" (:data (shell/read-output service "one" 40))))
    (is (false? (:dropped? (shell/read-output service "one" 24))))
    (is (thrown? clojure.lang.ExceptionInfo (shell/read-output service "one" 41)))))

(deftest real-login-shell-pty-supports-bytes-resize-replay-and-close
  (with-shell {:shell bash :max-sessions 1 :output-bytes 8192}
    (fn [{:keys [shell paths]}]
      (let [opened (shell/open! shell {:workspace-id "lighting" :repo :tolglow :rows 25 :cols 90}) id (:session-id opened)]
        (is (= :running (:state opened)))
        (is (= bash (:shell opened)))
        (is (= {:kind :shell} (:launch opened)))
        (is (thrown? clojure.lang.ExceptionInfo (shell/open! shell {:workspace-id "lighting"})) "Capacity is bounded")
        (shell/input! shell id (encode "shopt -q login_shell && printf 'LOGIN_%s %s\\n' YES \"$PWD\"; printf 'TERM_%s\\n' \"$TERM_PROGRAM\"\r"))
        (let [output (poll #(shell/read-output shell id 0) #(str/includes? (decoded %) "TERM_tolglow") 10000)
              text (decoded output)]
          (is (str/includes? text (str "LOGIN_YES " (get-in paths [:repositories :tolglow :path]))) text)
          (shell/resize! shell id 31 101)
          (shell/input! shell id (encode "stty size\r"))
          (let [resumed (poll #(shell/read-output shell id (:cursor output)) #(str/includes? (decoded %) "31 101") 5000)
                replay (shell/read-output shell id 0)]
            (is (str/includes? (decoded resumed) "31 101") (decoded resumed))
            (is (= (concat (output-bytes output) (output-bytes resumed))
                   (take (- (:cursor resumed) (:first-cursor replay)) (drop (- (:first-cursor replay)) (output-bytes replay)))))))
        (shell/input! shell id (encode (str python " -c \"print('x'*30000)\"\r")))
        (let [output (poll #(shell/read-output shell id 0) :dropped? 5000)]
          (is (:dropped? output))
          (is (<= (alength (output-bytes output)) 8192)))
        (is (= :closed (:state (shell/close-session! shell id))))
        (is (thrown? clojure.lang.ExceptionInfo (shell/input! shell id (encode "must not execute"))))
        (is (= :closed (:state (shell/read-output shell id 0))))))))

(deftest natural-exit-is-reported
  (with-shell {:shell bash}
    (fn [{:keys [shell]}]
      (let [id (:session-id (shell/open! shell {:workspace-id "lighting"}))]
        (shell/input! shell id (encode "exit 3\r"))
        (let [s (poll #(first (:sessions (shell/status shell))) #(= :exited (:state %)) 10000)]
          (is (= :exited (:state s)))
          (is (= 3 (:exit-code s))))))))

(def ^:private tmux (executable "/usr/bin/tmux" "/opt/homebrew/bin/tmux" "/usr/local/bin/tmux"))

(defn- tmux! [tmpdir & args]
  (let [{:keys [exit out err]} (apply sh/sh tmux (concat args [:env (assoc (into {} (System/getenv)) "TMUX_TMPDIR" tmpdir)]))]
    (when-not (zero? exit) (throw (ex-info (str "tmux failed: " err) {:args args})))
    (str/split-lines (str/trim out))))

(defn- tmux-ready? [s] (re-find #"TMUX_READY" s))

(deftest tmux-session-window-and-pane-are-created-once-then-reused
  (is tmux "tmux must be installed where this test runs")
  (let [tmpdir (str (Files/createTempDirectory "tolglow-tmux-" (make-array FileAttribute 0)))]
    (try
      (with-shell {:shell bash :environment {"TMUX_TMPDIR" tmpdir}}
        (fn [{:keys [shell]}]
          (let [attach! (fn [launch]
                          (let [id (:session-id (shell/open! shell {:workspace-id "lighting" :rows 30 :cols 100 :launch launch}))]
                            ;; tmux takes over the PTY once attached; type into the selected pane.
                            (shell/input! shell id (encode "printf 'TMUX_%s\\n' READY\r"))
                            (let [out (poll #(decoded (shell/read-output shell id 0)) tmux-ready? 10000)]
                              (is (tmux-ready? out) out))
                            id))
                launch {:kind :tmux :session "show" :window "studio" :pane "logs"}
                first-id (attach! launch)
                windows (tmux! tmpdir "list-windows" "-t" "=show" "-F" "#{window_name} #{@tolglow-window}")
                panes (tmux! tmpdir "list-panes" "-s" "-t" "=show" "-F" "#{pane_id} #{@tolglow-pane}")]
            (is (= ["studio studio"] windows) "The created session's first window becomes the tagged target")
            (is (= 2 (count panes)) "The named pane is split once")
            (is (= 1 (count (filter #(str/ends-with? % " logs") panes))))
            (is (= 2 (count (tmux! tmpdir "list-sessions" "-F" "#{session_name}"))) "Studio attaches through one grouped view")
            (shell/close-session! shell first-id)
            (poll #(tmux! tmpdir "list-sessions" "-F" "#{session_name}") #(= ["show"] %) 5000)
            (is (= ["show"] (tmux! tmpdir "list-sessions" "-F" "#{session_name}"))
                "Closing detaches; the grouped view is destroyed and the session keeps running")
            (attach! launch)
            (is (= windows (tmux! tmpdir "list-windows" "-t" "=show" "-F" "#{window_name} #{@tolglow-window}")))
            (is (= panes (tmux! tmpdir "list-panes" "-s" "-t" "=show" "-F" "#{pane_id} #{@tolglow-pane}")) "Reattaching reuses the pane")
            (attach! {:kind :tmux :session "show" :window "editor"})
            (is (= ["studio" "editor"] (map #(first (str/split % #" ")) (tmux! tmpdir "list-windows" "-t" "=show" "-F" "#{window_name}")))
                "A new window name is added to the existing session"))))
      (finally
        (try (tmux! tmpdir "kill-server") (catch Exception _))))))

(deftest terminal-output-leases-isolate-the-owned-repository-and-publish-bounded-byte-pages
  (let [bytes (.getBytes (apply str (repeat 70000 "x")) java.nio.charset.StandardCharsets/UTF_8)
        base {:chunks [] :state :running :first-cursor 0 :cursor 0 :workspace-id "lighting" :repo :tolglow}
        state (atom {:sessions {"selected" (assoc base :session-id "selected") "other" (assoc base :session-id "other")}})
        manager {:state state}
        query (fn [w repo cursor] (shell/output-source manager [:development/terminal-output w repo "selected" cursor]))
        before (count (.getWatches ^clojure.lang.Atom state))
        lease (query "lighting" :tolglow 0)
        wake (atom 0) detach ((:observe! lease) #(swap! wake inc))
        read! (fn [lease] ((:sample! lease) ((:source! lease))))]
    (try
      (doseq [bad [(query "another" :tolglow 0) (query "lighting" :afterglow 0) (query "lighting" :tolglow -1)]]
        (is (= {:error :unavailable} @(:result bad))))
      (swap! state assoc-in [:sessions "other" :state] :exited)
      (is (zero? @wake))
      (swap! state update-in [:sessions "selected"] #'shell/append-output bytes 68000)
      (is (= 1 @wake))
      (let [first (read! lease) next (read! (query "lighting" :tolglow (:cursor first)))]
        (is (:dropped? first))
        (is (= 65536 (count (.decode (Base64/getDecoder) ^String (:data first)))))
        (is (false? (:dropped? next)))
        (is (= 70000 (:cursor next) (:available-cursor first))))
      (finally (detach)))
    (is (= before (count (.getWatches ^clojure.lang.Atom state))))))

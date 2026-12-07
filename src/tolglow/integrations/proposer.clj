(ns tolglow.integrations.proposer
  "The proposal contract (#826): every agent backend answers one question in
  one shape. Given a request for a beat window, what would you schedule?

  A request is `tolglow-agent-proposal-request/1` (resources/agent/proposer/
  request.schema.json); a reply is the wire proposal (#863,
  resources/agent/wire/proposal.wire.schema.json). A backend is a value with
  an ID, a kind, its public configuration and one operation that takes the
  request, a cancellation token and a wall-clock budget. Rules, a local
  model, followed profiles, API models and a hosted model differ only in that
  operation. A backend never holds a show handle or a dispatcher.

  `propose!` is the one calling function. It converts the request's deadline
  beat to a wall-clock budget through the transport tempo when it sends, then
  on arrival checks the reply in this order, refusing with a distinct :code
  and posting nothing:

  - :late          the backend missed the wall-clock budget, or the transport
                   reached the deadline beat (a stopped transport holds it)
  - :stale-basis   another show, epoch or auto session, a backward seek, or a
                   change to this source's own pending plan
  - :invalid-reply not JSON, cut off or refused by the provider, or fails the
                   wire schema, owner bounds, basis echo or lowering (:stage)
  - :unknown-id    an event names a cue, effect, macro or instance the
                   committed show does not have
  - :backend-error the backend or its transport failed

  The admitted proposals carry the host's basis and the revision of the
  snapshot they were checked against, for tolglow.integrations.agent-wire/
  post-proposal!. Arbitration between sources is #827's.

  Nothing here reads a credential, device address or file path into a
  request. `leaks` checks a document against the secrets a caller holds."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [tolglow.integrations.agent :as agent]
            [tolglow.integrations.agent-wire :as wire]
            [tolglow.integrations.providers :as providers])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.util.concurrent CancellationException ExecutionException Future TimeUnit TimeoutException]))

(def contract
  "The request contract version every backend receives."
  1)

(def request-schema
  "tolglow-agent-proposal-request/1 as data with string keys."
  (delay (wire/read-ordered-json (slurp (io/resource "agent/proposer/request.schema.json")))))

;; Requests -----------------------------------------------------------------------

(defn- wire-id [x] (if (keyword? x) (name x) (str x)))

(defn- json-text
  "A keyword as JSON text, keeping its namespace (:cue/launch is \"cue/launch\")."
  [x]
  (if (keyword? x) (subs (str x) 1) (str x)))

(defn- json-data
  "Plain JSON data: keywords become strings with their namespace, sets become
  sorted vectors. Anything else that is not JSON is refused."
  [x]
  (cond (map? x) (into {} (map (fn [[k v]] [(json-text k) (json-data v)])) x)
        (set? x) (mapv json-data (sort-by json-text x))
        (sequential? x) (mapv json-data x)
        (keyword? x) (json-text x)
        (or (string? x) (number? x) (boolean? x) (nil? x)) x
        :else (throw (ex-info "A proposer request holds JSON data only" {:type (type x)}))))

(defn check-request
  "Path errors for a request document against the request schema."
  [request]
  (agent/validate-arguments @request-schema (json-data request)))

(defn request
  "Build one request and the host's record of it from the committed `model`
  the context was frozen from. The record (agent-wire/request-record) keeps
  the basis, taken for `source`, and is what a reply is checked against; the
  request is the document a backend sees.

    (request model {:request-id \"w-00412/local\" :source {:adapter :agent :session-id \"local\"}
                    :obs \"o-0001\" :window-beats 16 :deadline-beat 60.0
                    :open {:lanes [\"colour\"] :max-events 12} :goals [\"warm until the drop\"]
                    :context observation})

  The window starts at the transport beat unless :from-beat is given. The
  deadline defaults to the window's end; the orchestrator normally sets it at
  the commit margin before the window's first line. Returns
  {:request document :record record}. Throws on a document the schema refuses."
  [model {:keys [request-id source obs from-beat window-beats deadline-beat open limits goals context]
          :or {window-beats 16 open {} limits {} goals [] context {}}}]
  (let [basis (wire/request-basis model source obs)
        from (double (or from-beat (:beat basis)))
        deadline (double (or deadline-beat (+ from (double window-beats))))
        document {:contract contract
                  :request-id request-id
                  :source (str (wire-id (:adapter (:source basis))) "/" (:session-id (:source basis)))
                  :window {:from-beat from :to-beat (+ from (double window-beats))}
                  :deadline-beat deadline
                  :basis {:obs obs :rev (:revision basis) :epoch (or (:epoch basis) 0)
                          :auto-session (str (or (:auto-session basis) ""))}
                  :open (merge {:lanes [] :max-events 12 :max-proposals 3} open)
                  :limits limits :goals (vec goals) :context context}
        errors (check-request document)]
    (when (seq errors)
      (throw (ex-info "Invalid proposer request" {:errors errors})))
    {:request document
     :record (wire/request-record request-id basis {:deadline-beat deadline})}))

(defn request-json
  "The request as the JSON text a backend receives."
  [request]
  (json/write-str (json-data request)))

(defn request-data
  "The request exactly as a backend receives it, decoded with keyword keys:
  what an in-process backend is handed, so every kind sees the same values."
  [request]
  (json/read-str (request-json request) :key-fn keyword))

;; Deadlines ----------------------------------------------------------------------

(defn budget-ms
  "Wall-clock milliseconds until `deadline-beat` at the committed transport
  tempo, never negative; zero once the transport has reached it. A stopped
  transport holds the deadline: the budget is then `held-ms` (the caller's cap
  for a stopped show)."
  [model deadline-beat held-ms]
  (let [{:keys [beat bpm playing?]} (:transport model)
        remaining (- (double deadline-beat) (double (or beat 0)))]
    (cond
      (<= remaining 0.0) 0
      (and playing? (number? bpm) (pos? bpm)) (long (Math/ceil (/ (* 60000.0 remaining) bpm)))
      :else (long held-ms))))

;; Cancellation -------------------------------------------------------------------

(defn cancel-token
  "A token for one request. A backend polls it or registers cleanups; each
  cleanup runs exactly once, outside any lock, from whichever side wins."
  []
  {::state (atom {:cancelled? false :cleanups []})})

(defn cancelled? [token] (:cancelled? @(::state token)))

(defn on-cancel!
  "Run f when token is cancelled, or at once if it already is."
  [token f]
  (let [[before _] (swap-vals! (::state token) (fn [s] (cond-> s (not (:cancelled? s)) (update :cleanups conj f))))]
    (when (:cancelled? before) (try (f) (catch Exception _))))
  nil)

(defn cancel! [token]
  (let [[before _] (swap-vals! (::state token) assoc :cancelled? true :cleanups [])]
    (when-not (:cancelled? before)
      (doseq [f (:cleanups before)] (try (f) (catch Exception _)))))
  nil)

;; Backends -----------------------------------------------------------------------

(def kinds #{:rules :in-process :http :provider :hosted})

(defn backend
  "A backend value. `operation` is (fn [request token budget-ms]) returning
  {:ok? true :value reply-data :usage {...}} or {:ok? false :code :errors}.
  `config` is public configuration only; it appears in logs."
  [id kind config operation]
  (when-not (and (keyword? id) (kinds kind) (map? config) (ifn? operation))
    (throw (ex-info "A backend needs a keyword ID, a known kind, public config and an operation"
                    {:id id :kind kind})))
  {:id id :kind kind :config config ::operation operation})

(defn in-process
  "A backend that calls f with the request document in this JVM: a rules
  source, a recorded proposer or a local model binding. f returns reply data
  (keyword keys, wire shape) or reply JSON text."
  ([id f] (in-process id :in-process f))
  ([id kind f]
   (backend id kind {}
            (fn [request _token _budget]
              (let [reply (f (request-data request))]
                (if (string? reply) (wire/parse-reply reply) {:ok? true :value reply}))))))

(defn- loopback? [^URI uri]
  (let [host (.getHost uri)]
    (boolean (or (contains? #{"localhost" "::1" "[::1]"} host)
                 (and host (re-matches #"127(?:\.\d{1,3}){3}" host))))))

(def ^:private http-client (delay (HttpClient/newHttpClient)))

(defn java-http-post!
  "The default HTTP boundary: POST JSON body to url within timeout-ms on one
  shared client. Returns {:status :body}. Cancelling token aborts the exchange."
  [url body timeout-ms token]
  (let [^HttpClient client @http-client
        req (-> (HttpRequest/newBuilder (URI/create url))
                (.timeout (Duration/ofMillis (max 1 timeout-ms)))
                (.header "Content-Type" "application/json")
                (.POST (HttpRequest$BodyPublishers/ofString body))
                .build)
        ^Future pending (.sendAsync client req (HttpResponse$BodyHandlers/ofString))]
    (on-cancel! token #(.cancel pending true))
    (let [response (.get pending (max 1 timeout-ms) TimeUnit/MILLISECONDS)]
      {:status (.statusCode response) :body (.body response)})))

(defn http
  "A backend that POSTs the request JSON to a proposer service and reads a
  wire reply from the response body. Only a loopback URL is accepted unless
  :remote? true, which a hosted backend (#834) sets explicitly. `post!` is
  (fn [url body timeout-ms token]) -> {:status :body}, java-http-post! by
  default."
  ([id url] (http id url {}))
  ([id url {:keys [post! remote?] :or {post! java-http-post!}}]
   (let [uri (URI/create url)]
     (when-not (and (#{"http" "https"} (.getScheme uri)) (nil? (.getUserInfo uri)))
       (throw (ex-info "A proposer HTTP backend needs an http(s) URL without credentials" {:id id})))
     (when-not (if remote? (= "https" (.getScheme uri)) (loopback? uri))
       (throw (ex-info (if remote? "A hosted proposer backend needs an https URL"
                           "A local proposer backend needs a loopback URL; pass :remote? true for a hosted one")
                       {:id id})))
     (backend id (if remote? :hosted :http) {:url (str (URI. (.getScheme uri) nil (.getHost uri) (.getPort uri) (.getPath uri) nil nil))}
              (fn [request token budget]
                (let [{:keys [status body]} (post! url (request-json request) budget token)]
                  (if (and (integer? status) (<= 200 status 299))
                    (wire/parse-reply body)
                    {:ok? false :code :backend-error
                     :errors [{:path [] :message (str "The proposer service answered HTTP " status)}]})))))))

(def proposer-instructions
  "The system message a chat model receives with each request."
  (str "You propose lighting decisions for a running show. The user message is one "
       "tolglow-agent-proposal-request/1 document. Reply with up to max-proposals alternative "
       "proposals for its window, as the reply schema requires. Echo basis.obs as basis_obs and "
       "basis.rev as basis_rev in every proposal. Use only IDs that appear in the context. "
       "Every event must be due before window.to-beat. To change nothing, reply with one proposal "
       "that has no events."))

(defn http-provider-transport
  "The provider HTTP boundary for a provider backend: providers/http-transport!
  bounded by the deadline budget and aborted by the cancel token."
  [req {:keys [timeout-ms cancelled?]}]
  (let [streamed (StringBuilder.)
        result (providers/http-transport! req #(.append streamed ^String %)
                                          {:timeout-ms (max 1 (long timeout-ms)) :cancelled? cancelled?})]
    ;; A streamed response arrives through the chunk callback, not the body.
    (cond-> result (and (:stream? req) (nil? (:body result))) (assoc :body (str streamed)))))

(defn provider
  "A backend over a chat model with structured output (agent-wire/reply-request):
  config is a providers/request config (:provider :model :max-tokens …),
  `credential!` returns the server-side credential when called (never stored
  in the backend), and `transport` is (fn [req {:keys [timeout-ms cancelled?]}])
  -> {:status :body}, http-provider-transport for a real provider. The call's
  timeout is the deadline budget, not the provider default."
  [id config credential! transport]
  (backend id :provider (providers/public-config config)
           (fn [request token budget]
             (let [messages [{:role :system :content proposer-instructions}
                             {:role :user :content (request-json request)}]
                   req (wire/reply-request config :proposal messages (credential!))
                   flag (atom false)
                   _ (on-cancel! token #(reset! flag true))
                   result (wire/read-reply (providers/invoke! #(transport % {:timeout-ms budget :cancelled? flag}) req))]
               (cond-> result
                 (and (not (:ok? result)) (nil? (:code result))) (assoc :code :backend-error))))))

;; Identifiers --------------------------------------------------------------------

(defn- names [m] (into #{} (map wire-id) (keys m)))

(defn- known-ids [model]
  (let [cues (names (get-in model [:registry :cues]))
        effects (names (get-in model [:registry :effects]))
        macros (into #{} (keep (fn [[id d]] (when (= :macro (:mode d)) (wire-id id)))) (:compositions model))
        instances (names (:instances model))]
    {"cue/launch" cues "effect/launch" effects "macro/run" macros "macro/stop" macros
     :default (into (into cues effects) instances)}))

(defn unknown-ids
  "Path errors for events naming IDs the committed model lacks: selection IDs
  and the macro a macro op names."
  [model proposals]
  (let [known (known-ids model)]
    (vec (for [[i {:keys [events]}] (map-indexed vector proposals)
               [j {:keys [op select macro-id]}] (map-indexed vector events)
               [path id] (concat (for [id (:ids select)] [[:select :ids] id])
                                 (when (some? macro-id) [[[:select :ids] macro-id]]))
               :let [allowed (get known op (:default known))]
               :when (not (contains? allowed (wire-id id)))]
           {:path (into [:proposals i :events j] path) :code :unknown-id
            :message (str "No " (case op "cue/launch" "cue" "effect/launch" "effect"
                                       ("macro/run" "macro/stop") "macro" "cue, effect or instance")
                          " " (pr-str id) " in this show")}))))

;; Calling ------------------------------------------------------------------------

(defn- refused [code errors & [extra]]
  (merge {:ok? false :code code :errors (vec errors)} extra))

(defn- deref-or-timeout [^Future work budget]
  (.get work (max 1 (long budget)) TimeUnit/MILLISECONDS))

(defn- call-backend
  "Run the backend's operation on a worker within budget-ms. Never blocks
  past the budget; a late answer is discarded."
  [{::keys [operation]} request token budget]
  (let [work (future (operation request token budget))]
    (try
      (deref-or-timeout work budget)
      (catch TimeoutException _
        (cancel! token) (future-cancel work)
        (refused :late [{:path [] :message (str "No reply within " budget " ms")}]))
      (catch ExecutionException e
        (refused :backend-error [{:path [] :message (str "The backend failed: " (.getMessage (or (.getCause e) e)))}]))
      (catch CancellationException _
        (refused :late [{:path [] :message "The request was cancelled"}])))))

(defn propose!
  "Send one request to backend and check its answer against the show now.
  `model-now` returns the committed model at arrival (a runtime's
  #(:model @(:state runtime))). Options: :token (cancel-token), :held-ms
  (budget while the transport is stopped, default 30000), :max-ms (cap on any
  budget, default 60000), :now-ms (wall clock).

  Returns {:ok? true :proposals [...] :revision r :ms m :usage u} or
  {:ok? false :code c :errors [...] :ms m}; see the namespace doc for codes.
  Nothing is posted.

    (propose! (in-process :rules rules-fn) (request (model) {...}) #(model))"
  [backend {:keys [request record]} model-now
   & [{:keys [token held-ms max-ms now-ms] :or {held-ms 30000 max-ms 60000 now-ms #(System/currentTimeMillis)}}]]
  (let [token (or token (cancel-token))
        sent (now-ms)
        budget (min (long max-ms) (budget-ms (model-now) (:deadline-beat request) held-ms))
        answer (if (zero? budget)
                 (refused :late [{:path [:deadline-beat] :message "The deadline had passed when the request was sent"}])
                 (call-backend backend request token budget))
        ms (- (now-ms) sent)
        stamp #(assoc % :ms ms :backend (:id backend))]
    (stamp
     (if-not (:ok? answer)
       ;; Lateness and a moved show are the deadline's fault, not the
       ;; backend's, whatever the answer was.
       (let [code (:code answer)
             moved (when-not (= :late code) (wire/check-basis record (model-now)))
             late (filter #(= :late (:code %)) moved)]
         (cond
           (seq late) (refused :late late)
           (seq moved) (refused :stale-basis moved)
           :else
         ;; A reply that never parsed (not JSON, cut off, refused by the
         ;; provider) is an invalid reply; the reason stays as its :stage.
         (if (#{:not-json :truncated :refused :unexpected-stop} code)
           (refused :invalid-reply (:errors answer) {:stage code})
           (refused (if (#{:late :backend-error} code) code :backend-error) (:errors answer) (select-keys answer [:usage])))))
       (let [snapshot (model-now)
             basis-errors (wire/check-basis record snapshot)
             late (filter #(= :late (:code %)) basis-errors)]
         (cond
           (seq late) (refused :late late)
           (seq basis-errors) (refused :stale-basis basis-errors)
           :else
           (let [{:keys [ok? proposals stage errors]} (wire/admit-proposals record (:value answer))]
             (if-not ok?
               (refused :invalid-reply errors {:stage stage})
               (let [unknown (unknown-ids snapshot proposals)]
                 (if (seq unknown)
                   (refused :unknown-id unknown)
                   (cond-> {:ok? true :proposals proposals :revision (:revision snapshot)}
                     (:usage answer) (assoc :usage (:usage answer)))))))))))))

(defn log-entry
  "What the orchestrator retains of one exchange: identifiers, outcome and
  timing, never the context, a credential or the backend's endpoint."
  [{:keys [request-id source deadline-beat]} {:keys [ok? code ms usage proposals errors backend]}]
  (cond-> {:request-id request-id :source source :backend (wire-id backend) :deadline-beat deadline-beat
           :ok? (boolean ok?) :ms ms}
    code (assoc :code code)
    usage (assoc :usage usage)
    ok? (assoc :proposals (mapv (fn [p] {:id (:id p) :confidence (:confidence p) :events (count (:events p))}) proposals))
    (not ok?) (assoc :errors (mapv #(select-keys % [:path :code]) errors))))

(defn leaks
  "Strings in document (any JSON-like data) that contain one of `secrets`, look
  like a file path, or look like an IP address with a port. A request, reply
  and log entry should have none."
  [document secrets]
  (let [strings (atom [])]
    (walk/postwalk #(do (when (string? %) (swap! strings conj %)) %) document)
    (vec (distinct
          (for [s @strings
                :when (or (some #(and (seq %) (str/includes? s %)) secrets)
                          (re-find #"(?:^|\s)(?:/(?:Users|home|tmp|var|etc|private)/|~/|[A-Za-z]:\\)" s)
                          (re-find #"\b\d{1,3}(?:\.\d{1,3}){3}:\d{2,5}\b" s))]
            s)))))

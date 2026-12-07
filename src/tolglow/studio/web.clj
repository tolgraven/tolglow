(ns tolglow.studio.web
  "Portable Ring application. Services are explicit callbacks; the HTTP adapter
  does not own the show clock, registry, provider credentials, or effect state."
  (:require [tolglow.studio.access :as access]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.agent-credential :as credential]
            [tolglow.studio.origin :as origin]
            [clojure.data.json :as json]
            [tolglow.agent-launch-budget :as launch-budget]
            [tolglow.cue-staging :as cue-staging]
            [tolglow.data :as data]
            [tolglow.development.nvim-config :as nvim-config]
            [tolglow.effects.group-channels :as group-channels]
            [tolglow.integrations.agent :as agent]
            [tolglow.operator-history :as operator-history]
            [tolglow.effects.material-design :as materials]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [tolglow.transit :as transit]
            [reitit.ring :as ring]
            [tolglow.studio.page-routes :as pages]
            [tolglow.studio.pretty :as pretty]
            [tolglow.visualization.parameter-frames :as parameter-frames]
            [ring.middleware.content-type :refer [wrap-content-type]]
            [ring.middleware.head :refer [wrap-head]]
            [ring.middleware.params :refer [assoc-query-params]]
            [ring.core.protocols :as protocols]
            [ring.util.response :as response])
  (:import [java.io PipedInputStream PipedOutputStream IOException]))

(defn json-data [data]
  (walk/postwalk (fn [x] (cond (keyword? x) (subs (str x) 1)
                              (set? x) (vec x)
                              (map? x) (into {} (map (fn [[k v]] [(if (string? k) k (str k)) v])) x)
                              :else x)) data))

(def ^:private transit-type "application/transit+json")

(defn- data-response [status data]
  {:status status ::data-response true :body data
   :headers {"Cache-Control" "no-store" "Vary" "Accept"}})

(defn- quality [accept media]
  (reduce max 0.0
          (for [entry (str/split (or accept "") #",")
                :let [[mime & parameters] (str/split (str/lower-case entry) #";")]
                :when (= media (str/trim mime))
                :let [q (some #(second (re-matches #"\s*q=([^; ]+)\s*" %)) parameters)]]
            (if q (or (parse-double q) 0.0) 1.0))))

(defn- wrap-response-format [handler]
  (fn [request]
    (let [response (handler request)]
      (if (::data-response response)
        (let [accept (get-in request [:headers "accept"])
              q (quality accept transit-type)
              transit? (and (pos? q) (>= q (quality accept "application/json")))]
          (-> response
              (dissoc ::data-response)
              (assoc-in [:headers "Content-Type"] (str (if transit? transit-type "application/json") "; charset=utf-8"))
              (update :body #(when-not (= :head (:request-method request))
                               (if transit? (transit/encode %) (json/write-str (json-data %)))))))
        response))))

(def ^:private block-query-path "/api/translation/blocks/query")

(def ^:private review-path
  "Translation review operations (#889): typed Transit, as the REPL's maps."
  "/api/translation/review")

(def ^:private look-preview-path "/api/agent/observation/preview")

(defn- read-body-text [request]
  (with-open [reader (io/reader (or (:body request) (java.io.StringReader. "")) :encoding "UTF-8")]
    (let [buffer (char-array 4096) text (StringBuilder.)
          limit (cond
                  (#{"/api/import" "/api/fixtures/import" "/api/fixtures/publish" block-query-path} (:uri request)) (* 32 1024 1024)
                  (= "/api/workspaces/write" (:uri request)) (* 13 1024 1024)
                  :else 262144)]
      (loop []
        (let [n (.read reader buffer)]
          (when (pos? n)
            (when (> (+ (.length text) n) limit)
              (throw (ex-info "Request body too large" {:http/status 413})))
            (.append text buffer 0 n)
            (recur))))
      (str text))))

(defn- normalize-expressive-keys [value]
  (walk/postwalk
    (fn [node]
      (if (and (map? node) (not (record? node)))
        (reduce-kv (fn [fields key setting]
                     (let [key (if (string? key) (keyword key) key)]
                       (when (contains? fields key)
                         (throw (ex-info "Duplicate expressive setting key" {:key key})))
                       (assoc fields key setting)))
                   {} node)
        node))
    value))

(defn- normalize-form [uri data]
  ;; Layout IDs, authored metadata and wire-index keys are typed author input.
  ;; Geometry interprets textual enums itself, at the same boundary as the REPL.
  (if (and (= uri "/api/rig") (contains? data :pixel-layouts))
    (assoc (data/normalize-json (dissoc data :pixel-layouts)) :pixel-layouts (:pixel-layouts data))
    (let [data (data/normalize-json
                 ;; Studio writes policy map keys as text to preserve ID namespaces.
                 (cond-> data
                   (and (= uri "/api/expressive/preview") (contains? data :policy))
                   (update :policy normalize-expressive-keys)
                   (and (= uri "/api/settings") (#{:expressive "expressive"} (:scope data))
                        (contains? data :values))
                   (update :values normalize-expressive-keys)))]
      (cond-> data
        (and (#{"/api/command" "/api/cue-variations/preview"} uri) (string? (:layout data)))
        (update :layout keyword)
        (and (= uri "/api/command") (= :cue-variation/ratio-mode (:op data)) (string? (:mode data)))
        (update :mode keyword)
        (and (= uri "/api/command") (= :cue/launch (:op data)) (= "off" (:grid data)))
        (assoc :grid :off)
        (and (= uri "/api/command") (= :cue/cancel-launch (:op data))
             (#{"held-release" "operator-cancel"} (:reason data)))
        (update :reason keyword)))))

(defn- normalize-active-overlay [config]
  (cond-> config (string? (:active-overlay config)) (update :active-overlay keyword)))

(defn- normalize-group-json [uri data]
  (case uri
    "/api/command"
    (case (:op data)
      :effect-groups/configure (cond-> (vary-meta data assoc ::group-channels/text-addresses? true)
                                 (contains? data :config) (update :config normalize-active-overlay)
                                 (contains? data :config-patch) (update :config-patch normalize-active-overlay))
      :effect-groups/overlay-set (cond-> data (string? (:overlay data)) (update :overlay keyword))
      :effect-groups/level-set (cond-> (vary-meta data assoc ::group-channels/text-addresses? true)
                                 (string? (get-in data [:channel-id 0])) (update-in [:channel-id 0] keyword))
      :effect-groups/assign-instance (vary-meta data assoc ::group-channels/text-addresses? true)
      data)

    "/api/settings"
    (if (= :effect-group-channels (:scope data))
      (-> data
          (vary-meta assoc ::group-channels/text-addresses? true)
          (update :values normalize-active-overlay))
      data)

    data))

(defn- agent-claim?
  "Does this request body choose agent limits with {:source {:adapter \"agent\"}}?"
  [json-params]
  (let [source (:source json-params)]
    (and (map? source) (contains? #{"agent" :agent} (:adapter source)))))

(defn- wrap-api-body [handler]
  (fn [request]
    (let [mime (some-> (get-in request [:headers "content-type"]) (str/split #";" 2) first str/trim str/lower-case)
          transit? (= mime transit-type)
          _ (when (and (#{block-query-path review-path} (:uri request)) (not transit?))
              (throw (ex-info "This route requires typed Transit input"
                              {:http/status 415 :code :transit-required})))
          text (read-body-text request)
          decoded (cond transit? (transit/decode-command text)
                     (str/blank? text) {}
                     :else (json/read-str text :key-fn keyword))
          data (if (and transit? (= "/api/import" (:uri request))
                        (map? decoded) (contains? decoded :schema-version))
                 {:source text}
                 decoded)
          form? (and (or (not transit?) (= "studio-v1" (get-in request [:headers "x-tolglow-form"])))
                     (not (#{block-query-path review-path} (:uri request)))
                     (not (str/starts-with? (:uri request) "/api/fixtures/"))
                     ;; Tool arguments are validated as sent, against their JSON schemas.
                     (not= access/agent-tool-path (:uri request)))
          params (cond
                   (str/starts-with? (:uri request) "/api/show/checkpoints/")
                   (assoc data ::text-checkpoint-id? (not transit?))
                   (= look-preview-path (:uri request)) data
                   form? (cond->> (normalize-form (:uri request) data)
                           (not transit?) (normalize-group-json (:uri request)))
                   :else data)]
      ;; A client that chose agent limits gives up the listener's operator
      ;; authority for this request, so edit history refuses it (#903). Routes
      ;; that do not read that authority or :source, such as REPL evaluation,
      ;; definitions, import and workspaces, are unchanged by the claim.
      (handler (cond-> (assoc request :json-params params)
                 (agent-claim? params) access/relinquish-operator)))))

(defn wrap-errors [handler]
  (fn [request]
    (try (handler request)
         (catch Exception error
           (data-response (or (:http/status (ex-data error)) 400)
                          {:message (.getMessage error) :details (ex-data error)})))))

(defn wrap-same-origin [handler]
  (fn [request]
    (if (and (#{:post :put :patch :delete} (:request-method request))
             (not (origin/same-origin? request)))
      (data-response 403 {:message "Cross-origin mutations are not accepted"})
      (handler request))))

(defn wrap-isolation [handler]
  (fn [request]
    (update (handler request) :headers merge
            {"Cross-Origin-Opener-Policy" "same-origin"
             "Cross-Origin-Embedder-Policy" "require-corp"
             "Cross-Origin-Resource-Policy" "same-origin"
             "X-Content-Type-Options" "nosniff"
             "X-Frame-Options" "SAMEORIGIN"})))

(defrecord EventStreamBody [input]
  java.io.Closeable
  (close [_] (.close ^java.io.InputStream input))
  protocols/StreamableResponseBody
  (write-body-to-stream [_ _ output]
    (try
      (let [buffer (byte-array 4096)]
        (loop []
          (let [n (.read ^java.io.InputStream input buffer)]
            (when (pos? n)
              (.write ^java.io.OutputStream output buffer 0 n)
              (.flush ^java.io.OutputStream output)
              (recur)))))
      (finally (.close ^java.io.InputStream input) (.close ^java.io.OutputStream output)))))

(defn event-stream
  "A bounded streaming Ring body, independent of any server's channel API.
  Closing the response body cancels the producer and releases its pipe."
  ([start! payload] (event-stream start! payload {:done-event :chat/done}))
  ([start! payload {:keys [done-event]}]
  (let [cancel (atom nil) closed? (atom false)
        input (proxy [PipedInputStream] [16384]
                (close []
                  (when (compare-and-set! closed? false true)
                    (when-let [cancel! @cancel] (cancel!)))
                  ;; A typed `this` keeps the super call reflection-free for
                  ;; the compiled host, which has no reflection metadata.
                  (let [^PipedInputStream this this] (proxy-super close))))
        output (PipedOutputStream. input)
        emit! (fn [event]
                (locking output
                  (.write output (.getBytes (str "data: " (json/write-str (json-data event)) "\n\n") "UTF-8"))
                  (.flush output)))
        done! (fn [result]
                (try (when done-event (emit! {:type done-event :result result}))
                     (catch IOException _) (finally (.close output))))]
    (try
      (let [{cancel! :cancel!} (start! payload emit! done!)]
        (reset! cancel cancel!)
        (when (and @closed? cancel!) (cancel!))
        {:status 200 :headers {"Content-Type" "text/event-stream; charset=utf-8"
                               "Cache-Control" "no-cache, no-transform" "X-Accel-Buffering" "no"}
         :body (->EventStreamBody input)})
      (catch Exception error (.close input) (.close output) (throw error))))))

(def operations
  {"/api/event-subscribers" :event-subscriber "/api/photometry" :photometry "/api/calibration" :calibration
   "/api/fog-calibration" :fog-calibration "/api/venue-surface" :venue-surface
   "/api/sensors/audience-zone" :sensor-audience-zone
   "/api/command" :command "/api/spatial/cues" :spatial-cue "/api/definition" :definition "/api/rig" :rig
   "/api/aim-path" :aim-path "/api/surface-aim" :surface-aim
   "/api/lighting-scene" :lighting-scene "/api/personality" :personality
   "/api/audio/returns/configure" :audio-return-configure
   "/api/composition" :composition "/api/composition/append" :composition-append "/api/composition/cards" :composition-cards "/api/composition/step" :composition-step "/api/composition/capture" :composition-capture "/api/composition/run" :composition-run
   "/api/composition/stop" :composition-stop "/api/import" :import "/api/auto" :auto "/api/auto/plan" :auto-plan
   "/api/response" :response "/api/response/release" :response-release
   "/api/response/delete" :response-delete "/api/page/generate" :page-generate "/api/settings" :settings
   "/api/variable-block" :variable-block "/api/agent-goal" :agent-goal
   "/api/modulation/bind" :modulation-bind "/api/modulation/unbind" :modulation-unbind
   "/api/modulation/start" :modulation-start "/api/modulation/stop" :modulation-stop
   "/api/modulation/hold" :modulation-hold "/api/modulation/resume" :modulation-resume
   "/api/materials" :material-edit
   "/api/modulation/cue" :modulation-cue "/api/waveforms/publish" :waveform
   "/api/patch/save" :patch-save "/api/patch/enabled" :patch-enabled
   "/api/video-mapping" :video-mapping})

(defn- not-found [_] (data-response 404 {:message "Route not found"}))

(defn- ok [value] (data-response 200 value))

(defn- acknowledgement [result]
  (data-response (if (= :rejected (:status result)) 422 200) result))

(defn- available
  "Install an optional service at router construction. Some endpoints are
  available only when their service is configured."
  [service unavailable-message handler]
  (cond service handler
        unavailable-message (constantly (data-response 503 {:message unavailable-message}))
        :else not-found))

(defn- await-acknowledgement
  ([reply] (await-acknowledgement reply nil))
  ([reply receipt-id]
   ;; A pending reply names the client's receipt, which the projection
   ;; settles later (#811).
   (acknowledgement (deref reply 5000 (cond-> {:status :pending :message "Command remains queued"}
                                        (string? receipt-id) (assoc :receipt-id receipt-id))))))

(def issuer-operations
  "Operations whose :source names who issued them, which decides human
  override precedence, agent limits and who owns a scheduled event, a held
  launch or a connected surface. Elsewhere :source is request data, such as
  definition text or a video source. Goals (#857) join them, so a client
  cannot claim the REPL, an agent or automation as a goal's author."
  #{:command :auto :auto-plan :settings :lighting-scene :agent-goal})

(def ^:private agent-claim-operations
  "Issuer operations on which a client may choose agent limits (#903),
  including an auto plan edit (#217), which then counts as an agent's and is
  withdrawn by Stop auto. A goal keeps the listener's own author: Studio
  speaks as the web operator whatever it claims (#857)."
  #{:command :auto :auto-plan :settings :lighting-scene})

(defn listener-source
  "The source this listener assigns to a request: every HTTP client speaks as
  the web operator surface. A client's own :adapter and any other field are
  ignored, so it cannot claim to be the REPL, auto, a controller or a device's
  connection. Its :session-id is kept as the tab's label (heartbeat lease, held
  launches, its own cancels); it confers no adapter rights.

  The one exception gives rights up (#903): on an operation in
  agent-claim-operations, a client claiming {:adapter \"agent\"} becomes
  {:adapter :agent :session-id \"http/<session>\"} and is held to agent limits.
  The prefix keeps it apart from tool-call conversations; without a usable
  session it owns nothing past this request."
  ([json-params] (listener-source json-params nil))
  ([json-params operation]
   (let [session (get-in json-params [:source :session-id])
         session (when (and (string? session) (<= 1 (count session) 128)) session)]
     (if (and (agent-claim-operations operation) (agent-claim? json-params))
       {:adapter :agent :session-id (str "http/" (or session (random-uuid)))}
       (cond-> {:adapter :web} session (assoc :session-id session))))))

(defn- submit-handler [submit! heartbeat! operation]
  (fn [{:keys [json-params]}]
    (heartbeat! (get-in json-params [:source :session-id]))
    (let [payload (cond-> json-params
                    (issuer-operations operation) (assoc :source (listener-source json-params operation))
                    (and (= operation :command) (= :page/put (:op json-params))
                         (vector? (get-in json-params [:page :cells])))
                    (update-in [:page :cells] #(into {} (map (fn [{:keys [x y cue-id]}] [[x y] cue-id])) %))
                    (and (= operation :definition) (contains? json-params :source))
                    (assoc :definition (data/read-edn (:source json-params)))
                    (#{:definition :composition-run} operation)
                    (assoc :origin (listener-source json-params)))]
      (await-acknowledgement (submit! operation payload) (:receipt-id payload)))))

(defn- agent-launch-budget-handler [submit!]
  (fn [{:keys [json-params] :as request}]
    (let [authority (access/operator-authority request)
          {:keys [runtime-id expected-epoch expected-launches-per-beat launches-per-beat]} json-params]
      (cond
        (nil? authority)
        (acknowledgement {:status :rejected :code :operator-required
                          :message "The agent launch budget requires a trusted operator"})

        (not (and (string? runtime-id) (not (str/blank? runtime-id)) (nat-int? expected-epoch)
                  (launch-budget/valid-limit? expected-launches-per-beat) (launch-budget/valid-limit? launches-per-beat)))
        (acknowledgement {:status :rejected :code :invalid-agent-launch-budget
                          :message "Share the current show identity, configured limit and requested launch limit"})

        :else
        (await-acknowledgement
         (submit! {:scope launch-budget/settings-scope :values {:launches-per-beat launches-per-beat}
                   :runtime-id runtime-id :expected-epoch expected-epoch :expected-launches-per-beat expected-launches-per-beat
                   :source (listener-source json-params)}
                  authority))))))

(def ^:private history-operations #{:history/undo :history/redo :history/select})

(def ^:private history-ack-timeout-ms 5000)

(defn- history-handler [submit-history!]
  (fn [{:keys [json-params] :as request}]
    (let [authority (access/operator-authority request)
          {:keys [op command-id runtime-id expected-epoch expected-cursor expected-history-position node-id]} json-params
          undo? (= :history/undo op)
          reject (fn [code message]
                   (acknowledgement (cond-> {:status :rejected :code code :message message}
                                      command-id (assoc :command-id command-id))))]
      (cond
        (nil? authority)
        (reject :operator-required "Edit history requires a trusted operator")

        (not (and (string? runtime-id) (nat-int? expected-epoch) (nat-int? expected-cursor)
                  (nat-int? expected-history-position)
                  (or undo? (nat-int? node-id))))
        (reject :invalid-history-command "Edit history requires a runtime, epoch, cursor, position and a node for redo or select")

        :else
        (let [command-id (if (contains? json-params :command-id) command-id (str (random-uuid)))
              payload (cond-> (assoc (select-keys json-params [:op :runtime-id :expected-epoch
                                                             :expected-cursor :expected-history-position])
                                     :command-id command-id)
                        (not undo?) (assoc :node-id node-id))
              reply (submit-history! payload (assoc authority ::operator-history/stream-outcome? true))
              result (merge {:command-id command-id :epoch expected-epoch}
                            (deref reply history-ack-timeout-ms {:status :pending :message "Command remains queued"}))]
          (if (= :pending (:status result)) (data-response 202 result) (acknowledgement result)))))))

(defn- staged-edit?
  "A staged cue edit (#477) records operator history, so it carries the
  listener's operator authority like history travel does."
  [{:keys [op] :as payload}]
  (or (= :cue-stage/edit op)
      (and (#{:gesture/begin :gesture/sample :gesture/end :gesture/cancel} op) (contains? payload :stage-id))))

(def ^:private staged-edit-keys
  [:op :stage-id :stage-sequence :param :value :command-id :control-id :gesture-id :sequence :last-sequence
   :temporary? :epoch :show-id :runtime-id])

(defn- staged-edit-handler [submit-history! heartbeat!]
  (fn [{:keys [json-params] :as request}]
    (heartbeat! (get-in json-params [:source :session-id]))
    (if-let [authority (access/operator-authority request)]
      ;; Only the edit's own fields pass; the listener assigns the source (#895).
      (let [payload (assoc (select-keys json-params staged-edit-keys) :source (listener-source json-params))]
        (await-acknowledgement (submit-history! payload (assoc authority ::operator-history/stream-outcome? true))))
      (acknowledgement {:status :rejected :code :operator-required :command-id (:command-id json-params)
                        :message "Edit history requires a trusted operator"}))))

(defn- command-handler [submit! heartbeat! submit-history! submit-staged-action!]
  (let [submit (submit-handler submit! heartbeat! :command)
        stage-action (submit-handler submit-staged-action! heartbeat! :command)
        history (available submit-history! "Operator history unavailable" (history-handler submit-history!))
        staged (available submit-history! "Operator history unavailable" (staged-edit-handler submit-history! heartbeat!))]
    (fn [request]
      (cond
        (history-operations (get-in request [:json-params :op])) (history request)
        (staged-edit? (:json-params request)) (staged request)
        (and submit-staged-action! (access/operator-authority request)
             (cue-staging/stage-actions (get-in request [:json-params :op]))) (stage-action request)
        :else (submit request)))))

(def ^:private action-envelope-keys
  "Request fields an action invocation passes to the owner besides its args."
  [:epoch :expected-epoch :show-id :runtime-id :command-id :receipt-id :source])

(defn- action-invoke-handler
  "POST /api/actions/invoke {:id :args ...envelope} (#1326): run a registry
  owner-command action through the same command path as /api/command, so
  the listener source, operator authority and owner validation are unchanged.
  Studio-only (re-frame event) actions and actions not offered to the API are
  refused."
  [command]
  (fn [{:keys [json-params] :as request}]
    (let [{:keys [id args]} json-params
          action (actions/by-id (if (string? id) (keyword id) id))
          payload (when (actions/allowed? action :api) (actions/command-for action args))]
      (cond
        (nil? action) (data-response 404 {:status :rejected :code :unknown-action :message (str "Unknown action " id)})
        (not (actions/allowed? action :api))
        (data-response 403 {:status :rejected :code :surface-refused :message (str (:title action) " is not offered to the API")})
        (:error payload) (data-response 422 {:status :rejected :code :invalid-arguments :message (:error payload)})
        ;; Only the envelope travels beside the checked args: a field the action
        ;; doesn't declare (a :destination on clear-holds) never reaches the owner.
        :else (command (assoc request :json-params (merge (select-keys json-params action-envelope-keys) payload)))))))

(defn- query-fields [request defaults]
  (reduce-kv (fn [result k v] (assoc result k (get (:query-params request) (name k) v)))
             {} defaults))

(defn- workspace-query [{:keys [query-params]}]
  (into {} (map (fn [[k v]] [(keyword k) v])) query-params))

(defn- read-action
  ([service operation message] (read-action service operation message (constantly {})))
  ([service operation message params]
   (available service message (fn [request] (ok (service operation (params request)))))))

(defn- get-routes
  [{:keys [snapshot! materials! definition! export! translation-document! heartbeat! provider-get! chat-history! patch! checkpoint!
           app-agent! fixture! rdm! audio! video! sync! section-reference! waveform! workspace! terminal! sensor! repl! calibration! photometry! fog-calibration! event-subscribers! show-identity!
           capture! live-runs! live-launcher! run-signals! parameter-frames! agent-observation! rehearsal!]}]
  (merge
   {;; The runtime, show and epoch a window binds to before it loads Studio (#669).
    "/api/identity" (available show-identity! "Show identity unavailable" (fn [_] (ok (show-identity!))))
    "/api/run-signals" (read-action run-signals! :status "Signal capture unavailable")
    "/api/run-signals/recordings" (read-action run-signals! :recordings "Signal capture unavailable")
    "/api/run-signals/summary" (read-action run-signals! :summary "Signal capture unavailable"
                                             #(query-fields % {:recording-id nil :track-id nil :from nil}))
    "/api/event-subscribers" (available event-subscribers! "Event subscribers unavailable" (fn [_] (ok (event-subscribers!))))
    "/api/fog-calibration" (available fog-calibration! "Venue calibration unavailable" (fn [_] (ok (fog-calibration!))))
    "/api/photometry" (available photometry! "Fixture photometry unavailable" (fn [_] (ok (photometry!))))
    "/api/calibration" (available calibration! "Rig calibration unavailable" (fn [_] (ok (calibration!))))
    ;; tolglow-agent-obs/1 (#849): the projection show/agent-observation returns,
    ;; as its canonical wire JSON. Read-only; base, profile and have are optional.
    "/api/agent/observation"
    (available agent-observation! "Agent observation unavailable"
               (fn [{:keys [query-params]}]
                 {:status 200 :headers {"Content-Type" "application/json; charset=utf-8" "Cache-Control" "no-store"}
                  :body (agent-observation! :observe query-params)}))
    "/api/agent/observation/page"
    (available agent-observation! "Agent observation unavailable"
               (fn [{:keys [query-params]}]
                 {:status 200 :headers {"Content-Type" "application/json; charset=utf-8" "Cache-Control" "no-store"}
                  :body (agent-observation! :page query-params)}))
    "/api/actions" (fn [_] (ok {:actions (mapv actions/describe (filter #(actions/allowed? % :api) actions/actions))}))
    "/api/state" (fn [{:keys [query-params]}]
                   (heartbeat! (get query-params "session"))
                   (ok (snapshot! query-params)))
    "/api/materials" (available materials! "Material library unavailable" (fn [_] (ok (materials!))))
    "/api/settings" (fn [_] (ok (:settings (snapshot! {}))))
    "/api/show/checkpoints" (read-action checkpoint! :status "Show checkpoints unavailable")
    "/api/definition" (fn [{:keys [query-params]}]
                        (if-let [definition (definition! (keyword (get query-params "kind" "effects"))
                                                         (keyword (get query-params "id" "")))]
                          (ok (cond-> {:source (pretty/edn definition)}
                                (= "true" (get query-params "data")) (assoc :definition definition)))
                          (data-response 404 {:message "Definition not found"})))
    "/api/export" (fn [_] {:status 200 :headers {"Content-Type" transit-type
                                                 "Content-Disposition" "attachment; filename=tolglow-show.transit"}
                           :body (export!)})
    "/api/translation/review/document"
    (available translation-document! "Translation review unavailable"
               (fn [{:keys [query-params]}]
                 (if-let [document (translation-document! (get query-params "review-id"))]
                   {:status 200 :headers {"Content-Type" transit-type "Cache-Control" "no-store"
                                          "Content-Disposition" "attachment; filename=tolglow-translated-show.transit"}
                    :body document}
                   (data-response 404 {:message "Apply the translation first"}))))
    "/api/providers" (available provider-get! "Provider service unavailable" (fn [_] (ok (provider-get!))))
    "/api/chat/history" (available chat-history! "Chat history unavailable" (fn [_] (ok (chat-history!))))
    "/api/patch" (available patch! "Routing unavailable" (fn [_] (ok (patch!))))
    "/api/application-agents" (read-action app-agent! :list "Application agents unavailable")
    "/api/application-agents/status" (read-action app-agent! :status "Application agents unavailable"
                                                 #(query-fields % {:id nil}))
    "/api/application-agents/events" (read-action app-agent! :events "Application agents unavailable"
                                                 #(query-fields % {:id nil :cursor nil}))
    "/api/fixtures" (read-action fixture! :snapshot "Fixture library unavailable")
    "/api/rdm" (read-action rdm! :status "RDM service unavailable")
    "/api/audio" (read-action audio! :status "Audio service unavailable")
    "/api/audio/inputs" (read-action audio! :inputs "Audio service unavailable")
    "/api/audio/returns/mixers" (read-action audio! :return-mixers "Audio service unavailable")
    "/api/audio/returns" (read-action audio! :return-status "Audio service unavailable")
    "/api/sync" (read-action sync! :status "Synchronization unavailable")
    "/api/capture" (read-action capture! :status "Phrase capture unavailable")
    "/api/live-runs" (read-action live-runs! :status "Run record unavailable" #(query-fields % {:limit nil}))
    ;; Parameter devices on run tracks (#625): the same projection as show/live-parameter-devices.
    "/api/live-parameter-devices" (read-action live-runs! :parameter-devices "Run record unavailable")
    ;; Shared parameter-visualization frames (#625): status, and the next frame
    ;; of a lease as PNG (204 when none is waiting; the lease is renewed; 410 when
    ;; the lease expired or ended, so the view subscribes again).
    "/api/parameter-frames" (read-action parameter-frames! :status "Parameter frames unavailable")
    "/api/parameter-frames/frame"
    (available parameter-frames! "Parameter frames unavailable"
               (fn [{:keys [query-params]}]
                 (let [lease (get query-params "lease")
                       frame (when (parameter-frames! :lease? {:lease lease})
                               (or (parameter-frames! :frame {:lease lease})
                                   (when (= "true" (get query-params "latest")) (parameter-frames! :latest {:lease lease}))
                                   ::none))]
                   (cond
                     (nil? frame) {:status 410 :headers {"Cache-Control" "no-store"} :body ""}
                     (not= ::none frame)
                     {:status 200 :body (java.io.ByteArrayInputStream. (parameter-frames/png-bytes frame))
                      :headers {"Content-Type" "image/png" "Cache-Control" "no-store"
                                "X-Frame-Key" (:key frame) "X-Frame-Sequence" (str (:sequence frame))
                                "X-Frame-Size" (str (:width frame) "x" (:height frame))}}
                     :else {:status 204 :headers {"Cache-Control" "no-store"} :body ""}))))
    ;; The cue launcher's 64 pads (#228): the same projection as show/live-launcher.
    "/api/live-launcher" (read-action live-launcher! :status "Cue launcher unavailable" #(query-fields % {:page-id nil}))
    "/api/capture/last.mid" (available capture! "Phrase capture unavailable"
                                       (fn [request]
                                         (let [id (get-in request [:query-params "take"])
                                               {:keys [filename bytes]} (capture! :smf (if (nil? id) {} {:download-id id}))]
                                           {:status 200 :body bytes
                                            :headers {"Content-Type" "audio/midi" "Cache-Control" "no-store"
                                                      "Content-Disposition" (str "attachment; filename=\"" filename "\"")}})))
    "/api/section-reference" (read-action section-reference! :status "Section reference unavailable")
    "/api/rehearsal" (read-action rehearsal! :status "Rehearsal unavailable")
    "/api/sync/ports" (read-action sync! :ports "Synchronization unavailable")
    "/api/waveforms" (read-action waveform! :registry "Waveform registry unavailable")
    "/api/sensors/stage/qr" (available sensor! "Stage invitation unavailable"
                             (fn [request]
                               (if-let [png (sensor! :stage-qr (query-fields request {:id nil}))]
                                 {:status 200 :headers {"Content-Type" "image/png" "Cache-Control" "no-store"}
                                  :body (java.io.ByteArrayInputStream. ^bytes png)}
                                 (not-found request))))
    "/api/sensors" (read-action sensor! :status "Sensor inputs unavailable")
    "/api/video" (read-action video! :status "Video mapping unavailable")
    "/api/video/syphon" (read-action video! :syphon "Video mapping unavailable")
    "/api/video/shaders" (read-action video! :shaders "Video mapping unavailable")
    ;; The projector page's frame pump (#673): wait up to `wait` ms on the
    ;; show's frame signal for a latched frame other than sequence `after`
    ;; (or a changed blackout/master gain, `gain`), then send its BGRA8 pixels
    ;; scaled by that gain; `master=ignore` sends the raw feed. 204 when
    ;; nothing changed, 404 for a source the show does not have, 503 when
    ;; too many pages already wait.
    "/api/video/next" (available video! "Video mapping unavailable"
                        (fn [request]
                          (let [{:keys [source after wait gain master]}
                                (query-fields request {:source nil :after "-1" :wait "1000" :gain nil :master "follow"})
                                id (when source (if (str/starts-with? source ":") (keyword (subs source 1)) source))
                                {:keys [status frame pixels] frame-gain :gain}
                                (when id
                                  (video! :next-frame {:source id :after (or (parse-long after) -1)
                                                       :gain-after (some-> gain parse-double)
                                                       :wait-ms (or (parse-long wait) 1000)
                                                       :follow-master? (not= "ignore" master)}))]
                            (case status
                              :frame {:status 200
                                      :headers {"Content-Type" "application/octet-stream" "Cache-Control" "no-store"
                                                "X-Frame-Width" (str (:width frame)) "X-Frame-Height" (str (:height frame))
                                                "X-Frame-Sequence" (str (:sequence frame)) "X-Frame-Gain" (str frame-gain)
                                                "Content-Length" (str (alength ^bytes pixels))
                                                "Access-Control-Expose-Headers" "X-Frame-Width, X-Frame-Height, X-Frame-Sequence, X-Frame-Gain"}
                                      ;; One write of an immutable array; a stream body
                                      ;; is copied in small chunks (about 35 ms for 640 × 360).
                                      :body pixels}
                              :busy (data-response 503 {:message "Too many video outputs are waiting" :code :video/too-many-waiters})
                              :none {:status 204 :headers {"Cache-Control" "no-store"} :body ""}
                              (data-response 404 {:message "The show has no such video source" :code :video/unknown-source})))))
    "/api/video/frame" (available video! "Video mapping unavailable"
                         (fn [request]
                           (let [{:keys [source width]} (query-fields request {:source nil :width "640"})
                                 jpeg (try (when source
                                             (video! :frame-jpeg {:source (if (str/starts-with? source ":") (keyword (subs source 1)) source)
                                                                  :max-width (max 16 (min 1920 (or (parse-long width) 640)))}))
                                           (catch clojure.lang.ExceptionInfo e
                                             (if (= :video/preview-too-large (:code (ex-data e))) ::too-large (throw e))))]
                             (cond
                               (= ::too-large jpeg) (data-response 413 {:message "The preview frame is too large to serve"
                                                                        :code :video/preview-too-large})
                               jpeg {:status 200 :headers {"Content-Type" "image/jpeg" "Cache-Control" "no-store"}
                                     :body (java.io.ByteArrayInputStream. ^bytes jpeg)}
                               :else (data-response 404 {:message "No latched frame for that source"})))))
    "/api/repl" (read-action repl! :snapshot "REPL unavailable" #(query-fields % {:session-id "main"}))
    "/api/repl/complete" (read-action repl! :complete "REPL unavailable" #(query-fields % {:session-id "main" :prefix ""}))
    "/api/repl/doc" (read-action repl! :doc "REPL unavailable" #(query-fields % {:session-id "main" :symbol ""}))
    ;; The operator's init.lua/init.vim for the Files editor's "My config" keys.
    "/api/editor/nvim-config" (fn [_]
                                (if-let [config (nvim-config/read-config)]
                                  (ok config)
                                  (data-response 404 {:message "No init.lua or init.vim in $XDG_CONFIG_HOME/nvim or ~/.config/nvim"})))
    "/api/terminal" (available terminal! "Studio terminal unavailable"
                               (fn [request]
                                 (let [args (query-fields request {:session-id nil :cursor nil})]
                                   (ok (terminal! (if (:session-id args) :read :status) args)))))}
   (into {} (for [[path op] {"/api/workspaces" :list "/api/workspaces/status" :status
                             "/api/workspaces/tree" :tree "/api/workspaces/file" :file "/api/workspaces/diff" :diff}]
              [path (read-action workspace! op nil workspace-query)]))))

(defn- post-actions
  "Each registered action gets its own literal route. Construct handlers once,
  including the chosen acknowledgement format and unavailable response."
  [prefix service respond operation-paths & [unavailable-message]]
  (into {} (for [[suffix operation] operation-paths]
             [(str prefix suffix)
              (available service unavailable-message #(respond (service operation (:json-params %))))])))

(defn- post-routes [{:keys [material-preview! variable-sources! spatial-search! submit! submit-history! submit-staged-action! heartbeat! provider-put! chat! chat-select! macro-title!
                             submit-agent-launch-budget!
                             app-agent! checkpoint! cue-variation-preview! block-assignment-query! agent-look-preview!
                             translation-review!
                             sensor! terminal! workspace! repl! repl-eval! waveform! expressive! fixture! rdm! audio! sync! section-reference!
                             capture! video! live-launcher! live-runs! run-signals! parameter-frames! rehearsal!
                             device! studio-link!]
                     :or {material-preview! materials/preview}}]
  (merge
   (into {} (for [[path op] operations]
              [path (if (= :command op) (command-handler submit! heartbeat! submit-history! submit-staged-action!)
                                      (submit-handler submit! heartbeat! op))]))
   {"/api/actions/invoke" (action-invoke-handler (command-handler submit! heartbeat! submit-history! submit-staged-action!))
    "/api/agent/launch-budget"
    (available submit-agent-launch-budget! "Agent launch budget unavailable"
               (agent-launch-budget-handler submit-agent-launch-budget!))}
   (post-actions "/api/application-agents/" app-agent! ok
                 {"configure" :configure "start" :start "cancel" :cancel} "Application agents unavailable")
   (post-actions "/api/show/checkpoints/" checkpoint! acknowledgement
                 {"restore" :restore "discard-prior" :discard-prior "dismiss-legacy" :dismiss-legacy} "Show checkpoints unavailable")
   (post-actions "/api/sensors/" sensor! acknowledgement
                 {"pair" :pair "configure" :configure "sample" :sample "arm" :arm "calibrate" :calibrate
                  "osc/start" :osc-start "osc/stop" :osc-stop
                  "stage/start" :stage-start "stage/stop" :stage-stop})
   (post-actions "/api/terminal/" terminal! ok {"open" :open "input" :input "resize" :resize "close" :close})
   (post-actions "/api/workspaces/" workspace! ok {"create" :create "write" :write "check" :check "stage" :stage})
   (post-actions "/api/repl/" repl! ok {"session" :session "scratch" :scratch "interrupt" :interrupt})
   (post-actions "/api/waveforms/" waveform! ok {"preview" :preview})
   (post-actions "/api/video/shader/" video! ok {"audition" :audition} "Video mapping unavailable")
   {"/api/video/shader/save"
    (available video! "Video mapping unavailable"
               #(await-acknowledgement (video! :save-glsl (:json-params %))))
    ;; Uniforms, size and rate as the next version, and its undo/redo (#673).
    "/api/video/shader/edit"
    (available video! "Video mapping unavailable"
               #(await-acknowledgement (video! :save-shader (:json-params %))))
    "/api/video/shader/undo"
    (available video! "Video mapping unavailable"
               #(await-acknowledgement (video! :undo-shader (:json-params %))))
    "/api/video/shader/redo"
    (available video! "Video mapping unavailable"
               #(await-acknowledgement (video! :redo-shader (:json-params %))))}
   (post-actions "/api/fixtures/" fixture! acknowledgement
                 {"search" :search "refresh" :refresh "fetch" :fetch "import" :import "publish" :publish "patch" :patch
                  "aim-check" :aim-check "aim-fit" :aim-fit})
   (post-actions "/api/rdm/" rdm! acknowledgement
                 {"connect" :connect "disconnect" :disconnect "discover" :discover "read" :read "command" :command
                  "cancel" :cancel "associate" :associate "unassociate" :unassociate "adopt" :adopt} "RDM service unavailable")
   (post-actions "/api/audio/" audio! ok {"start" :start "stop" :stop})
   (post-actions "/api/audio/returns/" audio! ok {"start" :return-start "stop" :return-stop})
   (post-actions "/api/sync/" sync! ok {"configure" :configure "start" :start "stop" :stop "source" :source "handoff" :handoff "arrange" :arrange
                                      "learn-parameter" :learn-parameter "forget-parameter" :forget-parameter})
   (post-actions "/api/section-reference/" section-reference! acknowledgement
                 {"reconnect" :reconnect "select-profile" :select-profile})
   ;; Reopen a retired MIDI controller session (#928), as show/reconnect-device! does.
   (post-actions "/api/devices/" device! acknowledgement {"reconnect" :reconnect "learn" :learn} "Device sessions unavailable")
   ;; Push Studio mode (#1415): the tab the operator touched last claims Push
   ;; intents, reports its view and actions, and acks what it ran.
   (post-actions "/api/studio/" studio-link! acknowledgement {"claim" :claim "report" :report "ack" :ack} "Studio link unavailable")
   ;; Studio uses the host's checkpoint store and returns without waiting for arming.
   (post-actions "/api/rehearsal/"
                 (when rehearsal! (fn [op request] (rehearsal! op (dissoc request :checkpoint-path :wait-ms))))
                 acknowledgement
                 {"arm" :arm "start" :start "stop" :stop "review" :review "restore" :restore} "Rehearsal unavailable")
   ;; The browser receives the capture summary; the phrase itself stays on the host.
   {"/api/capture/capture"
    (available capture! "Phrase capture unavailable"
               (fn [{:keys [json-params]}]
                 (let [{:keys [runtime-id expected-epoch]} json-params]
                   (when-not (and (string? runtime-id) (not (str/blank? runtime-id)) (nat-int? expected-epoch))
                     (throw (ex-info "Capture requires a runtime ID and expected show epoch" {:code :invalid-capture-session})))
                   (ok (dissoc (capture! :capture json-params) :phrase)))))}
   ;; setup, send and focus reach Live through the running bridge (#671, #680),
   ;; as show/setup-live-capture!, send-capture! and focus-capture! do.
   (post-actions "/api/capture/" (when capture! (fn [op payload] (dissoc (capture! op payload) :phrase))) ok
                 {"setup" :setup "send" :send "focus" :focus} "Phrase capture unavailable")
   (post-actions "/api/" sync! ok {"live" :live})
   ;; The cue launcher's Live setup and pad-clip write go through the running
   ;; Live bridge, as show/setup-live-launcher! does at the REPL (#228).
   (post-actions "/api/live-launcher/" live-launcher! ok {"setup" :setup "write-clip" :write-clip} "Cue launcher unavailable")
   ;; Mirror the run record into Live over the running bridge, configuring each
   ;; run track's parameter devices (#625), as show/sync-live-runs! does.
   (post-actions "/api/live-runs/" live-runs! ok {"sync" :sync} "Run record unavailable")
   (post-actions "/api/run-signals/" run-signals! ok {"arm" :arm "finish" :finish "cancel" :cancel}
                 "Signal capture unavailable")
   (post-actions "/api/parameter-frames/" parameter-frames! ok {"subscribe" :subscribe "unsubscribe" :unsubscribe}
                 "Parameter frames unavailable")
   {block-query-path
    (available block-assignment-query! "Block assignments unavailable" #(ok (block-assignment-query! (:json-params %))))
    review-path
    (available translation-review! "Translation review unavailable" #(ok (translation-review! (:json-params %))))
    look-preview-path
    (available agent-look-preview! "Candidate look preview unavailable" #(ok (agent-look-preview! (:json-params %))))
    "/api/cue-variations/preview"
    (available cue-variation-preview! "Cue variations unavailable" #(ok (cue-variation-preview! (:json-params %))))
    "/api/materials/preview" #(ok (material-preview! (:json-params %)))
    "/api/variable-block/sources" (available variable-sources! "Show variables unavailable" #(ok (variable-sources! (:json-params %))))
    "/api/spatial/search" (available spatial-search! "Spatial search unavailable"
                                      #(ok {:results (spatial-search! (:json-params %))}))
    "/api/repl/eval" (available repl-eval! "REPL unavailable" #(event-stream repl-eval! (:json-params %) {}))
    "/api/expressive/preview" (available expressive! "Expressive mapping preview unavailable" #(ok (expressive! (:json-params %))))
    "/api/providers" (available provider-put! "Provider service unavailable" #(ok (provider-put! (:json-params %))))
    ;; A generated title for a Studio action macro (#1326); steps are their titles.
    "/api/actions/title" (available macro-title! "Provider service unavailable"
                                    #(ok (macro-title! (get-in % [:json-params :steps]))))
    "/api/chat" (available chat! "Provider service unavailable" #(event-stream chat! (:json-params %)))
    "/api/chat/select" (available chat-select! "Chat history unavailable" #(ok (chat-select! (get-in % [:json-params :conversation-id]))))}))

;; The authenticated agent tool route (#903). Only a request the listener admitted
;; with its agent credential reaches it with agent authority; the operator's
;; credential is refused here, and the agent credential everywhere else.

(def default-agent-limits
  "Listener :agent-limits defaults. A call waits up to 5 s on the show queue, so
  each agent session may have one call in flight and all sessions together
  four; the agent credential may start 120 calls a minute. Chat bounds a run
  to 32 tool calls in the same spirit."
  {:per-session 1 :in-flight 4 :calls 120 :window-ms 60000})

(defn agent-limits
  "Validate listener :agent-limits over the defaults. :now-ms is a clock seam."
  [limits]
  (let [{:keys [per-session in-flight now-ms] :as limits} (merge default-agent-limits limits)]
    (when-not (and (every? #(pos-int? (get limits %)) [:per-session :in-flight :calls :window-ms])
                   (<= per-session in-flight) (or (nil? now-ms) (ifn? now-ms)))
      (throw (ex-info "Agent limits need positive whole :per-session <= :in-flight, :calls and :window-ms"
                      {:agent-limits (dissoc limits :now-ms)})))
    limits))

(defn- monotonic-ms [] (quot (System/nanoTime) 1000000))

(defn- agent-gate
  "Admission for agent calls: per-session and total in-flight counts and a
  sliding window of started calls. Returns {:enter! (fn [session]) :leave! ...};
  enter! answers nil when admitted or the refusal code. The lock guards only
  this bookkeeping."
  [{:keys [per-session in-flight calls window-ms now-ms] :or {now-ms monotonic-ms}}]
  (let [lock (Object.)
        state (volatile! {:sessions {} :total 0 :started clojure.lang.PersistentQueue/EMPTY})]
    {:enter! (fn [session]
               (let [now (now-ms)]
                 (locking lock
                   (let [{:keys [sessions total started]} @state
                         started (loop [q started]
                                   (if (and (seq q) (<= (+ (peek q) window-ms) now)) (recur (pop q)) q))]
                     (vswap! state assoc :started started)
                     (cond
                       (>= (get sessions session 0) per-session) :agent-session-busy
                       (>= total in-flight) :agent-in-flight-limit
                       (>= (count started) calls) :agent-call-budget
                       :else (do (vswap! state #(-> % (update-in [:sessions session] (fnil inc 0))
                                                    (update :total inc) (update :started conj now)))
                                 nil))))))
     :leave! (fn [session]
               (locking lock
                 (vswap! state #(let [n (dec (get-in % [:sessions session]))]
                                  (-> (if (pos? n) (assoc-in % [:sessions session] n) (update % :sessions dissoc session))
                                      (update :total dec))))))}))

(def ^:private agent-throttle-messages
  {:agent-session-busy "This agent session already has a call in flight"
   :agent-in-flight-limit "Too many agent calls are in flight"
   :agent-call-budget "The agent credential has used its call budget for this window"})

(def ^:private agent-label-limit 128)

(defn- agent-label [value]
  (when (and (string? value) (<= 1 (count value) agent-label-limit)) value))

(defn- agent-refusal [status code message & [extra]]
  (data-response status (merge {:status :rejected :code code :message message} extra)))

(defn- dispatch-agent-tool
  "Domain refusals raised as exceptions (a stale show epoch, an unknown group
  or variable) answer 422 with a stable :code, like a refused acknowledgement."
  [agent-tool! tool arguments metadata]
  (try (acknowledgement (agent-tool! tool arguments metadata))
       (catch clojure.lang.ExceptionInfo error
         (let [data (ex-data error)]
           (when (:http/status data) (throw error))
           (agent-refusal 422 (or (when (keyword? (:code data)) (:code data)) :tool-refused) (ex-message error)
                          {:command-id (:command-id metadata)})))))

(defn- agent-tool-call [agent-tool! declarations prefix json-params]
  (let [{:keys [tool session-id run-id command-id expected-epoch]} json-params
        arguments (get json-params :arguments {})
        declaration (get declarations tool)
        problems (when declaration (agent/validate-arguments (:parameters declaration) arguments))
        labels (map #(get json-params %) [:session-id :run-id :command-id])]
    (cond
      (nil? declaration)
      (agent-refusal 422 :unknown-tool "Tool is not declared for agents" {:tool tool})

      (seq problems)
      (agent-refusal 422 :invalid-tool-call "Tool arguments do not match the declared schema" {:errors problems})

      (not (every? #(or (nil? %) (agent-label %)) labels))
      (agent-refusal 422 :invalid-tool-call "Session, run and command IDs are text of 1 to 128 characters")

      (not (or (nil? expected-epoch) (nat-int? expected-epoch)))
      (agent-refusal 422 :invalid-tool-call "expected-epoch is a show epoch number")

      :else
      ;; The listener names the agent: its session falls under the credential's
      ;; prefix, so it owns only what it posted itself through this route.
      (let [session (str prefix (or session-id "agent"))]
        (dispatch-agent-tool agent-tool! tool arguments
                             (cond-> {:conversation-id session :run-id (or run-id (str (random-uuid)))
                                      :command-id (str session "/" (or command-id (random-uuid)))}
                               expected-epoch (assoc :expected-epoch expected-epoch)))))))

(defn- agent-tool-routes [{:keys [agent-tool! agent-tools] limits :agent-limits
                           :or {agent-tools agent/default-tools}}]
  (let [declarations (into {} (map (juxt :name identity)) agent-tools)
        {:keys [window-ms] :as limits} (agent-limits limits)
        {:keys [enter! leave!]} (agent-gate limits)
        guarded (fn [respond]
                  (available agent-tool! "Agent tools unavailable"
                             (fn [request]
                               (if-let [{:keys [session-prefix credential]} (access/agent-authority request)]
                                 (respond session-prefix (assoc request ::agent-credential credential))
                                 (agent-refusal 403 :agent-credential-required
                                                "The agent tool route requires the listener's agent credential")))))
        ;; Every call counts, invalid ones too, before it can wait on the show.
        throttled (fn [prefix {:keys [json-params] ::keys [agent-credential]}]
                    (let [label (get json-params :session-id)
                          session (str prefix (if (agent-label label) label "agent"))]
                      ;; Studio and the REPL list the sessions that used the credential (#930).
                      (some-> agent-credential (credential/record-call! session))
                      (if-let [code (enter! session)]
                        (cond-> (agent-refusal 429 code (agent-throttle-messages code))
                          (= code :agent-call-budget)
                          (assoc-in [:headers "Retry-After"] (str (max 1 (quot (+ window-ms 999) 1000)))))
                        (try (agent-tool-call agent-tool! declarations prefix json-params)
                             (finally (leave! session))))))]
    {:get (guarded (fn [_ _] (ok {:tools agent-tools})))
     :post (wrap-api-body (guarded throttled))}))

(defn- studio-page [_]
  (-> (response/resource-response "studio/index.html")
      (response/header "Cache-Control" "no-cache")
      (response/content-type "text/html; charset=utf-8")))

(defn- asset [{:keys [uri] :as request}]
  (or (when-not (re-find #"(?:^|/)\.\.(?:/|$)|%" uri)
        (some-> (response/resource-response (subs uri 1) {:index-files? false})
                (response/header "Cache-Control" "no-cache")))
      (not-found request)))

(defn- read-methods [handler] {:get handler :head (wrap-head handler)})

(defn- method-not-allowed [request]
  (let [allowed (->> (:result (ring/get-match request)) (keep (fn [[method endpoint]] (when endpoint (str/upper-case (name method))))))]
    (response/header (data-response 405 {:message "Method not allowed"}) "Allow" (str/join ", " (sort allowed)))))

(defn- routes [services]
  (let [gets (into {} (map (fn [[path handler]] [path (read-methods handler)])) (get-routes services))
        posts (into {} (map (fn [[path handler]] [path {:post (wrap-api-body handler)}])) (post-routes services))
        stream (:state-stream! services)
        media (available (:airplay-media services) nil (:airplay-media services))
        route-table (into (mapv (fn [[path data]] [path (merge data (read-methods studio-page))]) pages/routes)
                          (concat [["/studio/*path" (read-methods asset)] ["/gpu/*path" (read-methods asset)]
                                   ["/api/compute/stream" {:get (available (:compute-stream! services) "Compute unavailable" (:compute-stream! services))}]
                                   ["/api/debug/events" {:name :api/debug-events
                                                         :get (available (:debug-stream! services) "Debug stream unavailable" (:debug-stream! services))}]
                                   ["/api/agent/observation/stream"
                                    {:get (available (:agent-observation-stream! services) "Observation stream unavailable"
                                                     (:agent-observation-stream! services))}]
                                   ["/api/preview/airplay/interfaces"
                                    {:get (available (:airplay-interfaces services) "Preview receiver unavailable"
                                                     (fn [_] (ok ((:airplay-interfaces services)))))}]
                                   ["/api/preview/airplay/start"
                                    {:post (wrap-api-body (available (:airplay-start! services) "Preview receiver unavailable"
                                                                    #(ok ((:airplay-start! services) (:json-params %)))))}]
                                   ["/api/preview/airplay/stop"
                                    {:post (wrap-api-body (available (:airplay-stop! services) "Preview receiver unavailable"
                                                                    #(ok ((:airplay-stop! services) (:json-params %)))))}]
                                   ["/api/preview/airplay/watch/:token/:file" {:get media :head media}]
                                   ["/api/preview/airplay/:writer/:file"
                                    {:put (available (:airplay-publish! services) "Preview receiver unavailable"
                                                     (:airplay-publish! services))}]
                                   ["/api/state/stream" {:get (available stream "State stream unavailable" stream)}]
                                   [access/agent-tool-path (agent-tool-routes services)]
                                   ;; Operator only: the agent credential reaches nothing but the tool route.
                                   ["/api/agent/credential"
                                    (read-methods (available (:agent-credential services) "Agent credential unavailable"
                                                             (fn [_] (ok (credential/status (:agent-credential services))))))]
                                   ["/api/agent/credential/revoke"
                                    {:post (wrap-api-body (available (:agent-credential services) "Agent credential unavailable"
                                                                     (fn [_] (ok (credential/revoke! (:agent-credential services))))))}]]
                                  (merge-with merge gets posts)))]
    (ring/ring-handler
     (ring/router route-table {::ring/default-options-endpoint nil})
     (ring/create-default-handler {:not-found not-found :method-not-allowed method-not-allowed}))))

(defn- wrap-query-params [handler]
  ;; POST bodies belong to the route's bounded JSON/Transit reader. Ring's
  ;; form middleware eagerly slurps urlencoded bodies ahead of that limit.
  (fn [request] (handler (assoc-query-params request "UTF-8"))))

(defn app
  "Construct a Ring handler from owned application services. No server starts."
  [services]
  (-> (routes services)
      wrap-query-params
      wrap-same-origin
      (wrap-content-type {:mime-types {"wasm" "application/wasm" "woff2" "font/woff2" "js" "text/javascript" "mjs" "text/javascript"}})
      wrap-errors
      wrap-response-format
      wrap-isolation))

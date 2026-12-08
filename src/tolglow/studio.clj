(ns tolglow.studio
  "Ring bindings for an existing Tolglow show. The web server and browser
  projections are acquired only when this adapter is attached."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [ring.adapter.jetty :as jetty]
            [tolglow.agent-observation :as agent-observation]
            [tolglow.studio.agent-credential :as credential]
            [tolglow.studio.access :as access]
            [tolglow.show :as show]
            [tolglow.show.preview :as preview]
            [tolglow.signal-tracks.session :as run-signals]
            [tolglow.spatial.targets :as targets]
            [tolglow.effects.faults :as faults]
            [tolglow.effects.material-design :as materials]
            [tolglow.effects.variable-edit :as variable-edit]
            [tolglow.connections :as connections]
            [tolglow.preview.airplay :as airplay]
            [tolglow.visualization.cue-pads :as cue-pads]
            [tolglow.agents :as agents]
            [tolglow.rig.calibration :as calibration]
            [tolglow.rig.translation-review :as translation-review]
            [tolglow.rig.venue-scan :as venue-scan]
            [tolglow.rig.reflectance :as reflectance]
            [tolglow.rig.photometry :as photometry]
            [tolglow.rig.fog-calibration :as fog-scan]
            [tolglow.studio.debug-stream :as debug-stream]
            [tolglow.studio.logging :as studio-logging]
            [tolglow.studio.observation-stream :as observation-stream]
            [tolglow.development :as development]
            [tolglow.development.workspace :as workspace]
            [tolglow.development.agents :as app-agents]
            [tolglow.development.shell :as shell]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.studio.projection :as projection]
            [tolglow.sensors.osc :as sensor-osc]
            [tolglow.studio.state-stream :as state-stream]
            [tolglow.timeline :as timeline]
            [tolglow.rehearsal.session :as rehearsal-session]
            [tolglow.render.workers :as workers]
            [tolglow.observations :as observations]
            [tolglow.studio.web :as web])
  (:import [org.eclipse.jetty.server NetworkConnector]))

(defn stream-view
  "Common Studio fields for a committed show state. A client leases spatial
  signals or membership separately through the state stream's query controls."
  [runtime state]
  (let [view (dissoc (show/project-snapshot runtime state) :spatial)
        results (filterv #(= (:show-id view) (get-in % [:identity :show-id])) (:checkpoint-results state))
        rig-results (filterv #(= (:show-id view) (get-in % [:identity :show-id])) (:rig-edit-results state))]
    (cond-> view
      (seq results) (assoc :checkpoint-results results)
      (seq (:staged-command-outcomes state)) (assoc :staged-command-outcomes (:staged-command-outcomes state))
      ;; Receipts of rig saves Studio was told are pending (#811).
      (seq rig-results) (assoc :rig-edit-results rig-results))))

(defn- observe-connections-status! [runtime invalidate!]
  (let [stop-connections! (connections/observe-status! (:connections runtime) invalidate!)
        stop-capture! (show/observe-capture-status! runtime invalidate!)]
    (fn []
      (try (stop-connections!)
           (finally (when stop-capture! (stop-capture!)))))))

(defn- bind! [runtime id]
  (show/attach-observer! runtime id
    (fn []
      (let [debug (debug-stream/create (:id runtime) #(deref (:state runtime)))
            observations-feed (observation-stream/create #(deref (:state runtime))
                                                         (partial show/agent-observation runtime))
            stream (state-stream/create #(stream-view runtime %) #(show/heartbeat! runtime %)
                     {:frame-rate (:frame-rate runtime) :runtime-id (:id runtime)
                      :get-graph #(show/reactions runtime)
                      :scoped-queries {observations/demand-query observations/scope-query}
                      :release-query! (partial observations/drop-provider! (:browser-observations runtime))
                      :observation! (fn [producer message]
                                      (observations/accept! (:browser-observations runtime) (:model @(:state runtime))
                                                            producer message))
                      :surfaces {observations/demand-query
                                 (partial observations/provider-lease (:browser-observations runtime) #(:model @(:state runtime)))
                                 :development/task-events #(app-agents/event-source (get-in runtime [:development :app-agents]) %)
                                 :development/terminal-output #(shell/output-source (get-in runtime [:development :shell]) %)
                                 :room/pixels preview/diffuser-sampler
                                 :development/workspace
                                 (fn [[_ id & extra]]
                                   (workspace/status-source (get-in runtime [:development :workspaces])
                                                            (when (empty? extra) id)))
                                 ;; Sampled on the stream worker from each committed state.
                                 timeline/query-id
                                 (fn [[_ request]]
                                   (let [request (if (= timeline/follow-options request) request (timeline/options request))]
                                     {:sample! #(show/timeline runtime % request)}))
                                 cue-pads/query-id (cue-pads/studio-surface (:cue-pad-previews runtime))
                                 run-signals/query-id (partial run-signals/studio-surface runtime)}
                      :client-fault! #(faults/offer! (:effect-logs runtime) [%])
                      :observe-status! (partial observe-connections-status! runtime)
                      :capture-status (fn []
                                        (let [status (connections/status-at-commit (:connections runtime))
                                              capture (show/capture-projection-at-commit runtime)]
                                          (fn [committed]
                                            (when-let [view (status committed)]
                                              (let [capture-view (when capture (capture committed))]
                                                (assoc view :section-reference (show/section-reference-status runtime committed)
                                                            :capture capture-view
                                                            :last-capture (:last capture-view)))))))})
            compute (workers/create (get-in runtime [:compute :pool]) (System/getenv "TOLGLOW_COMPUTE_TOKEN")
                                    {:guest-bridge (System/getenv "TOLGLOW_AUDIENCE_COMPUTE_TOKEN")
                                     :verification (keyword (or (System/getenv "TOLGLOW_AUDIENCE_VERIFICATION") "full"))})
            projections (projection/create)
            receiver (airplay/create)]
        (state-stream/publish! stream @(:state runtime))
        ;; Lease after fallible setup. Studio projections read exact response
        ;; inputs only while a client is connected.
        (let [release-response-samples (show/lease-response-samples! runtime #(boolean (seq @(:clients stream))))]
          {:compute-stream compute :debug-stream debug :state-stream stream :observation-stream observations-feed
           :browser-projections projections :airplay receiver
           :frame! (fn [state]
                     (state-stream/publish! stream state)
                     (observation-stream/committed! observations-feed state))
           :tracing? #(debug-stream/observing? debug)
           :events! (fn [time events matches trace]
                      (debug-stream/commit! debug time events matches trace)
                      (observation-stream/events! observations-feed events))
           :close! (fn [] (release-response-samples) (workers/close! compute) (debug-stream/close! debug)
                     (observation-stream/close! observations-feed)
                     (state-stream/close! stream) (projection/clear! projections) (airplay/close! receiver))})))))

(defn browser-snapshot
  "Bound preview values. Delta clients receive versioned, exact-base envelopes;
  inspection requests can retrieve a complete or authoring-conditional view."
  ([runtime query] (browser-snapshot runtime query #(bind! runtime :studio)))
  ([runtime query bindings!]
  (let [view (show/snapshot runtime)
        partial? (and (= (:runtime-id view) (get query "runtime-id"))
                      (= (str (:epoch view)) (get query "epoch"))
                      (= (str (:revision view)) (get query "revision")))]
    (cond
      (= "delta-v1" (get query "projection"))
      (projection/project! (:browser-projections (bindings!)) view (get query "base"))
      partial?
      (assoc (select-keys view [:runtime-id :show-id :epoch :revision :time-ms :frame-number :transport
                                :instances :groups :effect-group-channels :control-surfaces :effect-selection
                                :output :status :auto :compositions :modulation :patch
                                :agent-rate-limits :agent-event-limits :agent-launches-per-beat]) :partial? true)
      :else view))))

(defn client-faults
  "Recent browser event and subscription failures across the attached Studio servers."
  [runtime]
  (->> (vals @(:observers runtime))
       (keep #(get-in % [:state-stream :client-faults])) (mapcat deref)
       (sort-by :at) (take-last 64) vec))

(defn query-sampling
  "How each attached Studio server samples its query surfaces (timeline, pad
  previews, development sources), one map per server: totals of completed, failed,
  late, skipped and :busy samples, the sampler threads in use, and for each
  leased surface its counts, whether a sample is in flight and the :stale
  marker Studio shows while that query's sampling is behind.
  (tolglow.studio/query-sampling runtime)"
  [runtime]
  (into [] (keep #(some-> (:state-stream %) state-stream/sampling-status)) (vals @(:observers runtime))))

(def ^:private checkpoint-wait-ms 5000)

(defn- checkpoint-action! [runtime action payload]
  (try
    (let [current-id (get-in @(:state runtime) [:model :show-id])
          identity (cond-> (select-keys payload [:runtime-id :show-id :epoch])
                     (and (::web/text-checkpoint-id? payload) (= (:show-id payload) (web/json-data current-id)))
                     (assoc :show-id current-id))]
      (case action
        :status (let [status (select-keys (show/recovery-status runtime)
                                          [:runtime-id :show-id :epoch :checkpoints :enabled? :folder :timeline])]
                  (cond-> status
                    (get-in status [:timeline :last-error])
                    (update :timeline #(-> % (dissoc :last-error) (assoc :capture-error? true)))))
        :restore
        (let [kind (case (:kind payload)
                     (:recovery "recovery") :recovery
                     (:named "named") :named
                     (:prior "prior") :prior
                     (:legacy "legacy") :legacy
                     (:legacy-prior "legacy-prior") :legacy-prior
                     (:timeline "timeline") :timeline
                     (throw (ex-info "Unknown show checkpoint kind" {})))
              receipt-id (str (random-uuid))]
          (deref (if (= :timeline kind)
                   (show/load-timeline-checkpoint! runtime (:checkpoint-id payload) identity receipt-id)
                   (show/load-latest-show! runtime kind identity receipt-id))
                 checkpoint-wait-ms
                 {:status :pending :receipt-id receipt-id :message "Restore remains queued"}))
        :discard-prior
        (if (show/discard-prior-recovery! runtime identity)
          {:status :accepted}
          {:status :rejected :message "Previous session checkpoint is unavailable"})
        :dismiss-legacy
        (if (show/dismiss-legacy-recovery! runtime identity)
          {:status :accepted}
          {:status :rejected :message "The checkpoint from before the update is no longer offered"})))
    (catch clojure.lang.ExceptionInfo error
      (let [code (:code (ex-data error))]
        (if (#{:legacy-busy :legacy-resolved :legacy-unavailable :show-stopped
               :timeline-unavailable} code)
          {:status :rejected :code code :message (ex-message error)}
          (throw error))))
    (catch java.io.IOException error
      (throw (ex-info "Could not access the show checkpoint" {:code :checkpoint-io} error)))))

(defn- bounded-param [query k pattern]
  (let [v (get query k)]
    (when (some? v)
      (when-not (and (string? v) (<= (count v) 2048) (re-matches pattern v))
        (throw (ex-info (str "Invalid " k) {:parameter k})))
      v)))

(defn- agent-observation-options [query]
  {:session (bounded-param query "session" #"[A-Za-z0-9][A-Za-z0-9_.:/+-]{0,63}")
   :profile (bounded-param query "profile" #"tick|compact|full")
   :base (bounded-param query "base" #"[A-Za-z0-9-]{1,64}")})

(defn agent-observation-response
  "Wire JSON for /api/agent/observation and its /page: the same projection as
  show/agent-observation and show/agent-observation-page."
  [runtime op query]
  (let [options (agent-observation-options query)]
    (case op
      :observe
      (let [have (some-> (bounded-param query "have" #"sha256:[0-9a-f]{16}(,sha256:[0-9a-f]{16}){0,7}") (str/split #","))]
        (agent-observation/encode
         (show/agent-observation runtime (assoc options :have have))))
      :page
      (let [path (or (bounded-param query "path" #"[a-z_]+(\.[a-z_]+)?") (throw (ex-info "Missing path" {})))
            number #(some-> (bounded-param query % #"[0-9]{1,6}") parse-long)]
        (agent-observation/canonical-json
         (show/agent-observation-page runtime (str/split path #"\.")
                                      (cond-> options
                                        (number "offset") (assoc :offset (number "offset"))
                                        (number "limit") (assoc :limit (number "limit")))))))))

(defn handler
  "Create the portable Ring application for this explicitly owned runtime.
  Listener options may set :agent-limits for the agent tool route (#903); see
  tolglow.studio.web/default-agent-limits."
  ([runtime] (handler runtime (bind! runtime :studio)))
  ([runtime bindings] (handler runtime bindings {}))
  ([runtime bindings {:keys [agent-limits agent-credential]}]
   (web/app {:agent-limits agent-limits
            ;; The listener's revocable agent credential (#930), when it has one.
            :agent-credential agent-credential
            :snapshot! #(browser-snapshot runtime % (constantly bindings))
            :airplay-interfaces airplay/interfaces
            :airplay-media (partial airplay/studio-media (:airplay bindings))
            :airplay-start! #(do (show/require-devices! runtime :airplay-start)
                                 (airplay/start! (:airplay bindings) (:address %)))
            :airplay-stop! #(airplay/stop! (:airplay bindings) (:writer %))
            :airplay-publish! (fn [{:keys [path-params body]}]
                                (airplay/publish! (:airplay bindings) (:writer path-params) (:file path-params) body))
            :materials! #(materials/inventory (:model @(:state runtime)))
            :material-preview! #(materials/preview % (show/variables runtime))
            :variable-sources! (fn [{:keys [query readable?] :as opts}]
                                 (let [vars (if readable? (show/variables runtime)
                                              (get-in @(:state runtime) [:model :variables]))]
                                   (variable-edit/sources vars query opts)))
            :spatial-search! #(targets/search (:model @(:state runtime)) %)
            :event-subscribers! #(subscribers/catalog (:model @(:state runtime)))
            :compute-stream! #(workers/response (:compute-stream bindings) %)
            :debug-stream! #(debug-stream/response (:debug-stream bindings) %)
            :state-stream! #(state-stream/response (:state-stream bindings) %)
            :definition! (fn [kind id]
                           (let [definitions (get-in @(:state runtime) [:model :registry kind])]
                             (or (get definitions id)
                                 (when (keyword? id) (get definitions (subs (str id) 1))))))
            :agent-observation! (partial agent-observation-response runtime)
            :agent-look-preview! (fn [{:keys [runtime-id expected-epoch] :as request}]
                                   (when (and runtime-id (not= runtime-id (:id runtime)))
                                     (throw (ex-info "Show session changed" {:http/status 409})))
                                   (show/dispatch-tool! runtime "preview_look" (dissoc request :runtime-id :expected-epoch)
                                                        {:expected-epoch expected-epoch}))
            :agent-observation-stream! #(observation-stream/response (:observation-stream bindings) % agent-observation-options)
            :export! #(show/export-show-source runtime)
            :checkpoint! (partial checkpoint-action! runtime)
            :show-identity! #(let [model (:model @(:state runtime))]
                               {:runtime-id (:id runtime) :show-id (:show-id model) :epoch (:epoch model)})
            :fog-calibration! #(let [model (:model @(:state runtime))]
                                 {:runtime-id (:id runtime) :epoch (:epoch model)
                                  :fixtures (fog-scan/fixtures model)
                                  :session (some-> (fog-scan/current model) (select-keys [:session-id :fixture-id :fit]))})
            :photometry! #(let [model (:model @(:state runtime))]
                            {:runtime-id (:id runtime) :epoch (:epoch model)
                             :output-capable? (boolean (and (:independent-output? runtime) (get-in runtime [:sink :send!])))
                             :receivers (reflectance/receivers (:rig model))
                             :fixtures (photometry/fixtures model)})
            :calibration! #(let [model (:model @(:state runtime))]
                             {:runtime-id (:id runtime) :epoch (:epoch model) :show-id (:show-id model)
                              :physical-now-ms ((:now-ms (:publisher runtime)))
                              :saved-surfaces (venue-scan/saved (:rig model))
                              :output-capable? (boolean (and (:independent-output? runtime) (get-in runtime [:sink :send!])))
                              :fixtures (mapv (fn [f] (select-keys f [:id :name :calibration :position :rotation-deg])) (get-in model [:rig :fixtures]))
                              :session (when-let [scan (calibration/current model)]
                                         (-> scan (dissoc :observations :receipts :base-rig :original-rig)
                                             (assoc :observation-count (count (:observations scan))
                                                    :receipt-count (count (:receipts scan)))))})
            :submit! (fn [operation payload]
                       (if (= :command operation) (run-signals/submit! runtime payload)
                           (show/submit! runtime operation payload)))
            :submit-history! #(show/submit! runtime :command %1 %2)
            :submit-agent-launch-budget! #(show/submit! runtime :settings %1 %2)
            :submit-staged-action! (fn [_ payload] (show/submit-staged-action! runtime payload))
            :heartbeat! #(show/heartbeat! runtime %)
            :provider-get! #(agents/public-config (show/agent-manager runtime))
            :provider-put! #(agents/configure! (show/agent-manager runtime) %)
            :chat-history! #(agents/history (show/agent-manager runtime))
            :chat-select! #(agents/select-conversation! (show/agent-manager runtime) %)
            :macro-title! #(agents/macro-title! (show/agent-manager runtime) %)
            :fixture! #(show/fixture-action! runtime %1 %2)
            :rdm! #(show/rdm-action! runtime %1 %2)
            :sync! #(show/sync-action! runtime %1 %2)
            :capture! #(show/capture-action! runtime %1 %2)
            :live-runs! #(show/live-runs-action! runtime %1 %2)
            :run-signals! (partial run-signals/action! runtime)
            :parameter-frames! #(show/parameter-frames-action! runtime %1 %2)
            :live-launcher! #(show/live-launcher-action! runtime %1 %2)
            :section-reference! (fn [op payload]
                                  (case op
                                    :status (show/section-reference-status runtime)
                                    :select-profile (show/select-section-profile! runtime payload)
                                    :reconnect (show/reconnect-section-reference! runtime payload)))
            :device! (fn [op payload] (case op
                                        :reconnect (show/reconnect-device! runtime payload)
                                        ;; Learn a Push button for a binding (#1326).
                                        :learn (show/controller-learn! runtime payload)))
            ;; The Push Studio mode's link to the tab the operator uses (#1415).
            :studio-link! (fn [op payload] (case op
                                             :claim (show/studio-claim! runtime payload)
                                             :report (show/studio-report! runtime payload)
                                             :ack (show/studio-ack! runtime payload)))
            :waveform! #(show/waveform-action! runtime %1 %2)
            ;; Arm, start, stop and review a Room rehearsal (#670), as tolglow.rehearsal.session does at the REPL.
            :rehearsal! #(rehearsal-session/action! runtime %1 %2)
            :expressive! (partial show/expressive-preview runtime)
            :cue-variation-preview! (partial show/cue-variation-preview runtime)
            :block-assignment-query! (partial show/block-assignment-query runtime)
            ;; Plan, review and edit a translation (#889), as tolglow.rig.translation-review does at the REPL.
            :translation-review! (partial translation-review/request runtime)
            :translation-document! (partial translation-review/document runtime)
            :patch! #(:patch (show/snapshot runtime))
            :repl! #(show/repl-action! runtime %1 %2)
            :repl-eval! #(show/repl-eval! runtime %1 %2 %3)
            :workspace! #(show/application-operation! runtime development/operation! %1 %2)
            :terminal! #(show/application-operation! runtime development/terminal-operation! %1 %2)
            :app-agent! #(show/application-operation! runtime development/app-agent-operation! %1 %2)
            ;; Studio has no recording picker: a :file replay (#675) names a
            ;; path on this machine, so only the REPL may start one.
            :audio! (fn [op payload]
                      (when (and (= :start op) (map? payload) (or (contains? payload :file) (contains? payload "file")))
                        (throw (ex-info "Replay a recording from the REPL (tolglow.stems/replay-file!), not from Studio"
                                        {:audio/error :invalid-config})))
                      (show/audio-action! runtime op payload))
            :video! #(show/video-action! runtime %1 %2)
            :sensor! (fn [op payload]
                       (show/sensor-action! runtime op
                         (if (= op :sample) (sensor-osc/decode-json (json/write-str (web/json-data (dissoc payload :runtime-id :expected-epoch)))) payload)))
            ;; The authenticated agent tool route (#903) uses the same tool
            ;; boundary as Chat; the listener supplies the agent's identity.
            :agent-tool! #(show/dispatch-tool! runtime %1 %2 %3)
            :chat! (fn [payload emit! done!]
                     (show/start-chat! runtime payload {:emit! emit! :done! done!}))})))

(defn agent-credential
  "Read the agent credential of a listener returned by `listen!` (#930): whether
  one is configured, whether it was revoked, and the HTTP agent sessions that
  called `/api/agent/tool` with it. Studio's Connections → HTTP agent credential
  shows the same.

    (agent-credential web)
    ;; => {:configured? true :revoked? false :revoked-at-ms nil
    ;;     :sessions [{:session-id \"http-agent/claude\" :calls 3 :first-ms … :last-ms …}]}"
  [listener]
  (credential/status (:agent-credential listener)))

(defn revoke-agent-credential!
  "Refuse the listener's agent credential from the next request on, without a
  restart (#930). Operator sessions keep working. Returns the status. Studio's
  Revoke button calls the same function through `POST /api/agent/credential/revoke`.

    (revoke-agent-credential! web)"
  [listener]
  (credential/revoke! (:agent-credential listener)))

(defn listen!
  "Bind Studio to the selected show, returning the actual port (including port
  zero), the listener's `:agent-credential` and an idempotent shutdown function."
  [runtime {:keys [host port tls] :or {host "127.0.0.1" port 8500} :as options}]
  (studio-logging/quiet-jetty!)
  (let [credential (access/listener-agent-credential options)
        options (assoc options :agent-credential credential)
        id (Object.)
        bindings (bind! runtime id)]
    (try
      (let [app (access/listener-handler (handler runtime bindings options) options)
            server (jetty/run-jetty app (access/jetty-options host port tls))
            ^NetworkConnector connector (first (.getConnectors server))]
        ;; Streaming clients can remain connected for the lifetime of the show.
        (.setStopTimeout server 0)
        {:host host :public-origin (:public-origin options) :scheme (if tls :https :http)
         :port (.getLocalPort connector)
         :agent-credential credential
         :stop! #(try (show/detach-observer! runtime id) (finally (.stop server)))})
      (catch Throwable error
        (show/detach-observer! runtime id)
        (throw error)))))

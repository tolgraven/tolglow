(ns tolglow.qa.cue-staging-admission-browser
  "Run optimized Studio on a capture-only show and gate its real owner ticks.
  The second loopback listener is a QA fixture. It only controls ticks, queues
  competing owner operations and reads the actual queued replies."
  (:require [clojure.data.json :as json]
            [clojure.java.shell :as shell]
            [ring.adapter.jetty :as jetty]
            [ring.middleware.params :as params]
            [tolglow.demo :as demo]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.web :as web])
  (:import [org.eclipse.jetty.server NetworkConnector]
           [java.util.concurrent LinkedBlockingQueue]))

(def ^:private staged-ops #{:cue-stage/open :cue-stage/edit :cue-stage/launch :cue-stage/cancel})

(defn- entry-summary [{:keys [payload]}]
  (select-keys payload [:op :command-id :stage-id :stage-sequence :expected-cue-version
                        :expected-effect-version :param :value :grid]))

(defn- collect-queued! [runtime observed]
  (let [entries (filterv #(staged-ops (get-in % [:payload :op]))
                         (.toArray ^LinkedBlockingQueue (:queue runtime)))]
    (swap! observed into (map (fn [{:keys [payload reply] :as entry}]
                                [(:command-id payload) [(entry-summary entry) reply]]) entries))
    (mapv entry-summary entries)))

(defn- observed-status [runtime observed]
  (let [queue (collect-queued! runtime observed)
        snapshot (show/snapshot runtime)]
    {:queue queue
     :commands (mapv (fn [[request reply]]
                       {:request request :result (when (realized? reply)
                                                   (select-keys @reply [:status :revision :code :reason :message
                                                                        :instance-id :stage-id :stage-sequence :due-beat]))})
                     (vals @observed))
     :stages (mapv #(select-keys % [:stage-id :cue-id :sequence :status :params :effect-version
                                   :cue-version :due-beat :launch-command-id :last-launch])
                   (show/staged-cues runtime))
     :transport (:transport snapshot)
     :instances (mapv #(select-keys % [:id :cue-id :params :started-at-beat]) (:instances snapshot))
     :history-command-outcomes (:history-command-outcomes snapshot)
     :staged-command-outcomes (:staged-command-outcomes @(:state runtime))}))

(defn- queue-revision! [runtime]
  (let [effect (get-in @(:state runtime) [:model :registry :effects :ember])
        revised (-> effect (update :version inc)
                    (update-in [:params :level] assoc :bounds [0.0 0.5] :default 0.2 :recommended [0.15 0.45]))]
    (show/submit! runtime :definition {:kind :effects :definition revised})
    {:effect-version (:version revised)}))

(defn- queue-replacement! [runtime stage-id]
  (when-let [{:keys [sequence cue-id]} (some #(when (= stage-id (:stage-id %)) %) (show/staged-cues runtime))]
    (show/submit! runtime {:op :cue-stage/cancel :stage-id stage-id :stage-sequence sequence})
    (show/submit! runtime {:op :cue-stage/open :stage-id stage-id :cue-id cue-id :params {:level 0.3}})
    {:stage-id stage-id :previous-sequence sequence}))

(defn- control-handler [runtime paused? observed]
  (params/wrap-params
    (fn [{:keys [request-method uri query-params]}]
      (locking paused?
        (let [result (case [request-method uri]
                       [:get "/state"] (observed-status runtime observed)
                       [:post "/hold"] (do (reset! paused? true) {:paused true})
                       [:post "/resume"] (do (collect-queued! runtime observed) (reset! paused? false) {:paused false})
                       [:post "/revise"] (when @paused? (queue-revision! runtime))
                       [:post "/replace"] (when @paused? (queue-replacement! runtime (get query-params "stage")))
                       nil)]
          {:status (if result 200 409)
           :headers {"Content-Type" "application/json"}
           :body (json/write-str (web/json-data (or result {:error "Invalid QA fixture request"})))})))))

(defn- start-owner! [runtime paused? running?]
  (future
    (loop [time-ms 0]
      (when @running?
        (let [next-time (locking paused?
                          (if @paused?
                            time-ms
                            (do (show/tick! runtime time-ms) (+ time-ms 20))))]
          (Thread/sleep 20)
          (recur next-time))))))

(defn -main [directory & phases]
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil :model (demo/model)})
        paused? (atom false)
        running? (atom true)
        observed (atom {})
        owner (start-owner! runtime paused? running?)]
    (try
      (let [web (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (let [control (jetty/run-jetty (control-handler runtime paused? observed)
                                          {:host "127.0.0.1" :port 0 :join? false})
                port (.getLocalPort ^NetworkConnector (first (.getConnectors control)))]
            (try
              (let [{:keys [out err exit]}
                    (apply shell/sh "node" "dev/studio/cue-staging-admission-browser-qa.mjs"
                           (str "http://127.0.0.1:" (:port web)) (str "http://127.0.0.1:" port)
                           directory phases)]
                (print out)
                (binding [*out* *err*] (print err))
                (when-not (zero? exit)
                  (throw (ex-info "Staged admission browser check failed" {:exit exit}))))
              (finally (.stop control))))
          (finally ((:stop! web)))))
      (finally
        (reset! running? false)
        (try @owner
             (finally
               (show/stop! runtime)
               (shutdown-agents)))))))

(require '[afterglow.output.artnet :as artnet]
         '[clojure.data.json :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.demo :as demo]
         '[tolglow.knobs :as knobs]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.studio.web :as web]
         '[tolglow.transit :as transit])
(import '(java.util Base64))

(def source {:adapter :repl :session-id "saved-envelope-capture"})

(defn submit-at! [runtime at-ms command]
  (let [receipt (show/submit! runtime :command (assoc command :source source))]
    (show/tick! runtime at-ms)
    (let [reply (deref receipt 1000 {:status :pending})]
      (when-not (= :accepted (:status reply))
        (throw (ex-info "REPL command was not accepted" {:command command :reply reply})))
      reply)))

(defn inspect-knobs [runtime capture]
  (let [model (:model @(:state runtime))
        raw-knobs (mapv #(select-keys % [:id :value :links :motion]) (vals (get-in model [:knobs :knobs])))
        levels (into {} (for [knob raw-knobs]
                          [(:id knob)
                           (into {} (for [link (:links knob)]
                                      [(:id link) {:level (knobs/output-level model knob link)
                                                   :velocity (knobs/output-velocity model knob link)}]))]))]
    {:time-ms (:time-ms model)
     :beat (get-in model [:transport :beat])
     :frame (:frame-number model)
     :raw-knobs raw-knobs
     :raw-knobs-edn (pr-str raw-knobs)
     :levels levels
     :owner-view (:knobs (show/snapshot runtime))
     :packet @capture}))

(defn perform-repl-request! [runtime capture clock-ms {:keys [command wire advance-ms ticks]}]
  (cond
    wire (let [decoded (transit/decode-command wire)]
           {:decoded decoded :decoded-edn (pr-str decoded)})
    command {:reply (submit-at! runtime @clock-ms command) :state (inspect-knobs runtime capture)}
    advance-ms {:samples (mapv (fn [_]
                                 (show/tick! runtime (swap! clock-ms + advance-ms))
                                 (inspect-knobs runtime capture))
                               (range (or ticks 1)))}
    :else (inspect-knobs runtime capture)))

(defn capture! [control]
  (let [capture (atom nil)
        clock-ms (atom 0)
        encoder (Base64/getEncoder)
        sink {:send! (fn [universes frame-number]
                       (let [packet (artnet/artdmx-packet 1 (inc (mod frame-number 255)) (get universes 1))]
                         (reset! capture {:frame frame-number :universe 1 :dimmer (bit-and 255 (aget ^bytes packet 18))
                                          :artdmx (.encodeToString encoder packet)})))}
        demo-model (demo/model)
        string-cue (assoc (get-in demo-model [:registry :cues :ember]) :id "ember-string" :name "Ember string cue")
        model (-> demo-model
                  (assoc-in [:registry :cues "ember-string"] string-cue)
                  (assoc :transport {:playing? true :beat 0.0 :bpm 120.0}))
        runtime (show/create-runtime {:model model
                                      :sink sink :workspace-options nil})
        request (io/file control "request.edn")
        reply (io/file control "reply.json")]
    (try
      (submit-at! runtime 0 {:op :cue/launch :cue-id :ember :launch {:mode :persistent}})
      (let [server (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (spit (io/file control "port") (:port server))
          (let [shutdown (io/file control "shutdown")]
            (loop []
              (when-not (.isFile shutdown)
                ;; Browser commands are admitted through the actual owner queue. The test owns show time.
                (when (seq (:queue runtime)) (show/tick! runtime @clock-ms))
                (when (.isFile request)
                  (try
                    (let [result (perform-repl-request! runtime capture clock-ms (edn/read-string (slurp request)))]
                      (spit reply (json/write-str (web/json-data result))))
                    (catch Throwable error
                      (spit reply (json/write-str (web/json-data {:error (.getMessage error) :data (ex-data error)}))))
                    (finally (io/delete-file request))))
                (Thread/sleep 15)
                (recur))))
          (finally ((:stop! server)))))
      (finally (show/stop! runtime) (shutdown-agents)))))

(capture! (io/file (first *command-line-args*)))

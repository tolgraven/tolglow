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

(def source {:adapter :repl :session-id "knob-editor-capture"})

(defn submit-at! [runtime at-ms command]
  (let [receipt (show/submit! runtime :command (assoc command :source source))]
    (show/tick! runtime at-ms)
    (let [reply (deref receipt 1000 {:status :pending})]
      (when-not (= :accepted (:status reply))
        (throw (ex-info "REPL command was not accepted" {:command command :reply reply})))
      reply)))

(defn inspect-knobs [runtime capture]
  (let [model (:model @(:state runtime))
        fields [:id :destination :range :direction :curve :input :envelope :quantize :label :resolved :status]
        raw-knobs (mapv (fn [knob] (select-keys knob [:id :value :links])) (vals (get-in model [:knobs :knobs])))]
    {:committed (mapv (fn [knob] (update knob :links #(mapv (fn [link] (select-keys link fields)) %)))
                       (:knobs (knobs/projection model)))
     :raw-knobs raw-knobs
     :raw-knobs-edn (pr-str raw-knobs)
     :owner-view (:knobs (show/snapshot runtime))
     :packet @capture}))

(defn perform-repl-request! [runtime capture clock-ms {:keys [command wire]}]
  (cond
    wire (let [decoded (transit/decode-command wire)]
           {:decoded decoded :decoded-edn (pr-str decoded)})
    command {:reply (submit-at! runtime clock-ms command) :state (inspect-knobs runtime capture)}
    :else (inspect-knobs runtime capture)))

(defn capture! [control]
  (let [capture (atom nil)
        sink {:send! (fn [universes frame-number]
                       (let [packet (artnet/artdmx-packet 1 (inc (mod frame-number 255)) (get universes 1))]
                         (reset! capture {:frame frame-number :universe 1 :dimmer (bit-and 255 (aget ^bytes packet 18))})))}
        runtime (show/create-runtime {:model (assoc (demo/model) :transport {:playing? true :beat 0.0 :bpm 120.0})
                                      :sink sink :workspace-options nil})
        request (io/file control "request.edn")
        reply (io/file control "reply.json")]
    (try
      (doseq [cue [:ember :indigo :breathe :sweep]]
        (submit-at! runtime 0 {:op :cue/launch :cue-id cue :launch {:mode :persistent}}))
      (let [server (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (spit (io/file control "port") (:port server))
          (let [started (System/nanoTime)
                shutdown (io/file control "shutdown")]
            (loop []
              (when-not (.isFile shutdown)
                (let [at-ms (quot (- (System/nanoTime) started) 1000000)]
                  (show/tick! runtime at-ms)
                  (when (.isFile request)
                    (try
                      (let [result (perform-repl-request! runtime capture at-ms (edn/read-string (slurp request)))]
                        (spit reply (json/write-str (web/json-data result))))
                      (catch Throwable error
                        (spit reply (json/write-str (web/json-data {:error (.getMessage error) :data (ex-data error)}))))
                      (finally (io/delete-file request))))
                  (Thread/sleep 25)
                  (recur)))))
          (finally ((:stop! server)))))
      (finally (show/stop! runtime) (shutdown-agents)))))

(capture! (io/file (first *command-line-args*)))

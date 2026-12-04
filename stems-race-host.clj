(require '[clojure.java.io :as io]
         '[tolglow.audio.stem-routes :as stem-routes]
         '[tolglow.demo :as demo]
         '[tolglow.qa.audio-lfo-studio :as audio-qa]
         '[tolglow.show :as show]
         '[tolglow.stems :as stems]
         '[tolglow.studio :as studio])

(defn accept! [promise]
  (let [receipt (deref promise 5000 {:status :pending})]
    (assert (= :accepted (:status receipt)) (pr-str receipt))
    receipt))

(defn synthetic-signal []
  (double-array
   (map (fn [sample]
          (let [seconds (/ sample 48000.0)
                amplitude (+ 0.52 (* 0.22 (Math/sin (* 4.0 Math/PI seconds))))]
            (* amplitude (Math/sin (* 440.0 Math/PI seconds)))))
        (range 48000))))

(let [directory (first *command-line-args*)
      file #(io/file directory %)
      runtime-ref (atom nil)
      paced (audio-qa/paced-source
              #(#'audio-qa/show-time @runtime-ref)
              #(get-in @(:state @runtime-ref) [:model :transport])
              (synthetic-signal) 120.0 (constantly false))
      source #(update (paced %) :started-at-ms - 150.0)
      model (-> (demo/model)
                (assoc :show-id :studio-stem-route-qualification)
                (update :transport merge {:bpm 120.0 :playing? true}))
      runtime (show/start! {:workspace-options nil :recovery false
                            :model model :sink {:send! (fn [_ _])}
                            :audio-options {:open-source! source}})
      server (studio/listen! runtime {:host "127.0.0.1" :port 0})]
  (reset! runtime-ref runtime)
  (try
    (doseq [[id label] [["stem-level-knob" "Stem level"] ["competing-knob" "Competing knob"]]]
      (accept! (show/submit! runtime {:op :knob/create :knob-id id :name label :value 0.0
                                      :source {:adapter :repl :session-id "stem-qa-setup"}})))
    (Thread/sleep 200)
    (stems/start! runtime {:default? true :sample-rate 48000 :channels 1 :block-frames 480}
                  [{:id :guitar :channel 1 :preset :full}])
    (spit (file "competing.edn")
          (pr-str (assoc (stem-routes/with-knob-route nil :guitar "competing-knob" {})
                         :id :competing-stem-route)))
    (spit (file "port") (:port server))
    (while (not (.exists (file "stop"))) (Thread/sleep 25))
    (finally ((:stop! server)) (show/stop! runtime) (shutdown-agents))))

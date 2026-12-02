(require '[tolglow.qa.audio-lfo :as qa]
         '[tolglow.audio.capture :as candidate]
         '[baseline.audio.capture :as baseline])

(defn capture-api [create start close]
  {:create-manager create :start! start :close! close})

(def implementations
  {:baseline (capture-api baseline/create-manager baseline/start! baseline/close!)
   :guard (capture-api candidate/create-manager candidate/start! candidate/close!)})

(defn measure [phase bpm arm seconds]
  (let [result (qa/capture-cost (implementations arm) bpm seconds)]
    (assert (= (* 100 seconds) (get-in result [:cpu-us :count])) result)
    (prn (assoc result :phase phase :revision arm :simulated-seconds seconds))
    (flush)))

(doseq [arm [:baseline :guard]]
  (measure :warmup 120.0 arm 15))

(doseq [bpm [70.0 180.0]
        arm [:baseline :guard :guard :baseline]]
  (measure :measured bpm arm 45))

(shutdown-agents)

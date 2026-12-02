(require '[clojure.data.json :as json]
         '[tolglow.bench-show :as bench]
         '[tolglow.effects :as fx]
         '[tolglow.show :as show]
         '[tolglow.visualization.cue-pads :as pads]
         'tolglow.visualization.cue-pads-test)

(defn capture [period-ms phase]
  (let [test-var #(ns-resolve 'tolglow.visualization.cue-pads-test %)
        model (-> ((test-var 'rig))
                  (assoc-in [:transport :bpm] 120.0)
                  (assoc-in [:registry :effects :ember :outputs :dimmer]
                            (fx/saw {:period {:ms period-ms} :phase phase}))
                  (bench/command :launch {:op :cue/launch :cue-id :ember}))
        runtime (show/create-runtime {:model model :workspace-options nil :batch? false})
        service (:cue-pad-previews runtime)
        query @(test-var 'main)]
    (try
      (mapv (fn [t]
              (let [reply (case t
                            1000 (show/submit! runtime :command {:op :transport/set :transport {:playing? false}})
                            2000 (show/submit! runtime :command {:op :transport/set :transport {:playing? true}})
                            nil)]
                (show/tick! runtime t)
                (when reply (assert (= :accepted (:status (deref reply 1000 nil)))))
                ;; Feed the real governor synthetic costs after the owner tick.
                ;; Keep the test independent of the host's startup CPU load.
                (if (< t 2000)
                  (dotimes [_ 128] (pads/govern! service 1 25))
                  (dotimes [_ 8] (pads/govern! service 24 25)))
                (let [snapshot @(:state runtime)
                      color (:ember (pads/present! service :capture snapshot query))
                      diagnostics (pads/diagnostics service)
                      window (get-in @(:cache service) [:ember :window])]
                  {:t-ms t :beat (get-in snapshot [:model :transport :beat])
                   :phase (cond (< t 1000) :playing (< t 2000) :stopped :else :resumed)
                   :pad color :emitted (get-in snapshot [:output :values :head-1 :emitted-color])
                   :level (:level diagnostics) :spent (get-in diagnostics [:frame :spent])
                   :budget (:samples-per-frame diagnostics)
                   :window (select-keys window [:at :until :from :to])})))
            (range 0 4075 25))
      (finally (show/stop! runtime)))))

(defn serializable-frames [frames]
  (mapv #(cond-> % (= Double/POSITIVE_INFINITY (get-in % [:window :until])) (update :window dissoc :until)) frames))

(let [[mode tolglow afterglow] *command-line-args*]
  (try
    (let [frames (capture 2000 0.0)
          by-time (into {} (map (juxt :t-ms identity) frames))
          resumed (filterv #(= :resumed (:phase %)) frames)
          worst (apply max (map #(Math/abs (- (first (:pad %)) (first (:emitted %)))) resumed))
          harmonic (when (= mode "candidate") (capture 1000 0.25))
          receipt (json/write-str {:mode mode :tolglow tolglow :afterglow afterglow
                                   :bpm 120 :period-ms 2000 :resumed-max-red-error worst
                                   :frames (serializable-frames frames)
                                   :shorter-oscillator (when harmonic {:period-ms 1000 :phase-cycles 0.25
                                                                       :frames (serializable-frames harmonic)})})]
      (if-let [output (System/getenv "CUE_PAD_CAPTURE_FILE")]
        (spit output (str receipt "\n"))
        (println receipt))
      (assert (every? #(= 4 (:level %)) resumed))
      (assert (every? #(<= (:spent %) (inc (:budget %))) frames))
      (if (= mode "baseline")
        (do (assert (= [0.5 0.0 0.0] (:pad (by-time 2475))))
            (assert (= [0.7375 0.0 0.0] (:emitted (by-time 2475))))
            (assert (= [2000.0 4000.0] ((juxt :at :until) (:window (by-time 2000))))))
        (do (assert (< worst 0.03))
            (let [row (some #(when (= 2475 (:t-ms %)) %) harmonic)]
              (assert (= 4 (:level row)))
              (assert (= 0.25 (first (:pad row))))
              (assert (< (Math/abs (- 0.725 (first (:emitted row)))) 1.0e-9))))))
    (finally (when (= mode "baseline") (shutdown-agents)))))

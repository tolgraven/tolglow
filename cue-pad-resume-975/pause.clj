(require '[tolglow.demo :as demo]
         '[tolglow.effects :as fx]
         '[tolglow.show :as show]
         '[tolglow.visualization.cue-pads :as pads])

(defn pause-run [period phase launch-at stop-at]
  (let [opts {:clock :elapsed :period {:ms period} :phase phase}
        model (-> (demo/model)
                  (assoc-in [:pages :main :cells] {[0 0] :ember})
                  (assoc-in [:transport :bpm] 120.0)
                  (assoc-in [:registry :effects :ember :outputs]
                            {:color (fx/constant [1 0 0]) :dimmer (fx/saw opts)})
                  (update-in [:registry :effects :ember] dissoc :envelope))
        runtime (show/create-runtime {:model model :workspace-options nil :batch? false})
        pads (:cue-pad-previews runtime)
        query [pads/query-id :main [0 0] 1]
        resume-at (+ stop-at 1000)
        keep-times #{launch-at (- stop-at 25) stop-at (+ stop-at 25) (- resume-at 25) resume-at (+ resume-at 25)}]
    (try
      (->> (range 0 (+ resume-at 50) 25)
           (mapv (fn [t]
                   (let [cmd (cond (= t launch-at) {:op :cue/launch :cue-id :ember}
                                   (= t stop-at) {:op :transport/set :transport {:playing? false}}
                                   (= t resume-at) {:op :transport/set :transport {:playing? true}})
                         reply (when cmd (show/submit! runtime :command cmd))]
                     (show/tick! runtime t)
                     (when reply (assert (= :accepted (:status (deref reply 1000 nil)))))
                     (dotimes [_ 8] (pads/govern! pads 24 25))
                     (let [s @(:state runtime) pad (:ember (pads/present! pads :grid s query))]
                       {:t t :pad (first pad) :light (get-in s [:output :values :head-1 :emitted-color 0])
                        :spent (get-in (pads/diagnostics pads) [:frame :spent])
                        :held (-> s :model :instances vals first :system :clock-offset-ms)}))))
           (filterv (comp keep-times :t)))
      (finally (show/stop! runtime)))))

(prn :standard-stop (pause-run 2000 0.0 0 1000))
(prn :stop-at-wrap (pause-run 2000 0.0 0 2000))
(prn :offset-launch-and-phase (pause-run 2000 -0.025 250 1000))
(shutdown-agents)

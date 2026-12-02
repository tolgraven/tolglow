(require '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.show :as show])

(let [render-var (ns-resolve 'tolglow.show 'render-frame)
      render @render-var
      attempted (atom [])
      script (assoc (passage/concert 670 :b) :agent-lag-beats 8)
      fail-two (fn [rt before model time-ms opts]
                 (if (#{250.0 375.0} time-ms)
                   (do (swap! attempted conj time-ms)
                       (throw (ex-info "Injected stage failure" {:origin :rehearsal-probe})))
                   (render rt before model time-ms opts)))
      take (with-redefs-fn {render-var fail-two}
             #(rehearsal/run-take script {:max-frames 5}))]
  (assert (= [250.0 375.0] @attempted))
  (prn {:attempts @attempted :status (:status take)
        :frames (mapv #(select-keys % [:t :beat :dmx-hash]) (:frames take))}))
(shutdown-agents)

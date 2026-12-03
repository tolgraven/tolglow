(require '[tolglow.audio.fixtures :as fixtures] '[clojure.java.io :as io])

(load-file (second *command-line-args*))

(with-open [out (io/writer (first *command-line-args*))]
  (doseq [kind fixtures/passages bpm [70.0 120.0 180.0]
          :let [samples (fixtures/passage kind {:bpm bpm :bars 8})]
          offset [-30.0 -25.0 -20.0 -10.0 -5.0 0.0 1.0 2.0 5.0 8.0 10.0]]
    (let [r (audio-timing.worker-fixture/capture-run samples {:bpm bpm :clock-offset-ms offset :seconds (/ (* 8 4 60.0) bpm)
                                  :config {:extract :cycle :band :full}})]
      (assert (= {:status :completed} (:result r)) (pr-str (:result r)))
      (.write out (str (pr-str {:passage kind :bpm bpm :offset-ms offset
                                :windows (mapv (fn [{:keys [status confidence frequency-hz window]}]
                                                 {:bar (:index window) :status status :hz frequency-hz :confidence confidence}) (:extractions r))}) "\n"))
      (.flush out))))
(shutdown-agents)

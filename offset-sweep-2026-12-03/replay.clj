(require '[tolglow.audio-lfo :as lfo] '[tolglow.audio.fixtures :as fixtures] '[clojure.java.io :as io])

(defn replay-row [kind bpm offset samples]
  (let [windows (:commits (lfo/replay samples {:bpm bpm :clock-offset-ms offset :config {:extract :cycle :band :full}}))]
    {:passage kind :bpm bpm :offset-ms offset
     :windows (mapv (fn [{:keys [status confidence frequency-hz window]}]
                      {:bar (:index window) :status status :hz frequency-hz :confidence confidence}) windows)}))

(with-open [out (io/writer (first *command-line-args*))]
  (doseq [kind fixtures/passages bpm [70.0 120.0 180.0]
          :let [samples (fixtures/passage kind {:bpm bpm :bars 8})]
          offset (if (= "on-time" (second *command-line-args*)) [0.0] [-30.0 -25.0 -20.0 -10.0 -5.0 0.0 1.0 2.0 5.0 8.0 10.0])]
    (.write out (str (pr-str (replay-row kind bpm offset samples)) "\n"))
    (.flush out)))
(shutdown-agents)

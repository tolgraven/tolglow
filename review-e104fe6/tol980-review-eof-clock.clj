(require 'tolglow.audio.device-clock-test)
(let [run-source (ns-resolve 'tolglow.audio.device-clock-test 'run-source)
      params {:default? true :sample-rate 48000.0 :channels 1 :block-frames 480}
      delay #(if (= 638 %) 0.05 4.0)
      run (fn [frames] (run-source params :device frames nil delay nil))
      snapshot (fn [{:keys [result status blocks]}]
                 {:result (:status result) :sample-counter (:sample-counter status)
                  :block-callback (peek blocks)
                  :top-level (:timing-valid? status)
                  :waveform (get-in status [:waveform :timing-valid?])
                  :feature (get-in status [:features :capture :timing-valid?])
                  :tracker (select-keys (get-in status [:metrics :clock-drift]) [:state :clamps])})
      full (snapshot (run (* 638 480)))
      partial (snapshot (run (dec (* 638 480))))]
  (prn :final-full-block full)
  (prn :final-partial-block partial)
  (assert (= [:completed [2 false] true false false]
             ((juxt :result :block-callback :top-level :waveform :feature) full)))
  (assert (= [:completed [1 true] false false nil]
             ((juxt :result :block-callback :top-level :waveform :feature) partial))))
(shutdown-agents)

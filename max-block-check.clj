(require '[clojure.pprint :as pprint]
         '[tolglow.audio.capture :as capture])

(defn run-source [source-clock requested sample-rate]
  (let [expected-frames (+ requested 37)
        frames (volatile! 0)
        now (volatile! 0.0)
        open-config (volatile! nil)
        read-sizes (volatile! [])
        manager (capture/create-manager
                 {:now-ms #(deref now)
                  :open-source! (fn [config]
                                  (vreset! open-config config)
                                  {:started-at-ms 0.0 :sample-clock source-clock
                                   :read! (fn [_ _ length]
                                            (let [desired (/ length 2) n (min desired (- expected-frames @frames))]
                                              (if (pos? n)
                                                (do
                                                  (vswap! read-sizes conj desired)
                                                  (vswap! frames + n)
                                                  (vreset! now (+ (* 1000.0 (/ @frames sample-rate)) 0.05))
                                                  (* n 2))
                                                -1)))
                                   :close! (fn [])})})]
    (try
      (let [started (capture/start! manager {:default? true :sample-rate sample-rate :channels 1 :block-frames requested}
                                             {:events! (constantly true)})
            outcome (deref (:result started) 15000 {:status :timeout})
            status (capture/status manager)]
        {:source-clock source-clock :sample-rate sample-rate :requested requested :passed-to-opener (:block-frames @open-config)
         :max-read-frames (when (seq @read-sizes) (apply max @read-sizes))
         :source-frames @frames :published-frames (:sample-counter status) :expected-frames expected-frames
         :reported-device-block-frames (get-in status [:metrics :clock-drift :block-frames])
         :result (select-keys outcome [:status :error])})
      (finally (capture/close! manager)))))

(let [[label output] *command-line-args*
      results (vec (for [clock [:host :device] rate [8000.0 48000.0] frames [1 480 1024 16384]]
                     (run-source clock frames rate)))]
  (spit output (with-out-str (pprint/pprint {:label label :cases results})))
  (doseq [{:keys [source-clock sample-rate requested passed-to-opener max-read-frames source-frames published-frames
                  expected-frames reported-device-block-frames result] :as row} results
          :let [tracked? (and (= "integration" label) (= :device source-clock))
                expected-read (if tracked? (min requested (if (= sample-rate 8000.0) 400 1024)) requested)]]
    (assert (= {:status :completed} result) row)
    (assert (= requested passed-to-opener) row)
    (assert (= expected-read max-read-frames) row)
    (assert (= expected-frames source-frames published-frames) row)
    (assert (= (when tracked? expected-read) reported-device-block-frames) row))
  (shutdown-agents))

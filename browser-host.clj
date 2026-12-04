(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[ring.adapter.jetty :as jetty]
         '[tolglow.integrations.reference-position :as position]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(let [[cache control] *command-line-args*
      track (edn/read-string (slurp cache))
      base 27000.0
      clock (atom base)
      provenance {:source-id :manual-deck :session-id "browser-deck" :clock-id :physical}
      runtime (show/create-runtime {:workspace-options nil :workers 1 :physical-now-ms #(deref clock)
                                    :section-patterns {:enabled? true :on :bar :show-seed 514 :patterns [:warm]}
                                    :section-reference {:profile track :provenance provenance}})
      {:keys [publish!]} (show/section-reference-callbacks runtime)
      state (atom (position/new-state provenance))
      server (jetty/run-jetty (studio/handler runtime) {:host "127.0.0.1" :port 0 :join? false})
      update! (fn [time-ms limit loop?]
                (let [now (reset! clock (+ base time-ms))
                      match (cond-> {:reference (:reference track) :score 0.95 :rate 1.25
                                     :position-ms (+ 7000.0 (* 1.25 (- time-ms 3850.0)))}
                              limit (assoc :until-position-ms limit))
                      observation {:type (if loop? :loop :match) :observed-at-ms now
                                   :occurrence (:occurrence @state) :provenance provenance}]
                  (assert (publish! (swap! state position/advance now
                                          (cond-> observation (not loop?) (assoc :match match)))))
                  (show/tick! runtime time-ms)
                  (let [view (show/timeline runtime)]
                    (prn {:time-ms time-ms :limit limit :loop? loop? :items (get-in view [:sections :items])
                          :waveform-end (get-in view [:audio :reference :placement :to-beat])}))))]
  (try
    (show/tick! runtime 0)
    (doseq [time-ms [3750 3800 3850]] (update! time-ms nil false))
    (spit (io/file control "port") (str (.getLocalPort (first (.getConnectors server)))))
    (let [deadline (+ (System/nanoTime) 120000000000)]
      (doseq [[phase time-ms limit loop?] [["clip" 3860 7500.0 false]
                                            ["edge" 3870 8000.0 false]
                                            ["loop" 3900 nil true]
                                            ["stop" nil nil nil]]]
        (let [trigger (io/file control phase)]
          (loop []
            (when-not (.isFile trigger)
              (when (>= (System/nanoTime) deadline) (throw (ex-info "Browser phase timed out" {:phase phase})))
              (Thread/sleep 50)
              (recur))))
        (when time-ms (update! time-ms limit loop?))))
    (finally (show/stop! runtime) (.stop server) (shutdown-agents))))

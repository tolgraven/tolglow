(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[ring.adapter.jetty :as jetty]
         '[tolglow.integrations.reference-position :as position]
         '[tolglow.integrations.track-profile :as profile]
         '[tolglow.integrations.track-profile-test]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(let [[control] *command-line-args*
      wav (io/file control "generated.wav")
      v1 (io/file control "original.edn")
      v2 (io/file control "revised.edn")
      _ ((ns-resolve 'tolglow.integrations.track-profile-test 'write-wave!) (.toPath wav) 96037)
      _ (spit v1 (pr-str (profile/analyze-file wav {:beat-grid {:bpm 120}})))
      _ (spit v2 (pr-str (profile/analyze-file wav {:beat-grid {:bpm 120 :anchor-beat 1.125}})))
      _ (assert (.delete wav))
      original (edn/read-string (slurp v1))
      revised (edn/read-string (slurp v2))
      _ (assert (= (get-in original [:reference :id]) (get-in revised [:reference :id])))
      _ (assert (not= (:reference original) (:reference revised)))
      clock (atom 27000.0)
      show-time (atom 0)
      runtime (show/create-runtime
                {:workspace-options nil :workers 1 :physical-now-ms #(deref clock)
                 :preview-only {:message "Preview only"}
                 :section-patterns {:enabled? true :on :bar :show-seed 514 :patterns [:warm]}
                 :section-reference {:profiles {"original" {:label "Generated recording · Original grid" :profile original}
                                                "revised" {:label "Generated recording · Revised grid" :profile revised}}
                                     :selected-profile-id "original"
                                     :provenance {:source-id :controlled-observer :session-id "first" :clock-id :physical}}})
      server (jetty/run-jetty (studio/handler runtime) {:host "127.0.0.1" :port 0 :join? false})
      has-command? #(.isFile (io/file control %))
      remove-command! #(.delete (io/file control %))]
  (try
    (show/tick! runtime @show-time)
    (prn {:generated-wav-absent? (not (.exists wav))
          :versioned-profiles (mapv :reference [original revised])
          :initial (show/section-reference-status runtime)})
    (spit (io/file control "port") (str (.getLocalPort (first (.getConnectors server)))))
    (let [deadline (+ (System/nanoTime) 180000000000)]
      (while (not (has-command? "stop"))
        (assert (< (System/nanoTime) deadline) "Studio browser check timed out")
        (when (has-command? "qualify-revised")
          (let [{:keys [provenance reference alignment-options publish!]}
                (show/section-reference-callbacks runtime)]
            (assert (= reference (:reference revised)))
            (reduce (fn [state cursor]
                      (let [now (swap! clock + 20.0)
                            next (position/advance state now
                                   {:type :match :provenance provenance :occurrence 0 :observed-at-ms now
                                    :match {:reference reference :position-ms cursor :rate 1.0 :score 0.95}})]
                        (assert (publish! next))
                        next))
                    (position/new-state provenance alignment-options)
                    [3800.0 3820.0 3840.0])
            (reset! show-time 3850)
            (show/tick! runtime @show-time)
            (let [view (show/timeline runtime)]
              (prn {:qualified (show/section-reference-status runtime)
                    :sections (mapv (juxt :section-id :label) (get-in view [:sections :items]))
                    :waveform-available? (get-in view [:audio :reference :available?])})))
          (remove-command! "qualify-revised"))
        (when (has-command? "select-original-in-repl")
          (let [{:keys [runtime-id epoch]} (show/section-reference-status runtime)]
            (prn {:repl-selection (show/select-section-profile! runtime
                                    {:runtime-id runtime-id :expected-epoch epoch :profile-id "original"})}))
          (remove-command! "select-original-in-repl"))
        (when (has-command? "restore-show")
          (let [restore (show/submit! runtime :import {:source (show/export-show-source runtime)})]
            (show/tick! runtime @show-time)
            (assert (= :accepted (:status (deref restore 1000 nil))))
            (prn {:restored (show/section-reference-status runtime)}))
          (remove-command! "restore-show"))
        (show/tick! runtime @show-time)
        (Thread/sleep 60)))
    (prn {:final (show/section-reference-status runtime)})
    (finally (show/stop! runtime) (.stop server) (shutdown-agents))))

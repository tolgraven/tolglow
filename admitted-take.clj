(require '[afterglow.sync.session :as session]
         '[clojure.test :as test]
         '[tolglow.integrations.live-capture-test :as capture-test]
         '[tolglow.integrations.phrase-clip :as clip]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(defn clip-notes [description]
  (frequencies
   (map (juxt :pitch (comp double :start) (comp double :duration) :velocity) (:notes description))))

(defn require-result [result milliseconds message]
  (let [received (deref result milliseconds ::timeout)]
    (assert (not= ::timeout received) message)
    received))

(binding [test/*report-counters* (ref test/*initial-report-counters*)]
  (let [{:keys [rt ls manager requests] :as host} (#'capture-test/fixture)
        app (studio/handler rt)
        admitted (promise)
        resume (promise)
        bridge show/live-bridge-connection]
    (try
      (#'capture-test/start-bridge! host)
      (#'capture-test/perform! host)
      (let [first-take (show/capture-phrase! rt {:bars 2 :end-beat 8})
            first-view (:last (show/capture-projection rt))
            first-midi (:bytes (show/capture-action! rt :smf {:download-id (:download-id first-view)}))
            payload {:runtime-id (:id rt) :expected-epoch (:epoch (show/snapshot rt))
                     :download-id (:download-id first-view) :capture? false :focus? false}]
        (assert (= :captured (:status first-take)))
        (assert (= 1 (:capture-id first-view)))
        (assert (string? (:download-id first-view)))
        (session/flush! manager)
        (let [before @requests]
          (with-redefs [show/live-bridge-connection
                        (fn [runtime & options]
                          (assert (identical? runtime rt))
                          (deliver admitted true)
                          (require-result resume 10000 "Send did not resume")
                          (apply bridge runtime options))]
            (let [pending (future (#'capture-test/request app :post "/api/capture/send" payload))]
              (try
                (assert (require-result admitted 10000 "Send did not reach the post-admission bridge boundary"))
                (assert (= before @requests) "Send started external operations before the gate")
                (let [save (future (show/capture-phrase! rt {:bars 1 :end-beat 8}))
                      second-take (try (require-result save 10000 "Concurrent capture was blocked by Send")
                                       (finally (future-cancel save)))
                      second-view (:last (show/capture-projection rt))
                      second-midi (:bytes (show/capture-action! rt :smf {:download-id (:download-id second-view)}))]
                  (assert (= :captured (:status second-take)))
                  (assert (= 2 (:capture-id second-view)))
                  (assert (= before @requests) "Companion operations ran before Send was released")
                  (assert (not= (seq first-midi) (seq second-midi)) "Captures must contain distinct phrases")
                  (deliver resume true)
                  (let [response (require-result pending 15000 "Admitted Send did not finish")
                        receipt (get-in response [:json :live])
                        {:keys [track-id slot-index]} (first (:clips receipt))
                        track (some #(when (= track-id (:track-id %)) %) (:tracks @ls))
                        stored (get-in track [:slots slot-index :clip])]
                    (assert (= [200 "sent" 1] [(:status response) (:status receipt) (:capture-id receipt)]) (pr-str response))
                    (assert (== 8 (:length-beats stored)) "Fake Live received the wrong clip length")
                    (assert (= (clip-notes (clip/smf->clip first-midi)) (clip-notes stored)))
                    (assert (not= (clip-notes (clip/smf->clip second-midi)) (clip-notes stored)))
                    (assert (= 2 (get-in (show/capture-projection rt) [:last :capture-id])))
                    (assert (some #{:write-clip} (drop (count before) @requests)))
                    (prn {:send-http-status (:status response) :live-status (:status receipt)
                          :admitted-capture (:capture-id receipt) :live-clip-length-beats (:length-beats stored)
                          :saved-while-send-paused (:capture-id second-view)
                          :latest-after-send (get-in (show/capture-projection rt) [:last :capture-id])
                          :live-notes-match-admitted true :live-notes-match-newer false
                          :companion-requests-before-resume 0})))
                (finally (deliver resume true) (future-cancel pending)))))))
      (finally (deliver resume true) (show/stop! rt)))))

(shutdown-agents)

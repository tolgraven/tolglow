(require '[clojure.test :as test]
         '[tolglow.studio.state-stream :as stream]
         '[tolglow.studio.state-stream-test :as socket-test])
(import 'java.util.concurrent.LinkedBlockingQueue 'java.util.concurrent.TimeUnit)

(defn exercise! [v]
  (let [surfaces ::socket-test/surface
        create stream/create
        connect @#'socket-test/connect
        send-control @#'socket-test/send-control
        release (promise)
        late-token (atom nil)
        fresh (atom false)]
    (try
      (with-redefs-fn
        {#'stream/create
         (fn [project pulse opts]
           (create project pulse
                   (update-in opts [:surfaces surfaces]
                              (fn [open!]
                                (fn [q]
                                  (update (open! q) :sample!
                                          (fn [sample!]
                                            (fn [s]
                                              (when-not (deref release 2500 nil)
                                                (throw (ex-info "Missing late-frame acknowledgement" {})))
                                              (sample! s)))))))))
         #'socket-test/connect
         (fn [server session]
           (let [{:keys [messages] :as client} (connect server session)]
             (assoc client :messages
                    (proxy [LinkedBlockingQueue] []
                      (poll [timeout unit]
                        (when-let [{:keys [kind token base-token view] :as frame}
                                   (.poll ^LinkedBlockingQueue messages (long timeout) ^TimeUnit unit)]
                          (when (= {:error :unavailable :stale {:reason :late}}
                                   (get-in view [:subscriptions [surfaces]]))
                            (reset! late-token token))
                          (when (and (= :patch kind) (= @late-token base-token))
                            (reset! fresh true))
                          frame))))))
         #'socket-test/send-control
         (fn [& [client data & extra]]
           (let [r (apply send-control client data extra)]
             (when (and (= :ack (:op data)) (= @late-token (:token data)))
               (deliver release true))
             r))}
        (fn []
          (binding [test/*report-counters* (ref test/*initial-report-counters*)]
            (test/test-var v)
            (println (:name (meta v)) @test/*report-counters* :acknowledged-late-frame (realized? release) :fresh-patch @fresh)
            (assert (and @late-token @fresh (realized? release) (zero? (+ (:error @test/*report-counters*) (:fail @test/*report-counters*))))))))
      (finally (deliver release false)))))

(try
  (exercise! #'socket-test/shutdown-waits-for-a-retirement-already-claimed-by-a-socket)
  (exercise! #'socket-test/invalid-control-closes-the-socket-before-its-lease-finishes)
  (finally (shutdown-agents)))

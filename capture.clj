(require '[clojure.test :as test]
         '[tolglow.studio.state-stream :as stream]
         '[tolglow.studio.state-stream-test :as stream-test])
(import '(java.util.concurrent LinkedBlockingQueue TimeUnit))

(defn record! [entry]
  (locking *out* (println (pr-str entry))))

(defn capture! [revision path expected]
  (load-file path)
  (let [stale-seen (promise)
        resumed (promise)
        create stream/create
        connect @#'stream-test/connect
        send-control @#'stream-test/send-control
        apply-patch @#'stream-test/apply-patch
        report test/report
        surface :tolglow.studio.state-stream-test/scoped
        label #(assoc % :revision revision)
        create-with-delayed-sampler
        (fn [project heartbeat! options]
          (create project heartbeat!
                  (-> options
                      (update-in [:surfaces surface]
                                 (fn [open!]
                                   (fn [query]
                                     (cond-> (open! query)
                                       (= :broken (second query))
                                       (update :sample! (fn [sample!]
                                                          (fn [source]
                                                            (when (deref stale-seen 2500 false)
                                                              (deliver resumed true))
                                                            (sample! source))))))))
                      (update :release-query!
                              (fn [release!]
                                (fn [query]
                                  (let [scope (second query)]
                                    (try
                                      (release! query)
                                      (record! (label {:event :release :scope scope :outcome :returned}))
                                      (catch Exception error
                                        (record! (label {:event :release :scope scope :outcome :threw
                                                         :message (ex-message error)}))
                                        (throw error))))))))))
        connect-with-frame-trace
        (fn [server session]
          (let [{:keys [messages] :as client} (connect server session)
                scope (if (= session "scoped-broken&view=queries") :broken :healthy)
                cursor (atom nil)]
            (assoc client :trace-scope scope :trace-cursor cursor
                   :messages (proxy [LinkedBlockingQueue] []
                               (poll [timeout unit]
                                 (when-let [frame (.poll ^LinkedBlockingQueue messages (long timeout) ^TimeUnit unit)]
                                   (let [view (apply-patch (:view @cursor) frame)
                                         result (get-in view [:subscriptions [surface scope]])]
                                     (reset! cursor (assoc frame :view view))
                                     (record! (label {:event :frame :scope scope :kind (:kind frame) :result result}))
                                     (when (and (= scope :broken) (:stale result))
                                       (assert (= {:error :unavailable :stale {:reason :late}} result))
                                       (deliver stale-seen true))
                                     frame)))))))]
    (record! (label {:event :begin}))
    (binding [test/*report-counters* (ref test/*initial-report-counters*)]
      (try
        (with-redefs-fn {#'stream/create create-with-delayed-sampler
                         #'stream-test/connect connect-with-frame-trace
                         #'stream-test/send-control
                         (fn
                           ([client data] (send-control client data))
                           ([client data timeout]
                            (let [result (send-control client data timeout)
                                  {:keys [kind token]} @(:trace-cursor client)]
                              (when (= :ack (:op data))
                                (assert (= token (:token data)))
                                (record! (label {:event :ack :scope (:trace-scope client) :kind kind})))
                              result)))
                         #'test/report
                         (fn [{:keys [type actual] :as event}]
                           (when (#{:pass :fail} type)
                             (record! (label {:event :assertion :status type :actual actual})))
                           (report event))}
          #(test/test-var #'stream-test/shutdown-closes-all-sockets-and-releases-other-scopes-after-a-scoped-release-fails))
        (assert (realized? stale-seen) "Expected a real stale projection before releasing the sampler")
        (assert (true? (deref resumed 1000 false)) "Expected the sampler to resume")
        (let [summary @test/*report-counters*]
          (record! (label {:event :summary :counts summary}))
          (assert (= expected summary)))
        (finally (deliver stale-seen false))))))

(let [[baseline corrected] *command-line-args*]
  (capture! :before baseline {:test 1 :pass 5 :fail 1 :error 0})
  (capture! :after corrected {:test 1 :pass 6 :fail 0 :error 0}))
(shutdown-agents)

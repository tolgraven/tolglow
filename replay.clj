(require '[ring.adapter.jetty :as jetty]
         '[ring.middleware.params :refer [wrap-params]]
         '[tolglow.studio.state-stream :as stream]
         '[tolglow.studio.state-stream-test :as suite])

(import '[java.net.http WebSocket]
        '[java.util.concurrent LinkedBlockingQueue TimeUnit]
        '[java.util.concurrent.atomic AtomicInteger])

(defn trace! [event fields]
  (locking *out* (prn (assoc fields :event event))))

(defn check! [condition context]
  (when-not condition
    (throw (ex-info "Replay invariant failed" context))))

(defn packet-summary [view]
  (let [subscriptions (vals (:subscriptions view))]
    {:frame (:frame-number view)
     :count (count subscriptions)
     :stale-reasons (frequencies (keep (comp :reason :stale) subscriptions))
     :sample-frames (frequencies (keep #(get-in % [:value :frame]) subscriptions))}))

(defn trace-follower [client role schedule]
  (let [follow (#'suite/follower client)]
    (fn [accept?]
      (follow (fn [view]
                (trace! :packet-applied (assoc (packet-summary view) :client role :schedule schedule))
                (accept? view))))))

(defn trace-replay [schedule]
  (let [release (promise)
        entered (AtomicInteger.)
        closes (atom 0)
        surfaces [::suite/blocking-a ::suite/blocking-b ::suite/blocking-c]
        queries (vec (for [surface surfaces i (range 4)] [surface i]))
        hub (stream/create (fn [{:keys [model]}] (assoc model :runtime-id "server"))
                           (constantly nil)
                           {:runtime-id "server" :get-graph (constantly nil)
                            :surfaces (zipmap surfaces
                                              (repeat (#'suite/blocking-surface entered release :closes closes)))})
        model {:show-id :fixture-show :epoch 0 :revision 0 :frame-number 0}
        publish! (fn [frame]
                   (stream/publish! hub {:model (assoc model :frame-number frame)})
                   (trace! :commit {:schedule schedule :frame frame}))
        server (jetty/run-jetty (wrap-params #(stream/response hub %))
                                {:host "127.0.0.1" :port 0 :join? false})]
    (try
      (publish! 0)
      (let [reader (#'suite/connect server "reader&view=queries")
            spectator (#'suite/connect server "spectator")
            follow-reader (trace-follower reader :queries schedule)
            follow-spectator (trace-follower spectator :spectator schedule)
            follow-frame (fn [frame] (follow-spectator #(= frame (:frame-number %))))]
        (try
          (follow-reader some?)
          (follow-spectator some?)
          (#'suite/send-control reader {:op :queries :queries queries})
          (let [initial (follow-reader #(= 12 (count (:subscriptions %))))]
            (check! (and (= {:late 8 :busy 4} (:stale-reasons (packet-summary initial)))
                         (every? #(= :unavailable (:error %)) (vals (:subscriptions initial))))
                    {:initial (packet-summary initial)}))
          (#'suite/eventually "eight blocked samples" #(= 8 (.get entered)))
          (doseq [frame (range 1 6)] (publish! frame))
          (follow-frame 5)
          (let [{:keys [threads totals] status :queries} (stream/sampling-status hub)
                busy (first (filter #(= :busy (get-in status [% :stale :reason])) queries))
                blocked (first (filter #(get-in status [% :in-flight?]) queries))
                kept (set (remove #{busy blocked} queries))
                exact? #(and (= 10 (count (:subscriptions %))) (= 8 (:frame-number %)))
                membership? #(= kept (set (keys (:subscriptions %))))
                await-frame-eight! (fn []
                                     (doseq [frame (range 6 9)]
                                       (publish! frame)
                                       (follow-frame frame)))
                request-removal! (fn []
                                   (trace! :drop-request {:schedule schedule :dropped [busy blocked]})
                                   (#'suite/send-control reader {:op :queries :queries (vec kept)}))
                await-ack! (fn [frame]
                             (#'suite/eventually
                              "ACK of the ten-query baseline"
                              #(some (fn [client]
                                       (let [client @client
                                             base (get-in client [:base :view])]
                                         (and (:query-only? client) (= frame (:frame-number base))
                                              (membership? base))))
                                     (vals @(:clients hub))))
                             (trace! :kept-acknowledged {:schedule schedule :frame frame}))]
            (check! (and (= 8 (:live threads) (:max threads))
                         (<= 4 (:busy totals))
                         (= 10 (count kept)))
                    {:threads threads :totals totals :kept kept})
            (case schedule
              :early-exact
              (let [observed (promise)
                    waiter (future
                             (try
                               (follow-reader (fn [view]
                                                (when (membership? view) (deliver observed view))
                                                (exact? view)))
                               (catch clojure.lang.ExceptionInfo e (.getMessage e))))]
                (request-removal!)
                (let [view (deref observed 3000 ::no-kept-view)]
                  (check! (= 5 (:frame-number view)) {:view view})
                  (check! (= {:late 7 :busy 3} (:stale-reasons (packet-summary view)))
                          {:view (packet-summary view)}))
                (await-ack! 5)
                (await-frame-eight!)
                (let [result (deref waiter 4000 ::waiter-stuck)]
                  (check! (= "Expected a pushed state message" result) {:result result})
                  (trace! :original-predicate-timed-out {:schedule schedule :error result})))

              :early-membership
              (do
                (request-removal!)
                (let [view (follow-reader membership?)]
                  (check! (= 5 (:frame-number view)) {:view view})
                  (trace! :membership-predicate-matched {:schedule schedule :frame 5}))
                (await-ack! 5)
                (await-frame-eight!)
                (check! (nil? (.poll ^LinkedBlockingQueue (:messages reader) 150 TimeUnit/MILLISECONDS))
                        {:unexpected-packet :frame-only-change})
                (trace! :query-silent-at-frame-eight {:schedule schedule}))

              (:late-exact :late-membership)
              (do
                (await-frame-eight!)
                (request-removal!)
                (let [original? (= :late-exact schedule)
                      view (follow-reader (if original? exact? membership?))]
                  (check! (and (membership? view) (= 8 (:frame-number view))) {:view view})
                  (trace! (if original? :original-predicate-matched :membership-predicate-matched)
                          {:schedule schedule :frame 8}))))
            (check! (and (= 8 (.get entered))
                         (= 1 @closes)
                         (= #{blocked} (:closing (stream/sampling-status hub))))
                    {:entered (.get entered) :closed @closes :status (stream/sampling-status hub)})
            (trace! :still-blocked {:schedule schedule :entered (.get entered)
                                    :threads (:threads (stream/sampling-status hub))
                                    :closed @closes})
            (deliver release true)
            (let [view (follow-reader (fn [v]
                                        (and (membership? v)
                                             (every? #(= 8 (get-in % [:value :frame]))
                                                     (vals (:subscriptions v))))))]
              (check! (not-any? :stale (vals (:subscriptions view)))
                      {:view (packet-summary view)})
              (trace! :fresh-after-release (assoc (packet-summary view) :schedule schedule)))
            (#'suite/eventually "deferred lease retirement"
                               #(and (= 2 @closes) (empty? (:closing (stream/sampling-status hub)))))
            (trace! :removed-leases-closed {:schedule schedule :count @closes}))
          (finally
            (doseq [client [reader spectator]]
              (.abort ^WebSocket (:socket client))))))
      (finally
        (deliver release true)
        (stream/close! hub)
        (.stop server)))
    (#'suite/eventually "sampler thread shutdown" #(zero? (#'suite/live-threads hub)))
    (trace! :samplers-stopped {:schedule schedule :threads (#'suite/live-threads hub)})))

(try
  (trace! :runtime {:java (System/getProperty "java.version") :clojure (clojure-version)})
  (doseq [schedule [:early-exact :early-membership :late-exact :late-membership]]
    (trace-replay schedule))
  (finally (shutdown-agents)))

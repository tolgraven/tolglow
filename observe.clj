(require '[clojure.test :as t]
         '[clojure.data.json :as json]
         '[tolglow.studio.state-stream :as stream]
         '[tolglow.studio.state-stream-test :as fixture])

(defn run! [label delay-ms]
  (let [clock (System/nanoTime)
        events (atom []) view (atom nil)
        mark! (fn [action data]
                (swap! events conj (assoc data :action action :ms (quot (- (System/nanoTime) clock) 1000000))))
        create stream/create publish stream/publish!
        receive @#'fixture/receive set-queries @#'stream/set-queries!
        reports (ref t/*initial-report-counters*)]
    (with-redefs-fn
      {#'stream/create (fn [project heartbeat options] (create project heartbeat (cond-> options (pos? delay-ms) (assoc :frame-rate 10))))
       #'stream/set-queries! (fn [hub socket desired]
                               (when (empty? desired)
                                 (mark! "unsubscribe arrived" {})
                                 (when (pos? delay-ms) (Thread/sleep delay-ms)))
                               (let [result (set-queries hub socket desired)]
                                 (when (empty? desired) (mark! "unsubscribe applied" {})) result))
       #'stream/publish! (fn [hub state]
                           (mark! "published" {:frame (get-in state [:model :frame-number])})
                           (publish hub state))
       #'fixture/receive (fn [client]
                           (let [m (receive client) decoded (swap! view #'fixture/apply-patch m)]
                             (mark! "received" {:frame (:frame-number decoded) :queries (count (:subscriptions decoded))}) m))}
      #(binding [t/*report-counters* reports]
         (t/test-vars [#'fixture/a-client-that-drops-a-blocked-query-keeps-receiving-frames])))
    (let [result {:label label :delay-ms delay-ms :counts @reports :events @events}]
      (println "RESULT" (json/write-str result)) result)))

(let [[candidate-file receipt] *command-line-args*
      baseline (run! "original" 600)
      _ (load-file candidate-file)
      current (run! "corrected" 600)
      regular (run! "unmodified timing" 0)
      baseline-failed (pos? (get-in baseline [:counts :fail]))
      ok (and baseline-failed (every? #(zero? (+ (:fail %) (:error %))) (map :counts [current regular])))]
  (spit receipt (json/write-str [baseline current regular]))
  (shutdown-agents)
  (System/exit (if ok 0 1)))

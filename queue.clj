(require '[afterglow.control.devices.session :as device-session]
         '[clojure.test :as t :refer [deftest is testing]]
         '[tolglow.show :as show]
         '[tolglow.surface.x-touch-host-test])

(defn fx [symbol] @(ns-resolve 'tolglow.surface.x-touch-host-test symbol))
(def faders [{:name :group :note 104 :status 0xe0 :level-index 0}
             {:name :master :note 112 :status 0xe8 :level-index 1}])
(defn raw-level [high] (/ (* high 128.0) 16383.0))
(defn queued! [runtime count]
  (vec (for [_ (range count)]
         (let [receipt (show/submit! runtime {:op :variable/set :variable :review-queue :value 1
                                               :source {:adapter :repl :session-id "review-queue"}})]
           (is (not (realized? receipt)) "The real owner queue accepted the fill")
           receipt))))

(deftest rapid-lift-replays-the-retouch-across-ingress-saturation
  (doseq [{:keys [name note status level-index]} faders
          refill? [false true]]
    (testing (str name " with saturation " (if refill? "also at deferred Begin" "before the first lift"))
      (let [{:keys [runtime time receive! input! tick!] :as h} ((fx 'harness))
            motors! #(filterv (fn [bytes] (= status (first bytes))) ((fx 'take-sent!) h :main))
            level #(nth ((fx 'mixer-levels) h) level-index)
            history #(mapv :after (rest (:nodes (show/operator-history runtime))))
            touch [0x90 note 127]
            lift [0x90 note 0]
            received (atom nil)]
        (try
          (let [{:keys [main refresh!]} ((fx 'desk!) h)]
            (input! :main touch)
            (motors!)
            (with-redefs-fn {#'show/now-ms (constantly @time) #'show/device-command-wait-ms 1}
              (fn []
                (receive! :main [status 0 32])
                (queued! runtime 255)
                (receive! :main [status 0 80])
                (is (= :rejected (get-in (device-session/snapshot main) [:last-ack :status])))
                (receive! :main lift touch [status 0 12] [status 0 24] lift [status 127 127])))
            (is (empty? (motors!)) "No held or pending-lift motor message")
            (tick!)
            (is (= (raw-level 80) (level)) "Reserved terminal applied the last position despite the full queue")
            (is (= [(raw-level 80)] (history)))
            (when refill?
              (queued! runtime 256)
              (let [submit! show/submit!]
                (with-redefs-fn {#'show/now-ms (constantly @time) #'show/device-command-wait-ms 1
                                 #'show/submit! (fn record
                                                  ([owner op] (record owner :command op nil))
                                                  ([owner type op] (record owner type op nil))
                                                  ([owner type op authority]
                                                   (let [reply (submit! owner type op authority)]
                                                     (when (= :gesture/begin (:op op))
                                                       (reset! received (deref reply 0 {:status :pending})))
                                                     reply)))}
                  #(device-session/refresh! main)))
              (is (= :rejected (:status @received)) "Second Begin actually encountered a full queue")
              (is (empty? (motors!)) "Pending replay must keep the motor quiet")
              (tick!))
            (refresh!)
            (let [settled (motors!)]
              (is (= (raw-level 24) (level)))
              (is (= [(raw-level 80) (raw-level 24)] (history)))
              (is (= [[status 0 24]] settled))
              (prn :saturation-and-lift {:fader name :refill? refill? :begin-receipt @received
                                         :level (level) :edit-values (history) :motor settled})))
          (finally (show/stop! runtime)))))))

(let [result (t/run-tests 'user)]
  (shutdown-agents)
  (System/exit (+ (:fail result) (:error result))))

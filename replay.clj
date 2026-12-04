(ns controller-rehearsal
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [tolglow.qa.naut-hardware :as kit]
            [tolglow.qa.naut-hardware-test :as fixture]))

(defn record! [name data]
  (spit (io/file (first *command-line-args*) name)
        (with-out-str (pprint/pprint data))))

(defn capture-two-pads! []
  (let [{:keys [transport emit!]} (kit/virtual-peer)
        [first-pad second-pad] (kit/push-3-capture-plan)
        plan (reify
               clojure.lang.Counted
               (count [_] 2)
               clojure.lang.Seqable
               (seq [_]
                 (cons first-pad
                       (lazy-seq
                        (emit! [0x92 51 111])
                        (list second-pad)))))
        prompt! (fn [_ index _]
                  (if (zero? index)
                    (do (dotimes [_ 32768] (emit! [0xfe]))
                        (emit! [0x90 36 100]))
                    (emit! [0x91 37 100])))
        receipt (kit/capture-layout! {:transport transport :operator {:prompt! prompt!}
                                      :plan plan :timeout-ms 1000 :settle-ms 5})]
    (record! "push.edn" receipt)
    (assert (= [{:channel 0 :note 36} {:channel 1 :note 37}]
               (mapv (:pads (:layout receipt)) [[0 0] [1 0]])))
    (assert (empty? (:skipped receipt)))))

(defn interrupted-display! []
  (let [{:keys [transport opens closes writes]} (#'fixture/lossy-rate-peer :alternation)
        receipt (kit/rate-check! {:transport transport :extender? true :display-only? true
                                  :rates-hz [20] :seconds 0.5 :alternation-ms 20})]
    (record! "xtouch.edn" (assoc receipt :open-attempts @opens :closed-handles @closes :writes @writes))
    (assert (= :answered (get-in receipt [:text 0 :probe-after :verdict])))
    (assert (= :error (:verdict receipt)))
    (assert (= :alternation (get-in receipt [:error :stage])))
    (assert (= :cleanup (get-in receipt [:cleanup-error :stage])))
    (assert (= [1 2 3 4] @closes))))

(try
  (capture-two-pads!)
  (interrupted-display!)
  (finally (shutdown-agents)))

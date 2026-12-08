(ns tolglow.cue-timing-ahead-host-test
  "Grid launches admitted ahead of their beat (#918) send the same DMX, frame
  by frame, as the same launches admitted at it, through `show/tick!`."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]))

(defn- capture-sink []
  (let [frames (volatile! [])]
    {:frames frames :description {:type :capture :network false}
     :send! (fn [universes _]
              (vswap! frames conj (into (sorted-map) (map (fn [[u bytes]] [u (vec bytes)])) universes)))
     :close! (fn [])}))

(defn- launch [i cue-id]
  {:command {:op :cue/launch :command-id (str "burst-" i) :cue-id cue-id
             :source {:adapter :repl :session-id "ahead-host"}
             :launch {:mode :one-shot :duration {:beats 1/2}}}
   :grid {:beats 1}})

(defn- run
  "Schedule eight launches for beat 1 (500 ms at 120 bpm) at 125 ms, then run
  25 ms owner cycles to 1500 ms. Each cycle's DMX and instances."
  [lookahead-frames]
  (let [sink (capture-sink)
        runtime (show/create-runtime {:workspace-options nil :sink sink :grid-lookahead-frames lookahead-frames})]
    (try
      (let [replies (mapv #(show/submit! runtime :cue-schedule (launch % (if (even? %) :ember :ice))) (range 8))]
        (show/tick! runtime 125)
        (let [cycles (mapv (fn [t]
                             (show/tick! runtime t)
                             {:t t :dmx (peek @(:frames sink))
                              :instances (into (sorted-map)
                                               (map (fn [[id instance]]
                                                      [id (select-keys instance [:cue-id :started-at-ms :started-at-beat
                                                                                 :phase :order])]))
                                               (:instances (:model @(:state runtime))))})
                           (range 150 1500 25))]
          {:replies (mapv #(:status (deref % 1000 ::missing)) replies)
           :cycles cycles
           :receipts (mapv #(show/quantized-cue-status runtime (str "burst-" %)) (range 8))}))
      (finally (show/stop! runtime)))))

(deftest a-burst-admitted-ahead-sends-the-dmx-of-the-burst-admitted-at-its-beat
  (let [on-time (run 0)
        ahead (run 4)
        from-beat (fn [{:keys [cycles]}] (drop-while #(< (:t %) 500) cycles))]
    (is (= (repeat 8 :pending) (:replies on-time) (:replies ahead)))
    (testing "the ahead run admitted its launches before the beat"
      (is (every? #(< (get-in % [:admitted-at :time-ms]) 500) (:receipts ahead)))
      (is (every? #(= 500 (get-in % [:admitted-at :time-ms])) (:receipts on-time))))
    (testing "every cycle sends the same DMX"
      (is (some? (:dmx (first (:cycles on-time)))))
      (doseq [[a b] (map vector (:cycles on-time) (:cycles ahead))]
        (is (= (:dmx a) (:dmx b)) (:t a))))
    (testing "from the beat on, the same instances with the same IDs, order and start stamps"
      (doseq [[a b] (map vector (from-beat on-time) (from-beat ahead))]
        (is (= (:instances a) (:instances b)) (:t a))))
    (is (= (mapv :instance-id (:receipts on-time)) (mapv :instance-id (:receipts ahead))))))

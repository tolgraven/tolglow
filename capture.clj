(require '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[tolglow.qa.naut-display-features :as features])

(let [[out-dir] *command-line-args*
      receipt (features/display-features!
               {:bus 0 :address 0 :port 43169 :hold-ms 1200 :out-dir (io/file out-dir)
                :browser-executable "/usr/bin/chromium"
                :backend {:open! (fn [_] {:descriptor {:transport :in-memory-replay}})
                          :write! (fn [_ _])
                          :close! (fn [_])}})
      states (:states receipt)
      by-state (into {} (map (juxt :state identity)) states)]
  (spit (io/file out-dir "receipt.edn")
        (with-out-str (pprint/pprint {:fixture :naut-check-8
                                     :virtual-midi true
                                     :hardware-run false
                                     :receipt receipt})))
  (assert (= :presented (:verdict receipt)))
  (assert (= (mapv :id (features/states 1200)) (mapv :state states)))
  (assert (every? #(and (= :shown (:verdict %)) (:png-sha256 %) (pos? (:captured-frames %))) states))
  (assert (true? (get-in by-state [:variation-full :early-press :params-unchanged?])))
  (assert (seq (get-in by-state [:variation-full :presented-press :changed])))
  (assert (true? (get-in by-state [:knob-looks :closed?])))
  (assert (apply not= ((juxt :period-before :period-after) (get-in by-state [:ratio-chooser :chosen]))))
  (assert (= [:level :width] (get-in by-state [:room-two-touch :view :touched])))
  (assert (= :color-pads (get-in by-state [:room-color-palette :view :overlay :layout])))
  (assert (= [:level] (get-in by-state [:room-after-palette :view :touched])))
  (println :capture-complete (count states) (select-keys (:transfers receipt) [:header :payload :opens :closes :errors]))
  (shutdown-agents)
  (System/exit 0))

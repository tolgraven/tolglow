(require '[afterglow.control.model :as model]
         '[afterglow.output.artnet :as artnet]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.show :as show])
(import '[java.io BufferedOutputStream FileOutputStream]
        '[java.security MessageDigest]
        '[java.util HexFormat])

(def fixtures [{:id :level-a :universe 1 :address 1 :channels {:dimmer 1}}
               {:id :released :universe 1 :address 2 :channels {:dimmer 1}}
               {:id :level-b :universe 2 :address 1 :channels {:dimmer 1}}
               {:id :stale :universe 2 :address 2 :channels {:dimmer 1}}])

(defn test-show []
  (model/new-show {:show-id :grid-lease-wire
                   :transport {:playing? true :beat 0.0 :bpm 120.0}
                   :registry {:effects {:wash {:id :wash :version 1 :category :light
                                               :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                                               :outputs {:dimmer {:op :param :key :level}}}}
                              :cues {:wash {:id :wash :effect-id :wash :version 1}}}
                   :rig {:fixtures fixtures}}))

(def studio {:adapter :web :session-id "studio"})

(def push {:adapter :push-2 :session-id "push"})

(def repl {:adapter :repl :session-id "performer"})

(defn launch [id fixture level mode source beats]
  [:cue-schedule {:grid {:beats beats}
                  :command {:op :cue/launch :cue-id :wash :command-id id :source source
                            :launch {:mode mode :targets [fixture] :params {:level level}}}}])

(def inputs
  {25 [(launch "left" :level-a 0.8 :persistent repl 2)
       (launch "right" :level-b 0.6 :persistent studio 4)]
   125 [(launch "push-hold" :released 1.0 :held push 4)
        (launch "lost-web-hold" :stale 1.0 :held studio 32)]
   2500 [[:command {:op :cue/cancel-launch :command-id "lift" :launch-command-id "push-hold"
                    :reason :held-release :source push}]]})

(defn capture [dir]
  (let [samples (atom []) clock (volatile! 0) ticks (volatile! 0)
        digest (MessageDigest/getInstance "SHA-256")]
    (with-open [out (BufferedOutputStream. (FileOutputStream. (io/file dir "frames.artdmx")))]
      (let [receive! (fn [universes _]
                       (let [sequence (inc (mod @ticks 255))
                             packets (mapv #(byte-array (artnet/artdmx-packet % sequence (get universes %))) [1 2])]
                         (assert (= #{1 2} (set (keys universes))))
                         (doseq [packet packets] (.write out packet) (.update digest packet))
                         (swap! samples conj (into [@clock] (mapcat #(mapv (fn [b] (bit-and 255 b))
                                                                           (take 2 (drop 18 %))) packets)))
                         (vswap! ticks inc)))
            rt (show/create-runtime {:model (test-show) :sink {:send! receive!}
                                     :workspace-options nil :recovery false})]
        (try
          (doseq [ms (range 0 16251 25)]
            (vreset! clock ms)
            (let [replies (mapv (fn [[type cmd]] (show/submit! rt type cmd)) (inputs ms))]
              (show/tick! rt ms)
              (doseq [r replies]
                (let [ack (deref r 1000 nil)]
                  (assert (#{:pending :accepted} (:status ack)) (str ack))))))
          (let [rows @samples
                transitions (mapv first (partition-by rest rows))
                receipt #(select-keys (show/quantized-cue-status rt %) [:status :reason :due-beat])
                receipts (into (sorted-map) (map (fn [id] [id (receipt id)]))
                               ["left" "right" "push-hold" "lost-web-hold"])]
            (assert (= 651 @ticks))
            (assert (= #{0} (set (map last rows))) "The expired web hold emitted light")
            (assert (= [0 0 0 0] (vec (rest (first rows)))))
            (assert (= [204 0 0 0] (vec (rest (first (filter #(= 1000 (first %)) rows))))))
            (assert (= [204 255 153 0] (vec (rest (first (filter #(= 2000 (first %)) rows))))))
            (assert (= [204 0 153 0] (vec (rest (last rows)))))
            (assert (= {:status :cancelled :reason :lease-expired}
                       (select-keys (receipts "lost-web-hold") [:status :reason])))
            (spit (io/file dir "capture.json")
                  (json/write-str {:frames @ticks :packets (* 2 @ticks)
                                   :columns ["time-ms" "universe-1/1" "universe-1/2" "universe-2/1" "universe-2/2"]
                                   :transitions transitions :receipts receipts
                                   :sha256 (.formatHex (HexFormat/of) (.digest digest))})))
          (finally (show/stop! rt)))))))

(capture (first *command-line-args*))
(shutdown-agents)

;; Capture cases adapted from the independent PR #1110 owner replay.
(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as render]
         '[clojure.string :as str]
         '[tolglow.effects :as fx]
         '[tolglow.registry :as registry]
         '[tolglow.show :as show])

(def human {:adapter :push-2 :session-id "review-human"})
(def agent-oper {:adapter :agent :session-id "review-agent" :run-id "review"})
(def pixels (mapv #(keyword (str "pixel-" %)) (range 8)))
(def rgb {:red 1 :green 2 :blue 3})
(def ordinary (mapv (fn [id i] {:id id :universe 1 :address (+ 1 (* 3 i)) :channels rgb}) pixels (range 8)))
(def shared (into [{:id :parent :universe 1 :address 25 :channels {:dimmer 1}}
                   {:id :other :universe 2 :address 1 :channels rgb}]
                  (map #(assoc % :fixture-id :parent) ordinary)))

(defn effect [id targets & layers] (apply fx/effect id {:targets targets} layers))
(defn pulse [period] (fx/pulse {:period {:ms period} :phase 0.5}))
(defn sample [fixtures launches rid guard?]
  (let [packets (atom [])
        events (atom [])
        model (reduce (fn [m [effect _ priority]]
                        (let [id (:id effect)]
                          (update m :registry #(-> %
                                                   (registry/publish :effects effect)
                                                   (registry/publish :cues {:id id :version 1 :effect-id id :priority priority})))))
                      (assoc (control/new-show) :rig {:fixtures fixtures}) launches)
        rt (show/create-runtime {:model model :flash-guard? guard? :recovery false :workspace-options nil
                                 :worker-timeout-ms 10000
                                 :sink {:description {:type :capture :network false}
                                        :send! (fn [u _] (swap! packets conj (update-vals u #(mapv (fn [x] (bit-and 255 x)) %))))}
                                 :event-admit (fn [m xs] (swap! events into xs) {:model m :deliveries []})})
        patch (render/compile-patch fixtures)
        addr (get-in patch [:by-id rid :compiled-channels :red :coarse])
        parent (get-in patch [:by-id :parent :compiled-channels :dimmer :coarse])]
    (try
      (let [acks (mapv (fn [[effect source _]]
                          (show/submit! rt :command {:op :cue/launch :cue-id (:id effect) :source source
                                                     :launch {:mode :persistent}})) launches)
            reports (mapv (fn [t]
                            (show/tick! rt t)
                            (let [snapshot (show/snapshot rt)]
                              (assert (nil? (get-in snapshot [:status :error])) (pr-str (:status snapshot)))
                              (assert (not-any? :fault (:instances snapshot)))
                              (get-in snapshot [:output :flash-guard])))
                          (range 0 1200 25))
            _ (doseq [ack acks] (assert (= :accepted (:status (deref ack 1000 {}))) (pr-str @ack)))
            bytes (mapv #(get-in % addr) @packets)]
        (assert (= 48 (count bytes)))
        {:bytes bytes :parent (when parent (mapv #(get-in % parent) @packets))
         :packet-rows @packets :holds (count (filter :held-heads reports))
         :limiting (count (filter :limiting? reports))
         :guarded-heads (set (keep :guarded-heads reports)) :events (mapv :data (filter #(= :lighting/flash-guard (:type %)) @events))})
      (finally (show/stop! rt)))))

(def captures (atom []))

(defn summarize [label off on]
  (swap! captures conj [label off on])
  (prn {:case label :off (dissoc off :packet-rows) :on (dissoc on :packet-rows)
        :byte-different-packets (count (filter true? (map not= (:packet-rows off) (:packet-rows on))))}))

(let [human-pulse (effect :human-pulse pixels (fx/color [1 1 1]) (fx/intensity (pulse 200)))
      agent-noop (effect :agent-noop pixels (fx/intensity 0 {:blend :max}))
      base (sample ordinary [[human-pulse human 10]] :pixel-0 false)
      off (sample ordinary [[human-pulse human 10] [agent-noop agent-oper 20]] :pixel-0 false)
      on (sample ordinary [[human-pulse human 10] [agent-noop agent-oper 20]] :pixel-0 true)]
  (assert (= (:packet-rows base) (:packet-rows off)))
  (summarize :human-pulses-with-neutral-agent-max off on))

(let [operator-emitters (effect :operator-emitters pixels (fx/color [1 1 1]))
      agent-parent (effect :agent-parent [:parent] (fx/intensity (pulse 200)))
      launches [[operator-emitters human 10] [agent-parent agent-oper 20]]
      off (sample shared launches :pixel-0 false)
      on (sample shared launches :pixel-0 true)]
  (summarize :agent-pulses-from-shared-parent off on))

(let [small-pulse (effect :small-pulse [:pixel-0] (fx/color [1 1 1]) (fx/intensity (pulse 50)))
      launches [[small-pulse agent-oper 20]]
      off (sample ordinary launches :pixel-0 false)
      on (sample ordinary launches :pixel-0 true)]
  (summarize :repeated-crossings-on-one-eighth-of-rig off on))

(when-let [path (first *command-line-args*)]
  (spit path
        (str "case,time_ms,off_red,on_red,off_parent,on_parent\n"
             (str/join "\n"
                       (for [[label off on] @captures, i (range (count (:bytes off)))]
                         (str/join "," [(name label) (* 25 i) (get (:bytes off) i) (get (:bytes on) i)
                                        (get (:parent off) i 255) (get (:parent on) i 255)])))
             "\n")))
(shutdown-agents)

(require '[afterglow.control.model :as control]
         '[tolglow.composition.follower :as follower]
         '[tolglow.show :as show])

(def effect
  {:id :wash :version 1
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn runtime []
  (show/create-runtime
    {:workspace-options nil
     :model (control/new-show
              {:show-id :follow :transport {:playing? true :beat 0.0 :bpm 120.0}
               :registry {:effects {:wash effect} :cues {:wash {:id :wash :effect-id :wash :version 1}}}
               :rig {:fixtures [{:id :head :universe 1 :address 1 :channels {:dimmer 1}}]}})}))

(def link
  {:id "level" :destination {:kind :param :cue-id :wash :param :level}
   :range [0.0 1.0] :envelope {:attack {:beats 1} :release {:beats 1} :accelerate {:beats 1/2}}})

(defn model [rt] (:model @(:state rt)))

(defn owner-step! [rt t cmd]
  (let [p (when cmd (show/submit! rt :command (assoc cmd :source {:adapter :repl :session-id "repl"})))]
    (show/tick! rt t)
    (when p
      (let [ack (deref p 1000 :missing)]
        (assert (= :accepted (:status ack)) (pr-str [t cmd ack]))))))

(defn prepare! [rt]
  (owner-step! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}})
  (owner-step! rt 20 {:op :knob/create :knob-id "k" :name "K" :links [link]}))

(defn turn [v] {:op :knob/set :knob-id "k" :value v})

(defn sample [rt]
  (let [m (model rt)
        rt-state @(:state rt)
        motion (get-in m [:knobs :knobs "k" :motion "level"])]
    (assert (nil? (get-in rt-state [:status :error])) (pr-str (:status rt-state)))
    (assert (nil? (get-in m [:knobs :diagnostics])) (pr-str (get-in m [:knobs :diagnostics])))
    {:beat (get-in m [:transport :beat])
     :level (->> (:instances m) vals (filter #(= :wash (:cue-id %))) first :params :level)
     :moving? (boolean motion)}))

(defn run [retarget? counter]
  (let [rt (runtime)]
    (try
      (prepare! rt)
      (into []
            (for [t (range 100 3020 20)]
              (let [before @counter
                    cmd (cond (= t 100) (turn 1.0) (and retarget? (= t 500)) (turn 0.1))]
                (owner-step! rt t cmd)
                (assoc (sample rt) :ms t :plans (- @counter before)))))
      (finally (show/stop! rt)))))

(defn summarize [label rows]
  (let [partitioned (group-by
                      (fn [{:keys [ms moving?]}]
                        (cond (= ms 100) :initial-turn
                              (and (= label :retarget) (= ms 500)) :retarget
                              moving? (if (or (< ms 500) (= label :unchanged)) :first-motion :retarget-motion)
                              :else :done)) rows)]
    (println label)
    (doseq [[phase rows] partitioned]
      (prn phase {:frames (count rows)
                  :first-ms (:ms (first rows)) :last-ms (:ms (last rows))
                  :plans (reduce + (map :plans rows))
                  :per-frame (frequencies (map :plans rows))
                  :first-level (:level (first rows)) :last-level (:level (last rows))}))
    (prn :total-plans (reduce + (map :plans rows)))))

(doseq [[label retarget?] [[:unchanged false] [:retarget true]]]
  (let [calls (atom 0)
        original follower/plan
        plain (run retarget? calls)
        counted (with-redefs [follower/plan (fn [& args]
                                              (swap! calls inc)
                                              (apply original args))]
                  (run retarget? calls))]
    (assert (= (mapv #(dissoc % :plans) plain) (mapv #(dissoc % :plans) counted)))
    (assert (= (if retarget? 0.1 1.0) (:level (peek counted))))
    (when (= "1" (System/getenv "TOL937_EXPECT_CACHE"))
      (let [planning-frames (filterv #(pos? (:plans %)) counted)]
        (assert (= (if retarget? [100 500] [100]) (mapv :ms planning-frames)))
        (assert (every? #(= 1 (:plans %)) planning-frames))))
    (summarize label counted)))

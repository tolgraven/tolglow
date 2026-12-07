(ns tolglow.rig.passage-audition-test
  "A recorded passage replayed in a translation audition (#889): the
  schedule of a run record's beat range and its looping playback."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.rig.passage-audition :as passage]))

(def record
  {:record-id "r" :serial 3 :take-order {1 "r.1" 2 "r.2" 3 "r.3"}
   :takes {"r.1" {:take-id "r.1" :cue-id :pair :start-beat 4 :release-beat 8
                  :launch {:mode :held :targets [:front-par-2]} :params {:level 0.8}
                  :moves [{:beat 6 :param :level :value 0.5} {:beat 9 :param :level :value 0.1}]}
           "r.2" {:take-id "r.2" :cue-id :wave :start-beat 10
                  :launch {:mode :persistent} :params {} :moves []}
           "r.3" {:take-id "r.3" :cue-id :odd :start-beat 20 :release-beat 21
                  :launch {} :params {} :moves []}}})

(deftest a-range-schedules-its-takes-relative-to-its-start
  (let [{:keys [length-beats events take-ids]} (passage/schedule record 4 16)]
    (is (= 12.0 length-beats))
    (is (= ["r.1" "r.2"] take-ids) "a take launched outside the range is left out")
    (is (= [[0.0 {:op :launch :take-id "r.1" :cue-id :pair :launch {:mode :persistent :targets [:front-par-2] :params {:level 0.8}}}]
            [2.0 {:op :param :take-id "r.1" :param :level :value 0.5}]
            [4.0 {:op :end :take-id "r.1"}]
            [6.0 {:op :launch :take-id "r.2" :cue-id :wave :launch {:mode :persistent :params {}}}]
            [12.0 {:op :end :take-id "r.2"}]]
           events)
        "a held launch replays persistent; a move after the release is dropped; a take still running ends at the range end"))
  (is (= ["r.1" "r.2" "r.3"] (:take-ids (passage/schedule record 0 32))))
  (is (= {1 "r.1"} (:take-order (passage/within record 0 8))))
  (is (not (passage/valid-range? 8 8)))
  (is (not (passage/valid-range? 4 4.5)) "a pass is at least a beat")
  (is (not (passage/valid-range? 0 (inc passage/max-length-beats))))
  (is (not (passage/valid-range? 0 ##Inf))))

(defn- fake-owner
  "An apply! that launches instances i1, i2, … and logs every command."
  [log]
  (fn [model {:keys [op] :as c}]
    (swap! log conj (dissoc c :launch))
    (case op
      :cue/launch (let [id (keyword (str "i" (count (filter #(= :cue/launch (:op %)) @log))))]
                    {:model (assoc-in model [:instances id] {:cue-id (:cue-id c)}) :ack {:status :accepted :instance-id id}})
      :instance/end {:model (update model :instances dissoc (:instance-id c)) :ack {:status :accepted}}
      {:model model :ack {:status :accepted}})))

(deftest playback-fires-what-the-beat-reached-and-loops
  (let [log (atom [])
        apply! (fake-owner log)
        s (passage/start (passage/schedule record 4 16) 100.0)
        [p m] (passage/step s {:instances {}} 100.0 apply!)]
    (is (= [{:op :cue/launch :command-id "translation-passage:0:0:0" :cue-id :pair}] @log))
    (is (= {"r.1" :i1} (:instances p)))
    (let [[p m] (passage/step p m 103.0 apply!)]
      (is (= {:op :param/set :command-id "translation-passage:0:0:1" :instance-id :i1 :param :level :value 0.5} (peek @log)))
      (let [[p m] (passage/step p m 107.0 apply!)]
        (is (= #{:i2} (set (keys (:instances m)))) "the first take ended, the second launched")
        (testing "the range loops: its ends fire, then the first take again"
          (let [[p m] (passage/step p m 112.5 apply!)]
            (is (= 1 (:loop p)))
            (is (= [:i3] (keys (:instances m))) "a new instance of the first take")
            (is (= "translation-passage:0:1:0" (:command-id (peek @log))) "a fresh command ID each pass")
            (testing "a seek back ends what runs and restarts from the new beat"
              (let [[p m] (passage/step p m 50.0 apply!)]
                (is (= [:instance/end :cue/launch] (mapv :op (take-last 2 @log))))
                (is (= [:i4] (keys (:instances m))))
                (is (= [50.0 0 1 1] ((juxt :origin :loop :cursor :run) p)))
                (is (= "translation-passage:1:0:0" (:command-id (peek @log))))))))))))

(deftest a-refused-launch-leaves-its-moves-and-end-with-nothing-to-act-on
  (let [log (atom [])
        apply! (fn [model c] (swap! log conj (:op c)) {:model model :ack {:status :rejected}})
        [p _] (passage/step (passage/start (passage/schedule record 4 16) 0.0) {} 5.0 apply!)]
    (is (= [:cue/launch] @log))
    (is (= 1 (:refused p)))
    (is (= 3 (:cursor p)))))

(deftest on-one-beat-an-end-comes-before-another-takes-launch
  (let [r {:takes {"a" {:take-id "a" :cue-id :a :start-beat 0 :release-beat 4 :launch {} :params {} :moves []}
                   "b" {:take-id "b" :cue-id :b :start-beat 4 :release-beat 4 :launch {} :params {} :moves []}}
           :take-order {1 "a" 2 "b"}}]
    (is (= [[0.0 :launch "a"] [4.0 :end "a"] [4.0 :launch "b"] [4.0 :end "b"]]
           (mapv (fn [[beat {:keys [op take-id]}]] [beat op take-id]) (:events (passage/schedule r 0 8))))
        "a zero-length take still launches before it ends")))

(deftest a-jump-forward-skips-the-passes-it-missed
  (let [log (atom [])
        apply! (fake-owner log)
        [p m] (passage/step (passage/start (passage/schedule record 4 16) 100.0) {:instances {}} 100.0 apply!)
        _ (reset! log [])
        [p m] (passage/step p m 10006.5 apply!)]
    (is (= 825 (:loop p)) "straight to the pass the beat falls in")
    (is (= [:instance/end :cue/launch :param/set :instance/end :cue/launch] (mapv :op @log))
        "what ran ends, then that pass plays from its start up to the beat")
    (is (= 1 (count (:instances m))))))

(deftest a-seek-back-inside-a-pass-replays-what-it-passed
  (let [log (atom [])
        apply! (fake-owner log)
        [p m] (passage/step (passage/start (passage/schedule record 4 16) 100.0) {:instances {}} 107.0 apply!)
        _ (reset! log [])
        [p m] (passage/step p m 101.0 apply!)]
    (is (= [0 1 1] ((juxt :loop :cursor :run) p)))
    (is (= [:instance/end :cue/launch] (mapv :op @log)) "the second take ends; the first launches again")
    (is (= ["r.1"] (keys (:instances p))))
    (is (= "translation-passage:1:0:0" (:command-id (peek @log))))))

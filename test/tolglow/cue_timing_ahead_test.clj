(ns tolglow.cue-timing-ahead-test
  "Grid launches admitted ahead of their boundary (#918) against the same
  launches admitted at it, on the Afterglow model and engine alone."
  (:require [afterglow.control.model :as control]
            [afterglow.runtime.engine :as engine]
            [clojure.test :refer [deftest is testing]]
            [tolglow.cue-timing :as cue-timing]))

(def ^:private effect {:id :pulse :version 1 :params {:level {:type :number :default 0.5}}})

(defn- compiler [_]
  (fn [context]
    (update context :assignments conj {:target-id (get-in context [:instance :id]) :attribute :dimmer
                                       :value (get-in context [:instance :params :level])
                                       :source (get-in context [:instance :id]) :blend :replace})))

(defn- show []
  (-> (control/new-show {:show-id "ahead"
                         :registry {:effects {:pulse effect}
                                    :cues {:pulse {:id :pulse :version 1 :effect-id :pulse}}}})
      ;; 125 ms at 120 bpm: the next beat is 1, at 500 ms.
      (assoc-in [:transport :beat] 0.25)))

(defn- apply-command [model command time-ms]
  (let [command (cond-> (merge {:show-id (:show-id model) :epoch (:epoch model)
                                :source {:adapter :test}}
                               (dissoc command :cue-timing))
                  (nil? (:command-id command)) (assoc :command-id (str "end-" time-ms "-" (:instance-id command))))]
    (control/apply-command model (assoc command :time-ms time-ms))))

(def ^:private identity* [:ahead 0 :manual 0 0 0])

(defn- launch [i grid]
  {:command {:op :cue/launch :command-id (str "burst-" i) :cue-id :pulse :show-id "ahead" :epoch 0
             :source {:adapter :repl :session-id "test"} :launch {:mode :one-shot :duration {:beats 1/2}}}
   :grid grid})

(defn- frame
  "One owner cycle at `time-ms`: the transport's beat at 120 bpm, the queue,
  then the engine frame."
  ([state time-ms lookahead] (frame state time-ms lookahead (/ time-ms 500.0) true))
  ([{:keys [model]} time-ms lookahead beat playing?]
  ;; The host advances the transport, with its time, before commands.
  (let [model (update model :transport assoc :beat beat :playing? playing? :time-ms time-ms)
        model (cue-timing/advance model identity* time-ms {} apply-command lookahead)
        result (engine/advance model {:time-ms time-ms} compiler)]
    (assoc result :admitted (count (:instances model))))))

(defn- run
  "Schedule `n` launches on the next beat at 125 ms, then run 25 ms cycles."
  [n lookahead until]
  (let [model (reduce (fn [model i]
                        (:model (cue-timing/schedule model identity* 125 (launch i {:beats 1}) apply-command)))
                      (show) (range n))]
    (vec (rest (reductions #(frame %1 %2 lookahead) {:model model} (range 150 until 25))))))

(defn- receipts [frames n]
  (mapv #(cue-timing/receipt (:model (last frames)) (str "burst-" %)) (range n)))

(deftest a-burst-admitted-ahead-renders-as-the-burst-admitted-at-its-beat
  (let [lookahead {:period-ms 25.0 :frames 4}
        on-time (run 64 nil 750)
        ahead (run 64 lookahead 750)
        by-time (fn [frames] (zipmap (range 150 750 25) frames))
        strip (fn [instance] (update instance :system dissoc :last-delta-ms))]
    (testing "admission spreads over the four cycles before the beat at 500 ms"
      (is (= (concat (repeat 14 0) [64]) (mapv :admitted (take 15 on-time))))
      (is (= (concat (repeat 10 0) [16 32 48 64 64]) (mapv :admitted (take 15 ahead)))))
    (testing "nothing renders before the beat"
      (is (every? empty? (map :assignments (take 14 ahead)))))
    (testing "from the beat on, every frame and instance equals the on-time burst"
      (doseq [t (range 500 750 25)]
        (is (= (:assignments ((by-time on-time) t)) (:assignments ((by-time ahead) t))) t)
        (is (= (update-vals (get-in ((by-time on-time) t) [:model :instances]) strip)
               (update-vals (get-in ((by-time ahead) t) [:model :instances]) strip)) t)))
    (testing "receipts fire with the same instances; admission is before the beat"
      (let [[on early] [(receipts on-time 64) (receipts ahead 64)]]
        (is (every? #(= :fired (:status %)) early))
        (is (= (map :instance-id on) (map :instance-id early)))
        (is (= {:time-ms 500 :beat 1.0} (:admitted-at (first on))))
        (is (= {:time-ms 400 :beat 0.8} (:admitted-at (first early))))
        (is (= {:time-ms 475 :beat 0.95} (:admitted-at (last early))))))))

(deftest recorders-see-a-launch-admitted-ahead-when-it-starts
  (let [frames (run 2 {:period-ms 25.0 :frames 4} 550)
        outcomes (fn [t] (cue-timing/fired-outcomes (:model (nth frames (/ (- t 150) 25)))))]
    (is (nil? (outcomes 475)))
    (is (= ["burst-0" "burst-1"] (mapv #(get-in % [:command :command-id]) (outcomes 500))))
    (is (not-any? #(contains? (get-in % [:command :launch]) :start-at-beat) (outcomes 500)))))

(deftest a-cancel-or-clock-change-before-the-start-withdraws-a-launch-admitted-ahead
  (let [lookahead {:period-ms 25.0 :frames 4}
        ;; One launch a cycle: burst-0 at 400 ms, burst-1 at 425.
        frames (run 2 lookahead 450)
        model (:model (last frames))
        id (:instance-id (cue-timing/receipt model "burst-0"))]
    (is (= :fired (:status (cue-timing/receipt model "burst-0"))))
    (is (get-in model [:instances id ::control/waiting]))
    (testing "a cancel before the start cancels it, and the next cycle removes its instance"
      (let [{:keys [model ack]} (cue-timing/cancel model identity* {:command-id "burst-0" :reason :operator-cancel})
            next (frame {:model model} 450 lookahead)]
        (is (= [:cancelled :operator-cancel] ((juxt :status :reason) ack)))
        (is (nil? (get-in next [:model :instances id])))
        (is (some? (get-in next [:model :instances (:instance-id (cue-timing/receipt model "burst-1"))])))))
    (testing "a clock change before the start misses both"
      (let [model (cue-timing/advance model (assoc identity* 5 1) 450 {} apply-command lookahead)]
        (is (= [:missed :missed] (map #(:status (cue-timing/receipt model %)) ["burst-0" "burst-1"])))
        (is (= :clock-changed (:reason (cue-timing/receipt model "burst-0"))))
        (is (empty? (:instances model)))))
    (testing "once started, a cancel leaves it fired"
      (let [started (:model (frame (last (run 2 lookahead 500)) 500 lookahead))]
        (is (= :fired (:status (:ack (cue-timing/cancel started identity* {:command-id "burst-0"})))))))))

(deftest a-pause-or-tempo-change-before-the-beat-keeps-a-launch-admitted-ahead-on-the-grid
  (let [lookahead {:period-ms 25.0 :frames 4}
        admitted (last (run 2 lookahead 450))
        cycle (fn [state [t beat playing?]] (frame state t lookahead beat playing?))]
    (testing "paused short of the beat, it waits through the pause and starts at the beat"
      (let [frames (reductions cycle admitted [[450 0.9 false] [475 0.9 false] [500 0.9 false]
                                               [525 0.95 true] [550 1.0 true]])]
        (is (every? empty? (map :assignments (butlast (rest frames)))))
        (is (every? nil? (map #(cue-timing/fired-outcomes (:model %)) (butlast (rest frames)))))
        (is (= 2 (count (:assignments (last frames)))))
        (is (= [[550 1.0] [550 1.0]] (map (juxt :started-at-ms :started-at-beat)
                                          (vals (get-in (last frames) [:model :instances])))))
        (is (= 2 (count (cue-timing/fired-outcomes (:model (last frames))))))))
    (testing "slower than projected, it starts on the first frame at the beat, not at the projected time"
      (let [frames (reductions cycle admitted [[475 0.92 true] [500 0.96 true] [525 1.0 true]])]
        (is (empty? (:assignments (nth frames 2))))
        (is (= [525 525] (map :started-at-ms (vals (get-in (last frames) [:model :instances])))))))))

(deftest a-launch-admitted-ahead-that-ends-before-its-start-is-cancelled
  (let [lookahead {:period-ms 25.0 :frames 4}
        model (:model (last (run 2 lookahead 450)))
        id (:instance-id (cue-timing/receipt model "burst-0"))
        ended (:model (apply-command model {:op :instance/end :instance-id id :command-id "stop"} 450))
        next (frame {:model ended} 450 lookahead)]
    (is (nil? (get-in ended [:instances id])))
    (is (= [:cancelled :instance-ended] ((juxt :status :reason) (cue-timing/receipt (:model next) "burst-0"))))
    (is (= :fired (:status (cue-timing/receipt (:model next) "burst-1"))))))

(deftest a-save-drops-launches-admitted-ahead-with-the-queue
  (let [model (:model (last (run 2 {:period-ms 25.0 :frames 4} 450)))]
    (is (= 2 (count (:instances model))))
    (is (empty? (:instances (cue-timing/without-queue model))))))

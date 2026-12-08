(ns tolglow.launch-prep-test
  "Quantised launches prepared off the frame and installed at their beat
  (#918). Each show runs beside an inline twin given the same inputs; every
  frame's captured DMX and the committed instances must be identical, so
  preparation only ever shortens admission. Tasks are held and run by the
  test, or run on a worker to exercise concurrency. Frame inputs use logical
  time."
  (:require [afterglow.control.model :as control]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.compiler.capability :as capability]
            [tolglow.connections :as connections]
            [tolglow.cue-timing :as cue-timing]
            [tolglow.effects.post :as post]
            [tolglow.show :as show]
            [tolglow.rig.roles :as roles]
            [tolglow.show.launch-prep :as launch-prep]
            [tolglow.spatial :as spatial]))

(defn- rgb [i] (keyword (str "rgb-" (inc i))))

(def ^:private fixtures
  (conj (mapv (fn [i] {:id (rgb i) :position [i 1 0] :universe 1 :address (inc (* 4 i))
                       :channels {:red 1 :green 2 :blue 3 :dimmer 4} :groups [:stage :rgbs]})
              (range 6))
        {:id :par :position [7 1 0] :universe 1 :address 30 :channels {:dimmer 1 :white 2} :groups [:stage]}
        {:id :hazer :position [8 0.3 -3] :universe 1 :address 40 :channels {:fog 1} :groups [:stage]}))

(def ^:private effects
  {:wash {:id :wash :version 1 :params {} :outputs {:color [1.0 0.0 0.0]}}
   :dim {:id :dim :version 1 :params {:level {:type :number :default 0.5 :bounds [0.0 1.0]}}
         :outputs {:dimmer {:op :param :key :level}}}
   :pinned {:id :pinned :version 1 :params {} :targets [(rgb 0) :par] :outputs {:color [0.0 1.0 0.0]}}})

(def ^:private cues
  {:wash {:id :wash :version 1 :effect-id :wash}
   :dim {:id :dim :version 1 :effect-id :dim :priority 5}
   :pinned {:id :pinned :version 1 :effect-id :pinned}
   :pair {:id :pair :version 1 :effect-id :dim :selector {:fixture-ids [(rgb 1) (rgb 3)]}}
   :front {:id :front :version 1 :effect-id :dim :selector {:group-id :front}}
   :rgbs {:id :rgbs :version 1 :effect-id :wash :selector {:group-id :rgbs}}})

(defn- show-model []
  (assoc (control/new-show {:registry {:effects effects :cues cues}}) :rig {:fixtures fixtures}))

(defn- launches
  "Eleven grid launches in a fixed order: an untargeted wash that skips the
  par and hazer, six per-head dims, two selector cues, a pinned cue and an
  explicit wash on the par, both refused for a head without colour."
  [prefix grid]
  (let [launch (fn [i cue-id launch]
                 (cond-> {:op :cue/launch :cue-id cue-id :command-id (str prefix "-" i) :grid grid
                          :source {:adapter :repl :session-id "prep"}}
                   launch (assoc :launch launch)))]
    (-> [(launch 0 :wash nil)]
        (into (map (fn [i] (launch (inc i) :dim {:mode :one-shot :duration {:beats 1} :targets [(rgb i)]}))) (range 6))
        (into [(launch 7 :pair nil) (launch 8 :rgbs nil) (launch 9 :pinned nil) (launch 10 :wash {:targets [:par]})]))))

(defn- held-tasks
  "A :prepare-launches function that holds each task until run!."
  []
  (let [tasks (atom [])]
    {:submit (fn [task] (swap! tasks conj task))
     :run! (fn [] (let [[pending] (reset-vals! tasks [])] (doseq [task pending] (task)) (count pending)))}))

(defn- instances [rt]
  (vec (sort-by :order (vals (get-in @(:state rt) [:model :instances])))))

(defn- run-show
  "Run `script` on a show: (script rt step! prepare!), where (step! t) ticks
  at t and (prepare! ) runs the held preparation tasks. Returns each tick's
  output, committed instances and transport beat, and the preparation counts."
  [prepare? script & [model options]]
  (let [output (atom nil)
        frames (atom [])
        {:keys [submit run!]} (held-tasks)
        rt (show/create-runtime (merge {:model (or model (show-model)) :workspace-options nil :effect-log! (fn [_]) :workers 2
                                        :prepare-launches (cond (fn? prepare?) prepare?
                                                                (= :sync prepare?) (fn [task] (task))
                                                                prepare? submit)
                                        :sink {:send! (fn [universes _]
                                                        (reset! output (into (sorted-map) (map (fn [[u b]] [u (mapv #(bit-and 255 %) b)])) universes)))}}
                                       options))]
    (try
      (script rt
              (fn [t]
                (show/tick! rt t)
                (swap! frames conj {:t t :output @output :instances (instances rt)
                                    :beat (get-in @(:state rt) [:model :transport :beat])}))
              (if (true? prepare?) run! (constantly 0)))
      {:frames @frames :counts (some-> (:launch-prep rt) launch-prep/counts)
       :prep-state (some-> (:launch-prep rt) :state deref (select-keys [:requests :prepared]))
       :model (:model @(:state rt))}
      (finally (show/stop! rt)))))

(defn- twins
  "The same script on an inline show and on a preparing one."
  [script & [model options]]
  [(run-show false script model options) (run-show true script model options)])

(defn- same-frames? [inline prepared]
  (and (= (count (:frames inline)) (count (:frames prepared)))
       (every? true? (map = (:frames inline) (:frames prepared)))))

(defn- first-diff [inline prepared]
  (first (keep (fn [[a b]] (when (not= a b) {:t (:t a) :inline a :prepared b}))
               (map vector (:frames inline) (:frames prepared)))))

(defn- submit-all! [rt commands]
  (doseq [command commands] (show/submit! rt command)))

(defn- ticks [step! from to] (doseq [t (range from (inc to) 25)] (step! t)))

(defn- launch-frame
  "The first frame with instances the test's grid launches started, and the
  beat of the frame before (a scene's own instance does not count)."
  [{:keys [frames]}]
  (let [launched? #(= "prep" (get-in % [:source :session-id]))
        i (first (keep-indexed #(when (some launched? (:instances %2)) %1) frames))]
    (when i [(nth frames i) (:beat (nth frames (dec i)))])))

(deftest prepared-launches-install-at-the-beat-and-match-inline-admission
  (doseq [bpm [70 120 180]]
    (testing (str bpm " BPM")
      (let [[inline prepared]
            (twins (fn [rt step! prepare!]
                     (show/submit! rt {:op :transport/set :transport {:bpm bpm}})
                     (step! 0)
                     (submit-all! rt (launches "grid" {:beats 1}))
                     (step! 25)
                     (when (:launch-prep rt) (is (= 1 (prepare!)) "One task prepares the whole burst"))
                     (ticks step! 50 1500)))
            [frame before] (launch-frame prepared)]
        (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
        (is (= {:prepared 11 :installed 9 :rejected 2} (:counts prepared)))
        (is (= {:requests {} :prepared {}} (:prep-state prepared)) "Fired launches are forgotten")
        (testing "every launch lands on the first frame at or past beat 1, in launch order"
          (is (< before 1.0))
          (is (<= 1.0 (:beat frame)))
          (is (= [:wash :dim :dim :dim :dim :dim :dim :pair :rgbs] (mapv :cue-id (:instances frame))))
          (is (= [nil [(rgb 0)] [(rgb 1)] [(rgb 2)] [(rgb 3)] [(rgb 4)] [(rgb 5)] [(rgb 1) (rgb 3)]
                  (mapv rgb (range 6))]
                 (mapv :targets (:instances frame)))))
        (testing "the capability verdicts a show prepared are the inline ones"
          (is (= {:skipped [{:attribute :color :heads [:par :hazer] :requires [:red :green :blue]}]}
                 (:target-resolution (first (:instances frame)))))
          (is (= [:incapable-target :incapable-target]
                 (mapv #(:code (cue-timing/receipt (:model prepared) %)) ["grid-9" "grid-10"]))))))))

(deftest prepared-launches-are-reused-when-admitted-ahead
  ;; Admit-ahead (#918) stamps :start-at-beat on a launch it admits early. The
  ;; stamp changes when the instance starts, not what it targets, so the
  ;; prepared resolution still applies instead of going stale.
  (doseq [bpm [70 120 180]]
    (testing (str bpm " BPM")
      (let [[inline prepared]
            (twins (fn [rt step! prepare!]
                     (show/submit! rt {:op :transport/set :transport {:bpm bpm}})
                     (step! 0)
                     (submit-all! rt (launches "grid" {:beats 1}))
                     (step! 25)
                     (when (:launch-prep rt) (is (= 1 (prepare!))))
                     (ticks step! 50 1500))
                   nil {:grid-lookahead-frames 4})
            [frame] (launch-frame prepared)]
        (is (< (:beat frame) 1.0) "the burst was admitted ahead of its beat")
        (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
        (is (= {:prepared 11 :installed 9 :rejected 2} (:counts prepared)))))))

(deftest prepared-blackout-keeps-the-performers-launch-selector
  (let [model (-> (show-model)
                  (assoc-in [:registry :effects :mask] (post/group-blackout :mask))
                  (assoc-in [:registry :cues :blackout] (post/blackout-cue :blackout :mask {:group-id :rgbs})))
        selector {:fixture-ids [(rgb 1)]}
        source {:adapter :repl :session-id "performer"}
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (show/submit! rt {:op :cue/launch :cue-id :wash :source source :command-id "base-wash"})
                 (step! 0)
                 (show/submit! rt {:op :cue/launch :cue-id :blackout :source source :command-id "held-mask"
                                   :grid {:beats 1} :launch {:mode :held :selector selector}})
                 (step! 25)
                 (prepare!)
                 (ticks step! 50 550))
               model)
        frame (peek (:frames prepared))
        output (get-in frame [:output 1])
        mask (first (filter #(= :blackout (:cue-id %)) (:instances frame)))]
    (is (same-frames? inline prepared))
    (is (= 1 (get-in prepared [:counts :installed])))
    (is (= selector (:selector mask)))
    (is (= [255 0 0] (subvec output 0 3)) "The rest of the original group stays lit")
    (is (= [0 0 0] (subvec output 4 7)) "The selected fixture blacks out")))

(deftest a-launch-whose-preparation-is-not-ready-at-the-beat-lands-inline
  ;; The policy (#918): nothing waits for the worker and there is no frame
  ;; budget. A launch whose preparation has not finished is admitted inline
  ;; on its beat; the late result is dropped.
  (let [late (atom nil)
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (submit-all! rt (launches "late" {:beats 1}))
                 (ticks step! 25 500)
                 (when (:launch-prep rt)
                   (is (= 1 (prepare!)) "The delayed worker is released only after the beat")
                   (reset! late (launch-prep/counts (:launch-prep rt))))
                 (ticks step! 525 800)))
        [frame before] (launch-frame prepared)]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (< before 1.0))
    (is (= 500 (:t frame)) "Launch latency stays 0 frames")
    (is (= 9 (count (:instances frame))))
    (is (= {:not-ready 11} @late))
    (is (= {:not-ready 11} (:counts prepared)))
    (is (= {:requests {} :prepared {}} (:prep-state prepared)) "Expired work is dropped before preparation begins")))

(defn- basis-change
  "Schedule `commands`, prepare them, then send `change!` so it commits in
  the beat frame itself, after the last preparation and before admission."
  ([change!] (basis-change (launches "basis" {:beats 1}) change!))
  ([commands change!]
   (twins (fn [rt step! prepare!]
            (step! 0)
            (show/submit! rt :lighting-scene {:op :apply :group-id :front :fixture-ids [(rgb 0) (rgb 1) (rgb 2)] :target 0.5})
            (submit-all! rt commands)
            (step! 25)
            (prepare!)
            (ticks step! 50 475)
            (change! rt)
            (ticks step! 500 900)))))

(defn- landed [prepared cue-id]
  (mapv :targets (filter #(= cue-id (:cue-id %)) (:instances (first (launch-frame prepared))))))

(deftest every-basis-change-between-prepare-and-beat-falls-back
  (testing "rig edit: every launch resolves and checks against the new rig"
    ;; The sixth head leaves the group the :rgbs cue selects.
    (let [[inline prepared] (basis-change (fn [rt]
                                            (show/submit! rt :rig (-> (get-in @(:state rt) [:model :rig])
                                                                      (assoc-in [:fixtures 6 :position] [7 2 0])
                                                                      (assoc-in [:fixtures 5 :groups] [:stage])))))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (= [(mapv rgb (range 5))] (landed prepared :rgbs)))
      (is (= {:prepared 11 :stale 11} (:counts prepared)))))
  (testing "scene group edit: a launch selecting the group lands on its new members"
    (let [[inline prepared] (basis-change (conj (launches "basis" {:beats 1})
                                                {:op :cue/launch :cue-id :front :command-id "basis-front" :grid {:beats 1}
                                                 :source {:adapter :repl :session-id "prep"}})
                                          (fn [rt]
                                            (show/submit! rt :lighting-scene {:op :apply :group-id :front
                                                                              :fixture-ids [(rgb 0) (rgb 1)] :target 0.5})))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (= [[(rgb 0) (rgb 1)]] (landed prepared :front)))
      (is (= {:prepared 12 :installed 8 :rejected 2 :stale 2} (:counts prepared)))))
  (testing "cue selector edit: the cue's launch lands on its new selection"
    (let [[inline prepared] (basis-change (fn [rt]
                                            (show/submit! rt {:op :cue/put :cue (-> (:pair cues) (dissoc :version)
                                                                                    (assoc :selector {:fixture-ids [(rgb 4) (rgb 5)]}))})))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (= [[(rgb 4) (rgb 5)]] (landed prepared :pair)))
      (is (= {:prepared 11 :installed 8 :rejected 2 :stale 1} (:counts prepared)))))
  (testing "definition publish: targets are reused, the capability verdict is worked out again"
    (let [[inline prepared] (basis-change (fn [rt]
                                            (show/submit! rt :definition {:kind :effects :definition
                                                                          (assoc (:wash effects) :version 2 :outputs {:dimmer 0.7})})))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (= {:prepared 11 :installed 7 :rejected 1 :verdict-stale 3} (:counts prepared)))
      (is (= [[2 nil] [2 nil] [2 nil]] (keep #(when (= :wash (:effect-id %)) [(:effect-version %) (:target-resolution %)])
                                     (:instances (first (launch-frame prepared)))))
          "The new revision writes only dimmers, so no head is skipped or refused")))
  (testing "parameter change on a cue: its launches resolve inline and take the new value"
    (let [[inline prepared] (basis-change (fn [rt]
                                            (show/submit! rt {:op :cue/put :cue (-> (:dim cues) (dissoc :version) (assoc :params {:level 0.2}))})))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (= {:prepared 11 :installed 3 :rejected 2 :stale 6} (:counts prepared)))
      (is (= [0.2 0.2 0.2 0.2 0.2 0.2]
             (keep #(when (= :dim (:cue-id %)) (get-in % [:params :level])) (:instances (first (launch-frame prepared))))))))
  (testing "launch cancel: the cancelled launch never fires and its preparation is dropped"
    (let [[inline prepared] (basis-change (fn [rt] (show/submit! rt :cue-cancel {:command-id "basis-3" :reason :operator-cancel})))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (= {:prepared 11 :installed 8 :rejected 2} (:counts prepared)))
      (is (= {:requests {} :prepared {}} (:prep-state prepared)))))
  (testing "epoch change: a restart misses every waiting launch"
    ;; A new epoch invalidates the grid queue, and its command IDs cannot be
    ;; scheduled again, so no prepared launch reaches admission in another
    ;; epoch; the basis check on the epoch is a guard (see the unit test).
    (let [[inline prepared] (basis-change (fn [rt] (show/submit! rt {:op :show/restart})))]
      (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
      (is (empty? (:instances (peek (:frames prepared)))))
      (is (= {:prepared 11} (:counts prepared)))
      (is (= {:requests {} :prepared {}} (:prep-state prepared))))))

(deftest a-role-assignment-edit-moves-a-prepared-role-launch
  ;; A fixture role resolves as a group from [:rig :roles] (#858). Changing
  ;; only the assignment between preparation and the beat must not install
  ;; the targets prepared from the old assignment.
  (let [role-cue {:id :role-front :version 1 :effect-id :dim :selector {:group-id :front.wash}}
        model (assoc (control/new-show {:registry {:effects effects :cues (assoc cues :role-front role-cue)}})
                     :rig (roles/assign {:fixtures fixtures} {:front.wash [(rgb 0) (rgb 1)]}))
        launch {:op :cue/launch :cue-id :role-front :command-id "role-front" :grid {:beats 1}
                :source {:adapter :repl :session-id "prep"}}
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (show/submit! rt launch)
                 (step! 25)
                 (prepare!)
                 (ticks step! 50 475)
                 (show/submit! rt :rig (roles/assign (get-in @(:state rt) [:model :rig])
                                                     {:front.wash [(rgb 2) (rgb 3)]}))
                 (ticks step! 500 900))
               model)]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= [[(rgb 2) (rgb 3)]] (landed prepared :role-front)))
    (is (= 1 (get-in prepared [:counts :prepared])))
    (is (not (contains? (:counts prepared) :installed)) (pr-str (:counts prepared)))))

(deftest stale-work-is-prepared-again-before-its-beat
  ;; A launch on the next bar (beat 4, t = 2000) made stale at beat 1 by a rig
  ;; edit is prepared again from the edited rig and installs on its beat.
  (let [tasks (atom [])
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (submit-all! rt (launches "bar" {:bars 1}))
                 (step! 25)
                 (swap! tasks conj (prepare!))
                 (ticks step! 50 475)
                 (show/submit! rt :rig (assoc-in (get-in @(:state rt) [:model :rig]) [:fixtures 5 :groups] [:stage]))
                 (step! 500)
                 (swap! tasks conj (prepare!))
                 (ticks step! 525 2400)))]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= [0 0 1 1] @tasks) "One task on scheduling, one after the edit")
    (let [[frame before] (launch-frame prepared)]
      (is (< before 4.0))
      (is (<= 4.0 (:beat frame))))
    (is (= [(mapv rgb (range 5))] (landed prepared :rgbs)))
    (is (= {:prepared 22 :installed 9 :rejected 2} (:counts prepared)))))

(defn- put-pair! [rt selection]
  (show/submit! rt {:op :cue/put :cue (-> (:pair cues) (dissoc :version)
                                         (assoc :selector {:fixture-ids selection}))}))

(deftest a-blocked-worker-keeps-only-the-latest-pending-batch
  (let [tasks (atom [])
        entered-old (promise) release-old (promise)
        entered-new (promise) release-new (promise)
        bases (atom [])
        near (launches "near" {:beats 1})
        far (launches "far" {:bars 1})
        initial (fn [rt step!]
                  (step! 0)
                  (submit-all! rt (into far near))
                  (step! 25))
        unrelated! (fn [rt step!]
                     (let [receipt (show/submit! rt {:op :cue/put :cue {:id :unrelated :effect-id :dim}})]
                       (step! 30)
                       (is (= :accepted (:status (deref receipt 1000 nil))))))
        change! (fn [rt step!]
                  (doseq [[t fixture] (map vector (range 50 250 25) (cycle [(rgb 0) (rgb 5)]))]
                    (let [receipt (put-pair! rt [fixture])]
                      (step! t)
                      (is (= :accepted (:status (deref receipt 1000 nil))))))
                  (ticks step! 250 500))
        inline (run-show false (fn [rt step! _]
                                 (initial rt step!)
                                 (unrelated! rt step!)
                                 (change! rt step!)
                                 (ticks step! 525 2100)))
        prepare spatial/prepare-launch
        prepared (with-redefs [spatial/prepare-launch
                               (fn [model command index]
                                 (when (= "far-7" (:command-id command))
                                   (let [targets (get-in model [:registry :cues :pair :selector :fixture-ids])]
                                     (case (count (swap! bases conj targets))
                                       1 (do (deliver entered-old true) (deref release-old 10000 nil))
                                       2 (do (deliver entered-new true) (deref release-new 10000 nil))
                                       nil)))
                                 (prepare model command index))]
                   (run-show #(swap! tasks conj %)
                             (fn [rt step! _]
                               (initial rt step!)
                               (let [[scheduled] (reset-vals! tasks [])
                                     worker (Thread. ^Runnable (first scheduled))
                                     state (get-in rt [:launch-prep :state])]
                                 (is (= 1 (count scheduled)))
                                 (.setDaemon worker true)
                                 (.start worker)
                                 (try
                                   (is (deref entered-old 5000 false))
                                   (unrelated! rt step!)
                                   (is (nil? (:batch @state)) "An unrelated edit leaves in-flight work alone")
                                   (change! rt step!)
                                   (is (empty? @tasks) "Edits never queue another worker while one is in flight")
                                   (is (= ["far-7"] (mapv (comp :command-id second) (get-in @state [:batch :commands])))
                                       "Only the edited, still-waiting cue needs replacement")
                                   (is (= 11 (:not-ready (launch-prep/counts (:launch-prep rt))))
                                       "The owner lands all near launches inline while the worker is blocked")
                                   (deliver release-old true)
                                   (is (deref entered-new 5000 false))
                                   (is (= (disj (set (map :command-id far)) "far-7") (set (keys (:prepared @state))))
                                       "Only still-waiting launches with current inputs become ready")
                                   (deliver release-new true)
                                   (.join worker 5000)
                                   (is (not (.isAlive worker)))
                                   (ticks step! 525 2100)
                                   (finally
                                     (deliver release-old true)
                                     (deliver release-new true)
                                     (.join worker 10000)))))))
        receipts (fn [run]
                   (mapv #(cue-timing/receipt (:model run) (:command-id %)) (into far near)))
        far-id (:instance-id (cue-timing/receipt (:model prepared) "far-7"))
        far-frame (first (filter #(some (comp #{far-id} :id) (:instances %)) (:frames prepared)))
        boundary-frame (first (filter #(<= 4.0 (:beat %)) (:frames inline)))]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= (receipts inline) (receipts prepared)) "Grid receipts, instance IDs and retry data match")
    (is (= [[(rgb 1) (rgb 3)] [(rgb 5)]] @bases) "Only the original and the newest bases reach the worker")
    (is (= {:not-ready 11 :prepared 23 :installed 9 :rejected 2} (:counts prepared)))
    (is (= (:t boundary-frame) (:t far-frame)) "The far burst starts on the first frame at or past beat 4")
    (is (= [[(rgb 5)]] (mapv :targets (filter (comp #{far-id} :id) (:instances far-frame)))))
    (is (= {:requests {} :prepared {}} (:prep-state prepared)))))

(deftest an-unpreparable-launch-can-prepare-again-after-its-cue-is-corrected
  (let [command (nth (launches "corrected" {:bars 1}) 7)
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (put-pair! rt [:missing])
                 (show/submit! rt command)
                 (step! 25)
                 (prepare!)
                 (when-let [state (get-in rt [:launch-prep :state])]
                   (is (= :unpreparable (get-in @state [:prepared (:command-id command)]))))
                 (let [receipt (put-pair! rt [(rgb 4)])]
                   (step! 50)
                   (is (= :accepted (:status (deref receipt 1000 nil)))))
                 (prepare!)
                 (ticks step! 75 2050)))]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= [[(rgb 4)]] (landed prepared :pair)))
    (is (= {:prepared 2 :installed 1} (:counts prepared)))))

(deftest only-group-selectors-prepare-again-after-scene-membership-changes
  (let [front {:op :cue/launch :cue-id :front :command-id "scene-front" :grid {:bars 1}
               :source {:adapter :repl :session-id "prep"}}
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (show/submit! rt :lighting-scene {:op :apply :group-id :front
                                                  :fixture-ids [(rgb 0) (rgb 1) (rgb 2)] :target 0.5})
                 (submit-all! rt (conj (launches "scene" {:bars 1}) front))
                 (step! 25)
                 (prepare!)
                 (let [extra (reduce (fn [n t] (step! t) (+ n (prepare!))) 0 (range 50 500 25))]
                   (is (zero? extra) "Feedback that only changes scene levels does not schedule preparation"))
                 (show/submit! rt :lighting-scene {:op :apply :group-id :front
                                                  :fixture-ids [(rgb 0) (rgb 1)] :target 0.5})
                 (step! 500)
                 (prepare!)
                 (ticks step! 525 2050)))]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= [[(rgb 0) (rgb 1)]] (landed prepared :front)))
    (is (= {:prepared 14 :installed 10 :rejected 2} (:counts prepared)))))

(deftest unpreparable-launches-wait-for-a-relevant-edit
  (let [commands (mapv (fn [id] {:op :cue/launch :cue-id id :command-id (name id) :grid {:bars 1}
                                 :source {:adapter :repl :session-id "prep"}})
                       [:front :late])
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (submit-all! rt commands)
                 (step! 25)
                 (prepare!)
                 (when-let [state (get-in rt [:launch-prep :state])]
                   (is (= {"front" :unpreparable "late" :unpreparable} (:prepared @state))))
                 (show/submit! rt {:op :cue/put :cue {:id :unrelated :effect-id :dim}})
                 (step! 50)
                 (is (zero? (prepare!)) "An unrelated cue edit does not retry failed preparation")
                 (show/submit! rt :lighting-scene {:op :apply :group-id :front
                                                  :fixture-ids [(rgb 4) (rgb 5)] :target 0.5})
                 (show/submit! rt {:op :cue/put :cue {:id :late :effect-id :dim :selector {:fixture-ids [(rgb 2)]}}})
                 (step! 75)
                 (prepare!)
                 (ticks step! 100 2050)))]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= [[(rgb 4) (rgb 5)]] (landed prepared :front)))
    (is (= [[(rgb 2)]] (landed prepared :late)))
    (is (= {:prepared 4 :installed 2} (:counts prepared)))))

(deftest a-prepared-aim-path-refusal-is-counted-at-its-beat
  (let [head {:id :mover :universe 1 :address 45 :position [0 0 -1]
              :channels {:pan [1 2] :tilt [3 4]} :calibration {:motor-rate-deg-per-sec {:pan 90 :tilt 120}}}
        model (update-in (show-model) [:rig :fixtures] conj head)
        effect (aim-paths/definition model {:id :aim :targets [:mover] :points [[-1 0 0] [1 0 0]]
                                           :sync-arrival? true})
        model (-> model (assoc-in [:registry :effects :aim] effect)
                  (assoc-in [:registry :cues :aim] {:id :aim :version 1 :effect-id :aim}))
        [inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (show/submit! rt {:op :cue/launch :cue-id :aim :command-id "aim" :grid {:beats 1}
                                   :source {:adapter :repl :session-id "prep"}})
                 (step! 25)
                 (prepare!)
                 (when-let [state (get-in rt [:launch-prep :state])]
                   (is (map? (get-in @state [:prepared "aim"]))))
                 (ticks step! 50 475)
                 (let [reply (show/submit! rt :rig (update (:rig model) :fixtures
                                                         assoc (count fixtures) (assoc head :position [0 0 -2])))]
                   (step! 500)
                   (is (= :accepted (:status (deref reply 1000 nil)))))
                 (ticks step! 525 600))
               model)
        receipt #(cue-timing/receipt (:model %) "aim")]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= (receipt inline) (receipt prepared)))
    (is (= [:missed :stale-calibration] ((juxt :status :code) (receipt prepared))))
    (is (empty? (landed prepared :aim)))
    (is (= {:prepared 1 :refused 1} (:counts prepared)))))

(deftest one-malformed-launch-leaves-the-rest-of-its-batch-prepared
  ;; Preparing a launch whose targets are not a vector throws on the worker.
  ;; With tasks run synchronously in the owner's cycle the failure must not
  ;; escape it either. Inline admission refuses that launch as before.
  (let [bad {:op :cue/launch :cue-id :dim :command-id "bad" :grid {:beats 1}
             :source {:adapter :repl :session-id "prep"} :launch {:targets :foo}}
        script (fn [rt step! _]
                 (step! 0)
                 (submit-all! rt (conj (launches "batch" {:beats 1}) bad))
                 (ticks step! 25 700))
        inline (run-show false script)
        prepared (run-show :sync script)]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= {:prepared 12 :installed 9 :rejected 2 :unpreparable 1} (:counts prepared)))
    (is (= :missed (:status (cue-timing/receipt (:model prepared) "bad"))))
    (is (nil? (get-in (:model prepared) [:status :error])))))

(deftest a-transport-seek-misses-prepared-launches-as-it-does-inline
  (let [run (fn [prepare?]
              (run-show prepare?
                        (fn [rt step! prepare!]
                          (let [manager (connections/sync (:connections rt))
                                clock! (fn [position at discontinuity?]
                                         (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms at
                                                                            :beat position :bpm 120 :playing? true :confidence 1
                                                                            :discontinuity? discontinuity?}))]
                            (sync/select-source! manager :midi-clock)
                            (clock! 0.25 125 false)
                            (submit-all! rt (launches "seek" {:beats 1}))
                            (step! 125)
                            (prepare!)
                            (clock! 32 150 true)
                            (step! 150)
                            (ticks step! 175 400)))))
        inline (run false) prepared (run true)]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (empty? (:instances (peek (:frames prepared)))))
    (is (= {:prepared 11} (:counts prepared)))
    (is (= {:requests {} :prepared {}} (:prep-state prepared)))))

(deftest a-stopped-transport-holds-prepared-launches-and-resume-does-not-catch-up
  ;; Beat 0.6 at t = 300. Stopped until t = 900, the transport reaches beat 1
  ;; 200 ms after it resumes; the launches land on that frame, not earlier.
  (let [[inline prepared]
        (twins (fn [rt step! prepare!]
                 (step! 0)
                 (submit-all! rt (launches "stop" {:beats 1}))
                 (step! 25)
                 (prepare!)
                 (ticks step! 50 275)
                 (show/submit! rt {:op :transport/set :transport {:playing? false}})
                 (ticks step! 300 875)
                 (show/submit! rt {:op :transport/set :transport {:playing? true}})
                 (ticks step! 900 1300)))
        [frame before] (launch-frame prepared)]
    (is (same-frames? inline prepared) (pr-str (first-diff inline prepared)))
    (is (= 1100 (:t frame)))
    (is (< before 1.0))
    (is (= {:prepared 11 :installed 9 :rejected 2} (:counts prepared)))))

(deftest a-worker-racing-the-beat-never-changes-what-lands
  ;; Each preparation runs on its own thread while the owner ticks on without
  ;; waiting, so it finishes before, during or after its beat. Twenty bursts
  ;; on a quarter-beat grid; the frames match the inline twin throughout.
  (let [threads (atom [])
        run (fn [submit]
              (let [output (atom nil) frames (atom [])
                    rt (show/create-runtime {:model (show-model) :workspace-options nil :effect-log! (fn [_]) :workers 2
                                             :prepare-launches submit
                                             :sink {:send! (fn [universes _] (reset! output (mapv #(bit-and 255 %) (get universes 1))))}})]
                (try
                  (show/tick! rt 0)
                  (doseq [round (range 20)]
                    (let [t0 (* round 500)]
                      (submit-all! rt (launches (str "race-" round) {:beats 1/4}))
                      (doseq [t (range (+ t0 25) (+ t0 501) 25)]
                        (show/tick! rt t)
                        (swap! frames conj [@output (instances rt)]))))
                  {:frames @frames :counts (some-> (:launch-prep rt) launch-prep/counts)}
                  (finally (show/stop! rt)))))
        inline (run nil)
        raced (run (fn [task] (let [thread (Thread. ^Runnable task)] (swap! threads conj thread) (.start thread))))]
    (doseq [^Thread thread @threads] (.join thread 5000))
    (is (= (count (:frames inline)) (count (:frames raced))))
    (is (every? true? (map = (:frames inline) (:frames raced))))
    (let [{:keys [installed not-ready rejected] :or {installed 0 not-ready 0 rejected 0}} (:counts raced)]
      (is (= 220 (+ installed not-ready rejected)) (pr-str (:counts raced))))))

(deftest preparation-reads-only-what-it-can-check
  (let [model (show-model)
        command {:op :cue/launch :cue-id :pair :command-id "p"}
        prepared (spatial/prepare-launch model command)]
    (testing "a selector cue is resolved ahead with its verdict"
      (is (= {:selector {:fixture-ids [(rgb 1) (rgb 3)]} :targets [(rgb 1) (rgb 3)]} (:resolved prepared)))
      (is (= [] (get-in prepared [:verdict :conflicts]))))
    (testing "the prepared-stale? predicate checks command changes and retries"
      (is (not (spatial/prepared-stale? prepared model command)))
      (is (spatial/prepared-stale? prepared model (assoc command :launch {:targets [(rgb 5)]})))
      (is (spatial/prepared-stale? prepared (assoc-in model [:control :history "p"] {:command command}) command)))
    (testing "a volume selector follows moving bodies and is left to the beat"
      (is (nil? (spatial/prepare-launch (assoc-in model [:registry :cues :pair :selector] {:volume-id :orb}) command))))
    (testing "a retried command ID returns its receipt and is left to the beat"
      (is (nil? (spatial/prepare-launch (assoc-in model [:control :history "p"] {:command command}) command))))
    (testing "an unknown cue is left to inline admission, which reports it"
      (is (nil? (spatial/prepare-launch model (assoc command :cue-id :nope)))))
    (testing "a verdict applies only to the definition and rig it read"
      (let [verdict (:verdict prepared)
            instance {:definition (:dim effects) :targets [(rgb 1) (rgb 3)]}
            scoped (assoc command :launch (:resolved prepared))]
        (is (capability/verdict-applies? verdict instance scoped fixtures))
        (is (not (capability/verdict-applies? verdict (assoc instance :definition (assoc (:dim effects) :version 2)) scoped fixtures)))
        (is (not (capability/verdict-applies? verdict instance scoped (into [] fixtures))))
        (is (not (capability/verdict-applies? verdict (assoc instance :targets [(rgb 1)]) scoped fixtures)))))))

(deftest a-prepared-launch-keeps-parameters-a-host-sets-as-it-fires
  ;; A staged cue (#477) gives its queued launch the stage's values as it
  ;; fires. Targets and verdict do not read launch parameters, so the
  ;; prepared work still installs and the instance takes those values.
  (let [model (show-model)
        command {:op :cue/launch :cue-id :pair :command-id "staged" :show-id (:show-id model) :epoch (:epoch model)
                 :source {:adapter :repl :session-id "prep"} :time-ms 0}
        prepared (spatial/prepare-launch model command)
        fired (assoc-in command [:launch :params] {:level 0.3})
        outcomes (atom [])
        ahead (binding [spatial/*prepared-launches* {:lookup {"staged" prepared} :outcome (fn [_ o] (swap! outcomes conj o))}]
                (spatial/apply-command model fired))
        inline (spatial/apply-command model fired)
        instance (get-in ahead [:model :instances (get-in ahead [:ack :instance-id])])]
    (is (= [:installed] @outcomes))
    (is (= inline ahead))
    (is (= 0.3 (get-in instance [:params :level])))
    (is (= [(rgb 1) (rgb 3)] (:targets instance)))))

(deftest work-prepared-in-another-epoch-is-never-installed
  (let [model (show-model)
        command {:op :cue/launch :cue-id :pair :command-id "e" :source {:adapter :repl :session-id "prep"} :time-ms 0}
        prepared (spatial/prepare-launch model command)
        restarted (assoc model :epoch 1)
        fired (assoc command :show-id (:show-id restarted) :epoch 1)
        outcomes (atom [])
        ahead (binding [spatial/*prepared-launches* {:lookup {"e" prepared} :outcome (fn [_ o] (swap! outcomes conj o))}]
                (spatial/apply-command restarted fired))]
    (is (= [:stale] @outcomes))
    (is (= (spatial/apply-command restarted fired) ahead))))

(require '[afterglow.control.model :as control]
         '[afterglow.output.artnet :as artnet]
         '[clojure.pprint :as pprint]
         '[tolglow.knobs :as knobs]
         '[tolglow.show :as show])

(def knob-id "dim")
(def link-id "level")
(def destination {:kind :param :cue-id :wash :param :level})
(def authored-envelope {:attack {:bars 1/3} :release {:phrases 5/7} :accelerate {:beats 1/3}})
(def attack-edit {:bars 2/3})
(def new-envelope (assoc authored-envelope :attack attack-edit))
(def link {:id link-id :destination destination :range [1/7 6/7] :envelope authored-envelope})
(def variable-link {:id "variable" :destination {:kind :variable :variable :owner-voltage}
                    :range [1/3 11/3] :unit :volts})
(def counters (atom {}))

(defn check! [condition assertion data]
  (swap! counters update :checks (fnil inc 0))
  (when-not condition
    (throw (ex-info (name assertion) data))))

(defn equals! [expected actual assertion]
  (check! (= expected actual) assertion {:expected expected :actual actual}))

(defn near! [expected actual assertion]
  (check! (and (number? actual) (< (abs (- (double expected) (double actual))) 1.0e-9))
          assertion {:expected expected :actual actual}))

(defn tick! [{:keys [rt time packets]} ms]
  (let [n (count @packets)]
    (vreset! time ms)
    (show/tick! rt ms)
    (equals! (inc n) (count @packets) :one-captured-artdmx-per-tick)
    (swap! counters update :packets (fnil inc 0))))

(defn submit! [{:keys [rt] :as host} time actor id payload]
  (let [source {:adapter actor :session-id (name actor)}
        receipt (show/submit! rt :command (assoc payload :command-id id :source source))]
    (tick! host time)
    (let [ack (deref receipt 5000 ::missing)]
      (equals! id (:command-id ack) :receipt-command-id)
      (swap! counters update-in [:receipts (:status ack)] (fnil inc 0))
      (select-keys ack [:command-id :status :revision :replaced? :code :message :details]))))

(defn accepted! [host time actor id payload]
  (let [ack (submit! host time actor id payload)]
    (check! (= :accepted (:status ack)) :accepted ack)
    ack))

(defn model []
  (control/new-show
   {:show-id :envelope-owner-replay
    :transport {:playing? true :beat 0.0 :bpm 120.0 :meter {:beats-per-bar 3 :bars-per-phrase 5}}
    :registry {:effects {:wash {:id :wash :version 1
                                :params {:level {:type :number :default 0.0 :bounds [0.0 1.0] :unit :level}
                                         :other {:type :number :default 0.0 :bounds [0.0 1.0]}}
                                :outputs {:dimmer {:op :param :key :level}}}}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :fixture-1 :universe 1 :address 1
                      :channels {:dimmer {:offset 1 :fine-offset 2}}}]}}))

(defn with-show [f]
  (let [packets (atom [])
        time (volatile! 0)
        sink {:send! (fn [universes frame]
                       (equals! #{1} (set (keys universes)) :capture-only-universe)
                       (let [seq-no (inc (mod frame 255))
                             bytes (artnet/artdmx-packet 1 seq-no (get universes 1))]
                         (swap! packets conj (mapv #(bit-and 255 %) bytes))))}
        rt (show/create-runtime {:model (model) :sink sink :physical-now-ms #(deref time) :workspace-options nil})
        host {:rt rt :time time :packets packets}]
    (try
      (accepted! host 0 :repl "launch" {:op :cue/launch :cue-id :wash :launch {:mode :persistent}})
      (accepted! host 0 :repl "create" {:op :knob/create :knob-id knob-id :name "Dim" :links [link variable-link]})
      (f host)
      (finally (show/stop! rt)))))

(defn model-of [{:keys [rt]}] (:model @(:state rt)))
(defn knob-of [host] (get-in (model-of host) [:knobs :knobs knob-id]))

(defn link-of [host id]
  (some #(when (= id (:id %)) %) (:links (knob-of host))))

(defn view-of [host id]
  (some #(when (= id (:id %)) %) (:links (knobs/knob-view (model-of host) knob-id))))

(defn partial-command [id destination expected changes]
  {:op :knob/link :knob-id knob-id :link {:id id :destination destination}
   :expected-envelope expected :envelope-changes changes})

(defn replace-command [saved]
  {:op :knob/link :knob-id knob-id :link saved})

(defn read-sample [{:keys [packets] :as host}]
  (let [model (model-of host)
        knob (knob-of host)
        link (link-of host link-id)
        view (view-of host link-id)
        instance (first (vals (:instances model)))
        value (get-in instance [:params :level])
        packet (peek @packets)
        code (+ (* 256 (nth packet 18)) (nth packet 19))]
    (equals! [65 114 116 45 78 101 116 0 0 80] (subvec packet 0 10) :artdmx-header)
    (equals! (Math/round (* 65535.0 value)) code :16-bit-packet-matches-owner-commit)
    (swap! counters update :samples (fnil inc 0))
    {:time-ms (:time-ms model)
     :beat (get-in model [:transport :beat])
     :code code
     :value value
     :level (knobs/output-level model knob link)
     :velocity (knobs/output-velocity model knob link)
     :target (get-in view [:moving :target :value])
     :motion (select-keys (get-in knob [:motion link-id]) [:beats :from :start :velocity :accel :turn])
     :revision (:revision model)}))

(defn start-following! [host]
  (accepted! host 100 :repl "turn" {:op :knob/set :knob-id knob-id :value 5/6})
  (tick! host 400))

(defn handoff! [edit]
  (with-show
    (fn [{:keys [packets] :as host}]
      (start-following! host)
      (let [before (read-sample host)
            command (case edit
                      :full (replace-command (assoc (link-of host link-id) :envelope new-envelope))
                      :partial (partial-command link-id destination authored-envelope {:attack attack-edit}))
            ack (accepted! host 400 (if (= :full edit) :repl :studio) "edit" command)
            after (read-sample host)
            saved (link-of host link-id)
            view (view-of host link-id)
            trajectory (mapv (fn [ms] (tick! host ms) (read-sample host)) (range 420 1251 20))
            next-sample (first trajectory)
            settled (peek trajectory)]
        (near! 0.8 (:beat after) :same-frozen-beat)
        (near! 13/30 (:level before) :old-level-at-edit)
        (near! 1 (:velocity before) :old-velocity-at-edit)
        (near! 1 (get-in before [:motion :beats]) :old-attack-in-beats)
        (equals! (:level before) (:level after) :same-level-at-edit)
        (equals! (:velocity before) (:velocity after) :same-velocity-at-edit)
        (equals! (:target before) (:target after) :same-target-at-edit)
        (equals! (:value before) (:value after) :same-destination-value-at-edit)
        (equals! (:code before) (:code after) :same-artdmx-value-at-edit)
        (equals! true (:replaced? ack) :reused-saved-link)
        (equals! "edit" (get-in after [:motion :turn]) :owner-replanned-the-move)
        (near! 2 (get-in after [:motion :beats]) :new-attack-in-beats)
        (near! 1.5 (get-in after [:motion :accel]) :new-acceleration-limit)
        (near! (+ 13/30 0.04 (* -0.5 1.5 0.04 0.04)) (:level next-sample) :first-step-with-new-attack)
        (near! 0.94 (:velocity next-sample) :first-velocity-with-new-attack)
        (equals! new-envelope (:envelope saved) :saved-exact-authored-stage-units-and-ratios)
        (equals! new-envelope (:envelope view) :projected-exact-authored-stage-units-and-ratios)
        (equals! [1/7 6/7] (:range saved) :untouched-exact-endpoints)
        (equals! :level (get-in view [:resolved :unit]) :schema-unit-projected)
        (equals! false (contains? saved :unit) :schema-unit-not-authored)
        (equals! {} (:motion settled) :new-motion-settled)
        (equals! (:target before) (:value settled) :settled-at-exact-plain-destination-value)
        {:before before :after after :next next-sample :settled settled
         :ack ack :saved saved :trajectory trajectory :packets @packets}))))

(defn independent-fields! []
  (with-show
    (fn [host]
      (let [initial (link-of host link-id)
            concurrent (assoc initial :range [2/11 8/11] :direction :down)]
        (accepted! host 0 :repl "range-and-direction" (replace-command concurrent))
        (let [ack (accepted! host 0 :studio "attack-after-range" (partial-command link-id destination
                                                                                  (:envelope initial) {:attack attack-edit}))]
          (equals! (assoc concurrent :envelope new-envelope) (link-of host link-id) :concurrent-non-envelope-fields-survive)
          (let [authored (link-of host "variable")
                create (accepted! host 0 :studio "author-variable-release"
                                  (partial-command "variable" (:destination authored) nil {:release {:phrases 2/9}}))
                saved-with-release (link-of host "variable")
                view-with-release (view-of host "variable")
                clear (accepted! host 0 :studio "clear-variable-release"
                                 (partial-command "variable" (:destination authored) (:envelope saved-with-release) {:release nil}))]
            (equals! (assoc authored :envelope {:release {:phrases 2/9}}) saved-with-release :author-unit-and-exact-fraction-survive)
            (equals! :volts (get-in view-with-release [:resolved :unit]) :authored-unit-remains-in-value-projection)
            (equals! authored (link-of host "variable") :clear-last-stage-restores-plain-variable)
            {:range-revision (:revision ack)
             :variable-revisions (mapv :revision [create clear])
             :saved (link-of host link-id)
             :authored-variable (link-of host "variable")}))))))

(defn duration-validation! []
  (with-show
    (fn [host]
      (let [initial (link-of host link-id)
            authored (assoc-in initial [:envelope :release] {:phrases 1.0})
            js-baseline (assoc-in (:envelope authored) [:release :phrases] 1)]
        (accepted! host 0 :repl "whole-float-release" (replace-command authored))
        (let [ack (accepted! host 0 :studio "whole-number-round-trip"
                             (partial-command link-id destination js-baseline {:attack attack-edit}))
              saved (link-of host link-id)
              revision (:revision (model-of host))
              refused (submit! host 0 :studio "invalid-duration"
                               (partial-command link-id destination (:envelope saved) {:attack {:bars -1}}))]
          (equals! (assoc-in authored [:envelope :attack] attack-edit) saved :whole-number-wire-shape-preserves-authored-double)
          (check! (float? (get-in saved [:envelope :release :phrases])) :untouched-stage-is-still-double saved)
          (equals! :rejected (:status refused) :invalid-duration-rejected)
          (equals! :invalid-knob (:code refused) :invalid-duration-owner-code)
          (equals! saved (link-of host link-id) :invalid-duration-leaves-link-unchanged)
          (equals! revision (:revision (model-of host)) :invalid-duration-does-not-advance-model-revision)
          {:accepted ack :rejected refused :saved saved})))))

(defn reject! [host id command]
  (let [before (knob-of host)
        revision (:revision (model-of host))
        ack (submit! host 400 :studio id command)]
    (equals! :rejected (:status ack) :stale-edit-rejected)
    (equals! :invalid-knob (:code ack) :stale-edit-owner-code)
    (check! (re-find #"link changed" (:message ack)) :stale-edit-identified-as-conflict ack)
    (equals! before (knob-of host) :rejected-edit-leaves-link-and-motion-unchanged)
    (equals! revision (:revision (model-of host)) :rejected-edit-does-not-advance-model-revision)
    ack))

(defn stale-edits! [conflict]
  (with-show
    (fn [host]
      (start-following! host)
      (let [initial (link-of host link-id)
            expected (:envelope initial)
            stale (partial-command link-id destination expected {:attack attack-edit})
            concurrent (case conflict
                         :release (replace-command (assoc-in initial [:envelope :release] {:phrases 7/9}))
                         :attack (replace-command (assoc-in initial [:envelope :attack] {:bars 1/2}))
                         :destination (replace-command (assoc-in initial [:destination :param] :other))
                         :deleted {:op :knob/unlink :knob-id knob-id :link-id link-id})
            first-ack (accepted! host 400 :repl "concurrent-repl-edit" concurrent)
            reject-ack (reject! host "stale-partial-edit" stale)]
        (cond-> {:concurrent first-ack :stale reject-ack :link-after-stale (link-of host link-id)}
          (= :release conflict)
          (assoc :rebased
                 (let [current (link-of host link-id)
                       rebase-ack (accepted! host 400 :studio "rebased-edit"
                                             (partial-command link-id destination (:envelope current) {:attack attack-edit}))]
                   (equals! (assoc-in current [:envelope :attack] attack-edit) (link-of host link-id) :rebased-edit-retains-new-release)
                   rebase-ack)))))))

(defn packet-hash [packets]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (doseq [packet packets] (.update digest (byte-array (map unchecked-byte packet))))
    (.formatHex (java.util.HexFormat/of) (.digest digest))))

(defn summarize [{:keys [packets] :as result}]
  (-> result
      (dissoc :trajectory :packets)
      (assoc :packet-count (count packets) :packet-sha256 (packet-hash packets))))

(let [[mode tolglow-rev paired-rev overlay] *command-line-args*
      baseline (handoff! :full)
      baseline-repeated (handoff! :full)
      candidate (when (= "candidate" mode) (handoff! :partial))]
  (equals! baseline baseline-repeated :frozen-show-time-repeats-full-artdmx-and-owner-state)
  (when candidate
    (equals! (:trajectory baseline) (:trajectory candidate) :partial-and-full-edits-follow-same-trajectory)
    (equals! (:packets baseline) (:packets candidate) :partial-and-full-edits-produce-identical-artdmx))
  (let [result (cond-> {:revisions {:tolglow tolglow-rev :afterglow paired-rev
                                   :knobs-overlay-blob (not-empty overlay) :java (System/getProperty "java.version")}
                        :repl-full (summarize baseline)
                        :repl-replay-equal true}
                 candidate (assoc :studio-partial (summarize candidate)
                                  :studio-and-repl-packets-equal true
                                  :independent-fields (independent-fields!)
                                  :duration-validation (duration-validation!)
                                  :stale (into {} (map (juxt identity stale-edits!) [:attack :release :destination :deleted]))))]
    (pprint/pprint (assoc result :counters @counters)))
  (shutdown-agents))

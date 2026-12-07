(ns tolglow.rig.xrig-test
  "The translation record, tolglow-xrig/1 (#887): schema validity, pure apply
  without a model, staleness when a target fixture moves, hand choices that
  invalidate only their dependants, counterfactual rule tables and stable
  decision IDs."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.compiler.capability :as capability]
            [tolglow.integrations.providers :as providers]
            [tolglow.json-schema :as schema]
            [tolglow.persistence :as persistence]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]
            [tolglow.rig.translate :as translate]
            [tolglow.rig.translate-test :as tt]
            [tolglow.rig.xrig :as xrig]
            [tolglow.showcase :as showcase]))

(def ^:private xrig-schema (delay (schema/load-schema "schemas/xrig-1.schema.json")))

(defn- errors [record]
  ;; Through a JSON round trip, so the record is checked as it is exported.
  (schema/errors @xrig-schema @xrig-schema (json/read-str (json/write-str record)) []))

(defn- source
  "The translate test show plus a cue on the back pixel strip, a role the
  movers-pars rig does not have."
  []
  (update @tt/source :registry registry/publish :cues {:id :strip :effect-id :wave :selector {:group-id :back.pixel}}))

(defn- ids [record] (mapv #(get % "id") (get record "decisions")))

(defn- by-id [record] (into {} (map (juxt #(get % "id") identity)) (get record "decisions")))

(defn- move-fixture [model id dx]
  (update-in model [:rig :fixtures]
             (fn [fs] (mapv #(cond-> % (= id (:id %)) (update-in [:position 0] + dx)) fs))))

(deftest the-showcase-translates-to-a-record-that-validates
  (let [s (showcase/model)
        record (xrig/record s :movers-pars-pixels)]
    (is (empty? (errors record)))
    (is (= "tolglow-xrig/1" (get record "schema")))
    (is (apply distinct? (ids record)) "decision IDs are unique")
    (testing "every source role is in the role map; absent ones stay dark by default"
      (is (= "back.pixel" (get-in record ["roles" "back.pixel"])))
      (is (nil? (get-in record ["roles" "overhead.beam"])))
      (is (= {"id" "dark"} (first (get (get (by-id record) "d-role-overhead.beam") "candidates")))))
    (testing "a record with a hand choice still validates"
      (is (empty? (errors (xrig/choose record "d-role-overhead.beam" "to:back.beam" "2026-12-07T12:00:00Z")))))))

(deftest the-example-in-the-repository-validates
  (let [example (json/read-str (slurp (io/resource "schemas/xrig-1.example.json")))]
    (is (empty? (schema/errors @xrig-schema @xrig-schema example [])))))

(deftest decision-ids-are-identical-across-runs
  (let [a (xrig/record (source) :movers-pars) b (xrig/record (source) :movers-pars)]
    (is (= (ids a) (ids b)))
    (is (= a b) "the whole record, inputs digests included")))

(deftest apply-is-pure-and-needs-no-model
  (let [s (source) record (xrig/record s :movers-pars)]
    (with-redefs [providers/request (fn [& _] (throw (ex-info "no model backend" {})))
                  providers/new-stream (fn [& _] (throw (ex-info "no model backend" {})))]
      (let [one (xrig/apply-record s :movers-pars record)
            two (xrig/apply-record s :movers-pars record)]
        (is (= (get-in record ["result" "digest"]) (:digest one) (:digest two)))))
    (testing "a model's choice applies from the record alone"
      (let [chosen (update record "decisions"
                           (fn [ds] (mapv #(cond-> % (= "d-role-back.pixel" (get % "id"))
                                             (assoc "chosen" "to:back.beam" "by" "model" "log" "dec-000001"))
                                          ds)))]
        (is (empty? (errors chosen)))
        (with-redefs [providers/request (fn [& _] (throw (ex-info "no model backend" {})))]
          (is (= (:digest (xrig/apply-record s :movers-pars chosen))
                 (:digest (xrig/apply-record s :movers-pars chosen)))))))))

(deftest moving-one-target-fixture-marks-only-what-read-it
  (let [s (source)
        target (reference/model :movers-pars)
        record (xrig/record s target)
        ;; front-par-2 sits inside the rig box, so the frames do not change.
        moved (move-fixture target :front-par-2 0.3)]
    (is (= (translate/fingerprint (:rig (reference/model :movers-pars))) (get-in record ["target" "rig" "digest"])))
    (testing "only the role assignment that reads front-par-2"
      (is (= ["d-role-front.wash"] (xrig/stale record s moved))))
    (testing "deriving it again leaves every other decision byte-equal"
      (let [refreshed (xrig/refresh record s moved)
            old (by-id record) new (by-id refreshed)]
        (is (= (ids record) (ids refreshed)))
        (doseq [id (ids record) :when (not= id "d-role-front.wash")]
          (is (= (get old id) (get new id)) id))
        (is (not= (get-in old ["d-role-front.wash" "inputs"]) (get-in new ["d-role-front.wash" "inputs"])))
        (is (empty? (xrig/stale refreshed s moved)))
        (is (empty? (errors refreshed)))))
    (testing "a mover only an absent role could use marks that role's decision"
      (is (= ["d-role-back.pixel"] (xrig/stale record s (move-fixture target :back-mover-2 0.2)))))))

(deftest a-hand-choice-records-a-human-and-invalidates-only-its-dependants
  (let [s (source)
        record (xrig/record s :movers-pars)
        role "d-role-back.pixel"
        chosen (xrig/choose record role "to:back.beam")
        dependants (set (keep #(when (some #{role} (get % "depends")) (get % "id")) (get record "decisions")))]
    (is (= #{"d-cue-strip-selector"} dependants))
    (is (= "human" (get-in (by-id chosen) [role "by"])))
    (is (= dependants (set (keep #(when (get % "stale") (get % "id")) (get chosen "decisions")))))
    (is (= (sort dependants) (xrig/stale chosen s :movers-pars)))
    (testing "refreshing derives the dependants again and keeps the rest"
      (let [refreshed (xrig/refresh chosen s :movers-pars)
            old (by-id chosen) new (by-id refreshed)]
        (is (= "back.beam" (get-in refreshed ["roles" "back.pixel"])))
        (is (= "human" (get-in new [role "by"])))
        (is (= #{"back-mover-1" "back-mover-2" "back-mover-3" "back-mover-4"}
               (set (keys (get-in new [role "detail" "mapping"]))))
            "the chosen role's assignment is derived for its choice")
        (is (= "back.beam" (get-in new ["d-cue-strip-selector" "detail" "role"])))
        (doseq [id (ids chosen) :when (not (contains? (conj dependants role) id))]
          (is (= (get old id) (get new id)) id))
        (testing "and the strip cue is carried, on the movers"
          (let [{:keys [model digest]} (xrig/apply-record s :movers-pars refreshed)]
            (is (= digest (get-in refreshed ["result" "digest"])))
            (is (not= digest (get-in record ["result" "digest"])))
            (is (= (roles/selector :back.beam) (get-in model [:registry :cues :strip :selector])))
            (is (empty? (translate/definition-errors model)))))))
    (testing "a choice that is not a candidate is refused"
      (is (thrown? clojure.lang.ExceptionInfo (xrig/choose record role "to:nowhere"))))))

(deftest a-counterfactual-rule-table-lists-only-what-changes
  (let [s (source)
        target @tt/doubled
        record (xrig/record s target)
        other (assoc translate/rules :id "xrig-rules/counterfactual" :horizontal-axes [0 1 2])
        changed (xrig/counterfactual record s target other)
        ;; Only a scalar metre length scales by the horizontal mean.
        expected (sort (keep #(when (and (= "XR2" (get % "rule")) (number? (get-in % ["detail" "scale"])))
                                (get % "id"))
                             (get record "decisions")))]
    (is (seq expected))
    (is (= expected changed))
    (testing "the same table changes nothing"
      (is (empty? (xrig/counterfactual record s target translate/rules))))
    (testing "applying under another table needs that table named"
      (is (thrown? clojure.lang.ExceptionInfo (xrig/apply-record s target (xrig/record s target {:rules other})))))))

(deftest an-unknown-parameter-can-be-scaled-by-hand
  (let [s (source)
        target @tt/doubled
        record (xrig/record s target)
        id "d-effect-wave-1-level"
        chosen (xrig/refresh (xrig/choose record id "scaled") s target)
        {:keys [model]} (xrig/apply-record s target chosen)]
    (is (= "kept" (get-in (by-id record) [id "chosen"])))
    (is (= 0.8 (get-in (:model (xrig/apply-record s target record)) [:registry :effects :wave :params :level :default])))
    (is (= 1.6 (get-in model [:registry :effects :wave :params :level :default])))
    (is (= "human" (get-in (by-id chosen) [id "by"])))))

(deftest the-record-is-saved-with-the-translated-show
  (let [s (source)
        model (xrig/translate-show s :movers-pars {:policy {:seed 887}})
        record (xrig/saved-record model)]
    (is (empty? (errors record)))
    (is (= (get-in record ["result" "digest"]) (xrig/result-digest model)) "saving it beside the show leaves the digest alone")
    (is (some? (persistence/validate-model model)))
    (testing "it survives a save and load and still applies to the same show"
      (let [loaded (:model (persistence/read-string (persistence/write-string model)))]
        (is (= record (xrig/saved-record loaded)))
        (is (= (get-in record ["result" "digest"]) (:digest (xrig/apply-record s :movers-pars (xrig/saved-record loaded)))))))
    (testing "a broken record is refused on save"
      (is (thrown? clojure.lang.ExceptionInfo
                   (persistence/validate-model (assoc-in model [:extensions translate/record-key "decisions"] "none")))))
    (testing "translating a translated show does not carry the old record"
      (is (nil? (xrig/saved-record (:model (translate/translate model :pars))))))))

(defn- showcase-on-pars
  "The showcase on the pars-strip rig with its overhead and floor beams put
  onto the front and back pars by hand."
  [s]
  (-> (xrig/record s :pars-strip)
      (xrig/choose "d-role-overhead.beam" "to:front.wash")
      (xrig/choose "d-role-floor.beam" "to:back.wash")
      (xrig/refresh s :pars-strip)))

(deftest motion-on-fixed-heads-is-a-capability-decision
  (let [s (showcase/model)
        record (showcase-on-pars s)
        xj3 (filter #(= "XJ3" (get % "rule")) (get record "decisions"))
        by (by-id record)
        {:keys [model]} (xrig/apply-record s :pars-strip record)
        fixtures (get-in model [:rig :fixtures])]
    (is (empty? (errors record)))
    (testing "each mover effect now on pars gets one, depending on the role choice that put it there"
      (is (= "static" (get-in by ["d-effect-searchlight-drift-1-capability-aim" "chosen"])))
      (is (= ["static" "drop"] (mapv #(get % "id") (get-in by ["d-effect-searchlight-drift-1-capability-aim" "candidates"]))))
      (is (= ["d-role-overhead.beam"] (get-in by ["d-effect-searchlight-drift-1-capability-aim" "depends"])))
      (testing "an effect that only moves has nothing to keep"
        (is (= ["drop"] (mapv #(get % "id") (get-in by ["d-effect-aim-lfo-1-capability-aim" "candidates"])))))
      (is (every? #(= "judgement" (get % "class")) xj3)))
    (testing "every carried effect with explicit targets launches: no head is asked for an attribute it lacks"
      (doseq [[id e] (get-in model [:registry :effects]) :when (sequential? (:targets e))]
        (is (empty? (capability/skipped e fixtures)) id)))
    (testing "static keeps the colour and level on the pars and skips the aim"
      (let [e (get-in model [:registry :effects :searchlight-drift])]
        (is (not-any? #(= :aim (:attribute %)) (registry/output-entries (:outputs e))))
        (is (some #(= :dimmer (:attribute %)) (registry/output-entries (:outputs e))))
        (is (empty? (translate/definition-errors model)))))))

(deftest a-capability-choice-changes-only-its-effect
  (let [s (showcase/model)
        record (showcase-on-pars s)
        id "d-effect-searchlight-drift-1-capability-aim"
        dropped (xrig/refresh (xrig/choose record id "drop") s :pars-strip)
        old (by-id record) new (by-id dropped)
        before (:model (xrig/apply-record s :pars-strip record))
        after (:model (xrig/apply-record s :pars-strip dropped))]
    (is (empty? (xrig/stale (xrig/choose record id "drop") s :pars-strip)) "nothing depends on it")
    (is (= "human" (get-in new [id "by"])))
    (doseq [d (ids record) :when (not= d id)] (is (= (get old d) (get new d)) d))
    (is (nil? (get-in after [:registry :effects :searchlight-drift])))
    (is (= (dissoc (get-in before [:registry :effects]) :searchlight-drift) (get-in after [:registry :effects])))
    (is (some #(= {"kind" "effect" "id" "searchlight-drift" "reason" "capability-dropped"}
                  (select-keys % ["kind" "id" "reason"]))
              (get-in dropped ["report" "lost"])))))

(deftest a-target-head-gaining-pan-and-tilt-marks-the-decision-stale
  (let [s (showcase/model)
        record (showcase-on-pars s)
        target (update-in (reference/model :pars-strip) [:rig :fixtures]
                          (fn [fs] (mapv #(cond-> % (= :front-par-1 (:id %))
                                            (update :channels assoc :pan {:offset 20} :tilt {:offset 21}))
                                         fs)))
        stale (set (xrig/stale record s target))]
    (is (contains? stale "d-effect-searchlight-drift-1-capability-aim"))
    (is (not (contains? stale "d-effect-mover-orbit-1-capability-aim")) "that one is on the back pars")))

(deftest no-capability-decision-when-every-head-takes-every-attribute
  (is (not-any? #(= "XJ3" (get % "rule")) (get (xrig/record (showcase/model) (showcase/model)) "decisions")))
  (is (not-any? #(= "XJ3" (get % "rule")) (get (xrig/record (source) @tt/doubled) "decisions"))))

(deftest an-operator-drops-a-cue-on-purpose-and-can-keep-it-again
  (let [s (source) record (xrig/record s :movers-pars)
        dropped (xrig/refresh (xrig/drop-cue record :pair "2026-12-07T17:00:00Z") s :movers-pars)
        d (get (by-id dropped) "d-drop-cue-pair")
        applied (xrig/apply-record s :movers-pars dropped)]
    (is (empty? (errors dropped)))
    (is (= ["operator" "XO2" "lost" "human"] [(get d "class") (get d "rule") (get d "chosen") (get d "by")]))
    (is (nil? (get-in applied [:model :registry :cues :pair])) "audition and apply leave the cue out")
    (is (some? (get-in (xrig/apply-record s :movers-pars record) [:model :registry :cues :pair])))
    (is (= (get-in dropped ["result" "digest"]) (:digest applied)) "the record still replays its own result")
    (is (some #(= {"kind" "cue" "id" "pair" "reason" "dropped-by-operator"} %) (get-in dropped ["report" "lost"])))
    (is (= [] (xrig/stale dropped s :movers-pars)))
    (is (= "2026-12-07T17:00:00Z" (get d "at")) "refresh keeps when the operator dropped it")
    (is (not-any? #(and (= "cue" (get % "kind")) (= "pair" (second (get % "subject")))) (get dropped "decisions"))
        "the dropped cue's own decisions go with it")
    (testing "dropping a cue the translation already lost lists it once"
      (let [both (xrig/refresh (xrig/drop-cue record :strip) s :movers-pars)]
        (is (= 1 (count (filter #(= "strip" (get % "id")) (get-in both ["report" "lost"])))))))
    (let [kept (xrig/refresh (xrig/choose dropped "d-drop-cue-pair" "keep") s :movers-pars)]
      (is (= (get-in record ["result" "digest"]) (get-in kept ["result" "digest"])) "keep brings the cue back"))))

(ns tolglow.rig.translate
  "Deterministic cross-rig translation of a show (#883, spec
  docs/research/native-agent/cross-rig.md section 1).

  translate takes a source show model and a target (a reference rig ID or a
  show model whose rig is the destination) and returns a new show document for
  the target rig plus a record of every decision. No model is involved: a
  versioned rule table (`rules`) decides, and what it cannot decide is listed
  as open (a default was used, alternatives exist) or blocked (the operator
  must choose).

  The rules implemented here:

  - XR16 same rig: equal rig fingerprints (geometry, channels and groups, not
    DMX addresses) translate as the identity.
  - XR1 frames: a world point in a position parameter keeps its rig-box
    coordinates (tolglow.rig.roles/npos), so stage centre stays stage centre.
  - XR2 / XR14 spatial scale: a metre-typed parameter scales by the rig-box
    extent ratio. A vector scales per axis, keeping its proportion to the rig
    (engineering default D40); a scalar scales by the geometric mean of the
    horizontal ratios, so a circle stays a circle. Bounds widen with it.
  - XR3 fixture assignment inside a matched fixture role: a minimum-cost
    assignment on normalised distance plus a capability mismatch penalty, ties
    broken by patch order. For unequal counts each target head follows the
    nearest source head, so a bigger target fills the matched role (D41) and a
    smaller one lists the source heads nobody follows.
  - XR4 / XR5 explicit targets, `{:fixture-ids …}` and `{:group-id …}`
    selectors map through that assignment; a selector that is exactly a role
    stays a role selector.
  - XR12 timing: beats, bars and phrases are unchanged; explicit millisecond
    durations are kept and listed. translate-run-record carries a run record
    (tolglow.integrations.live-runs) over on the same beats.
  - XR13 aim paths: an aim path's editor points keep their rig-box place and
    the path is published again on the target (tolglow.aim-paths), so a
    :sync-arrival? move is solved against the target heads' mounts and motor
    rates and stretches at launch instead of being limited.
  - XJ2 a source role the target lacks stays dark unless a choice puts it on
    a target role no source role uses. XJ3 an effect whose explicit target
    heads lack an attribute it writes would be refused at launch, so it
    keeps the rest of its look without that attribute on those heads
    (\"static\" or \"skip\") or, when nothing would be left, is dropped; the
    substitution table's transforms (#884) join as candidates in #1314.
  - XR15 identity: a new show ID and epoch, no running instance carried (each
    is listed), no source fixture ID or position left in the result, and a
    provenance entry under [:extensions ::provenance].

  Levels are kept as authored (D42). A parameter without a :unit is never
  scaled; numeric ones are listed as open (XJ7). Volumes (XR5) move as
  geometry: centre by rig-box place, offsets per axis, radii, sizes and
  falloffs uniformly; their membership is recomputed on the target. A literal
  aim point keeps its rig-box place. An aim computed from anything else is
  reported as open, not guessed.

    (require '[tolglow.rig.translate :as translate]
             '[tolglow.rig.reference :as reference])
    (def result (translate/translate (reference/model :pars) :pars-strip))
    (:model result)                 ; the translated show document
    (translate/summary result)      ; every open, blocked or lost item
    (get-in result [:record :digest])

  Everything here is pure."
  (:require [afterglow.runtime.replay :as replay]
            [clojure.string :as str]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.capability :as capability]
            [tolglow.registry :as registry]
            [tolglow.rig.geometry :as geometry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]))

(def rules
  "The rule table version and its constants. A change to any constant or to
  what a rule does needs a new version."
  {:id "xrig-rules/1"
   :capability-penalty 0.5
   :optimal-assignment-max-heads 64
   :horizontal-axes [0 2]})

(defn- label [x] (cond (keyword? x) (subs (str x) 1) (string? x) x :else (str x)))

(defn- by-label [a b] (compare (label a) (label b)))

(def record-key
  "Where tolglow.rig.xrig saves a show's translation record in its extensions.
  A translation never carries its source's record over."
  ::record)

;; Frames ---------------------------------------------------------------------

(defn- frame
  "The rig box of fixtures: :min, :max and per-axis :extent in metres."
  [fixtures]
  (let [[lo hi] (geometry/bounds (keep geometry/fixture-position fixtures))]
    {:min (mapv double lo) :max (mapv double hi) :extent (mapv #(- (double %2) (double %1)) lo hi)}))

(defn- ratios
  "Per-axis target/source extent ratios. An axis without extent on either
  side keeps scale 1."
  [source target]
  (mapv (fn [s t] (if (or (< s 1e-9) (< t 1e-9)) 1.0 (/ t s))) (:extent source) (:extent target)))

(defn- uniform-ratio [rules ratios]
  (let [hs (map #(nth ratios %) (:horizontal-axes rules))]
    (Math/pow (reduce * 1.0 hs) (/ 1.0 (count hs)))))

(defn- map-point
  "XR1: a source world point to the target world point with the same rig-box
  coordinates. An axis without source extent keeps its offset from the
  source box's minimum."
  [source target point]
  (mapv (fn [p lo s-ext t-lo t-ext]
          (let [p (double p)]
            (if (< s-ext 1e-9)
              (+ t-lo (- p lo))
              (+ t-lo (* t-ext (/ (- p lo) s-ext))))))
        point (:min source) (:extent source) (:min target) (:extent target)))

;; Fingerprint ------------------------------------------------------------------

(defn fingerprint
  "XR16: a digest of what a translation reads from a rig: each head's ID,
  position, channel names, groups and beam angle, and the declared roles. DMX
  addresses and universes are left out."
  [rig]
  (replay/digest
   {:heads (mapv (fn [f] {:id (:id f) :fixture-id (:fixture-id f) :pixel-layout-id (:pixel-layout-id f)
                          :position (some->> (geometry/fixture-position f) (mapv double))
                          :channels (into (sorted-set) (map label) (keys (:channels f)))
                          :groups (into (sorted-set) (map label) (:groups f))
                          :beam-angle (:beam-angle f)})
                 (:fixtures rig))
    :roles (:roles rig)}))

;; Decisions --------------------------------------------------------------------

(defn decision-id
  "A decision's stable ID, derived from its kind and subject only (the
  parameter or facet it decides for that subject), never from its outcome, so
  two runs over the same inputs name every decision the same way (#887)."
  [{:keys [kind id version param facet]}]
  (str/join "-" (cons "d" (map label (remove nil? [kind id version (or param facet)])))))

(defn- role-decision-id [role] (decision-id {:kind :role :id role}))

(defn- chosen
  "The candidate chosen for decision d: the caller's choice when it names one
  of d's candidates, else d's default."
  [choices d]
  (let [c (:chosen (get choices (decision-id d)))]
    (if (some #{c} (:candidates d)) c (:default d))))

(defn- fixture-reads
  "What a rule reads of a target fixture: everything but its DMX address."
  [f]
  (dissoc f :address :universe))

;; Assignment -------------------------------------------------------------------

(defn- capabilities [fixture]
  (let [channels (set (keys (:channels fixture)))]
    (cond-> #{}
      (some channels [:red :green :blue :color]) (conj :color)
      (some channels [:pan :tilt]) (conj :movement)
      (some channels [:dimmer :intensity]) (conj :dimmer)
      (some channels [:white]) (conj :white)
      (some channels [:strobe :shutter]) (conj :strobe)
      (some channels [:zoom]) (conj :zoom))))

(defn- head-cost
  "Normalised rig-box distance plus the capability mismatch penalty."
  [{source-box :source target-box :target rules :rules} s t]
  (let [ps (roles/npos source-box (or (geometry/fixture-position s) [0 0 0]))
        pt (roles/npos target-box (or (geometry/fixture-position t) [0 0 0]))
        distance (Math/sqrt (reduce + (map #(let [d (- (double %1) (double %2))] (* d d)) ps pt)))
        cs (capabilities s) ct (capabilities t)
        union (into cs ct)
        mismatch (if (empty? union) 0.0
                     (/ (double (count (remove (fn [c] (and (cs c) (ct c))) union))) (count union)))]
    (+ distance (* (:capability-penalty rules) mismatch))))

(defn- hungarian
  "Minimum-cost perfect assignment for a square cost matrix (vector of row
  vectors). Returns a vector: row i -> column. O(n^3) (Kuhn 1955, with the
  potentials of Jonker and Volgenant). Ties resolve to the lowest column."
  [cost]
  (let [n (count cost)
        inf Double/POSITIVE_INFINITY
        u (double-array (inc n)) v (double-array (inc n))
        p (int-array (inc n)) way (int-array (inc n))]
    (doseq [i (range 1 (inc n))]
      (aset p 0 (int i))
      (let [minv (double-array (inc n) inf)
            used (boolean-array (inc n))]
        (loop [j0 0]
          (aset used j0 true)
          (let [i0 (aget p j0)
                [delta j1]
                (loop [j 1 delta inf j1 0]
                  (if (> j n)
                    [delta j1]
                    (if (aget used j)
                      (recur (inc j) delta j1)
                      (let [cur (- (double (get-in cost [(dec i0) (dec j)])) (aget u i0) (aget v j))]
                        (when (< cur (aget minv j))
                          (aset minv j cur)
                          (aset way j (int j0)))
                        (if (< (aget minv j) delta)
                          (recur (inc j) (aget minv j) j)
                          (recur (inc j) delta j1))))))]
            (doseq [j (range (inc n))]
              (if (aget used j)
                (do (aset u (aget p j) (+ (aget u (aget p j)) delta))
                    (aset v j (- (aget v j) delta)))
                (aset minv j (- (aget minv j) delta))))
            (if (zero? (aget p j1))
              (loop [j1 j1]
                (when-not (zero? j1)
                  (let [j0 (aget way j1)]
                    (aset p j1 (aget p j0))
                    (recur j0))))
              (recur j1))))))
    (let [result (int-array n)]
      (doseq [j (range 1 (inc n))]
        (when (pos? (aget p j)) (aset result (dec (aget p j)) (int (dec j)))))
      (vec result))))

(defn- assign-role
  "Target head ID -> source head ID for one matched role (XR3)."
  [boxes source-heads target-heads]
  (let [ns (count source-heads) nt (count target-heads)
        cost (fn [s t] (head-cost boxes s t))]
    (if (and (= ns nt) (<= ns (:optimal-assignment-max-heads (:rules boxes))))
      (let [matrix (mapv (fn [s] (mapv #(cost s %) target-heads)) source-heads)
            columns (hungarian matrix)]
        (into {} (map-indexed (fn [i j] [(:id (nth target-heads j)) (:id (nth source-heads i))])) columns))
      ;; Unequal counts: the source behaviour as a function of place, sampled at
      ;; each target head. Ties go to the earlier source head in patch order.
      (into {} (map (fn [t] [(:id t) (:id (apply min-key #(cost % t) (reverse source-heads)))])) target-heads))))

(defn- head-roles
  "Role keyword -> heads in patch order, most specific roles first, so each
  head is assigned in exactly one role."
  [groups]
  (sort-by (fn [[r]] [(if (:ordinal (roles/parse r)) 0 1) (label r)]) groups))

(defn- head-reads
  "What assignment reads of a head: its ID, rig-box place and capabilities."
  [box f]
  {:id (:id f)
   :npos (mapv double (roles/npos box (or (geometry/fixture-position f) [0 0 0])))
   :capabilities (into (sorted-set) (map label) (capabilities f))})

(defn- role-choice
  "The unused target role chosen for an absent source role, or nil (dark)."
  [choices role candidates]
  (let [c (chosen choices {:kind :role :id role :default "dark" :candidates candidates})]
    (when (str/starts-with? c "to:") (keyword (subs c 3)))))

(defn- assignment
  "XR3 over every role both rigs declare or propose. A source role the target
  lacks stays dark unless a choice puts it onto a target role no source role
  uses (#887). Returns {:target->source {tid sid} :source->targets {sid [tid …]}
  :roles {…} :decisions [role decision …] :source-role-of {sid role}
  :unassigned-source [sid …] :unassigned-target [tid …]}."
  [source-rig target-rig boxes choices]
  (let [s-map (roles/role-map source-rig) t-map (roles/role-map target-rig)
        s-by-id (into {} (map (juxt :id identity)) (:fixtures source-rig))
        t-by-id (into {} (map (juxt :id identity)) (:fixtures target-rig))
        t-order (into {} (map-indexed (fn [i f] [(:id f) i])) (:fixtures target-rig))
        t-groups (:groups t-map)
        ordered (head-roles (:groups s-map))
        step (fn [[mapping done-s done-t matched] [r s-heads t-role]]
               (let [s-free (vec (remove done-s s-heads))
                     t-free (vec (remove done-t (get t-groups t-role)))]
                 (if (or (empty? s-free) (empty? t-free))
                   [mapping done-s done-t matched]
                   (let [m (assign-role boxes (mapv s-by-id s-free) (mapv t-by-id t-free))]
                     [(merge mapping m) (into done-s s-free) (into done-t t-free)
                      (assoc matched r {:source (count s-free) :target (count t-free) :target-role t-role
                                        :source-heads s-free :target-heads t-free :mapping m})]))))
        by-name (reduce step [{} #{} #{} (sorted-map-by by-label)] (map (fn [[r hs]] [r hs r]) ordered))
        [_ named-s named-t named] by-name
        absent (first (reduce (fn [[acc seen] [r hs]]
                                (let [free (vec (remove (into named-s seen) hs))]
                                  (if (seq free) [(conj acc [r free]) (into seen free)] [acc seen])))
                              [[] #{}] ordered))
        unused (vec (for [[r hs] (head-roles t-groups)
                          :when (and (seq hs) (not-any? named-t hs) (not (contains? (:groups s-map) r)))]
                      r))
        candidates (into ["dark"] (map #(str "to:" (label %))) unused)
        choice (into {} (for [[r _] absent] [r (role-choice choices r candidates)]))
        [mapping _ _ matched] (reduce step by-name (keep (fn [[r hs]] (when-let [t (choice r)] [r hs t])) absent))
        followed (set (vals mapping))
        sorted-mapping (fn [m] (into (sorted-map-by (fn [a b] (compare (t-order a) (t-order b)))) m))
        s-reads (fn [ids] (mapv #(head-reads (:source boxes) (s-by-id %)) ids))
        t-reads (fn [ids] (mapv #(head-reads (:target boxes) (t-by-id %)) ids))
        decisions (concat
                   (for [[r {:keys [source-heads target-heads mapping]}] named]
                     {:kind :role :id r :rule :XR3 :resolution :resolved :reason :same-role :target-role r
                      :mapping (sorted-mapping mapping)
                      ::reads {:source (s-reads source-heads) :target (t-reads target-heads)}})
                   (for [[r free] absent
                         :let [{:keys [target-role mapping]} (get matched r)]]
                     {:kind :role :id r :rule :XJ2 :resolution :open
                      ;; Two absent roles can ask for the same target role; the first in role order has it.
                      :reason (if (and (choice r) (not target-role)) :target-role-taken :role-absent)
                      :default "dark" :candidates candidates
                      :chosen (if-let [t (choice r)] (str "to:" (label t)) "dark")
                      :target-role target-role :mapping (sorted-mapping (or mapping {}))
                      ::reads {:source (s-reads free)
                               :candidates (into (sorted-map-by by-label)
                                                 (for [u unused] [u (t-reads (get t-groups u))]))}}))]
    {:target->source mapping
     :source->targets (update-vals (group-by mapping (sort-by t-order (keys mapping)))
                                   (fn [ts] (vec (sort-by t-order ts))))
     :roles (into (sorted-map-by by-label) (map (fn [[r m]] [r (select-keys m [:source :target :target-role])])) matched)
     :decisions (vec decisions)
     :source-role-of (merge (into {} (for [[r free] absent, h free] [h r]))
                            (into {} (for [[r m] named, h (:source-heads m)] [h r])))
     :role-sources {:source (:source s-map) :target (:source t-map)}
     :role-groups {:source (:groups s-map) :target t-groups}
     :unassigned-source (vec (remove followed (map :id (:fixtures source-rig))))
     :unassigned-target (vec (remove (set (keys mapping)) (map :id (:fixtures target-rig))))
     :target-order t-order}))

(defn- map-heads
  "Source head IDs to the target heads that follow them, in target patch order."
  [{:keys [source->targets target-order]} ids]
  (vec (sort-by target-order (distinct (mapcat #(get source->targets % []) ids)))))

;; Parameters ------------------------------------------------------------------

(defn- vec3? [v] (and (vector? v) (= 3 (count v)) (every? number? v)))

(defn- position-schema?
  [schema]
  (and (map? schema) (not= :color (:type schema))
       (or (= :position (:semantic/type schema))
           (and (= :m (:unit schema)) (vec3? (:default schema)) (#{:position :point} (:semantic/type schema))))))

(defn- length-schema? [schema]
  (and (map? schema) (or (= :m (:unit schema)) (::scaled schema)) (not (position-schema? schema))))

(defn- unitless-number? [schema]
  (and (map? schema) (#{:number :vector} (:type schema)) (nil? (:unit schema))
       (not (#{:fraction} (:semantic/type schema)))))

(defn- scale-length [ctx value]
  (cond (vec3? value) (mapv #(* (double %1) %2) value (:ratios ctx))
        (number? value) (* (double value) (:uniform ctx))
        (vector? value) (mapv #(* (double %) (:uniform ctx)) value)
        :else value))

(defn- translate-value [ctx schema value]
  (cond (and (position-schema? schema) (vec3? value)) (map-point (:source-box ctx) (:target-box ctx) value)
        (length-schema? schema) (scale-length ctx value)
        :else value))

(defn- widen [[lo hi] values]
  (let [xs (filter number? (flatten (vec values)))]
    (if (seq xs) [(min lo (apply min xs)) (max hi (apply max xs))] [lo hi])))

(defn- translate-schema
  "The schema with its default translated and its bounds widened to hold the
  translated range and default."
  [ctx schema]
  (if-not (or (position-schema? schema) (length-schema? schema))
    schema
    (let [default (translate-value ctx schema (:default schema))
          bounds (when-let [[lo hi] (:bounds schema)]
                   (let [corners (if (position-schema? schema)
                                   [(translate-value ctx schema [lo lo lo]) (translate-value ctx schema [hi hi hi])]
                                   [(translate-value ctx schema (if (vec3? default) [lo lo lo] lo))
                                    (translate-value ctx schema (if (vec3? default) [hi hi hi] hi))])]
                     (widen [(double lo) (double hi)] (conj corners default))))]
      (cond-> (assoc schema :default default)
        bounds (assoc :bounds bounds)))))

(defn- frames [ctx] (select-keys ctx [:source-box :target-box]))

(defn- scale-of [ctx schema]
  (if (vec3? (:default schema)) (:ratios ctx) (:uniform ctx)))

(defn- xj7 [subject k]
  (merge subject {:param k :rule :XJ7 :default "kept" :candidates ["kept" "scaled"]}))

(defn- param-schemas
  "An effect's parameter schemas with every unitless parameter whose XJ7
  decision chose \"scaled\" marked to scale as a length."
  [ctx effect]
  (let [subject {:kind :effect :id (:id effect) :version (:version effect)}]
    (when (map? (:params effect))
      (into {} (map (fn [[k schema]]
                      [k (if (and (unitless-number? schema) (= "scaled" (chosen (:choices ctx) (xj7 subject k))))
                           (assoc schema ::scaled true)
                           schema)]))
            (:params effect)))))

(defn- params-decisions [ctx subject params]
  (for [[k schema] (sort-by (comp label key) params)
        :let [reads {::reads {:schema schema :frames (frames ctx)}}
              decision (cond (position-schema? schema) {:rule :XR1 :resolution :resolved :reason :rig-box}
                             (length-schema? schema) {:rule :XR2 :resolution :resolved :reason :extent-ratio
                                                      :scale (scale-of ctx schema)}
                             (unitless-number? schema)
                             (let [d (xj7 subject k) c (chosen (:choices ctx) d)]
                               (cond-> (assoc d :resolution :open :reason :unit-unknown :chosen c)
                                 (= "scaled" c) (assoc :scale (scale-of ctx schema)))))]
        :when decision]
    (merge subject {:param k} decision reads)))

;; Definitions -------------------------------------------------------------------

(defn- translate-params-map [ctx schemas values]
  (if (map? values)
    (into {} (map (fn [[k v]] [k (translate-value ctx (get schemas k) v)])) values)
    values))

(declare translate-plain-effect capability-decisions)

(def ^:private aim-path-types #{:aim-path :synchronized-aim-path})

(defn- aim-path? [effect] (contains? aim-path-types (get-in effect [:editor :type])))

(defn- literal-world-space
  "Why effect still holds source-space geometry the rules cannot carry, or nil.
  Volumes and literal aim points are translated, so this is now only an aim
  computed from something other than a position parameter or a literal."
  [effect]
  (when (and (not (aim-path? effect)) (not (contains? effect :spatial-volume)))
    (let [aims (filter #(= :aim (:attribute %)) (registry/output-entries (:outputs effect)))]
      (when (and (seq aims)
                 (not-any? (comp position-schema? val) (:params effect))
                 (not-every? (fn [{:keys [value]}] (or (vec3? value) (and (map? value) (= :vec3 (:op value))
                                                                           (every? number? (:args value)))))
                             aims))
        :computed-aim-point))))

;; Volumes and literal points ----------------------------------------------------

(def ^:private volume-point-keys #{:position})

(def ^:private volume-offset-keys #{:translation})

(def ^:private volume-length-keys #{:radius :shape-radius :inner-m :outer-m :size})

(defn- translate-volume-value [ctx k v]
  (cond (and (volume-point-keys k) (vec3? v)) (map-point (:source-box ctx) (:target-box ctx) v)
        (and (volume-offset-keys k) (vec3? v)) (mapv #(* (double %1) %2) v (:ratios ctx))
        (volume-length-keys k) (cond (number? v) (* (double v) (:uniform ctx))
                                     (vector? v) (mapv #(* (double %) (:uniform ctx)) v)
                                     :else v)
        :else v))

(defn- translate-volume
  "XR5: a volume moves as geometry. Its centre keeps its rig-box place, an
  offset scales per axis and every radius, size and falloff distance scales
  uniformly so a sphere stays a sphere. Membership is computed again on the
  target by the spatial owner."
  [ctx volume]
  (if-not (map? volume)
    volume
    (let [volume (into {} (map (fn [[k v]] [k (translate-volume-value ctx k v)])) volume)]
      (cond-> volume
        (map? (:falloff volume)) (update :falloff #(into {} (map (fn [[k v]] [k (translate-volume-value ctx k v)])) %))
        (map? (:geometry volume)) (update :geometry #(translate-volume ctx %))))))

(defn- translate-volume-schema [ctx k schema]
  (if (and (map? schema) (or (volume-point-keys k) (volume-offset-keys k) (volume-length-keys k)))
    (let [default (translate-volume-value ctx k (:default schema))
          scaled-bound (fn [b] (translate-volume-value ctx k (if (vec3? default) [b b b] b)))]
      (cond-> (assoc schema :default default)
        (and (:bounds schema) (not (volume-point-keys k)))
        (update :bounds (fn [[lo hi]] (widen [(double lo) (double hi)] [default])))
        (and (:bounds schema) (volume-point-keys k))
        (update :bounds (fn [[lo hi]] (widen [(double lo) (double hi)] [default (scaled-bound lo) (scaled-bound hi)])))))
    schema))

(defn- map-literal-aims
  "XR1 for an aim written as a literal point: the point keeps its rig-box place."
  [ctx outputs]
  (let [point (fn [v] (map-point (:source-box ctx) (:target-box ctx) v))
        fix (fn [value] (cond (vec3? value) (point value)
                              (and (map? value) (= :vec3 (:op value)) (every? number? (:args value)))
                              (assoc value :args (point (:args value)))
                              :else value))]
    (cond
      (map? outputs) (into (empty outputs) (map (fn [[a v]] [a (if (= :aim a) (fix v) v)])) outputs)
      (vector? outputs) (mapv #(if (= :aim (:attribute %)) (update % :value fix) %) outputs)
      :else outputs)))

(defn- targets-decision
  "XR4 for explicit source heads: what they map to and what that read."
  [ctx heads mapped]
  {:rule :XR4 :facet :targets :resolution (if (seq mapped) :resolved :blocked)
   :reason (if (seq mapped) :assigned :no-target-heads)
   :source-heads (count heads) :target-heads (count mapped) :mapped mapped
   ::heads heads
   ::reads {:heads heads :mapped (into (sorted-map-by by-label)
                                       (select-keys (get-in ctx [:assignment :source->targets]) heads))}})

(defn- republish-aim-path
  "XR1 + XR13: an aim path's editor points keep their rig-box place and the
  path is published again on the target, so a synchronized arrival is solved
  against the target heads' mounts and motor rates. Its version is kept so
  cue pins still resolve."
  [ctx effect]
  (let [subject {:kind :effect :id (:id effect) :version (:version effect)}
        editor (:editor effect)
        sync? (= :synchronized-aim-path (:type editor))
        targets (map-heads (:assignment ctx) (:targets effect))
        spec (cond-> {:id (:id effect) :name (:name effect)
                      :points (mapv #(map-point (:source-box ctx) (:target-box ctx) %) (:points editor))
                      :targets targets :curve (:curve editor :linear) :closed? (boolean (:closed? editor))
                      :mode (:mode editor) :duration (:duration editor)}
               sync? (assoc :sync-arrival? true))
        ;; A fresh registry: the target show's own definitions are not this show's.
        model (update (:target-model ctx) :registry assoc :effects {} :cues {} :versions {})
        t-by-id (into {} (map (juxt :id identity)) (get-in ctx [:target-rig :fixtures]))
        path-reads {:editor editor :frames (frames ctx) :targets (mapv (comp fixture-reads t-by-id) targets)}
        assigned (merge subject (targets-decision ctx (:targets effect) targets))]
    (if (empty? targets)
      {:lost (merge subject {:reason :no-target-heads :source-heads (count (:targets effect))})
       :decisions [assigned]}
      (try
        (let [published (aim-paths/definition model spec)]
          {:effect (merge (select-keys effect [:categories :category :priority])
                          (assoc published :version (:version effect)))
           :decisions [assigned
                       (merge subject {:rule (if sync? :XR13 :XR1) :facet :path :resolution :resolved
                                       :reason (if sync? :solved-on-target :rig-box)
                                       ::heads (:targets effect) ::reads path-reads}
                              (when sync? {:arrival-duration (get-in published [:editor :arrival-duration])
                                           :minimum-travel-ms (get-in published [:editor :minimum-travel-ms])}))]})
        (catch clojure.lang.ExceptionInfo e
          {:lost (merge subject {:reason :aim-path-refused :message (ex-message e)})
           :decisions [assigned
                       (merge subject {:rule (if sync? :XR13 :XR1) :facet :path :resolution :blocked
                                       :reason :aim-path-refused ::heads (:targets effect) ::reads path-reads})]})))))

(defn- translate-effect
  "{:effect e :decisions […]} or {:lost reason-map :decisions […]}."
  [ctx effect]
  (if (aim-path? effect)
    (republish-aim-path ctx effect)
    (translate-plain-effect ctx effect)))

(defn- translate-plain-effect
  [ctx effect]
  (let [subject {:kind :effect :id (:id effect) :version (:version effect)}
        targets (:targets effect)
        mapped (when (sequential? targets) (map-heads (:assignment ctx) targets))
        params (when (map? (:params effect))
                 (update-vals (param-schemas ctx effect) #(dissoc (translate-schema ctx %) ::scaled)))
        world (literal-world-space effect)
        volume? (map? (get-in effect [:spatial-volume :volume]))
        decisions (cond-> (vec (params-decisions ctx subject (:params effect)))
                    (sequential? targets)
                    (conj (merge subject (targets-decision ctx targets mapped)))
                    world (conj (merge subject {:rule :XR1 :facet :aim :resolution :open :reason world
                                                ::reads {:outputs (:outputs effect)}})))]
    (if (and (sequential? targets) (seq targets) (empty? mapped))
      {:lost (merge subject {:reason :no-target-heads :source-heads (count targets)}) :decisions decisions}
      (let [translated (cond-> effect
                         (sequential? targets) (assoc :targets mapped)
                         params (assoc :params params)
                         (:outputs effect) (update :outputs #(map-literal-aims ctx %))
                         volume? (update-in [:spatial-volume :volume] #(translate-volume ctx %))
                         (and volume? (map? (:params effect)))
                         (update :params #(into {} (map (fn [[k sch]] [k (translate-volume-schema ctx k sch)])) %)))
            capable (capability-decisions ctx subject targets translated)
            decisions (cond-> (into decisions (:decisions capable))
                        volume? (conj (merge subject {:rule :XR5 :facet :volume :resolution :resolved :reason :volume-geometry
                                                      ::reads {:volume (:spatial-volume effect) :frames (frames ctx)}})))]
        (if-let [e (:effect capable)]
          {:effect e :decisions decisions}
          {:lost (merge subject {:reason :capability-dropped}) :decisions decisions})))))

;; Capabilities -------------------------------------------------------------------

(def ^:private moving-attributes #{:aim :direction})

(defn- without-attribute
  "effect writing attribute only on heads that take it; outputs left with no
  head are removed. nil when no output is left."
  [effect attribute lacking]
  (let [lacking (set lacking)
        entries (keep (fn [entry]
                        (if (not= attribute (:attribute entry))
                          entry
                          (let [heads (vec (remove lacking (or (:targets entry) (:targets effect))))]
                            (when (seq heads) (assoc entry :targets heads)))))
                      (registry/output-entries (:outputs effect)))]
    (when (seq entries) (assoc effect :outputs (vec entries)))))

(defn- capability-decisions
  "XJ3: each attribute the translated effect writes on explicit target heads
  that cannot take it (an :incapable-target refusal at launch). Candidates,
  in default order: keep the rest of the look and skip the attribute on those
  heads (\"static\" for motion, \"skip\" otherwise), or drop the effect.
  The substitution table's transforms (#884) join in front as they are wired
  in (#1314). Returns {:effect e-or-nil :decisions […]}."
  [ctx subject source-targets effect]
  (if-not (sequential? (:targets effect))
    {:effect effect :decisions []}
    (let [by-id (into {} (map (juxt :id identity)) (get-in ctx [:target-rig :fixtures]))
          gaps (sort-by (comp label :attribute)
                        (capability/skipped effect (vec (keep by-id (:targets effect)))))]
      (reduce (fn [{:keys [effect decisions]} {:keys [attribute heads requires]}]
                (let [keep-name (if (moving-attributes attribute) "static" "skip")
                      kept (when effect (without-attribute effect attribute heads))
                      candidates (cond-> [] kept (conj keep-name) true (conj "drop"))
                      d (merge subject {:facet (keyword (str "capability-" (label attribute)))
                                        :rule :XJ3 :default (first candidates) :candidates candidates})
                      choice (chosen (:choices ctx) d)
                      d (assoc d :resolution :open :reason :target-lacks-attribute :chosen choice
                               :attribute attribute :lacking heads :requires requires
                               ::heads source-targets
                               ::reads {:attribute attribute :outputs (:outputs effect)
                                        :heads (mapv (fn [id] {:id id :channels (into (sorted-set) (map label)
                                                                                      (keys (:channels (by-id id))))})
                                                     (:targets effect))})]
                  {:effect (when (and effect (not= "drop" choice)) kept) :decisions (conj decisions d)}))
              {:effect effect :decisions []}
              gaps))))

(defn- role-of
  "The target role whose heads are exactly ids, or nil."
  [groups ids]
  (let [wanted (set ids)]
    (->> groups (filter (fn [[_ hs]] (= wanted (set hs)))) (map key)
         (sort-by (juxt #(boolean (:ordinal (roles/parse %))) label)) first)))

(defn- translate-selector
  "[selector decision] for a cue selector."
  [{:keys [assignment source-rig] :as ctx} subject selector]
  (let [s-groups (get-in assignment [:role-groups :source])
        t-groups (get-in assignment [:role-groups :target])
        heads (cond (:fixture-ids selector) (vec (:fixture-ids selector))
                    (:group-id selector)
                    (let [g (:group-id selector) k (keyword (label g))]
                      (or (get s-groups k)
                          (vec (keep #(when (some #{k (label g)} (concat (:groups %) (map label (:groups %)))) (:id %))
                                     (:fixtures source-rig))))))
        role (when (:group-id selector) (keyword (label (:group-id selector))))]
    (cond
      (or (nil? selector) (keyword? selector)) [selector nil]
      (:volume-id selector)
      [selector (merge subject {:rule :XR5 :resolution :resolved :reason :volume-membership-recomputed
                                ::reads {:selector selector}})]
      (and role (roles/role? role) (contains? t-groups role))
      [selector (merge subject {:rule :XR5 :resolution :resolved :reason :same-role :role role
                                ::heads (get s-groups role)
                                ::reads {:selector selector :target (get t-groups role)}})]
      (some? heads)
      (let [mapped (map-heads assignment heads)
            as-role (role-of t-groups mapped)
            d (targets-decision ctx heads mapped)]
        (if (empty? mapped)
          [nil (merge subject d {:rule (if (:group-id selector) :XR5 :XR4)
                                 ::reads (assoc (::reads d) :selector selector)})]
          [(if as-role (roles/selector as-role) {:fixture-ids mapped})
           (merge subject d {:rule (if (:group-id selector) :XR5 :XR4)
                             ::reads (assoc (::reads d) :selector selector :as-role as-role)}
                  (when as-role {:role as-role}))]))
      :else [nil (merge subject {:rule :XR5 :resolution :blocked :reason :unknown-selector
                                 ::reads {:selector selector}})])))

(defn- ms-durations
  "XR12: explicit millisecond durations under x, as one decision."
  [subject x]
  (let [ms (vec (for [entry (tree-seq coll? seq x)
                      :when (and (map? entry) (number? (:ms entry)) (= 1 (count entry)))]
                  (:ms entry)))]
    (when (seq ms)
      [(merge subject {:rule :XR12 :facet :timing :resolution :resolved :reason :explicit-ms-kept :ms ms ::reads {:ms ms}})])))

(defn- translate-cue-params [ctx effect schemas values]
  (if (and (map? values) (contains? effect :spatial-volume))
    (into {} (map (fn [[k v]] [k (translate-volume-value ctx k v)])) values)
    (translate-params-map ctx schemas values)))

(defn- translate-settings
  "XR5 for the spatial settings: configured volumes move as geometry and the
  simulation bounds keep their rig-box place."
  [ctx settings]
  (cond-> settings
    (map? (get-in settings [:spatial :volumes]))
    (update-in [:spatial :volumes] update-vals #(translate-volume ctx %))
    (map? (get-in settings [:spatial :bounds]))
    (update-in [:spatial :bounds] (fn [{:keys [min max] :as b}]
                                    (cond-> b
                                      (vec3? min) (assoc :min (map-point (:source-box ctx) (:target-box ctx) min))
                                      (vec3? max) (assoc :max (map-point (:source-box ctx) (:target-box ctx) max)))))))

(defn- translate-cue [ctx effects cue]
  (let [subject {:kind :cue :id (:id cue)}
        effect (registry/cue-effect {:effects (:current effects) :versions (:versions effects)} cue)
        schemas (param-schemas ctx effect)
        selector? (contains? cue :selector)
        [selector decision] (when selector? (translate-selector ctx subject (:selector cue)))
        decisions (cond-> (vec (ms-durations subject cue)) decision (conj (assoc decision :facet :selector)))]
    (cond
      (nil? effect)
      {:lost (merge subject {:reason :effect-lost :effect-id (:effect-id cue)}) :decisions decisions}
      (and selector? (nil? selector) (some? (:selector cue)))
      {:lost (merge subject {:reason (:reason decision)}) :decisions decisions}
      :else
      {:cue (cond-> cue
              selector? (assoc :selector selector)
              (contains? cue :params) (update :params #(translate-cue-params ctx effect schemas %))
              (contains? cue :saved-params) (update :saved-params #(translate-cue-params ctx effect schemas %)))
       :decisions decisions})))

;; Assembly -----------------------------------------------------------------------

(defn- target-model-of [target]
  (if (keyword? target) (reference/model target) target))

(defn- context
  "What every rule reads: both rigs, their frames, the extent ratios, the rule
  table, the caller's choices and the role assignment. A pure function of the
  source model, the target and the options."
  [source-model target {:keys [choices] :as opts}]
  (let [rules (:rules opts rules)
        target-model (target-model-of target)
        source-rig (:rig source-model) target-rig (:rig target-model)
        source-box (frame (:fixtures source-rig)) target-box (frame (:fixtures target-rig))
        r (ratios source-box target-box)]
    {:rules rules :choices (or choices {})
     :target-model target-model :source-rig source-rig :target-rig target-rig
     :same? (= (fingerprint source-rig) (fingerprint target-rig))
     :source-box source-box :target-box target-box :ratios r :uniform (uniform-ratio rules r)
     :assignment (assignment source-rig target-rig {:source source-box :target target-box :rules rules}
                             (or choices {}))}))

(defn- new-show-id [source target]
  (keyword (str (label (:show-id source :show)) "-on-" (label (:show-id target :rig)))))

(defn- running [model]
  (vec (for [[id instance] (sort-by (comp label key) (:instances model))]
         {:kind :instance :id id :cue-id (:cue-id instance) :rule :XR15 :resolution :resolved
          :reason :running-instance-not-carried ::reads {:cue-id (:cue-id instance)}})))

(defn- finish-decision
  "A decision with its stable ID, the digest of exactly what it read, the role
  decisions it depends on and who chose (#887)."
  [ctx d]
  (let [id (decision-id d)
        role-of (get-in ctx [:assignment :source-role-of])
        depends (->> (::heads d) (keep role-of) distinct (map role-decision-id)
                     (remove #{id}) sort vec)
        choice (get (:choices ctx) id)]
    (-> (dissoc d ::reads ::heads)
        (assoc :decision-id id
               :inputs (replay/digest {:rules (:id (:rules ctx)) :reads (::reads d)})
               :depends depends
               :by (if (and choice (some #{(:chosen choice)} (:candidates d))) (:by choice :human) :rule)))))

(defn- translate-registry [ctx source-registry]
  (let [effect-results (into {} (for [[id e] (:effects source-registry)] [id (translate-effect ctx e)]))
        version-results (into {} (for [[k e] (:versions source-registry) :when (= :effects (first k))]
                                   [k (translate-effect ctx e)]))
        current (into {} (keep (fn [[id r]] (when-let [e (:effect r)] [id e]))) effect-results)
        versions (into {} (keep (fn [[k r]] (when-let [e (:effect r)] [k e]))) version-results)
        cue-results (into {} (for [[id c] (:cues source-registry)]
                               [id (translate-cue ctx {:current current :versions versions} c)]))
        cue-versions (into {} (for [[k c] (:versions source-registry) :when (= :cues (first k))
                                    :let [r (translate-cue ctx {:current current :versions versions} c)]
                                    :when (:cue r)]
                                [k (:cue r)]))]
    {:effects current
     :cues (into {} (keep (fn [[id r]] (when-let [c (:cue r)] [id c]))) cue-results)
     :versions (merge versions cue-versions)
     :decisions (vec (concat (mapcat :decisions (vals effect-results)) (mapcat :decisions (vals cue-results))))
     :lost (vec (concat (keep :lost (vals effect-results)) (keep :lost (vals cue-results))))}))

(defn- carried-pages
  "Source pages with cells naming lost cues removed."
  [pages cues]
  (let [carried? (fn [id] (contains? cues id))]
    (if (map? pages)
      (update-vals pages (fn [page]
                           (cond-> page
                             (map? (:cells page)) (update :cells #(into (empty %) (filter (comp carried? val)) %))
                             (vector? (:cue-ids page)) (update :cue-ids #(filterv carried? %)))))
      pages)))

(defn- sort-decisions [ds]
  (vec (sort-by (fn [d] [(label (:kind d)) (label (:id d)) (label (:param d "")) (label (:rule d))]) ds)))

(defn translate
  "Translate source-model onto target (a reference rig ID or a show model).
  Returns {:model translated-show :record translation-record}. The model
  starts with nothing running and has a new show ID; the record lists every
  decision with its rule and resolution, every lost cue or effect and every
  source head no target head follows. Same inputs, same :digest."
  ([source-model target] (translate source-model target {}))
  ([source-model target {:keys [show-id] :as opts}]
   (let [{:keys [target-model same? source-rig target-rig assignment] :as ctx} (context source-model target opts)
         r (:ratios ctx)
         translated (if same?
                      (assoc (select-keys (:registry source-model) [:effects :cues :versions]) :decisions [] :lost [])
                      (translate-registry ctx (:registry source-model)))
         registry (merge (:registry target-model)
                         (select-keys (:registry source-model) [:revision])
                         (select-keys translated [:effects :cues])
                         {:versions (merge (into {} (remove (fn [[[k]]] (#{:effects :cues} k)))
                                                 (:versions (:registry target-model)))
                                           (:versions translated))})
         show-id (or show-id (new-show-id source-model target-model))
         decisions (->> (concat (if same?
                                  [{:kind :rig :id :target :rule :XR16 :resolution :resolved :reason :same-rig
                                    ::reads {:source (fingerprint source-rig) :target (fingerprint target-rig)}}]
                                  (:decisions assignment))
                                (:decisions translated)
                                (running source-model))
                        (map #(finish-decision ctx %))
                        (reduce (fn [acc d] (if (contains? acc (:decision-id d)) acc (assoc acc (:decision-id d) d))) {})
                        vals
                        sort-decisions)
         record-body {:rules (:id (:rules ctx))
                      :source {:show-id (:show-id source-model) :rig (fingerprint source-rig)}
                      :target {:rig (fingerprint target-rig) :reference (when (keyword? target) target)}
                      :same-rig? same?
                      :roles (if same? {} {:sources (:role-sources assignment) :matched (:roles assignment)})
                      :frames {:ratios r :uniform (:uniform ctx)}
                      :decisions decisions
                      :lost (sort-decisions (:lost translated))
                      :unfollowed-source-heads (if same? 0 (count (:unassigned-source assignment)))
                      :unused-target-heads (if same? 0 (count (:unassigned-target assignment)))}
         digest (replay/digest record-body)
         model (-> (merge source-model
                          {:show-id show-id :epoch 0 :revision 0 :rig target-rig :registry registry
                           :instances {}})
                   (cond-> (contains? source-model :assignments) (assoc :assignments []))
                   (update :pages carried-pages (:cues translated))
                   (cond-> (and (not same?) (map? (:settings source-model))) (update :settings #(translate-settings ctx %)))
                   ;; Volume membership names source heads; the spatial owner recomputes it.
                   (cond-> (get-in source-model [:variables :spatial :members])
                     (update-in [:variables :spatial] dissoc :members))
                   (update :extensions dissoc record-key)
                   (assoc-in [:extensions ::provenance]
                             {:rules (:id (:rules ctx)) :record digest :source-show-id (:show-id source-model)}))]
     {:model model :record (assoc record-body :digest digest)})))

(defn summary
  "Every decision that is not resolved and everything lost, one line each."
  [{:keys [record]}]
  (str/join "\n"
            (concat
             (for [d (:decisions record) :when (not= :resolved (:resolution d))]
               (str (label (:resolution d)) " " (label (:rule d)) " " (label (:kind d)) " " (label (:id d))
                    (when (:param d) (str " " (label (:param d)))) ": " (label (:reason d))))
             (for [l (:lost record)]
               (str "lost " (label (:kind l)) " " (label (:id l)) ": " (label (:reason l)))))))

(defn definition-errors
  "Validation errors of every translated definition, keyed by [kind id]."
  [model]
  (into {} (for [kind [:effects :cues]
                 [id d] (get-in model [:registry kind])
                 :let [errors (compiler/definition-errors kind d {})]
                 :when (seq errors)]
             [[kind id] errors])))

;; Run records --------------------------------------------------------------------

(defn- take-effect
  "The effect a take ran, from the source registry."
  [registry {:keys [cue-id effect-id effect-version]}]
  (or (when effect-version (get-in registry [:versions [:effects effect-id effect-version]]))
      (get-in registry [:effects effect-id])
      (registry/cue-effect registry (get-in registry [:cues cue-id]))))

(defn- translate-take [ctx source-registry carried-cues take]
  (let [subject {:kind :take :id (:take-id take) :cue-id (:cue-id take)}
        schemas (param-schemas ctx (take-effect source-registry take))
        targets (get-in take [:launch :targets])
        mapped (when (sequential? targets) (map-heads (:assignment ctx) targets))]
    (cond
      (not (contains? carried-cues (:cue-id take)))
      {:lost (merge subject {:reason :cue-lost})}
      (and (seq targets) (empty? mapped))
      {:lost (merge subject {:reason :no-target-heads :source-heads (count targets)})}
      :else
      {:take (cond-> (-> take
                         (update :params #(translate-params-map ctx schemas %))
                         (update :moves (fn [moves] (mapv #(update % :value (fn [v] (translate-value ctx (get schemas (:param %)) v)))
                                                          moves))))
               (map? (get-in take [:launch :params]))
               (update-in [:launch :params] #(translate-params-map ctx schemas %))
               (sequential? targets) (assoc-in [:launch :targets] mapped))
       :decision (when (sequential? targets)
                   (merge subject {:rule :XR4 :resolution :resolved :reason :assigned
                                   :source-heads (count targets) :target-heads (count mapped)}))})))

(defn translate-run-record
  "Translate a run record (tolglow.integrations.live-runs) made on
  source-model's rig for the show translate made for target. Beats are not
  touched (XR12): every take keeps its start, release and end beats and its
  moves keep theirs. Launch targets follow the role assignment and
  metre-typed values follow the frames. A take whose cue the translation lost
  is removed and listed. Returns {:run-record :decisions :lost}."
  ([source-model target run-record] (translate-run-record source-model target run-record {}))
  ([source-model target run-record opts]
   (let [ctx (context source-model target opts)
         carried (if (:same? ctx)
                   (set (keys (get-in source-model [:registry :cues])))
                   (set (keys (:cues (translate-registry ctx (:registry source-model))))))
         results (into (sorted-map) (for [[id take] (:takes run-record)]
                                      [id (if (:same? ctx) {:take take}
                                              (translate-take ctx (:registry source-model) carried take))]))
         lost-ids (set (keep (fn [[id r]] (when (:lost r) id)) results))]
     {:run-record (-> run-record
                      (assoc :takes (into {} (keep (fn [[id r]] (when-let [t (:take r)] [id t]))) results))
                      (cond-> (map? (:take-order run-record))
                        (update :take-order #(into (empty %) (remove (comp lost-ids val)) %))))
      :decisions (sort-decisions (keep :decision (vals results)))
      :lost (sort-decisions (keep :lost (vals results)))})))

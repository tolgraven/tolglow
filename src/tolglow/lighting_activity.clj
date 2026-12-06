(ns tolglow.lighting-activity
  "Perceptual activity in the committed lighting look. Output is a relative
  performance control, not a measurement of electrical power or a safety limit."
  (:require [afterglow.render.frame :as frame]
            [afterglow.render.dmx :as dmx]
            [afterglow.render.fields :as field-data]
            [afterglow.runtime.events :as events]
            [clojure.set :as set]
            [tolglow.fixtures.shutter :as shutter-profile]
            [tolglow.lighting-capacity :as capacity]
            [tolglow.registry :as registry]))

(def ^:private motion-fields #{:pan :tilt :aim :direction})

(def ^:private shutter-fields #{:strobe :shutter})

(def ^:private light-fields (into registry/emitter-attributes [:color :dimmer]))

(def ^:private measured-fields (set/union motion-fields shutter-fields light-fields))

(def ^:private components [:brightness :coverage :flashing :movement :strobe])

(defn- unit ^double [^double x] (min 1.0 (max 0.0 x)))

(defn delivered-channel
  "Read the raw coarse byte and decoded logical control from a committed packet."
  [universes {:keys [coarse fine inverted-from] :as channel}]
  (when coarse
    (let [read-byte (fn [[u i]] (bit-and 255 (int (nth (get universes u) i))))
          hi (read-byte coarse)
          raw (if fine (dmx/coarse-units hi (read-byte fine) (::frame/coarse-range? channel)) (double hi))]
      {:byte hi
       :value (unit (/ (if (and inverted-from (>= raw inverted-from))
                         (- 255.0 (- raw inverted-from)) raw) 255.0))})))

(defn- shutter [fixture universes]
  (let [attr (if (contains? (:compiled-channels fixture) :strobe) :strobe :shutter)
        channel (get-in fixture [:compiled-channels attr])]
    (if-let [{:keys [byte value]} (delivered-channel universes channel)]
      (shutter-profile/response attr channel byte value)
      [true 0.0])))

(defn delivered-direction
  "Project the delivered pan and tilt through the installed mount calibration."
  [fixture universes]
  (let [{:keys [pan tilt]} (:compiled-channels fixture)]
    (when (or pan tilt)
      (:direction (frame/fixture-pose fixture {:pan (get (delivered-channel universes pan) :value 0.5)
                                               :tilt (get (delivered-channel universes tilt) :value 0.5)})))))

(defn- write-field [by-target id field owner opacity blend]
  (if (and (measured-fields field) (pos? opacity))
    (let [old (get-in by-target [id field])
          next (cond
                 (and (= blend :replace) (>= opacity 1.0)) (if owner {owner 1.0} {})
                 (= blend :replace) (cond-> (update-vals old #(* % (- 1.0 opacity)))
                                      owner (update owner (fnil + 0.0) opacity))
                 (nil? owner) old
                 :else (update old owner (fnil max 0.0) opacity))]
      (assoc-in by-target [id field] next))
    (if (and (pos? opacity) (not (contains? by-target id))) (assoc by-target id {}) by-target)))

(defn- batch-fields [batch]
  (or (keys (:outputs batch))
      (mapv :attribute (get-in batch [:field-request :group :cpu-plan :outputs]))))

(defn- assignments-with-neutral [fields {:keys [source assignments batch ::neutral]}]
  (let [owner (when-let [id (:effect-id source)] [id (:effect-version source)])
        neutral-rows (:assignments neutral)
        neutral-columns (:batch neutral)
        assigned (reduce-kv (fn [m i {:keys [target-id attribute opacity blend]}]
                              (write-field m target-id attribute (when-not (contains? neutral-rows i) owner)
                                           (or opacity 1) (or blend :replace)))
                            fields (or assignments []))
        attributes (batch-fields batch)]
    (reduce-kv (fn [m i id]
                 (reduce (fn [m attr]
                           (let [neutral (get neutral-columns attr)]
                             (write-field m id attr (when-not (or (= neutral :all) (contains? neutral i)) owner)
                                          (:opacity batch 1.0) (:blend batch :replace))))
                         m attributes))
               assigned (or (:target-ids batch) []))))

(defn- assignments [fields {:keys [source assignments batch ::neutral] :as block}]
  (if neutral
    (assignments-with-neutral fields block)
    (let [owner (when-let [id (:effect-id source)] [id (:effect-version source)])
          assigned (reduce (fn [m {:keys [target-id attribute opacity blend]}]
                             (write-field m target-id attribute owner (or opacity 1) (or blend :replace)))
                           fields assignments)
          attributes (batch-fields batch)]
      (reduce (fn [m id]
                (reduce (fn [m attr] (write-field m id attr owner (:opacity batch 1.0) (:blend batch :replace)))
                        m attributes)) assigned (:target-ids batch)))))

(defn- crossfade [before after alpha]
  (cond
    (zero? alpha) before
    (== 1 alpha) after
    :else
    (reduce-kv
     (fn [mixed id fields]
       (let [old (get before id)]
         (if (identical? old fields) mixed
           (assoc mixed id
                  (reduce-kv (fn [row attr shares]
                               (let [previous (get old attr)]
                                 (if (identical? previous shares) row
                                   (assoc row attr (merge-with + (update-vals previous #(* (- 1.0 alpha) %))
                                                                (update-vals shares #(* alpha %)))))))
                             (or old {}) fields))))) before after)))

(defn- apply-member [{:keys [fields touched] :as state} blocks]
  (let [{:keys [native-layer source]} (first blocks)
        {:keys [member-opacity transforms targets inherit-backdrop? target-ids] :or {member-opacity 1}} native-layer]
    (if (zero? member-opacity) state
      (let [owner (when-let [id (:effect-id source)] [id (:effect-version source)])
            assigned (reduce assignments fields blocks)
            inputs (into #{} (mapcat (fn [{:keys [assignments batch]}]
                                       (concat (keep #(when (pos? (:opacity % 1)) (:target-id %)) assignments)
                                               (when (pos? (:opacity batch 1)) (:target-ids batch))))) blocks)
            transform-targets (when (seq transforms)
                                (into (set (concat target-ids
                                                   (when (= :previous targets)
                                                     (if inherit-backdrop? (keys fields) touched))))
                                      (mapcat (fn [{:keys [assignments batch]}]
                                                (concat (map :target-id assignments) (:target-ids batch)))) blocks))
            updated (reduce (fn [m id]
                              (reduce (fn [m {:keys [attribute value]}]
                                        (write-field m id attribute owner 1.0 (if (map? value) :add :replace)))
                                      m transforms)) assigned transform-targets)]
        {:fields (crossfade fields updated member-opacity) :touched (into (into touched inputs) transform-targets)}))))

(defn- owners [blocks]
  (if-not (some :native-layer blocks) (reduce assignments {} blocks)
    (let [groups (group-by #(get-in % [:native-layer :id]) blocks)
          anchors (reduce-kv (fn [anchors i block] (assoc anchors (get-in block [:native-layer :id]) i)) {} blocks)]
      (reduce-kv
       (fn [fields i {:keys [native-layer] :as block}]
         (cond
           (nil? native-layer) (assignments fields block)
           (not= i (anchors (:id native-layer))) fields
           :else
           (let [ordered (sort-by #(get-in % [:native-layer :member]) (groups (:id native-layer)))
                 members (partition-by (juxt #(get-in % [:native-layer :member]) :source) ordered)
                 inner (reduce apply-member {:fields fields :touched #{}} members)]
             (crossfade fields (:fields inner) (:opacity native-layer 1.0))))) {} blocks))))

(defn- shares [field-owners fields]
  (reduce (fn [m attr] (merge-with max m (get field-owners attr))) {} fields))

(defn- light-shares [writers fixture]
  (let [channels (:compiled-channels fixture)
        physical (filter #(and (channels %) (not= :uv %)) registry/emitter-attributes)
        rgb (cond-> [:red :green :blue] (= :extract-min (:rgbw-policy fixture)) (conj :white))
        use-color? (some #(and (channels %) (not (contains? writers %))) rgb)
        used (cond-> (conj physical :dimmer) use-color? (conj :color))]
    ;; An opaque, unattributed operator look ({}) replaces a former writer.
    ;; An ended cue with no new assignment (nil) can still own its release tail.
    (when (some #(contains? writers %) used) (shares writers used))))

(defn- score ^double [^double brightness ^double flashing ^double movement ^double strobe]
  (- 1.0 (* (- 1.0 (* 0.23 brightness)) (- 1.0 (* 0.80 flashing))
            (- 1.0 (* 0.65 movement)) (- 1.0 (* 0.98 strobe)))))

(defn- motion ^double [direction previous dt]
  (if (and direction previous dt)
    (let [dot (reduce + (map * direction previous))]
      ;; Speed of the beam in world space, one half-turn per second saturates.
      (if (> dot 0.999999999999) 0.0
        (unit (/ (Math/acos (max -1.0 (min 1.0 (double dot)))) (* Math/PI dt)))))
    0.0))

(defn- add! [^doubles totals w count-weight light flashing movement strobe]
  (let [w (double w) light (double light) flashing (double flashing)
        movement (double movement) strobe (double strobe)]
    (aset totals 0 (+ (aget totals 0) (* w light)))
    (when (> light (/ 1.0 255.0)) (aset totals 1 (+ (aget totals 1) (double count-weight))))
    (aset totals 2 (+ (aget totals 2) (* w flashing)))
    (aset totals 3 (+ (aget totals 3) (* w movement)))
    (aset totals 4 (+ (aget totals 4) (* w strobe)))
    (aset totals 5 (+ (aget totals 5) (* w (score light flashing movement strobe))))))

(defn- summary [^doubles totals]
  (assoc (zipmap components (map #(unit (aget totals %)) (range (count components))))
         :score (unit (aget totals 5))))

(defn- ownership-shape [blocks]
  (mapv (fn [{:keys [source native-layer assignments batch]}]
          [source
           (when native-layer [(select-keys native-layer [:id :member :targets :target-ids :inherit-backdrop?])
                               (mapv (fn [{:keys [attribute value]}] [attribute (map? value)]) (:transforms native-layer))])
           (when (seq assignments) (mapv (juxt :target-id :attribute :blend) assignments))
           (when batch [(:target-ids batch) (batch-fields batch) (:blend batch)])]) blocks))

(defn- opacities [blocks]
  (mapv (fn [{:keys [native-layer assignments batch]}]
          [(:opacity native-layer) (:member-opacity native-layer) (:opacity batch)
           (when (seq assignments) (mapv :opacity assignments))]) blocks))

(defn- opacity-class [x]
  (cond (or (nil? x) (== 1.0 (double x))) :opaque (pos? x) :partial :else :muted))

(defn- neutral-blend? [blend] (or (= blend :max) (= blend :add)))

(defn- zero-light? [value]
  (if (vector? value) (every? zero? value) (zero? value)))

(defn- neutral-column [n {:keys [components values] :as field}]
  (let [^doubles values values
        width (int components)
        zero-row? (fn [i]
                    (loop [c 0]
                      (or (= width c)
                          (and (zero? (aget values (+ (* i width) c))) (recur (inc c))))))]
    (if (field-data/uniform-field? field)
      (when (zero-row? 0) :all)
      (not-empty (into #{} (filter zero-row?) (range n))))))

(defn- zero-literal? [{:keys [op value args]}]
  (case op
    :const (zero-light? value)
    ;; fx/intensity and fx/color wrap their literals in a unit clamp.
    :clamp (let [[input low high] args]
             (and (= :const (:op input)) (zero-light? (:value input))
                  (= {:op :const :value 0.0} low) (= {:op :const :value 1.0} high)))
    false))

(defn- neutral-batch-columns [{:keys [target-ids blend outputs field-request]}]
  (when (neutral-blend? blend)
    (if outputs
      (into {} (keep (fn [[attr field]]
                       (when (light-fields attr)
                         (when-let [rows (neutral-column (count target-ids) field)]
                           [attr rows])))) outputs)
      ;; These exact zeros are known without evaluating an arbitrary deferred
      ;; expression again or mistaking CPU values for native GPU readback.
      (into {}
            (keep (fn [[attr expression]]
                    (when (and (light-fields attr)
                               (or (some-> (get-in field-request [:scales attr]) zero?)
                                   (zero-literal? expression)))
                      [attr :all])))
            (get-in field-request [:group :expressions])))))

(defn- neutral-writes [{:keys [assignments batch]}]
  ;; Zero MAX/ADD has no positive emission to attribute. Retain the field
  ;; itself so direct channel writes still take precedence over :color.
  (let [rows (into #{} (keep-indexed (fn [i {:keys [attribute blend value]}]
                                      (when (and (light-fields attribute) (neutral-blend? blend) (zero-light? value))
                                        i))) assignments)
        columns (neutral-batch-columns batch)]
    (when (or (seq rows) (seq columns))
      {:assignments rows :batch columns})))

(defn- parent-dimmer-targets [patch]
  (reduce (fn [targets {:keys [id fixture-id]}]
            (if (and (some? fixture-id) (not= id fixture-id)
                     (get-in patch [:by-id fixture-id :compiled-channels :dimmer]))
              (update targets fixture-id (fnil conj []) id)
              targets))
          {} (:fixtures patch)))

(defn- add-writer-targets [targets shares ids]
  (reduce-kv (fn [m [source _version] share]
               (if (pos? share) (update m source (fnil into #{}) ids) m))
             targets shares))

(defn- writer-targets [patch blocks previous guard?]
  (let [shape (ownership-shape blocks)
        neutral (when guard? (mapv neutral-writes blocks))
        same-patch? (identical? patch (:patch previous))
        alpha (mapv (fn [[layer member batch rows]]
                      [(opacity-class layer) (opacity-class member) (opacity-class batch)
                       (mapv opacity-class rows)]) (opacities blocks))]
    (if (and same-patch? (= shape (:shape previous))
             (= alpha (:alpha previous)) (= neutral (:neutral previous)))
      previous
      (let [;; Keep cue instances distinct even when they run the same effect.
            tagged (mapv (fn [block]
                           (assoc block :source (when-let [source (:source block)] {:effect-id source}))) blocks)
            tagged (if guard? (mapv #(assoc %1 ::neutral %2) tagged neutral) tagged)
            children (when guard?
                       (or (when same-patch? (:children previous)) (parent-dimmer-targets patch)))
            targets (reduce-kv
                     (fn [acc id fields]
                       (if-let [fixture (get-in patch [:by-id id])]
                         (cond-> (add-writer-targets acc (light-shares fields fixture) [id])
                           (contains? children id) (add-writer-targets (:dimmer fields) (children id)))
                         acc))
                     {} (owners tagged))]
        (cond-> {:patch patch :shape shape :alpha alpha :targets targets}
          guard? (assoc :neutral neutral :children children))))))

(defn emission-writer-targets
  "Identify the heads each source contributes emission to after native
  layering, opaque replacements and device-channel precedence. Reuse a prior
  result when only values or nonzero partial opacity change."
  [patch blocks previous]
  (writer-targets patch blocks previous false))

(defn guard-writer-targets
  "Attribute light for the flash guard, including actual shared dimmer routes.
  A sampled zero MAX or ADD has no writer share. Attribution for nonzero
  competing blends and unknown deferred values is structural."
  [patch blocks previous]
  (writer-targets patch blocks previous true))

(defn- layout [patch levels indices capture-movement?]
  (let [total (reduce + 0.0 (map :global-maximum (vals levels)))
        groups (reduce-kv
                (fn [groups id meter]
                  (reduce (fn [groups group]
                            (let [[sum n] (groups group [0.0 0])]
                              (assoc groups group [(+ sum (:global-maximum meter)) (inc n)])))
                          groups (distinct (get-in patch [:by-id id :groups])))) {} levels)
        rows (mapv (fn [[id {:keys [global-maximum]}]]
                     (let [fixture (get-in patch [:by-id id])]
                       {:id id :fixture fixture :index (::frame/index fixture) :meter-index (some-> (get indices id) first)
                        :moving? (some (:channels fixture) [:pan :tilt])
                        :shutter? (some (:channels fixture) [:strobe :shutter]) :weight (if (pos? total) (/ global-maximum total) 0.0)
                        :groups (mapv (fn [id]
                                        (let [[sum n] (groups id)]
                                          [id (if (pos? sum) (/ global-maximum sum) 0.0) (/ 1.0 n)]))
                                      (distinct (:groups fixture)))}))
                   levels)]
    (cond-> {:groups (keys groups) :count-weight (/ 1.0 (max 1 (count levels))) :rows rows}
      (and capture-movement? (not-any? #(seq (:groups %)) (:fixtures patch)))
      (assoc :movement-indices (zipmap (map :id (filter :moving? rows)) (range))))))

(deftype GroupShare [id ^double weight ^double fraction])

(deftype WriterShare [id ^double light ^double flashing ^double movement ^double strobe])

(deftype SourceMix [light motion strobe ^objects writers])

(deftype SampleTarget [id fixture ^long index ^long meterIndex ^double weight
                       ^boolean moving ^boolean shutter ^objects groups ^long recipe])

(defn- writer-shares [light flashing movement strobe]
  (object-array
   (for [id (into #{} (mapcat keys) [light flashing movement strobe])]
     (WriterShare. id (get light id 0.0) (get flashing id 0.0) (get movement id 0.0) (get strobe id 0.0)))))

(defn- source-mix [field-owners fixture]
  (let [light (light-shares field-owners fixture)
        movement (if (or (:aim field-owners) (:direction field-owners))
                   (shares field-owners [:aim :direction]) (shares field-owners [:pan :tilt]))
        strobe (shares field-owners shutter-fields)]
    (SourceMix. light movement strobe (writer-shares light light movement strobe))))

(defn- sample-target [{:keys [id fixture index meter-index weight moving? shutter? groups]} recipe]
  (SampleTarget. id fixture index (or meter-index -1) weight (boolean moving?) (boolean shutter?)
                 (object-array (map (fn [[group part n]] (GroupShare. group part n)) groups)) recipe))

(defn- scene-plan [layout]
  (update layout :rows #(object-array (map (fn [row] (sample-target row -1)) %))))

(defn- writer-plan [layout blocks]
  ;; Rows can share writer arithmetic if every batch and layer addresses them
  ;; identically and their emitter policy matches. Independently writable
  ;; scalar assignments retain their own row because their opacities may vary.
  (let [memberships (mapv (comp frequencies :target-ids) (mapcat (juxt :batch :native-layer) blocks))
        individual (into #{} (comp (mapcat :assignments) (map :target-id)) blocks)
        recipe-key (fn [{:keys [id fixture]}]
                     [(when (individual id) id) (set (keys (:compiled-channels fixture))) (:rgbw-policy fixture)
                      (mapv #(get % id) memberships)])
        rows (:rows layout)
        recipe-keys (mapv recipe-key rows)
        unique-keys (vec (distinct recipe-keys))
        by-key (zipmap recipe-keys rows)
        representatives (mapv by-key unique-keys)
        recipes (zipmap unique-keys (range))
        selected (into #{} (map :id) representatives)]
    (assoc layout
           :representatives representatives
           :target-lists (mapv (fn [{:keys [batch native-layer]}]
                                 [(filterv selected (:target-ids batch))
                                  (filterv selected (:target-ids native-layer))]) blocks)
           :rows (object-array
                  (map (fn [row k] (sample-target row (recipes k))) rows recipe-keys)))))

(defn- mix-writers [plan blocks]
  (let [projected (mapv (fn [{:keys [batch native-layer] :as block} [batch-ids layer-ids]]
                          (cond-> block
                            batch (assoc-in [:batch :target-ids] batch-ids)
                            native-layer (assoc-in [:native-layer :target-ids] layer-ids))) blocks (:target-lists plan))
        fields (owners projected)]
    (object-array (map (fn [{:keys [fixture id]}] (source-mix (get fields id) fixture)) (:representatives plan)))))

(defn- tail-writers ^objects [^java.util.IdentityHashMap transitions ^SourceMix mix light previous]
  ;; The previous visible writer can still own a release or flash. A strip
  ;; usually has just one such transition, even across thousands of pixels.
  (let [^java.util.IdentityHashMap prior (or (.get transitions mix)
                                             (let [m (java.util.IdentityHashMap.)] (.put transitions mix m) m))]
    (or (.get prior previous)
        (let [writers (writer-shares light (merge-with max light previous) (.-motion mix) (.-strobe mix))]
          (.put prior previous writers)
          writers))))

(defn- writer-totals ^doubles [^java.util.HashMap effects id]
  (or (.get effects id) (let [a (double-array 6)] (.put effects id a) a)))

(defn- same-packets? [a b]
  (or (identical? a b)
      (and (= (count a) (count b))
           (every? (fn [[id packet]]
                     (let [other (get b id)]
                       (and other (java.util.Arrays/equals ^bytes packet ^bytes other)))) a))))

(defn- measure [layout ^objects mixes source-levels ^doubles measured frame prior dt]
  (let [group-totals (when mixes (zipmap (:groups layout) (repeatedly #(double-array 6))))
        scene (double-array 6)
        effects (when mixes (java.util.HashMap.))
        transitions (when mixes (java.util.IdentityHashMap.))
        ^objects rows (:rows layout)
        n (alength rows)
        count-weight (double (:count-weight layout))
        ;; Each snapshot owns its arrays. Read the previous sample without
        ;; mutating it even if the host later rejects this frame.
        samples (double-array (* 5 n))
        ^doubles before (:levels prior)
        poses (object-array n)
        ^objects old-poses (:poses prior)
        ;; The look reader can regroup the movement already measured here.
        ;; Only the full activity meter on an ungrouped rig needs mover samples.
        movement-indices (when mixes (:movement-indices layout))
        ^doubles movement-values (when (seq movement-indices)
                                   (double-array (count movement-indices)))
        writers (when mixes (object-array n))
        ^objects old-writers (:writers prior)
        fade (if dt (Math/exp (/ (- (double dt)) 0.18)) 0.0)
        slope-scale (if dt (/ 1.0 (* 8.0 (double dt))) 0.0)
        compact-color (get-in frame [:compact :fields :emitted-color])
        ^doubles rgb (:values compact-color)
        ^booleans valid (:valid compact-color)]
    (dotimes [i n]
      (let [^SampleTarget row (aget rows i)
            id (.-id row) fixture (.-fixture row) index (.-index row)
            weight (.-weight row) moving? (.-moving row)
            [open? strobing] (if (.-shutter row) (shutter fixture (:universes frame)) [true 0.0])
            j (* 5 i)
            light (if open? (unit (if measured (aget measured (int (.-meterIndex row)))
                                    (get-in source-levels [id :local-brightness]))) 0.0)
            old-light (if before (aget before j) light)
            ;; Reuse the compact field's flat RGB column directly; dense strips
            ;; need no per-pixel projected maps or RGB vectors.
            ci (* 3 (int index))
            packed? (and open? rgb (aget valid (int index)))
            color (when (and open? (not packed?)) (get-in frame [:values id :emitted-color]))
            r (if packed? (aget rgb ci) (double (get color 0 0.0)))
            g (if packed? (aget rgb (inc ci)) (double (get color 1 0.0)))
            b (if packed? (aget rgb (+ ci 2)) (double (get color 2 0.0)))
            change (if before (max (abs (- light old-light)) (abs (- r (aget before (inc j))))
                                   (abs (- g (aget before (+ j 2)))) (abs (- b (aget before (+ j 3))))) 0.0)
            ;; A recent steep edge has a short perception tail. The observed
            ;; edge itself remains proportional to how much light was visible.
            edge (* (max old-light light) (min 1.0 (* change slope-scale)))
            trail (if before (* (aget before (+ j 4)) fade) 0.0)
            flash (max edge (if (< trail 0.0001) 0.0 trail))
            pose (when moving? (delivered-direction fixture (:universes frame)))
            movement (if moving? (* light (motion pose (when old-poses (aget old-poses i)) dt)) 0.0)
            strobe (* light (double strobing))]
        (aset samples j light)
        (aset samples (inc j) r)
        (aset samples (+ j 2) g)
        (aset samples (+ j 3) b)
        (aset samples (+ j 4) flash)
        (aset poses i pose)
        (when (and movement-values moving?)
          (aset-double movement-values (int (movement-indices id)) movement))
        (add! scene weight count-weight light flash movement strobe)
        (when mixes
          (let [^SourceMix mix (aget mixes (.-recipe row))
                light-share (.-light mix)
                previous-share (when old-writers (aget old-writers i))
                inherited (when (and (nil? light-share) (or (pos? light) (> flash 0.005))) previous-share)
                light-share (or light-share inherited)
                tail (when (and (> flash 0.005) (not (identical? light-share previous-share))) previous-share)
                ^objects groups (.-groups row)
                ^objects shares (if (or inherited tail) (tail-writers transitions mix light-share previous-share)
                                  (.-writers mix))]
            (aset writers i light-share)
            (dotimes [k (alength groups)]
              (let [^GroupShare group (aget groups k)]
                (add! (group-totals (.-id group)) (.-weight group) (.-fraction group) light flash movement strobe)))
            (dotimes [k (alength shares)]
              (let [^WriterShare writer (aget shares k)]
                (add! (writer-totals effects (.-id writer)) weight count-weight
                      (* light (.-light writer)) (* flash (.-flashing writer))
                      (* movement (.-movement writer)) (* strobe (.-strobe writer)))))))))
    (let [by-effect (when mixes
                      (reduce (fn [m [[id version] values]]
                                (if (and (contains? m id) (< (or version 0) (or (get-in m [id :version]) 0))) m
                                  (assoc m id (assoc (summary values) :version version)))) {} effects))]
      {:samples (cond-> {:levels samples :poses poses :writers writers}
                  movement-indices (assoc :movement {:indices movement-indices :values movement-values}))
       :report (cond-> {:scene (summary scene)}
                 mixes (assoc :groups (update-vals group-totals summary) :effects by-effect))})))

(defn- advance* [previous patch source-levels meter frame blocks time-ms scene-only?]
  (let [elapsed (when (:time-ms previous) (- time-ms (:time-ms previous)))
        dt (when (and elapsed (< 0 elapsed 1000)) (/ elapsed 1000.0))
        same-rig? (and (identical? patch (:patch previous)) (identical? meter (:meter previous)))
        ;; Keep the steady-frame shortcut the same for both meter modes.
        shape (ownership-shape blocks)
        same-mode? (= scene-only? (:scene-only? previous false))
        same-plan? (and same-rig? same-mode? (= shape (:shape previous)))
        alpha (opacities blocks)
        same-writers? (and same-plan? (= alpha (:alpha previous)))
        before (:report previous)
        packets (:universes frame)]
    (if (and same-writers? dt
             (zero? (get-in before [:scene :movement])) (zero? (get-in before [:scene :flashing]))
             (same-packets? packets (:packets previous)))
      {:state (assoc previous :time-ms time-ms :packets packets) :report before}
      (let [base (if (and same-rig? same-mode?) (:layout previous)
                   (layout patch (or (:source-capacities meter) source-levels)
                           (:writers-by-head meter) (not scene-only?)))
            plan (cond
                   (and scene-only? same-rig? same-mode?) (:plan previous)
                   scene-only? (scene-plan base)
                   same-plan? (:plan previous)
                   :else (writer-plan base blocks))
            mixes (when-not scene-only? (if same-writers? (:mixes previous) (mix-writers plan blocks)))
            local (when meter (capacity/local-brightnesses meter packets))
            {:keys [samples report]} (measure plan mixes source-levels local frame (when (and same-rig? dt) (:samples previous)) dt)]
        {:state {:time-ms time-ms :patch patch :meter meter :layout base :plan plan :shape shape :alpha alpha :mixes mixes
                 :packets packets :samples samples :report report :scene-only? scene-only?}
         :report report}))))

(defn advance
  "Sample an existing complete map from capacity/measure-sources after output
  processing. Give the scorer ordered authored blocks for effect attribution."
  [previous patch source-levels frame blocks time-ms]
  (advance* previous patch source-levels nil frame blocks time-ms false))

(defn advance-meter
  "Real-time entry point. Use the compiled whole-rig capacity meter and the
  final frame after envelopes, budgeting, master and blackout. Drop private
  history on seeks/restarts. No per-fixture measurement maps are constructed."
  [previous patch meter frame blocks time-ms]
  (advance* previous patch nil meter frame blocks time-ms false))

(defn advance-scene-meter
  "Score delivered brightness and activity without aggregating group or effect
  attribution. Pass the returned private state to the next scene sample."
  [previous patch meter frame blocks time-ms]
  (advance* previous patch nil meter frame blocks time-ms true))

(defn publish
  "Publish the latest scores and preserve the peak learned for current effect
  revisions. A changed whole percentage point emits a lighting activity event."
  [model report]
  (if-not report
    (if (get-in model [:variables :lighting/activity])
      (update model :variables dissoc :lighting/activity) model)
    (let [old (get-in model [:variables :lighting/activity])
          score (get-in report [:scene :score])
          old-score (get-in old [:scene :score])
          history (reduce-kv (fn [m id {:keys [version score]}]
                               (if version (update m id (fn [past]
                                                          {:version version :score (if (= version (:version past))
                                                                                     (max score (:score past)) score)})) m))
                             (into {} (filter (fn [[id past]]
                                               (= (:version past) (get-in model [:registry :effects id :version]))))
                                   (:history old)) (:effects report))
          value (assoc report :history history)]
      (cond-> (if (= old value) model (assoc-in model [:variables :lighting/activity] value))
        (or (nil? old-score) (not= (Math/round (* 100.0 score)) (Math/round (* 100.0 old-score))))
        (events/collect :lighting {:kind :lighting-rig :id (:show-id model)}
                        [(assoc (:scene report) :type :lighting/activity)])))))

(defn- constant-or-midpoint [value params]
  (cond
    (number? value) [(unit value) false]
    (and (vector? value) (every? number? value)) [(unit (reduce max 0.0 value)) false]
    (= :const (:op value)) (constant-or-midpoint (:value value) params)
    (= :param (:op value)) (constant-or-midpoint (get params (:key value) 0.5) params)
    :else [0.5 true]))

(defn- provisional [outputs params fixture]
  (let [fields (into {} (keep (fn [{:keys [attribute value targets]}]
                                (when (or (nil? targets) (contains? targets (:id fixture)))
                                  [attribute (constant-or-midpoint value params)]))) outputs)
        emitters (select-keys fields (conj registry/emitter-attributes :color))
        dimmer (get-in fields [:dimmer 0] 1.0)
        ;; A movement- or shutter-only program needs an independent light source.
        ;; The provisional estimate assumes that companion is lit.
        drive (* dimmer (if (seq emitters) (reduce max 0.0 (map first (vals emitters))) 1.0))
        emits? (or (fields :dimmer) (seq emitters))
        changing? (fn [attributes] (some second (vals (select-keys fields attributes))))
        shutter-value (or (get-in fields [:strobe 0]) (get-in fields [:shutter 0]))
        attr (if (fields :strobe) :strobe :shutter)
        [open? strobe] (if shutter-value
                         (shutter-profile/response attr (get-in fixture [:channels attr])
                                                   (Math/round (* 255.0 shutter-value)) shutter-value)
                         [true 0.0])
        visible (if open? drive 0.0)]
    (score (if emits? visible 0.0)
           (* visible (if (changing? light-fields) 0.45 0.0))
           (* visible (if (changing? motion-fields) 0.55 0.0))
           (* visible strobe))))

(defn predicted-score
  "Peak observed on this effect revision, or an approximate score for an
  unperformed declarative cue. Its resolved parameters, lit target count and
  physical strobe ranges inform the provisional estimate. Code-only effects
  without measurements have no prediction."
  [model cue]
  (let [id (:effect-id cue)
        effect (registry/cue-effect (:registry model) cue)
        learned (get-in model [:variables :lighting/activity :history id])]
    (if (and effect learned (= (:version effect) (:version learned))) (:score learned)
      (when-let [entries (seq (registry/output-entries (:outputs effect)))]
        (let [params (merge (update-vals (:params effect) :default) (:saved-params cue) (:params cue))
              fixtures (or (:fixtures model) (get-in model [:rig :fixtures]))
              eligible (filter #(some (conj registry/emitter-attributes :dimmer) (keys (:channels %))) fixtures)
              targets (when (:targets effect) (set (:targets effect)))
              entries (mapv #(cond-> % (:targets %) (update :targets set)) entries)]
          (when (seq eligible)
            (/ (reduce (fn [sum f] (if (and targets (not (targets (:id f)))) sum
                                     (+ sum (provisional entries params f)))) 0.0 eligible)
               (double (count eligible)))))))))

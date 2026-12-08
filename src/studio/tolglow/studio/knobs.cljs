(ns tolglow.studio.knobs
  "Linked knobs panel (#666). Reads the shared :knobs projection and sends the
  same :knob/* owner commands as the REPL and Push. See docs/linked-knobs.md."
  (:require [clojure.string :as str]
            [cognitect.transit :as wire]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.events :as events]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.ui.knob :as knob]
            [tolglow.studio.ui.link-row :as link-row]
            [tolglow.transit :as transit]))

(def ^:private ui-path [:ui :knobs])

(def curves [[:linear "Linear"] [:ease-in "Ease in"] [:ease-out "Ease out"] [:ease-in-out "Ease in-out"]
             [:smoothstep "Smoothstep"] [:sine "Sine"]])

(def quantize-choices [["" "Continuous"] ["integer" "Whole numbers"] ["preferred" "Preferred beat ratios"]
                       ["free" "Free beat ratios"]])

(def ^:private numeric-types #{:number :integer})

(def linkable-types
  "Destination types a knob link can drive (#666, #667): numbers, integers,
  colours, vectors, enums (choices) and booleans (switches)."
  #{:number :integer :color :vector :enum :boolean})

(def type-labels {:number "number" :integer "integer" :color "colour" :vector "vector" :enum "choice" :boolean "switch"})

(defn type-of [schema] (some-> (:type schema) events/wire-id keyword))

(defn- enum-values [schema] (vec (or (:values schema) (:options schema))))

(defn- beat-schema? [schema]
  (or (= :beat-ratio (some-> (:semantic/type schema) events/wire-id keyword))
      (contains? #{:beats "beats"} (:unit schema))))

(defn- tidy [x] (js/Number (.toFixed x 6)))

(defn bounded-steps
  "Knob steps for a bounded number destination, or nil when it has no finite
  bounds (it keeps a text box then). Beat periods take the musical beat steps
  inside the bounds; integers every whole number (17 even steps past 32);
  other numbers a round step (1, 2, 2.5 or 5 times a power of ten) giving
  about 20 steps, plus both bounds: 0.05 for 0..1, 0.025 for 0..0.45."
  [schema]
  (let [type (type-of schema)
        [lo hi] (:bounds schema)]
    (when (and (#{:number :integer} type) (number? lo) (number? hi) (js/isFinite lo) (js/isFinite hi) (< lo hi))
      (let [even (fn [n] (mapv #(tidy (+ lo (* (- hi lo) (/ % (dec n))))) (range n)))]
        (cond
          (beat-schema? schema)
          (vec (sort (distinct (concat [lo] (filter #(< lo % hi) (get knob/musical-steps "beats")) [hi]))))
          (= :integer type)
          (if (<= (- hi lo) 32) (vec (range lo (inc hi))) (vec (distinct (map js/Math.round (even 17)))))
          :else
          (let [raw (/ (- hi lo) 20)
                magnitude (js/Math.pow 10 (js/Math.floor (js/Math.log10 raw)))
                step (some #(when (>= (* % magnitude) (* raw (- 1 1e-9))) (* % magnitude)) [1 2 2.5 5 10])
                first-k (js/Math.ceil (- (/ lo step) 1e-9))
                inner (take-while #(< % (- hi 1e-9)) (map #(tidy (* % step)) (iterate inc first-k)))]
            (vec (distinct (concat [lo] (filter #(> % (+ lo 1e-9)) inner) [hi])))))))))

(defn value-text
  "Readable text for a link endpoint or value of any destination type."
  [x]
  (cond (keyword? x) (name x)
        (boolean? x) (if x "on" "off")
        (vector? x) (str/join " " (map value-text x))
        (and (number? x) (not (integer? x))) (str/replace (.toFixed (js/Number x) 3) #"\.?0+$" "")
        :else (str x)))

(defn- choice-key [destination]
  (pr-str (into (sorted-map) (update-vals destination #(if (keyword? %) (events/wire-id %) %)))))

(defn- owner-of [instance]
  (if-let [cue (:cue-id instance)] {:cue-id cue} {:instance-id (:id instance)}))

(defn- owner-label [instance] (events/wire-id (or (:cue-id instance) (:id instance))))

(def ^:private period-schema {:type :number :bounds [0.125 8] :unit :beats :semantic/type :beat-ratio})

(defn destination-choices
  "Destinations on running launches that a knob can drive: effect parameters
  of every linkable type, the fields of bound waveforms and their registered
  inputs. A cue is addressed by cue ID, so the link follows relaunches; a
  launch without a cue by its instance ID."
  [show]
  (let [waveforms (into {} (map (juxt :id identity)) (:parameter-waveforms show))
        instances (->> (:instances show) (filter #(= "running" (events/wire-id (:phase % "running"))))
                       (sort-by :order))
        seen (volatile! #{})]
    (vec
     (for [instance instances
           :let [params (get-in instance [:definition :params])]
           choice (concat
                   (for [[param schema] (sort-by (comp str key) params)
                         :when (linkable-types (type-of schema))]
                     {:destination (merge {:kind :param :param param} (owner-of instance))
                      :schema schema :label (str (owner-label instance) " · " (name param))})
                   (for [[param {:keys [sources]}] (sort-by (comp str key) (:parameter-sources instance))
                         source sources
                         :when (= "lfo" (events/wire-id (:type source)))
                         :let [schema (get params param)
                               waveform (get waveforms (get-in source [:binding :waveform]))
                               base (merge {:kind :lfo :param param} (owner-of instance))
                               label (str (owner-label instance) " · " (name param) " LFO ")]
                         entry (concat
                                (when (numeric-types (type-of schema))
                                  [{:destination (assoc base :field :from) :schema schema :label (str label "low")}
                                   {:destination (assoc base :field :to) :schema schema :label (str label "gain (high)")}])
                                [{:destination (assoc base :field :period) :schema period-schema :label (str label "period")}]
                                (for [[input input-schema] (sort-by (comp str key) (:params waveform))
                                      :when (linkable-types (type-of input-schema))]
                                  {:destination (assoc base :input input) :schema input-schema
                                   :label (str label (name input))}))]
                     entry))
           :let [key (choice-key (:destination choice))]
           :when (not (@seen key))]
       (do (vswap! seen conj key) (assoc choice :key key))))))

(defn- parse-number [text]
  (let [text (str/trim (str text))]
    (cond
      (re-matches #"-?\d+/\d+" text) (let [[n d] (map js/parseInt (str/split text #"/"))]
                                       (when (and (js/isFinite n) (pos? d)) (/ n d)))
      (re-matches #"-?(\d+\.?\d*|\.\d+)" text) (js/parseFloat text)
      :else nil)))

(defn- bounded-knob
  "A knob for a bounded number (Joen on #1493: bounded number boxes become
  knobs); its centre still takes a typed value, Enter sets it. on-change gets
  [number text]. A second tap on the centre resets to `default`, else the
  schema's default."
  [schema {:keys [label entry-label value on-change disabled? default]}]
  (let [[lo hi] (:bounds schema)
        beats? (beat-schema? schema)]
    [knob/<step-knob> {:class "knob-bounded" :steps (bounded-steps schema) :min lo :max hi
                       :fine (cond beats? 0.125 (= :integer (type-of schema)) 1 :else (tidy (/ (- hi lo) 100)))
                       :unit (when beats? "beats") :decimal? (not beats?)
                       :label label :entry-label entry-label :disabled? disabled?
                       :default (if (number? default) default (let [d (:default schema)] (when (number? d) d)))
                       ;; Form fields hold text; a negative \"-1\" is a number only to parse-number.
                       :value (if (string? value) (parse-number value) value)
                       :on-change on-change}]))

(def ^:private window-schema {:type :number :bounds [0 1]})

(defn- parse-components
  "Numbers separated by spaces or commas, n of them when n is given, or nil."
  [text n]
  (let [parts (remove str/blank? (str/split (str/trim (str text)) #"[\s,]+"))
        values (map parse-number parts)]
    (when (and (seq parts) (every? number? values) (or (nil? n) (= n (count values))))
      (vec values))))

(def ^:private stepped-envelope-beats
  "Studio's default attack and release for a stepped destination, in beats:
  the same one beat for the whole range as `tolglow.knobs/stepped-envelope`."
  "1")

(defn step-choices
  "Step choices the form offers for a destination schema."
  [schema]
  (let [type (type-of schema)
        grid (when (number? (:step schema)) [["step" (str "Grid of " (value-text (:step schema)))]])]
    (case type
      (:enum :boolean :color) []
      :vector (into [["" "Continuous"]] grid)
      (into quantize-choices grid))))

(defn default-form
  "Starting endpoints for a destination: its bounds, two to half a beat for a
  period, a choice's first and last values, off to on for a switch, or a
  vector's default towards its upper bound. Stepped types start with an
  envelope (attack and release in beats for the whole range), so a brief
  spike or noisy input does not change the step."
  [{:keys [schema destination]}]
  (let [type (type-of schema)
        [low high] (or (:bounds schema) [0 1])
        period? (= :period (:field destination))
        common {:direction "up" :curve "linear" :quantize "" :input-low "0" :input-high "1" :attack "" :release ""
                :accelerate ""}
        smoothed #(assoc % :attack stepped-envelope-beats :release stepped-envelope-beats)]
    (case type
      :enum (smoothed (assoc common :from "0" :to (str (dec (count (enum-values schema))))))
      :boolean (smoothed (assoc common :from "false" :to "true"))
      :color (let [d (vec (or (:default schema) [0 0 0]))]
               (assoc common :from (value-text d) :to (value-text (mapv #(- 1 %) d))))
      :vector (let [n (or (:size schema) (count (:default schema)) 3)
                    d (vec (or (:default schema) (repeat n low)))
                    grid? (number? (:step schema))]
                (cond-> (assoc common :from (value-text d) :to (value-text (vec (repeat n high))))
                  grid? (-> (assoc :quantize "step") smoothed)))
      ;; Stepped as the show decides it (`tolglow.knobs/stepped?`): integers,
      ;; beat-ratio periods and numbers on a declared :step grid.
      (let [grid? (number? (:step schema))]
        (cond-> (assoc common :from (str (if period? 2 low)) :to (str (if period? 0.5 high))
                       :quantize (cond period? "preferred" grid? "step" :else ""))
          (or period? grid? (= :integer type)) smoothed)))))

(defn- endpoint
  "Parse one endpoint for a schema type, or nil."
  [schema text]
  (case (type-of schema)
    :enum (let [values (enum-values schema) i (js/parseInt text 10)]
            (when (and (js/isFinite i) (< -1 i (count values))) (nth values i)))
    :boolean (case (str text) "true" true "false" false nil)
    :color (parse-components text 3)
    :vector (parse-components text (:size schema))
    (parse-number text)))

(defn- endpoint-error [schema]
  (case (type-of schema)
    :enum "Choose a value for From and To."
    :boolean "Choose off or on for From and To."
    :color "Enter three numbers from 0 to 1 for each colour, such as 1 0.5 0."
    :vector (str "Enter " (or (:size schema) "the") " numbers for From and To, separated by spaces.")
    "Enter numbers for From and To, such as 0.25 or 1/2."))

(defn- stepped-form?
  "Whether the form's destination steps, as the show decides it
  (`tolglow.knobs/stepped?`): choices, switches, integers, grids and links with
  whole-number or beat-ratio steps."
  [schema quantize]
  (boolean (or (#{:enum :boolean :integer} (type-of schema)) (some? quantize))))

(defn form-quantize
  "The link :quantize the form's Steps choice means for a destination schema,
  or nil for continuous."
  [schema form]
  (case (:quantize form)
    "integer" :integer "preferred" {:ratios :preferred} "free" {:ratios :free}
    "step" (when (number? (:step schema)) {:step (:step schema)})
    nil))

(defn accelerate-offered?
  "Whether Accelerate applies to the destination and current Steps choice."
  [schema form]
  (not (stepped-form? schema (form-quantize schema form))))

(def ^:private envelope-stages [[:attack "Attack"] [:release "Release"] [:accelerate "Accelerate"]])

(def ^:private invalid-envelope
  "Attack, release and acceleration are beats from 0 to 64, such as 1 or 1/2, or blank for none.")

(defn- parse-stage [text unit exact?]
  (let [text (str/trim (str text))
        [_ numerator denominator] (re-matches #"(\d{1,128})/(\d{1,128})" text)
        n (or (parse-number text)
              (when (and exact? (re-matches #"-?(\d+\.?\d*|\.\d+)[eE][+-]?\d+" text))
                (js/Number text)))]
    (cond
      (empty? text) nil
      (or (not (and (number? n) (<= 0 n 64)))
          (and exact? (str/includes? text "/") (not denominator))) ::invalid
      (zero? n) nil
      (and exact? denominator) {unit (transit/->BeatFraction numerator (str/replace denominator #"^0+" ""))}
      :else {unit n})))

(defn- tagged-duration-text [n]
  ;; Standard Transit numeric tags retain the JVM's decimal and integer strings.
  (when (or (wire/bigdec? n) (wire/bigint? n)) (.-rep ^js n)))

(defn- positive-duration? [duration]
  (when-let [[_ n] (first duration)]
    (pos? (if-let [text (tagged-duration-text n)] (js/Number text) (transit/fraction-value n)))))

(defn- envelope-error [stages invalid-message]
  (cond
    (some #{::invalid} (vals stages)) invalid-message
    (and (positive-duration? (:accelerate stages))
         (not (some #(positive-duration? (get stages %)) [:attack :release])))
    "Acceleration needs an attack or release: it is the time the level takes to reach their speed."))

(defn envelope-warning
  "A note when only one of attack and release is set: moves the other way are
  not smoothed and jump at once, also out of an accelerating follower."
  [form]
  (let [set? (fn [k] (let [duration (parse-stage (get form k) :beats true)]
                       (and (map? duration) (positive-duration? duration))))]
    (cond
      (and (set? :attack) (not (set? :release))) "Only attack is set: falling moves jump at once."
      (and (set? :release) (not (set? :attack))) "Only release is set: rising moves jump at once.")))

(defn link-payload
  "Build a :knob/link link from the add form, or {:error message}. The form's
  endpoints are read for the destination's type. A stepped link ignores the
  draft acceleration, which remains available if Steps returns to Continuous."
  [{:keys [choice form variable link-id]}]
  (let [schema (when (map? choice) (:schema choice))
        quantize (form-quantize schema form)
        stepped? (stepped-form? schema quantize)
        from (endpoint schema (:from form)) to (endpoint schema (:to form))
        low (parse-number (:input-low form "0")) high (parse-number (:input-high form "1"))
        stages (into {} (keep (fn [[stage _]]
                                (when-let [duration (parse-stage (get form stage) :beats false)] [stage duration])))
                     (if stepped? (pop envelope-stages) envelope-stages))
        error (envelope-error stages invalid-envelope)
        destination (if (= "variable" choice)
                      {:kind :variable :variable (keyword (str/trim (str variable)))}
                      (:destination choice))]
    (cond
      (and (= "variable" choice) (str/blank? (str variable))) {:error "Name the show variable."}
      (nil? destination) {:error "Choose a destination."}
      (or (nil? from) (nil? to)) {:error (endpoint-error schema)}
      (not (and (number? low) (number? high) (<= 0 low) (< low high) (<= high 1)))
      {:error "The knob window needs Start below End, both between 0 and 1."}
      error {:error error}
      :else
      {:link (cond-> {:id link-id :destination destination :range [from to]
                      :direction (keyword (:direction form "up")) :curve (keyword (:curve form "linear"))
                      :input [low high]}
               quantize (assoc :quantize quantize)
               ;; Send an envelope only when the operator set one. Blank fields on a stepped
               ;; destination mean no smoothing ({}), not the show's stepped default.
               (or (seq stages) stepped?) (assoc :envelope stages))})))

(defn edited-link
  "A typed projected link with one field changed, ready to send as :knob/link."
  [link path value]
  ;; A link without an envelope keeps none: an edit sends {} so the show does not
  ;; add the stepped default to a link restored from an older backup.
  (-> (select-keys link [:id :destination :range :direction :curve :input :quantize :envelope])
      (assoc-in path value)
      (update :envelope #(or % {}))
      (cond-> (nil? (:quantize link)) (dissoc :quantize))))

(defn- duration-value-text [n]
  (if (transit/fraction? n)
    (str (:numerator n) "/" (:denominator n))
    (or (tagged-duration-text n) (str n))))

(defn- stage-unit [envelope stage]
  (or (ffirst (get envelope stage)) :beats))

(defn- envelope-form [envelope]
  (into {} (map (fn [[stage _]]
                  [stage (if-let [[_ n] (first (get envelope stage))] (duration-value-text n) "")]))
        envelope-stages))

(defn- saved-accelerate-offered? [{:keys [schema quantize]}]
  (and schema (not (stepped-form? schema quantize))))

(defn- envelope-edit [link draft]
  (let [saved (:envelope link)
        changes (into {} (map (fn [[stage text]] [stage (parse-stage text (stage-unit saved stage) true)])) draft)
        stages (merge saved changes)]
    (cond
      (and (contains? draft :accelerate) (not (saved-accelerate-offered? link)))
      {:error "Acceleration is available for continuous destinations."}
      :else
      (if-let [error (envelope-error stages "Enter timings from 0 to 64 in the units shown. Use a number such as 1 or 1/2, or leave it blank for an immediate stage.")]
        {:error error}
        {:changes changes}))))

(defn envelope-text
  "Readable attack and release of a link's envelope, with the time it takes to
  reach full speed when it follows with bounded acceleration, or nil."
  [{:keys [envelope]}]
  (let [beats (fn [d] (when-let [[unit n] (first d)] (str (duration-value-text n) " " (name unit))))]
    (when (seq envelope)
      (str "smooths " (or (beats (:attack envelope)) "0") " up · " (or (beats (:release envelope)) "0") " down"
           (when-let [a (beats (:accelerate envelope))] (str " · full speed in " a))))))

(defn- next-link-id [knob]
  (let [ids (set (map (comp events/wire-id :id) (:links knob)))]
    (first (remove ids (map #(str "link-" %) (iterate inc (inc (count ids))))))))

;; Events

(defn- send [db op fields]
  (let [knob (events/wire-id (:knob-id fields))
        [effect request] (events/command db op fields nil nil)]
    {:db (update-in db ui-path dissoc :error)
     :fx [[effect (assoc request :on-failure [::failed knob])]]}))

(rf/reg-event-db ::failed
  (fn [db [_ _ message]] (assoc-in db (conj ui-path :error) (str message))))

(rf/reg-event-db ::edit (fn [db [_ path value]] (assoc-in db (into ui-path path) value)))

(rf/reg-event-fx ::create
  (fn [{:keys [db]} _]
    (let [name (str/trim (str (get-in db (conj ui-path :new-name))))
          existing (set (map (comp events/wire-id :id) (get-in db [:show :knobs :knobs])))
          id (first (remove existing (map #(str "knob-" %) (iterate inc 1))))]
      (if (str/blank? name)
        {:db (assoc-in db (conj ui-path :error) "Name the multi-param first.")}
        (-> (send db :knob/create {:knob-id id :name name})
            (assoc-in [:db :ui :knobs :new-name] ""))))))

;; Slider turns: at most one :knob/set per knob is in flight, so the owner
;; admits them in the order they were made and the last position wins. Turns
;; made while one is in flight collapse into the latest value, sent when the
;; receipt arrives. The draft stays on screen until a snapshot at or past the
;; receipt's revision arrives; afterwards the projection wins, including
;; values set from the REPL or Push.

(defn choice-token [id] (pr-str [id]))

(defn options
  "Select entries from typed knob projections, with distinct tokens and labels."
  [knobs]
  (let [choices (mapv (fn [{:keys [id name]}] {:id id :value (choice-token id) :label (or name (events/wire-id id))}) knobs)
        labels (frequencies (map :label choices))]
    (mapv (fn [{:keys [id label] :as choice}]
            (cond-> choice (> (get labels label) 1) (assoc :label (str label " (" (pr-str id) ")"))))
          choices)))

(defn- slider-owner [db]
  (projection/identity-of (or (get-in db [:server-projection :view]) (:show db))))

(defn- send-value [db owner knob-id value]
  (let [fields (cond-> {:knob-id knob-id :value value} (:show-id owner) (assoc :show-id (:show-id owner)))
        [effect request] (events/command db :knob/set fields [::value-acked owner knob-id value]
                                        (:epoch owner) nil (:runtime-id owner))]
    {:db (-> db (update-in ui-path dissoc :error) (assoc-in (into ui-path [:in-flight knob-id]) owner))
     :fx [[effect (assoc request :typed? true :on-failure [::value-failed owner knob-id value])]]}))

(defn- after-value-receipt
  "Send the newest unsent turn of a knob, if any, after a receipt for sent."
  [db owner knob-id sent]
  (let [db (update-in db (conj ui-path :in-flight) dissoc knob-id)
        draft (get-in db (into ui-path [:drafts knob-id]))]
    (if (and draft (not= sent (:value draft)))
      (send-value db owner knob-id (:value draft))
      {:db db})))

(defn draft-value
  "The slider position to show for a knob: an unconfirmed local turn, or nil
  once the projection has caught up with it."
  [db knob]
  (let [{:keys [value revision owner]} (get-in db (into ui-path [:drafts (:id knob)]))]
    (when (and (number? value) (= owner (slider-owner db))
               (or (nil? revision) (< (get-in db [:show :revision] 0) revision)))
      value)))

(rf/reg-event-fx ::set-value
  (fn [{:keys [db]} [_ knob-id value originating-owner]]
    (let [owner (slider-owner db)]
      (when (and (number? value) (<= 0 value 1) (or (nil? originating-owner) (= owner originating-owner)))
        (let [db (assoc-in db (into ui-path [:drafts knob-id]) {:value value :owner owner})]
          (if (= owner (get-in db (into ui-path [:in-flight knob-id])))
            {:db db}
            (send-value db owner knob-id value)))))))

(rf/reg-event-fx ::value-acked
  (fn [{:keys [db]} [_ owner knob-id value ack]]
    (when (= owner (slider-owner db) (get-in db (into ui-path [:in-flight knob-id])))
      (let [path (into ui-path [:drafts knob-id])
            db (cond-> db (= value (get-in db (conj path :value)))
                 (assoc-in (conj path :revision) (:revision ack)))]
        (after-value-receipt db owner knob-id value)))))

(rf/reg-event-fx ::value-failed
  (fn [{:keys [db]} [_ owner knob-id value message]]
    (when (= owner (slider-owner db) (get-in db (into ui-path [:in-flight knob-id])))
      (let [db (cond-> db (= value (get-in db (into ui-path [:drafts knob-id :value])))
                 (update-in (conj ui-path :drafts) dissoc knob-id))
            next-step (after-value-receipt db owner knob-id value)]
        (update next-step :db assoc-in (conj ui-path :error) (str message))))))

(rf/reg-event-fx ::add-link
  ;; target is {:form-key :op :fields :link-id :error-path :on-failure}: a kept
  ;; knob sends :knob/link, the generated candidate :knob-candidate/link.
  (fn [{:keys [db]} [_ {:keys [form-key op fields link-id error-path on-failure]}]]
    (let [{:keys [choice-key form variable]} (get-in db (into ui-path [:forms form-key]))
          choice (if (= "variable" choice-key) "variable"
                     (some #(when (= choice-key (:key %)) %) (destination-choices (:show db))))
          result (link-payload {:choice choice :form form :variable variable :link-id link-id})]
      (if-let [error (:error result)]
        {:db (assoc-in db error-path error)}
        (let [[effect request] (events/command db op (assoc fields :link (:link result)) nil nil)]
          {:db (-> db (update-in (pop error-path) dissoc (peek error-path)) (update-in (conj ui-path :forms) dissoc form-key))
           :fx [[effect (assoc request :on-failure on-failure)]]})))))

(defn knob-link-target
  "The ::add-link target for a kept knob."
  [knob]
  (let [key (events/wire-id (:id knob))]
    {:form-key key :op :knob/link :fields {:knob-id (:id knob)} :link-id (next-link-id knob)
     :error-path (conj ui-path :error) :on-failure [::failed key]}))

(defn- saved-link [db [knob-id link-id]]
  (let [knob (some #(when (= knob-id (:id %)) %) (get-in db [:server-projection :view :knobs :knobs]))]
    (some #(when (= link-id (:id %)) %) (:links knob))))

(rf/reg-event-fx ::edit-link
  (fn [{:keys [db]} [_ knob-id link-id path value]]
    (if-let [link (saved-link db [knob-id link-id])]
      (send db :knob/link {:knob-id knob-id :link (edited-link link path value)})
      {:db (assoc-in db (conj ui-path :error) "The knob link is no longer available.")})))

(def ^:private envelope-editor-path (conj ui-path :envelope-editor))

(defn- envelope-editor [db row]
  (let [{:keys [owner revision] :as editor} (get-in db envelope-editor-path)
        show (:show db)]
    (when (and (= row (:row editor)) (= owner (projection/identity-of show)))
      (cond-> editor
        (and (some? revision) (<= revision (:revision show 0)))
        (dissoc :basis :draft :request :revision)))))

(defn- envelope-basis [link]
  (select-keys link [:destination :envelope]))

(defn- stale-envelope? [editor link]
  (and (:basis editor) (not (:request editor)) (not= (:basis editor) (envelope-basis link))))

(rf/reg-event-db ::toggle-envelope
  (fn [db [_ row]]
    (let [{:keys [open? request] :as editor} (envelope-editor db row)]
      (if open?
        (if request
          (assoc-in db envelope-editor-path (assoc editor :open? false))
          (update-in db ui-path dissoc :envelope-editor))
        (if (saved-link db row)
          (assoc-in db envelope-editor-path
                    (assoc (or editor {:row row :owner (projection/identity-of (:show db))}) :open? true))
          db)))))

(rf/reg-event-db ::use-current-envelope
  (fn [db [_ row]]
    (let [editor (envelope-editor db row)]
      (if (and (:open? editor) (not (:request editor)))
        (assoc-in db envelope-editor-path (dissoc editor :basis :draft :error))
        db))))

(rf/reg-event-db ::draft-envelope
  (fn [db [_ row stage text]]
    (let [editor (envelope-editor db row)
          link (saved-link db row)]
      (if (and link (:open? editor) (not (:request editor)) (not (stale-envelope? editor link))
               (get-in db [:connection :connected?]))
        (let [draft (if (= text (get (envelope-form (:envelope link)) stage))
                      (dissoc (:draft editor) stage)
                      (assoc (:draft editor) stage text))]
          (assoc-in db envelope-editor-path
                    (cond-> (dissoc editor :error :basis :draft)
                      (seq draft) (assoc :basis (envelope-basis link) :draft draft))))
        db))))

(rf/reg-event-fx ::save-envelope
  (fn [{:keys [db]} [_ [knob-id :as row]]]
    (let [editor (envelope-editor db row)
          link (saved-link db row)]
      (when (and link (:open? editor) (seq (:draft editor)) (not (:request editor))
                 (not (stale-envelope? editor link)) (get-in db [:connection :connected?]))
        (let [{:keys [changes error]} (envelope-edit link (:draft editor))]
          (if error
            {:db (assoc-in db envelope-editor-path (assoc editor :error error))}
            (let [id (str (random-uuid))
                  fields {:knob-id knob-id :link (select-keys link [:id :destination])
                          :expected-envelope (:envelope link) :envelope-changes changes}
                  [effect request] (events/command db :knob/link fields [::envelope-acked row id])]
              {:db (assoc-in db envelope-editor-path (assoc (dissoc editor :error) :request id))
               :fx [[effect (assoc request :typed? true :on-failure [::envelope-failed row id])]]})))))))

(rf/reg-event-db ::envelope-failed
  (fn [db [_ row id message]]
    (let [{:keys [request open?] :as editor} (envelope-editor db row)]
      (if (= request id)
        (if open?
          (assoc-in db envelope-editor-path (assoc (dissoc editor :request) :error (str message)))
          (update-in db ui-path dissoc :envelope-editor))
        db))))

(rf/reg-event-fx ::envelope-acked
  (fn [{:keys [db]} [_ row id ack]]
    (when-let [{:keys [request] :as editor} (envelope-editor db row)]
      (when (= id request)
        (if-let [revision (:revision ack)]
          {:db (assoc-in db envelope-editor-path (assoc editor :revision revision))}
          {:dispatch [::envelope-failed row id "The show has not confirmed the save. Reopen the envelope to check its current timings."]})))))

;; A pinned row is forgotten with its link or knob: ids are reused, and a new
;; link-2 must not open already pinned.
(defn- forget-envelope
  "Drops the envelope editor when its row belongs to the knob (and link)."
  [db knob-id link-id]
  (let [[k l] (get-in db (conj envelope-editor-path :row))]
    (cond-> db
      (and (= k knob-id) (or (nil? link-id) (= l link-id))) (update-in ui-path dissoc :envelope-editor))))

;; Knob edits waiting on their debounce or the readout's blur, by
;; [knob-id link-id index] → {:timer :send!}. Unlinking or removing drops
;; them: :knob/link upserts, so a late edit would re-add the link.
(defonce ^:private pending-sends (atom {}))

(defn- drop-pending! [knob-id link-id]
  (doseq [[[k l :as row] {:keys [timer]}] @pending-sends
          :when (and (= k knob-id) (or (nil? link-id) (= l link-id)))]
    (some-> timer js/clearTimeout)
    (swap! pending-sends dissoc row)))

(rf/reg-fx ::drop-pending (fn [[knob-id link-id]] (drop-pending! knob-id link-id)))

(rf/reg-event-fx ::unlink
  (fn [{:keys [db]} [_ knob-id link-id]]
    (update (send (-> db
              (update-in (into ui-path [:open-links (events/wire-id knob-id)]) dissoc (events/wire-id link-id))
              (forget-envelope knob-id link-id))
                  :knob/unlink {:knob-id knob-id :link-id link-id})
            :fx conj [::drop-pending [knob-id link-id]])))

(rf/reg-event-fx ::remove
  (fn [{:keys [db]} [_ knob-id]]
    (update (send (-> db (update-in (conj ui-path :open-links) dissoc (events/wire-id knob-id)) (forget-envelope knob-id nil))
                  :knob/remove {:knob-id knob-id})
            :fx conj [::drop-pending [knob-id nil]])))

;; The summary closes an open envelope editor with the pin, so it never sits
;; expanded but inert.
(rf/reg-event-db ::toggle-row
  (fn [db [_ knob-id link-id open?]]
    (cond-> (assoc-in db (into ui-path [:open-links (events/wire-id knob-id) (events/wire-id link-id)]) open?)
      (not open?) (forget-envelope knob-id link-id))))

;; Views

(defn- input-value [event] (.. event -target -value))

(defn- status-text [{:keys [status reason message diverged? shared-with]}]
  (str/join " · " (remove nil? [(when-not (= "ok" (events/wire-id status))
                                   (str (events/wire-id status) (when reason (str " (" (events/wire-id reason) ")"))))
                                 (when (and message (not= "ok" (events/wire-id status))) message)
                                 (when diverged? "differs from the knob until it moves")
                                 (when (seq shared-with) (str "shared with " (str/join ", " (map events/wire-id shared-with))))])))

(defn- range-text-input [knob-id link-id link index]
  (let [value (get-in link [:range index])]
    [:input.knob-range-input
     {:type "text" :inputMode "decimal" :default-value (str value) :key (str value)
      :aria-label (str (:label link) (if (zero? index) " from" " to"))
      :on-blur #(when-let [n (parse-number (input-value %))]
                  (when (not= n value)
                    (rf/dispatch [::edit-link knob-id link-id [:range index] n])))
      :on-key-down #(when (= "Enter" (.-key %)) (.blur (.-target %)))}]))

(defn- entry-focused? []
  (some-> js/document .-activeElement .-classList (.contains "step-knob__entry")))

(defn- range-knob
  "A kept link's endpoint as a knob. Turns collapse into one edit 250 ms after
  the last; a typed value is sent on Enter or leaving the readout, like the
  old box, never mid-typing. The pending value shows until the show reports
  it (or 3 s pass, so a refused edit snaps back). Leaving the page flushes
  a pending edit; unlinking drops it."
  [knob-id link-id link index]
  (r/with-let [pending (r/atom nil)
               row [knob-id link-id index]
               flush! (fn []
                        (when-let [{:keys [timer send!]} (get @pending-sends row)]
                          (some-> timer js/clearTimeout)
                          (swap! pending-sends dissoc row)
                          (send!)))]
    (let [value (get-in link [:range index])
          n @pending
          _ (when (and (some? n) (= n value)) (reset! pending nil))
          title (str (:label link) (if (zero? index) " from" " to"))]
      [:span.knob-bounded-slot
       {:on-blur (fn [^js event]
                   (when (.. event -target -classList (contains "step-knob__entry")) (flush!)))}
       [bounded-knob (:schema link)
        {:label (str title " knob") :entry-label title :value (if (some? n) n value)
         :on-change (fn [next _]
                      (let [next (tidy next)
                            send! (fn []
                                    (rf/dispatch [::edit-link knob-id link-id [:range index] next])
                                    (js/setTimeout #(when (= next @pending) (reset! pending nil)) 3000))]
                        (reset! pending next)
                        (some-> (get-in @pending-sends [row :timer]) js/clearTimeout)
                        (swap! pending-sends assoc row
                               {:send! send! :timer (when-not (entry-focused?) (js/setTimeout flush! 250))})))}]])
    (finally (flush!))))

(defn- range-input [knob-id link-id link index]
  (if (bounded-steps (:schema link))
    [range-knob knob-id link-id link index]
    [range-text-input knob-id link-id link index]))

(defn- envelope-fields [form envelope accelerate? disabled? edit!]
  [:<>
   (for [[stage label] (if accelerate? envelope-stages (pop envelope-stages))]
     ^{:key stage}
     [:label (str label " (" (name (stage-unit envelope stage)) ")")
      [:input {:type "text" :aria-label label :placeholder "none" :disabled disabled?
               :value (get form stage "") :on-change (edit! stage)}]])
   (when-let [warning (envelope-warning form)] [:p.small.muted {:role "note"} warning])])

(defn- reveal-envelope-input! [^js form]
  (let [document (.-ownerDocument form)
        window (.-defaultView document)
        input (.-activeElement document)]
    (when (and (.contains form input) (= "INPUT" (.-tagName input))
               (.-matches (.matchMedia window "(max-width: 37.5rem)")))
      (let [viewport (.-visualViewport window)
            top (if viewport (.-offsetTop viewport) 0)
            bottom (if viewport (+ top (.-height viewport)) (.-innerHeight window))
            nav (some-> (.querySelector document ".sidebar") .getBoundingClientRect)
            bottom (if (and nav (pos? (.-height nav)) (< top (.-top nav) bottom)) (.-top nav) bottom)
            offset (+ 8 (- (.-bottom (.getBoundingClientRect input)) bottom))]
        (when (pos? offset) (.scrollBy window #js {:top (js/Math.ceil offset) :behavior "instant"}))))))

(defn- envelope-viewport-ref []
  (let [detach! (volatile! nil)]
    (fn [^js form]
      (when-let [f @detach!] (f))
      (vreset! detach!
               (when form
                 (let [window (.. form -ownerDocument -defaultView)
                       viewport (or (.-visualViewport window) window)
                       reveal! (fn [_] (reveal-envelope-input! form))]
                   (.addEventListener viewport "resize" reveal!)
                   (fn [] (.removeEventListener viewport "resize" reveal!)))))
      nil)))

(defn- saved-envelope-form [row link editor connected?]
  (r/with-let [viewport-ref (envelope-viewport-ref)]
    (let [stale? (stale-envelope? editor link)
          pending? (some? (:request editor))
          disabled? (or (not connected?) stale? pending?)
          envelope (:envelope (or (:basis editor) link))
          form (merge (envelope-form envelope) (:draft editor))]
      [:form.knob-envelope-form
       {:ref viewport-ref
        :on-focus (fn [^js event] (reveal-envelope-input! (.-currentTarget event)))
        :on-submit #(do (.preventDefault %) (rf/dispatch [::save-envelope row]))}
       [:div.knob-add-grid
        [envelope-fields form envelope (saved-accelerate-offered? link) disabled?
         (fn [stage] #(rf/dispatch [::draft-envelope row stage (input-value %)]))]]
       (when-let [error (:error editor)]
         [:p.knob-error {:role "alert"} error])
       (when stale?
         [:p.small.muted {:role "status"} "The show has new timings for this link."])
       [:div.knob-envelope-actions
        [:button.button {:data-icon "save" :type "submit" :disabled (or disabled? (empty? (:draft editor)))}
         (if pending? "Saving envelope…" "Save envelope")]
        (when stale?
          [:button.text-button {:data-icon "check" :type "button" :on-click #(rf/dispatch [::use-current-envelope row])}
           "Use current envelope"])]])))

(defn- link-row [db knob typed-link sweep connected?]
  (let [knob-id (:id knob) link-id (:id typed-link)
        row [knob-id link-id]
        editor (envelope-editor db row)
        envelope-open? (boolean (:open? editor))
        link (projection/presentation typed-link)
        id (events/wire-id link-id)
        open? (true? (get-in db (into ui-path [:open-links (events/wire-id knob-id) id])))
        numeric? (every? number? (:range link))]
    ;; One line (label, shape, value); hover previews the editing controls and
    ;; the summary pins them open, so a card shows every destination at once.
    [link-row/row {:id (str "knob-" (events/wire-id knob-id) "-" id) :class "knob-link" :label (:label link)
                   ;; An open envelope editor pins its row, so a draft can't hide.
                   :link link :sweep sweep :open? (or open? envelope-open?)
                   :on-toggle #(rf/dispatch [::toggle-row knob-id link-id (not (or open? envelope-open?))])
                   :value-label (str (:label link) " resolved value")
                   ;; Divergence, sharing and dangling show at rest, not only when open.
                   :note (let [status (status-text link)
                               now (when (:diverged? link) (some->> (get-in link [:current :text]) (str "now ")))]
                           (when (or (seq status) now)
                             [:span.knob-link-status.small (str/join " · " (remove str/blank? [now status]))]))}
     [:div.knob-link-controls
      (if numeric?
        ;; Keyed by destination: a reused link id for another destination
        ;; starts a fresh knob rather than inheriting a pending edit.
        (let [k (pr-str (:destination link))]
          [:<> ^{:key (str k 0)} [range-input knob-id link-id link 0] [:span.small.muted "→"]
           ^{:key (str k 1)} [range-input knob-id link-id link 1]])
        [:span.small.muted (str (value-text (first (:range link))) " → " (value-text (second (:range link))))])
      (when-let [text (envelope-text typed-link)]
        [:span.knob-envelope-summary.small.muted {:title "Time the smoothed knob takes to cross the whole range, rising and falling"} text])
      [:select {:value (events/wire-id (:direction link "up")) :disabled (not connected?)
                :aria-label (str (:label link) " direction")
                :on-change #(rf/dispatch [::edit-link knob-id link-id [:direction] (keyword (input-value %))])}
       [:option {:value "up"} "Up"] [:option {:value "down"} "Down"]]
      ;; A choice or switch steps through equal knob zones; a curve would only move the boundaries.
      (when-not (#{:enum :boolean} (type-of (:schema link)))
        [:select {:value (events/wire-id (:curve link :linear)) :disabled (not connected?)
                  :aria-label (str (:label link) " curve")
                  :on-change #(rf/dispatch [::edit-link knob-id link-id [:curve] (keyword (input-value %))])}
         (for [[curve title] curves] ^{:key curve} [:option {:value (name curve)} title])])
      [:button.text-button {:type "button" :aria-expanded envelope-open?
                            :on-click #(rf/dispatch [::toggle-envelope row])} "Envelope"]
      [:button.text-button {:data-icon "trash-2" :type "button" :disabled (not connected?) :aria-label (str "Remove link " (:label link))
                            :title "Remove this destination"
                            :on-click #(rf/dispatch [::unlink knob-id link-id])}]]
     (when envelope-open? [saved-envelope-form row typed-link editor connected?])]))

(defn- endpoint-input
  "From or To for the chosen destination's type: a value list for a choice,
  off/on for a switch, a knob for a bounded number, text for other numbers,
  colours and vectors. on-change takes an input event; put! takes the knob's [number text]."
  [schema label value on-change put!]
  (case (when-not (bounded-steps schema) (type-of schema))
    :enum [:select {:aria-label label :value value :on-change on-change}
           (for [[i v] (map-indexed vector (enum-values schema))] ^{:key i} [:option {:value (str i)} (value-text v)])]
    :boolean [:select {:aria-label label :value value :on-change on-change}
              [:option {:value "false"} "Off"] [:option {:value "true"} "On"]]
    nil (if (bounded-steps schema)
          [bounded-knob schema {:label (str label " knob") :entry-label label :value value :on-change put!}]
          [:input {:type "text" :inputMode "decimal" :aria-label label :value value :on-change on-change}])
    [:input {:type "text" :inputMode (if (#{:color :vector} (type-of schema)) "text" "decimal") :aria-label label
             :value value :on-change on-change
             :placeholder (case (type-of schema) :color "r g b" :vector "x y z" nil)}]))

(defn add-link-form
  "Typed destination picker. target is the ::add-link target (`knob-link-target`
  or the candidate's); summary names the action."
  [db {:keys [form-key] :as target} connected? summary]
  (let [{:keys [choice-key form variable]} (get-in db (into ui-path [:forms form-key]))
        choices (destination-choices (:show db))
        choice (some #(when (= choice-key (:key %)) %) choices)
        schema (:schema choice)
        form (or form (when choice (default-form choice)) (default-form {}))
        steps (if choice (step-choices schema) quantize-choices)
        edit! (fn [field] #(rf/dispatch [::edit [:forms form-key :form field] (input-value %)]))
        ;; A knob's [number text]: keep the typed text (\"1/3\" stays exact)
        ;; only when it parses back to the number, else the number itself.
        put! (fn [field] (fn [n text]
                           (rf/dispatch [::edit [:forms form-key :form field]
                                         (if (= n (parse-number text)) text (str (tidy n)))])))]
    [:details.knob-add-link
     [:summary summary]
     [:div.knob-add-grid
      [:label "Destination"
       [:select {:value (or choice-key "") :aria-label "Knob destination"
                 :on-change #(let [k (input-value %)
                                   c (some (fn [c] (when (= k (:key c)) c)) choices)]
                               (rf/dispatch [::edit [:forms form-key] {:choice-key k :form (default-form (or c {}))}]))}
        [:option {:value ""} "Choose…"]
        (for [{:keys [key label schema]} choices]
          ^{:key key} [:option {:value key} (str label " (" (type-labels (type-of schema)) ")")])
        [:option {:value "variable"} "Show variable…"]]]
      (when (= "variable" choice-key)
        [:label "Variable" [:input {:type "text" :aria-label "Variable" :value (or variable "") :placeholder "look/energy"
                                    :on-change #(rf/dispatch [::edit [:forms form-key :variable] (input-value %)])}]])
      [:label "From" [endpoint-input schema "From" (:from form) (edit! :from) (put! :from)]]
      [:label "To" [endpoint-input schema "To" (:to form) (edit! :to) (put! :to)]]
      [:label "Direction" [:select {:aria-label "Direction" :value (:direction form) :on-change (edit! :direction)}
                           [:option {:value "up"} "Up"] [:option {:value "down"} "Down"]]]
      (when-not (#{:enum :boolean} (type-of schema))
        [:label "Curve" [:select {:aria-label "Curve" :value (:curve form) :on-change (edit! :curve)}
                         (for [[curve title] curves] ^{:key curve} [:option {:value (name curve)} title])]])
      (when (seq steps)
        [:label "Steps" [:select {:aria-label "Steps" :value (:quantize form) :on-change (edit! :quantize)}
                         (for [[value title] steps] ^{:key value} [:option {:value value} title])]])
      [envelope-fields form nil (accelerate-offered? schema form) false edit!]
      [:label "Knob start" [bounded-knob window-schema {:label "Knob start knob" :entry-label "Knob start"
                                                        :value (:input-low form) :on-change (put! :input-low)}]]
      [:label "Knob end" [bounded-knob window-schema {:label "Knob end knob" :entry-label "Knob end" :default 1
                                                      :value (:input-high form) :on-change (put! :input-high)}]]]
     [:button.button {:data-icon "link" :type "button" :disabled (or (not connected?) (str/blank? (str choice-key)))
                      :on-click #(do (when-not (get-in db (into ui-path [:forms form-key :form]))
                                       (rf/dispatch-sync [::edit [:forms form-key :form] form]))
                                     (rf/dispatch [::add-link target]))}
      "Link"]]))

(defn- knob-card [db knob connected?]
  (let [key (events/wire-id (:id knob))
        value (or (draft-value db knob) (projection/presentation (:value knob)))]
    [:article.knob-card {:data-knob-id key}
     [:div.knob-head
      [:strong (:name knob)]
      [:output.knob-value {:aria-label (str (:name knob) " value")} (.toFixed (js/Number value) 3)]
      (when (:recipe knob)
        ;; Literal keyword: knob-candidates requires this namespace.
        [:button.text-button {:data-icon "rotate-ccw" :type "button" :disabled (not connected?)
                              :aria-label (str "Regenerate " (:name knob) " from its recipe")
                              :title "Suggest this multi-param again from its recipe"
                              :on-click #(rf/dispatch [:tolglow.studio.knob-candidates/repeat (:id knob)])}])
      [:button.text-button {:data-icon "trash-2" :type "button" :disabled (not connected?) :aria-label (str "Remove knob " (:name knob))
                            :title "Remove this multi-param"
                            :on-click #(rf/dispatch [::remove (:id knob)])}]]
     [:input.knob-slider {:type "range" :min 0 :max 1 :step 0.001 :value value :disabled (not connected?)
                          :aria-label (str (:name knob) " knob")
                          ;; Synchronous, so a render for an earlier owner receipt cannot put the
                          ;; previous draft back under a fast drag.
                          :on-change #(rf/dispatch-sync [::set-value (:id knob) (js/parseFloat (input-value %)) (slider-owner db)])}]
     (if (seq (:links knob))
       [:ul.link-rows.knob-links (for [link (:links knob)] ^{:key (events/wire-id (:id link))} [link-row db knob link value connected?])]
       [:p.small.muted "No destinations yet. Add one below."])
     [add-link-form db (knob-link-target knob) connected? "Add destination"]]))

(def ^:private card-paths
  ;; Destination choices follow the running launches, and a draft is checked
  ;; against the show's identity and revision.
  [[:show] [:server-projection :view :runtime-id] [:server-projection :view :show-id] [:server-projection :view :epoch]
   [:ui :knobs :drafts] [:ui :knobs :forms] [:ui :knobs :open-links] envelope-editor-path])

(def ^:private panel-paths
  [[:server-projection :view :knobs :knobs] [:connection :connected?] [:ui :knobs :error] [:ui :knobs :new-name]])

(defn panel
  "Perform panel listing every knob with its resolved destinations. It and
  each knob card subscribe to their own slice of app-db. `actions` sits in the
  header and `draft` above the knobs (Suggest a knob: knob-candidates, which
  requires this namespace, so the caller passes them in)."
  [& [{:keys [actions draft]}]]
  (let [db (db-slice/subscribe panel-paths)
        knobs (get-in db [:server-projection :view :knobs :knobs])
        connected? (get-in db [:connection :connected?])
        error (get-in db (conj ui-path :error))]
    [:section.knobs-panel.panel {:aria-label "Multi-params"}
     [:div.panel-top [:strong "Multi-params"] actions]
     [:div.knobs-body
      draft
      (for [knob knobs] ^{:key (pr-str (:id knob))} [db-slice/view card-paths knob-card knob connected?])
      [:div.knob-create
       [:input {:type "text" :placeholder "Name an empty multi-param" :aria-label "New multi-param name"
                :value (or (get-in db (conj ui-path :new-name)) "")
                :on-change #(rf/dispatch [::edit [:new-name] (input-value %)])
                :on-key-down #(when (= "Enter" (.-key %)) (rf/dispatch [::create]))}]
       [:button.button {:data-icon "plus" :type "button" :disabled (not connected?) :on-click #(rf/dispatch [::create])} "Create empty"]]
      (when error [:p.knob-error {:role "alert"} error])]]))

(ns tolglow.surface.push-spread
  "Param spread mode (#1433): launch a cue and set it up from the pads at
  once, in Live's spirit of laying a clip's settings out under the fingers.

  Spread mode is one button: a tap turns it on or off, and holding it
  longer than hold-ms keeps it on only while held. While it is on, a cue
  pad launches as usual, and the launch's receipt opens the spread overlay
  on that new launch; the pad that launched it keeps its release (held
  cues still end on release). In the overlay, Push rows counting from the
  bottom:

  - rows 7 to 3 and row 0: one parameter each, in the effect's parameter
    order, six to a page (the page buttons move through them). Pad x sets
    a number to x/7 of its bounds, an enum or boolean to bin x, a colour
    to hue x/8. Each press is one :param/set, so undo takes it back.
  - row 2: how long the launch runs from now, 1 2 4 6 8 12 16 32 bars
    (beats while Shift is held), through :instance/set-duration. The lit
    pad pressed again clears it, and the launch runs on.
  - row 1 is kept for the cue's step pattern (#1433 slice 2).

  The overlay closes when spread mode ends, the launch stops running, or
  another overlay or mode takes the pads; the cue keeps running as set."
  (:require [afterglow.control.parameter-edit :as parameter-edit]
            [afterglow.control.params :as params]
            [clojure.string :as str]
            [tolglow.surface.mixer :as mixer]
            [tolglow.surface.pad-takeover :as takeover]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :spread-mode: :button turns spread mode on, :page-buttons
  [previous next] page the parameter rows while the overlay is open."
  #{:button :page-buttons})

(def hold-ms
  "Held at least this long, the button is momentary: spread mode ends on release."
  300)

(def param-rows
  "Pad rows (bottom origin) that hold parameters, top first."
  [7 6 5 4 3 0])

(def duration-row 2)

(def step-row
  "Kept free for the step pattern (#1433 slice 2)."
  1)

(def duration-ladder
  "Run lengths on the duration row, left to right, in bars (beats with Shift)."
  [1 2 4 6 8 12 16 32])

(def initial-state {:on? false :down-at nil :was-on? false :instance-id nil :page 0 :pending #{}
                    :takeover takeover/initial :sent {} :shown nil})

(defn open? [state] (some? (get-in state [::spread :instance-id])))

(defn on? [state] (boolean (get-in state [::spread :on?])))

(defn- bounded? [{:keys [bounds]}]
  (and (vector? bounds) (= 2 (count bounds)) (every? params/finite-number? bounds) (< (first bounds) (second bounds))))

(defn spreadable?
  "Can pads spread this parameter schema? Bounded numbers, booleans, enums
  and colours."
  [{:keys [type] :as schema}]
  (case type
    (:number :integer) (bounded? schema)
    (:boolean :color) true
    :enum (boolean (seq (or (:values schema) (:options schema))))
    false))

(defn spread-params
  "The definition's spreadable parameters in its parameter order."
  [definition]
  (filterv #(spreadable? (get-in definition [:params %])) (parameter-edit/ordered-parameters definition)))

(defn page-count [params] (max 1 (long (Math/ceil (/ (count params) (double (count param-rows)))))))

(defn- hue-rgb
  "Fully saturated hue h (0-1) as linear RGB."
  [h]
  (let [h6 (* 6.0 (- h (Math/floor h)))
        c (fn [n] (let [k (mod (+ n h6) 6.0)] (- 1.0 (max 0.0 (min k (- 4.0 k) 1.0)))))]
    [(c 5.0) (c 3.0) (c 1.0)]))

(defn- rgb-hue [[r g b]]
  (let [mx (max r g b) mn (min r g b) d (- mx mn)]
    (if (zero? d) 0.0
        (let [h (cond (== mx r) (mod (/ (- g b) d) 6.0)
                      (== mx g) (+ 2.0 (/ (- b r) d))
                      :else (+ 4.0 (/ (- r g) d)))]
          (/ h 6.0)))))

(defn- choices [schema] (vec (or (:values schema) (:options schema))))

(defn pad-value
  "The value pad x (0-7) gives a spreadable schema."
  [{:keys [type bounds] :as schema} x]
  (case type
    :number (let [[lo hi] bounds] (+ (double lo) (* (/ x 7.0) (- (double hi) lo))))
    :integer (let [[lo hi] bounds] (long (Math/round (+ (double lo) (* (/ x 7.0) (- (double hi) lo))))))
    :boolean (>= x 4)
    :enum (let [vs (choices schema)] (nth vs (min (dec (count vs)) (quot (* x (count vs)) 8))))
    :color (let [[lo hi] (params/color-bounds schema)]
             (mapv #(max lo (min hi %)) (hue-rgb (/ x 8.0))))))

(defn value-pad
  "The pad (0-7) nearest a value, or nil when it has none."
  [{:keys [type bounds] :as schema} value]
  (case type
    (:number :integer) (when (params/finite-number? value)
                         (let [[lo hi] bounds]
                           (max 0 (min 7 (Math/round (* 7.0 (/ (- (double value) lo) (- (double hi) lo))))))))
    :boolean (when (boolean? value) (if value 4 0))
    :enum (let [vs (choices schema) i (first (keep-indexed #(when (= %2 value) %1) vs))]
            (when i (long (Math/ceil (/ (* 8.0 i) (count vs))))))
    :color (when (and (vector? value) (= 3 (count value)) (every? params/finite-number? value)
                      (not (apply == value)))
             (mod (Math/round (* 8.0 (rgb-hue value))) 8))
    nil))

(defn- same-bin? [schema x lit]
  (case (:type schema)
    :boolean (= (>= x 4) (>= lit 4))
    :enum (= (pad-value schema x) (pad-value schema lit))
    (= x lit)))

(defn- dim [rgb f] (mapv #(* f %) rgb))

(defn param-intent
  "The pad x intent for one parameter row: the value's pad bright, the bar
  up to it (numbers) or its bin (enums, booleans) in the cue colour, dim
  otherwise; colour rows show each pad's own hue."
  [schema value x color]
  (let [lit (value-pad schema value)]
    (cond
      (= :color (:type schema)) {:color (if (= x lit) [1 1 1] (dim (pad-value schema x) 0.5))}
      (nil? lit) {:color (dim color 0.15)}
      (same-bin? schema x lit) {:color [1 1 1]}
      (and (#{:number :integer} (:type schema)) (< x lit)) {:color color}
      :else {:color (dim color 0.15)})))

(defn duration-for
  "The duration pad x sets, in beats while Shift is held, else bars."
  [x beats?]
  {(if beats? :beats :bars) (nth duration-ladder x)})

(def ^:private duration-color [1 0.6 0])

(defn duration-intent [instance x beats?]
  {:color (if (= (:duration instance) (duration-for x beats?)) [1 1 1] (dim duration-color 0.3))})

(defn- param-at
  "The parameter on row y of page, or nil."
  [params page y]
  (when-let [i (first (keep-indexed #(when (= %2 y) %1) param-rows))]
    (get params (+ i (* page (count param-rows))))))

(defn- running [model instance-id]
  (let [instance (get-in model [:instances instance-id])]
    (when (= :running (:phase instance)) instance)))

(defn- label [schema param] (or (:name schema) (if (keyword? param) (name param) (str param))))

(defn- value-text [schema value]
  (cond
    (= :color (:type schema)) "Colour"
    (number? value) (let [d (double value)] (if (== d (Math/rint d)) (str (long d)) (format "%.2f" d)))
    (keyword? value) (name value)
    :else (str value)))

(defn- duration-text [{:keys [duration duration-ms]}]
  (if-let [[unit n] (first duration)]
    (if (= :ms unit)
      (str n " ms")
      (str n " " (str/replace (name unit) #"s$" "") (when (not= 1 n) "s")))
    (if duration-ms (str (/ (Math/round (/ (double duration-ms) 100.0)) 10.0) " s") "Runs until ended")))

(defn display-overlay
  "The display's :pad-overlay while the spread overlay is open: the cue,
  each parameter row's name and value top first, and the run length."
  [model instance page beats?]
  (let [definition (:definition instance)
        ps (spread-params definition)
        cue (get-in model [:registry :cues (:cue-id instance)])
        pages (page-count ps)]
    {:layout :param-spread :title (or (:name cue) (some-> (:cue-id instance) name) "Cue")
     :color (mixer/cue-color model (:cue-id instance))
     :page (inc page) :pages pages
     :rows (vec (for [y param-rows :let [param (param-at ps page y)] :when param
                      :let [schema (get-in definition [:params param])]]
                  (let [value (get-in instance [:params param])]
                    (cond-> {:row y :name (label schema param) :value (value-text schema value)
                             :bar? (contains? #{:number :integer} (:type schema))}
                      (some? (value-pad schema value)) (assoc :pad (value-pad schema value))
                      (= :color (:type schema)) (assoc :color value)))))
     :duration (duration-text instance)
     :duration-pad (first (keep #(when (= (:duration instance) (duration-for % beats?)) %) (range (count duration-ladder))))
     :unit (if beats? "beats" "bars")}))

(defn- close [state]
  (update state ::spread assoc :instance-id nil :page 0))

(defn- spread-input [{:keys [button page-buttons shift?]} underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        spread (::spread state)
        open? (some? (:instance-id spread))
        [route takeover] (takeover/route (:takeover spread) open? event)
        below (fn [spread]
                (let [result (or (underlying state event model envelope) {:state state})]
                  (cond-> result (contains? result :state) (assoc-in [:state ::spread] spread))))
        page-i (when (and open? (= :button type)) (first (keep-indexed #(when (= %2 control-id) %1) page-buttons)))
        now (:time-ms envelope 0)]
    (cond
      (and (= :button type) (= button control-id))
      {:state (if pressed?
                (update state ::spread assoc :on? true :was-on? (:on? spread) :down-at now)
                (let [held? (>= (- now (or (:down-at spread) now)) hold-ms)]
                  (if (or held? (:was-on? spread))
                    (-> state (update ::spread assoc :on? false :down-at nil :pending #{}) close)
                    (update state ::spread assoc :down-at nil))))
       :commands []}

      page-i
      {:state (cond-> state
                pressed? (update-in [::spread :page]
                                    #(let [pages (page-count (spread-params (:definition (running model (:instance-id spread)))))]
                                       (max 0 (min (dec pages) (+ (or % 0) (if (zero? page-i) -1 1)))))))
       :commands []}

      (= :below route) (below (assoc spread :takeover takeover))

      (= :swallow route) {:state (assoc-in state [::spread :takeover] takeover) :commands []}

      (= :mine route)
      (let [state (assoc-in state [::spread :takeover] takeover)
            instance (running model (:instance-id spread))
            [x y] control-id
            press? (and (= :pad type) pressed? instance)
            ps (when press? (spread-params (:definition instance)))
            param (when press? (param-at ps (:page spread 0) y))
            beats? (boolean (and shift? (shift? state)))]
        {:state state
         :commands (push/fence model
                               (cond
                                 param [{:op :param/set :instance-id (:id instance) :param param
                                         :value (pad-value (get-in instance [:definition :params param]) x)}]
                                 (and press? (= duration-row y))
                                 (let [duration (duration-for x beats?)]
                                   [{:op :instance/set-duration :instance-id (:id instance)
                                     :duration (when-not (= duration (:duration instance)) duration)}])
                                 :else []))})

      :else (below spread))))

(defn- open-on [spread id]
  (-> spread (assoc :instance-id id :page 0)
      (update :takeover (comp takeover/opened (partial merge takeover/initial)))))

(defn- resolve-pending
  "A launch waiting for its grid boundary opens the overlay once it fires;
  a cancelled or refused one is dropped."
  [spread model launch-receipt]
  (reduce (fn [spread id]
            (let [{:keys [status instance-id]} (when launch-receipt (launch-receipt model id))]
              (cond
                (= :pending status) spread
                (and instance-id (#{:fired :accepted} status) (:on? spread))
                (-> spread (update :pending disj id) (open-on instance-id))
                :else (update spread :pending disj id))))
          spread (sort-by str (:pending spread))))

(defn- spread-feedback [{:keys [layout leds button page-buttons pad-message button-message pad-caches shared-buttons
                                inner-live? shift? launch-receipt]}
                        underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        spread (resolve-pending (::spread state) model launch-receipt)
        instance (when (:instance-id spread) (running model (:instance-id spread)))
        ;; The launch ended, or another overlay or mode took the pads.
        spread (if (and (:instance-id spread) (or (nil? instance) (and inner-live? (not (inner-live? current)))))
                 (assoc spread :instance-id nil :page 0)
                 spread)
        open? (some? (:instance-id spread))
        instance (when open? instance)
        ps (when open? (spread-params (:definition instance)))
        pages (page-count ps)
        page (min (:page spread 0) (dec pages))
        beats? (boolean (and shift? (shift? current)))
        color (when open? (mixer/cue-color model (:cue-id instance)))
        intent (fn [[x y]]
                 (when open?
                   (cond
                     (= duration-row y) (duration-intent instance x beats?)
                     :else (when-let [param (param-at ps page y)]
                             (param-intent (get-in instance [:definition :params param])
                                           (get-in instance [:params param]) x color)))))
        ;; Closed, shared buttons go back to their owners: off once, then forgotten.
        released (when-not open?
                   (keep (fn [[[kind id] message]]
                           (when (and (= :button kind) (contains? shared-buttons id) (not= (:button-off leds) (peek message)))
                             [(first message) (second message) (:button-off leds)]))
                         (sort-by (comp pr-str key) (:sent spread {}))))
        sent (cond->> (:sent spread {})
               (and (not open?) (seq shared-buttons))
               (into {} (remove (fn [[[kind id]]] (and (= :button kind) (contains? shared-buttons id))))))
        [previous next] page-buttons
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (intent xy))]))
                             (:pads layout))
                       (for [[id lit? own?] [[button (:on? spread) true]
                                             [previous (and open? (pos? page)) open?]
                                             [next (and open? (< page (dec pages))) open?]]
                             :when (and id (or own? (not (contains? shared-buttons id))))]
                         [[:button id] (button-message leds (get-in layout [:buttons id]) (boolean lit?))])))
        messages (mapv val (filter (fn [[k m]] (not= m (get sent k))) (sort-by (comp pr-str key) desired)))
        pad-notes (set (map :note (vals (:pads layout))))
        pad-led? (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (contains? pad-notes note)))
        address (fn [id] (when-let [{:keys [channel controller]} (get-in layout [:buttons id])]
                           [(bit-or 0xb0 channel) controller]))
        shared-addresses (into #{} (keep address) shared-buttons)
        own-address (address button)
        shared-led? (fn [[status controller]] (contains? shared-addresses [status controller]))
        closing? (and (not open?) (some #(= :pad (first %)) (keys sent)))
        current (cond-> current
                  closing? (#(reduce (fn [state k] (if (vector? k) (assoc-in state k {}) (assoc state k {}))) % pad-caches)))
        kept (if closing? (into {} (remove (comp #{:pad} first key)) (merge sent desired)) (merge sent desired))
        view (or (:display base) (get-in current [:controls :last-display]) (:last-display current))
        shown (:shown spread)
        decorated (when (and open? view) (assoc view :pad-overlay (display-overlay model instance page beats?)))
        display (cond decorated (when (or (:display base) (not= decorated shown)) decorated)
                      shown view)]
    (cond-> (-> base
                ;; The spread button is always this layer's to light.
                (update :midi #(into [] (remove (fn [[status controller]] (= own-address [status controller]))) %))
                (cond-> open? (update :midi #(into [] (remove (some-fn pad-led? shared-led?)) %)))
                (assoc :state (assoc current ::spread (assoc spread :page page :sent kept :shown decorated)))
                ;; Released offs go first: a layer below lighting them this frame comes after.
                (update :midi #(into (vec released) (concat % messages))))
      display (assoc :display display))))

(defn- spread-ack [ack state command receipt]
  (let [result (if ack (ack state command receipt) {:state state :commands []})
        current (:state result state)
        id (:instance-id receipt)]
    (cond
      (not (and (= :cue/launch (:op command)) (on? current))) result
      ;; Accepted now, or fired at once on a grid boundary.
      (and id (#{:accepted :fired} (:status receipt))) (assoc result :state (update current ::spread open-on id))
      ;; Waiting for its grid boundary: feedback opens it when it fires.
      (and (= :pending (:status receipt)) (some? (or (:command-id receipt) (:command-id command))))
      (assoc result :state (update-in current [::spread :pending] (fnil conj #{}) (or (:command-id receipt) (:command-id command))))
      :else result)))

(defn- spread-stop [{:keys [leds]} state result disconnected?]
  (let [lit (keep (fn [[k message]]
                    (when-not (or (= 0x80 (first message)) (= (:button-off leds) (peek message)))
                      (case (first k)
                        :pad [0x80 (second message) 0]
                        :button [(first message) (second message) (:button-off leds)])))
                  (sort-by (comp pr-str key) (get-in state [::spread :sent])))]
    (cond-> (update result :state assoc ::spread initial-state)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn with-spread-mode
  "Wrap a Push profile with spread mode. options: the :spread-mode keys
  (option-keys) and :layout, :leds, :pad-message and :button-message from
  the device namespace, :pad-caches (LED caches below to clear on closing),
  :shared-buttons (buttons other parts light while the overlay is closed),
  :inner-live? (state -> true while no other overlay is open), :shift?
  (state -> Shift held) and :launch-receipt (model command-id -> the
  receipt of a launch waiting for its grid boundary)."
  [profile options]
  (let [{:keys [input feedback stop reset-model stale-input ack] base-state :initial-state} profile]
    (assoc profile
           :initial-state (assoc (or base-state {}) ::spread initial-state)
           :input (partial spread-input options input)
           :feedback (partial spread-feedback options feedback)
           :ack (partial spread-ack ack)
           :stop (push/guarded-stop stop (partial spread-stop options) #(assoc % ::spread initial-state))
           ;; A new show closes the overlay; the mode, LED cache and held pads' owners stay.
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state)
                                 ::spread (merge initial-state (select-keys (::spread state) [:on? :down-at :was-on? :sent :takeover :shown]))))
           :stale-input (fn [state event envelope]
                          (let [state (if (= :pad (:type event)) (update-in state [::spread :takeover] takeover/stale event) state)]
                            (if stale-input (stale-input state event envelope) state))))))

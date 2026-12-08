(ns tolglow.surface.push-auto-page
  "The Push auto page (#1437): a temporary page of every cue that matches a
  filter, laid out automatically, beside the show's hand-made pages.

  A button toggles it. While it is open the filter buttons pick which cues
  (all, one-shots, toggles, held, active, recent), the two type buttons step
  back and forth through one category at a time (every type, colour,
  intensity, movement ...), and the page buttons page by 64. Matching cues
  fill the pads row by row from the top left, sorted by type and then name
  (recent keeps recency order).

  The overlay launches nothing itself: a pad goes down to the Afterglow
  profile's own pad handling with a virtual page (page-id) as its page and
  origin [0 0], so holding, toggling and one-shots behave exactly as on the
  cue's home page, and the Push's own page and origin come back unchanged.
  The pad colours come from push-3-live-pads, which paints view."
  (:require [afterglow.control.categories :as categories]
            [afterglow.control.pages :as pages]
            [afterglow.control.views :as views]
            [clojure.string :as str]
            [tolglow.surface.mixer :as mixer]
            [tolglow.surface.push :as push]))

(def page-id
  "The virtual page the open overlay hands Afterglow."
  ["tolglow.surface/auto-page"])

(def filters
  "The filter buttons' filters, left to right."
  [:all :one-shots :toggles :held :active :recent])

(def types
  "The categories the type buttons step through; nil shows every type."
  [nil :color :intensity :movement :beam-shape :strobe :atmosphere :modulation])

(def filter-labels
  {:all "All" :one-shots "One-shots" :toggles "Toggles" :held "Held" :active "Active" :recent "Recent"})

(def type-labels
  {nil "Every type" :color "Colour" :intensity "Intensity" :movement "Movement" :beam-shape "Beam shape"
   :strobe "Strobe" :atmosphere "Atmosphere" :modulation "Modulation"})

(def option-keys
  "The keys of :auto-page: :button toggles it, :filter-buttons (up to 6)
  choose the filter, :type-buttons [previous next] step the type and
  :page-buttons [previous next] page."
  #{:button :filter-buttons :type-buttons :page-buttons})

(def initial-state {:open? false :filter :all :type nil :page 0 :sent {}})

(def ^:private side 8)

(def ^:private page-size (* side side))

(defn launch-mode
  "The cue's own launch mode, which the kind filters go by (a session's
  :launch-mode or held-launch rule can still change how a pad launches it)."
  [cue]
  (or (:launch-mode cue) (when (:held cue) :held) :persistent))

(defn cue-categories
  "The categories a cue's effect controls, and the cue's own."
  [model cue]
  (let [effect (get-in model [:registry :effects (:effect-id cue)])]
    (into (set (:categories cue)) (when effect (categories/definition-categories effect)))))

(defn- type-rank [model cue]
  (let [own (cue-categories model cue)]
    (or (first (keep-indexed (fn [i t] (when (and t (contains? own t)) i)) types)) (count types))))

(defn- title [cue] (str/lower-case (str (or (:name cue) (:id cue)))))

(defn- compute-matching [model {:keys [filter type]}]
  (let [cues (get-in model [:registry :cues])
        running (into #{} (map :cue-id) (views/active-instances model))
        ordered (if (= :recent filter)
                  (keep #(get cues %) (pages/recent-page-source model))
                  ;; Each key once per cue, not once per comparison.
                  (->> (vals cues)
                       (map (fn [cue] [[(type-rank model cue) (title cue) (str (:id cue))] cue]))
                       (sort-by first) (map second)))
        kind? (fn [cue]
                (case filter
                  (:all :recent) true
                  :one-shots (contains? #{:timed :one-shot} (launch-mode cue))
                  :toggles (= :persistent (launch-mode cue))
                  :held (= :held (launch-mode cue))
                  :active (contains? running (:id cue))))]
    (filterv #(and (kind? %) (or (nil? type) (contains? (cue-categories model %) type))) ordered)))

(def ^:private last-matching (atom nil))

(defn matching
  "The cues the filter and type select, in layout order. The last answer is
  kept while the registry, running launches and recent cues are the same
  values, since every refresh asks twice."
  [model selection]
  (let [k [(get-in model [:registry :cues]) (:instances model) (pages/recent-page-source model)
           (select-keys selection [:filter :type])]
        [cached-k cached] @last-matching]
    (if (and cached-k (every? true? (map identical? (pop cached-k) (pop k))) (= (peek cached-k) (peek k)))
      cached
      (let [result (compute-matching model selection)]
        (reset! last-matching [k result])
        result))))

(defn page-count [n] (max 1 (long (Math/ceil (/ n (double page-size))))))

(defn cells
  "{[x y] cue-id} for page of the matching cues: top left first, Push rows
  counting from the bottom."
  [cues page]
  (into {} (map-indexed (fn [i cue] [[(mod i side) (- (dec side) (quot i side))] (:id cue)]))
        (take page-size (drop (* page-size page) cues))))

(defn view
  "[controls model] for pads to read: unchanged while the overlay is
  closed, else the virtual page at origin [0 0] in a model that has it."
  [state model]
  (let [auto (::auto state)]
    (if-not (:open? auto)
      [state model]
      (let [cues (matching model auto)
            page (min (:page auto 0) (dec (page-count (count cues))))]
        [(if (contains? state :controls)
           (update state :controls assoc :page-id page-id :origin [0 0])
           (assoc state :page-id page-id :origin [0 0]))
         (assoc-in model [:pages page-id] {:id page-id :name "Auto" :rows side :columns side
                                           :cells (cells cues page)})]))))

(def ^:private filter-nouns
  {:all "cues" :one-shots "one-shot cues" :toggles "toggle cues" :held "held cues"
   :active "running cues" :recent "recent cues"})

(defn- empty-message [filter type]
  (str "No " (filter-nouns filter "cues") (when type (str " control " (str/lower-case (type-labels type)))) "."))

(defn- cue-name [cue]
  (or (not-empty (:name cue))
      (let [id (:id cue)] (if (keyword? id) (subs (str id) 1) (str id)))))

(defn display-overlay
  "The display's :pad-overlay while open: the filter and type the upper
  buttons choose (labels over the buttons that exist), the page, and the
  visible cues' names, colours and whether they run, top left first, as
  on the pads."
  [model auto filter-count]
  (let [cues (matching model auto)
        pages (page-count (count cues))
        page (min (:page auto 0) (dec pages))
        running (into #{} (map :cue-id) (views/active-instances model))]
    {:layout :auto-page :title (filter-labels (:filter auto)) :type (type-labels (:type auto))
     :page (inc page) :pages pages :count (count cues)
     :filters (mapv (fn [f] {:label (filter-labels f) :current? (= f (:filter auto))}) (take filter-count filters))
     :empty (when (empty? cues) (empty-message (:filter auto) (:type auto)))
     :cells (mapv (fn [cue] {:name (cue-name cue) :color (mixer/cue-color model (:id cue))
                             :running? (contains? running (:id cue))})
                  (take page-size (drop (* page-size page) cues)))}))

(defn- index-of [ids id] (first (keep-indexed #(when (= %2 id) %1) ids)))

(defn- auto-input [{:keys [button filter-buttons type-buttons page-buttons inner-live?]} underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        auto (::auto state)
        open? (:open? auto)
        button? (= :button type)
        filter-i (when (and open? button?) (index-of filter-buttons control-id))
        type-i (when (and open? button?) (index-of type-buttons control-id))
        page-i (when (and open? button?) (index-of page-buttons control-id))
        ;; Another overlay opening below closes this one, as Live's modes switch.
        settle (fn [result]
                 (let [s (:state result)]
                   (cond-> result
                     (and s (get-in s [::auto :open?]) inner-live? (not (inner-live? s)))
                     (assoc-in [:state ::auto :open?] false))))
        below (fn [state model] (settle (or (underlying state event model envelope) {:state state})))]
    (cond
      ;; Sets opens it only from Live mode; over another mode it does nothing.
      (and button? (= button control-id))
      {:state (cond-> state
                (and pressed? (or open? (nil? inner-live?) (inner-live? state))) (update ::auto assoc :open? (not open?) :page 0))
       :commands []}

      filter-i
      {:state (cond-> state pressed? (update ::auto assoc :filter (nth filters filter-i) :page 0)) :commands []}

      type-i
      {:state (cond-> state
                pressed? (update ::auto #(let [i (or (index-of types (:type %)) 0)]
                                           (assoc % :page 0 :type (nth types (mod (+ i (if (zero? type-i) -1 1)) (count types)))))))
       :commands []}

      page-i
      {:state (cond-> state
                pressed? (update-in [::auto :page]
                                    #(let [pages (page-count (count (matching model auto)))]
                                       (max 0 (min (dec pages) (+ (or % 0) (if (zero? page-i) -1 1)))))))
       :commands []}

      ;; Pads go to Afterglow on the virtual page; its own page comes back.
      (and open? (#{:pad :poly-pressure} type))
      (let [[controls virtual] (view state model)
            result (below controls virtual)]
        (cond-> result
          (:state result) (update :state merge (select-keys state [:page-id :origin]))))

      :else (below state model))))

(defn- auto-feedback [{:keys [layout leds button filter-buttons type-buttons page-buttons button-message shared-buttons]}
                      underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        auto (::auto current)
        open? (:open? auto)
        pages (when open? (page-count (count (matching model auto))))
        page (when open? (min (:page auto 0) (dec pages)))
        ;; Closed, shared buttons go back to their owners: off once, then forgotten.
        released (when-not open?
                   (keep (fn [[[_ id] message]] (when (and (contains? shared-buttons id) (not= (:button-off leds) (peek message)))
                                                  [(first message) (second message) (:button-off leds)]))
                         (sort-by (comp pr-str key) (:sent auto {}))))
        sent (cond->> (:sent auto {})
               (not open?) (into {} (remove (fn [[[_ id]]] (contains? shared-buttons id)))))
        lit (fn [id on?] [[:button id] (button-message leds (get-in layout [:buttons id]) on?)])
        own (fn [id] (or open? (not (contains? shared-buttons id))))
        desired (into {}
                      (concat
                       (when button [(lit button (boolean open?))])
                       (for [[i id] (map-indexed vector filter-buttons) :when (own id)]
                         (lit id (boolean (and open? (= (nth filters i) (:filter auto))))))
                       ;; Lit while a type narrows the page.
                       (for [id type-buttons :when (own id)]
                         (lit id (boolean (and open? (:type auto)))))
                       (for [[i id] (map-indexed vector page-buttons) :when (own id)]
                         (lit id (boolean (and open? (if (zero? i) (pos? page) (< page (dec pages)))))))))
        messages (mapv val (filter (fn [[k m]] (not= m (get sent k))) (sort-by (comp pr-str key) desired)))
        ;; The display shows the page over whatever view the device last drew.
        view (or (:display base) (get-in current [:controls :last-display]) (:last-display current))
        drawn (:drawn auto)
        decorated (when (and open? view)
                    (assoc view :pad-overlay (cond-> (display-overlay model auto (count filter-buttons))
                                               (seq type-buttons) (assoc :type-buttons? true))))
        display (cond decorated (when (or (:display base) (not= decorated drawn)) decorated)
                      drawn view)
        shared-addresses (into #{} (keep #(when-let [{:keys [channel controller]} (get-in layout [:buttons %])]
                                             [(bit-or 0xb0 channel) controller]))
                               shared-buttons)]
    (-> base
        ;; While open the overlay lights the buttons it shares.
        (cond-> open? (update :midi #(into [] (remove (fn [[status controller]] (contains? shared-addresses [status controller]))) %)))
        (assoc :state (update current ::auto assoc :sent (merge sent desired) :drawn decorated))
        ;; Released offs go first: a mode opening this frame lights its own buttons after them.
        (update :midi #(into (vec released) (concat % messages)))
        (cond-> display (assoc :display display)))))

(defn- auto-stop [{:keys [leds]} state result disconnected?]
  (let [lit (keep (fn [[_ message]] (when-not (= (:button-off leds) (peek message))
                                      [(first message) (second message) (:button-off leds)]))
                  (sort-by (comp pr-str key) (get-in state [::auto :sent])))]
    (cond-> (update result :state assoc ::auto tolglow.surface.push-auto-page/initial-state)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn open? [state] (boolean (get-in state [::auto :open?])))

(defn with-auto-page
  "Wrap a Push profile with the auto page. options: the :auto-page keys
  (option-keys) and :layout, :leds and :button-message from the device
  namespace, :shared-buttons (its buttons other parts use while it is
  closed) and :inner-live? (state -> true while no other overlay is open)."
  [profile options]
  (let [{:keys [input feedback stop reset-model] base-state :initial-state} profile
        fresh tolglow.surface.push-auto-page/initial-state]
    (assoc profile
           :initial-state (assoc (or base-state {}) ::auto fresh)
           :input (partial auto-input options input)
           :feedback (partial auto-feedback options feedback)
           :stop (push/guarded-stop stop (partial auto-stop options) #(assoc % ::auto fresh))
           ;; A new show keeps the filter, from page one.
           :reset-model (fn [state]
                          (update (if reset-model (reset-model state) state) ::auto
                                  #(assoc (merge fresh (select-keys % [:open? :filter :type :sent])) :page 0))))))

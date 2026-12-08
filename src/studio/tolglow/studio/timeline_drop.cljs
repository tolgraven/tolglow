(ns tolglow.studio.timeline-drop
  "Drag a cue pad onto the musical timeline to schedule it there, and drag a
  scheduled event along the timeline to move it or off it to cancel it.

  The show's scheduler owns every rule that matters (#645): a drop posts one
  `schedule/post` with an absolute `:at {:beat ..}`, a move posts
  `schedule/move`, and the owner refuses a position that has passed. Studio
  refuses drops behind now itself, so the operator sees why before letting go.

  One drag runs at a time. Its state lives here, outside app-db: it changes on
  every pointer move and only the drag ghost and the drop marker read it. The
  timeline panel registers its lanes as the drop zone with a resolver that
  maps a pointer to a snapped beat at the current playhead."
  (:require ["react-dom" :as react-dom]
            [re-frame.core :as rf]
            [re-frame.db :as rf-db]
            [reagent.core :as r]
            [tolglow.studio.events :as events]
            [tolglow.studio.timeline-model :as model]
            [tolglow.studio.actions :as actions]))

;; Pure geometry ------------------------------------------------------------------

(def drag-threshold
  "Pointer travel in CSS pixels before a press becomes a drag. Matches the
  cue pad's own moved test, so a drag never also launches the cue."
  12)

(def ^:private min-snap-px
  "Narrowest snap step worth offering, in CSS pixels."
  14)

(def ^:private lead-ms
  "A drop must land at least this far ahead of now. It covers the displayed
  playhead's lag behind the owner (up to a frame period plus network time)
  and the command's trip back, since the owner refuses a position that has
  already passed."
  350)

(def ^:private cancel-margin-px
  "How far outside the lanes a dragged event goes before release cancels it."
  32)

(defn snap-unit
  "Beats per snap step at `ppb` pixels per beat: a beat when beats are wide
  enough to aim at, else a bar, else a phrase."
  [ppb {:keys [beats-per-bar bars-per-phrase] :or {beats-per-bar 4 bars-per-phrase 4}}]
  (cond (>= ppb min-snap-px) 1
        (>= (* ppb beats-per-bar) min-snap-px) beats-per-bar
        :else (* beats-per-bar bars-per-phrase)))

(defn lead-beats [bpm]
  (max 0.05 (if (and (number? bpm) (pos? bpm)) (/ (* lead-ms bpm) 60000) 0)))

(defn position
  "Zero-based transport coordinates of a beat, as the timeline shows them."
  [{:keys [beats-per-bar bars-per-phrase] :or {beats-per-bar 4 bars-per-phrase 4}} beat]
  (let [bar (js/Math.floor (/ beat beats-per-bar))]
    {:bar bar :beat (- beat (* bar beats-per-bar)) :phrase (js/Math.floor (/ bar bars-per-phrase))}))

(defn- amount-text [n unit]
  (let [n (/ (js/Math.round (* 10 n)) 10)]
    (str n " " unit (when (not= 1 n) "s"))))

(defn distance-text
  "How far ahead of now a beat is, in bars once it is a bar or more away."
  [beats {:keys [beats-per-bar] :or {beats-per-bar 4}}]
  (if (>= beats beats-per-bar)
    (str "in " (amount-text (/ beats beats-per-bar) "bar"))
    (str "in " (amount-text beats "beat"))))

(defn target
  "Where a pointer `offset` CSS pixels from the lane's left edge would drop,
  given the timeline `scale` ({:ppb :centre}), the `playhead` beat, meter and
  tempo. A pointer ahead of now snaps to the nearest step but never to one
  inside the lead time; a pointer behind now is :past and drops nothing."
  [{:keys [ppb centre]} playhead meter bpm offset]
  (when (and (number? ppb) (pos? ppb) (number? centre) (number? playhead) (number? offset))
    (let [raw (+ playhead (/ (- offset centre) ppb))
          unit (snap-unit ppb meter)
          earliest (* unit (js/Math.ceil (/ (+ playhead (lead-beats bpm)) unit)))
          past? (< raw playhead)
          beat (if past? raw (max earliest (* unit (js/Math.round (/ raw unit)))))]
      {:beat beat :unit unit :state (if past? :past :future)
       :position (position meter beat)
       :label (if past?
                "Past: drop ahead of now"
                (str (model/position-text (position meter beat)) " · " (distance-text (- beat playhead) meter)))})))

(defn still-future?
  "Whether a target is still ahead of the playhead by the lead time when the
  pointer is released, which can be a while after it was computed."
  [{:keys [state beat]} playhead bpm]
  (and (= :future state) (number? beat) (number? playhead) (>= beat (+ playhead (lead-beats bpm)))))

(defn outside?
  "Whether a client point is more than the cancel margin outside a rect."
  [{:keys [left top right bottom]} x y]
  (or (< x (- left cancel-margin-px)) (> x (+ right cancel-margin-px))
      (< y (- top cancel-margin-px)) (> y (+ bottom cancel-margin-px))))

(defn within? [{:keys [left top right bottom]} x y]
  (and (<= left x right) (<= top y bottom)))

;; Commands -------------------------------------------------------------------------

(defn cue-launch
  "Scheduler launch options for a dropped cue: a one-shot of its own length
  when it has one, else it runs until stopped, like a toggled pad."
  [cue bpm]
  (let [launch (actions/counted-launch cue bpm)]
    (if (:duration launch) launch {:mode "persistent"})))

(defn cue-beats
  "The dropped cue's length in beats, for the marker's width, or nil."
  [cue meter bpm]
  (let [{:keys [duration]} (cue-launch cue bpm)]
    (actions/duration-beats duration meter)))

(def ^:private label-limit
  "The scheduler refuses an event label longer than this."
  128)

(defn schedule-cue-event [{:keys [cue-id label launch beat]}]
  (cond-> {:op :cue/launch :cue-id cue-id :launch launch :at {:beat beat}}
    (seq label) (assoc :label (subs label 0 (min label-limit (count label))))))

(rf/reg-event-fx ::schedule-cue
  (fn [{:keys [db]} [_ {:keys [cue-id] :as drop}]]
    (let [bpm (get-in db [:show :transport :bpm])
          launch (cue-launch (events/cue db cue-id) bpm)]
      {:fx [(events/command db "schedule/post" {:events [(schedule-cue-event (assoc drop :launch launch))]})]})))

(rf/reg-event-fx ::move
  (fn [{:keys [db]} [_ event-id beat]]
    {:fx [(events/command db "schedule/move" {:event-id event-id :at {:beat beat}})]}))

(rf/reg-event-fx ::cancel
  (fn [{:keys [db]} [_ event-id]]
    {:fx [(events/command db "schedule/cancel" {:event-ids [event-id]})]}))

;; Drag state ------------------------------------------------------------------------

(defonce ^{:doc "The drag in progress, or nil. The ghost and marker read it."} drag (r/atom nil))

(defonce ^:private zone
  ;; {:rect (fn [] client rect map) :resolve (fn [client-x] target) :playhead (fn [] [beat bpm])}
  ;; from the mounted timeline panel, or nil.
  (atom nil))

(defn register-zone! [value] (reset! zone value))

(defn unregister-zone! [value] (swap! zone #(if (identical? % value) nil %)))

(defn- rect [] (when-let [f (:rect @zone)] (f)))

(def touch-hold-ms
  "On touch, a finger held this long before it moves drags instead of
  scrolling. A shorter press that moves scrolls the page as before; one held
  still for the long-press time opens the cell's actions."
  250)

(defn hold-elapsed? [{:keys [pointer-type started-ms]} now]
  (or (not= "touch" pointer-type) (>= (- now started-ms) touch-hold-ms)))

(defn- guard-touch
  "A held finger's first move must not start a scroll: the pads allow vertical
  panning, so a touch drag towards the timeline would scroll the page."
  [^js event]
  (let [state @drag]
    (when (and state (.-cancelable event) (= "touch" (:pointer-type state))
               (not (:scroll? state)) (hold-elapsed? state (.now js/performance)))
      (.preventDefault event))))

(defn touch-guard-ref
  "A ref callback for the element touch drags start on (the cue grid). It
  owns one non-passive touchmove listener there, removed with the element,
  so scrolling elsewhere on the page never waits on it."
  []
  (let [node (volatile! nil)]
    (fn [el]
      (when-let [^js old @node]
        (.removeEventListener old "touchmove" guard-touch)
        (vreset! node nil))
      (when el
        (.addEventListener el "touchmove" guard-touch #js {:passive false})
        (vreset! node el)))))

(declare finish! cancel!)

(defonce ^:private release-listeners
  ;; Window listeners for the pointer of the drag in progress. The element
  ;; that started a drag can unmount before release (its event fired, another
  ;; client moved it, an overview folded it), and its own handlers then never
  ;; run; these end the drag regardless. They listen in the bubble phase, after
  ;; the element's own handlers, and are removed when the drag ends.
  (atom nil))

(defn- clear! []
  (reset! drag nil)
  (when-let [[up cancel] (and (exists? js/window) @release-listeners)]
    (.removeEventListener js/window "pointerup" up)
    (.removeEventListener js/window "pointercancel" cancel)
    (reset! release-listeners nil)))

(defn- watch-release! []
  (when (and (exists? js/window) (not @release-listeners))
    (let [up (fn [^js event] (finish! (.-pointerId event)))
          cancel (fn [^js event] (cancel! (.-pointerId event)))]
      (.addEventListener js/window "pointerup" up)
      (.addEventListener js/window "pointercancel" cancel)
      (reset! release-listeners [up cancel]))))

(defn begin!
  "A press that may become a drag. `item` is {:kind :cue :cue-id :label :color
  :duration :duration-ms} for a pad or {:kind :event :event-id :label
  :category :beat} for a scheduled event. `pointer-type` is the pointer
  event's: a touch must be held briefly before it drags."
  ([pointer-id item client-x client-y] (begin! pointer-id item client-x client-y "mouse"))
  ([pointer-id item client-x client-y pointer-type]
   ;; A second finger on another pad leaves a drag in progress alone.
   (when-not (and (:active? @drag) (not= pointer-id (:pointer-id @drag)))
     (let [x-of (:x-of @zone)
           anchor (when (and x-of (number? (:beat item))) (x-of (:beat item)))]
       (reset! drag (cond-> (assoc item :pointer-id pointer-id :pointer-type pointer-type
                                   :started-ms (.now js/performance)
                                   :start-x client-x :start-y client-y :x client-x :y client-y :active? false)
                      ;; An event moves by how far it is dragged, wherever it was grabbed.
                      (number? anchor) (assoc :grab-dx (- client-x anchor))))
       (watch-release!)))))

(defn- resolve-at [{:keys [kind] :as state} x y]
  (let [bounds (rect)
        inside? (and bounds (within? bounds x y))
        hit (when inside? ((:resolve @zone) (- x (:grab-dx state 0))))]
    (cond
      (and (= :event kind) bounds (outside? bounds x y)) {:state :cancel :label "Release to cancel"}
      hit hit
      :else nil)))

(defn- long-pressed?
  "Whether the cue pad's own long press already opened the cell's actions."
  [{:keys [kind pointer-id]}]
  (and (= :cue kind) (true? (get-in @rf-db/app-db [:pointers pointer-id :long?]))))

(defn step
  "The drag after a pointer move to (x, y) at `now`. A press becomes a drag
  once it travels past the threshold. A touch that travels before its hold
  time is a scroll and never becomes a drag."
  [state x y now]
  (let [far? (> (js/Math.hypot (- x (:start-x state)) (- y (:start-y state))) drag-threshold)
        early? (and far? (not (:active? state)) (not (hold-elapsed? state now)))
        state (cond-> state early? (assoc :scroll? true))
        active? (or (:active? state) (and far? (not (:scroll? state))))]
    (assoc state :x x :y y :active? active?)))

(defn move!
  "Track the pointer. Returns true once the press is a drag."
  [pointer-id client-x client-y]
  (let [state @drag]
    (when (and state (= pointer-id (:pointer-id state)))
      (if (long-pressed? state)
        (do (clear!) false)
        (let [next (step state client-x client-y (.now js/performance))
              next (assoc next :target (when (:active? next) (resolve-at next client-x client-y)))]
          (reset! drag next)
          (:active? next))))))

(defn- playhead [] (when-let [f (:playhead @zone)] (f)))

(defn finish!
  "Release: schedule, move or cancel when the drag ended on a valid target.
  Returns true when the press was a drag, so the caller skips its click."
  [pointer-id]
  (let [{:keys [kind active? target] :as state} @drag]
    (when (and state (= pointer-id (:pointer-id state)))
      (clear!)
      (when active?
        (let [[beat bpm] (playhead)]
          (cond
            ;; The timeline closed during the drag: nothing to drop on.
            (not (number? beat)) nil

            (and (= :event kind) (= :cancel (:state target)))
            (rf/dispatch [::cancel (:event-id state)])

            (still-future? target beat bpm)
            (case kind
              :cue (rf/dispatch [::schedule-cue {:cue-id (:cue-id state) :label (:label state) :beat (:beat target)}])
              :event (when (not= (:beat target) (:beat state))
                       (rf/dispatch [::move (:event-id state) (:beat target)])))

            (= :future (:state target))
            (rf/dispatch [:studio/failure "That position passed before the drop. Drop further ahead of now."])

            :else nil))
        true))))

(defn cancel! [pointer-id]
  (when (= pointer-id (:pointer-id @drag)) (clear!)))

;; Views --------------------------------------------------------------------------------

(defn ghost
  "The chip that follows the pointer during a drag."
  []
  (when-let [{:keys [active? x y label color target kind]} @drag]
    (when active?
      [:div.timeline-drag-ghost {:aria-hidden true :data-kind (name kind)
                                 :data-state (some-> (:state target) name)
                                 :style (cond-> {:transform (str "translate3d(" x "px," y "px,0)")}
                                          color (assoc "--cue-color" color))}
       [:span.timeline-drag-ghost__name label]
       [:span.timeline-drag-ghost__where (or (:label target) "Drop on the timeline")]])))

(defn status
  "Live region text for screen readers while a drag is over the timeline."
  []
  (let [{:keys [active? target]} @drag]
    [:span.sr-only {:aria-live "polite"} (when active? (:label target))]))

(defn active?
  "Whether a drag is in progress. Read it through r/track, so a component
  re-renders when a drag starts or ends, not on every pointer move."
  []
  (boolean (:active? @drag)))

(defn dragging?
  "Whether this scheduled event is being dragged. Read it through r/track."
  [event-id]
  (let [{:keys [active? kind] :as state} @drag]
    (boolean (and active? (= :event kind) (= event-id (:event-id state))))))

(defn overlay
  "The ghost, portalled to the body: the timeline panel's layout containment
  would otherwise make it the containing block of a fixed element."
  []
  [:<>
   ;; Only while dragging: there is nothing to show otherwise, and a portal
   ;; needs a real document body.
   (when @(r/track active?)
     (react-dom/createPortal (r/as-element [ghost]) (.-body js/document)))
   [status]])

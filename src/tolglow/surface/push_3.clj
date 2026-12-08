(ns tolglow.surface.push-3
  "Push 3 on the Tolglow surface layer: the device mapping around the
  Afterglow Push 3 User Mode profile. It knows the captured pad and button
  addresses, the pad orientation (Push pad IDs count rows from the bottom;
  viewport rows count from the top) and the LED bytes. Grid behaviour,
  content, commands and the shared selection are device-independent
  (tolglow.surface.cue-grid, tolglow.surface.push).

  It wraps the Afterglow profile instead of replacing it; each part is
  opt-in and every control it does not claim behaves as before.
  - :cue-grid (#545): buttons bound under :cue-grid {:buttons {id action}}
    open Select or Reorder and page the grid; while a mode is open the grid
    owns new pad presses, and each pad's release goes to whoever owned its
    press. There is one selection: the surface's committed :selected
    ([:instance id]) and the launch the Push encoders and display edit are
    kept equal (tolglow.surface.push). :cue-variation-pads? is refused
    alongside :cue-grid: both own the pads.
  - Pad overlay LEDs (#547): with the cue variation pad overlay
    (:cue-variation-pads?), the pads it shows are lit (knob looks by slot
    state, the other layouts by their colours) and turned off when it closes.
  - :capture-button id (#671): a captured, unbound User Mode button that runs
    the host's :capture! once per press, outside the session lock. In MPE
    User Mode the button must be on a fixed channel outside the member channels.
  - :vector-encoders {:encoders [id ...] :buttons [id ...] :linger-ms n
    :leds {...}} (#813): touching an encoder bound ({:param k} in
    :encoder-bindings) to a ring, XY or XY+Z vector spreads its components
    over the captured :encoders, listed left to right, even over encoders
    bound to other parameters (tolglow.surface.vector-encoders). The
    bindings are never changed, so the encoders return to them exactly when
    the takeover closes. Optional :buttons, one captured unbound button per
    encoder, light on their captured channel in the palette entry nearest
    each component's colour (:pad-leds :palette, else default-leds), white
    while touched; no component uses the touched white.
  - :period-buttons {id beats} (#470): while one parameter encoder bound to
    an attached LFO is touched, each captured unbound button sets that LFO's
    period to its exact beats in one press (note-value-beats maps the scene
    buttons' printed note values). They light dim while available and full
    on the current period.

  LEDs: Afterglow sends no Push 3 pad LEDs, so this namespace lights only
  the pads it shows and turns them off afterwards; in Live mode the pads
  show the cues they launch in exact colours (push-3-live-pads, #1439). The default bytes follow
  the Push 2 MIDI interface (note-on velocity is a palette index, the note-on
  channel picks the animation, note-off is black, button CC value is the
  brightness). That is unverified on Push 3 (#545 hardware checklist);
  :cue-grid {:leds {...}} and :pad-leds replace any part of default-leds."
  (:require [afterglow.control.codecs.push-3 :as codec]
            [afterglow.control.devices.encoder-gesture :as encoder-gesture]
            [afterglow.control.devices.push-3 :as push-3]
            [afterglow.control.devices.push-launch :as launch]
            [afterglow.control.views :as views]
            [tolglow.controllers.push-variations :as push-variations]
            [tolglow.studio.actions :as actions]
            [tolglow.surface.action-bindings :as action-bindings]
            [tolglow.surface.preference-confirm :as preference-confirm]
            [tolglow.surface.push-3-animations :as animations]
            [tolglow.surface.cue-grid :as cue-grid]
            [tolglow.surface.descriptor :as descriptor]
            [tolglow.surface.push :as push]
            [tolglow.surface.push-history :as history]
            [tolglow.surface.push-period :as period]
            [tolglow.surface.period-buttons :as period-buttons]
            [tolglow.surface.push-staging :as staging]
            [tolglow.surface.push-3-roles :as roles]
            [tolglow.surface.push-3-live-pads :as live-pads]
            [tolglow.surface.push-auto-page :as auto-page]
            [tolglow.surface.push-spread :as spread]
            [tolglow.surface.push-macro-draft :as macro-draft]
            [tolglow.surface.push-studio :as studio]
            [tolglow.surface.push-steps :as steps]
            [tolglow.surface.vector-encoders :as vectors]
            [tolglow.surface.velocity-target :as velocity-target]))

(def viewport :grid)

(def geometry (get-in descriptor/push-3-grid [:viewports :grid]))

(def default-leds
  "LED encoding, Push 2 MIDI interface scheme (unverified on Push 3).
  :palette maps velocity -> [r g b]; the nearest entry is sent.
  :animations are note-on channels; :button-on/:button-off are CC values."
  {:palette {0 [0 0 0] 122 [1 1 1] 123 [0.5 0.5 0.5] 124 [0.25 0.25 0.25]
             125 [0 0 1] 126 [0 1 0] 127 [1 0 0]}
   :animations {:static 0 :pulse 9 :blink 14}
   :button-on 127 :button-off 0})

(def knob-look-leds
  "Pad intents for the knob-look slots (#547), one per slot state, chosen so
  each state is a different entry of the default palette: dim grey, green,
  white and blue."
  {:empty {:color [0.25 0.25 0.25]} :stored {:color [0 1 0]}
   :selected {:color [1 1 1]} :selected-moved {:color [0 0 1]}})

(def ^:private own-keys
  "Each add-on keeps its own state key: the grid ::push/grid and its LEDs
  ::sent, the overlay LEDs ::overlay-sent, Capture ::push/capture, and the
  vector takeover ::push/vector, its button LEDs ::vector-sent and the
  display view it last decorated ::vector-shown, and the period buttons'
  LEDs ::period-sent, the step overlay its ::steps/steps and the macro draft
  its ::macro-draft/draft, the Studio mode its ::studio/studio, and the
  velocity button ::velocity-held and its LED ::velocity-sent."
  (into [::push/grid ::sent ::overlay-sent ::push/capture ::push/vector ::vector-sent ::vector-shown ::period-sent
   ::steps/steps ::macro-draft/draft ::studio/studio ::velocity-held ::velocity-sent action-bindings/held-key
   ::roles/sent ::roles/asked ::roles/palette-written ::roles/taps ::roles/recording ::roles/record-result ::roles/blinking ::button-leds
   ::live-pads/sent ::live-pads/written ::auto-page/auto
   ::preference-confirm/pressed ::preference-confirm/confirm ::preference-confirm/below ::preference-confirm/view-below ::preference-confirm/drawn
   ::preference-confirm/flashed ::preference-confirm/sent-value ::spread/spread]
        animations/state-keys))

(defn mode
  "The Push mode of tolglow.studio.actions/modes this session is in."
  [state]
  (cond (get-in state [::studio/studio :open?]) (if (= :user (get-in state [::studio/studio :page])) :push/user :push/studio)
        (get-in state [::steps/steps :open?]) :push/step-editor
        (get-in state [::macro-draft/draft :open?]) :push/macro-draft
        (cue-grid/open? (::push/grid state)) :push/cue-grid
        (auto-page/open? state) :push/auto-page
        :else :push/live))

(def ^:private button-leds-key ::button-leds)

(defn- track-button-leds
  "state with {cc [value lit]} for each channel-0 CC message in midi: the
  last value sent and the last lit (non-zero) one."
  [state midi]
  (reduce (fn [state message]
            (if (and (vector? message) (= 3 (count message)) (= 0xb0 (first message)))
              (update-in state [button-leds-key (second message)]
                         (fn [[_ lit]] (let [v (nth message 2)] [v (if (pos? v) v lit)])))
              state))
          state midi))

(defn- with-led-mirror
  "Wrap a profile so its state keeps the last value it sent each button
  LED (#1439), whichever layer sent it, for button-colors, and the buttons
  a stored binding would take (bindable, a set), for bindable-buttons."
  [profile bindable]
  (let [{:keys [feedback stop initial-state]} profile]
    (cond-> (assoc profile :initial-state (assoc (or initial-state {}) ::bindable bindable))
      feedback (assoc :feedback (fn [state model envelope]
                                  (let [result (feedback state model envelope)]
                                    (cond-> result
                                      (seq (:midi result)) (assoc :state (track-button-leds (:state result state) (:midi result)))))))
      stop (assoc :stop (fn [state model envelope disconnected?]
                          (let [result (or (stop state model envelope disconnected?) {:state state})]
                            (assoc result :state (dissoc (:state result state) button-leds-key))))))))

(defn- hex [[r g b]]
  (apply format "#%02x%02x%02x" (map #(int (Math/round (* 255.0 (max 0.0 (min 1.0 (double %)))))) [r g b])))

(defn button-colors
  "(state -> {button-id \"#rrggbb\"}) for a Push 3 session's options: the
  colour each captured button shows now, as its LED was last sent, for
  Studio's mirror (#1439). Dark buttons are left out; a blinking role
  button reads as its lit colour, so the mirror doesn't change on every
  blink; the backlight slot reads as its written colour, an animated
  button as its animation's brightest keyframe colour."
  [{:keys [layout pad-leds]}]
  (let [palette (merge (:palette default-leds) (:palette pad-leds))
        by-cc (into {} (keep (fn [[id address]]
                               (let [{:keys [channel controller]} (if (int? address) {:controller address} address)]
                                 (when (and (= 0 (or channel 0)) (int? controller)) [controller id]))))
                    (:buttons layout))
        backlight (hex (map #(/ (double %) 255.0) (take 3 roles/backlight-rgbw)))]
    (fn [state]
      (not-empty
       (into (sorted-map)
             (keep (fn [[cc [last lit]]]
                     (when-let [id (by-cc cc)]
                       (when-let [value (if (contains? (::roles/blinking state) id) lit (when (pos? last) last))]
                         (if (= value roles/backlight-slot)
                           [id backlight]
                           (when-let [rgb (or (get (::animations/steady state) value) (get palette value))]
                             (when (some pos? rgb) [id (hex rgb)])))))))
             (get state button-leds-key))))))

(def ^:private user-pads-cache
  "[stored actions] of the last stored bindings read: they change only when
  the show's settings do, and feedback reads them every frame."
  (atom [::none nil]))

(defn user-pad-actions
  "The User page's pad actions for model (#1447): {:id :target :title
  :category} per pad from the show's stored Push 3 bindings of :pad-1 (top
  left) to :pad-64, in their :push/user row (else their row for every
  mode), nil where a pad has none."
  [model]
  (let [stored (get-in model (conj action-bindings/settings-path :push-3))
        [cached actions] @user-pads-cache]
    (if (identical? cached stored)
      actions
      (let [actions (mapv (fn [i]
                            (when-let [target (some-> (get stored (keyword (str "pad-" (inc i)))) (actions/device-target :push/user))]
                              (let [id (if (vector? target) (first target) target)]
                                (when-let [action (actions/by-id id)]
                                  {:id id :target target :title (:title action) :category (:category action)}))))
                          (range 64))]
        (reset! user-pads-cache [stored actions])
        actions))))

(def ^:private user-knobs-cache (atom [::none nil]))

(defn user-knob-actions
  "The User page's knob actions for model (#1447): {:knob-N-right action
  :knob-N-left action}, each {:id :target :title :category}, from the
  show's stored Push 3 bindings (Joen: a knob runs one action per
  direction)."
  [model]
  (let [stored (get-in model (conj action-bindings/settings-path :push-3))
        [cached actions] @user-knobs-cache]
    (if (identical? cached stored)
      actions
      (let [actions (into {} (keep (fn [[control binding]]
                                     (when (and (keyword? control) (re-matches #"knob-[1-8]-(right|left)" (name control)))
                                       (when-let [target (actions/device-target binding :push/user)]
                                         (let [id (if (vector? target) (first target) target)]
                                           (when-let [action (actions/by-id id)]
                                             [control {:id id :target target :title (:title action) :category (:category action)}]))))))
                          stored)]
        (reset! user-knobs-cache [stored actions])
        actions))))

(defn knob-names
  "{encoder-id :knob-N} for the eight track encoders (CC 71-78) a layout
  captured, so bindings name a knob whatever the capture called it."
  [layout]
  (into {} (keep (fn [[id {:keys [channel controller]}]]
                   (when (and (= 0 (or channel 0)) (int? controller) (<= 71 controller 78))
                     [id (keyword (str "knob-" (- controller 70)))])))
        (:encoders layout)))

(defn bindable-buttons
  "The buttons of a Push 3 session's state that a stored binding takes:
  free of every other part, and not its Learn button. Studio's mirror
  offers only these to bind (#1439)."
  [state]
  (::bindable state))

(defn mode-buttons
  "{mode [press release]} raw CC messages of the overlay buttons a Push 3
  connection has (step editor, macro draft, cue grid Select, else Reorder), from its
  captured layout."
  [{:keys [layout step-editor macro-editor cue-grid studio-mode auto-page]}]
  (let [messages (fn [id]
                   (when-let [{:keys [channel controller]} (get-in layout [:buttons id])]
                     (when (and (int? channel) (int? controller))
                       [[(+ 0xb0 channel) controller 127] [(+ 0xb0 channel) controller 0]])))
        button (fn [wanted] (some (fn [[id action]] (when (= wanted action) id)) (:buttons cue-grid)))
        select (or (button :cue-grid/select) (button :cue-grid/reorder))]
    (not-empty (into {} (keep (fn [[mode id]] (when-let [m (and id (messages id))] [mode m])))
                     {:push/step-editor (:button step-editor)
                      :push/macro-draft (:button macro-editor)
                      :push/studio (:button studio-mode)
                      :push/user (:user-button studio-mode)
                      :push/auto-page (:button auto-page)
                      :push/cue-grid select}))))

;; ---------------------------------------------------------------------------
;; Addresses

(defn viewport-position
  "Push pad [x y] (row 0 at the bottom) <-> viewport [column row] (row 0 at
  the top). The same flip both ways."
  [[x y]]
  [x (- (dec (second geometry)) y)])

(defn palette-index
  "The lit palette velocity nearest an [r g b] colour. Black entries are
  never chosen: an occupied pad stays visible however dim its launch's
  colour, and so do its pulse and blink."
  [palette color]
  (or (push/nearest-palette-index palette color) (key (first (sort-by key palette)))))

(defn pad-message
  "LED bytes for one pad note and intent (nil: dark, note-off). An intent's
  :animation, when given, overrides the one :selected?/:source? choose."
  [{:keys [palette animations]} note {:keys [color selected? source? animation] :as intent}]
  (if (nil? intent)
    [0x80 note 0]
    [(bit-or 0x90 (get animations (or animation (cond source? :blink selected? :pulse :else :static)) 0))
     note (palette-index palette color)]))

(defn button-message
  "CC bytes for a button: on its captured address ({:channel :controller},
  the channel in the status byte) or a bare controller on channel 0."
  [{:keys [button-on button-off]} address on?]
  (let [{:keys [channel controller]} (if (map? address) address {:controller address})]
    [(bit-or 0xb0 (or channel 0)) controller (if on? button-on button-off)]))

;; ---------------------------------------------------------------------------
;; Options

(def ^:private factory-buttons
  "Shift and Accent, which the Afterglow profile adds at these addresses."
  #{{:channel 0 :controller 49} {:channel 0 :controller 57}})

(defn- free-button?
  "A captured User Mode button the profile does not already use."
  [{:keys [layout button-bindings temporary-encoder-modifier action-bindings]} id]
  (let [captured (:buttons layout)]
    (and (contains? captured id)
         (not (contains? button-bindings id))
         ;; A button bound to a registry action (#1326) is taken.
         (not (contains? action-bindings id))
         (not (contains? #{:accent :shift temporary-encoder-modifier} id))
         (not (contains? factory-buttons (get captured id))))))

(defn history-button!
  "Use a free captured Undo by default. An explicit button may remap it, and false disables it."
  [{:keys [history-button staged-cue-launch expression-mode capture-button cue-grid vector-encoders] :as options}]
  (when-not (false? history-button)
    (let [button (or history-button (:undo-button staged-cue-launch) :undo)
          free? (and (keyword? button) (not= :mpe expression-mode) (free-button? options button)
                     (not (or (= button capture-button) (= button (:cancel-button staged-cue-launch))
                              (contains? (:buttons cue-grid) button) (some #{button} (:buttons vector-encoders)))))]
      (when (and (some? history-button) (not free?))
        (throw (ex-info "Push 3 history needs a free captured User Mode button in an aftertouch layout"
                        {:push-3/error :invalid-history-button :history-button history-button})))
      (when free? button))))

(defn timeline-encoder!
  "Use an unbound captured :tempo encoder, or a captured logical override."
  [{:keys [layout encoder-bindings vector-encoders timeline-zoom-encoder expression-mode zone]}]
  (when-not (false? timeline-zoom-encoder)
    (let [id (or timeline-zoom-encoder :tempo)
          address (get-in layout [:encoders id])
          member? (and (= :mpe expression-mode) (some #{(:channel address)} (:member-channels zone)))
          free? (and address (not member?)
                     (not (contains? encoder-bindings id))
                     (not (some #{id} (:encoders vector-encoders))))]
      (when (and (some? timeline-zoom-encoder) (not free?))
        (throw (ex-info "Push 3 timeline zoom needs a free captured User Mode encoder outside MPE member channels"
                        {:push-3/error :invalid-timeline-encoder :timeline-zoom-encoder timeline-zoom-encoder})))
      (when free? id))))

(defn- bind-timeline-encoder [{:keys [encoder-bindings host-encoder] :as options} id]
  (when (and (not (ifn? host-encoder)) (some #(= :host (:target %)) (vals encoder-bindings)))
    (throw (ex-info "Existing Push 3 host bindings need a host encoder handler" {})))
  (-> options
      (assoc-in [:encoder-bindings id] {:target :host :control {:target ::timeline-zoom}})
      (assoc :host-encoder (fn [control steps fine? model]
                             (if (= ::timeline-zoom (:target control))
                               (push/timeline-zoom-commands steps)
                               (host-encoder control steps fine? model))))))

(defn validate-options!
  "Check :cue-grid before any port opens: buttons are captured, unbound
  User Mode buttons mapped to cue-grid/actions, including a mode; the
  Afterglow profile runs in an aftertouch mode with captured pads and
  without the cue variation pad overlay, which also owns the pads."
  [{:keys [layout expression-mode cue-grid cue-variation-pads?] :as options}]
  (let [{:keys [buttons columns leds]} cue-grid]
    (when-not (and (map? cue-grid) (every? #{:buttons :columns :leds} (keys cue-grid))
                   (map? buttons) (seq buttons)
                   (every? cue-grid/actions (vals buttons))
                   (some #{:cue-grid/select :cue-grid/reorder} (vals buttons))
                   (every? (partial free-button? options) (keys buttons))
                   (seq (:pads layout))
                   (not= :mpe expression-mode)
                   (not (true? cue-variation-pads?))
                   (or (nil? columns) (and (pos-int? columns) (<= columns 64)))
                   (or (nil? leds) (and (map? leds) (every? #{:palette :animations :button-on :button-off} (keys leds)))))
      (throw (ex-info (str "A Push 3 cue grid needs :buttons mapping captured, unbound User Mode buttons to "
                           "cue-grid actions (including :cue-grid/select or :cue-grid/reorder), captured pads "
                           "and an aftertouch expression mode, without :cue-variation-pads?")
                      {:push-3/error :invalid-cue-grid :cue-grid cue-grid})))
    cue-grid))

(defn validate-capture!
  "Check :capture-button before any port opens: a captured, unbound User
  Mode button that no cue grid action uses, on a fixed channel in MPE."
  [{:keys [capture-button cue-grid expression-mode layout zone] :as options}]
  (when-not (and (free-button? options capture-button)
                 (not (contains? (:buttons cue-grid) capture-button)))
    (throw (ex-info "The Push 3 Capture button must be a captured, unbound User Mode button"
                    {:push-3/error :invalid-capture-button :capture-button capture-button})))
  (let [channel (get-in layout [:buttons capture-button :channel])]
    (when (and (= :mpe expression-mode) (some #{channel} (:member-channels zone)))
      (throw (ex-info "The Push 3 Capture button must be on a fixed channel outside MPE member channels"
                      {:push-3/error :invalid-capture-button :capture-button capture-button :channel channel}))))
  capture-button)

(defn validate-vector-encoders!
  "Check :vector-encoders before any port opens and normalize it to
  {:encoders :buttons :linger-ms :leds}: two to eight distinct captured
  encoders, left to right; optional buttons, one per encoder, captured,
  unbound and used by no other part; and an aftertouch expression mode."
  [{:keys [layout vector-encoders expression-mode cue-grid capture-button] :as options}]
  (let [{:keys [encoders buttons linger-ms leds]} vector-encoders]
    (when-not (and (map? vector-encoders) (every? #{:encoders :buttons :linger-ms :leds} (keys vector-encoders))
                   (vector? encoders) (<= 2 (count encoders) vectors/max-components) (apply distinct? encoders)
                   (every? #(contains? (:encoders layout) %) encoders)
                   (or (nil? buttons)
                       (and (vector? buttons) (= (count encoders) (count buttons)) (apply distinct? buttons)
                            (every? (partial free-button? options) buttons)
                            (not-any? #(contains? (:buttons cue-grid) %) buttons)
                            (not-any? #{capture-button} buttons)))
                   (or (nil? linger-ms) (and (number? linger-ms) (pos? linger-ms) (Double/isFinite (double linger-ms))))
                   (push/valid-vector-leds? leds)
                   (not= :mpe expression-mode))
      (throw (ex-info (str "Push 3 :vector-encoders needs :encoders, two to eight captured encoder IDs left to "
                           "right, optional :buttons (one captured, unbound button each), :linger-ms and :leds, "
                           "in an aftertouch expression mode")
                      {:push-3/error :invalid-vector-encoders :vector-encoders vector-encoders})))
    {:encoders encoders :buttons buttons
     :linger-ms (or linger-ms vectors/default-linger-ms)
     :leds leds}))

(defn validate-pad-leds! [{:keys [pad-leds]}]
  (when-not (or (nil? pad-leds)
                (and (map? pad-leds) (every? #{:palette :animations :button-on :button-off} (keys pad-leds))))
    (throw (ex-info "Push 3 :pad-leds takes :palette, :animations, :button-on and :button-off"
                    {:push-3/error :invalid-pad-leds :pad-leds pad-leds}))))

(defn content
  "The surface content a Push 3 grid attaches with."
  [{:keys [cue-grid]}]
  (cond-> {:type :active-cues}
    (:columns cue-grid) (assoc :columns (:columns cue-grid))))

;; ---------------------------------------------------------------------------
;; Cue grid

(defn- view [{:keys [surface-id content]} model]
  (cue-grid/member-view model surface-id viewport geometry content))

(defn- grid-input [{:keys [surface-id buttons period-button] :as options} underlying stale-input state event model envelope]
  (let [{:keys [type control-id pressed? gesture-key] :as decoded} event
        v (view options model)
        state (push/adopt-selection state model v)
        grid (::push/grid state)
        normalized (when (#{:pad :poly-pressure} type)
                     (some-> (descriptor/push-3-event surface-id decoded) (update :at viewport-position)))
        identity (:identity normalized)
        apply-grid (fn [{g :state commands :commands selection :selection}]
                     ;; Select re-applies even the committed launch: the encoders
                     ;; return to it after any local drift.
                     {:state (push/select-pressed (assoc state ::push/grid g) model selection)
                      :commands (push/fence model commands)})]
    (cond
      (and (= :button type) (= period-button control-id) (cue-grid/open? grid))
      {:state (if stale-input (stale-input state event envelope) state)}

      (and period-button (= :button type) (contains? buttons control-id) (:pad-overlay-host-target state))
      {:state state}

      (and (= :button type) (contains? buttons control-id))
      (if pressed?
        (apply-grid (cue-grid/action grid surface-id viewport (get buttons control-id)))
        {:state state})

      (and (= :pad type) (not pressed?) (cue-grid/owns? grid identity))
      (apply-grid (cue-grid/release grid identity))

      (contains? (:pad-overlay-pads state) gesture-key)
      (underlying state event model envelope)

      (and (= :pad type) pressed? (or (cue-grid/open? grid) (cue-grid/owns? grid identity)))
      (apply-grid (cue-grid/press grid model v surface-id viewport normalized))

      (and (= :poly-pressure type) (cue-grid/owns? grid identity))
      {:state state}

      :else (or (underlying state event model envelope) {:state state}))))

(defn- grid-feedback [{:keys [layout buttons leds] :as options} underlying state model envelope]
  (let [v (view options model)
        state (push/follow-committed state model v)
        base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        state (push/track-selection (:state base state) model v envelope)
        grid (::push/grid state)
        {projected :state pads :pads} (cue-grid/project grid model v)
        open? (cue-grid/open? grid)
        sent (::sent state {})
        {:keys [up? down?]} (cue-grid/paging v)
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               (let [k [:pad xy]]
                                 ;; A closed grid turns off only what it lit.
                                 (when (or open? (contains? sent k))
                                   [k (pad-message leds note (when open? (get pads (viewport-position xy))))])))
                             (:pads layout))
                       (map (fn [[id action]]
                              [[:button id]
                               (button-message leds (get-in layout [:buttons id])
                                               (case action
                                                 :cue-grid/select (= :select (:mode grid))
                                                 :cue-grid/reorder (= :reorder (:mode grid))
                                                 :cue-grid/page-up (and open? up?)
                                                 :cue-grid/page-down (and open? down?)))])
                            buttons)))
        messages (mapv val (filter (fn [[k message]] (not= message (get sent k))) (sort-by (comp pr-str key) desired)))]
    (-> base
        (assoc :state (assoc state ::push/grid projected ::sent (merge sent desired)))
        (update :midi (fnil into []) messages))))

(defn- reset-grid [state] (assoc state ::push/grid cue-grid/initial-state ::sent {}))

(defn- grid-stop [{:keys [leds]} state result disconnected?]
  (let [lit (keep (fn [[k message]]
                    (when-not (or (= 0x80 (first message)) (= (:button-off leds) (peek message)))
                      (case (first k)
                        :pad [0x80 (second message) 0]
                        :button [(first message) (second message) (:button-off leds)])))
                  (sort-by (comp pr-str key) (::sent state)))]
    (cond-> (update result :state reset-grid)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn- grid-stale-input [underlying state {:keys [type pressed? gesture-key] :as event} envelope]
  (let [identity (when gesture-key (into [:pad] gesture-key))
        grid (::push/grid state)]
    (cond
      (and (= :pad type) (not pressed?) (cue-grid/owns? grid identity))
      (update state ::push/grid #(:state (cue-grid/release % identity)))
      (and (= :pad type) pressed? (cue-grid/open? grid))
      (update-in state [::push/grid :pads] conj identity)
      underlying (underlying state event envelope)
      :else state)))

(defn with-cue-grid
  "Wrap an Afterglow Push 3 profile with the cue grid. options: :surface-id,
  :content (see content), :layout (captured), :buttons {id action} and
  :leds (merged over default-leds)."
  [profile options]
  (let [{:keys [input feedback stop reset-model stale-input ack initial-state]} profile]
    (assoc profile
           :capabilities (update-in (:capabilities profile) [:controls] (fnil conj #{}) :cue-grid)
           :fence-captured-commands? true
           :unique-command-prefix? true
           :initial-state (assoc (or initial-state {}) ::push/grid cue-grid/initial-state ::sent {})
           :input (partial grid-input options input stale-input)
           :feedback (partial grid-feedback options feedback)
           :stop (push/guarded-stop stop (partial grid-stop options) reset-grid)
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state)
                                 ::push/grid (cue-grid/reset-model (::push/grid state cue-grid/initial-state))
                                 ::sent (::sent state {})))
           :stale-input (partial grid-stale-input stale-input)
           :ack (fn [state command receipt]
                  (if (contains? push/own-ops (:op command))
                    {:state state :commands []}
                    (ack state command receipt))))))

;; ---------------------------------------------------------------------------
;; Pad overlay LEDs (#547)

(defn overlay-intents
  "Pad intents by captured pad ID for an Afterglow pad overlay projection.
  Knob looks light each slot by its state (knob-look-leds); a layout with
  :colors (0-255) lights those; one with only display cells (beat ratios)
  lights its choices grey and the current one white."
  [{:keys [view colors display]}]
  (cond
    (= :knob-presets (:layout view))
    (into {} (map (fn [cell] [(:position cell) (knob-look-leds (push-variations/knob-preset-state cell))]))
          (:cells view))
    (seq colors)
    (into {} (map (fn [[position rgb]] [position {:color (mapv #(/ (double %) 255.0) rgb)}])) colors)
    :else
    (into {} (map (fn [{:keys [position selected?]}] [position {:color (if selected? [1 1 1] [0.5 0.5 0.5])}]))
          (:cells display))))

(defn- overlay-feedback [{:keys [layout leds]} underlying state model envelope]
  (let [base (or (underlying state model envelope) {:state state})
        current (:state base state)
        controls (:controls current current)
        open? (some? (:pad-overlay controls))
        intents (when open? (overlay-intents (:pad-overlay-projection controls)))
        sent (::overlay-sent current {})
        desired (into {} (keep (fn [[xy {:keys [note]}]]
                                 ;; A closed overlay turns off only what it lit.
                                 (when (or open? (contains? sent xy))
                                   [xy (pad-message leds note (when open? (get intents xy)))])))
                      (:pads layout))
        messages (mapv val (filter (fn [[xy message]] (not= message (get sent xy))) (sort-by key desired)))]
    (-> base
        (assoc :state (assoc current ::overlay-sent (merge sent desired)))
        (update :midi (fnil into []) messages))))

(defn- reset-overlay [state] (assoc state ::overlay-sent {}))

(defn- overlay-stop [state result disconnected?]
  (let [lit (keep (fn [[_ [status note]]] (when-not (= 0x80 status) [0x80 note 0]))
                  (sort-by key (::overlay-sent state)))]
    (cond-> (update result :state reset-overlay)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn with-overlay-leds
  "Light the pads the Afterglow pad overlay shows. options: :layout, :leds."
  [profile options]
  (let [{:keys [feedback stop initial-state]} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) ::overlay-sent {})
           :feedback (partial overlay-feedback options feedback)
           :stop (push/guarded-stop stop overlay-stop reset-overlay))))

;; ---------------------------------------------------------------------------
;; Capture button (#671)

(defn with-capture-button
  "Claim one captured button: a press queues a host capture."
  [profile button]
  (push/with-capture-button
   profile
   (fn [_ {:keys [type control-id pressed?]}]
     (when (and (= :button type) (= button control-id))
       pressed?))))

(defn- with-mpe-capture-button [profile button layout]
  (let [{:keys [channel controller] :as address} (get-in layout [:buttons button])
        compiled (codec/compile-layout {:buttons {button address}})
        status (bit-or 0xb0 channel)]
    ;; The MPE profile receives raw bytes. Decode only the configured fixed
    ;; button here and leave all other MIDI on the profile's normal path.
    (push/with-capture-button
     profile
     (fn [_ bytes]
       (when (and (= status (first bytes)) (= controller (second bytes)))
         (:pressed? (codec/decode compiled bytes)))))))

;; ---------------------------------------------------------------------------
;; Vector takeover (#813)

(defn- edited-instance
  "The launch the encoders edit, as the profile's display picks it: its
  :selected-instance, else the latest launch unless a cue gesture is
  choosing one."
  [state model]
  (or (get-in model [:instances (:selected-instance state)])
      (when-not (get-in state [:cue-gesture :selection]) (last (views/active-instances model)))))

(defn- bound-vector
  "The spread of the vector bound to an encoder on the edited launch, or nil."
  [{:keys [encoder-bindings]} state model id]
  (let [instance (edited-instance state model)
        param (get-in encoder-bindings [id :param])]
    (when (and param (= :running (:phase instance)))
      (vectors/spread param (get-in instance [:definition :params param])))))

(defn- vector-valid?
  "A running takeover still edits the edited launch's vector bound to its
  encoder, and the temporary-edit modifier (Accent) is not held."
  [options state model {:keys [instance-id param basis]}]
  (let [instance (edited-instance state model)
        spread (bound-vector options state model (:encoder basis))]
    (and (not (:dedicated-modifier-down? state))
         (= instance-id (:id instance)) (= param (:param spread))
         (= (:size basis) (count (:components spread))))))

(defn- fine-held?
  "Shift held: a button bound to :shift, or the factory Shift the profile adds."
  [{:keys [button-bindings layout]} state]
  (some (fn [id] (or (= :shift (get button-bindings id)) (= :shift id)
                     (= {:channel 0 :controller 49} (get-in layout [:buttons id]))))
        (:buttons state)))

(defn- vector-input [{:keys [encoders linger-ms] :as options} underlying state event model envelope]
  (let [{:keys [type control-id pressed? delta]} event
        slot (when (#{:encoder :encoder-touch} type) (first (keep-indexed #(when (= control-id %2) %1) encoders)))
        time-ms (:time-ms envelope)
        ;; A takeover that lapsed or no longer applies closes before the event.
        v (vectors/refresh (::push/vector state vectors/initial-state) #(vector-valid? options state model %) time-ms)
        state (assoc state ::push/vector v)
        result (when slot
                 (case type
                   :encoder-touch
                   (if pressed?
                     (let [busy (into #{} (keep-indexed (fn [i id] (when (or (contains? (:touches state) id)
                                                                              (contains? (:encoder-touch-modes state) id))
                                                                      i)))
                                      encoders)
                           candidate (when-not (:dedicated-modifier-down? state)
                                       (when-let [spread (bound-vector options state model control-id)]
                                         (assoc spread :instance-id (:id (edited-instance state model))
                                                       :basis {:encoder control-id :size (count (:components spread))})))]
                       (some->> (vectors/touch v slot candidate busy (count encoders)) (hash-map :state)))
                     (some->> (vectors/lift v slot time-ms linger-ms) (hash-map :state)))
                   :encoder (vectors/turn v slot delta (fine-held? options state) time-ms linger-ms)))]
    (if result
      {:state (assoc state ::push/vector (:state result)) :commands (vec (:commands result))}
      (or (underlying state event model envelope) {:state state}))))

(defn- vector-led
  "The LED bytes of a button for an intent, on its captured address: the
  touched component white (the palette's nearest entry), any other in the
  nearest entry to its colour that is not the touched one, off without one."
  [{:keys [layout leds palette]} id intent]
  (let [{:keys [channel controller]} (get-in layout [:buttons id])
        touched (push/nearest-palette-index palette [1 1 1])
        value (cond (nil? intent) 0
                    (:touched? intent) touched
                    :else (or (push/nearest-palette-index (dissoc palette touched) (push/vector-color leds intent)) 0))]
    [(bit-or 0xb0 (or channel 0)) controller (or value 0)]))

(defn- vector-feedback [{:keys [buttons] :as options} underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        view (or (:display base) (:last-display current))
        v (cond-> (vectors/refresh (::push/vector current vectors/initial-state) #(vector-valid? options current model %)
                                   (:time-ms envelope))
            view (vectors/cache-readout model))
        current (assoc current ::push/vector v)
        shown (::vector-shown current)
        decorated (when (and view (vectors/open? v)) (vectors/decorate view v model))
        display (cond decorated (when (or (:display base) (not= decorated shown)) decorated)
                      shown view)
        intents (vectors/led-intents v)
        sent (::vector-sent current {})
        desired (into {} (keep (fn [[slot id]]
                                 (let [intent (get intents slot)]
                                   (when (or intent (contains? sent id))
                                     [id (vector-led options id intent)]))))
                      (map-indexed vector buttons))
        messages (mapv val (filter (fn [[id message]] (not= message (get sent id))) (sort-by (comp str key) desired)))]
    (cond-> (assoc base :state (assoc current ::vector-shown decorated ::vector-sent (merge sent desired)))
      display (assoc :display display)
      (seq messages) (update :midi (fnil into []) messages))))

(defn- reset-vectors [state]
  (assoc state ::push/vector (vectors/forget-touches (::push/vector state)) ::vector-sent {} ::vector-shown nil))

(defn- vector-stop [_ state result disconnected?]
  (let [lit (keep (fn [[_ [status controller value]]] (when-not (zero? value) [status controller 0]))
                  (sort-by (comp str key) (::vector-sent state)))]
    (cond-> (update result :state reset-vectors)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn- vector-stale-input [{:keys [encoders]} underlying state {:keys [type control-id pressed?] :as event} envelope]
  (let [slot (first (keep-indexed #(when (= control-id %2) %1) encoders))
        state (if (and (= :encoder-touch type) (not pressed?) slot
                       (contains? (get-in state [::push/vector :held]) slot))
                (update-in state [::push/vector :held] disj slot)
                state)]
    (if underlying (underlying state event envelope) state)))

(defn with-vector-encoders
  "Wrap an isolated Afterglow Push 3 profile with the vector takeover.
  options: validate-vector-encoders! plus :layout, :encoder-bindings and
  :button-bindings."
  [profile options]
  (let [{:keys [input feedback stop reset-model stale-input initial-state]} profile]
    (assoc profile
           :capabilities (update-in (:capabilities profile) [:controls] (fnil conj #{}) :vector-encoders)
           :initial-state (assoc (or initial-state {}) ::push/vector vectors/initial-state ::vector-sent {} ::vector-shown nil)
           :input (partial vector-input options input)
           :feedback (partial vector-feedback options feedback)
           :stop (push/guarded-stop stop (partial vector-stop options) reset-vectors)
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state)
                                 ::push/vector (vectors/forget-touches (::push/vector state))
                                 ::vector-sent (::vector-sent state {})
                                 ::vector-shown (::vector-shown state)))
           :stale-input (partial vector-stale-input options stale-input))))

;; ---------------------------------------------------------------------------
;; Period buttons (#470)

(def note-value-beats
  "Beats per cycle for the note values printed on Push's scene buttons (see
  tolglow.surface.period-buttons/note-value-beats)."
  period-buttons/note-value-beats)

(def ^:private period-dim
  "Button CC value for an available, not current, period. Unverified on
  Push 3, like the other button bytes (#545 hardware checklist)."
  20)

(defn validate-period-buttons!
  "Check :period-buttons {captured-button-id beats}: free captured User Mode
  buttons, each a positive exact number of beats per LFO cycle, not in MPE
  User Mode. Returns the map, or nil when unset."
  [{:keys [period-buttons expression-mode capture-button cue-grid vector-encoders staged-cue-launch] :as options}]
  (when (some? period-buttons)
    (let [reserved (into (hash-set capture-button (history-button! options) (:cancel-button staged-cue-launch)
                                   (:undo-button staged-cue-launch))
                         (concat (keys (:buttons cue-grid)) (:buttons vector-encoders)))]
      (when-not (and (map? period-buttons) (seq period-buttons) (not= :mpe expression-mode)
                     (every? (fn [[id beats]]
                               (and (keyword? id) (free-button? options id) (not (reserved id))
                                    (period-buttons/beats? beats)))
                             period-buttons))
        (throw (ex-info (str "Push 3 :period-buttons needs free captured User Mode buttons, each mapped to a "
                             "positive exact number of beats (see note-value-beats)")
                        {:push-3/error :invalid-period-buttons :period-buttons period-buttons})))
      period-buttons)))

(defn- period-target
  "The LFO the single touched parameter encoder edits: {:target :source}, or
  nil. A held encoder's own gesture names its launch and parameter, so a
  selection change while it is held never retargets the buttons; it must be
  accepted (or pass through). Nothing while the Period picker is open."
  [{:keys [encoder-bindings]} state model]
  (let [touched (into #{} (filter #(get-in encoder-bindings [% :param]))
                      (concat (:touches state)
                              (keep (fn [[id mode]] (when (= :temporary mode) id)) (:encoder-touch-modes state))))]
    (when (and (= 1 (count touched)) (nil? (:pad-overlay-host-target state)))
      (let [encoder (first touched)]
        (period-buttons/target model (encoder-gesture/active state encoder)
                               {:instance-id (:id (edited-instance state model))
                                :param (get-in encoder-bindings [encoder :param])})))))

(defn with-period-buttons
  "Wrap a Push 3 profile so that, while one parameter encoder bound to a
  running launch's attached LFO is touched, each button of :period-buttons
  {id beats} sets that LFO's period in one press (tolglow.surface.period-buttons).
  Its buttons light dim while a period can be set and full on the current
  one, and are off otherwise. Commands leave through push/with-period-outbox."
  [profile {:keys [period-buttons layout leds] :as options}]
  (period-buttons/wrap profile
                       {:own-key ::period-sent
                        :button (fn [{:keys [type control-id pressed?]}]
                                  (when (and (= :button type) (contains? period-buttons control-id))
                                    [control-id pressed?]))
                        :beats period-buttons
                        :target (partial period-target options)
                        :led (fn [id level]
                               (let [{:keys [channel controller]} (get-in layout [:buttons id])]
                                 [(bit-or 0xb0 (or channel 0)) controller
                                  (case level :current (:button-on leds) :available period-dim (:button-off leds))]))}))

;; ---------------------------------------------------------------------------
;; Profile and session

(defn- staging-options! [{:keys [staged-cue-launch layout expression-mode button-bindings capture-button
                                        temporary-encoder-modifier cue-grid vector-encoders]}]
  (when (and (some? staged-cue-launch) (not (false? staged-cue-launch)))
    (let [{:keys [cancel-button undo-button]} staged-cue-launch
          ids [cancel-button undo-button]
          reserved (into (hash-set :accent :shift capture-button temporary-encoder-modifier)
                         (concat (keys button-bindings) (keys (:buttons cue-grid)) (:buttons vector-encoders)))
          buttons (:buttons layout)]
      (when-not (and (map? staged-cue-launch)
                     (= #{:cancel-button :undo-button} (set (keys staged-cue-launch)))
                     (not= cancel-button undo-button)
                     (not= :mpe expression-mode)
                     (every? #(and (keyword? %) (contains? buttons %) (not (reserved %))
                                   (not (#{{:channel 0 :controller 49} {:channel 0 :controller 57}}
                                         (get buttons %)))) ids))
        (throw (ex-info "Push 3 staged launches need two free captured User Mode buttons for Cancel and Undo"
                        {:push-3/error :invalid-staged-cue-launch})))
      staged-cue-launch)))

(defn- staging-shift? [{:keys [button-bindings layout]} state]
  (let [explicit (keep (fn [[id action]] (when (= :shift action) id)) button-bindings)
        id (or (when (contains? (:buttons layout) :shift) :shift)
               (some (fn [[id address]] (when (= {:channel 0 :controller 49} address) id)) (:buttons layout))
               :shift)]
    (if (seq explicit)
      (some (:buttons state) explicit)
      (and (not (contains? button-bindings id)) (contains? (:buttons state) id)))))

(defn- history-event [options button state {:keys [type control-id pressed?]}]
  (when (and (= :button type) (= button control-id))
    {:down? pressed? :redo? (staging-shift? options state)}))

(defn- staging-event [{:keys [encoder-bindings layout staged-cue-launch vector-encoders] :as options}
                      state {:keys [type control-id gesture-key pressed? delta] :as event} _model]
  (let [shift? (boolean (staging-shift? options state))
        slot (first (keep-indexed (fn [index id] (when (= id control-id) index)) (:encoders vector-encoders)))
        {:keys [param step]} (get encoder-bindings control-id)]
    (case type
      :pad {:kind :pad :key gesture-key :at control-id :down? pressed? :shift? shift?
            :available? (and (staging/cue-surface? state)
                             (not (or (contains? (:pads state) gesture-key)
                                      (contains? (get-in state [:cue-gesture :pads]) gesture-key)
                                      (contains? (:picker-pads state) gesture-key)
                                      (contains? (:pad-overlay-pads state) gesture-key)))
                             (not (cue-grid/owns? (::push/grid state) (:identity (descriptor/push-3-event (:surface-id options) event)))))}
      :poly-pressure {:kind :pressure :key gesture-key}
      (:encoder :encoder-touch)
      (when (and param (contains? (:encoder-touches layout) control-id))
        {:kind (if (= :encoder type) :turn :touch) :key control-id :param param :step step
         :delta delta :fine? shift? :down? pressed?
         :available? (not (or (:pad-overlay state) (and (some? slot) (vectors/owns? (::push/vector state) slot))
                              (contains? (:touches state) control-id)
                              (contains? (:encoder-touch-modes state) control-id)))})
      :button (cond
                (= control-id (:cancel-button staged-cue-launch)) {:kind :cancel :down? pressed?}
                (= control-id (:undo-button staged-cue-launch)) {:kind :history :down? pressed? :shift? shift?})
      nil)))

(defn- staged-parameter-ids [{:keys [encoder-bindings layout]}]
  (mapv (fn [[id _]]
          (when (contains? (:encoder-touches layout) id)
            (get-in encoder-bindings [id :param])))
        (sort-by (comp (juxt :channel :controller) val) (:encoders layout))))

(defn validate-step-editor!
  "Check :step-editor (#554) before any port opens: :button and
  :mute-button, and the optional :page-buttons [previous next],
  :copy-button and :delete-button, are distinct
  captured, unbound User Mode buttons; the optional :duration-encoder is a
  captured encoder with no parameter binding or vector role; captured pads
  in an aftertouch mode; and no cue variation pads, which also own the
  pads. Beside a cue grid it opens over the grid: its toggle must be no
  grid button, while the buttons it holds or pages with may be (closed, it
  leaves them to the grid)."
  [{:keys [step-editor layout expression-mode cue-grid cue-variation-pads? capture-button vector-encoders period-buttons
           encoder-bindings]
    :as options}]
  (when (some? step-editor)
    (let [{:keys [button mute-button page-buttons sequence-id copy-button delete-button duration-encoder]}
          (when (map? step-editor) step-editor)
          pages? (or (nil? page-buttons) (and (vector? page-buttons) (= 2 (count page-buttons))))
          ids (cond-> (into [button mute-button] (when pages? page-buttons))
                (some? copy-button) (conj copy-button)
                (some? delete-button) (conj delete-button))
          ;; Buttons the other Push 3 parts already own.
          taken (set (remove nil? (concat [capture-button (history-button! options)]
                                          (vals (staging-options! options)) (:buttons vector-encoders)
                                          (keys period-buttons))))]
      (when-not (and (map? step-editor) (every? steps/option-keys (keys step-editor)) pages?
                     (every? keyword? ids) (apply distinct? ids)
                     (every? (partial free-button? options) ids)
                     (not-any? taken ids)
                     ;; Saved compositions are keyed by keyword ID.
                     (or (nil? sequence-id) (keyword? sequence-id))
                     (or (nil? duration-encoder)
                         (and (contains? (:encoders layout) duration-encoder)
                              (not (contains? encoder-bindings duration-encoder))
                              (not (some #{duration-encoder} (:encoders vector-encoders)))
                              (not= duration-encoder (timeline-encoder! options))))
                     (seq (:pads layout))
                     (#{:poly-aftertouch :mono-aftertouch} expression-mode)
                     (not (contains? (:buttons cue-grid) button)) (not (true? cue-variation-pads?)))
        (throw (ex-info (str "A Push 3 step editor needs distinct captured, unbound :button and :mute-button "
                             "(and optional :page-buttons [previous next], :copy-button and :delete-button), an unbound captured "
                             ":duration-encoder if any, captured pads in an aftertouch mode, "
                             "a :button no :cue-grid uses, and no :cue-variation-pads?")
                        {:push-3/error :invalid-step-editor :step-editor step-editor})))
      step-editor)))

(defn- param-encoder-columns
  "The bound parameter encoders left to right (by captured address), at most
  eight: the columns the step and macro overlays edit or inspect."
  [options]
  (->> (:encoders (:layout options))
       (filter (fn [[id _]] (get-in options [:encoder-bindings id :param])))
       (sort-by (comp (juxt :channel :controller) val))
       (mapv key) (take 8) vec))

(defn- step-editor-buttons [{:keys [button mute-button page-buttons copy-button delete-button]}]
  (remove nil? (into [button mute-button copy-button delete-button] page-buttons)))

(defn validate-macro-editor!
  "Check :macro-editor (#546) before any port opens: :button, :save-button,
  :cancel-button and the optional :capture-button are distinct captured,
  unbound User Mode buttons no other Push 3 part owns; captured pads in an
  aftertouch mode; and no cue grid or cue variation pads, which also own the
  pads."
  [{:keys [macro-editor layout expression-mode cue-grid cue-variation-pads? capture-button vector-encoders
           period-buttons step-editor] :as options}]
  (when (some? macro-editor)
    (let [{:keys [button save-button cancel-button capture-button]} (when (map? macro-editor) macro-editor)
          ids (remove nil? [button save-button cancel-button capture-button])
          taken (set (remove nil? (concat [(:capture-button options) (history-button! options)]
                                          (vals (staging-options! options)) (:buttons vector-encoders)
                                          (keys period-buttons) (step-editor-buttons step-editor))))]
      (when-not (and (map? macro-editor) (every? macro-draft/option-keys (keys macro-editor))
                     (every? some? [button save-button cancel-button])
                     (every? keyword? ids) (apply distinct? ids)
                     (every? (partial free-button? options) ids)
                     (not-any? taken ids)
                     (seq (:pads layout))
                     (#{:poly-aftertouch :mono-aftertouch} expression-mode)
                     (nil? cue-grid) (not (true? cue-variation-pads?)))
        (throw (ex-info (str "A Push 3 macro editor needs distinct captured, unbound :button, :save-button and "
                             ":cancel-button (and optional :capture-button), captured pads in an aftertouch mode, "
                             "and no :cue-grid or :cue-variation-pads?")
                        {:push-3/error :invalid-macro-editor :macro-editor macro-editor})))
      macro-editor)))

(defn- studio-buttons [{:keys [button view-buttons user-button]}]
  (remove nil? (into [button user-button] view-buttons)))

(defn validate-studio-mode!
  "Check :studio-mode (#1415) before any port opens: a captured, unbound
  User Mode :button and up to 8 :view-buttons, distinct, that no other Push 3 part owns (the cue grid and overlay
  host buttons included), and captured pads in an aftertouch mode (MPE
  hands the profile raw messages)."
  [{:keys [studio-mode layout capture-button vector-encoders period-buttons step-editor macro-editor
           cue-grid pad-overlay expression-mode] :as options}]
  (when (some? studio-mode)
    (let [button (when (map? studio-mode) (:button studio-mode))
          view-buttons (when (map? studio-mode) (:view-buttons studio-mode))
          user-button (when (map? studio-mode) (:user-button studio-mode))
          ids (remove nil? (into [button user-button] (when (sequential? view-buttons) view-buttons)))
          taken (set (remove nil? (concat [capture-button (history-button! options)]
                                          (vals (staging-options! options)) (:buttons vector-encoders)
                                          (keys period-buttons) (step-editor-buttons step-editor) (vals macro-editor)
                                          (keys (:buttons cue-grid)) [(:host-button pad-overlay)])))]
      (when-not (and (map? studio-mode) (every? studio/option-keys (keys studio-mode))
                     (keyword? button) (or (nil? user-button) (keyword? user-button)) (or (nil? view-buttons) (and (vector? view-buttons) (<= (count view-buttons) 8)))
                     (every? keyword? ids) (apply distinct? ids)
                     (every? (partial free-button? options) ids) (not-any? taken ids)
                     (or (nil? (:report studio-mode)) (fn? (:report studio-mode)))
                     (or (nil? (:refusal studio-mode)) (fn? (:refusal studio-mode)))
                     (seq (:pads layout)) (#{:poly-aftertouch :mono-aftertouch} expression-mode))
        (throw (ex-info (str "A Push 3 Studio mode needs a captured, unbound :button (and an optional :user-button and up to 8 :view-buttons) "
                             "no other part owns, and captured pads in an aftertouch mode")
                        {:push-3/error :invalid-studio-mode :studio-mode studio-mode})))
      studio-mode)))

(defn- auto-page-buttons [{:keys [button filter-buttons type-buttons page-buttons]}]
  (remove nil? (concat [button] filter-buttons type-buttons page-buttons)))

(defn validate-auto-page!
  "Check :auto-page (#1437) before any port opens: a captured, unbound User
  Mode :button no other part owns, up to 6 :filter-buttons, optional
  :type-buttons and :page-buttons [previous next], all distinct and
  free; the choosing and paging buttons may be the cue grid's paging,
  the step editor's paging or Studio's view buttons (the auto page takes
  them only while open), never a button that opens a mode. Captured pads
  in an aftertouch mode, with the Live mode pad colours that light the page
  (no cue variation pads, factory buttons on, a palette that leaves the pad
  slots free) and without :cue-gestures?, whose holds read the Push's own
  page."
  [{:keys [auto-page layout cue-grid step-editor studio-mode macro-editor expression-mode cue-variation-pads?
           capture-button vector-encoders period-buttons pad-overlay factory-buttons? cue-gestures? pad-leds] :as options}]
  (when (some? auto-page)
    (let [{:keys [button filter-buttons type-buttons page-buttons]} (when (map? auto-page) auto-page)
          ids (auto-page-buttons (when (map? auto-page) auto-page))
          shared (set (concat (keep (fn [[id action]] (when (#{:cue-grid/page-up :cue-grid/page-down} action) id)) (:buttons cue-grid))
                              (:page-buttons step-editor) (:view-buttons studio-mode)))
          owned (set (concat (keys (:buttons cue-grid)) (step-editor-buttons step-editor) (studio-buttons studio-mode)))
          taken (set (remove nil? (concat [capture-button (history-button! options) (:host-button pad-overlay)]
                                          (vals (staging-options! options))
                                          (:buttons vector-encoders) (keys period-buttons) (vals macro-editor)
                                          (remove shared owned))))
          sized? (fn [v n] (or (nil? v) (and (vector? v) (<= (count v) n))))]
      (when-not (and (map? auto-page) (every? auto-page/option-keys (keys auto-page))
                     (keyword? button) (sized? filter-buttons 6)
                     (every? #(or (nil? %) (and (vector? %) (= 2 (count %)))) [type-buttons page-buttons])
                     (every? keyword? ids) (apply distinct? ids)
                     (every? (partial free-button? options) ids) (not-any? taken ids)
                     (not (contains? shared button))
                     (seq (:pads layout)) (#{:poly-aftertouch :mono-aftertouch} expression-mode)
                     (not (true? cue-variation-pads?)) (not (false? factory-buttons?)) (not (true? cue-gestures?))
                     (live-pads/slots-free? (:palette pad-leds) (get-in cue-grid [:leds :palette])))
        (throw (ex-info (str "A Push 3 auto page needs a captured, unbound :button no other part owns, up to 6 "
                             ":filter-buttons, optional :type-buttons and :page-buttons [previous next], "
                             "distinct and free, and captured pads in an aftertouch mode")
                        {:push-3/error :invalid-auto-page :auto-page auto-page})))
      auto-page)))

(defn- spread-buttons [{:keys [button page-buttons]}]
  (remove nil? (into [button] page-buttons)))

(defn validate-spread-mode!
  "Check :spread-mode (#1433) before any port opens: a captured, unbound
  :button no other part owns and optional :page-buttons [previous next],
  which may be the paging buttons another mode uses (the overlay takes them
  only while open), and captured pads in an aftertouch mode (MPE input
  never reaches the Tolglow layers decoded)."
  [{:keys [spread-mode layout cue-grid step-editor studio-mode macro-editor auto-page capture-button vector-encoders
           period-buttons pad-overlay expression-mode] :as options}]
  (when (some? spread-mode)
    (let [{:keys [button page-buttons]} (when (map? spread-mode) spread-mode)
          ids (spread-buttons (when (map? spread-mode) spread-mode))
          shared (set (concat (keep (fn [[id action]] (when (#{:cue-grid/page-up :cue-grid/page-down} action) id)) (:buttons cue-grid))
                              (:page-buttons step-editor) (:page-buttons auto-page)))
          taken (set (remove nil? (concat [capture-button (history-button! options) (:host-button pad-overlay)]
                                          (vals (staging-options! options)) (:buttons vector-encoders) (keys period-buttons)
                                          (vals macro-editor) (keys (:buttons cue-grid)) (step-editor-buttons step-editor)
                                          (studio-buttons studio-mode) (auto-page-buttons auto-page))))]
      (when-not (and (map? spread-mode) (every? spread/option-keys (keys spread-mode))
                     (keyword? button) (or (nil? page-buttons) (and (vector? page-buttons) (= 2 (count page-buttons))))
                     (every? keyword? ids) (apply distinct? ids)
                     (every? (partial free-button? options) ids)
                     (not (contains? taken button)) (not-any? #(and (contains? taken %) (not (contains? shared %))) page-buttons)
                     (seq (:pads layout)) (#{:poly-aftertouch :mono-aftertouch} expression-mode))
        (throw (ex-info (str "A Push 3 spread mode needs a captured, unbound :button no other part owns, optional "
                             ":page-buttons [previous next], and captured pads in an aftertouch mode")
                        {:push-3/error :invalid-spread-mode :spread-mode spread-mode})))
      spread-mode)))

(defn period-button!
  "Use a free captured :right in an aftertouch layout with a receipted display.
  A session can name another free captured button or disable Period with false."
  [{:keys [period-button expression-mode display layout encoder-bindings capture-button pad-overlay
           cue-grid vector-encoders effect-selection? cue-variation-pads? button-bindings] :as options}]
  (when-not (false? period-button)
    (let [button (or period-button :right)
          reserved (into (hash-set capture-button (history-button! options))
                        (concat (vals (staging-options! options)) (keys (:buttons cue-grid)) (:buttons vector-encoders)
                                (keys (:period-buttons options))
                                (step-editor-buttons (:step-editor options))
                                (vals (:macro-editor options)) (studio-buttons (:studio-mode options))))
          usable? (and (keyword? button) (free-button? options button) (not (reserved button))
                       (or (false? effect-selection?) (not (#{:solo :mute} button)))
                       (#{:poly-aftertouch :mono-aftertouch} expression-mode)
                       (true? (:presentation-receipts? display)) (seq (:pads layout)) (not (:host-button pad-overlay))
                       (or (some? period-button) (nil? pad-overlay))
                       (or (not cue-variation-pads?) (some #{:variation/cycle} (vals button-bindings)))
                       (some #(and (:param (get encoder-bindings %)) (contains? (:encoders layout) %))
                             (keys (:encoder-touches layout))))]
      (when (and (some? period-button) (not usable?))
        (throw (ex-info "Push 3 Period needs a free captured button, parameter encoder and receipted aftertouch display"
                        {:push-3/error :invalid-period-button :period-button period-button})))
      (when usable? button))))

(defn profile
  "The Afterglow Push 3 profile for options with this namespace's parts:
  the vector takeover of :vector-encoders, the cue grid of :cue-grid, LEDs
  for a :pad-overlay, and :capture-button."
  [options]
  (let [{:keys [buttons leds]} (when (:cue-grid options) (validate-options! options))
        capture (when (some? (:capture-button options)) (validate-capture! options))
        mpe? (= :mpe (:expression-mode options))
        _ (validate-pad-leds! options)
        staging-config (staging-options! options)
        vector-encoders (when (some? (:vector-encoders options)) (validate-vector-encoders! options))
        history-button (history-button! options)
        timeline-encoder (timeline-encoder! options)
        period-buttons (validate-period-buttons! options)
        step-editor (validate-step-editor! options)
        macro-editor (validate-macro-editor! options)
        studio-mode (validate-studio-mode! options)
        auto-page (validate-auto-page! options)
        spread-mode (validate-spread-mode! options)
        period-button (period-button! options)
        host (cond-> (:pad-overlay options)
               period-button (period/overlay period-button (true? (:cue-variation-pads? options))))
        reserved (into (hash-set (:capture-button options) history-button
                                 (:cancel-button staging-config) (:undo-button staging-config) period-button)
                       (concat (keys buttons) (:buttons vector-encoders) (keys period-buttons)
                               (step-editor-buttons step-editor) (vals macro-editor) (studio-buttons studio-mode)
                               (auto-page-buttons auto-page) (when spread-mode (spread-buttons spread-mode))))
        velocity-button (let [b (:velocity-button options)]
                          (when (some? b)
                            ;; Velocity follows the expressive policy only through cue gestures.
                            (when-not (and (keyword? b) (true? (:cue-gestures? options))
                                           (free-button? options b) (not (contains? reserved b))
                                           (not= b (history-button! options)) (not= b (:host-button (:pad-overlay options))))
                              (throw (ex-info "Push 3 :velocity-button needs :cue-gestures? true and a free captured button no other part owns"
                                              {:push-3/error :invalid-velocity-button :velocity-button b})))
                            b))
        binding-free? #(and (free-button? (dissoc options :action-bindings) %)
                            (not (contains? reserved %))
                            (not= % velocity-button)
                            ;; Undo keeps history and the overlay host its overlay, as on Push 2.
                            (not= % (history-button! (dissoc options :action-bindings)))
                            (not= % (:host-button (:pad-overlay options))))
        action-bindings (action-bindings/validate! (:action-bindings options) binding-free? :push-3/error)
        ;; Factory roles (#1447) on buttons no other part or binding takes.
        role-free? #(and (binding-free? %) (not (contains? action-bindings %))
                         ;; The profile's own default Solo/Mute effect selection.
                         (or (false? (:effect-selection? options)) (not (#{:solo :mute} %))))
        roles-by-button (roles/session-roles options role-free?)
        idle (when-not (false? (:factory-buttons? options))
               (into [] (filter #(and (role-free? %) (not (contains? roles-by-button %)))) (sort (keys (get-in options [:layout :buttons])))))
        afterglow-options (cond-> (-> (dissoc options :vector-encoders :staged-cue-launch :history-button :timeline-zoom-encoder
                                             :period-button :period-buttons :step-editor :macro-editor :studio-mode :action-bindings
                                             :velocity-button :button-roles :factory-buttons? :save-status action-bindings/learning-key
                                             :auto-page :spread-mode :button-animations :animation-css)
                                      (assoc :effect-selection-reserved-buttons
                                             (cond-> (into reserved (keys action-bindings))
                                               velocity-button (conj velocity-button)
                                               ;; The closed step editor leaves Mute to Solo/Mute effect selection (#1447).
                                               step-editor (disj (:mute-button step-editor)))))
                            host (assoc :pad-overlay host)
                            timeline-encoder (bind-timeline-encoder timeline-encoder))]
    (cond-> (push/isolate own-keys (push-3/profile afterglow-options))
      vector-encoders
      (with-vector-encoders (assoc (merge (select-keys options [:layout :encoder-bindings :button-bindings]) vector-encoders)
                                   :palette (:palette (merge default-leds (:pad-leds options)))))
      (:cue-grid options)
      (with-cue-grid {:surface-id (:surface-id options (:session-id options)) :content (content options)
                      :layout (:layout options) :buttons buttons :period-button period-button :leds (merge default-leds leds)})
      host
      (with-overlay-leds {:layout (:layout options) :leds (merge default-leds (:pad-leds options))})
      period-buttons
      (with-period-buttons {:period-buttons period-buttons :layout (:layout options)
                            :encoder-bindings (:encoder-bindings options) :leds default-leds})
      (and capture mpe?)
      (with-mpe-capture-button capture (:layout options))
      (and capture (not mpe?))
      (with-capture-button capture)
      staging-config
      (staging/with-staging (partial staging-event options)
                            {:grid (launch/grid options) :parameter-ids (staged-parameter-ids options)
                             :requires-held-launch? (:requires-held-launch? options)
                             ;; A staged launch also keeps the period buttons (#470) from rebinding.
                             :period-input? (when (or period-button period-buttons)
                                              (fn [{:keys [type control-id]}]
                                                (and (= :button type)
                                                     (or (= period-button control-id)
                                                         (contains? period-buttons control-id)))))})
      (or period-button period-buttons) push/with-period-outbox
      ;; Outermost of the pad users: while open it takes every pad event.
      step-editor
      (steps/with-step-overlay (assoc step-editor :layout (:layout options) :leds (merge default-leds (:pad-leds options))
                                      :pad-message pad-message :button-message button-message
                                      :viewport-position viewport-position
                                      ;; Encoder columns, as the macro draft uses them: bound parameter encoders.
                                      :param-encoders (param-encoder-columns options)
                                      ;; Over a cue grid (#1447), its Select closes the overlay and opens the
                                      ;; grid unless the grid is already open below.
                                      :close-buttons (into #{} (keep (fn [[id action]] (when (= :cue-grid/select action) id)))
                                                           (get-in options [:cue-grid :buttons]))
                                      :close-passes? #(not (cue-grid/open? (::push/grid %)))
                                      :shared-buttons (set (keys (get-in options [:cue-grid :buttons])))
                                      ;; The period picker's and the cue grid's pad LEDs repaint after the overlay closes.
                                      :pad-caches (cond-> [::overlay-sent] (:cue-grid options) (conj ::sent))))
      ;; Outside the step overlay: while open the draft takes every pad, and on
      ;; closing the step overlay below repaints too.
      macro-editor
      (macro-draft/with-macro-draft (assoc macro-editor :layout (:layout options) :leds (merge default-leds (:pad-leds options))
                                           :pad-message pad-message :button-message button-message
                                           ;; Columns are the parameter encoders, left to right.
                                           :encoders (param-encoder-columns options)
                                           :pad-caches (cond-> [::overlay-sent] step-editor (conj [::steps/steps :sent]))))
      ;; Outside every other pad user: while open it takes every pad, and on
      ;; closing the layers below repaint.
      studio-mode
      (studio/with-studio-mode (assoc studio-mode :layout (:layout options) :leds (merge default-leds (:pad-leds options))
                                      :pad-message pad-message :button-message button-message
                                      :session-id (:session-id options)
                                      :modes (set (keys (mode-buttons options)))
                                      :user-actions user-pad-actions
                                      :user-knobs user-knob-actions
                                      :knob-names (knob-names (:layout options))
                                      :learning? (get options action-bindings/learning-key)
                                      :pad-caches (cond-> [::overlay-sent]
                                                    (:cue-grid options) (conj ::sent)
                                                    step-editor (conj [::steps/steps :sent])
                                                    macro-editor (conj [::macro-draft/draft :sent]))))
      ;; Outside the other pad users, which are closed while it is open (#1437).
      auto-page
      (auto-page/with-auto-page (assoc auto-page :layout (:layout options) :leds default-leds :button-message button-message
                                       :shared-buttons (set (concat (keys (:buttons (:cue-grid options))) (step-editor-buttons step-editor)
                                                                    (studio-buttons studio-mode)))
                                       ;; Afterglow's own pad overlay or target picker takes the pads, so it closes this.
                                       :inner-live? #(let [controls (:controls % %)]
                                                       (and (contains? #{:push/live :push/auto-page} (mode %))
                                                            (nil? (:pad-overlay controls)) (not (:target-picker controls))))))
      ;; Outside every other pad user: a launch's receipt opens it, and any other overlay closes it (#1433).
      spread-mode
      (spread/with-spread-mode (assoc spread-mode :layout (:layout options) :leds (merge default-leds (:pad-leds options))
                                      :pad-message pad-message :button-message button-message
                                      :shared-buttons (into (set (:page-buttons spread-mode)) (keys period-buttons))
                                      :period-buttons period-buttons
                                      :shift? #(boolean (staging-shift? options (:controls % %)))
                                      :launch-receipt (:launch-receipt options)
                                      :inner-live? #(let [controls (:controls % %)]
                                                      (and (contains? #{:push/live :push/auto-page} (mode %))
                                                           (nil? (:pad-overlay controls)) (not (:target-picker controls))))
                                      ;; The auto page under it redraws its display and page buttons.
                                      :pad-caches (cond-> [::overlay-sent]
                                                    (:cue-grid options) (conj ::sent)
                                                    step-editor (conj [::steps/steps :sent])
                                                    macro-editor (conj [::macro-draft/draft :sent])
                                                    studio-mode (conj [::studio/studio :sent])
                                                    auto-page (conj [::auto-page/auto :sent] [::auto-page/auto :drawn])
                                                    period-buttons (conj ::period-sent))))
      history-button
      (history/with-navigation (partial history-event options history-button)
                               (partial button-message default-leds (get-in options [:layout :buttons history-button]))
                               (= history-button (:undo-button staging-config)))
      ;; Hold it and touch a parameter encoder: pad velocity drives that parameter (#470).
      velocity-button
      (velocity-target/wrap {:own-key ::velocity-held :sent-key ::velocity-sent
                             :device-id (or (:mapping-id options) (:session-id options))
                             :defaults (select-keys options [:mapping-policy :param-mappings :cue-mappings])
                             :legacy-velocity? (:legacy-velocity? options)
                             :button (fn [{:keys [type control-id pressed?]}]
                                       (when (and (= :button type) (= velocity-button control-id)) (if pressed? :down :up)))
                             :touched (fn [before after {:keys [type control-id pressed?]} model]
                                        (when (and (= :encoder-touch type) pressed?
                                                   (contains? (set (:touches after)) control-id)
                                                   (not (contains? (set (:touches before)) control-id)))
                                          (when-let [param (get-in options [:encoder-bindings control-id :param])]
                                            ;; The launch the encoders edit: the selected one.
                                            (when-let [instance-id (:selected-instance after)]
                                              {:instance-id instance-id :param param}))))
                             :led (partial button-message default-leds (get-in options [:layout :buttons velocity-button]))})
      ;; Outside every pad user: Live mode pads show the cues they launch (#1439).
      (and (not (false? (:factory-buttons? options))) (seq (get-in options [:layout :pads]))
           (not= :mpe (:expression-mode options)) (not (true? (:cue-variation-pads? options)))
           (live-pads/slots-free? (get-in options [:pad-leds :palette]) (get-in options [:cue-grid :leds :palette])))
      (live-pads/with-live-pads {:layout (:layout options)
                                 :live? #(let [controls (:controls % %)]
                                           (and (#{:push/live :push/auto-page} (mode %)) (nil? (:pad-overlay controls))
                                                (not (:target-picker controls)) (not (spread/open? %))))
                                 :painted? #(or (not (#{:push/live :push/auto-page} (mode %))) (some? (:pad-overlay (:controls % %)))
                                                (spread/open? %))
                                 :view auto-page/view})
      ;; Inside the bindings, so a stored or session binding replaces a role.
      (or (seq roles-by-button) (seq idle))
      (roles/with-roles {:roles-by-button roles-by-button :idle idle :layout (:layout options)
                         :palette (:palette (merge default-leds (:pad-leds options)))
                         :save-status (:save-status options)
                         :learning? (get options action-bindings/learning-key)})
      ;; Outermost: a bound button runs its registry action and nothing else.
      ;; The show's stored bindings apply live, so the wrap is always there.
      true
      (-> (action-bindings/wrap {:bindings (or action-bindings {})
                             :kind :push-3 :free? binding-free?
                             :learning? (get options action-bindings/learning-key)
                             ;; Learn's own button ends learn instead of being learned (#1447).
                             :learn-pass (into #{} (keep (fn [[id role]] (when (= :learn role) id))) roles-by-button)
                             :mode mode
                             :button (fn [{:keys [type control-id pressed?]}]
                                       (when (= :button type) [control-id (boolean pressed?)]))})
          ;; CSS-animated buttons, in exact colours through palette slots (#1441).
          (animations/wrap (select-keys options [:layout :button-animations :animation-css :pad-leds :cue-grid]))
          ;; A like/dislike/keep press shows what it counted for and flashes its button (#838).
          (preference-confirm/wrap {:button (fn [{:keys [type control-id pressed?]}] (when (and (= :button type) pressed?) control-id))
                                    :address #(let [a (get-in options [:layout :buttons %])] (if (int? a) {:controller a} a))
                                    :palette (merge (:palette default-leds) (:palette (:pad-leds options)))
                                    :display? (some? (:display options))})
          ;; Outermost: what each button LED shows, whichever layer lit it (#1439).
          (with-led-mirror (into (sorted-set)
                                 (filter #(and (binding-free? %) (not (contains? action-bindings %))
                                               (not= :learn (get roles-by-button %))))
                                 (keys (get-in options [:layout :buttons]))))))))

(def grid-state
  "This session's cue grid state: :mode, :source, :shown and held pads."
  push/grid-state)

(def publish-pending! push/publish-pending!)

(def refresh! push/refresh!)

(defn connect!
  "Open a Push 3 User Mode session with this namespace's parts: the options
  of afterglow.control.devices.push-3/connect! (and devices.repl/open-push-3!)
  plus :cue-grid, :capture-button, :pad-leds, :vector-encoders, an
  optional host :publish!
  (command -> nil, must not wait on the owner) for selections the Push picks
  itself (:dispatch! is used without it) and :capture! for the Capture
  button. Without :schedule! it refreshes every 10 ms (gestures and the
  grid's feedback), and without :midi or :transport it opens the selected
  MIDI ports. A scheduled refresh and each MIDI input publish the outbox
  after they release the session lock; with :schedule! nil call refresh!
  here instead of afterglow session/refresh!."
  [options]
  (when-let [display (:display options)]
    (when-not (and (= :push-3 (:device display)) (= :view (:input display))
                   (every? #(fn? (get display %)) [:open! :render! :close!]))
      (throw (ex-info "Choose a tagged Push 3 display transport" {}))))
  (push/connect-session! options (profile options) viewport 10))

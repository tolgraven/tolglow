(ns tolglow.surface.push-3-roles
  "Push 3 factory buttons and their fixed roles (#1447). Joen: think Ableton
  Live; pads, display buttons and encoders are for customisation, the other
  buttons do something out of the box, lit in a role colour that shows
  their state, and the REPL can still change them.

  - factory-layout names every channel-0 Push 3 button (Ableton's Push MIDI
    map plus the Push 3 extras) in a session's :layout, unless a capture
    already named that address. The codec decodes only buttons named in
    the layout, so before this an uncaptured button (Lock) did nothing,
    and Studio's learn could not see it either.
  - roles are the buttons' default behaviour: :lock toggles blackout, red,
    blinking while blacked out (Joen's pick, #1447); :play starts and pauses
    the transport, green while playing; :stop-clip ends every running
    launch, orange while anything runs; :tap-tempo sets the tempo from
    three or more taps and pulses amber on the beat.
  - with-default-modes gives Session the cue grid, Clip the step editor
    over it and Browse the Studio mode when the session sets none of them
    (false turns one off) and the buttons are free. :button-roles {id role-or-false} on the
    session replaces or turns off a default; a button an action binding
    (#1326) or another part takes is not given its role.

  Record (CC 86) records: the first press remembers what runs and blinks
  red, the second saves the launches that started since and still run as
  a composition macro, \"Push recording N\" (Joen's pick, #1447), and
  flashes green when saved, red when refused.

  Learn (CC 81) arms Studio's learn, blinking white: the next free button
  pressed opens Studio's palette to pick the action it runs; a second press
  ends learn (Joen's pick, #1447).

  Save (CC 82) saves the show again where it was last saved by hand,
  through the show's {:op :show/save}; it shows green for save-flash-ms
  when saved and red when refused (no save yet, or a write error).

  Role buttons light in their role colour, the palette entry nearest it
  (:pad-leds :palette); other buttons no part uses get the backlight, a
  dim blue written into palette slot backlight-slot at connect (#1439), so
  the operator sees the surface."
  (:require [tolglow.surface.action-bindings :as action-bindings]
            [tolglow.surface.push :as push]
            [taoensso.timbre :as timbre]))

(def factory-buttons
  "Push 3 User Mode button CCs on channel 0 by name: Ableton's Push 2 MIDI
  map with the Push 3 extras (New moved to CC 92; Capture, Sets, Learn,
  Save, Lock, Add, Swap, Volume and Pan-Send are Push 3 only). Scene 1 is
  the top scene button. Display buttons are :upper-1..8 and :lower-1..8.
  Unverified per button on hardware beyond the extras listed in #1439."
  (merge {:tap-tempo 3 :metronome 9 :master 28 :stop-clip 29 :setup 30 :layout 31 :add 32 :swap 33
          :convert 35 :left 44 :right 45 :up 46 :down 47 :select 48 :shift 49 :note 50 :session 51
          :octave-down 54 :octave-up 55 :repeat 56 :accent 57 :scale 58 :user 59 :mute 60 :solo 61
          :page-left 62 :page-right 63 :capture 65 :sets 80 :learn 81 :save 82 :lock 83 :play 85 :record 86
          :duplicate 88 :automate 89 :fixed-length 90 :new 92 :device 110 :browse 111 :mix 112 :clip 113
          :volume 114 :pan-send 115 :quantize 116 :double-loop 117 :delete 118 :undo 119}
         (into {} (for [i (range 8)] [(keyword (str "scene-" (inc i))) (- 43 i)]))
         (into {} (for [i (range 8)] [(keyword (str "lower-" (inc i))) (+ 20 i)]))
         (into {} (for [i (range 8)] [(keyword (str "upper-" (inc i))) (+ 102 i)]))))

(defn factory-layout
  "layout with every factory button it lacks: a name already in it, or an
  address it already captures (under any name, buttons or encoders), keeps
  the capture."
  [layout]
  (let [layout (if (map? layout) layout {})
        taken (into #{} (comp (mapcat vals) (filter map?)) [(:buttons layout) (:encoders layout)])]
    (reduce (fn [layout [id cc]]
              (let [address {:channel 0 :controller cc}]
                (if (or (contains? (:buttons layout) id) (contains? taken address))
                  layout
                  (assoc-in layout [:buttons id] address))))
            layout (sort-by key factory-buttons))))

(def colors
  "Role colours [r g b], 0-1."
  {:danger [1 0 0] :transport [0 1 0]})

(def backlight-slot
  "The Push 3 palette slot the backlight uses (#1439, Joen approved 121)."
  121)

(def backlight-rgbw
  "The backlight's 8-bit [r g b w]: dim Bruvbox blue, #7692ab at about a
  sixth, as tried on naut."
  [20 25 30 12])

(defn palette-write
  "SysEx messages that write [r g b w] (0-255) into Push 3 palette slot
  index and apply the palette (the Push 2/3 MIDI interface: command 0x03,
  then 0x05)."
  [index rgbw]
  [(into [0xf0 0x00 0x21 0x1d 0x01 0x01 0x03 index]
         (concat (mapcat (fn [v] [(bit-and v 0x7f) (bit-shift-right v 7)]) rgbw) [0xf7]))
   [0xf0 0x00 0x21 0x1d 0x01 0x01 0x05 0xf7]])

(def roles
  "Each role: :command (model -> owner command or nil) or :commands (model
  -> owner commands) on press, :on?
  (model -> on) read at :path, :blink? (model -> blinking), :color while on and
  :off-color otherwise. The default palette has few entries, so a dim role
  colour falls on grey: Lock stays red and blinks while blacked out; Play
  is grey until it plays, as in Live; Stop Clip is orange while anything
  runs and ends every running launch (each releases as it was authored)."
  {:blackout {:color (:danger colors) :off-color (:danger colors)
              :command (fn [model] {:op :blackout/set :value (not (:blackout? model))})
              :on? :blackout? :blink? :blackout? :path [:blackout?]}
   :release-all {:color [1 0.3 0] :off-color (mapv #(* 0.35 %) [1 0.3 0])
                 :commands (fn [model]
                             (into [] (keep (fn [[id instance]]
                                              (when-not (= :releasing (:phase instance)) {:op :instance/end :instance-id id})))
                                   (sort-by key (:instances model))))
                 :on? #(boolean (some (fn [i] (not= :releasing (:phase i))) (vals (:instances %))))}
   :tap-tempo {:color [1 0.6 0] :off-color (mapv #(* 0.35 %) [1 0.6 0]) :tap? true}
   :record {:color [1 0 0] :off-color (mapv #(* 0.35 %) [1 0 0]) :saved-color [0 1 0] :record? true}
   :learn {:color [1 1 1] :off-color (mapv #(* 0.35 %) [1 1 1]) :learn? true}
   :save {:color [0 1 0] :off-color (mapv #(* 0.35 %) [0 1 0]) :saved? true
          :command (fn [_] {:op :show/save})}
   :transport {:color (:transport colors) :off-color (mapv #(* 0.35 %) (:transport colors))
               :command (fn [model] {:op :transport/set :transport {:playing? (not (get-in model [:transport :playing?]))}})
               :on? #(boolean (get-in % [:transport :playing?])) :path [:transport :playing?]}})

(def default-roles
  "Factory button -> role."
  {:lock :blackout :play :transport :stop-clip :release-all :tap-tempo :tap-tempo :save :save :record :record :learn :learn})

(def save-flash-ms
  "How long Save shows its result: green when saved, red when refused."
  1000)

(def tap-window-ms
  "Taps further apart than this start a new count."
  2000)

(defn tap
  "[taps bpm] after a tap at time-ms: the recent taps (the last four within
  tap-window-ms of each other) and, from the third tap on, their tempo
  rounded to 0.1 BPM, else nil."
  [taps time-ms]
  (let [recent (if (and (seq taps) (< (- time-ms (peek taps)) tap-window-ms)) taps [])
        taps (vec (take-last 4 (conj recent time-ms)))
        n (dec (count taps))]
    [taps (when (>= n 2)
            (let [bpm (/ 60000.0 (/ (- (peek taps) (first taps)) n))]
              (when (<= 20 bpm 300) (/ (Math/round (* 10 bpm)) 10.0))))]))

(def blink-ms
  "Half a blink period."
  250)

(defn validate-button-roles!
  "button-roles, or throws: a map of button IDs to a role of roles or false."
  [button-roles]
  (when-not (or (nil? button-roles)
                (and (map? button-roles)
                     (every? (fn [[id role]] (and (keyword? id) (or (false? role) (contains? roles role)))) button-roles)))
    (throw (ex-info (str "Push 3 :button-roles maps button IDs to " (vec (sort (keys roles))) " or false")
                    {:push-3/error :invalid-button-roles :button-roles button-roles})))
  button-roles)

(defn session-roles
  "{button role} for a session: default-roles with :button-roles merged
  over (false turns a default off), on captured buttons free? allows. None
  with :factory-buttons? false."
  [{:keys [button-roles layout factory-buttons?]} free?]
  (if (false? factory-buttons?)
    {}
    (into {} (filter (fn [[id role]] (and role (contains? roles role) (contains? (:buttons layout) id) (free? id))))
          (merge default-roles (validate-button-roles! button-roles)))))

(defn- stored-bindings
  "The buttons the show's stored Push 3 bindings take, which replace roles."
  [model]
  (get-in model (conj action-bindings/settings-path :push-3)))

(defn- live-instances
  "IDs of the model's instances not releasing, sorted, without a
  composition run's slot launches: recording one would copy the run."
  [model]
  (into (sorted-set)
        (keep (fn [[id instance]]
                (when-not (or (= :releasing (:phase instance)) (= :composition (get-in instance [:source :adapter]))) id)))
        (:instances model)))

(defn- role-input [{:keys [roles-by-button]} underlying state {:keys [type control-id pressed?] :as event} model envelope]
  (if-let [role (when (= :button type) (some->> (get roles-by-button control-id) (get roles)))]
    (cond
      (not pressed?) {:state state :commands []}
      (:commands role) {:state state :commands (push/fence model ((:commands role) model))}
      (:learn? role)
      ;; Learn arms a pick for the next free control, or ends the pick it armed (the show decides).
      {:state state :commands (push/fence model [{:op :controllers/learn-toggle}])}
      (:record? role)
      ;; The first press remembers what runs; the second saves what started since.
      (if-let [before (get-in state [::recording control-id])]
        (let [recorded (vec (remove before (live-instances model)))]
          {:state (update state ::recording dissoc control-id)
           :commands (if (seq recorded) (push/fence model [{:op :composition/record :instance-ids recorded}]) [])})
        {:state (assoc-in state [::recording control-id] (live-instances model)) :commands []})
      (:tap? role)
      (let [[taps bpm] (tap (get-in state [::taps control-id] []) (:time-ms envelope 0))]
        {:state (assoc-in state [::taps control-id] taps)
         :commands (if bpm (push/fence model [{:op :transport/set :transport {:bpm bpm}}]) [])})
      (nil? (:path role)) {:state state :commands (if-let [c ((:command role) model)] (push/fence model [c]) [])}
      :else
      ;; A second press before the owner applied the first toggles from what the first asked for.
      (let [[asked asked-for] (get-in state [::asked control-id])
            on? (boolean ((:on? role) model))
            current (if (and (some? asked) (not= on? asked) (= asked-for on?)) asked on?)
            command ((:command role) (assoc-in model (:path role) current))]
        {:state (assoc-in state [::asked control-id] [(not current) current])
         :commands (if command (push/fence model [command]) [])}))
    (underlying state event model envelope)))

(defn- role-value
  "The palette value role's button shows now."
  [palette role model time saved recording? learning?]
  (let [{:keys [status at]} (when (or (:saved? role) (:record? role)) saved)
        result (when (and status at time (< (- time at) save-flash-ms)) status)
        on? (if (:tap? role)
              ;; A pulse at the show's tempo, the first fifth of each beat.
              (let [bpm (get-in model [:transport :bpm])]
                (and (number? bpm) (pos? bpm) (< (mod (/ (* (double (or time 0)) bpm) 60000.0) 1.0) 0.2)))
              (or recording? (and (:learn? role) learning?) (boolean ((:on? role (constantly false)) model))))
        blink? (or recording? (and (:learn? role) learning?) (boolean ((:blink? role (constantly false)) model)))
        dark? (and blink? (odd? (quot (long (or time 0)) blink-ms)))]
    (cond
      dark? 0
      (= :accepted result) (push/nearest-palette-index palette (:saved-color role (:color role)))
      result (push/nearest-palette-index palette (:danger colors))
      on? (push/nearest-palette-index palette (:color role))
      :else (push/nearest-palette-index palette (:off-color role (:color role))))))

(defn- role-feedback [{:keys [roles-by-button idle layout palette save-status] :as options} underlying state model envelope]
  (let [base (or (when underlying (underlying state model envelope)) {:state state})
        current (:state base state)
        ;; A Record result flashes from the first frame after its receipt.
        current (if (and (::record-result current) (nil? (:at (::record-result current))))
                  (assoc-in current [::record-result :at] (:time-ms envelope 0))
                  current)
        sent (::sent state {})
        message (fn [id value] (let [{:keys [channel controller]} (get-in layout [:buttons id])]
                                 [(bit-or 0xb0 (or channel 0)) controller value]))
        idle-value backlight-slot
        ;; The backlight slot is written once per connection, before any button uses it.
        palette-messages (when-not (::palette-written state) (palette-write backlight-slot backlight-rgbw))
        stored (stored-bindings model)
        ;; A stored binding replaces a role; its button shows the backlight.
        bound (filter #(contains? stored %) (keys roles-by-button))
        desired (into {} (filter (comp peek val))
                      (merge (into {} (map (fn [id] [id (message id idle-value)])) (concat idle bound))
                             (into {} (keep (fn [[id role]]
                                              (when-not (contains? stored id)
                                                [id (message id (role-value palette (get roles role) model (:time-ms envelope)
                                                                   (if (:record? (get roles role))
                                                                     (::record-result current)
                                                                     (when save-status (save-status)))
                                                                   (contains? (::recording state) id)
                                                                   (when-let [f (:learning? options)] (f (:time-ms envelope)))))])))
                                   roles-by-button)))
        ready? (and (:ready? current true) (nil? (:fault current)))
        messages (when ready? (mapv val (filter (fn [[id m]] (not= m (get sent id))) (sort-by key desired))))]
    (-> base
        (assoc :state (cond-> (assoc current ::sent (if ready? (merge sent desired) sent)
                                     ;; Studio's mirror shows blinking buttons steady (#1439).
                                     ::blinking (into #{} (keep (fn [[id role]]
                                                                  (let [r (get roles role)]
                                                                    (when (or (contains? (::recording state) id)
                                                                              (and (:learn? r) (:learning? options) ((:learning? options) (:time-ms envelope)))
                                                                              ((:blink? r (constantly false)) model))
                                                                      id))))
                                                       roles-by-button))
                        ready? (assoc ::palette-written true)))
        (update :midi (fnil into []) (concat (when ready? palette-messages) messages)))))

(defn- role-ack
  "Record's receipt: flash the result, and log what was left out."
  [underlying state command receipt]
  (if (= :composition/record (:op command))
    (let [status (if (#{:accepted :pending} (:status receipt)) :accepted :rejected)]
      (if (= :accepted status)
        (when (seq (:ended receipt)) (timbre/info "Push recording left out ended launches" (select-keys receipt [:id :ended])))
        (timbre/warn "Push recording was not saved" (select-keys receipt [:status :code :message])))
      {:state (assoc state ::record-result {:status status}) :commands []})
    (if underlying (underlying state command receipt) {:state state :commands []})))

(defn- role-stop [_ state result disconnected?]
  (let [dark (keep (fn [[_ [status controller value]]] (when-not (zero? value) [status controller 0]))
                   (sort-by key (::sent state)))]
    (cond-> (update result :state dissoc ::sent ::asked ::palette-written ::taps ::recording ::record-result ::blinking)
      (not disconnected?) (update :midi (fnil into []) dark))))

(def own-keys
  "The state keys of the role LEDs sent, the toggles asked for and whether
  the backlight slot is written."
  [::sent ::asked ::palette-written ::taps ::recording ::record-result ::blinking])

(defn with-roles
  "Wrap a Push 3 profile with factory roles. options: :roles-by-button
  (session-roles), :idle (buttons to backlight), :layout, :palette and
  :save-status (-> the show's last Push save {:status :at}, or nil) and
  :learning? (time-ms -> whether Studio's learn is on)."
  [profile options]
  (let [{:keys [input feedback stop ack]} profile]
    (assoc profile
           :input (partial role-input options input)
           :feedback (partial role-feedback options feedback)
           :ack (partial role-ack ack)
           :stop (push/guarded-stop stop (partial role-stop options) #(dissoc % ::sent ::asked ::palette-written ::taps ::recording ::record-result ::blinking)))))

(defn button-at
  "The layout's name for the button at channel-0 CC cc, or nil."
  [layout cc]
  (some (fn [[id address]] (when (= {:channel 0 :controller cc} address) id)) (sort-by key (:buttons layout))))

(defn- taken-buttons
  "Buttons a session already gives to a part or binding, which the
  defaults leave alone."
  [{:keys [capture-button period-button period-buttons velocity-button studio-mode vector-encoders
           staged-cue-launch pad-overlay action-bindings history-button cue-grid step-editor macro-editor auto-page
           spread-mode button-roles button-bindings temporary-encoder-modifier]} stored]
  (into #{} (filter keyword?)
        (concat [capture-button period-button velocity-button history-button (:host-button pad-overlay)
                 temporary-encoder-modifier (when (map? studio-mode) (:button studio-mode))]
                ;; A role or Afterglow binding the session sets by hand wins over a default mode.
                (keep (fn [[id role]] (when role id)) button-roles)
                (when (map? button-bindings) (keys button-bindings))
                (when (map? step-editor) (concat (vals (dissoc step-editor :page-buttons :sequence-id :duration-encoder))
                                                 (:page-buttons step-editor)))
                (when (map? macro-editor) (vals macro-editor))
                (when (map? auto-page) (concat [(:button auto-page)] (:filter-buttons auto-page)
                                               (:type-buttons auto-page) (:page-buttons auto-page)))
                (when (map? studio-mode) (:view-buttons studio-mode))
                (when (map? spread-mode) [(:button spread-mode)])
                (keys period-buttons) (:buttons vector-encoders)
                (when (map? staged-cue-launch) (vals staged-cue-launch))
                (keys (:buttons cue-grid)) (keys action-bindings) (keys stored))))

(defn with-default-modes
  "options with the factory mode buttons (#1447) where the session leaves
  them out and they validate: beside no other pad user, Session opens the
  cue grid in Select and Duplicate in Reorder (as Afterglow's Push 2 grid),
  Page Left/Right page it; Browse opens the Studio mode, the upper display
  row switching its views, and User the User page of Learn-bound pads. A
  button the session gives to another part, or
  that the show's stored bindings (stored, {button binding}) take, is left
  out. Clip opens the step editor over the grid: Mute, Delete and
  Duplicate held edit steps, Page Left/Right page them, all left to the grid
  and effect selection while it is closed. Sets opens the auto page
  (#1437): upper row 1-6 pick the filter, 7-8 step the type, Page
  Left/Right page. Fixed Length turns on spread mode (#1433), Page
  Left/Right paging its rows. validate maps :cue-grid, :step-editor,
  :studio-mode, :auto-page and :spread-mode to fns that throw ex-info on options they refuse; a part
  without one is not defaulted."
  ([options validate] (with-default-modes options validate nil))
  ([options validate stored]
   (if (or (false? (:factory-buttons? options)) (not (map? (:layout options))))
     options
     (let [enabled? #(let [v (get options %)] (and (some? v) (not (false? v))))
           at (fn [taken cc] (let [id (button-at (:layout options) cc)] (when-not (contains? taken id) id)))
           attempt (fn [opts k v]
                     (try ((get validate k) (assoc opts k v)) (assoc opts k v)
                          (catch clojure.lang.ExceptionInfo _ nil)))
           taken (taken-buttons options stored)
           grid (when-let [select (at taken 51)]
                  {:buttons (into {select :cue-grid/select}
                                  (keep (fn [[cc action]] (when-let [id (at taken cc)] [id action])))
                                  [[88 :cue-grid/reorder] [62 :cue-grid/page-up] [63 :cue-grid/page-down]])})
           ;; Only beside no other pad user: those own the pads (or, staging, their launches) themselves.
           others? (or (some enabled? [:macro-editor :step-editor :staged-cue-launch]) (true? (:cue-variation-pads? options)))
           options (if (or (contains? options :cue-grid) (nil? grid) others?)
                     options
                     (or (attempt options :cue-grid grid) options))
           ;; Clip opens the step editor over the grid (#1447): Mute, Delete and Duplicate held,
           ;; Page Left/Right paging, all left to the grid while it is closed.
           taken (taken-buttons options stored)
           shared (set (keys (get-in options [:cue-grid :buttons])))
           free (fn [cc] (let [id (button-at (:layout options) cc)]
                           (when (and id (or (contains? shared id) (not (contains? taken id)))
                                      (not (contains? (:button-bindings options) id))
                                      (not= id (:temporary-encoder-modifier options)))
                             id)))
           steps (when-let [clip (at taken 113)]
                   (when-let [mute (at taken 60)]
                     (cond-> {:button clip :mute-button mute}
                       (free 118) (assoc :delete-button (free 118))
                       (free 88) (assoc :copy-button (free 88))
                       (and (free 62) (free 63)) (assoc :page-buttons [(free 62) (free 63)]))))
           options (if (or (contains? options :step-editor) (nil? steps)
                           (some enabled? [:macro-editor :staged-cue-launch]) (true? (:cue-variation-pads? options))
                           (not (contains? validate :step-editor)))
                     options
                     (or (attempt options :step-editor steps) options))
           taken (taken-buttons options stored)
           browse (at taken 111)
           views (into [] (keep (partial at taken)) (range 102 110))
           ;; User opens the User page of pads bound from Learn (#1447).
           user (at taken 59)
           with-user #(cond-> % user (assoc :user-button user))
           options (if (or (contains? options :studio-mode) (nil? browse))
                     options
                     (or (when (= 8 (count views)) (attempt options :studio-mode (with-user {:button browse :view-buttons views})))
                         (when (= 8 (count views)) (attempt options :studio-mode {:button browse :view-buttons views}))
                         (attempt options :studio-mode (with-user {:button browse}))
                         (attempt options :studio-mode {:button browse})
                         options))
           ;; Sets opens the auto page (#1437): upper row 1-6 filter, 7-8 step the type, Page Left/Right page;
           ;; it takes the display rows and paging only while open, so it shares them.
           taken (taken-buttons options stored)
           shared (into (set (keys (get-in options [:cue-grid :buttons])))
                        (concat (when (map? (:step-editor options)) (:page-buttons (:step-editor options)))
                                (when (map? (:studio-mode options)) (:view-buttons (:studio-mode options)))))
           usable (fn [cc] (let [id (button-at (:layout options) cc)]
                             (when (and id (or (contains? shared id) (not (contains? taken id)))
                                        (not (contains? (:button-bindings options) id))
                                        (not= id (:temporary-encoder-modifier options)))
                               id)))
           pick (fn [ccs] (let [ids (mapv usable ccs)] (when (every? some? ids) ids)))
           auto (when-let [sets (at taken 80)]
                  (cond-> {:button sets}
                    (pick (range 102 108)) (assoc :filter-buttons (pick (range 102 108)))
                    (pick [108 109]) (assoc :type-buttons (pick [108 109]))
                    (pick [62 63]) (assoc :page-buttons (pick [62 63]))))
           options (if (or (contains? options :auto-page) (nil? auto) (not (contains? validate :auto-page))
                           (true? (:cue-variation-pads? options)))
                     options
                     (or (attempt options :auto-page auto) options))
           ;; Fixed Length turns on spread mode (#1433): a launch opens its parameter
           ;; and run-length pads; Page Left/Right page them, shared while it is closed.
           taken (taken-buttons options stored)
           spread (when-let [fixed (at taken 90)]
                    (cond-> {:button fixed}
                      (pick [62 63]) (assoc :page-buttons (pick [62 63]))))]
       ;; A staged launch fires later through its own command, which spread mode does not follow.
       (if (or (contains? options :spread-mode) (nil? spread) (not (contains? validate :spread-mode))
               (some enabled? [:staged-cue-launch]))
         options
         (or (attempt options :spread-mode spread) options))))))

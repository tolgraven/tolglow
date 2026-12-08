(ns tolglow.surface.push-studio
  "Push Studio mode (#1415), on Push 3 and Push 2: the pads and view
  buttons drive Studio.
  Open it with :button (or the registry action :push/open-studio). While
  open:

  - :view-buttons (up to 8 captured buttons, usually the upper display
    row) switch Studio's views in navigation order; the current view's
    button is lit.
  - Each pad is one action, from the top-left pad. With a Studio tab
    claiming Push intents (tolglow.show/studio-claim!), the pads follow its
    report: the actions of the view it shows, in palette order. Without
    one, they are the owner-command actions offered on :push that need no
    arguments, in registry order.
  - An owner-command action runs through the device's command path, as
    action bindings do; a Studio action becomes {:op :studio/intent} for
    the claiming tab to run.

  Pads light in their category's colour; unavailable ones are dark. When
  the tab refuses a pad's action (its ack), the pads showing that action
  flash red for flash-ms and the display shows why.
  Closing gives the pads back to the layers below. Every other control
  passes through while the mode is open.

  The User page (#1447, Push 3 :user-button) is the same overlay showing
  the pads the show's stored bindings name (:pad-1, top left, to :pad-64,
  from :user-actions model -> 64 actions or nils) instead of Studio's;
  only one page is open at a time. While Studio learns (:learning?), a pad
  pressed on the User page is learned instead of run, so Studio's palette
  binds it. On the User page a bound track knob (:knob-names, :user-knobs
  model -> {:knob-N-right action :knob-N-left action}) runs its action for
  that direction once per knob-ticks; an unbound one keeps its parameter.
  While Studio learns, a turned knob is learned as :knob-N-right or
  :knob-N-left."
  (:require [clojure.string]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.page-routes :as page-routes]
            [tolglow.surface.pad-takeover :as takeover]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :studio-mode: :button opens and closes it, the optional
  :view-buttons switch views, and the optional :user-button (Push 3 only)
  opens the User page. The show adds :report, a fn returning the
  claiming tab's report, and :refusal, a fn returning the last intent the
  tab refused, {:seq :action :message}, or nil."
  #{:button :view-buttons :report :refusal :user-button})

(def knob-ticks
  "Encoder ticks per action a User page knob runs (Joen: one action per
  direction): a short turn runs one."
  8)

(def flash-ms
  "How long pads flash after Studio refuses their action."
  800)

(def ^:private refused-color [1 0 0])

(def view-actions
  "The view actions the view buttons run, in Studio's navigation order."
  (mapv #(keyword "view" (name (:route %))) page-routes/navigation))

(def category-colors
  "Pad colours by registry category."
  {:show [1 0.35 0] :push [0 0.55 1] :perform [1 0 0.6] :macro [0.6 1 0] :studio [0.5 0.5 0.5]
   :view [0 1 0.8] :develop [0.6 0 1]})

(def initial-state {:open? false :page :studio :takeover takeover/initial :sent {}})

(def ^:private pad-action-list
  (delay (filterv (fn [action]
             (and (actions/allowed? action :push)
                  ;; Already open; the other Push overlays stay, to switch to.
                  (not= :push/open-studio (:id action))
                  (not (:error (actions/device-command (:id action) :push)))))
           actions/actions)))

(defn- mode-reachable?
  "Whether action id can run on a Push with modes (a set, or nil for any):
  a Push overlay action needs its overlay there."
  [modes id]
  (let [{:keys [op mode]} (actions/device-command id :push)]
    (or (nil? modes) (not= :push/mode-set op) (= :push/live mode) (contains? modes mode))))

(def ^:private pad-actions-for
  (memoize (fn [modes] (filterv #(mode-reachable? modes (:id %)) @pad-action-list))))

(defn pad-actions
  "The actions the pads show, in order: owner-command actions offered on
  :push that need no arguments, without the Push overlays a Push with modes
  (a set of tolglow.studio.actions/modes ids) lacks. The registry is static,
  so each list is built once."
  ([] (pad-actions nil))
  ([modes] (pad-actions-for modes)))

(defn pad-index
  "The action index of pad [x y] (bottom origin) on an 8×8 grid: rows from
  the top, left to right."
  [[x y]]
  (+ x (* 8 (- 7 y))))

(defn- runnable? [modes {:keys [id]}]
  (let [action (actions/by-id id)]
    (and action (actions/allowed? action :push)
         (or (not (:command action))
             (and (not (:error (actions/device-command id :push))) (mode-reachable? modes id))))))

(def ^:private shown-cache
  "[[report modes] actions] of the last report filtered: it changes only
  when the tab reports again, and feedback reads it every frame."
  (atom [nil []]))

(defn shown-actions
  "The pads' actions for report (the claiming tab's, or nil) on a Push with
  modes (nil: any): the report's actions that can run there, else
  pad-actions."
  ([report] (shown-actions report nil))
  ([report modes]
   (if (seq (:actions report))
     (let [[[cached cached-modes] actions] @shown-cache]
       (if (and (identical? cached report) (= cached-modes modes))
         actions
         (let [actions (filterv (partial runnable? modes) (:actions report))]
           (reset! shown-cache [[report modes] actions])
           actions)))
     (pad-actions modes))))

(defn pad-action
  "The action under pad xy, or nil."
  ([xy] (pad-action nil xy))
  ([report xy] (get (shown-actions report) (pad-index xy))))

(defn- user-runnable?
  "Whether a User page pad's {:id :target} can run on a Push with modes."
  [modes {:keys [id target]}]
  (let [action (actions/by-id id)]
    (and action (actions/allowed? action :push)
         (or (not (:command action))
             (and (not (:error (actions/device-command (or target id) :push))) (mode-reachable? modes id))))))

(defn- page-actions
  "The pads' actions on the open page: the User page's from user-actions
  (those this Push can run; nil for the rest), else Studio's."
  [studio user-actions model report modes]
  (if (and (= :user (:page studio)) user-actions)
    (mapv #(when (and % (user-runnable? modes %)) %) (user-actions model))
    (shown-actions report modes)))

(defn display-overlay
  "The display's :pad-overlay while the mode is open: the views over the
  view buttons (the current one marked), and the first 8 pad actions, the
  top pad row, by title and category colour. refused is the message of an
  action Studio just refused, shown while its pads flash."
  ([report shown] (display-overlay report shown nil))
  ([report shown refused]
   (let [current (some->> (:view report) name (keyword "view"))
         titles (into {} (map (juxt :id :title)) (filter #(= :view (:category %)) actions/actions))]
     (cond-> {:layout :studio :title "Studio" :claimed? (some? report) :count (count shown)
              :views (mapv (fn [id] {:id id :label (some-> (get titles id) (clojure.string/replace #"^Go to " ""))
                                    :current? (= id current)})
                           view-actions)
              :actions (mapv (fn [{:keys [id title category available?] :as action}]
                               ;; An empty User page pad keeps its slot, so labels stay over their pads.
                               (if (nil? action)
                                 {:available? false}
                                 {:id id :title (or title (:title (actions/by-id id)) (name id))
                                  :color (get category-colors category) :available? (not (false? available?))}))
                             (take 8 shown))}
       (some? refused) (assoc :refused refused)))))

(defn- run-command
  "The command a Push press of target (an action id, or [id args]) sends:
  its owner command, or a Studio intent."
  [target session-id]
  (let [id (if (vector? target) (first target) target)
        action (actions/by-id id)]
    (if (:command action)
      (let [command (actions/device-command target :push)]
        (when-not (:error command)
          ;; A Push overlay pad switches this Push only.
          (cond-> command (and session-id (= :push/mode-set (:op command))) (assoc :session-id session-id))))
      {:op :studio/intent :action id})))

(defn track-refusal
  "studio after this frame's refusal (the :refusal option's value): a new
  one, seen while open, flashes its action until flash-ms after time. The
  first frame only records what was refused before."
  [studio refusal open? time]
  (let [seq (:seq refusal)
        new? (and (contains? studio :refusal-seq) (some? seq) (not= seq (:refusal-seq studio)))
        expired? (or (not open?) (and time (>= time (get-in studio [:flash :until] 0))))]
    (cond-> (assoc studio :refusal-seq seq)
      expired? (dissoc :flash)
      (and new? open? time) (assoc :flash {:action (:action refusal) :until (+ time flash-ms)
                                           :message (or (:message refusal) "Studio refused it")}))))

(defn- flashing? [studio id] (and id (= id (get-in studio [:flash :action]))))

(def ^:private learned-knob-ms
  "After a knob is learned, the rest of that turn is swallowed until it
  rests this long (or is let go), so naming a knob moves nothing."
  800)

(defn- knob-input
  "A User page knob turn or touch, or nil to pass it on: learned while
  Studio learns, else its direction's action once per knob-ticks, at most
  4 per message (a wild spin drops the rest rather than fire a burst). A
  direction with no binding, and a knob with none, keep the parameter
  below. A touch is swallowed only when this page took its press."
  [{:keys [knob-names user-knobs learning? session-id modes]} state {:keys [type control-id delta pressed?]} model envelope]
  (when-let [knob (get knob-names control-id)]
    (let [studio (::studio state)
          time (:time-ms envelope 0)
          right (keyword (str (name knob) "-right"))
          left (keyword (str (name knob) "-left"))
          bound (when user-knobs
                  (into {} (filter (fn [[_ action]] (user-runnable? modes action)))
                        (select-keys (user-knobs model) [right left])))
          turn? (and (= :encoder type) (number? delta) (not (zero? delta)))
          direction (when turn? (if (pos? delta) right left))
          {learned :knob until :until} (:learned-knob studio)
          resting? (and (= learned knob) turn? (< time until))
          learn? (and turn? learning? (learning? time))]
      (cond
        (and (= :encoder-touch type) (not pressed?))
        (when (contains? (:knob-touched studio) knob)
          {:state (update state ::studio #(-> % (update :knob-touched disj knob) (dissoc :learned-knob))) :commands []})

        resting? {:state (assoc-in state [::studio :learned-knob :until] (+ time learned-knob-ms)) :commands []}

        learn?
        {:state (update state ::studio #(-> % (dissoc :knob-ticks) (assoc :learned-knob {:knob knob :until (+ time learned-knob-ms)})))
         :commands (push/fence model [{:op :controllers/learned :device-kind :push-3 :control direction}])}

        (empty? bound) nil

        (= :encoder-touch type)
        {:state (update state ::studio #(-> % (update :knob-ticks dissoc knob) (update :knob-touched (fnil conj #{}) knob)))
         :commands []}

        (and turn? (get bound direction))
        (let [[was ticks] (get-in studio [:knob-ticks knob])
              ticks (+ (if (= was direction) ticks 0) (Math/abs (long delta)))
              runs (quot ticks knob-ticks)
              action (get bound direction)
              command (when (pos? runs) (run-command (or (:target action) (:id action)) session-id))]
          {:state (assoc-in state [::studio :knob-ticks knob] [direction (mod ticks knob-ticks)])
           :commands (if command (push/fence model (vec (repeat (min runs 4) command))) [])})

        :else nil))))

(defn- studio-input [{:keys [button view-buttons session-id report modes user-button user-actions learning?] :as options}
                     underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        studio (::studio state)
        open? (:open? studio)
        page (:page studio :studio)
        page-button (when (= :button type)
                      (cond (and button (= button control-id)) :studio
                            (and user-button (= user-button control-id)) :user))
        own-button? (some? page-button)
        view-index (when (and open? (= :studio page) (= :button type))
                     (first (keep-indexed #(when (= %2 control-id) %1) view-buttons)))
        knob-result (when (and (#{:encoder :encoder-touch} type)
                               (or (and open? (= :user page))
                                   ;; A knob touched on the User page keeps its release.
                                   (and (= :encoder-touch type) (not pressed?)
                                        (contains? (:knob-touched studio) (get (:knob-names options) control-id)))))
                      (knob-input options state event model envelope))
        [route takeover] (takeover/route (:takeover studio) open? event)
        below (fn [studio]
                (let [result (or (underlying state event model envelope) {:state state})]
                  ;; Only this overlay writes ::studio; keep it whatever the layers below return.
                  (cond-> result (contains? result :state) (assoc-in [:state ::studio] studio))))]
    (cond
      (and own-button? (not pressed?)) {:state state :commands []}

      (some? view-index)
      {:state state
       :commands (if-let [view (and pressed? (get view-actions view-index))]
                   (push/fence model [{:op :studio/intent :action view}])
                   [])}

      own-button?
      {:state (cond
                ;; The open page's button closes it; the other page's switches to it.
                (and open? (= page page-button)) (update state ::studio #(-> % (assoc :open? false) (dissoc :knob-ticks)))
                open? (update state ::studio #(-> % (assoc :page page-button :shown nil) (dissoc :knob-ticks)))
                ;; Pads already down when the mode opens stay with the layers below.
                :else (update state ::studio #(-> % (assoc :open? true :page page-button :shown nil) (dissoc :knob-ticks)
                                                  (update :takeover takeover/opened))))
       :commands []}

      ;; The User page's knobs (#1447).
      knob-result knob-result

      (= :below route) (below (assoc studio :takeover takeover))

      (= :swallow route) {:state (assoc-in state [::studio :takeover] takeover) :commands []}

      (= :mine route)
      (let [;; The actions the pads showed at the last frame, so a press runs what its LED shows.
            shown (or (:shown studio) (page-actions studio user-actions model (when report (report)) modes))
            press? (and (= :pad type) pressed?)
            ;; Learning on the User page: the pad is named for Studio to bind, and runs nothing.
            learn? (and press? (= :user page) learning? (learning? (:time-ms envelope)))
            action (when press? (get shown (pad-index control-id)))
            command (cond learn? {:op :controllers/learned :device-kind :push-3
                                  :control (keyword (str "pad-" (inc (pad-index control-id))))}
                          (and action (:available? action true)) (run-command (or (:target action) (:id action)) session-id))]
        {:state (assoc-in state [::studio :takeover] takeover)
         :commands (if command (push/fence model [command]) [])})

      :else (below studio))))

(defn- knob-labels
  "The User page display's eight knob labels, knob 1 first: the titles of
  its left and right actions that can run here, for knobs the layout
  captured."
  [user-knobs knob-names modes model]
  (let [bound (if user-knobs (user-knobs model) {})
        captured (set (vals knob-names))]
    (mapv (fn [n]
            (let [knob (keyword (str "knob-" n))
                  title #(let [action (get bound (keyword (str "knob-" n "-" %)))]
                           (when (and action (user-runnable? modes action)) (:title action)))
                  titles (when (contains? captured knob) (remove nil? [(title "left") (title "right")]))]
              {:id knob :label (when (seq titles) (clojure.string/join " / " titles))}))
          (range 1 9))))

(defn- studio-feedback [{:keys [layout leds button view-buttons report refusal modes pad-message button-message pad-caches
                                user-button user-actions user-knobs knob-names]}
                        underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        open? (get-in state [::studio :open?])
        studio (cond-> (::studio state) refusal (track-refusal (refusal) open? (:time-ms envelope)))
        sent (:sent studio {})
        user? (= :user (get-in state [::studio :page]))
        report (when (and open? report) (report))
        shown (when open? (page-actions (::studio state) user-actions model report modes))
        current-view (some->> (:view report) name (keyword "view"))
        intent (fn [xy]
                 (when-let [action (get shown (pad-index xy))]
                   (cond (flashing? studio (:id action)) {:color refused-color :animation :static}
                         (:available? action true)
                         {:color (get category-colors (:category action) [0.3 0.3 0.3]) :animation :static})))
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               ;; A closed mode turns off only what it lit.
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (intent xy))]))
                             (:pads layout))
                       (when button
                         [[[:button button] (button-message leds (get-in layout [:buttons button]) (boolean (and open? (not user?))))]])
                       (when user-button
                         [[[:button user-button] (button-message leds (get-in layout [:buttons user-button]) (boolean (and open? user?)))]])
                       (for [[i id] (map-indexed vector view-buttons)
                             :when (or (and open? (not user?)) (contains? sent [:button id]))]
                         [[:button id] (button-message leds (get-in layout [:buttons id])
                                                       (boolean (and open? (not user?) (= current-view (get view-actions i)))))])))
        messages (mapv val (filter (fn [[k message]] (not= message (get sent k))) (sort-by (comp pr-str key) desired)))
        pad-notes (set (map :note (vals (:pads layout))))
        pad-led? (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (contains? pad-notes note)))
        closing? (and (not open?) (some #(= :pad (first %)) (keys sent)))
        current (cond-> current
                  ;; The layers below repaint what this mode covered.
                  closing? (#(reduce (fn [state k] (if (vector? k) (assoc-in state k {}) (assoc state k {}))) % pad-caches)))
        kept (if closing? (into {} (remove (comp #{:pad} first key)) (merge sent desired)) (merge sent desired))
        ;; The display shows the mode over whatever view the device last drew.
        view (or (:display base) (get-in current [:controls :last-display]) (:last-display current))
        drawn (:drawn studio)
        decorated (when (and open? view)
                    (assoc view :pad-overlay (cond-> (display-overlay report shown (get-in studio [:flash :message]))
                                               user? (assoc :title "User" :page :user :views (knob-labels user-knobs knob-names modes model)
                                                            :count (count (filter some? shown))))))
        display (cond decorated (when (or (:display base) (not= decorated drawn)) decorated)
                      drawn view)]
    (cond-> (-> base
                ;; While open the mode owns every pad LED.
                (cond-> open? (update :midi #(into [] (remove pad-led?) %)))
                (assoc :state (assoc current ::studio (assoc studio :sent kept :shown shown :drawn decorated)))
                (update :midi (fnil into []) messages))
      display (assoc :display display))))

(defn- studio-stop [{:keys [leds]} state result disconnected?]
  (let [lit (keep (fn [[k message]]
                    (when-not (or (= 0x80 (first message)) (= (:button-off leds) (peek message)))
                      (case (first k)
                        :pad [0x80 (second message) 0]
                        :button [(first message) (second message) (:button-off leds)])))
                  (sort-by (comp pr-str key) (get-in state [::studio :sent])))]
    (cond-> (update result :state assoc ::studio initial-state)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn with-studio-mode
  "Wrap a Push profile with the Studio mode. options: :button and :layout,
  :leds, :pad-message and :button-message from the device namespace, and
  :pad-caches, the state keys (or key paths) of the LED caches below to
  clear on closing so those layers repaint the pads, and :modes, the Push
  modes this device has (pads skip overlays it lacks)."
  [profile options]
  (let [{:keys [input feedback stop reset-model stale-input initial-state]} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) ::studio tolglow.surface.push-studio/initial-state)
           :input (partial studio-input options input)
           :feedback (partial studio-feedback options feedback)
           :stop (push/guarded-stop stop (partial studio-stop options)
                                    #(assoc % ::studio tolglow.surface.push-studio/initial-state))
           ;; A new show keeps the mode as it was; held pads keep their owner.
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state)
                                 ::studio (merge tolglow.surface.push-studio/initial-state
                                                 (select-keys (::studio state) [:open? :page :sent :takeover :refusal-seq]))))
           :stale-input (fn [state event envelope]
                          (let [state (if (= :pad (:type event)) (update-in state [::studio :takeover] takeover/stale event) state)]
                            (if stale-input (stale-input state event envelope) state))))))

;; ---------------------------------------------------------------------------
;; Push 2

;; Push 2 pad LEDs go through the Afterglow profile's acknowledged palette
;; writes, fed by its :pad-overlay hook, so the mode is an overlay there: the
;; device namespace's hook projects (:pad-overlay state) {::overlay o} with
;; push-2-projection, and a press is admitted only against the actions the
;; Push acknowledged showing (:pad-overlay-presented).

(def push-2-leds
  "Button values: the own :button (a white Push 2 button) lit or dark, and
  the view buttons in the device palette (the upper display row is RGB):
  factory white for the current view, dark grey for the others."
  {:button-on 127 :button-off 0 :view-current 122 :view-other 124})

(defn- rgb8 [color] (mapv #(int (Math/round (* 255.0 (max 0.0 (min 1.0 (double %)))))) color))

(defn push-2-projection
  "The profile pad overlay for ::overlay o, or nil (closing): :colors by
  Push pad [x y] from the bottom left, :view (what a press is admitted
  against) and :display."
  [o]
  (when-let [{:keys [shown report flash]} o]
    {:colors (into {} (for [y (range 8) x (range 8)
                            :let [action (get shown (pad-index [x y]))]
                            :when (and action (or (flashing? {:flash flash} (:id action)) (:available? action true)))]
                        [[x y] (rgb8 (if (flashing? {:flash flash} (:id action))
                                       refused-color
                                       (get category-colors (:category action) [0.3 0.3 0.3])))]))
     :view {::shown shown}
     :display (display-overlay report shown (:message flash))}))

(defn push-2-overlay?
  "Whether a profile :pad-overlay state is this mode's."
  [overlay]
  (contains? overlay ::overlay))

(defn- push-2-input [{:keys [button view-buttons session-id pad-coordinates grid-overlay?]} underlying state event model envelope]
  (let [{:keys [type channel controller raw-value note]} event
        studio (::studio state)
        open? (:open? studio)
        cc? (and (= :control-change type) (= 0 (or channel 0)))
        down? (pos? (or raw-value 0))
        view-index (when (and open? cc?) (first (keep-indexed #(when (= %2 controller) %1) view-buttons)))
        xy (when (and note (#{:note-on :note-off :poly-pressure} type)) (pad-coordinates note))
        overlay (:pad-overlay state)
        below #(let [result (or (underlying state event model envelope) {:state state})]
                 (cond-> result (contains? result :state) (assoc-in [:state ::studio] studio)))]
    (cond
      (not (:ready? state)) (below)

      (and cc? (= button controller))
      (cond
        (not down?) {:state state :commands []}
        ;; The next mode (the cue grid) may open while the profile clears these LEDs.
        open? {:state (-> state (assoc-in [::studio :open?] false)
                          (assoc :pad-overlay {::overlay nil} ::push/overlay-handoff true))
               :commands []}
        ;; Another overlay (cue variations, the Period picker) keeps the pads, as the cue grid does.
        (or (and (some? overlay) (not (push-2-overlay? overlay)) (not (grid-overlay? overlay)))
            (and (:pad-overlay-clearing? state) (not (::push/overlay-handoff state))) (:target-picker state))
        {:state state :commands []}
        ;; Opening replaces the cue grid, which shares the one profile overlay.
        :else {:state (-> state (assoc-in [::studio :open?] true)
                          (update ::push/grid #(when % (assoc % :mode nil :source nil)))
                          (assoc :pad-overlay {::overlay {}})
                          (dissoc :pad-overlay-presented))
               :commands []})

      (some? view-index)
      {:state state
       :commands (if-let [view (and down? (get view-actions view-index))]
                   (push/fence model [{:op :studio/intent :action view}])
                   [])}

      ;; A pad pressed in the mode keeps its release and pressure, even after it closes.
      (and xy (contains? (:pads studio) note))
      {:state (cond-> state (= :note-off type) (update-in [::studio :pads] disj note)) :commands []}

      (and xy open? (= :note-on type) (not (contains? (:pad-overlay-pressed state) note)))
      (let [shown (get-in state [:pad-overlay-presented ::shown])
            action (get shown (pad-index xy))
            command (when (and action (:available? action true)) (run-command (:id action) session-id))]
        {:state (update-in state [::studio :pads] (fnil conj #{}) note)
         :commands (if command (push/fence model [command]) [])})

      :else (below))))

(defn- push-2-feedback [{:keys [button view-buttons report refusal modes leds]} underlying state model envelope]
  (let [open? (get-in state [::studio :open?])
        studio (cond-> (::studio state) refusal (track-refusal (refusal) open? (:time-ms envelope)))
        overlay (:pad-overlay state)
        report (when (and open? report) (report))
        shown (when open? (shown-actions report modes))
        state (cond-> (assoc state ::studio studio)
                ;; The handoff ends once the profile has cleared the closed overlay.
                (and (nil? overlay) (not (:pad-overlay-clearing? state))) (dissoc ::push/overlay-handoff)
                (and open? (or (nil? overlay) (push-2-overlay? overlay)))
                (assoc :pad-overlay {::overlay {:shown shown :report report :flash (:flash studio)}}))
        base (or (underlying state model envelope) {:state state})
        current (:state base state)
        sent (:sent studio {})
        current-view (some->> (:view report) name (keyword "view"))
        desired (into (if button {button [0xb0 button (if open? (:button-on leds) (:button-off leds))]} {})
                      (for [[i cc] (map-indexed vector view-buttons)
                            :when (or open? (contains? sent cc))]
                        [cc [0xb0 cc (cond (not open?) (:button-off leds)
                                           (= current-view (get view-actions i)) (:view-current leds)
                                           :else (:view-other leds))]]))
        ready? (and (:ready? current) (nil? (:fault current)))
        messages (when ready? (mapv val (filter (fn [[cc message]] (not= message (get sent cc))) (sort-by key desired))))
        closing? (and (not open?) (some #(contains? sent %) view-buttons))
        ;; No other part lights the view buttons (validated), so closing only turns them off.
        kept (cond-> (if ready? (merge sent desired) sent)
               (and closing? ready?) (#(apply dissoc % view-buttons)))]
    (-> base
        (assoc :state (assoc current ::studio (assoc studio :sent kept)))
        ;; Before the profile's own messages, which end with its LED acknowledgement query.
        (update :midi #(into (vec messages) %)))))

(defn- push-2-stop [{:keys [leds]} state result disconnected?]
  (let [lit (keep (fn [[cc [status _ value]]] (when-not (= value (:button-off leds)) [status cc (:button-off leds)]))
                  (sort-by key (get-in state [::studio :sent])))]
    (cond-> (update result :state assoc ::studio initial-state)
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn with-push-2-studio-mode
  "Wrap an isolated Afterglow Push 2 profile, built with a :pad-overlay hook
  that projects this mode's overlay (push-2-overlay?, push-2-projection),
  with the Studio mode. options: :button and :view-buttons CCs, :report,
  :refusal, :session-id, :pad-coordinates (note -> [x y] or nil),
  :grid-overlay? (whether a profile overlay state is the cue grid's),
  :modes (as for with-studio-mode) and :leds (push-2-leds)."
  [profile options]
  (let [options (update options :leds #(merge push-2-leds %))
        {:keys [input feedback stop reset-model stale-input initial-state]} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) ::studio tolglow.surface.push-studio/initial-state)
           :input (partial push-2-input options input)
           :feedback (partial push-2-feedback options feedback)
           :stop (push/guarded-stop stop (partial push-2-stop options)
                                    #(assoc % ::studio tolglow.surface.push-studio/initial-state))
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state)
                                 ::studio (merge tolglow.surface.push-studio/initial-state
                                                 (select-keys (::studio state) [:open? :sent :pads :refusal-seq]))))
           :stale-input (fn [state {:keys [type note] :as event} envelope]
                          (let [state (if (and (= :note-off type) (contains? (get-in state [::studio :pads]) note))
                                        (update-in state [::studio :pads] disj note)
                                        state)]
                            (if stale-input (stale-input state event envelope) state))))))

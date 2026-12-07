(ns tolglow.surface.push-studio
  "Push 3 Studio mode (#1415): the pads and view buttons drive Studio.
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

  Pads light in their category's colour; unavailable ones are dark.
  Closing gives the pads back to the layers below. Every other control
  passes through while the mode is open."
  (:require [clojure.string]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.page-routes :as page-routes]
            [tolglow.surface.pad-takeover :as takeover]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :studio-mode: :button opens and closes it, and the optional
  :view-buttons switch views. The show adds :report, a fn returning the
  claiming tab's report."
  #{:button :view-buttons :report})

(def view-actions
  "The view actions the view buttons run, in Studio's navigation order."
  (mapv #(keyword "view" (name (:route %))) page-routes/navigation))

(def category-colors
  "Pad colours by registry category."
  {:show [1 0.35 0] :push [0 0.55 1] :perform [1 0 0.6] :macro [0.6 1 0] :studio [0.5 0.5 0.5]
   :view [0 1 0.8] :develop [0.6 0 1]})

(def initial-state {:open? false :takeover takeover/initial :sent {}})

(def ^:private pad-action-list
  (delay (filterv (fn [action]
             (and (actions/allowed? action :push)
                  ;; Already open; the other Push overlays stay, to switch to.
                  (not= :push/open-studio (:id action))
                  (not (:error (actions/device-command (:id action) :push)))))
           actions/actions)))

(defn pad-actions
  "The actions the pads show, in order: owner-command actions offered on
  :push that need no arguments. The registry is static, so it is built once."
  []
  @pad-action-list)

(defn pad-index
  "The action index of pad [x y] (bottom origin) on an 8×8 grid: rows from
  the top, left to right."
  [[x y]]
  (+ x (* 8 (- 7 y))))

(defn- runnable? [{:keys [id]}]
  (let [action (actions/by-id id)]
    (and action (actions/allowed? action :push)
         (or (not (:command action)) (not (:error (actions/device-command id :push)))))))

(def ^:private shown-cache
  "[report actions] of the last report filtered: it changes only when the
  tab reports again, and feedback reads it every frame."
  (atom [nil []]))

(defn shown-actions
  "The pads' actions for report (the claiming tab's, or nil): its actions
  that can run from a Push, else pad-actions."
  [report]
  (if (seq (:actions report))
    (let [[cached actions] @shown-cache]
      (if (identical? cached report)
        actions
        (let [actions (filterv runnable? (:actions report))]
          (reset! shown-cache [report actions])
          actions)))
    (pad-actions)))

(defn pad-action
  "The action under pad xy, or nil."
  ([xy] (pad-action nil xy))
  ([report xy] (get (shown-actions report) (pad-index xy))))

(defn display-overlay
  "The display's :pad-overlay while the mode is open: the views over the
  view buttons (the current one marked), and the first 8 pad actions, the
  top pad row, by title and category colour."
  [report shown]
  (let [current (some->> (:view report) name (keyword "view"))
        titles (into {} (map (juxt :id :title)) (filter #(= :view (:category %)) actions/actions))]
    {:layout :studio :title "Studio" :claimed? (some? report) :count (count shown)
     :views (mapv (fn [id] {:id id :label (some-> (get titles id) (clojure.string/replace #"^Go to " ""))
                           :current? (= id current)})
                  view-actions)
     :actions (mapv (fn [{:keys [id title category available?]}]
                      {:id id :title (or title (:title (actions/by-id id)) (name id))
                       :color (get category-colors category) :available? (not (false? available?))})
                    (take 8 shown))}))

(defn- run-command
  "The command a Push press of action id sends: its owner command, or a
  Studio intent."
  [id session-id]
  (let [action (actions/by-id id)]
    (if (:command action)
      (let [command (actions/device-command id :push)]
        (when-not (:error command)
          ;; A Push overlay pad switches this Push only.
          (cond-> command (and session-id (= :push/mode-set (:op command))) (assoc :session-id session-id))))
      {:op :studio/intent :action id})))

(defn- studio-input [{:keys [button view-buttons session-id report]} underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        studio (::studio state)
        open? (:open? studio)
        own-button? (and (= :button type) (= button control-id))
        view-index (when (and open? (= :button type)) (first (keep-indexed #(when (= %2 control-id) %1) view-buttons)))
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
      {:state (if open?
                (assoc-in state [::studio :open?] false)
                ;; Pads already down when the mode opens stay with the layers below.
                (update state ::studio #(-> % (assoc :open? true) (update :takeover takeover/opened))))
       :commands []}

      (= :below route) (below (assoc studio :takeover takeover))

      (= :swallow route) {:state (assoc-in state [::studio :takeover] takeover) :commands []}

      (= :mine route)
      (let [;; The actions the pads showed at the last frame, so a press runs what its LED shows.
            shown (or (:shown studio) (shown-actions (when report (report))))
            action (when (and (= :pad type) pressed?) (get shown (pad-index control-id)))
            command (when (and action (:available? action true)) (run-command (:id action) session-id))]
        {:state (assoc-in state [::studio :takeover] takeover)
         :commands (if command (push/fence model [command]) [])})

      :else (below studio))))

(defn- studio-feedback [{:keys [layout leds button view-buttons report pad-message button-message pad-caches]}
                        underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        studio (::studio state)
        open? (:open? studio)
        sent (:sent studio {})
        report (when (and open? report) (report))
        shown (when open? (shown-actions report))
        current-view (some->> (:view report) name (keyword "view"))
        intent (fn [xy]
                 (when-let [action (get shown (pad-index xy))]
                   (when (:available? action true)
                     {:color (get category-colors (:category action) [0.3 0.3 0.3]) :animation :static})))
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               ;; A closed mode turns off only what it lit.
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (intent xy))]))
                             (:pads layout))
                       (when button
                         [[[:button button] (button-message leds (get-in layout [:buttons button]) (boolean open?))]])
                       (for [[i id] (map-indexed vector view-buttons)
                             :when (or open? (contains? sent [:button id]))]
                         [[:button id] (button-message leds (get-in layout [:buttons id])
                                                       (boolean (and open? (= current-view (get view-actions i)))))])))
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
        decorated (when (and open? view) (assoc view :pad-overlay (display-overlay report shown)))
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
  clear on closing so those layers repaint the pads."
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
                                                 (select-keys (::studio state) [:open? :sent :takeover]))))
           :stale-input (fn [state event envelope]
                          (let [state (if (= :pad (:type event)) (update-in state [::studio :takeover] takeover/stale event) state)]
                            (if stale-input (stale-input state event envelope) state))))))

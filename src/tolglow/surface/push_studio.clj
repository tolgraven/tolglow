(ns tolglow.surface.push-studio
  "Push 3 Studio mode (#1415, slice 1): the pads run registry actions.
  Open it with :button (or the registry action :push/open-studio); while
  open, each pad is one owner-command action offered on :push, in the
  registry's (palette) order from the top-left pad, and a press runs it
  through the device's command path, as action bindings do. Actions that
  need arguments, and Studio-only actions, are left out until Studio relays
  them (slice 2). Pads light in their category's colour; the rest are dark.
  Closing gives the pads back to the layers below.

  Every other control passes through while the mode is open."
  (:require [tolglow.studio.actions :as actions]
            [tolglow.surface.pad-takeover :as takeover]
            [tolglow.surface.push :as push]))

(def option-keys
  "The keys of :studio-mode: :button opens and closes it."
  #{:button})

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

(defn pad-action
  "The action under pad xy, or nil."
  [xy]
  (get (pad-actions) (pad-index xy)))

(defn- studio-input [{:keys [button session-id]} underlying state event model envelope]
  (let [{:keys [type control-id pressed?]} event
        studio (::studio state)
        open? (:open? studio)
        own-button? (and (= :button type) (= button control-id))
        [route takeover] (takeover/route (:takeover studio) open? event)
        below (fn [studio]
                (let [result (or (underlying state event model envelope) {:state state})]
                  ;; Only this overlay writes ::studio; keep it whatever the layers below return.
                  (cond-> result (contains? result :state) (assoc-in [:state ::studio] studio))))]
    (cond
      (and own-button? (not pressed?)) {:state state :commands []}

      own-button?
      {:state (if open?
                (assoc-in state [::studio :open?] false)
                ;; Pads already down when the mode opens stay with the layers below.
                (update state ::studio #(-> % (assoc :open? true) (update :takeover takeover/opened))))
       :commands []}

      (= :below route) (below (assoc studio :takeover takeover))

      (= :swallow route) {:state (assoc-in state [::studio :takeover] takeover) :commands []}

      (= :mine route)
      (let [action (when (and (= :pad type) pressed?) (pad-action control-id))
            command (when action (actions/device-command (:id action) :push))
            ;; A Push overlay pad switches this Push only.
            command (cond-> command (and session-id (= :push/mode-set (:op command))) (assoc :session-id session-id))]
        {:state (assoc-in state [::studio :takeover] takeover)
         :commands (if (and command (not (:error command))) (push/fence model [command]) [])})

      :else (below studio))))

(defn- studio-feedback [{:keys [layout leds button pad-message button-message pad-caches]}
                        underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        studio (::studio state)
        open? (:open? studio)
        sent (:sent studio {})
        intent (fn [xy]
                 (when-let [action (and open? (pad-action xy))]
                   {:color (get category-colors (:category action) [0.3 0.3 0.3]) :animation :static}))
        desired (into {}
                      (concat
                       (keep (fn [[xy {:keys [note]}]]
                               ;; A closed mode turns off only what it lit.
                               (when (or open? (contains? sent [:pad xy]))
                                 [[:pad xy] (pad-message leds note (intent xy))]))
                             (:pads layout))
                       (when button
                         [[[:button button] (button-message leds (get-in layout [:buttons button]) (boolean open?))]])))
        messages (mapv val (filter (fn [[k message]] (not= message (get sent k))) (sort-by (comp pr-str key) desired)))
        pad-notes (set (map :note (vals (:pads layout))))
        pad-led? (fn [[status note]] (and (#{0x80 0x90} (bit-and status 0xf0)) (contains? pad-notes note)))
        closing? (and (not open?) (some #(= :pad (first %)) (keys sent)))
        current (cond-> current
                  ;; The layers below repaint what this mode covered.
                  closing? (#(reduce (fn [state k] (if (vector? k) (assoc-in state k {}) (assoc state k {}))) % pad-caches)))
        kept (if closing? (into {} (remove (comp #{:pad} first key)) (merge sent desired)) (merge sent desired))]
    (-> base
        ;; While open the mode owns every pad LED.
        (cond-> open? (update :midi #(into [] (remove pad-led?) %)))
        (assoc :state (assoc current ::studio (assoc studio :sent kept)))
        (update :midi (fnil into []) messages))))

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

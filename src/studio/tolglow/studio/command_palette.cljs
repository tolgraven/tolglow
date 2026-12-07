(ns tolglow.studio.command-palette
  "The command palette (Cmd/Ctrl-K, Shift Shift, ?) and the keyboard path into
  the shared action registry (#1326). Every keyboard shortcut and palette row
  runs through :actions/invoke, which records the last action for `@ @`."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.actions :as actions]))

(def ^:private compiled-bindings (actions/compile-bindings actions/default-bindings))

(defn mac?
  "Apple platforms show ⌘/⇧ glyphs; others spell Ctrl/Shift."
  []
  (boolean (re-find #"Mac|iPhone|iPad|iPod" (str (some-> js/navigator .-platform) " " (some-> js/navigator .-userAgent)))))

(defn- context [db]
  {:view (get-in db [:ui :view])
   :connected? (some? (:show db))
   :recent (get-in db [:actions :recent])
   :bindings actions/default-bindings})

(defn run-fx
  "Effects that run action from surface: switch to its view first when it
  belongs to another one, then dispatch its event, and remember it for
  `@ @` and the palette's recent list."
  [db action surface]
  (let [{:keys [id view]} action
        here (get-in db [:ui :view])
        run (or (:run action)
                (let [{:keys [op] :as command} (actions/command-for action nil)]
                  [:studio/command (subs (str op) 1) (dissoc command :op)]))]
    {:db (cond-> db
           ;; Palette, shortcut list and repeat are how you reach actions, not actions to suggest.
           (not (false? (:recordable? action)))
           (update-in [:actions :recent] #(vec (take 20 (cons id (remove #{id} %)))))
           (not (false? (:repeatable? action))) (assoc-in [:actions :last] {:id id :surface surface}))
     :fx (cond-> []
           (and view (not= view here)) (conj [:dispatch [:studio/set-view view]])
           :always (conj [:dispatch run]))}))

(rf/reg-event-fx :actions/invoke
  (fn [{:keys [db]} [_ id surface]]
    (let [action (actions/by-id id)
          surface (or surface :palette)]
      (cond
        (not (actions/allowed? action surface)) {}
        (and (:command action) (:error (actions/command-for action nil)))
        ;; Surfaces that can pass arguments (MIDI values, macro steps) come later.
        {:dispatch [:studio/failure (str (:title action) ": " (:error (actions/command-for action nil)))]}
        (not (actions/available? action (context db)))
        {:dispatch [:studio/failure (str (:title action) ": wait for the studio to connect.")]}
        :else (run-fx db action surface)))))

(rf/reg-event-fx :actions/repeat-last
  (fn [{:keys [db]} _]
    (if-let [{:keys [id surface]} (get-in db [:actions :last])]
      {:dispatch [:actions/invoke id surface]}
      {:dispatch [:studio/toast "No action to repeat yet."]})))

(rf/reg-event-db :actions/keyboard-present
  (fn [db [_ present?]]
    (if (= present? (get-in db [:ui :keyboard?])) db (assoc-in db [:ui :keyboard?] present?))))

(rf/reg-event-db :palette/open
  (fn [db [_ {:keys [shortcuts?]}]]
    (assoc-in db [:ui :palette] {:open? true :query "" :selected 0 :shortcuts? (boolean shortcuts?)})))

(rf/reg-event-db :palette/close
  (fn [db _] (update db :ui dissoc :palette)))

(rf/reg-event-db :palette/query
  (fn [db [_ query]]
    (update-in db [:ui :palette] assoc :query query :selected 0)))

(rf/reg-event-db :palette/toggle-shortcuts
  (fn [db _] (update-in db [:ui :palette] #(-> % (update :shortcuts? not) (assoc :selected 0)))))

(rf/reg-sub ::palette (fn [db _] (get-in db [:ui :palette])))

(rf/reg-sub ::keyboard? (fn [db _] (boolean (get-in db [:ui :keyboard?]))))

(rf/reg-sub ::context (fn [db _] (context db)))

(rf/reg-sub ::results
  :<- [::palette] :<- [::context]
  (fn [[{:keys [query shortcuts?]} ctx] _]
    (actions/search (or query "") (assoc ctx :bound-only? shortcuts?))))

(rf/reg-event-db :palette/move
  (fn [db [_ delta count]]
    (if (pos? count)
      (update-in db [:ui :palette :selected] #(mod (+ (or % 0) delta) count))
      db)))

(rf/reg-event-db :palette/select
  (fn [db [_ index]] (assoc-in db [:ui :palette :selected] index)))

(rf/reg-event-fx :palette/run
  (fn [{:keys [db]} [_ id]]
    {:db (update db :ui dissoc :palette)
     ;; After the dialog closes, so focus is back on the page when the action runs.
     :dispatch-later [{:ms 0 :dispatch [:actions/invoke id :palette]}]}))

;; Keyboard

(defonce ^:private sequence-state
  ;; Key-sequence prefix held between keydowns (the first Shift of Shift
  ;; Shift). Transient listener state, like a pressed-key set, so it lives
  ;; at the listener boundary rather than in app-db.
  (atom nil))

(defn- text-target? [target]
  (some? (.closest target "input,textarea,select,[contenteditable=true],.cue-cell")))

(defn- sync-action?
  "Actions :actions/invoke would only forward: not recorded, not repeatable,
  bound to no view and needing nothing. The listener runs these directly."
  [{:keys [run view requires] :as action}]
  (and (vector? run) (nil? view) (empty? requires)
       (false? (:recordable? action)) (false? (:repeatable? action))
       (actions/allowed? action :keyboard)))

(defn reset-sequence!
  "Drop a held key prefix. A pointer press between two Shifts (Shift-click
  twice to add to a selection) is not Shift Shift."
  []
  (reset! sequence-state nil))

(defn handle-keydown!
  "The document keydown listener. Resolves the key through the bindings and
  invokes the action. The Neovim host keeps its keys except
  `editor-bindings`; text fields and open dialogs keep everything but the
  global bindings."
  [event]
  (let [target (.-target event)]
    (when-not (or (.-defaultPrevented event) (.-repeat event))
      (let [editor? (some? (.closest target "#neovim-host"))
            typing? (or (text-target? target) (some? (.querySelector js/document "dialog[open]")))
            step (actions/key-step {:key (.-key event) :ctrl? (.-ctrlKey event) :meta? (.-metaKey event)
                                    :alt? (.-altKey event) :shift? (.-shiftKey event)})]
        ;; Only a physical keyboard reaches non-text targets; a soft keyboard types into fields.
        (when-not (or editor? (text-target? target)) (rf/dispatch [:actions/keyboard-present true]))
        (when step
          (let [{:keys [state action binding]} (actions/resolve-key compiled-bindings @sequence-state step (.now js/Date))]
            (reset! sequence-state state)
            (when (and action
                       (if editor?
                         (contains? actions/editor-bindings binding)
                         (or (not typing?) (contains? actions/global-bindings binding)))
                       ;; Space on a focused button presses the button.
                       (not (and (= "space" binding) (.closest target "button,[role=button]"))))
              (.preventDefault event)
              (let [{:keys [run] :as definition} (actions/by-id action)]
                (if (sync-action? definition)
                  ;; Synchronously, and rendered at once, so the palette's input
                  ;; has focus before the next key arrives (type straight after Cmd-K).
                  (do (rf/dispatch-sync run) (r/flush))
                  (rf/dispatch [:actions/invoke action :keyboard]))))))))))

;; View

(defn- key-hints [id mac?]
  (into [:span.palette-keys]
        (for [binding (take 2 (actions/bindings-for actions/default-bindings id))]
          ^{:key binding} [:kbd (actions/binding-label binding mac?)])))

(defn- dialog-ref [node]
  (when (and node (not (.-open node))) (.showModal node)))

(defn palette []
  (let [mac? (mac?)]
    (fn []
      (when-let [{:keys [query selected shortcuts?]} @(rf/subscribe [::palette])]
        (let [results @(rf/subscribe [::results])
              keyboard? @(rf/subscribe [::keyboard?])
              n (count results)
              selected (min (or selected 0) (max 0 (dec n)))
              option-id #(str "palette-option-" %)]
          [:dialog#command-palette.command-palette
           {:ref dialog-ref :aria-label "Command palette"
            :on-cancel (fn [e] (.preventDefault e) (rf/dispatch [:palette/close]))
            ;; The browser can close a modal itself (a repeated Escape); follow it.
            :on-close #(rf/dispatch [:palette/close])
            :on-click (fn [e] (when (= (.-target e) (.-currentTarget e)) (rf/dispatch [:palette/close])))}
           [:div.palette-search
            [:input#command-palette-input
             {:type "text" :role "combobox" :auto-focus true :auto-complete "off" :spell-check false
              :aria-expanded true :aria-controls "command-palette-list"
              :aria-activedescendant (when (pos? n) (option-id selected))
              :placeholder (if shortcuts? "Search shortcuts" "Search actions and views")
              :value (or query "")
              :on-change #(rf/dispatch-sync [:palette/query (.. % -target -value)])
              :on-key-down (fn [e]
                             (case (.-key e)
                               "ArrowDown" (do (.preventDefault e) (rf/dispatch [:palette/move 1 n]))
                               "ArrowUp" (do (.preventDefault e) (rf/dispatch [:palette/move -1 n]))
                               "Enter" (do (.preventDefault e)
                                           (when-let [action (nth results selected nil)]
                                             (when (:available? action) (rf/dispatch [:palette/run (:id action)]))))
                               nil))}]
            [:button.palette-mode {:type "button" :aria-pressed (boolean shortcuts?)
                                   :on-click #(rf/dispatch [:palette/toggle-shortcuts])}
             "Shortcuts"]]
           (if (zero? n)
             [:p.palette-empty (if (str/blank? query) "Nothing to show." (str "No action matches “" query "”."))]
             (into [:ul#command-palette-list.palette-list {:role "listbox" :aria-label "Actions"}]
                   (map-indexed
                    (fn [i {:keys [id title category available?]}]
                      ^{:key (str id)}
                      [:li {:id (option-id i) :role "option"
                            :aria-selected (= i selected) :aria-disabled (not available?)
                            :class [(when (= i selected) "selected") (when-not available? "unavailable")]
                            :on-mouse-move #(when (not= i selected) (rf/dispatch [:palette/select i]))
                            :on-click #(when available? (rf/dispatch [:palette/run id]))}
                       [:span.palette-title title]
                       [:span.palette-category (actions/category-labels category (name category))]
                       (when keyboard? [key-hints id mac?])]))
                   results))])))))

(defn footer-hint
  "The footer's shortcut line, shown only when a physical keyboard is present."
  []
  (let [mac? (mac?)]
    (fn []
      (when @(rf/subscribe [::keyboard?])
        (into [:span#shortcut-hint]
              (interpose " · "
                         (for [[keys text] (actions/footer-hints actions/default-bindings mac?)]
                           ^{:key text} [:span [:kbd keys] " " text])))))))

(defn detect-keyboard!
  "A fine hovering pointer usually comes with a keyboard (desktop, iPad with
  Magic Keyboard). The first keydown outside a text field confirms one."
  []
  (when (fn? (aget js/window "matchMedia"))
    (when (.-matches (js/matchMedia "(hover: hover) and (pointer: fine)"))
      (rf/dispatch [:actions/keyboard-present true]))))

(ns tolglow.studio.command-palette
  "The command palette (Cmd/Ctrl-K, Shift Shift, ?) and the keyboard path into
  the shared action registry (#1326). Every keyboard shortcut and palette row
  runs through :actions/invoke, which records the last action for `@ @`."
  (:require [cljs.reader :as reader]
            [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [re-frame.db :as rf-db]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.events :as events]
            [tolglow.studio.page-routes :as pages]))

(def ^:private vim-modes
  "Keyboard tables by vim-style mode; nil is vim-style keys off (#1424)."
  [nil :vim/normal :vim/control])

(defn- compile-modes
  "Compiled binding tables keyed by [recording-mode vim-mode view]; view is
  nil with vim-style keys off (only LocalLeader maps depend on it)."
  [overrides]
  (let [base (actions/effective-bindings overrides)]
    (into {} (for [mode [:normal :recording] vim vim-modes view (if vim (cons nil pages/views) [nil])]
               [[mode vim view] (actions/compile-bindings (actions/mode-bindings mode (actions/vim-bindings vim base view)))]))))

(defn key-bindings
  "The keyboard bindings db's current vim-style mode offers (for hints and the
  palette), outside recording."
  [db]
  (actions/mode-bindings :normal (actions/vim-bindings (get-in db [:actions :vim-mode])
                                                       (actions/effective-bindings (get-in db [:actions :key-overrides]))
                                                       (get-in db [:ui :view]))))

(defonce ^:private compiled-modes
  ;; The binding tables the listener resolves against, recompiled by the
  ;; :actions/bindings effect when the user rebinds a key.
  (atom (compile-modes nil)))

(rf/reg-fx :actions/bindings (fn [overrides] (reset! compiled-modes (compile-modes overrides))))

(defonce ^:private key-mode
  ;; Which binding table the listener resolves keys against. Mirrors
  ;; [:actions :recording] (set by the :actions/key-mode effect) so the
  ;; listener needn't read app-db.
  (atom :normal))

(rf/reg-fx :actions/key-mode (fn [mode] (reset! key-mode mode)))

(defonce ^:private vim-mode
  ;; The vim-style mode the listener resolves against, nil when off. Mirrors
  ;; [:actions :vim-mode] (set by the :actions/vim-mode effect).
  (atom nil))

(def ^:private vim-storage-key "tolglow.vim-style")

(rf/reg-fx :actions/vim-mode
  (fn [mode]
    (reset! vim-mode mode)
    ;; The mode colour: tokens set --accent from the root's data-vim-mode.
    (when-let [root (some-> js/globalThis .-document .-documentElement)]
      (if mode
        (.setAttribute root "data-vim-mode" (name mode))
        (.removeAttribute root "data-vim-mode")))))

(rf/reg-fx :actions/store-vim-style
  (fn [on?] (try (some-> (try (.-localStorage js/window) (catch :default _ nil)) (.setItem vim-storage-key (str (boolean on?))))
                 (catch :default _ nil))))

(rf/reg-event-fx :vim/set-style
  ;; No argument toggles. Turning vim-style keys on starts in Control mode,
  ;; where every key works as before.
  (fn [{:keys [db]} [_ on?]]
    (let [on? (if (nil? on?) (not (get-in db [:actions :vim?])) (boolean on?))
          mode (when on? :vim/control)]
      {:db (-> db (assoc-in [:actions :vim?] on?) (assoc-in [:actions :vim-mode] mode))
       :actions/vim-mode mode
       :actions/store-vim-style on?
       :dispatch [:studio/toast (if on? "Vim-style keys on: Control mode. Escape for Normal." "Vim-style keys off.")]})))

(rf/reg-event-fx :vim/set-mode
  (fn [{:keys [db]} [_ mode]]
    (when (and (get-in db [:actions :vim?]) (contains? #{:vim/normal :vim/control} mode))
      {:db (assoc-in db [:actions :vim-mode] mode) :actions/vim-mode mode})))

(def ^:private storage-key "tolglow.action-macros")

(def ^:private bindings-storage-key "tolglow.key-bindings")

(defn- storage [] (try (.-localStorage js/window) (catch :default _ nil)))

(rf/reg-cofx :action-macro/stored
  (fn [cofx _]
    (assoc cofx :stored-macros
           ;; EDN, so namespaced step ids (:show/blackout-toggle) survive a reload.
           (try (some-> (storage) (.getItem storage-key) reader/read-string)
                (catch :default _ nil))
           :stored-bindings
           (try (some-> (storage) (.getItem bindings-storage-key) reader/read-string)
                (catch :default _ nil))
           :stored-vim? (try (= "true" (some-> (storage) (.getItem vim-storage-key))) (catch :default _ false)))))

(rf/reg-fx :actions/store-bindings
  (fn [overrides]
    ;; Per-user key overrides live in this browser beside the macros (#1326).
    (try (some-> (storage) (.setItem bindings-storage-key (pr-str overrides)))
         (catch :default _ nil))))

(rf/reg-fx :action-macro/store
  (fn [{:keys [user show settings?]}]
    ;; Per-user macros (no show IDs in their steps) live in this browser (#1326).
    (try (some-> (storage) (.setItem storage-key (pr-str user)))
         (catch :default _ nil))
    ;; Show macros as EDN in the show's ui settings, so step IDs keep their namespaces.
    ;; Through an event, so the save carries the show's epoch guard and can't
    ;; land in a show opened meanwhile.
    (when settings? (rf/dispatch [::save-show-macros show]))))

(rf/reg-event-fx ::save-show-macros
  (fn [_ [_ show]]
    {:studio/http {:path "/api/settings" :body {:scope "ui" :values {:action-macros (pr-str show)}}
                   :on-success [::saved]}}))

(rf/reg-event-fx ::saved (fn [_ _] {}))

(defn mac?
  "Apple platforms show ⌘/⇧ glyphs; others spell Ctrl/Shift."
  []
  (boolean (re-find #"Mac|iPhone|iPad|iPod" (str (some-> js/navigator .-platform) " " (some-> js/navigator .-userAgent)))))

(defn- macros [db] (get-in db [:actions :macros]))

(defn- macro-actions [db]
  (mapv (fn [[register macro]] (actions/macro-action (name register) macro)) (sort-by key (macros db))))

(defn- cue-actions [db]
  (mapv actions/cue-action (get-in db [:show :cues])))

(defn- lookup
  "The registry action for id, a recorded macro's action or a cue's launch."
  [db id]
  (or (actions/by-id id)
      (when (= "action-macro" (namespace id))
        (when-let [macro (get (macros db) (keyword (name id)))]
          (actions/macro-action (name id) macro)))
      (when (= "cue-launch" (namespace id))
        (some #(when (= (name id) (actions/cue-key (:id %))) (actions/cue-action %)) (get-in db [:show :cues])))))

(defn context
  "The registry context for db: view, connection, recording, the replaying
  macro's register (:running), recent actions, bindings and recorded macros."
  [db]
  {:view (get-in db [:ui :view])
   :running (get-in db [:actions :running :register])
   :connected? (some? (:show db))
   :recording (get-in db [:actions :recording])
   :recent (get-in db [:actions :recent])
   :vim? (get-in db [:actions :vim?])
   :bindings (key-bindings db)
   :extra (macro-actions db)})

(defn- store-fx
  "Save the macros: per user in this browser, and those naming show IDs (a
  cue launch) with the show's ui settings (Joen, #1326)."
  [db]
  (let [by-scope (group-by #(actions/macro-scope (val %)) (macros db))
        settings? (boolean (:settings-supported? db))]
    ;; Without show settings (an older owner), show macros stay in this browser.
    [:action-macro/store {:user (into {} (concat (:user by-scope) (when-not settings? (:show by-scope))))
                          :show (into {} (:show by-scope)) :settings? settings?}]))

(defn run-fx
  "Effects that run action from surface with args: switch to its view first
  when it belongs to another one, then dispatch its event (or send its owner
  command), then dispatch then once it is done. Remembers it for `@ @` and
  the palette's recent list, and appends it to a recording macro."
  [db action surface args then]
  (let [{:keys [id view]} action
        here (get-in db [:ui :view])
        recording (get-in db [:actions :recording])
        record? (and recording (not= :macro surface) (not (false? (:recordable? action)))
                     ;; A macro can't contain itself.
                     (not= (:register action) (:register recording)))
        step (if (:run action)
               [:dispatch (cond-> (:run action) (seq args) (conj args) (and then (:continues? action)) (conj then))]
               (let [{:keys [op] :as command} (actions/command-for action args)]
                 ;; An action's :on-ack shows what the owner answered (a preference's credit, #838).
                 (events/command db (subs (str op) 1) (dissoc command :op) (or then (:on-ack action)))))]
    {:db (cond-> db
           ;; Palette, shortcut list and repeat are how you reach actions, not actions to suggest.
           (and (not= :macro surface) (not (false? (:recordable? action))))
           (update-in [:actions :recent] #(vec (take 20 (cons id (remove #{id} %)))))
           (and (not= :macro surface) (not (false? (:repeatable? action))))
           (assoc-in [:actions :last] {:id id :surface surface
                                        ;; 3@a then @@ runs @a once, as in Vim.
                                        :args (cond-> args (#{"action-macro" "cue-launch"} (namespace id)) (dissoc :count))})
           record? (update-in [:actions :recording] actions/record-step action args))
     :fx (cond-> []
           (and view (not= view here)) (conj [:dispatch [:studio/set-view view]])
           :always (conj step)
           (and then (:run action) (not (:continues? action))) (conj [:dispatch then]))}))

(declare inline-steps)

(defn- plays-show?
  "Whether running id in db would play the show: a control action, or a
  macro or @@ whose steps include one."
  [db id]
  (let [ids (cond
              (= :action/repeat-last id) [(get-in db [:actions :last :id])]
              (= "action-macro" (namespace id))
              (map :id (inline-steps db (get-in (macros db) [(keyword (name id)) :steps]) #{(keyword (name id))}))
              :else [id])]
    (boolean (some #(and % (actions/control-action? %)) ids))))

(rf/reg-event-fx :actions/invoke
  (fn [{:keys [db]} [_ id surface args then]]
    (let [action (lookup db id)
          surface (or surface :palette)
          problem (when (:command action) (:error (actions/command-for action args)))]
      (cond
        ;; Keys typed in vim Normal mode never touch the lights, through a
        ;; macro or @@ either (#1424).
        (and (= :keyboard surface) (= :vim/normal (get-in db [:actions :vim-mode])) (plays-show? db id))
        {:dispatch [:studio/toast (str (:title action) " plays the show: press i for Control mode.")]}
        (and (nil? action) (= "action-macro" (namespace id)))
        {:dispatch [:studio/toast (str "@" (name id) " is empty.")]}
        (not (actions/allowed? action surface))
        (when (= :macro surface) {:dispatch [:studio/failure (str "Macro stopped: " (name id) " can't run from a macro.")]})
        ;; Surfaces that can't pass arguments (palette, keys) can't run these yet.
        problem {:dispatch [:studio/failure (str (:title action) ": " problem)]}
        (not (actions/available? action (context db)))
        {:dispatch [:studio/failure (str (:title action)
                                         (cond (not (actions/available? action (assoc (context db) :connected? true)))
                                               (if (get-in db [:actions :recording]) ": a macro is already recording." ": nothing is recording.")
                                               :else ": wait for the studio to connect."))]}
        :else (run-fx db action surface args then)))))

(rf/reg-event-fx :preference/confirmed
  (fn [_ [_ verb ack]] {:dispatch [:studio/toast (actions/preference-toast verb ack)]}))

(rf/reg-event-db :actions/note
  ;; Record an invocation that happened outside the registry (an evaluation
  ;; typed in the REPL console) as a step of the recording macro, if any.
  (fn [db [_ id args title]]
    (if (and (get-in db [:actions :recording]) (actions/by-id id))
      (update-in db [:actions :recording] actions/record-step (cond-> (actions/by-id id) title (assoc :title title)) args)
      db)))

(rf/reg-event-fx :actions/repeat-last
  ;; 3@@: a macro runs its steps three times; another action is invoked three times.
  (fn [{:keys [db]} [_ {:keys [count]}]]
    (if-let [{:keys [id surface args]} (get-in db [:actions :last])]
      (cond
        (nil? count) {:dispatch [:actions/invoke id surface args]}
        ;; Macros and cues take the count themselves (a cue spaces its runs by bars).
        (#{"action-macro" "cue-launch"} (namespace id)) {:dispatch [:actions/invoke id surface (assoc args :count count)]}
        ;; Through the macro step runner: each waits for the one before (an
        ;; owner command for its ack) and a refusal stops the rest.
        :else (let [run-id (str (random-uuid))]
                {:db (assoc-in db [:actions :running] {:run-id run-id :surface surface})
                 :dispatch [:action-macro/step run-id (actions/expand-steps [{:id id :args args}] count) 0]}))
      {:dispatch [:studio/toast "No action to repeat yet."]})))

;; Action macros (vim q / @)

(rf/reg-event-fx :action-macro/load [(rf/inject-cofx :action-macro/stored)]
  (fn [{:keys [db stored-macros stored-bindings stored-vim?]} _]
    (let [overrides (when (map? stored-bindings)
                      ;; Only valid keys with a rebindable action or nil (an unbound
                      ;; default): drops entries left by older builds.
                      (into {} (filter (fn [[k v]] (and (string? k) (nil? (actions/binding-problem k))
                                                        (or (and (nil? v) (contains? actions/default-bindings k))
                                                            (and (keyword? v) (actions/rebindable? (actions/by-id v)))))))
                            stored-bindings))]
      (cond-> {:db (cond-> db
                     (map? stored-macros) (update-in [:actions :macros] #(merge stored-macros %))
                     (seq overrides) (assoc-in [:actions :key-overrides] overrides)
                     stored-vim? (update :actions assoc :vim? true :vim-mode :vim/control))}
        (seq overrides) (assoc :actions/bindings overrides)
        stored-vim? (assoc :actions/vim-mode :vim/control)))))

;; Push state comes from the exact decoded projection: [:show] presents
;; keywords as strings.
(defn- view [db] (get-in db [:server-projection :view]))

(defn- controller-connected?
  "Whether a Push or generic MIDI session is connected: their free controls
  learn and run stored bindings."
  [db]
  (seq (get-in (view db) [:status :controller-sessions])))

(defn- connected-kinds
  "Device kinds of the connected controller sessions."
  [db]
  (set (map keyword (vals (get-in (view db) [:status :controller-sessions])))))

(def ^:private learn-surfaces
  "The registry surface whose actions each learnable device kind may take."
  {:push-2 :push :push-3 :push :midi :midi})

(defn- device-bindings
  "The show's stored controller bindings, or the copy this window just saved while
  that save is in flight, so a second bind builds on the first."
  [db]
  (or (get-in db [:actions :device-pending]) (get-in (view db) [:settings :controllers :action-bindings])))

(defn- learn-fx
  "Turn controller learn on or off while a row captures (#1326): the next free
  Push button or MIDI control pressed binds like a key."
  [on?]
  [:studio/http {:path "/api/devices/learn" :body {:on? on?}
                 :on-success [:actions/learn-answered] :on-failure [:actions/learn-failed on?]}])

(rf/reg-event-fx :actions/learn-answered (fn [_ _] {}))

(rf/reg-event-fx :actions/learn-failed
  (fn [_ [_ on? message]]
    (when on? {:dispatch [:studio/toast (str "Controller learn is unavailable: " message)]})))

(defn- end-learn-fx
  "Learn off when db's palette row was capturing and a controller is connected."
  [db]
  (when (and (get-in db [:ui :palette :capturing]) (controller-connected? db)) [(learn-fx false)]))

(defn- bindings-fx
  "Effects after the user's key overrides change: store, recompile, and
  leave capture."
  [db overrides]
  {:db (-> db (assoc-in [:actions :key-overrides] overrides) (update-in [:ui :palette] dissoc :capturing))
   :actions/bindings overrides
   :actions/store-bindings overrides
   ;; A key ended the capture: stop waiting for a controller press too.
   :fx (vec (end-learn-fx db))})

(rf/reg-event-fx :palette/capture
  (fn [{:keys [db]} [_ id]]
    (let [was (get-in db [:ui :palette :capturing])]
      (when (or id (get-in db [:ui :palette]))
        (cond-> {:db (-> db (assoc-in [:ui :palette :capturing] id)
                         ;; A press learned before this capture is not this capture's.
                         (assoc-in [:ui :palette :learned-before] (get-in (view db) [:status :controller-learn :learned :at])))}
          ;; Each new capture restarts the server's 10 s learn window.
          (and (controller-connected? db) (some? id) (not= id was)) (assoc :fx [(learn-fx true)])
          (and (controller-connected? db) (nil? id) (some? was)) (assoc :fx [(learn-fx false)]))))))

(defn- device-save
  "Save the show's controller bindings through the controllers settings scope,
  keeping them pending in db until the save answers. message is toasted
  once it is stored."
  [db bindings message]
  {:db (assoc-in db [:actions :device-pending] bindings)
   :fx [[:studio/http {:path "/api/settings" :body {:scope "controllers" :values {:action-bindings bindings}}
                       :on-success [:actions/device-saved message] :on-failure [:actions/device-save-failed]}]]})

(rf/reg-event-fx :actions/device-saved
  (fn [{:keys [db]} [_ message]]
    (cond-> {:db (update db :actions dissoc :device-pending)}
      message (assoc :dispatch [:studio/toast message]))))

(rf/reg-event-fx :actions/device-save-failed
  (fn [{:keys [db]} [_ message]]
    {:db (update db :actions dissoc :device-pending)
     :dispatch [:studio/failure (str "Controller binding not saved: " message)]}))

(rf/reg-fx :palette/focus-input
  (fn [_] (js/setTimeout #(some-> (.getElementById js/document "command-palette-input") .focus) 0)))

(defn- device-bind
  "Save action id on the learned control, or report why it can't take it."
  [db id {:keys [device-kind control]}]
  (let [action (actions/by-id id)
        surface (learn-surfaces device-kind)
        problem (if surface
                  (:error (actions/device-command id surface))
                  (str "Studio can't bind " (some-> device-kind name) " controls."))
        label (actions/device-control-label {:device-kind device-kind :control control})]
    (if problem
      {:db db :dispatch [:studio/failure (str label ": " problem)]}
      (device-save db (actions/device-rebind (device-bindings db) device-kind control id)
                   (str (:title action) ": " label)))))

(rf/reg-event-fx :actions/device-rebind
  (fn [{:keys [db]} [_ id learned]]
    ;; Only for the row still capturing: one press binds once.
    (when (= id (get-in db [:ui :palette :capturing]))
      (assoc (device-bind (update-in db [:ui :palette] dissoc :capturing) id learned) :palette/focus-input true))))

(defn bindable?
  "Whether a palette row can be bound to a control learned from device-kind."
  [device-kind {:keys [id register]}]
  (let [surface (learn-surfaces device-kind)]
    (boolean (and surface (nil? register) (keyword? id) (nil? (:error (actions/device-command id surface)))))))

(rf/reg-event-fx :palette/open-bind
  ;; A Push's Learn button learned a control (#1447): pick the action it runs.
  (fn [{:keys [db]} [_ learned]]
    {:db (assoc-in db [:ui :palette] {:open? true :query "" :selected 0
                                      :binding (select-keys learned [:device-kind :control :at :paired? :exclude])})}))

(defn other-direction
  "A Push 3 knob direction's partner control (:knob-2-right <-> :knob-2-left),
  or nil for any other control. Joen: a knob runs one action per direction,
  so binding one asks for the other next."
  [control]
  (when-let [[_ knob direction] (and (keyword? control) (re-matches #"(knob-[1-8])-(right|left)" (name control)))]
    (keyword (str knob "-" (if (= "right" direction) "left" "right")))))

(defn- device-clear
  "Remove action id from the stored bindings of each connected device kind
  (those whose hints are visible). {:db :fx} or nil."
  [db id f]
  (when (controller-connected? db)
    (let [stored (device-bindings db)
          cleared (reduce (fn [b kind] (f b kind id)) stored (filter (connected-kinds db) (keys stored)))]
      (when (not= stored cleared) (device-save db cleared "Controller binding removed")))))

(rf/reg-event-fx :actions/rebind
  (fn [{:keys [db]} [_ id step]]
    (let [overrides (get-in db [:actions :key-overrides])
          action (actions/by-id id)
          previous (get (actions/effective-bindings overrides) step)
          previous-id (if (vector? previous) (first previous) previous)]
      (cond
        (not (actions/rebindable? action))
        {:db (update-in db [:ui :palette] dissoc :capturing)
         :dispatch [:studio/failure "That action can't take a shortcut."]}

        (actions/binding-problem step)
        {:dispatch [:studio/toast (actions/binding-problem step)]}

        (and (get-in db [:actions :vim?]) (contains? actions/vim-mode-keys step))
        {:dispatch [:studio/toast (str step " switches vim modes while vim-style keys are on.")]}

        :else
        (update (bindings-fx db (actions/rebind overrides id step))
               :fx conj [:dispatch [:studio/toast
                                      (str (:title action) ": " (actions/binding-label step (mac?))
                                           (when (and previous-id (not= previous-id id))
                                             (str " (was " (or (:title (lookup db previous-id)) (name previous-id)) ")")))]])))))

(rf/reg-event-fx :actions/unbind
  (fn [{:keys [db]} [_ id]]
    (let [{device-db :db device-fx :fx} (device-clear db id actions/device-unbind)]
      (update (bindings-fx (or device-db db) (actions/unbind (get-in db [:actions :key-overrides]) id))
              :fx into device-fx))))

(rf/reg-event-fx :actions/reset-binding
  (fn [{:keys [db]} [_ id]]
    (let [{device-db :db device-fx :fx} (device-clear db id actions/device-reset)]
      (update (bindings-fx (or device-db db) (actions/reset-binding (get-in db [:actions :key-overrides]) id))
              :fx into device-fx))))

(rf/reg-event-fx :action-macro/record
  (fn [{:keys [db]} [_ {:keys [register]}]]
    (if-let [register (or register
                          ;; From the palette: the first empty register.
                          (first (remove #(contains? (macros db) (keyword %)) actions/registers)))]
      {:db (assoc-in db [:actions :recording] {:register register :steps []})
       :actions/key-mode :recording
       :dispatch [:studio/toast (str "Recording @" register ". Press q to stop.")]}
      {:dispatch [:studio/failure "Every register holds a macro; record into one with q and its letter."]})))

(defn title-request-steps
  "Step titles sent to the AI provider for a macro title. REPL steps go as a
  generic title: their source never leaves Studio for the provider."
  [steps]
  (mapv (fn [{:keys [id title]}]
          (if (= :repl/eval id) "Evaluate REPL code"
              (let [title (str title)] (subs title 0 (min 200 (count title))))))
        steps))

(rf/reg-event-fx :action-macro/stop
  (fn [{:keys [db]} _]
    (when-let [{:keys [register steps]} (get-in db [:actions :recording])]
      (let [db (update db :actions dissoc :recording)]
        (if (empty? steps)
          {:db db :actions/key-mode :normal :dispatch [:studio/toast (str "Nothing recorded in @" register ".")]}
          (let [db (assoc-in db [:actions :macros (keyword register)] {:steps steps})]
            {:db db :actions/key-mode :normal
             :fx [(store-fx db)
                  [:dispatch [:studio/toast (str "@" register ": " (actions/macro-title steps))]]
                  ;; Ask the configured AI provider for a better title; without one
                  ;; the step-derived title stays.
                  [:studio/http {:path "/api/actions/title" :body {:steps (title-request-steps steps)}
                                 ;; Above the server's 20 s provider bound.
                                 :timeout-ms 22000
                                 :on-success [:action-macro/titled register steps]
                                 :on-failure [:action-macro/title-unavailable]}]]}))))))

(rf/reg-event-fx :action-macro/titled
  (fn [{:keys [db]} [_ register steps {:keys [status title]}]]
    (let [macro (get (macros db) (keyword register))]
      ;; Only for the same recording, and never over a title you typed.
      (when (and (#{"accepted" :accepted} status) (string? title) (not (str/blank? title))
                 (= steps (:steps macro)) (nil? (:title macro)) (not (:renamed? macro)))
        (let [db (update-in db [:actions :macros (keyword register)] assoc :title title :generated-title? true)]
          {:db db :fx [(store-fx db)]})))))

(rf/reg-event-fx :action-macro/title-unavailable (fn [_ _] {}))

(defn- inline-steps
  "Replace steps that run another macro by its steps, so nested macros run
  in order. A macro already being expanded (a -> b -> a) is skipped, so a
  cycle runs each macro's own steps once."
  [db steps expanding]
  (vec (mapcat (fn [{:keys [id] :as step}]
                 (let [register (when (= "action-macro" (namespace id)) (keyword (name id)))]
                   (cond (nil? register) [step]
                         (contains? expanding register) []
                         ;; A recorded 3@a runs a's steps three times.
                         :else (actions/expand-steps
                                (inline-steps db (get-in (macros db) [register :steps]) (conj expanding register))
                                (get-in step [:args :count])))))
               steps)))

(rf/reg-event-fx :action-macro/run
  ;; A keyboard count arrives as a second map ({:count 3}) after the macro's own.
  (fn [{:keys [db]} [_ {:keys [register] :as opts} more]]
    (let [count (or (:count more) (:count opts))]
    (if-let [macro (get (macros db) (keyword register))]
      (let [run-id (str (random-uuid))
            steps (actions/expand-steps (inline-steps db (:steps macro) #{(keyword register)}) count)]
        {:db (cond-> (assoc-in db [:actions :running] {:register register :run-id run-id})
               ;; @@ after @a repeats @a, as in Vim.
               :always (assoc-in [:actions :last] {:id (keyword "action-macro" register) :surface :keyboard}))
         :dispatch [:action-macro/step run-id steps 0]})
      {:dispatch [:studio/toast (str "@" register " is empty.")]}))))

(rf/reg-event-fx :action-macro/step
  ;; Steps run from :macro; a repeat (3@@) keeps the surface of the action it
  ;; repeats (in the run state: an owner ack is appended to this event), so
  ;; recording and @@ see it as before.
  (fn [{:keys [db]} [_ run-id steps index]]
    (when (= run-id (get-in db [:actions :running :run-id]))
      (if-let [{:keys [id args]} (get steps index)]
        (if (false? (:recordable? (actions/by-id id)))
          ;; A step the registry no longer records (an older macro's console
          ;; toggle) is skipped, not a reason to stop.
          {:dispatch [:action-macro/step run-id steps (inc index)]}
          {:dispatch [:actions/invoke id (get-in db [:actions :running :surface] :macro) args
                      [:action-macro/step run-id steps (inc index)]]})
        {:db (update db :actions dissoc :running)}))))

(rf/reg-event-fx :action-macro/rename
  (fn [{:keys [db]} [_ register title]]
    (when (get (macros db) (keyword register))
      (let [db (-> db (update-in [:actions :macros (keyword register)] assoc
                                      :title (not-empty (str/trim (str title))) :renamed? true :generated-title? false)
                   (update-in [:ui :palette] dissoc :editing))]
        {:db db :fx [(store-fx db)]}))))

(rf/reg-event-fx :action-macro/delete
  (fn [{:keys [db]} [_ register]]
    (let [db (update-in db [:actions :macros] dissoc (keyword register))]
      {:db db :fx [(store-fx db)]})))

(rf/reg-event-db :actions/keyboard-present
  (fn [db [_ present?]]
    (if (= present? (get-in db [:ui :keyboard?])) db (assoc-in db [:ui :keyboard?] present?))))

(rf/reg-event-fx :palette/open
  (fn [{:keys [db]} [_ {:keys [shortcuts?]}]]
    (cond-> {:db (assoc-in db [:ui :palette] {:open? true :query "" :selected 0 :shortcuts? (boolean shortcuts?)})}
      ;; Reopening drops a capturing row: stop its Push learn.
      (end-learn-fx db) (assoc :fx (end-learn-fx db)))))

(rf/reg-event-fx :palette/close
  (fn [{:keys [db]} _]
    (cond-> {:db (update db :ui dissoc :palette)}
      (end-learn-fx db) (assoc :fx (end-learn-fx db)))))

(rf/reg-event-db :palette/query
  (fn [db [_ query]]
    (update-in db [:ui :palette] assoc :query query :selected 0)))

(rf/reg-event-db :palette/toggle-shortcuts
  (fn [db _] (update-in db [:ui :palette] #(-> % (update :shortcuts? not) (assoc :selected 0)))))

(rf/reg-sub ::palette (fn [db _] (get-in db [:ui :palette])))

(rf/reg-sub ::keyboard? (fn [db _] (boolean (get-in db [:ui :keyboard?]))))

(rf/reg-sub ::context (fn [db _] (context db)))

(rf/reg-sub ::cue-actions (fn [db _] (cue-actions db)))

(rf/reg-sub ::results
  :<- [::palette] :<- [::context] :<- [::cue-actions]
  (fn [[{:keys [query shortcuts? binding]} ctx cues] _]
    ;; "3 strobe": a leading count, then the query. Cues join the list once
    ;; something is typed, so the empty palette stays short (#1423).
    (let [[_ query] (actions/query-count (or query ""))
          results (actions/search query (cond-> (assoc ctx :bound-only? (and shortcuts? (not binding)))
                                          (and (not shortcuts?) (not binding) (not (str/blank? query))) (update :extra into cues)))]
      ;; Binding a learned control lists only the actions it can take.
      (if binding
        (filterv #(and (bindable? (:device-kind binding) %) (not= (:exclude binding) (:id %))) results)
        results))))

(rf/reg-event-db :palette/move
  (fn [db [_ delta count]]
    (if (pos? count)
      (update-in db [:ui :palette :selected] #(mod (+ (or % 0) delta) count))
      db)))

(rf/reg-event-db :palette/select
  (fn [db [_ index]] (assoc-in db [:ui :palette :selected] index)))

(rf/reg-event-fx :palette/run
  (fn [{:keys [db]} [_ id]]
    (if-let [learned (get-in db [:ui :palette :binding])]
      ;; Picking for a learned control binds the action instead of running it;
      ;; a knob's first direction then asks for the other (Escape skips it).
      (let [fx (device-bind (update db :ui dissoc :palette) id learned)
            partner (when-not (:paired? learned) (other-direction (:control learned)))]
        (cond-> fx
          (and partner (not (:dispatch fx)))
          ;; Without the action just bound: binding it again would move it off the first direction.
          (assoc :dispatch-later [{:ms 0 :dispatch [:palette/open-bind (assoc learned :control partner :paired? true :exclude id)]}])))
    (let [[n] (actions/query-count (get-in db [:ui :palette :query]))]
      {:db (update db :ui dissoc :palette)
       ;; After the dialog closes, so focus is back on the page when the action runs.
       :dispatch-later [{:ms 0 :dispatch (cond-> [:actions/invoke id :palette]
                                           (and n (actions/count-applies? id)) (conj {:count n}))}]}))))

(defn- cue-run-args
  "[args then] from the event tail after a cue ID: an optional args map
  ({:count n}) and an optional continuation event."
  [more]
  [(first (filter map? more)) (first (filter vector? more))])

(rf/reg-event-fx :actions/cue-run
  ;; A cue launch (#1423). One run uses the Perform launch mode; a count runs
  ;; it as a one-shot that many times, the first on the next bar line and each
  ;; next one whole bars after the last started (its length rounded up to a
  ;; bar), all on the owner's beat-clock scheduler.
  (fn [{:keys [db]} [_ cue-id & more]]
    (let [[{:keys [count]}] (cue-run-args more)
          n (min 64 (or count 1))]
      (if (<= n 1)
        {:dispatch [:studio/launch cue-id]}
        (let [cue (events/cue db cue-id)
              meter (get-in db [:show :transport :meter])
              bpm (get-in db [:show :transport :bpm])
              launch (actions/counted-launch cue bpm)
              bars (actions/repeat-bars cue meter bpm)]
          {:fx [(events/command db "schedule/post"
                                {:events [{:op :cue/launch :cue-id cue-id :launch launch :grid {:bars 1}}]}
                                [:actions/cue-run-rest cue-id launch n bars])]})))))

(rf/reg-event-fx :actions/cue-run-rest
  ;; The first launch's receipt names its beat; the rest follow from it.
  (fn [{:keys [db]} [_ cue-id launch n bars {:keys [due-beats]}]]
    (when-let [first-beat (first due-beats)]
      {:fx [(events/command db "schedule/post"
                            {:events (actions/counted-launch-events cue-id launch first-beat n bars
                                                                    (get-in db [:show :transport :meter :beats-per-bar] 4))})]})))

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

(defonce ^:private count-state
  ;; A Vim count being typed ({:n :at}), like sequence-state.
  (atom nil))

(defn reset-sequence!
  "Drop a held key prefix and count. A pointer press between two Shifts
  (Shift-click twice to add to a selection) is not Shift Shift."
  []
  (reset! sequence-state nil)
  (reset! count-state nil))

(defn handle-keydown!
  "The document keydown listener. Resolves the key through the bindings and
  invokes the action. The Neovim host keeps its keys except
  `editor-actions` chords; text fields and open dialogs keep everything but the
  global bindings."
  [event]
  (let [target (.-target event)]
    ;; A key another handler consumed (Shift+Arrow resizing a tile) still ends
    ;; a held Shift: Shift+Arrow twice within the timeout is not Shift Shift.
    (when (.-defaultPrevented event) (reset-sequence!))
    (when-not (or (.-defaultPrevented event) (.-repeat event))
      (let [editor? (some? (.closest target "#neovim-host"))
            typing? (or (text-target? target) (some? (.querySelector js/document "dialog[open]")))
            step (actions/key-step {:key (.-key event) :ctrl? (.-ctrlKey event) :meta? (.-metaKey event)
                                    :alt? (.-altKey event) :shift? (.-shiftKey event)})]
        ;; Only a physical keyboard reaches non-text targets; a soft keyboard types into fields.
        (when-not (or editor? (text-target? target)) (rf/dispatch [:actions/keyboard-present true]))
        ;; Typing in a field holds no prefix: a \ or , typed in text must not
        ;; start a Leader map that a key outside the field completes. Only
        ;; Cmd/Ctrl chords go on from there.
        (when (and step (or editor? typing?) (not (str/starts-with? step "mod+"))) (reset-sequence!))
        (when (and step (or (not (or editor? typing?)) (str/starts-with? step "mod+")))
          (let [compiled (let [modes @compiled-modes vim @vim-mode]
                           (or (get modes [@key-mode vim (when vim (get-in @rf-db/app-db [:ui :view]))])
                               (get modes [@key-mode vim nil])))
                now (.now js/Date)
                counting (when-not (or editor? typing? (actions/held-prefix @sequence-state now))
                           (actions/count-digit compiled @count-state step now))]
            (if counting
              ;; A Vim count (3@a): held until the action it multiplies.
              (do (reset! count-state counting) (.preventDefault event))
          (let [{:keys [state action binding]} (actions/resolve-key compiled @sequence-state step now)
                [action args] (if (vector? action) action [action nil])
                n (when (and (not (:pending state)) @count-state
                             (<= (- now (:at @count-state)) actions/register-timeout-ms))
                    (:n @count-state))
                args (if (and n action (actions/count-applies? action)) (assoc args :count n) args)]
            (reset! sequence-state state)
            ;; A count lasts through a prefix (3 @ a) and ends with the action.
            ;; Its timeout runs from the last key of the prefix, like the prefix's own.
            (if (:pending state)
              (swap! count-state #(when % (assoc % :at now)))
              (reset! count-state nil))
            (when (and action
                       (if editor?
                         (actions/editor-binding? binding action)
                         (or (not typing?) (actions/global-binding? binding action)))
                       ;; Space on a focused button presses the button.
                       (not (and (= "space" binding) (.closest target "button,[role=button]"))))
              ;; Escape into Normal still reaches other Escape handlers (cancel a
              ;; panel drag), as Escape in Vim both cancels and leaves Insert.
              (when-not (= :vim/normal action) (.preventDefault event))
              (let [{:keys [run] :as definition} (actions/by-id action)]
                (if (sync-action? definition)
                  ;; Synchronously, and rendered at once, so the palette's input
                  ;; has focus before the next key arrives (type straight after Cmd-K).
                  (do (rf/dispatch-sync (cond-> run args (conj args))) (r/flush))
                  (rf/dispatch [:actions/invoke action :keyboard args]))))))))))))

;; View

(rf/reg-sub ::overrides (fn [db _] (get-in db [:actions :key-overrides])))

(rf/reg-sub ::vim-mode (fn [db _] (get-in db [:actions :vim-mode])))

(rf/reg-sub ::current-view (fn [db _] (get-in db [:ui :view])))

(rf/reg-sub ::bindings :<- [::overrides] :<- [::vim-mode] :<- [::current-view]
  (fn [[overrides mode view] _] (actions/mode-bindings :normal (actions/vim-bindings mode (actions/effective-bindings overrides) view))))

(rf/reg-sub ::push-modes (fn [db _] (get-in (view db) [:status :push-modes])))
(rf/reg-sub ::controller-connected? (fn [db _] (boolean (controller-connected? db))))

(rf/reg-sub ::learning? (fn [db _] (true? (get-in (view db) [:status :controller-learn :learning?]))))

(rf/reg-sub ::device-labels
  (fn [db _]
    ;; Controller hints only while a Push or generic MIDI session is connected (#1326).
    (when (controller-connected? db)
      (actions/device-binding-labels
       (for [[kind controls] (device-bindings db) :when ((connected-kinds db) kind) [control target] controls]
         {:device-kind kind :control control :target target})))))

(rf/reg-sub ::learned (fn [db _] (get-in (view db) [:status :controller-learn :learned])))

(rf/reg-sub ::learned-before (fn [db _] (get-in db [:ui :palette :learned-before])))

(defn- key-hints [{:keys [id register]} mac? hint-bindings device-labels]
  (into [:span.palette-keys]
        (cond
          ;; Registers read as Vim writes them.
          register [^{:key register} [:kbd (str "@" register)]]
          (= :action-macro/record id) [^{:key "q"} [:kbd "q a–z"]]
          :else
          (concat
           (for [binding (take 2 (actions/bindings-for hint-bindings id))]
             ^{:key binding} [:kbd (actions/binding-label binding mac?)])
           (for [label (take 1 (get device-labels id))]
             ^{:key label} [:kbd.palette-device-key label])))))

(defn- learn-watcher
  "Binds the capturing row to the controller press learned after capture began."
  [_ _ _]
  (let [check (fn [this]
                (let [[_ id learned before] (r/argv this)]
                  ;; Learn status reaches every window; the focused one binds. A Push
                  ;; Learn press (:pick?) opens its own palette instead (#1447).
                  (when (and learned (not (:pick? learned)) (not= (:at learned) before) (.hasFocus js/document))
                    (rf/dispatch [:actions/device-rebind id learned]))))]
    (r/create-class
     {:display-name "learn-watcher"
      :component-did-mount check
      :component-did-update check
      :reagent-render (fn [_ _ _] nil)})))

(rf/reg-event-db :palette/edit
  (fn [db [_ register]] (assoc-in db [:ui :palette :editing] register)))

(defn- macro-title-editor [register title]
  (let [draft (r/atom title)
        cancelled? (atom false)]
    (fn [register _]
      [:input.palette-rename
       {:type "text" :auto-focus true :value @draft :aria-label (str "Title of macro @" register)
        :max-length 120
        :on-click #(.stopPropagation %)
        :on-change #(reset! draft (.. % -target -value))
        :on-blur #(when-not @cancelled? (rf/dispatch [:action-macro/rename register @draft]))
        :on-key-down (fn [e]
                       (.stopPropagation e)
                       (case (.-key e)
                         "Enter" (do (.preventDefault e) (rf/dispatch [:action-macro/rename register @draft])
                                     (some-> (.getElementById js/document "command-palette-input") .focus))
                         "Escape" (do (.preventDefault e) (reset! cancelled? true) (rf/dispatch [:palette/edit nil])
                                      (some-> (.getElementById js/document "command-palette-input") .focus))
                         nil))}])))

(defn- binding-capture
  "Shown in place of an action's keys while it waits for its new one."
  [id overridden?]
  [:span.palette-capture
   [:span.palette-capture-key
    {:tab-index 0 :role "textbox" :aria-label "Press the new shortcut"
     :ref #(some-> % .focus)
     :on-click #(.stopPropagation %)
     :on-blur #(rf/dispatch [:palette/capture nil])
     :on-key-down (fn [e]
                    (.preventDefault e)
                    (.stopPropagation e)
                    (let [refocus #(some-> (.getElementById js/document "command-palette-input") .focus)]
                      (case (.-key e)
                        "Escape" (do (rf/dispatch [:palette/capture nil]) (refocus))
                        ("Backspace" "Delete") (do (rf/dispatch [:actions/unbind id]) (refocus))
                        (when-let [step (actions/key-step {:key (.-key e) :ctrl? (.-ctrlKey e) :meta? (.-metaKey e)
                                                           :alt? (.-altKey e) :shift? (.-shiftKey e)})]
                          ;; Shift (also after Cmd/Ctrl or Alt) waits for the key it modifies.
                          (when-not (actions/modifier-step? step)
                            (rf/dispatch [:actions/rebind id step])
                            (when-not (actions/binding-problem step) (refocus)))))))}
    ;; The controller prompt only while the server's learn window is open.
    (if (and @(rf/subscribe [::controller-connected?]) @(rf/subscribe [::learning?])) "Press a key or a controller button…" "Press a key…")]
   [learn-watcher id @(rf/subscribe [::learned]) @(rf/subscribe [::learned-before])]
   (when overridden?
     [:button.palette-icon {:data-icon "rotate-ccw" :type "button" :title "Restore the default shortcut"
                            ;; Before blur, so the click lands while capture is open.
                            :on-mouse-down #(.preventDefault %)
                            :on-click (fn [e] (.stopPropagation e) (rf/dispatch [:actions/reset-binding id]))}])])

(defn- rebind-button [id title]
  [:button.palette-icon.palette-rebind
   {:data-icon "keyboard" :type "button" :title "Change shortcut (⌥↵)" :aria-label (str "Change shortcut for " title)
    :on-click (fn [e] (.stopPropagation e) (rf/dispatch [:palette/capture id]))}])

(defn- macro-controls [register]
  [:span.palette-macro-controls
   [:button.palette-icon {:data-icon "pencil" :type "button" :title "Rename (F2)" :aria-label (str "Rename macro @" register)
                          :on-click (fn [e] (.stopPropagation e) (rf/dispatch [:palette/edit register]))}]
   [:button.palette-icon {:data-icon "x" :type "button" :title "Delete" :aria-label (str "Delete macro @" register)
                          :on-click (fn [e] (.stopPropagation e) (rf/dispatch [:action-macro/delete register]))}]])

(rf/reg-sub ::recording (fn [db _] (get-in db [:actions :recording])))

(defn recording-indicator
  "A chip while a macro records: its register, step count and a Stop button."
  []
  (when-let [{:keys [register steps]} @(rf/subscribe [::recording])]
    [:div#macro-recording.macro-recording {:role "status" :aria-live "polite"}
     [:span.macro-recording-dot {:aria-hidden true}]
     (str "Recording @" register " · " (count steps) (if (= 1 (count steps)) " step" " steps"))
     [:button {:data-icon "square" :type "button" :on-click #(rf/dispatch [:actions/invoke :action-macro/stop :palette])} "Stop (q)"]]))

(defn vim-mode-line
  "With vim-style keys on, the mode line: the current mode in its colour.
  Pressing it switches between Normal and Control (#1424)."
  []
  (when-let [mode @(rf/subscribe [::vim-mode])]
    (let [normal? (= :vim/normal mode)]
      [:button#vim-mode.vim-mode {:type "button" :aria-live "polite"
                                  ;; Keeps focus where it was: Space on a focused
                                  ;; button would press it, not play the show.
                                  :on-mouse-down #(.preventDefault %)
                                  :title (if normal? "Normal mode: keys edit. Press i (or here) for Control." "Control mode: keys play the show. Press Escape (or here) for Normal.")
                                  :on-click #(rf/dispatch [:vim/set-mode (if normal? :vim/control :vim/normal)])}
       (str/upper-case (get-in actions/modes [mode :title]))])))

(defn push-mode-indicator
  "A chip naming the mode of each connected Push that is not in live mode."
  []
  (let [modes (->> @(rf/subscribe [::push-modes]) vals (map keyword) (remove #{:push/live}) distinct)]
    (when (seq modes)
      (into [:div#push-mode.push-mode {:role "status" :aria-live "polite"}]
            (for [mode modes]
              ^{:key (str mode)} [:span (get-in actions/modes [mode :title] (name mode))])))))

(defn- dialog-ref [node]
  (when (and node (not (.-open node))) (.showModal node)))

(defn palette []
  (let [mac? (mac?)]
    (fn []
      (when-let [{:keys [query selected shortcuts? editing capturing binding]} @(rf/subscribe [::palette])]
        (let [results @(rf/subscribe [::results])
              hint-bindings @(rf/subscribe [::bindings])
              device-labels @(rf/subscribe [::device-labels])
              overrides @(rf/subscribe [::overrides])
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
              :placeholder (cond binding (str "Pick the action for " (actions/device-control-label binding))
                                 shortcuts? "Search shortcuts"
                                 :else "Search actions and views")
              :value (or query "")
              :on-change #(rf/dispatch-sync [:palette/query (.. % -target -value)])
              :on-key-down (fn [e]
                             (case (.-key e)
                               "ArrowDown" (do (.preventDefault e) (rf/dispatch [:palette/move 1 n]))
                               "ArrowUp" (do (.preventDefault e) (rf/dispatch [:palette/move -1 n]))
                               "Enter" (do (.preventDefault e)
                                           (when-let [action (nth results selected nil)]
                                             (cond
                                               ;; Alt/Option+Enter changes the row's shortcut.
                                               (.-altKey e) (when (and (not binding) (actions/rebindable? action))
                                                              (rf/dispatch [:palette/capture (:id action)]))
                                               ;; Binding needn't run now, so availability doesn't gate it.
                                               (or binding (:available? action)) (rf/dispatch [:palette/run (:id action)]))))
                               "F2" (when-let [register (:register (nth results selected nil))]
                                      (.preventDefault e) (rf/dispatch [:palette/edit register]))
                               nil))}]
            (if binding
              [:span.palette-binding {:data-icon "link"} (actions/device-control-label binding)]
              [:button.palette-mode {:data-icon "keyboard" :type "button" :aria-pressed (boolean shortcuts?)
                                     :on-click #(rf/dispatch [:palette/toggle-shortcuts])}
               "Shortcuts"])]
           (if (zero? n)
             [:p.palette-empty (if (str/blank? query) "Nothing to show." (str "No action matches “" query "”."))]
             (into [:ul#command-palette-list.palette-list {:role "listbox" :aria-label "Actions"}]
                   (map-indexed
                    (fn [i {:keys [id title category available? register] :as action}]
                      ^{:key (str id)}
                      [:li {:id (option-id i) :role "option"
                            :aria-selected (= i selected) :aria-disabled (not available?)
                            :class [(when (= i selected) "selected") (when-not available? "unavailable")]
                            :on-mouse-move #(when (not= i selected) (rf/dispatch [:palette/select i]))
                            :on-click #(when (or binding available?) (rf/dispatch [:palette/run id]))}
                       (if (and register (= register editing))
                         [macro-title-editor register title]
                         [:span.palette-title title])
                       (when register [macro-controls register])
                       [:span.palette-category (actions/category-labels category (name category))]
                       (when (and keyboard? (not binding))
                         (if (and capturing (= id capturing))
                           [binding-capture id (actions/overridden? overrides id)]
                           [:<> [key-hints action mac? hint-bindings device-labels]
                            (when (actions/rebindable? action) [rebind-button id title])]))]))
                   results))])))))

(defn footer-hint
  "The footer's shortcut line, shown only when a physical keyboard is present."
  []
  (let [mac? (mac?)]
    (fn []
      (when @(rf/subscribe [::keyboard?])
        (into [:span#shortcut-hint]
              (interpose " · "
                         (for [[keys text] (actions/footer-hints @(rf/subscribe [::bindings]) mac?)]
                           ^{:key text} [:span [:kbd keys] " " text])))))))

(defn detect-keyboard!
  "A fine hovering pointer usually comes with a keyboard (desktop, iPad with
  Magic Keyboard). The first keydown outside a text field confirms one."
  []
  (when (fn? (aget js/window "matchMedia"))
    (when (.-matches (js/matchMedia "(hover: hover) and (pointer: fine)"))
      (rf/dispatch [:actions/keyboard-present true]))))

(defn install!
  "Listener-time setup: keyboard detection and the macros saved in this browser."
  []
  (detect-keyboard!)
  (rf/dispatch [:action-macro/load]))

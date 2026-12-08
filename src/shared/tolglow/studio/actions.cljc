(ns tolglow.studio.actions
  "One registry of the actions and view changes Studio can run, and the
  keyboard bindings that reach them (#1326). The command palette, the global
  keyboard listener and the footer hints all read this table, so an action
  is declared once and shown with the shortcuts the current device has.

  An action is data. Its :run names what already performs it: a re-frame
  event vector for client actions, or :command {:op :fields} for an owner
  command that any surface (Studio, the HTTP API) can send. Owner commands
  keep their own validation and authority rules; :surfaces can only narrow
  where an action is offered, never grant something the owner refuses.
  :params declares the arguments a command action takes from its caller.
  :continues? marks an event action whose event takes a trailing event to
  dispatch once its owner command is acknowledged (a macro's next step).

  Bindings are a separate table from actions. A binding is a sequence of key
  steps separated by spaces: \"b\", \"mod+k\", \"shift shift\", \"@ @\". A
  step is a key name with optional mod+/alt+ prefixes; mod is Cmd or Ctrl.
  `resolve-key` turns a stream of key steps into actions, holding a prefix
  that may still complete a longer binding."
  (:require [clojure.string :as str]
            [tolglow.studio.page-routes :as pages]))

(def surfaces
  "Every place an action can be offered from."
  #{:palette :keyboard :midi :push :api :mcp :scheduler :agent :macro})

(def ^:private view-actions
  (vec (for [{:keys [route label icon]} pages/navigation]
         {:id (keyword "view" (name route))
          :title (str "Go to " label)
          :category :view
          :icon icon
          :keywords ["view" "page" "open" (name route)]
          :run [:studio/set-view route]
          :repeatable? false})))

(def ^:private client-actions
  "Client (re-frame event) actions in palette order within each category."
  (into
   [{:id :palette/open :title "Open command palette" :category :studio
     :keywords ["command" "search" "actions" "find"] :run [:palette/open]
     :recordable? false :repeatable? false}
    {:id :palette/shortcuts :title "Show keyboard shortcuts" :category :studio
     :keywords ["help" "keys" "bindings" "cheat sheet"] :run [:palette/open {:shortcuts? true}]
     :recordable? false :repeatable? false}
    {:id :studio/filter :title "Filter this view" :category :studio
     :keywords ["search" "find" "rows" "narrow"] :run [:row/focus-filter]
     :recordable? false :repeatable? false}
    {:id :studio/dropdown-hover :title "Open dropdowns on hover" :category :studio
     ;; An experiment (#1538): toggles; the choice is stored in this browser.
     :keywords ["picker" "select" "list" "menu" "mouse" "setting"] :run [:dropdown/toggle-hover]
     :recordable? false :repeatable? false}
    {:id :action/repeat-last :title "Repeat last action" :category :studio
     :keywords ["again" "redo" "vim" "@@"] :run [:actions/repeat-last]
     :recordable? false :repeatable? false}
    {:id :action-macro/record :title "Record macro" :category :macro
     :keywords ["vim" "q" "record" "sequence"] :run [:action-macro/record]
     :recordable? false :repeatable? false :requires #{:not-recording}}
    {:id :action-macro/stop :title "Stop recording macro" :category :macro
     :keywords ["vim" "q" "finish"] :run [:action-macro/stop]
     :recordable? false :repeatable? false :requires #{:recording}}
    {:id :action-macro/run :title "Run macro" :category :macro
     :keywords ["vim" "@" "play" "replay"] :run [:action-macro/run]
     :recordable? false :palette? false}
    {:id :show/blackout-toggle :title "Toggle blackout" :category :show
     :keywords ["dark" "kill" "black"] :run [:studio/blackout-toggle] :requires #{:connected} :continues? true}
    {:id :show/transport-toggle :title "Play or pause transport" :category :show
     :keywords ["play" "pause" "stop" "start" "clock"] :run [:studio/transport-toggle] :requires #{:connected} :continues? true}
    {:id :show/end-all :title "End every running cue" :category :show
     :keywords ["stop" "release" "clear" "instances"] :run [:studio/end-all] :requires #{:connected}}
    {:id :room/fog :title "Pump fog into the room" :category :show
     :keywords ["haze" "smoke" "plume" "atmosphere" "more fog"] :run [:studio/preview-burst]}
    {:id :show/export :title "Export show" :category :show
     :keywords ["save" "download" "backup" "file"] :run [:studio/export] :repeatable? false}
    {:id :show/checkpoints :title "Open checkpoints" :category :show
     :keywords ["snapshot" "restore" "save point"] :run [:checkpoints/open] :repeatable? false}
    {:id :show/operator-history :title "Open operator history" :category :show
     :keywords ["undo" "redo" "history" "changes"] :run [:operator-history/open] :repeatable? false}
    {:id :perform/toggle-edit :title "Toggle cue grid editing" :category :perform :view :perform
     :keywords ["edit" "grid" "arrange" "cells"] :run [:studio/toggle-edit]}
    {:id :repl/eval :title "Evaluate in the REPL" :category :develop
     :keywords ["clojure" "eval" "code"] :run [:repl/background-eval] :continues? true :requires #{:connected}
     ;; A macro step: what you evaluate in the REPL while recording.
     :surfaces #{:macro} :repeatable? false}
    {:id :repl/toggle :title "Toggle REPL console" :category :develop
     ;; Opening the console is how you reach the REPL; what you evaluate is the step.
     :keywords ["console" "clojure" "eval" "quake"] :run [:repl/toggle] :repeatable? false :recordable? false}
    {:id :vim/style :title "Use vim-style keys" :category :studio
     :keywords ["vim" "modal" "normal" "control" "leader" "setting"] :run [:vim/set-style]
     :recordable? false :repeatable? false}
    {:id :vim/normal :title "Normal mode (edit)" :category :studio
     :keywords ["vim" "mode" "edit" "escape"] :run [:vim/set-mode :vim/normal]
     :recordable? false :repeatable? false :requires #{:vim}}
    {:id :vim/control :title "Control mode (play the show)" :category :studio
     :keywords ["vim" "mode" "insert" "play" "perform"] :run [:vim/set-mode :vim/control]
     :recordable? false :repeatable? false :requires #{:vim}}
    {:id :tabs/next :title "Next view tab" :category :studio
     :keywords ["tab" "switch"] :run [:view-tabs/step 1 true]}
    {:id :tabs/previous :title "Previous view tab" :category :studio
     :keywords ["tab" "switch" "back"] :run [:view-tabs/step -1 true]}
    {:id :tabs/reopen :title "Reopen closed view tab" :category :studio
     :keywords ["tab" "undo close" "restore"] :run [:view-tabs/reopen]}]
   view-actions))

(def ^:private client-surfaces
  "Where a re-frame event action can run: inside Studio only."
  #{:palette :keyboard :midi :push :macro})

(def command-actions
  "Owner-command actions. They run from Studio through the shared command
  path and from the HTTP API through /api/actions/invoke. :params are merged
  over :fields, so a caller supplies a value but never the op."
  [{:id :show/blackout-set :title "Set blackout" :category :show
    :keywords ["dark" "kill" "black"]
    :command {:op :blackout/set} :params {:value {:type "boolean"}} :required [:value]
    :surfaces #{:api :mcp :scheduler :macro :midi :push}}
   {:id :show/master-set :title "Set master level" :category :show
    :keywords ["grand master" "dimmer" "level"]
    :command {:op :master/set} :params {:value {:type "number" :minimum 0 :maximum 1}} :required [:value]
    :surfaces #{:api :mcp :scheduler :macro :midi :push}}
   ;; Transport is not a scheduled-event action, so these are not offered to
   ;; the scheduler; agents (run_action) may start and stop the clock.
   {:id :show/play :title "Play transport" :category :show
    :keywords ["start" "clock" "transport"]
    :command {:op :transport/set :fields {:transport {:playing? true}}} :requires #{:connected}
    :surfaces (disj surfaces :scheduler)}
   {:id :show/pause :title "Pause transport" :category :show
    :keywords ["stop" "clock" "transport"]
    :command {:op :transport/set :fields {:transport {:playing? false}}} :requires #{:connected}
    :surfaces (disj surfaces :scheduler)}
   ;; Holds protect performers from agents: only people clear them.
   {:id :show/clear-holds :title "Clear performer holds" :category :show
    :keywords ["release" "agents" "holds" "override"]
    :command {:op :holds/clear} :requires #{:connected}
    :surfaces (disj surfaces :scheduler :agent)}
   ;; Operator reactions to the last agent change (#838). An agent may not
   ;; rate its own work, so these are never offered to agents or the scheduler.
   {:id :agent/like :title "Like the last agent change" :category :show
    :keywords ["agent" "good" "thumbs up" "preference"]
    :command {:op :preference/signal :fields {:signal :like}} :requires #{:connected}
    :on-ack [:preference/confirmed "Liked"]
    :params {:decision-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :agent/dislike :title "Dislike the last agent change" :category :show
    :keywords ["agent" "bad" "thumbs down" "preference"]
    :command {:op :preference/signal :fields {:signal :dislike}} :requires #{:connected}
    :on-ack [:preference/confirmed "Disliked"]
    ;; The owner checks the reason against tolglow.preference/reasons.
    :params {:reason {:type "string"} :decision-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :agent/keep :title "Keep the last agent change" :category :show
    :keywords ["agent" "keep" "pin" "preference"]
    :command {:op :preference/signal :fields {:signal :keep}} :requires #{:connected}
    :on-ack [:preference/confirmed "Kept"]
    :params {:decision-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   ;; Push overlays (#1326): the show presses the overlay's button on each
   ;; connected Push that has it (tolglow.show/push-mode-set!). Hardware
   ;; modes stay with people, so agents and the scheduler don't get them.
   {:id :push/open-cue-grid :title "Open the Push cue grid" :category :push
    :keywords ["select" "launches" "pads" "mode"]
    :command {:op :push/mode-set :fields {:mode :push/cue-grid}} :requires #{:connected}
    :params {:session-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :push/open-step-editor :title "Open the Push step editor" :category :push
    :keywords ["steps" "sequence" "composition" "mode"]
    :command {:op :push/mode-set :fields {:mode :push/step-editor}} :requires #{:connected}
    :params {:session-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :push/open-macro-draft :title "Open the Push macro draft" :category :push
    :keywords ["composition" "draft" "macro" "mode"]
    :command {:op :push/mode-set :fields {:mode :push/macro-draft}} :requires #{:connected}
    :params {:session-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :push/open-studio :title "Open Studio on the Push" :category :push
    :keywords ["navigate" "views" "actions" "pads" "mode"]
    :command {:op :push/mode-set :fields {:mode :push/studio}} :requires #{:connected}
    :params {:session-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :push/open-auto-page :title "Open the Push auto page" :category :push
    :keywords ["auto" "layout" "one-shots" "filter" "cues" "pads" "mode"]
    :command {:op :push/mode-set :fields {:mode :push/auto-page}} :requires #{:connected}
    :params {:session-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}
   {:id :push/close-overlay :title "Close the Push overlay" :category :push
    :keywords ["close" "overlay" "exit" "mode"]
    :command {:op :push/mode-set :fields {:mode :push/live}} :requires #{:connected}
    :params {:session-id {:type "string"}}
    :surfaces #{:palette :keyboard :midi :push :api :macro}}])

(defn- label [x] (cond (keyword? x) (subs (str x) 1) (nil? x) nil :else (str x)))

(defn preference-toast
  "What a surface shows once the owner accepts a preference press (#838):
  which agent change it counted for, at which zero-based bar (as Studio's
  timeline and the scheduler count), and whether it weighs
  anything. verb is \"Liked\", \"Disliked\" or \"Kept\"."
  [verb {:keys [bound weight]}]
  (str verb " "
       (if bound
         (str "the agent's " (label (:op bound)) " at bar " (long (or (:bar bound) 0)))
         "with no recent agent change to credit")
       (when (and (number? weight) (zero? weight)) " (no operator input in the last 4 bars, so it weighs 0)")
       "."))

(def actions
  "Every action: client actions, then owner-command actions."
  (into (mapv #(update % :surfaces (fnil identity client-surfaces)) client-actions)
        command-actions))

(def by-id (into {} (map (juxt :id identity)) actions))

(defn command-for
  "The owner command {:op ... fields} that runs command action with args, or
  {:error message} when an argument is missing, unknown or of the wrong type."
  [action args]
  (let [{:keys [params required command]} action
        bad-args? (not (or (nil? args) (map? args)))
        args (if (map? args) args {})
        unknown (remove #(contains? params %) (keys args))
        missing (remove #(contains? args %) required)
        type-ok? (fn [{:keys [type minimum maximum]} v]
                   (case type
                     "boolean" (boolean? v)
                     "number" (and (number? v) (or (nil? minimum) (>= v minimum)) (or (nil? maximum) (<= v maximum)))
                     "string" (string? v)
                     true))
        wrong (remove (fn [[k v]] (type-ok? (params k) v)) (select-keys args (keys params)))]
    (cond
      (nil? command) {:error "Not an owner-command action"}
      bad-args? {:error "Arguments must be an object"}
      (seq unknown) {:error (str "Unknown argument " (name (first unknown)))}
      (seq missing) {:error (str "Missing argument " (name (first missing)))}
      (seq wrong) {:error (str "Invalid " (name (ffirst wrong)))}
      :else (merge (:fields command) args {:op (:op command)}))))

(defn describe
  "The public description of an action for a surface's catalog."
  [action]
  (cond-> (select-keys action [:id :title :category :keywords :view])
    (:command action) (assoc :params (or (:params action) {}) :required (vec (:required action)))))

(def category-labels
  {:cue "Cue" :studio "Studio" :show "Show" :view "View" :perform "Perform" :develop "Develop" :macro "Macro" :push "Push"})

(defn allowed?
  "Whether action may be offered from surface. Actions without :surfaces are
  offered everywhere except where :recordable?/:repeatable? say otherwise."
  [action surface]
  (and (some? action)
       (contains? (or (:surfaces action) surfaces) surface)
       (not (and (= :palette surface) (false? (:palette? action))))
       (not (and (= :macro surface) (false? (:recordable? action))))))

(def human-only-ops
  "Owner ops an agent never runs through the registry, whatever an action's
  :surfaces say: human master, blackout and holds stay authoritative (as
  the scheduler's check-authority keeps them for agent plans)."
  #{:master/set :blackout/set :holds/clear :holds/release-session})

(defn surface-command
  "The owner command {:op ...} that registry action id runs with args from
  surface, or {:error message}: unknown id, not an owner command, not
  offered on surface, bad args, or (surface :agent) a human-only op."
  [id args surface]
  (let [action (by-id (if (string? id) (keyword id) id))
        command (when action (command-for action args))]
    (cond
      (nil? action) {:error (str "Unknown action " id)}
      (not (:command action)) {:error (str (subs (str (:id action)) 1) " runs only in Studio")}
      (not (allowed? action surface)) {:error (str (subs (str (:id action)) 1) " is not offered to " (name surface))}
      (:error command) command
      (and (= :agent surface) (human-only-ops (:op command)))
      {:error "Human master, blackout and holds stay authoritative: agents cannot run that action"}
      :else command)))

(defn available?
  "Whether action can run now, given context {:connected? bool}."
  [action {:keys [connected? recording vim?]}]
  (every? (fn [requirement] (case requirement
                               :connected connected?
                               :vim (boolean vim?)
                               :recording (some? recording)
                               :not-recording (nil? recording)
                               true))
          (:requires action)))

;; Modes

(def modes
  "Every mode a binding can be limited to: Studio's own keyboard modes and
  the modes a Push session is in. A binding row with no :mode applies in
  every mode."
  {:normal {:title "Normal" :source :studio}
   :recording {:title "Recording macro" :source :studio}
   :push/live {:title "Push: live" :source :push}
   :push/cue-grid {:title "Push: cue grid (Select or Reorder)" :source :push}
   :push/step-editor {:title "Push: step editor" :source :push}
   :push/macro-draft {:title "Push: macro draft" :source :push}
   :push/studio {:title "Push: Studio" :source :push}
   :push/user {:title "Push: User pads" :source :push}
   :push/auto-page {:title "Push: auto page" :source :push}
   ;; Vim-style keys (#1424): Normal edits, Control plays the show.
   :vim/normal {:title "Normal" :source :studio}
   :vim/control {:title "Control" :source :studio}})

;; MIDI and controller bindings

(def device-labels
  "Display names of controller kinds in binding labels."
  {:push-2 "Push 2" :push-3 "Push 3" :x-touch "X-Touch" :midi "MIDI"})

(defn binding-target
  "[id args] for a binding target written as an action id or [id args]."
  [target]
  (if (vector? target) [(first target) (second target)] [target nil]))

(defn- target-shape? [target]
  (or (keyword? target) (and (vector? target) (<= 1 (count target) 2) (keyword? (first target)))))

(defn device-rows
  "A controller binding as rows [{:mode m-or-nil :target t}]. It is written
  as a target (every mode), one row {:mode :target}, or a vector of rows; a
  row without :mode applies in every mode. nil when the shape is wrong."
  [binding]
  (let [row? #(and (map? %) (contains? % :target) (every? #{:mode :target} (keys %)))]
    (cond
      (row? binding) [binding]
      (and (vector? binding) (seq binding) (every? row? binding)) binding
      (target-shape? binding) [{:target binding}])))

(defn device-target
  "The target of binding rows in mode: the row naming mode, else the row
  without one, else nil."
  [binding mode]
  (let [rows (device-rows binding)]
    (:target (or (some #(when (= mode (:mode %)) %) rows)
                 (some #(when (nil? (:mode %)) %) rows)))))

(defn device-command
  "The owner command a controller binding runs on surface (:push or
  :midi), or {:error message}. Only owner-command actions reach a JVM
  surface; Studio's own actions run in the browser."
  [target surface]
  (let [[id args] (binding-target target)
        action (by-id id)]
    (cond
      (not (target-shape? target)) {:error "A binding target is an action id or [id args]"}
      (nil? action) {:error (str "Unknown action " id)}
      (not (:command action)) {:error (str id " runs only in Studio")}
      (not (allowed? action surface)) {:error (str id " is not offered on " (name surface))}
      :else (command-for action args))))

(defn device-rows-error
  "Why controller binding rows can't be used on surface, else nil."
  [binding surface]
  (if-let [rows (device-rows binding)]
    (let [ids (map :mode rows)]
      (or (some (fn [{:keys [mode target]}]
                  (cond (and (some? mode) (or (not= :push surface) (not= :push (get-in modes [mode :source]))))
                        (str mode " is not a " (name surface) " mode")
                        :else (:error (device-command target surface))))
                rows)
          (when-not (apply distinct? ids) "Each mode takes one row")))
    "A binding is an action id, [id args], {:mode :target} or a vector of those"))

(defn- binds-action? [binding action-id]
  (some #(= action-id (first (binding-target (:target %)))) (device-rows binding)))

(defn device-unbind
  "Stored device bindings ({device-kind {control binding}}) without any
  control of device-kind that runs action-id."
  [bindings device-kind action-id]
  (let [kept (into {} (remove (fn [[_ b]] (binds-action? b action-id))) (get bindings device-kind))]
    (if (seq kept) (assoc bindings device-kind kept) (dissoc (or bindings {}) device-kind))))

(defn device-rebind
  "Stored device bindings with control of device-kind running target (an
  action id or [id args]), as keyboard rebinding does: the action's other
  control on that device is cleared, and a control taken from another
  action moves over."
  [bindings device-kind control target]
  (let [[id] (binding-target target)]
    (assoc-in (device-unbind bindings device-kind id) [device-kind control] target)))

(defn device-reset
  "Stored device bindings with action-id's binding on device-kind removed.
  Devices have no default bindings, so this is device-unbind."
  [bindings device-kind action-id]
  (device-unbind bindings device-kind action-id))

(defn midi-control
  "{:channel :type :number} of a generic MIDI control keyword, :ch1-note-36 or
  :ch16-cc-20 (channels count from 1), else nil."
  [control]
  (when-let [[_ ch type n] (and (keyword? control) (re-matches #"ch(\d{1,2})-(note|cc)-(\d{1,3})" (name control)))]
    (let [ch (parse-long ch) n (parse-long n)]
      (when (and (<= 1 ch 16) (<= 0 n 127))
        {:channel (dec ch) :type (keyword type) :number n}))))

(defn midi-control-id
  "The control keyword of a generic MIDI control (channel counts from 0)."
  [channel type number]
  (keyword (str "ch" (inc channel) "-" (name type) "-" number)))

(defn device-control-label
  "A controller binding's label: \"Push 3: Note\", \"Push 2: CC 90\",
  \"MIDI: ch 1 CC 20\" (a map or midi-control keyword)."
  [{:keys [device-kind control]}]
  (str (get device-labels device-kind (some-> device-kind name)) ": "
       (cond (midi-control control) (let [{:keys [channel type number]} (midi-control control)]
                                      (str "ch " (inc channel) (if (= :note type) " note " " CC ") number))
             (keyword? control) (str/capitalize (str/replace (name control) "-" " "))
             (integer? control) (str "CC " control)
             (map? control) (str "ch " (inc (or (:channel control) 0))
                                 (if (contains? control :note) (str " note " (:note control)) (str " CC " (:controller control))))
             :else (str control))))

(defn device-binding-labels
  "{action-id [label ...]} for controller bindings [{:device-kind :control
  :target}], for the palette's shortcut hints. :target may be binding rows;
  a row limited to a mode adds the mode's title in parentheses."
  [bindings]
  (reduce (fn [acc {:keys [target] :as b}]
            (reduce (fn [acc {:keys [mode target]}]
                      (update acc (first (binding-target target)) (fnil conj [])
                              (cond-> (device-control-label b)
                                mode (str " (" (get-in modes [mode :title] (name mode)) ")"))))
                    acc (device-rows target)))
          {} bindings))

;; Keyboard bindings

(def default-bindings
  "Keyboard binding -> action id. :global bindings also fire while a text
  field has focus (never inside the Neovim host)."
  (into {"mod+k" :palette/open
         "shift shift" :palette/open
         "?" :palette/shortcuts
         "/" :studio/filter
         "@ @" :action/repeat-last
         "b" :show/blackout-toggle
         "space" :show/transport-toggle
         "mod+`" :repl/toggle}
        ;; Cmd/Ctrl+digit: a bare digit is a Vim count (3@a) (Joen, Dec 7).
        (map (fn [{:keys [shortcut route]}] [(str "mod+" shortcut) (keyword "view" (name route))]))
        pages/navigation))

(def control-actions
  "Client actions that play the show. With vim-style keys they fire only in
  Control mode (#1424), so keys typed in Normal mode never change the
  lights; owner-command actions count too."
  #{:show/blackout-toggle :show/transport-toggle :show/end-all})

(def vim-mode-keys
  "Keys that switch vim modes or start Leader maps while vim-style keys are
  on, so they can't be rebound then: i, Escape, Leader (\\) and
  LocalLeader (,)."
  #{"i" "escape" "\\" ","})

(defn control-action?
  "Whether action id plays the show (see `control-actions`): also every
  owner command on the show itself (blackout, master, transport, holds);
  agent preferences and Push overlays don't change the lights."
  [id]
  (or (contains? control-actions id)
      (= "cue-launch" (some-> id namespace))
      (and (some? (:command (by-id id))) (= "show" (namespace id)))))

(def leader
  "The vim-style <Leader> key step (#1424)."
  "\\")

(def local-leader
  "The vim-style <LocalLeader> key step: maps for the current view."
  ",")

(def ^:private view-letters
  "The letter after <Leader> g that goes to each view."
  {:perform "p" :compose "c" :rig "r" :library "d" :assistant "a" :connections "n" :develop "e" :debug "b"})

(def leader-maps
  "Mnemonic <Leader> maps (key steps after Leader) -> action id (#1424):
  g go to a view, s show, a agent, m macro, t tab, p Push, d develop;
  Leader Leader opens the palette, as in many Vim setups."
  (into {"\\" :palette/open "?" :palette/shortcuts "/" :studio/filter "." :action/repeat-last "v" :vim/style "h" :studio/dropdown-hover
         "s b" :show/blackout-toggle "s t" :show/transport-toggle "s p" :show/play "s s" :show/pause
         "s e" :show/end-all "s h" :show/clear-holds "s x" :show/export "s c" :show/checkpoints
         "s o" :show/operator-history "s f" :room/fog
         "a l" :agent/like "a d" :agent/dislike "a k" :agent/keep
         "m r" :action-macro/record "m s" :action-macro/stop
         "t n" :tabs/next "t p" :tabs/previous "t u" :tabs/reopen
         "p c" :push/open-cue-grid "p s" :push/open-step-editor "p m" :push/open-macro-draft
         "p o" :push/open-studio "p a" :push/open-auto-page "p x" :push/close-overlay
         "d r" :repl/toggle}
        (for [{:keys [route]} pages/navigation :let [letter (view-letters route)] :when letter]
          [(str "g " letter) (keyword "view" (name route))])))

(def local-leader-maps
  "Mnemonic <LocalLeader> maps per view: view -> {key steps -> action id}."
  {:perform {"e" :perform/toggle-edit}})

(defn leader-bindings
  "Keyboard bindings of the Leader maps, plus view's LocalLeader maps."
  [view]
  (merge (into {} (map (fn [[keys id]] [(str leader " " keys) id])) leader-maps)
         (into {} (map (fn [[keys id]] [(str local-leader " " keys) id])) (get local-leader-maps view))))

(defn leader-mappable?
  "Whether action should have a Leader or LocalLeader map: offered on the
  keyboard, needing no arguments, and not a mode switch (i, Escape)."
  [action]
  (and (allowed? action :keyboard) (not (false? (:palette? action))) (empty? (:required action))
       (not (#{:vim/normal :vim/control} (:id action)))))

(defn vim-bindings
  "base (keyboard bindings, binding -> target) for vim-style mode in view,
  or base itself when vim-style keys are off (mode nil). Both modes add the
  Leader maps and view's LocalLeader maps. Control keeps every binding and
  adds Escape for Normal; Normal drops the bindings that play the show and
  adds i for Control, as Insert in Vim (#1424)."
  ([mode base] (vim-bindings mode base nil))
  ([mode base view]
   (let [target-ids (fn [bindings] (set (map (comp first binding-target) (vals bindings))))
         ;; An action the user unbound (a default key, now none) loses its maps too.
         unbound (remove (target-ids base) (target-ids default-bindings))
         leaders (into {} (remove (fn [[_ id]] (some #{id} unbound))) (leader-bindings view))
         ;; A key bound alone to Leader or LocalLeader would end every map at once.
         with-leaders (merge leaders (apply dissoc base vim-mode-keys))]
     (case mode
       :vim/control (assoc with-leaders "escape" :vim/normal)
       :vim/normal (-> (into {} (remove (fn [[_ target]] (control-action? (first (binding-target target))))) with-leaders)
                       (assoc "i" :vim/control))
       base))))

(def global-actions
  "Actions whose Cmd/Ctrl chords also work while typing in a field (mod+k,
  mod+`, or whatever chord the user rebinds them to)."
  #{:palette/open :repl/toggle})

(def editor-actions
  "Actions whose chords also reach past the Neovim host, which otherwise
  keeps every key (Ctrl-K is a Vim digraph)."
  #{:repl/toggle})

(defn global-binding?
  "Whether binding (resolved to action id) fires while typing in a field."
  [binding id]
  (and (str/starts-with? (str binding) "mod+") (contains? global-actions id)))

(defn editor-binding?
  "Whether binding (resolved to action id) reaches past the Neovim host."
  [binding id]
  (and (str/starts-with? (str binding) "mod+") (contains? editor-actions id)))

(def ^:private named-keys
  {" " "space" "Spacebar" "space" "Escape" "escape" "Esc" "escape" "Enter" "enter" "Tab" "tab"
   "ArrowUp" "up" "ArrowDown" "down" "ArrowLeft" "left" "ArrowRight" "right"
   "Backspace" "backspace" "Delete" "delete" "Shift" "shift" "Control" "control"
   "Meta" "meta" "Alt" "alt"})

(defn key-step
  "The binding step for a key event map {:key :ctrl? :meta? :alt? :shift?},
  or nil for a lone Control, Meta or Alt press. Letters are lower-cased.
  A printable character already carries the modifiers that typed it, so
  Shift (\"?\", \"@\"), Option and AltGr (Ctrl+Alt, \"@\" on Nordic and
  German layouts) are dropped from it; Shift stays on named keys
  (shift+enter) and on Cmd/Ctrl chords (mod+shift+k), never on Space."
  [{:keys [key ctrl? meta? alt? shift?]}]
  (let [k (or (named-keys key)
              (when (= 1 (count key)) (str/lower-case key))
              (some-> key str/lower-case))
        printable? (= 1 (count key))
        alt-gr? (and printable? alt? ctrl? (not meta?))
        mod? (and (or ctrl? meta?) (not alt-gr?))]
    (when (and k (not (#{"control" "meta" "alt"} k)))
      (str (when mod? "mod+")
           (when (and alt? (not printable?)) "alt+")
           (when (and shift? (or mod? (not printable?)) (not (#{"shift" "space"} k))) "shift+")
           k))))

(defn- prefix? [steps binding-steps]
  (and (< (count steps) (count binding-steps))
       (= steps (subvec binding-steps 0 (count steps)))))

(def sequence-timeout-ms
  "How long a held Shift waits for the second Shift of Shift Shift: short,
  since Shift is also held to type."
  400)

(def register-timeout-ms
  "How long other held prefixes (q, @) wait for their register."
  1500)

(def registers
  "Vim-style macro registers: a to z."
  (mapv str "abcdefghijklmnopqrstuvwxyz"))

(defn- parse-long* [digit] #?(:clj (Long/parseLong digit) :cljs (js/parseInt digit 10)))

(defn- target-id [target] (if (vector? target) (first target) target))

(def reserved-keys
  "Keys a rebinding may not take: the macro prefixes (q, @), Shift (Shift
  Shift), Escape (closes dialogs) and, without Cmd/Ctrl or Alt, the keys that
  operate the page (Enter, Tab, arrows, Backspace, Delete)."
  #{"q" "@" "shift" "escape" "enter" "tab" "up" "down" "left" "right" "backspace" "delete"})

(defn modifier-step?
  "Whether step is only modifiers so far (\"shift\", \"mod+shift\"): capture
  waits for the key they modify."
  [step]
  (contains? #{"shift" "control" "meta" "alt"} (last (str/split (str step) #"\+"))))

(defn rebindable?
  "Whether action can get a user key binding: keyboard-reachable registry
  actions other than recording (q) and recorded macros (@ register)."
  [action]
  (and action (not (:register action)) (not= :action-macro/record (:id action))
       (allowed? action :keyboard)))

(defn binding-problem
  "Why step can't be a user binding, or nil. One key step (a chord such as
  mod+shift+k counts as one); sequences stay built in."
  [step]
  (cond (or (nil? step) (str/blank? step)) "Press a key"
        (contains? reserved-keys step) (str step " is reserved")
        (modifier-step? step) "Press the key to go with the modifiers"
        (re-find #" " step) "Bind a single key or chord"))

(defn effective-bindings
  "defaults with the user's overrides: binding -> target, where a nil target
  removes that default."
  ([overrides] (effective-bindings default-bindings overrides))
  ([defaults overrides]
   (into {} (remove (comp nil? val)) (merge defaults overrides))))

(defn- clear-keys
  "Overrides without id's single-key bindings. A default of id becomes nil
  (removed); a key id took from another action goes back to it. Sequences
  (shift shift, @ @) stay: they can't be bound again."
  [defaults overrides id]
  (reduce (fn [o [binding target]]
            (cond (not= id (target-id target)) o
                  (re-find #" " binding) o
                  (= id (target-id (get defaults binding))) (assoc o binding nil)
                  :else (dissoc o binding)))
          overrides (effective-bindings defaults overrides)))

(defn rebind
  "Overrides after binding step to action id: id's other keys are removed
  and step's previous action loses it."
  ([overrides id step] (rebind default-bindings overrides id step))
  ([defaults overrides id step]
   (assoc (clear-keys defaults overrides id) step id)))

(defn unbind
  "Overrides with every key of action id removed."
  ([overrides id] (unbind default-bindings overrides id))
  ([defaults overrides id]
   (clear-keys defaults overrides id)))

(defn reset-binding
  "Overrides with id's keys back to its defaults, taking a default key back
  from an action that took it since."
  ([overrides id] (reset-binding default-bindings overrides id))
  ([defaults overrides id]
   (into {} (remove (fn [[binding target]]
                      (or (= id (target-id target)) (= id (target-id (get defaults binding))))))
         overrides)))

(defn overridden?
  "Whether the user's overrides change action id's keys."
  ([overrides id] (overridden? default-bindings overrides id))
  ([defaults overrides id]
   ;; Also when another action took one of id's default keys.
   (boolean (some (fn [[binding target]]
                    (or (= id (target-id target)) (= id (target-id (get defaults binding)))))
                  overrides))))

(defn count-digit
  "Vim count state after key step, or nil when step is not part of a count:
  1-9 start one, 0 only continues it, and a digit bound in the current
  table (compiled) stays a binding. state is {:n :at} or nil."
  [compiled state step now]
  (let [live (when (and state (<= (- now (:at state)) register-timeout-ms)) state)]
    (when (and (re-matches #"[0-9]" (str step)) (not (contains? compiled [step]))
               (or live (not= "0" step)))
      {:n (min 100 (+ (* 10 (:n live 0)) (parse-long* step))) :at now})))

(defn count-applies?
  "Whether a count prefix applies to action id: running a macro (3@a),
  repeating the last action (3@@) or launching a cue (#1423)."
  [id]
  (or (= :action/repeat-last id) (contains? #{"action-macro" "cue-launch"} (namespace id))))

(defn mode-bindings
  "Keyboard bindings in mode, binding -> action id or [id args], over base
  (default-bindings with the user's overrides).
  :normal adds `q <register>` (record) and `@ <register>` (run) to the
  defaults; :recording replaces the q-prefixes with a bare `q` that stops,
  as in Vim."
  ([mode] (mode-bindings mode default-bindings))
  ([mode default-bindings]
  ;; @ <register> names the macro's own action, so running it is a step like
  ;; any other when another macro records.
  (let [runs (into {} (map (fn [r] [(str "@ " r) (keyword "action-macro" r)])) registers)]
    (case mode
      :recording (merge default-bindings runs {"q" :action-macro/stop})
      (merge default-bindings runs
             (into {} (map (fn [r] [(str "q " r) [:action-macro/record {:register r}]])) registers))))))

(defn compile-bindings
  "Split each binding string into its vector of steps."
  [bindings]
  (into {} (map (fn [[binding id]] [(str/split binding #" ") id])) bindings))

(defn held-prefix
  "The steps of sequence state still held at now (Shift for
  `sequence-timeout-ms`, others for `register-timeout-ms`), or nil once
  it has expired."
  [state now]
  (let [pending (:pending state)
        timeout (if (= ["shift"] pending) sequence-timeout-ms register-timeout-ms)]
    (when (and (seq pending) (<= (- now (:at state 0)) timeout)) pending)))

(defn resolve-key
  "Feed one key step to the sequence resolver. state is {:pending [steps]
  :at ms} or nil; compiled is (compile-bindings bindings). Returns
  {:state next-state :action id-or-nil :binding string-or-nil}. An exact
  match fires at once; a prefix of a longer binding is held (Shift for
  `sequence-timeout-ms`, others for `register-timeout-ms`); anything else
  drops the held prefix and is tried on its own."
  [compiled state step now]
  (let [held (held-prefix state now)
        attempt (fn [steps]
                  (if-let [id (get compiled steps)]
                    {:state nil :action id :binding (str/join " " steps)}
                    (when (some #(prefix? steps %) (keys compiled))
                      {:state {:pending steps :at now} :action nil :binding nil})))]
    (or (when held (attempt (conj held step)))
        ;; Shift pressed to type the next character of a held sequence (the
        ;; second @ of @ @) keeps the sequence rather than starting Shift Shift.
        (when (and held (= "shift" step)) {:state {:pending held :at now} :action nil :binding nil})
        (attempt [step])
        {:state nil :action nil :binding nil})))

;; Display

(defn- step-label [step mac?]
  (let [parts (str/split step #"\+")
        key-name (last parts)
        mods (butlast parts)
        key-text (case key-name
                   "space" "Space" "enter" (if mac? "↩" "Enter") "escape" "Esc" "tab" "Tab"
                   "shift" (if mac? "⇧" "Shift") "up" "↑" "down" "↓" "left" "←" "right" "→"
                   (str/upper-case key-name))
        mod-text {"mod" (if mac? "⌘" "Ctrl") "alt" (if mac? "⌥" "Alt") "shift" (if mac? "⇧" "Shift")}]
    (if mac?
      (str (apply str (map mod-text mods)) key-text)
      (str/join "+" (concat (map mod-text mods) [key-text])))))

(defn binding-label
  "Human text for a binding: \"⌘K\" or \"Ctrl+K\", \"⇧ ⇧\", \"Space\"."
  [binding mac?]
  (str/join " " (map #(step-label % mac?) (str/split binding #" "))))

(defn- leader-sequence? [binding]
  (or (str/starts-with? binding (str leader " ")) (str/starts-with? binding (str local-leader " "))))

(defn bindings-for
  "Bindings that reach action id, shortest first; Leader maps after the
  others, so hints and the footer prefer a direct key."
  [bindings id]
  (->> bindings (keep (fn [[binding target]] (when (= id (if (vector? target) (first target) target)) binding)))
       (sort-by (juxt leader-sequence? count identity)) vec))

(defn footer-hints
  "The few shortcuts the footer shows, as [[label text] ...]: palette, blackout,
  transport, then the view number range while views keep their digit keys
  (rebinding one drops the range rather than showing a wrong one)."
  [bindings mac?]
  (let [first-binding (fn [id] (first (bindings-for bindings id)))
        views (keep (fn [{:keys [route]}] (first-binding (keyword "view" (name route)))) pages/navigation)]
    (cond-> (vec (keep (fn [[id text]] (when-let [b (first-binding id)] [(binding-label b mac?) text]))
                       [[:palette/open "actions"] [:show/blackout-toggle "blackout"]
                        [:show/transport-toggle "transport"]]))
      (and (seq views) (= views (map #(str "mod+" %) (range 1 (inc (count views))))))
      (conj [(if (= 1 (count views))
               (binding-label (first views) mac?)
               (str (binding-label (first views) mac?) "–" (count views)))
             "views"]))))

;; Search

(defn- subsequence-score
  "Score query characters found in order in text, rewarding runs and word
  starts; nil when some character is missing."
  [query text]
  (loop [qi 0 ti 0 score 0 run 0]
    (cond (= qi (count query)) score
          (= ti (count text)) nil
          (= (nth query qi) (nth text ti))
          (let [word-start? (or (zero? ti) (#{\space \- \/ \&} (nth text (dec ti))))
                run (inc run)]
            (recur (inc qi) (inc ti) (+ score run (if word-start? 4 0)) run))
          :else (recur qi (inc ti) score 0))))

(defn match-score
  "How well query matches action, or nil. Title matches beat keyword matches;
  a title starting with the query beats a title word starting with it, which
  beats one merely containing it (\"rig\" finds Rig before grid)."
  [query action]
  (let [q (str/lower-case (str/trim query))
        title (str/lower-case (:title action))
        words (map str/lower-case (concat (:keywords action) [(name (:category action))]))]
    (if (str/blank? q)
      0
      (let [scores (keep identity
                         [(when (str/starts-with? title q) 100)
                          (when (some #(str/starts-with? % q) (str/split title #"[\s&/-]+")) 80)
                          (when (str/includes? title q) 60)
                          (when (some #(str/starts-with? % q) words) 40)
                          (some-> (subsequence-score q title) (+ 10))
                          (some #(subsequence-score q %) words)])]
        (when (seq scores) (apply max scores))))))

;; Action macros

(defn macro-title
  "A readable default title from a macro's steps: \"Toggle blackout, then Go
  to Rig\". Steps run N times read \"... (×N)\"."
  [steps]
  (let [titles (map (fn [{:keys [id title]}] (or title (:title (by-id id)) (str id))) steps)
        runs (partition-by identity titles)
        text (str/join ", then " (map (fn [run] (cond-> (first run) (< 1 (count run)) (str " ×" (count run)))) runs))]
    (if (str/blank? text) "Empty macro" text)))

(defn macro-action
  "The palette action for the macro in register."
  [register {:keys [steps title]}]
  {:id (keyword "action-macro" register)
   :title (or (not-empty title) (macro-title steps))
   :category :macro
   :register register
   :keywords ["macro" (str "@" register) (str "register " register)]
   :run [:action-macro/run {:register register}]
   :surfaces #{:palette :keyboard :macro :push}})

(defn record-step
  "Append an invocation to a recording. A step keeps the action id, its args
  and title (so a step whose action later disappears still reads)."
  [recording action args]
  (update recording :steps (fnil conj [])
          (cond-> {:id (:id action) :title (:title action)} (seq args) (assoc :args args))))

(defn expand-steps
  "Steps of a macro run count times (at least once, at most 100)."
  [steps count]
  (vec (apply concat (repeat (max 1 (min 100 (or count 1))) steps))))

(defn macro-scope
  "Where a macro is saved (Joen, #1326): :show when any step names a show ID
  (a cue launch, instance, fixture...), otherwise :user. REPL steps are :user
  too: their source can't be reliably read for show IDs."
  [{:keys [steps]}]
  (if (some (fn [{:keys [id args]}]
              (or (= "cue-launch" (some-> id namespace))
                  (some #{:cue-id :instance-id :fixture-id :effect-id :page-id} (keys args))))
            steps)
    :show :user))

(defn search
  "Actions offered on (:surface context, default :palette), ranked for query.
  context: {:view :connected?
  :recent [ids] :bound-only? bool :bindings map :extra [actions]}. :extra
  adds actions that live in app state (recorded macros). The current view's
  actions rank first, then recently used ones; unavailable actions stay
  listed, marked, so the palette shows why they can't run."
  [query {:keys [view recent bound-only? bindings extra surface] :or {surface :palette} :as context}]
  (let [recent-rank (into {} (map-indexed (fn [i id] [id (- 20 i)])) (take 20 recent))
        bound (when bound-only? (set (map #(if (vector? %) (first %) %) (vals bindings))))]
    (->> (concat actions extra)
         (filter #(allowed? % surface))
         (filter #(or (not bound-only?) (contains? bound (:id %)) (:register %)))
         (keep (fn [action]
                 (when-let [score (match-score query action)]
                   (assoc action
                          :available? (available? action context)
                          :score (+ score
                                    (if (and view (= view (:view action))) 15 0)
                                    (recent-rank (:id action) 0)
                                    ;; The current view is the one place you don't need to go.
                                    (if (= (:id action) (keyword "view" (name (or view :none)))) -30 0))))))
         (sort-by (juxt (comp - :score) :title))
         vec)))

(def studio-report-limit
  "Most actions a Studio report lists for the Push display (#1415)."
  64)

(defn studio-report
  "The actions a Push in Studio mode shows (#1415): those offered on :push,
  ranked as the palette ranks them (the current view's first), each with
  whether it can run now, whether it is running (a macro replaying, or
  recording for Record/Stop), and whether the owner runs it (:command?)
  rather than a Studio tab. context is the palette's, plus :running (the
  replaying macro's register)."
  [{:keys [recording running] :as context}]
  (into []
        ;; Actions needing arguments the display can't give (Run macro, Set master) stay off it.
        (comp (remove #(or (false? (:palette? %)) (seq (:required %))))
              (take studio-report-limit)
              (map (fn [{:keys [id title category available? command register]}]
                     {:id id :title title :category category :available? (boolean available?)
                      :running? (boolean (or (and running (= register running))
                                             (and recording (#{:action-macro/record :action-macro/stop} id))))
                      :command? (some? command)})))
        (search "" (assoc context :surface :push))))

;; Cues (#1423)

(defn cue-key
  "A cue ID as a readable keyword name: namespaced or keyword IDs
  (:page/a, \"user/wash\") would print as keywords EDN can't read back."
  [id]
  (let [text (if (keyword? id) (subs (str id) 1) (str id))]
    (str/replace text #"[^A-Za-z0-9_.*+!?-]" "_")))

(defn cue-action
  "The palette action that launches cue {:id :name}. Its id is
  :cue-launch/<cue-key>; a count runs it that many times, bar-spaced."
  [{:keys [id name]}]
  {:id (keyword "cue-launch" (cue-key id))
   :title (str "Launch " (or (not-empty (str name)) (if (keyword? id) (subs (str id) 1) (str id))))
   :category :cue
   :cue-id id
   :keywords ["cue" "launch" "fire" (str id)]
   :run [:actions/cue-run id]
   :requires #{:connected}
   ;; Keys and Push pads for cues come later: rebinding and controllers only
   ;; know the static registry.
   :surfaces #{:palette :macro}})

(defn duration-beats
  "Beats in a musical duration {:beats :bars :phrases}, or nil."
  [duration {:keys [beats-per-bar bars-per-phrase] :or {beats-per-bar 4 bars-per-phrase 4}}]
  (when (map? duration)
    (let [{:keys [beats bars phrases]} duration
          total (+ (or beats 0) (* beats-per-bar (or bars 0)) (* beats-per-bar bars-per-phrase (or phrases 0)))]
      (when (pos? total) total))))

(defn repeat-bars
  "Whole bars between the starts of a counted cue's runs (#1423): its
  duration rounded up to a bar, at least one. duration-ms converts at bpm."
  [{:keys [duration duration-ms]} meter bpm]
  (let [per-bar (:beats-per-bar meter 4)
        beats (or (duration-beats duration meter)
                  (when (and (number? duration-ms) (number? bpm) (pos? bpm)) (/ (* duration-ms bpm) 60000)))]
    (max 1 (int (#?(:clj Math/ceil :cljs js/Math.ceil) (- (/ (or beats per-bar) per-bar) 1e-9))))))

(defn counted-launch
  "The scheduler launch options for one run of a counted cue: a one-shot for
  its musical duration, or its duration-ms in beats at bpm (the scheduler
  takes only :mode :duration :params)."
  [{:keys [duration duration-ms]} bpm]
  (cond-> {:mode "one-shot"}
    (map? duration) (assoc :duration duration)
    (and (not (map? duration)) (number? duration-ms) (number? bpm) (pos? bpm))
    (assoc :duration {:beats (/ (* duration-ms bpm) 60000)})))

(defn counted-launch-events
  "The later scheduled launches of a counted cue run whose first launch is
  due at beat first: n-1 events, each a whole number of bars after the last
  (scheduler `:at` positions are zero-based beats)."
  [cue-id launch first n bars per-bar]
  (vec (for [i (range 1 n)]
         {:op :cue/launch :cue-id cue-id :launch launch :at {:beat (+ first (* i bars per-bar))}})))

(defn query-count
  "[count rest] when a palette query starts with a count (\"3 strobe\"),
  else [nil query]."
  [query]
  (if-let [[_ n rest] (re-matches #"\s*([1-9][0-9]{0,2})\s+(.*)" (str query))]
    [(min 64 (parse-long* n)) rest]
    [nil query]))


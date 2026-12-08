(ns tolglow.surface.action-bindings
  "Controller buttons bound to action registry actions (#1326), shared by
  Push 2 and Push 3. A press of a bound button runs the action's owner
  command, the same one Studio's palette and the HTTP API send, through the
  device's command path; only owner-command actions offered on :push can be
  bound. The button never reaches the profile below.

  :action-bindings {button binding}: button is a captured button ID (Push 3)
  or a CC on channel 0 (Push 2). binding is a target (an action id or
  [id args], as in tolglow.studio.actions/device-command) for every mode,
  or rows {:mode :target} limited to one Push mode of
  tolglow.studio.actions/modes. In a mode the button has no row for, it
  passes through to the profile as if unbound.

  A show stores bindings under settings-path ({:push-2 {cc binding}
  :push-3 {button binding}}, the :controllers settings scope). Every Push
  session of that kind reads them live, on the buttons its own
  :action-bindings could take; its own :action-bindings win per button.
  A Push 3 connected without any Tolglow part runs the plain Afterglow
  profile and sees stored bindings from its next connect."
  (:require [afterglow.control.devices.generic :as generic]
            [afterglow.control.devices.session :as session]
            [afterglow.control.devices.transports :as transports]
            [tolglow.studio.actions :as actions]
            [tolglow.surface.push :as push]))

(defn validate!
  "The bindings with each target's command, or throws ex-info with
  error-key :invalid-action-bindings. free? says whether a button is one the
  device may give to a binding."
  [bindings free? error-key]
  (when (some? bindings)
    (let [problems (if (and (map? bindings) (seq bindings))
                     (keep (fn [[button binding]]
                             (if (free? button)
                               (actions/device-rows-error binding :push)
                               (str button " is not a free button")))
                           bindings)
                     ["Bind at least one button to an action"])]
      (when (seq problems)
        (throw (ex-info (str ":action-bindings: " (first problems))
                        {error-key :invalid-action-bindings :problems (vec problems)})))
      bindings)))

(def settings-path
  "Where a show stores its bindings: {device-kind {button binding}} for
  :push-2 (CC keys), :push-3 (captured button IDs) and :midi (every generic
  MIDI session; tolglow.studio.actions/midi-control keywords)."
  [:settings :controllers :action-bindings])

(def ^:private push-2-encoder-ccs #{14 15 71 72 73 74 75 76 77 78 79})

(defn- keywordish [x] (if (and (string? x) (seq x)) (keyword x) x))

(defn- control [kind c]
  (if (and (= :push-2 kind) (or (keyword? c) (string? c)) (re-matches #"\d{1,3}" (name c)))
    (parse-long (name c))
    (case kind
      :push-3 (if (keyword? c) c (keywordish (str c)))
      ;; One spelling per control, so the press finds it: :ch01-note-036 is :ch1-note-36.
      :midi (let [k (if (keyword? c) c (keywordish (str c)))]
              (if-let [{:keys [channel type number]} (actions/midi-control k)]
                (actions/midi-control-id channel type number)
                k))
      c)))

(defn- target [t] (if (vector? t) (cond-> t (seq t) (update 0 keywordish)) (keywordish t)))

(defn- typed-binding [b]
  (cond (map? b) (cond-> b (contains? b :target) (update :target target) (contains? b :mode) (update :mode keywordish))
        (and (vector? b) (seq b) (every? map? b)) (mapv typed-binding b)
        :else (target b)))

(defn normalize-settings
  "The :controllers settings with stored bindings in their typed form: JSON
  writes kinds, buttons, action IDs and modes as text."
  [controllers]
  (if (map? (:action-bindings controllers))
    (update controllers :action-bindings
            (fn [kinds]
              (into {} (for [[k bindings] kinds :let [kind (keywordish (if (keyword? k) (name k) k))]]
                         [kind (if (map? bindings)
                                 (into {} (for [[c b] bindings] [(control kind c) (typed-binding b)]))
                                 bindings)]))))
    controllers))

(defn validate-settings!
  "Throws ex-info (:code :invalid-action-bindings) unless the stored
  bindings name Push 2 CCs, Push 3 button IDs or generic MIDI controls
  bound to device actions."
  [controllers]
  (when (contains? controllers :action-bindings)
    (let [kinds (:action-bindings controllers)
          problems (if (map? kinds)
                     (for [[kind bindings] kinds
                           problem (cond
                                     (not (#{:push-2 :push-3 :midi} kind)) [(str kind " is not :push-2, :push-3 or :midi")]
                                     (not (map? bindings)) [(str kind " bindings must be a map")]
                                     :else (keep (fn [[c b]]
                                                   (cond
                                                     (and (= :push-2 kind) (not (and (integer? c) (<= 0 c 127))))
                                                     (str c " is not a Push 2 CC")
                                                     (and (= :push-2 kind) (contains? push-2-encoder-ccs c))
                                                     (str "CC " c " is an encoder")
                                                     (and (= :push-3 kind) (not (keyword? c)))
                                                     (str c " is not a Push 3 button ID")
                                                     (and (= :midi kind) (not (when-let [{:keys [channel type number]} (actions/midi-control c)]
                                                                               (= c (actions/midi-control-id channel type number)))))
                                                     (str c " is not a MIDI control such as :ch1-note-36 or :ch1-cc-20")
                                                     :else (actions/device-rows-error b (if (= :midi kind) :midi :push))))
                                                 bindings))]
                       problem)
                     ["Stored action bindings must be a map of device kinds"])]
      (when (seq problems)
        (throw (ex-info (str "Action bindings: " (first problems))
                        {:code :invalid-action-bindings :problems (vec problems)})))))
  controllers)

(defn stored
  "The show's stored bindings for kind on the buttons free? allows."
  [model kind free?]
  (into {} (filter (comp free? key)) (get-in model (conj settings-path kind))))

(def learning-key
  "The session option the show passes: time-ms -> whether it is learning."
  ::learning?)

(def held-key
  "The state key of the buttons whose press a binding took, so their
  release is swallowed even when the mode changed in between. Profiles list
  it among their own keys."
  ::held)

(defn wrap
  "Wrap a Push profile. button: event -> [button pressed?] for any button,
  else nil. mode: state -> the session's Push mode (default :push/live).
  learning?: time-ms -> whether Studio is learning a control; then the next
  press of a free button sends {:op :controllers/learned :device-kind
  :control} instead of running anything; a button in learn-pass (a set)
  goes to the profile instead. surface (:push) is the registry
  surface whose actions may run.
  kind and free? read the show's stored bindings for this device kind on
  the buttons free? allows, live, under the session's own :bindings."
  [profile {:keys [bindings button mode kind free? learning? surface learn-pass] :or {mode (constantly :push/live) surface :push}}]
  (let [underlying (:input profile)]
    (assoc profile
           :input (fn [state event model envelope]
                    (let [[id pressed?] (button event)
                          held? (contains? (get state held-key) id)
                          learn? (and id pressed? kind free? learning? (free? id) (not (contains? bindings id))
                                      (not (contains? learn-pass id))
                                      (learning? (:time-ms envelope)))
                          binding (when id
                                    (if (contains? bindings id)
                                      (get bindings id)
                                      (when (and kind free? (free? id))
                                        (get-in model (conj settings-path kind id)))))
                          target (when binding (actions/device-target binding (mode state)))]
                      (cond
                        ;; Learning: the press names a control for Studio to bind, and runs nothing.
                        learn?
                        {:state (update state held-key (fnil conj #{}) id)
                         :commands (push/fence model [{:op :controllers/learned :device-kind kind :control id}])}
                        ;; A CC that keeps moving while held (a fader) runs once per press.
                        (and id pressed? held?)
                        {:state state :commands []}
                        (and id pressed? target)
                        {:state (update state held-key (fnil conj #{}) id)
                         :commands (let [command (actions/device-command target surface)]
                                     (if (:error command) [] (push/fence model [command])))}
                        (and id (not pressed?) held?)
                        {:state (update state held-key disj id) :commands []}
                        :else (underlying state event model envelope)))))))

(defn midi-button
  "[control pressed?] for a generic MIDI note or CC event, else nil. A CC is
  pressed above 0, so CC buttons (127/0) and faders both work."
  [{:keys [type channel note controller raw-value value]}]
  (when (int? channel)
    (case type
      :note-on (when (int? note) [(actions/midi-control-id channel :note note) true])
      :note-off (when (int? note) [(actions/midi-control-id channel :note note) false])
      :control-change (when (int? controller)
                        [(actions/midi-control-id channel :cc controller) (pos? (or raw-value value 0))])
      nil)))

(defn midi-free
  "control -> whether none of a generic MIDI session's own :bindings (partial
  :event patterns) match it, so a stored binding may take it."
  [own-bindings]
  (memoize
   (fn [control]
    (if-let [{:keys [channel type number]} (actions/midi-control control)]
      (let [events (if (= :note type)
                     [{:type :note-on :channel channel :note number} {:type :note-off :channel channel :note number}]
                     [{:type :control-change :channel channel :controller number}])
            matches? (fn [event pattern] (every? (fn [[k v]] (= v (get event k))) (dissoc pattern :value :raw-value :velocity)))]
        (not-any? (fn [b]
                    (let [pattern (:event b)
                          ;; Cue note bindings match note-on and note-off alike, and only notes.
                          note-cue? (and (:cue-id b) (#{:note-on :note-off} (:type pattern)))]
                      (if note-cue?
                        (and (= :note type) (some #(matches? % (dissoc pattern :type)) events))
                        (some #(matches? % pattern) events))))
                  own-bindings))
      false))))

(defn wrap-midi
  "Wrap a generic MIDI profile: the show's stored :midi bindings run their
  actions on the controls the session's own :bindings leave free, and
  learn names those controls (:midi controls, see midi-button)."
  [profile own-bindings learning?]
  (wrap profile {:bindings {} :button midi-button :mode (constantly nil) :kind :midi
                 :free? (midi-free own-bindings) :learning? learning? :surface :midi}))

(defn connect-midi!
  "Open a generic MIDI session (the options of afterglow
  devices.repl/open-midi!) whose profile is wrapped by wrap-midi; learning-key
  in options is the show's learn predicate. Without :transport it opens the
  selected MIDI ports."
  [options]
  (let [learning? (get options learning-key)
        options (cond-> (dissoc options learning-key)
                  (not (:transport options)) (assoc :transport (transports/midi-transport options)))
        options (assoc options :kind :midi)
        profile (wrap-midi (generic/profile options) (:bindings options []) learning?)]
    (session/open! (session/create (assoc options :profile profile :midi (:transport options))))))

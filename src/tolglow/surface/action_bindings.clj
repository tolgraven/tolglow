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
  (:require [tolglow.studio.actions :as actions]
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
  :push-2 (CC keys) and :push-3 (captured button IDs)."
  [:settings :controllers :action-bindings])

(def ^:private push-2-encoder-ccs #{14 15 71 72 73 74 75 76 77 78 79})

(defn- keywordish [x] (if (and (string? x) (seq x)) (keyword x) x))

(defn- control [kind c]
  (if (and (= :push-2 kind) (or (keyword? c) (string? c)) (re-matches #"\d{1,3}" (name c)))
    (parse-long (name c))
    (if (= :push-3 kind) (keywordish (if (keyword? c) c (str c))) c)))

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
  bindings name Push 2 CCs or Push 3 button IDs bound to device actions."
  [controllers]
  (when (contains? controllers :action-bindings)
    (let [kinds (:action-bindings controllers)
          problems (if (map? kinds)
                     (for [[kind bindings] kinds
                           problem (cond
                                     (not (#{:push-2 :push-3} kind)) [(str kind " is not :push-2 or :push-3")]
                                     (not (map? bindings)) [(str kind " bindings must be a map")]
                                     :else (keep (fn [[c b]]
                                                   (cond
                                                     (and (= :push-2 kind) (not (and (integer? c) (<= 0 c 127))))
                                                     (str c " is not a Push 2 CC")
                                                     (and (= :push-2 kind) (contains? push-2-encoder-ccs c))
                                                     (str "CC " c " is an encoder")
                                                     (and (= :push-3 kind) (not (keyword? c)))
                                                     (str c " is not a Push 3 button ID")
                                                     :else (actions/device-rows-error b :push)))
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
  :control} instead of running anything.
  kind and free? read the show's stored bindings for this device kind on
  the buttons free? allows, live, under the session's own :bindings."
  [profile {:keys [bindings button mode kind free? learning?] :or {mode (constantly :push/live)}}]
  (let [underlying (:input profile)]
    (assoc profile
           :input (fn [state event model envelope]
                    (let [[id pressed?] (button event)
                          learn? (and id pressed? kind free? learning? (free? id) (not (contains? bindings id))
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
                        (and id pressed? target)
                        {:state (update state held-key (fnil conj #{}) id)
                         :commands (let [command (actions/device-command target :push)]
                                     (if (:error command) [] (push/fence model [command])))}
                        (and id (not pressed?) (contains? (get state held-key) id))
                        {:state (update state held-key disj id) :commands []}
                        :else (underlying state event model envelope)))))))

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
  passes through to the profile as if unbound."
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

(def held-key
  "The state key of the buttons whose press a binding took, so their
  release is swallowed even when the mode changed in between. Profiles list
  it among their own keys."
  ::held)

(defn wrap
  "Wrap a Push profile. button: event -> [button pressed?] for any button,
  else nil. mode: state -> the session's Push mode (default :push/live)."
  [profile {:keys [bindings button mode] :or {mode (constantly :push/live)}}]
  (let [underlying (:input profile)]
    (assoc profile
           :input (fn [state event model envelope]
                    (let [[id pressed?] (button event)
                          target (when (and id (contains? bindings id)) (actions/device-target (get bindings id) (mode state)))]
                      (cond
                        (and id pressed? target)
                        {:state (update state held-key (fnil conj #{}) id)
                         :commands (let [command (actions/device-command target :push)]
                                     (if (:error command) [] (push/fence model [command])))}
                        (and id (not pressed?) (contains? (get state held-key) id))
                        {:state (update state held-key disj id) :commands []}
                        :else (underlying state event model envelope)))))))

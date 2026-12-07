(ns tolglow.surface.action-bindings
  "Controller buttons bound to action registry actions (#1326), shared by
  Push 2 and Push 3. A press of a bound button runs the action's owner
  command, the same one Studio's palette and the HTTP API send, through the
  device's command path; only owner-command actions offered on :push can be
  bound. The button never reaches the profile below.

  :action-bindings {button target}: button is a captured button ID (Push 3)
  or a CC on channel 0 (Push 2); target is an action id or [id args], as in
  tolglow.studio.actions/device-command."
  (:require [tolglow.studio.actions :as actions]
            [tolglow.surface.push :as push]))

(defn validate!
  "The bindings with each target's command, or throws ex-info with
  error-key :invalid-action-bindings. free? says whether a button is one the
  device may give to a binding."
  [bindings free? error-key]
  (when (some? bindings)
    (let [problems (if (and (map? bindings) (seq bindings))
                     (keep (fn [[button target]]
                             (let [{:keys [error]} (actions/device-command target :push)]
                               (cond (not (free? button)) (str button " is not a free button")
                                     error error)))
                           bindings)
                     ["Bind at least one button to an action"])]
      (when (seq problems)
        (throw (ex-info (str ":action-bindings: " (first problems))
                        {error-key :invalid-action-bindings :problems (vec problems)})))
      bindings)))

(defn wrap
  "Wrap a Push profile. button: event -> [button pressed?] for any button,
  else nil."
  [profile {:keys [bindings button]}]
  (let [underlying (:input profile)]
    (assoc profile
           :input (fn [state event model envelope]
                    (let [[id pressed?] (button event)]
                      (if (and id (contains? bindings id))
                        {:state state
                         :commands (if pressed?
                                     (let [command (actions/device-command (get bindings id) :push)]
                                       (if (:error command) [] (push/fence model [command])))
                                     [])}
                        (underlying state event model envelope)))))))

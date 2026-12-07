(ns tolglow.surface.velocity-target
  "Choose what pad velocity drives (#470), shared by Push 2 and Push 3:
  hold the velocity button and touch a parameter encoder, and pad velocity
  (the :strike axis) on this device drives that parameter of the touched
  launch's cue, and nothing else of it. The owner stores it as the cue's
  expressive mapping for this device (tolglow.expressive/velocity-target),
  so the next launch from a pad plays it. The touch still reaches the
  profile, which names the parameter the encoder edits; the button never
  does. The button lights while held."
  (:require [afterglow.control.devices.expressive :as expressive]
            [tolglow.surface.push :as push]))

(defn- input [{:keys [own-key button touched device-id defaults legacy-velocity?]} underlying state event model envelope]
  (if-let [pressed? (button event)]
    {:state (assoc state own-key (= :down pressed?)) :commands []}
    (let [result (or (underlying state event model envelope) {:state state})
          after (:state result state)]
      (if-let [{:keys [instance-id param]} (when (get state own-key) (touched state after event model))]
        (let [cue-id (get-in model [:instances instance-id :cue-id])
              number? (#{:number :integer} (get-in model [:instances instance-id :definition :params param :type]))]
          ;; Only a number parameter can follow velocity; the profile's defaults
          ;; for this cue go along, so the owner resolves what launches will.
          (cond-> result
            (and cue-id number? device-id)
            (update :commands (fnil into [])
                    (push/fence model [{:op :expressive/velocity-target :device-id device-id
                                        :cue-id cue-id :param param
                                        :defaults (expressive/profile-defaults defaults cue-id)
                                        :legacy-velocity? (boolean legacy-velocity?)}]))))
        result))))

(defn- feedback [{:keys [own-key sent-key led]} underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        held? (boolean (get current own-key))
        message (led held?)]
    (cond-> (assoc base :state (assoc current sent-key message))
      (not= message (get current sent-key)) (update :midi (fnil conj []) message))))

(defn wrap
  "Wrap a Push profile. options:
  :own-key   state key for whether the button is held,
  :sent-key  state key for the button LED message last sent,
  :button    event -> :down or :up for the velocity button, else nil,
  :touched   (state-before state-after event model) -> {:instance-id :param}
             for an encoder touch that began now, else nil,
  :device-id the expressive mapping ID (:mapping-id, else the session ID),
  :defaults  the session's :mapping-policy, :param-mappings and :cue-mappings,
  :legacy-velocity? the session's,
  :led       held? -> the button's MIDI message."
  [profile {:keys [own-key sent-key button led] :as options}]
  (let [{underlying-input :input underlying-feedback :feedback reset-model :reset-model
         underlying-stop :stop stale-input :stale-input} profile]
    (assoc profile
           :initial-state (assoc (or (:initial-state profile) {}) own-key false sent-key nil)
           :input (partial input options underlying-input)
           :feedback (partial feedback options underlying-feedback)
           :stop (push/guarded-stop underlying-stop
                                    (fn [state result disconnected?]
                                      (cond-> (update result :state assoc own-key false sent-key nil)
                                        (and (not disconnected?) (some? (get state sent-key)) (not= (led false) (get state sent-key)))
                                        (update :midi (fnil conj []) (led false))))
                                    #(assoc % own-key false sent-key nil))
           ;; A release lost while stale must not leave the button held.
           :stale-input (fn [state event envelope]
                          (let [state (cond-> state (= :up (button event)) (assoc own-key false))]
                            (if stale-input (stale-input state event envelope) state)))
           :reset-model (fn [state] (assoc (if reset-model (reset-model state) state) own-key false)))))

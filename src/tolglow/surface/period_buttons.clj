(ns tolglow.surface.period-buttons
  "Period buttons (#470), shared by Push 2 and Push 3: while one parameter
  encoder bound to a running launch's attached LFO is touched, a press sets
  that LFO's period to the button's exact beats in one go. It sends the
  held-encoder Period picker's exact :modulation-bind, checked against the
  LFO identity it read, and the buttons light dim while a period can be set
  and full on the current one. The device namespace supplies the button
  match, the touched target and the LED bytes; commands leave through
  push/with-period-outbox."
  (:require [tolglow.modulation :as modulation]
            [tolglow.surface.period-picker :as period-picker]
            [tolglow.surface.push :as push]))

(def note-value-beats
  "Beats per cycle for the note values printed on Push's scene buttons: a
  quarter note is one beat, a triplet two thirds of its straight value."
  {"1/4" 1 "1/4t" 2/3 "1/8" 1/2 "1/8t" 1/3 "1/16" 1/4 "1/16t" 1/6 "1/32" 1/8 "1/32t" 1/12})

(defn beats?
  "A positive exact number of beats per cycle within the modulation limits."
  [beats]
  (and (or (integer? beats) (ratio? beats))
       (<= modulation/min-period-beats beats modulation/max-period-beats)))

(defn target
  "{:target :source} for a touched parameter: a held encoder's gesture names
  its launch and parameter (it must be accepted or passing through), else
  fallback {:instance-id :param}. Only a numeric parameter with an attached
  LFO; nil otherwise."
  [model gesture fallback]
  (let [target (if gesture
                 (when (#{:accepted :pass-through} (:status gesture))
                   (select-keys gesture [:instance-id :param]))
                 fallback)
        instance (get-in model [:instances (:instance-id target)])]
    (when (and target (#{:number :integer} (get-in instance [:definition :params (:param target) :type])))
      (when-let [source (period-picker/source model target)]
        {:target target :source source}))))

(defn current-period? [source beats]
  (let [period (:period source)
        current (if (number? period) period (modulation/period-beats period))]
    (and (number? current) (== beats current))))

(defn- input [{:keys [button beats target]} underlying state event model envelope]
  (if-let [[id pressed?] (button event)]
    ;; The button is the period buttons' own, so it never reaches the profile.
    (let [{found :target source :source} (when pressed? (target state model))
          period (get beats id)]
      {:state state
       :commands (if (and found (not (current-period? source period)))
                   [{:op :modulation-bind :instance-id (:instance-id found) :param (:param found)
                     :expected-source (:identity source) :binding {:period {:beats period}}}]
                   [])})
    (underlying state event model envelope)))

(defn- feedback [{:keys [own-key beats target led]} underlying state model envelope]
  (let [base (if underlying (or (underlying state model envelope) {:state state}) {:state state})
        current (:state base state)
        {:keys [source]} (target current model)
        sent (get current own-key {})
        desired (into {} (map (fn [[id period]]
                                [id (led id (cond (nil? source) :off
                                                  (current-period? source period) :current
                                                  :else :available))]))
                      beats)
        messages (into [] (comp (filter (fn [[id message]] (not= message (get sent id)))) (map val))
                       (sort-by (comp str key) desired))]
    (cond-> (assoc base :state (assoc current own-key desired))
      (seq messages) (update :midi (fnil into []) messages))))

(defn- stop [{:keys [own-key led]} state result disconnected?]
  (let [lit (keep (fn [[id message]] (let [off (led id :off)] (when-not (= message off) off)))
                  (sort-by (comp str key) (get state own-key)))]
    (cond-> (update result :state assoc own-key {})
      (not disconnected?) (update :midi (fnil into []) lit))))

(defn wrap
  "Wrap a Push profile with period buttons. options:
  :own-key   the state key for the sent LED messages,
  :button    event -> [button-id pressed?] for one of these buttons, else nil,
  :beats     {button-id beats},
  :target    (state model) -> {:target :source} or nil (see target),
  :led       (button-id level) -> MIDI message; level is :off, :available or :current."
  [profile {:keys [own-key] :as options}]
  (let [{underlying-input :input underlying-feedback :feedback underlying-stop :stop
         reset-model :reset-model initial-state :initial-state} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) own-key {})
           :input (partial input options underlying-input)
           :feedback (partial feedback options underlying-feedback)
           :stop (push/guarded-stop underlying-stop (partial stop options) #(assoc % own-key {}))
           :reset-model (fn [state]
                          (assoc (if reset-model (reset-model state) state) own-key (get state own-key {}))))))

(ns tolglow.human-holds
  "Performer holds on show destinations (#854). A human write to a parameter,
  an instance's opacity or a show variable holds that destination against
  agents: while the performer keeps the control (an open gesture) and for a
  grace after release that ends on a bar line. A write with no gesture is
  released at once, so only the grace follows it.

  Which writes are human, and which destinations a write touched, is the
  show's existing human-override rule (`tolglow.show/override-ramps`, with
  `tolglow.event-subscribers/human-source?`); this namespace keeps the hold
  state it starts. A hold is a transport position, so a stopped transport
  holds it. A hold on an instance (any of its parameters or its opacity) also
  covers ending that instance. Pure data on the show model under
  [:event-subscribers :holds]; no clocks or callbacks."
  (:require [afterglow.control.quantization :as grid]
            [afterglow.time :as time]))

(def default-grace-bars
  "Proposed default (operator decision D8): the grace ends on the first bar
  line at least one bar after release."
  1)

(def max-grace-bars 16)

(def settings-scope
  "The show settings scope that holds the grace: {:grace-bars n}."
  :agent-holds)

(defn agent-source?
  "An agent session's source: Studio chat, a tool run or an external agent."
  [source]
  (boolean (and (map? source) (#{:agent "agent"} (:adapter source)))))

(defn validate-settings!
  "Check a {:grace-bars n} settings map: a whole number of bars, 0 to 16. Zero
  ends a hold at release; the hold while touched cannot be switched off."
  [settings]
  (when-not (and (map? settings) (every? #{:grace-bars} (keys settings))
                 (or (not (contains? settings :grace-bars))
                     (let [bars (:grace-bars settings)]
                       (and (integer? bars) (<= 0 bars max-grace-bars)))))
    (throw (ex-info (str "Agent hold settings take :grace-bars, a whole number of bars from 0 to " max-grace-bars)
                    {:settings settings})))
  settings)

(defn grace-bars [model]
  (get-in model [:settings settings-scope :grace-bars] default-grace-bars))

(defn- beat [model] (double (get-in model [:transport :beat] 0)))

(defn grace-end
  "Beat at which a hold released at release-beat ends under the show's current
  grace and meter: the first bar line at least grace-bars bars after release,
  or the release itself for a zero grace."
  [model release-beat]
  (let [bars (grace-bars model)]
    (if (zero? bars)
      (grid/beat-double release-beat)
      (grid/next-grid-beat {:bars 1}
                           {:beat release-beat :meter (get-in model [:transport :meter])}
                           bars))))

(defn starts-hold?
  "The policy point (#854) that decides whether a committed human write holds
  its destination against agents. human? is the show's human-override rule
  (a gesture, trusted operator authority or a human operator surface). Today
  every such write holds. Whether a Studio or REPL write should hold while the
  operator directs the Studio chat agent is an open operator decision; change
  it here and nowhere else."
  [_source human?]
  (boolean human?))

(defn destination-key
  "The part of a destination that names it: {:target :param :instance-id ..
  :param ..}, {:target :opacity :instance-id ..} or {:target :variable :variable ..}."
  [destination]
  (select-keys destination [:target :instance-id :param :variable]))

(def ^:private held-targets #{:param :opacity :variable})

(defn- holds [model] (get-in model [:event-subscribers :holds] {}))

(defn- touched? [hold] (some? (:gesture hold)))

(defn until-beat
  "Beat a released hold ends. An active grace follows the current meter and
  setting. An expired grace keeps its end for overdue scheduler work. nil
  while the control is touched."
  [model hold]
  (when-not (touched? hold)
    (or (:expired-beat hold) (grace-end model (:released-beat hold)))))

(defn- covers?
  "Does hold keep agents off at beat b? A touched control holds every beat
  until it is released; a released one until its grace ends."
  [model hold b]
  (or (touched? hold) (< b (until-beat model hold))))

(def idle-window-bars
  "How long after release a hold's record is kept, so a guard can ask whether
  a destination has been idle that long (#645). It holds nothing once its
  grace ends."
  max-grace-bars)

(defn- idle-window-end [model hold]
  (grid/next-grid-beat {:bars 1} {:beat (:released-beat hold) :meter (get-in model [:transport :meter])} idle-window-bars))

(defn expire
  "Retire holds whose grace ended. Keep their original end while an agent
  event with an earlier due beat still needs to be checked, and the record
  (holding nothing) until idle-window-bars after release for idle-for."
  [model]
  (if-let [current (not-empty (holds model))]
    (let [b (beat model)
          oldest-due (delay (reduce (fn [oldest {:keys [scheduled due-beat]}]
                                      (if (agent-source? (:source scheduled)) (min oldest due-beat) oldest))
                                    b (get-in model [:event-subscribers :runs])))
          kept (reduce-kv (fn [kept k hold]
                            (let [end (until-beat model hold)]
                              (cond
                                (or (nil? end) (> end b)) kept
                                (and (<= end @oldest-due) (>= b (idle-window-end model hold))) (dissoc kept k)
                                (:expired-beat hold) kept
                                :else (assoc-in kept [k :expired-beat] end))))
                          current current)]
      (cond
        (identical? kept current) model
        (empty? kept) (update model :event-subscribers dissoc :holds)
        :else (assoc-in model [:event-subscribers :holds] kept)))
    model))

(defn idle-for
  "Beats since a human last wrote destination, or nil while a gesture holds
  it. ##Inf when no write is on record within idle-window-bars."
  [model destination]
  (let [hold (get (holds model) (destination-key destination))]
    (cond
      (nil? hold) ##Inf
      (touched? hold) nil
      :else (max 0.0 (- (beat model) (:released-beat hold))))))

(defn- portable-source [source]
  (when (map? source) (not-empty (select-keys source [:adapter :session-id :device-id :operator-id]))))

(defn- holdable? [k]
  (and (held-targets (:target k)) (or (:instance-id k) (= :variable (:target k)))))

(defn- released [model k b source release-beat]
  (cond-> {:destination k :touched-beat b :released-beat (double release-beat)}
    source (assoc :source source)))

(defn- later [model a b]
  (if (and a (not (touched? a)) (> (until-beat model a) (until-beat model b))) a b))

(defn touch
  "Start or extend holds on the destinations a committed human write touched,
  at the model's transport beat. With a gesture owner (a gesture's begin or
  sample) the hold stays until that gesture ends. Without one the write is
  released at once: the hold lasts for the grace, unless a gesture still
  holds the same destination. through-beat, when given, releases the hold at
  that later beat instead, for a human ramp that runs until then."
  ([model destinations source gesture] (touch model destinations source gesture nil))
  ([model destinations source gesture through-beat]
   (let [b (beat model)
         source (portable-source source)
         model (expire model)]
     (reduce (fn [model destination]
               (let [k (destination-key destination)
                     previous (get (holds model) k)]
                 (if-not (holdable? k)
                   model
                   (assoc-in model [:event-subscribers :holds k]
                             (cond
                               gesture (cond-> {:destination k :touched-beat b :gesture gesture}
                                         source (assoc :source source))
                               ;; A plain write does not end another surface's open gesture.
                               (touched? previous) previous
                               :else (later model previous (released model k b source (max b (or through-beat b)))))))))
             model destinations))))

(defn release
  "Release the holds a gesture owns: the grace starts at the transport beat.
  A gesture that holds nothing changes nothing."
  [model gesture]
  (let [b (beat model)
        model (expire model)
        owned (filter (fn [[_ hold]] (= gesture (:gesture hold))) (holds model))]
    (reduce (fn [model [k hold]]
              (assoc-in model [:event-subscribers :holds k]
                        (-> hold (dissoc :gesture) (assoc :released-beat b))))
            model owned)))

(defn release-session
  "Release every touched hold a surface session opened, as if its gestures had
  ended now: a device that detaches, crashes or loses its gesture end does not
  hold a control forever."
  [model session-id]
  (let [b (beat model)
        model (expire model)
        owned (filter (fn [[_ hold]] (and (touched? hold) (= (str session-id) (str (get-in hold [:source :session-id])))))
                      (holds model))]
    (reduce (fn [model [k hold]]
              (assoc-in model [:event-subscribers :holds k]
                        (-> hold (dissoc :gesture) (assoc :released-beat b))))
            model owned)))

(defn clear
  "End holds at once, an operator's choice: every hold, or only the one on
  destination. The record stays, holding nothing, so idle-for still knows
  when the performer last wrote it."
  [model destination]
  (let [b (beat model)
        end (fn [hold] (-> hold (dissoc :gesture)
                           (update :released-beat #(or % b))
                           (assoc :expired-beat b)))]
    (if destination
      (let [k (destination-key destination)]
        (cond-> model (get (holds model) k) (update-in [:event-subscribers :holds k] end)))
      (cond-> model (seq (holds model)) (update-in [:event-subscribers :holds] update-vals end)))))

(defn- find-hold [model destination blocks?]
  (let [k (destination-key destination)
        current (holds model)]
    (if (and (= :instance (:target k)) (:instance-id k))
      (some (fn [[hk hold]] (when (and (= (:instance-id k) (:instance-id hk)) (blocks? hold)) hold))
            (sort-by (comp pr-str key) current))
      (when-let [hold (get current k)] (when (blocks? hold) hold)))))

(defn holding
  "The hold that keeps agents off destination at beat b, or nil. An instance
  destination with no parameter (ending an instance) is held by any hold on
  that instance."
  [model destination b]
  (find-hold model destination #(covers? model % b)))

(defn- ended? [before after]
  (or (nil? after) (and (= :releasing (:phase after)) (not= :releasing (:phase before)))))

(defn ended-held-instance
  "The hold on an instance that the change from model before to model after
  ended, released or replaced, at beat b, or nil. A macro stop, a lighting
  scene relaunch or an instance end can each do that; an agent stands down."
  [before after b]
  (some (fn [[k hold]]
          (when-let [id (:instance-id k)]
            (when (and (covers? before hold b)
                       (get-in before [:instances id])
                       (not= :releasing (get-in before [:instances id :phase]))
                       (ended? (get-in before [:instances id]) (get-in after [:instances id])))
              hold)))
        (sort-by (comp pr-str key) (holds before))))

(defn known-end
  "The earliest beat hold could end: its grace end once released; while the
  control is touched, the grace end if it were released now. A post due
  before this beat is refused; a later one is checked again when due."
  [model hold]
  (if (touched? hold) (grace-end model (beat model)) (until-beat model hold)))

(defn admission-hold
  "The hold that rules out an agent's due beat at admission. For an instance
  end, check the earliest possible end of every hold on that instance."
  [model destination due]
  (find-hold model destination #(< due (known-end model %))))

(defn refusal
  "ex-info data for an agent write a hold refuses."
  [model hold]
  {:reason :human-held :destination (:destination hold)
   :held-by (:source hold) :touched? (touched? hold)
   :until-beat (until-beat model hold)})

(defn projection
  "The current holds, sorted by destination, as Studio, the REPL and agents
  read them: each with its destination, the human source, the beat it was
  touched, whether the control is still touched and the beat the hold ends
  (nil while touched)."
  [model]
  (let [b (beat model)]
    (->> (holds model)
         (keep (fn [[_ hold]]
                 (let [end (until-beat model hold)]
                   (when (or (nil? end) (< b end))
                     (cond-> {:destination (:destination hold) :touched? (nil? end)
                              :touched-beat (:touched-beat hold) :until-beat end}
                       (:source hold) (assoc :source (:source hold))
                       (:released-beat hold) (assoc :released-beat (:released-beat hold)))))))
         (sort-by (comp pr-str :destination))
         vec)))

(defn rebase
  "Shift hold anchors by a clock rebase offset. Active grace follows the bar
  grid at the new position. Overdue work retains the shifted expiry boundary."
  [s offset]
  (if (and (seq (:holds s)) (not (zero? offset)))
    (update s :holds update-vals
            (fn [hold] (cond-> (update hold :touched-beat + offset)
                         (:released-beat hold) (update :released-beat + offset)
                         (:expired-beat hold) (update :expired-beat + offset))))
    s))

(defn valid-state?
  "Saved holds are a map of destination to hold record."
  [holds]
  (and (map? holds)
       (every? (fn [[k hold]]
                 (and (map? k) (held-targets (:target k)) (map? hold) (= k (:destination hold))
                      (time/finite-number? (:touched-beat hold))
                      (or (not (contains? hold :expired-beat)) (time/finite-number? (:expired-beat hold)))
                      (if (contains? hold :gesture)
                        (and (vector? (:gesture hold)) (not (contains? hold :released-beat)))
                        (time/finite-number? (:released-beat hold)))))
               holds)))

(ns tolglow.preference
  "Preference events (#838): an operator's reaction to an agent decision,
  bound to that decision by musical position and kept in a local append-only
  ledger, tolglow-preference/1.

  A press is the owner command :preference/signal, the same from Studio, Push,
  the HTTP API and the REPL; only its :source differs. The owner binds it to
  the newest agent change in the credit window: the current and previous bar,
  or the current phrase for a section-level change. Positions are beats from
  the transport, so a tempo change between the decision and the press cannot
  move the credit. A press with no other operator input in the attention
  window is still recorded, with weight 0.

      (show/submit! rt :command {:op :preference/signal :signal :dislike :reason :too-busy
                                 :source {:adapter :repl :session-id \"repl\"}})

  The owner also derives events from an operator's own actions on agent
  work (derive-event): ending an agent's look is an :undo of its launch;
  writing a parameter the agent wrote this phrase is an :override when it
  goes against the agent's change (with its magnitude), otherwise a
  :demonstration, as is any write to an agent's look; a knob candidate reroll,
  keep or discard rates the generator's candidate. An agent's look still
  playing survival-phrases is a :survival (survive).

  Agent launches waiting to survive sit under [:extensions ::surviving]; it
  is kept across a seek or loop, unlike the credit ring.

  The owner keeps its recent agent changes and the last operator input under
  [:extensions ::recent], read from the shared reducer's accepted-command
  history once per cycle (observe). Recorded events wait under
  [:extensions ::pending] until the cycle commits; take-pending hands them to
  the ledger writer (tolglow.agent-log.writer), which never blocks the owner.
  Neither key is saved with the show.

  Design: the proposal on #838. Joen chose the default ledger location:
  ~/Library/Application Support/Tolglow/Preferences on macOS."
  (:require [afterglow.time :as musical-time]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.lighting-budget.agent-policy :as budget-policy])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def schema-id "tolglow-preference/1")

(def recent-key ::recent)

(def surviving-key
  "Agent launches waiting to be settled as survivals, by command ID."
  ::surviving)

(def ^:private survival-beat-key ::survival-beat)

(def pending-key ::pending)

(def signals
  "What each pressed signal implies about the decision it binds to (learning.md, section 1)."
  {:like {:polarity 1 :comparison :decision-over-unseen}
   :dislike {:polarity -1 :comparison :unseen-over-decision}
   :keep {:polarity 1 :comparison :decision-over-unseen}
   :reroll {:polarity -1 :comparison :candidate-rejected}
   :veto {:polarity -1 :comparison :rejected-over-what-ran}
   :never {:polarity -1 :comparison :ban}})

(def reasons #{:too-busy :too-dark :off-beat :wrong-colour :repetitive})

(def operations #{:preference/signal})

(def ^:private change-limit 64)

(def attention-bars
  "An operator input within this many bars before a press is attention evidence."
  4)

(def ^:private section-ops
  "Changes whose credit window is the phrase rather than the bar."
  #{:auto/configure :lighting/scene :macro/run :composition/start})

(defn- running-tests? []
  (boolean
   (when-let [test-ns (find-ns 'clojure.test)]
     (or (some-> (ns-resolve test-ns '*report-counters*) deref)
         (seq (some-> (ns-resolve test-ns '*testing-vars*) deref))))))

(defonce ^:private test-directory
  (delay (.toFile (Files/createTempDirectory "tolglow-test-preferences" (make-array FileAttribute 0)))))

(defn default-directory
  "The per-user ledger directory: Application Support on macOS, the XDG state
  directory elsewhere. Inside a clojure.test run, a temporary directory of
  this JVM, so no test writes the operator's own ledger."
  []
  (let [home (System/getProperty "user.home")]
    (cond
      (running-tests?) @test-directory
      (str/includes? (str/lower-case (System/getProperty "os.name")) "mac")
      (io/file home "Library" "Application Support" "Tolglow" "Preferences")
      :else (io/file (or (not-empty (System/getenv "XDG_STATE_HOME")) (io/file home ".local" "state"))
                     "tolglow" "preferences"))))

(defn default-path [] (str (io/file (default-directory) "ledger.jsonl")))

(defn- meter [model] (musical-time/normalize-meter (get-in model [:transport :meter])))

(defn- position [model beat]
  (let [{:keys [beats-per-bar bars-per-phrase]} (meter model)
        bar (long (Math/floor (/ beat beats-per-bar)))]
    {:beat (double beat) :bar bar :phrase (quot bar bars-per-phrase)
     :bpm (get-in model [:transport :bpm])}))

(defn- param-value
  "A look's current value of param, or its definition's default when unset."
  [model instance-id param]
  (when (and instance-id param)
    (let [instance (get-in model [:instances instance-id])
          param (keyword param)]
      (get-in instance [:params param] (get-in instance [:definition :params param :default])))))

(defn- change [before model {:keys [command ack]}]
  ;; A launch that starts later (quantised) is credited from when it starts.
  (let [instance-id (or (:instance-id command) (:instance-id ack))
        started (get-in model [:instances instance-id :started-at-beat])
        beat (double (max (get-in model [:transport :beat] 0) (if (number? started) started 0)))
        param (:param command)]
    (cond-> {:command-id (:command-id command) :op (:op command) :beat beat
             :session-id (get-in command [:source :session-id])}
      (:decision-id command) (assoc :decision-id (:decision-id command))
      (:cue-id command) (assoc :cue-id (:cue-id command))
      instance-id (assoc :instance-id instance-id)
      param (assoc :param (keyword param)
                   :from (param-value before instance-id param)
                   ;; A ramp's value is where it is heading.
                   :value (if (contains? command :to) (:to command) (param-value model instance-id param))))))

(def ^:private ending-ops #{:instance/end :instance/kill :instance/release :instance/remove})

(def ^:private write-ops #{:param/set :gesture/end})

(def derived
  "What each signal the owner derives from an operator's own action implies."
  {:undo {:polarity -1 :comparison :prior-over-decision}
   :override {:polarity -1 :comparison :operator-value-over-agent-value}
   :demonstration {:polarity 0 :comparison :demonstration}
   :reroll {:polarity -1 :comparison :candidate-rejected}
   :keep {:polarity 1 :comparison :decision-over-unseen}
   :veto {:polarity -1 :comparison :rejected-over-what-ran}
   :survival {:polarity 1 :comparison :decision-over-prior}})

(def survival-phrases
  "How long an agent's look must play, not ended by the operator, to count as
  having survived. Proposed default on #838, not an operator decision."
  1)

(def ^:private surviving-limit 256)

(declare event agent-command?)

(defn- contradicts?
  "Whether the operator's value goes against the agent's change: back the
  way it came for a number, any other value for anything else."
  [{:keys [from value]} operator-value]
  (if (or (number? value) (number? operator-value))
    ;; Without a known starting point a number's direction is unknown: not a correction.
    (boolean (and (number? from) (number? value) (number? operator-value)
                  (neg? (* (- value from) (- operator-value value)))))
    (not= value operator-value)))

(defn- latest-change [model pred]
  (some #(when (pred %) %) (rseq (vec (get-in model [:extensions recent-key :changes] [])))))

(defn- correction-start
  "The first beat an agent's write still counts as this phrase's: the phrase
  start, and across a phrase line at least the previous bar."
  [model beat]
  (let [{:keys [beats-per-bar bars-per-phrase]} (meter model)
        phrase-beats (* beats-per-bar bars-per-phrase)]
    (min (* phrase-beats (Math/floor (/ beat phrase-beats)))
         (* beats-per-bar (dec (Math/floor (/ beat beats-per-bar)))))))

(defn- launch-of
  "The agent's launch of a look: its recent change, or one described from the look."
  [before after instance-id beat]
  (let [instance (get-in before [:instances instance-id])]
    (or (latest-change after #(and (= instance-id (:instance-id %)) (#{:cue/launch :effect/launch} (:op %))))
        (when instance
          (cond-> {:op (if (:cue-id instance) :cue/launch :effect/launch) :instance-id instance-id
                   :beat (double (or (:started-at-beat instance) beat))}
            (:cue-id instance) (assoc :cue-id (:cue-id instance)))))))

(defn- derive-event
  "The event an operator's accepted command implies about an agent's or the
  knob generator's decision, or nil (learning.md, section 1: undo, override
  or demonstration, reroll, keep, discard)."
  [before after {:keys [command]}]
  (let [{:keys [op instance-id source command-id]} command
        beat (double (get-in after [:transport :beat] 0))
        agent-instance? (agent-command? before {:source (get-in before [:instances instance-id :source])})
        base {:command-id command-id :source source :derived? true}]
    (cond
      (and (ending-ops op) agent-instance?)
      ;; Ending the look undoes the launch that started it.
      (event after (assoc base :signal :undo :bound (launch-of before after instance-id beat)))

      (and (write-ops op) instance-id (:param command))
      (let [param (keyword (:param command))
            value (param-value after instance-id param)
            written (latest-change after #(and (= instance-id (:instance-id %)) (= param (:param %))
                                               (#{:param/set :param/ramp} (:op %))
                                               (>= (:beat %) (correction-start after beat))))]
        (cond
          (and written (contradicts? written value))
          (event after (assoc base :signal :override :bound written
                              :magnitude (when (and (number? value) (number? (:value written)))
                                           (double (- value (:value written))))
                              :operator-value value))
          (or written agent-instance?)
          (event after (assoc base :signal :demonstration :operator-value value
                              :bound (or written (launch-of before after instance-id beat))))))

      (#{:knob-candidate/reroll :knob-candidate/keep :knob-candidate/discard} op)
      (when-let [candidate (get-in before [:knob-candidates :candidate])]
        (event after (assoc base :signal ({:knob-candidate/reroll :reroll :knob-candidate/keep :keep
                                           :knob-candidate/discard :veto} op)
                            :bound {:op :knob-candidate/generate :candidate-id (:id candidate) :seed (:seed candidate)
                                    :beat beat :generator :knob-candidate}))))))

(defn- add-changes [model changes]
  (update-in model [:extensions recent-key]
             (fn [recent]
               (update (or recent {:changes []}) :changes
                       #(let [v (into (vec %) changes)] (subvec v (max 0 (- (count v) change-limit))))))))

(defn- agent-command?
  "An agent's command, or one auto or the energy autopilot sends for the
  agent that configured it."
  [model {:keys [source]}]
  (or (budget-policy/agent-source? source)
      (and (contains? #{:auto "auto"} (:adapter source))
           (budget-policy/agent-source? (get-in model [:auto :configured-by])))
      (and (contains? #{:autopilot "autopilot"} (:adapter source))
           (budget-policy/agent-source? (get-in model [:extensions :tolglow.autopilot/configured-by])))))

(declare observe-history survive)

(defn- track-survivals
  "Start counting each new agent launch toward survival, and note the first
  operator input (a press included) after each launch still counting."
  [model launches input-beat]
  (if (and (empty? launches) (nil? input-beat) (empty? (get-in model [:extensions surviving-key])))
    model
    (update-in model [:extensions surviving-key]
               (fn [pending]
                 (let [pending (cond->> (or pending {})
                                 input-beat (reduce-kv (fn [m id entry]
                                                         (assoc m id (cond-> entry (nil? (:input-beat entry))
                                                                       (assoc :input-beat input-beat))))
                                                       {}))
                       pending (reduce (fn [m launch]
                                         (assoc m (:command-id launch) {:launch launch :played 0.0
                                                                        :order (count m)}))
                                       pending launches)]
                   (if (<= (count pending) surviving-limit)
                     pending
                     (into {} (take-last surviving-limit (sort-by (comp :order val) pending)))))))))

(defn observe
  "Note the commands the shared reducer accepted between before and after:
  an agent's as a recent change at after's beat and, with :attention?, an
  operator's (other than a preference press) as attention evidence and as
  any event its action implies (derive-event). The owner passes :attention?
  only for messages a surface sent, never for its own writes on a
  performer's behalf. A transport that moved backwards (a seek or loop)
  clears what came before it. Cheap when nothing was accepted.

  Auto that an agent configured ([:auto :configured-by], #901) acts for that
  agent: its launches are the agent's changes, and so is the :auto request
  :message (the owner message just applied) that configured it."
  [before after {:keys [attention? message]}]
  (let [after (cond-> (observe-history before after attention?)
                ;; Once per cycle, on the end-of-cycle pass.
                (not attention?) (as-> m (survive before m)))]
    (if (and (= :auto (:type message))
             (budget-policy/agent-source? (get-in message [:payload :source]))
             (not (identical? (:auto before) (:auto after))))
      (add-changes after [{:op :auto/configure :command-id (get-in message [:payload :command-id])
                           :beat (double (get-in after [:transport :beat] 0))
                           :session-id (get-in message [:payload :source :session-id])}])
      after)))

(defn- survival-event
  "The :survival event for an agent launch that has played span beats, at
  due, the beat it got there. An operator input between the launch and due
  is attention evidence: they were there and left it playing. Without one
  it is kept with weight 0."
  [model {:keys [launch input-beat]} due]
  (let [attended? (boolean (and input-beat (<= input-beat due)))]
    (-> (event model {:command-id (:command-id launch) :signal :survival :derived? true :bound launch})
        (assoc :position (position model due)
               :actor {:role :operator :surface nil}
               :attention {:attended? attended? :evidence :left-playing :last-input-beat input-beat}
               :weight (if attended? 1.0 0.0)))))

(defn- audible?
  "Whether a look is playing as launched: running, started, not paused and
  not faded out."
  [model instance-id beat]
  (let [{:keys [phase started-at-beat system]} (get-in model [:instances instance-id])]
    (and (= :running phase)
         (or (not (number? started-at-beat)) (<= started-at-beat beat))
         (not (:paused? system))
         (not (and (number? (:opacity system)) (zero? (:opacity system)))))))

(defn- survive
  "Settle agent launches as survivals. Each counts the beats its look plays
  between before and after: transport advance of up to a bar per cycle, so a
  stopped transport, a seek or a loop adds nothing and loses nothing, and a
  paused, faded or not yet started look waits. Once it has played
  survival-phrases it writes a :survival event at the beat it got there. An
  ended look (an operator's end was already an :undo) or a press bound to the
  launch settles it with no event."
  [before after]
  (let [pending (get-in after [:extensions surviving-key])]
    (if (empty? pending)
      (cond-> after (contains? (:extensions after) survival-beat-key) (update :extensions dissoc survival-beat-key))
      (let [{:keys [beats-per-bar bars-per-phrase]} (meter after)
            span (double (* survival-phrases bars-per-phrase beats-per-bar))
            now (double (get-in after [:transport :beat] 0))
            ;; The transport may advance before the owner's cycle starts, so
            ;; count from the beat the previous pass saw.
            from (double (get-in after [:extensions survival-beat-key] now))
            delta (if (and (= (:epoch before) (:epoch after)) (< 0.0 (- now from) (inc beats-per-bar))) (- now from) 0.0)
            step (fn [[kept events] [id {:keys [launch played] :as entry}]]
                   (let [instance-id (:instance-id launch)]
                     (cond
                       (= :running (get-in after [:instances instance-id :phase]))
                       (let [started (get-in after [:instances instance-id :started-at-beat])
                             ;; Only the part of this cycle since the look started.
                             d (if (number? started) (min delta (max 0.0 (- now (double started)))) delta)
                             played' (cond-> played (audible? after instance-id now) (+ d))]
                         (if (>= played' span)
                           [kept (conj events (survival-event after entry (- now (- played' span))))]
                           [(assoc kept id (assoc entry :played played')) events]))
                       :else [kept events])))
            [kept events] (reduce step [{} []] (sort-by (comp :order val) pending))]
        (cond-> (if (empty? kept)
                  (update after :extensions dissoc surviving-key survival-beat-key)
                  (-> after (assoc-in [:extensions surviving-key] kept) (assoc-in [:extensions survival-beat-key] now)))
          (seq events) (update-in [:extensions pending-key] (fnil into []) events))))))

(defn- observe-history [before after attention?]
  (let [after (if (and (contains? (:extensions after) recent-key)
                       (< (double (get-in after [:transport :beat] 0)) (double (get-in before [:transport :beat] 0))))
                (update after :extensions dissoc recent-key)
                after)
        old-order (get-in before [:control :history-order])
        new-order (get-in after [:control :history-order])]
    (cond
      (not= (:epoch before) (:epoch after))
      ;; A restart starts a new show session: earlier changes take no credit.
      (cond-> after
        (some #(contains? (:extensions after) %) [recent-key surviving-key survival-beat-key])
        (update :extensions dissoc recent-key surviving-key survival-beat-key))
      (identical? old-order new-order) after
      :else
      (let [known (get-in before [:control :history] {})
            ;; The reducer appends each new command ID once (a repeated ID returns its
            ;; cached receipt unrecorded), so read back from the end to the first known one.
            entries (keep #(get-in after [:control :history %])
                          (reverse (take-while #(not (contains? known %)) (rseq (vec new-order)))))
            accepted (filter #(= :accepted (get-in % [:ack :status])) entries)
            beat (double (get-in after [:transport :beat] 0))
            agent (filter #(agent-command? after (:command %)) accepted)
            human (when attention?
                    (filter #(and (subscribers/human-source? (get-in % [:command :source]))
                                  (not (operations (get-in % [:command :op]))))
                            accepted))
            after (if (or (seq agent) (seq human))
                    (update-in after [:extensions recent-key]
                               (fn [recent]
                                 (cond-> (or recent {:changes []})
                                   (seq agent) (update :changes #(let [v (into (vec %) (map (partial change before after)) agent)]
                                                                   (subvec v (max 0 (- (count v) change-limit)))))
                                   (seq human) (assoc :attention-beat beat))))
                    after)
            launches (keep #(let [c (change before after %)]
                              (when (and (:instance-id c) (#{:cue/launch :effect/launch} (:op c))) c))
                           agent)
            ;; Any operator message counts as presence for survival, a press too.
            input? (and attention? (some #(subscribers/human-source? (get-in % [:command :source])) accepted))
            after (track-survivals after launches (when input? beat))
            implied (keep #(derive-event before after %) human)]
        (cond-> after
          (seq implied) (update-in [:extensions pending-key] (fnil into []) implied))))))

(defn- window-start
  "The first beat a change may sit at and still take a press at beat."
  [model beat op]
  (let [{:keys [beats-per-bar bars-per-phrase]} (meter model)
        bar (Math/floor (/ beat beats-per-bar))]
    ;; A section change keeps its phrase, and like any change at least the previous bar.
    (min (* beats-per-bar (dec bar))
         (if (section-ops op) (* beats-per-bar bars-per-phrase (Math/floor (/ bar bars-per-phrase))) ##Inf))))

(defn bind
  "The recent agent change a press at beat refers to: the one decision-id
  names, else the newest still inside its credit window."
  [model beat decision-id]
  (let [changes (rseq (vec (get-in model [:extensions recent-key :changes])))]
    (if decision-id
      (some #(when (= decision-id (:decision-id %)) %) changes)
      (some #(when (<= (window-start model beat (:op %)) (:beat %) beat) %) changes))))

(defn- attention [model beat]
  (let [last-input (get-in model [:extensions recent-key :attention-beat])
        window (* attention-bars (:beats-per-bar (meter model)))]
    {:last-input-beat last-input :window-bars attention-bars
     :attended? (boolean (and last-input (<= (- beat window) last-input beat)))}))

(defn- refuse! [message code] (throw (ex-info message {:control/error code})))

(defn event
  "The tolglow-preference/1 event for an accepted press, before the owner
  commits it. A derived event (derive-event) passes the decision as :bound;
  the operator's own action is its attention evidence."
  [model {:keys [command-id signal reason source decision-id bound magnitude operator-value derived?]}]
  (let [beat (double (get-in model [:transport :beat] 0))
        pressed? (not derived?)
        bound (if pressed? (bind model beat decision-id) bound)
        attention (if pressed? (attention model beat) {:attended? true :evidence :own-action})
        {:keys [polarity comparison]} (if pressed? (signals signal) (derived signal))]
    {:schema schema-id
     :event-id (str "pref/" (when-not pressed? (str (name signal) "/")) command-id)
     :command-id command-id
     :show-id (:show-id model) :epoch (:epoch model) :revision (:revision model)
     :position (position model beat)
     :signal (cond-> {:type signal :polarity polarity :comparison comparison :derived? (not pressed?)}
               reason (assoc :reason reason)
               (some? magnitude) (assoc :magnitude magnitude)
               (some? operator-value) (assoc :operator-value operator-value))
     :decision (when bound (merge bound (select-keys (position model (:beat bound)) [:bar :phrase])))
     :actor {:role :operator :surface (:adapter source)}
     :attention attention
     :weight (if (:attended? attention) 1.0 0.0)
     :propensity nil
     :scope {:consent :local}}))

(defn apply-operation
  "The :preference/signal domain operation: validate the press, record its
  event to commit with this cycle, and answer with what it bound to."
  [model {:keys [signal reason source] :as command}]
  (let [signal (some-> signal keyword)
        reason (some-> reason keyword)]
    (when-not (contains? signals signal)
      (refuse! (str "Signal must be one of " (str/join ", " (map name (sort (keys signals))))) :invalid-signal))
    (when (and reason (not (reasons reason)))
      (refuse! (str "Reason must be one of " (str/join ", " (map name (sort reasons)))) :invalid-reason))
    (when-not (subscribers/human-source? source)
      (refuse! "Only an operator surface can record a preference" :operator-only))
    ;; Only the press's own fields: a caller cannot pose as a derived event.
    (let [e (event model (assoc (select-keys command [:command-id :source :decision-id]) :signal signal :reason reason))]
      ;; A press rates the decision itself, so it no longer waits to survive.
      {:model (cond-> (update-in model [:extensions pending-key] (fnil conj []) e)
                (get-in model [:extensions surviving-key (get-in e [:decision :command-id])])
                (update-in [:extensions surviving-key] dissoc (get-in e [:decision :command-id])))
       :events []
       :result {:event-id (:event-id e) :weight (:weight e)
                :bound (when-let [d (:decision e)] (select-keys d [:decision-id :command-id :op :bar :beat]))}})))

(defn json-record
  "data as JSON-ready values, the one encoding of the ledger and of clip
  passage files: keywords as their names (with namespace), records as maps,
  sets as vectors and non-finite numbers as null."
  [data]
  (walk/prewalk (fn [x] (cond (record? x) (into {} x)
                             (keyword? x) (subs (str x) 1)
                             (set? x) (vec x)
                             (and (double? x) (not (Double/isFinite x))) nil
                             (and (float? x) (not (Float/isFinite x))) nil
                             :else x))
                data))

(defn take-pending
  "[model events]: the events recorded this cycle, and the model without them."
  [model]
  (if-let [events (seq (get-in model [:extensions pending-key]))]
    [(update model :extensions dissoc pending-key) (vec events)]
    [model nil]))

(defn without-live-state
  "The model as saved: no recent changes or unwritten events."
  [model]
  (cond-> model
    (some #(contains? (:extensions model) %) [recent-key pending-key surviving-key survival-beat-key])
    (update :extensions dissoc recent-key pending-key surviving-key survival-beat-key)))

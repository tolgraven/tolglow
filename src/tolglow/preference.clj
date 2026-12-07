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

(defn- change [model {:keys [command ack]}]
  ;; A launch that starts later (quantised) is credited from when it starts.
  (let [instance-id (or (:instance-id command) (:instance-id ack))
        started (get-in model [:instances instance-id :started-at-beat])
        beat (double (max (get-in model [:transport :beat] 0) (if (number? started) started 0)))]
    (cond-> {:command-id (:command-id command) :op (:op command) :beat beat
             :session-id (get-in command [:source :session-id])}
      (:decision-id command) (assoc :decision-id (:decision-id command))
      (:cue-id command) (assoc :cue-id (:cue-id command))
      instance-id (assoc :instance-id instance-id)
      (:param command) (assoc :param (:param command)))))

(defn observe
  "Note the commands the shared reducer accepted between before and after:
  an agent's as a recent change at after's beat and, with :attention?, an
  operator's (other than a preference press) as attention evidence. The owner
  passes :attention? only for messages a surface sent, never for its own
  writes on a performer's behalf. A transport that moved backwards (a seek or
  loop) clears what came before it. Cheap when nothing was accepted."
  [before after {:keys [attention?]}]
  (let [after (if (and (contains? (:extensions after) recent-key)
                       (< (double (get-in after [:transport :beat] 0)) (double (get-in before [:transport :beat] 0))))
                (update after :extensions dissoc recent-key)
                after)
        old-order (get-in before [:control :history-order])
        new-order (get-in after [:control :history-order])]
    (cond
      (not= (:epoch before) (:epoch after))
      ;; A restart starts a new show session: earlier changes take no credit.
      (cond-> after (contains? (:extensions after) recent-key) (update :extensions dissoc recent-key))
      (identical? old-order new-order) after
      :else
      (let [known (get-in before [:control :history] {})
            entries (keep #(when-not (contains? known %) (get-in after [:control :history %])) new-order)
            accepted (filter #(= :accepted (get-in % [:ack :status])) entries)
            beat (double (get-in after [:transport :beat] 0))
            agent (filter #(budget-policy/agent-source? (get-in % [:command :source])) accepted)
            human? (some #(and attention? (subscribers/human-source? (get-in % [:command :source]))
                               (not (operations (get-in % [:command :op]))))
                         accepted)]
        (if (or (seq agent) human?)
          (update-in after [:extensions recent-key]
                     (fn [recent]
                       (cond-> (or recent {:changes []})
                         (seq agent) (update :changes #(let [v (into (vec %) (map (partial change after)) agent)]
                                                         (subvec v (max 0 (- (count v) change-limit)))))
                         human? (assoc :attention-beat beat))))
          after)))))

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
  "The tolglow-preference/1 event for an accepted press, before the owner commits it."
  [model {:keys [command-id signal reason source decision-id]}]
  (let [beat (double (get-in model [:transport :beat] 0))
        bound (bind model beat decision-id)
        {:keys [attended?] :as attention} (attention model beat)
        {:keys [polarity comparison]} (signals signal)]
    {:schema schema-id
     :event-id (str "pref/" command-id)
     :command-id command-id
     :show-id (:show-id model) :epoch (:epoch model) :revision (:revision model)
     :position (position model beat)
     :signal (cond-> {:type signal :polarity polarity :comparison comparison} reason (assoc :reason reason))
     :decision (when bound (merge bound (select-keys (position model (:beat bound)) [:bar :phrase])))
     :actor {:role :operator :surface (:adapter source)}
     :attention attention
     :weight (if attended? 1.0 0.0)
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
    (let [e (event model (assoc command :signal signal :reason reason))]
      {:model (update-in model [:extensions pending-key] (fnil conj []) e)
       :events []
       :result {:event-id (:event-id e) :weight (:weight e)
                :bound (when-let [d (:decision e)] (select-keys d [:decision-id :command-id :op :bar :beat]))}})))

(defn json-record
  "event as JSON-shaped data: keywords as their names, so a reader in any
  language sees the same strings."
  [event]
  (walk/postwalk #(if (keyword? %) (if-let [n (namespace %)] (str n "/" (name %)) (name %)) %) event))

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
    (or (contains? (:extensions model) recent-key) (contains? (:extensions model) pending-key))
    (update :extensions dissoc recent-key pending-key)))

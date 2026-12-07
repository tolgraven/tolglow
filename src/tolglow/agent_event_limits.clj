(ns tolglow.agent-event-limits
  "Show-owner allowances for agent schedule posts and cancellations (#831):
  accepted events due in one bar, in total and per source, pending agent events, and
  an agent's cancellations of its own events per phrase. Counts follow the
  transport bar and phrase, so they scale with tempo. Human sources are never
  counted. Agent mood and palette changes count per bar and phrase too,
  pending and applied. A changed per-bar or per-phrase setting applies from the next bar
  (or phrase) line: the limits in force are captured when a window opens. The
  pending ceiling applies at once. Pure functions of the model."
  (:require [afterglow.time :as time]
            [tolglow.human-holds :as holds]))

(def settings-scope :agent-event-limits)

(def defaults
  {:events-per-bar 16
   :events-per-bar-per-source 8
   :pending-events 128
   :cancels-per-phrase 8
   :looks-per-bar 4
   :dwell-bars 1
   :moods-per-bar 1
   :moods-per-phrase 2
   :palettes-per-phrase 1})

(def ^:private max-pending 256)

(defn settings
  "The operator's limits, defaults filled in."
  [model]
  (merge defaults (get-in model [:settings settings-scope])))

(defn validate-settings!
  "Validate {:events-per-bar :events-per-bar-per-source :pending-events
  :cancels-per-phrase :looks-per-bar :dwell-bars :moods-per-bar
  :moods-per-phrase :palettes-per-phrase}: nonnegative integers,
  pending at most 256. Zero allows none (zero dwell bars: no dwell). Missing
  keys use `defaults`."
  [s]
  (when-not (and (map? s) (every? (set (keys defaults)) (keys s))
                 (every? #(and (integer? %) (not (neg? %))) (vals s))
                 (<= (:pending-events s 0) max-pending))
    (throw (ex-info (str "Agent event limits take nonnegative integers for " (vec (keys defaults))
                         ", with :pending-events at most " max-pending)
                    {:code :invalid-agent-event-limits :settings s})))
  s)

(def ^:private state-path [:extensions ::windows])

(def ^:private source-limit 64)

(def ^:private bar-limit 512)

(def ^:private change-limit 256)

(defn- source-key
  "An agent's conversation across runs, as scheduler ownership counts it:
  keyword and string IDs alike, a long ID by its hash."
  [{:keys [session-id]}]
  (let [text (cond (keyword? session-id) (subs (str session-id) 1) (some? session-id) (str session-id))]
    [:agent (if (and text (> (count text) 128)) (str "#" (hash text)) text)]))

(def ^:private overflow-key
  "Sources past the table's capacity share one count, so none goes unlimited."
  [:agent ::overflow])

(defn- tracked-key [w source]
  (let [k (source-key source)]
    (if (or (contains? (:sources w) k) (< (count (:sources w)) source-limit)) k overflow-key)))

(defn- index [model unit]
  (let [beat (rationalize (get-in model [:transport :beat] 0))
        period (rationalize (time/duration->beats {unit 1} (get-in model [:transport :meter])))]
    [period (long (Math/floor (double (/ beat period))))]))

(defn- window
  "The open window for unit (:bars or :phrases): a fresh one, with the limits
  now in force, when the transport has moved on."
  [model unit]
  (let [[period n] (index model unit)
        w (get-in model (conj state-path unit))]
    (if (and w (= n (:n w)) (= period (:period w)))
      w
      {:n n :period period :limits (settings model) :total 0 :sources {}})))

(defn- charge [w source]
  (-> w (update :total inc) (update-in [:sources (tracked-key w source)] (fnil inc 0))))

(defn- pending-agent-count [runs]
  (count (filter #(holds/agent-source? (get-in % [:scheduled :source])) runs)))

(defn- bar-of [model beat]
  (let [period (rationalize (time/duration->beats {:bars 1} (get-in model [:transport :meter])))]
    (long (Math/floor (double (/ (rationalize beat) period))))))

(defn- phrase-start-beat [model]
  (let [[period n] (index model :phrases)] (* period n)))

(defn applied-changes
  "Agent mood changes that have applied in the current phrase, as
  [due-beat palette?]: kept here, not read back from the scheduler's recent
  outcomes, so a busy schedule cannot push them out of the phrase count. A
  meter change renumbers phrases, so it forgets them."
  [model]
  (let [{:keys [changes changes-meter]} (get-in model state-path)
        start (phrase-start-beat model)]
    (if (= changes-meter (get-in model [:transport :meter]))
      (filterv #(>= (rationalize (first %)) start) changes)
      [])))

(defn record-change
  "Remember an agent mood change (palette? when it sets the palette) that
  applied, by its due beat. Human changes are not counted."
  [model source due palette?]
  (if-not (holds/agent-source? source)
    model
    (-> model
        (assoc-in (conj state-path :changes)
                  (vec (take-last change-limit (conj (applied-changes model) [(double due) (boolean palette?)]))))
        (assoc-in (conj state-path :changes-meter) (get-in model [:transport :meter])))))

(defn admit-events
  "Admit a whole batch of agent events, or refuse it. dues are the events'
  due beats in request order; runs is the scheduler's pending run list.
  Events count against the bar they are due in, so a plan for the coming
  bars is not charged to this one, and a cancelled event keeps its charge, so
  withdrawing and reposting cannot thrash one bar. Returns {:model} with the
  charges recorded, or {:refusal {:limit :max ...}}. Human sources pass."
  ([model source runs dues] (admit-events model source runs dues []))
  ([model source runs dues looks] (admit-events model source runs dues looks {}))
  ([model source runs dues looks {:keys [moods palettes new-changes]}]
  ;; moods and palettes are the due beats of every agent mood and palette
  ;; change in force (pending, applied and these): checked, never stored.
  (if-not (holds/agent-source? source)
    {:model model}
    (let [current (window model :bars)
          {:keys [events-per-bar events-per-bar-per-source looks-per-bar moods-per-bar]} (merge defaults (:limits current))
          ;; Per-phrase limits change on the phrase line, like cancels-per-phrase.
          {:keys [moods-per-phrase palettes-per-phrase]} (merge defaults (:limits (window model :phrases)))
          bars-per-phrase (long (get-in model [:transport :meter :bars-per-phrase] 4))
          phrase-of (fn [bar] (Math/floorDiv (long bar) bars-per-phrase))
          pending-limit (:pending-events (settings model))
          ;; Charges for bars already passed are dropped; a meter change
          ;; renumbers bars, so it drops them all.
          meter (get-in model [:transport :meter])
          stored (get-in model state-path)
          ;; Kept from the current phrase's first bar, so phrase counts see it whole.
          due-bars (if (= meter (:due-meter stored))
                     (into {} (filter #(>= (key %) (* bars-per-phrase (phrase-of (:n current))))) (:due-bars stored))
                     {})
          pending (pending-agent-count runs)
          charged (reduce (fn [bars beat]
                            (let [b (bar-of model beat)]
                              (update bars b #(charge (or % {:total 0 :sources {}}) source))))
                          due-bars dues)
          tally (fn [bars k beats] (reduce (fn [bars beat] (update-in bars [(bar-of model beat) k] (fnil inc 0))) bars beats))
          charged (tally charged :looks looks)
          changes (-> {} (tally :moods moods) (tally :palettes palettes))
          in-phrase (fn [k p] (reduce + (for [[b w] changes :when (= p (phrase-of b))] (get w k 0))))
          phrase-over (some (fn [p]
                              (cond (> (in-phrase :moods p) moods-per-phrase)
                                    {:limit :moods-per-phrase :max moods-per-phrase :phrase p}
                                    (> (in-phrase :palettes p) palettes-per-phrase)
                                    {:limit :palettes-per-phrase :max palettes-per-phrase :phrase p}))
                            (sort (distinct (map #(phrase-of (bar-of model %)) new-changes))))
          new-bars (set (map #(bar-of model %) new-changes))
          mood-over (some (fn [b] (when (> (get-in changes [b :moods] 0) moods-per-bar)
                                    {:limit :moods-per-bar :max moods-per-bar :bar b}))
                          (sort new-bars))
          over (some (fn [[b w]]
                       (cond (> (:total w) events-per-bar) {:limit :events-per-bar :max events-per-bar :bar b}
                             (> (:looks w 0) looks-per-bar) {:limit :looks-per-bar :max looks-per-bar :bar b}
                             (> (get-in w [:sources (tracked-key w source)] 0) events-per-bar-per-source)
                             {:limit :events-per-bar-per-source :max events-per-bar-per-source :bar b}))
                     (sort-by key (select-keys charged (map #(bar-of model %) dues))))]
      (cond
        (> (+ pending (count dues)) pending-limit)
        {:refusal {:limit :pending-events :max pending-limit :pending pending :requested (count dues)}}
        over {:refusal over}
        mood-over {:refusal mood-over}
        phrase-over {:refusal phrase-over}
        ;; Bounded without forgetting: a bar's charge is never dropped early.
        (> (count charged) bar-limit) {:refusal {:limit :tracked-bars :max bar-limit}}
        :else {:model (-> model
                          (assoc-in (conj state-path :bars) current)
                          (assoc-in (conj state-path :phrases) (window model :phrases))
                          (assoc-in (conj state-path :due-bars) charged)
                          (assoc-in (conj state-path :due-meter) meter))})))))

(defn dwell-refusal
  "Refuse an agent ending or removing a look launched by an agent less than
  :dwell-bars before the event's due beat, or nil. instance-ids are the
  instances the event names. One-shots are exempt (they end themselves)."
  [model source due instance-ids]
  (when (holds/agent-source? source)
    (let [bars (:dwell-bars (settings model))
          span (double (time/duration->beats {:bars bars} (get-in model [:transport :meter])))]
      (when (pos? bars)
        (some (fn [id]
                (let [{:keys [started-at-beat launch-mode] started-by :source} (get-in model [:instances id])]
                  (when (and started-at-beat (holds/agent-source? started-by) (not= :one-shot launch-mode)
                             (< (double due) (+ (double started-at-beat) span)))
                    {:limit :dwell-bars :max bars :instance-id id
                     :until-beat (+ (double started-at-beat) span)})))
              instance-ids)))))

(defn admit-cancel
  "Charge an agent's cancellation of n of its own pending events against its
  phrase allowance. Returns {:model} or {:refusal}. always? charges without
  refusing (an agent standing down). A cancellation that names
  nothing pending is free, and so is any while the transport is stopped
  (nothing fires, and a stopped phrase never ends); human sources are never
  charged."
  ([model source n] (admit-cancel model source n false))
  ([model source n always?]
  (if (or (zero? n) (not (holds/agent-source? source)) (not (get-in model [:transport :playing?])))
    {:model model}
    (let [w (window model :phrases)
          max-cancels (get-in w [:limits :cancels-per-phrase])
          used (get-in w [:sources (tracked-key w source)] 0)]
      (if (or always? (<= (+ used n) max-cancels))
        {:model (assoc-in model (conj state-path :phrases) (reduce (fn [w _] (charge w source)) w (range n)))}
        {:refusal {:limit :cancels-per-phrase :max max-cancels :used used :requested n :phrase (:n w)}})))))

(defn clear
  "Drop windows when the show restarts or is saved."
  [model]
  (if (get-in model state-path) (update model :extensions dissoc (peek state-path)) model))

(defn projection
  "Limits in force and counts in the current bar and phrase."
  [model]
  (let [bar (window model :bars)
        bar (merge bar (select-keys (get-in model (conj state-path :due-bars (:n bar))) [:total :sources]))
        phrase (window model :phrases)
        rows (fn [w] (vec (for [[[_ session :as k] n] (sort-by (comp str key) (:sources w))]
                            (if (= k overflow-key)
                              {:source {:adapter :agent} :other-sources true :count n}
                              {:source (cond-> {:adapter :agent} session (assoc :session-id session)) :count n}))))]
    {:bar (:n bar)
     :events-this-bar (:total bar 0)
     :events-by-source (rows bar)
     :phrase (:n phrase)
     :cancels-by-source (rows phrase)
     :limits (merge (:limits bar) (select-keys (:limits phrase) [:cancels-per-phrase :moods-per-phrase :palettes-per-phrase]))
     :next-limits (settings model)}))

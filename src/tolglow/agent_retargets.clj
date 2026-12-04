(ns tolglow.agent-retargets
  "Show-owner admission for new agent retargets of a running parameter (#831).
  The count belongs to the destination and the transport bar, across agents.
  State is private to the running show. No clocks or side effects run here."
  (:require [afterglow.time :as time]
            [tolglow.lighting-budget.agent-policy :as budget-policy]))

(def settings-scope :agent-rate-limits)

(defn validate-settings!
  "Validate the operator's per-destination retarget budget. Empty settings
  select the default of two per bar. Zero disallows new agent retargets."
  [settings]
  (let [limit (:retargets-per-bar settings 2)]
    (when-not (and (map? settings) (every? #{:retargets-per-bar} (keys settings))
                   (integer? limit) (not (neg? limit)))
      (throw (ex-info "Agent rate limits require a nonnegative integer :retargets-per-bar"
                      {:code :invalid-agent-rate-limits :settings settings}))))
  settings)

(def ^:private state-path [:extensions ::windows])

(defn- bar-index [beat beats-per-bar]
  (let [position (/ (rationalize beat) beats-per-bar)]
    (if (ratio? position)
      (let [n (numerator position)
            whole (quot n (denominator position))]
        (if (neg? n) (dec whole) whole))
      position)))

(defn- window [{:keys [transport] :as model}]
  (let [beats-per-bar (rationalize (time/duration->beats {:bars 1} (:meter transport)))
        bar (bar-index (:beat transport 0) beats-per-bar)
        previous (get-in model state-path)
        bars (if (= beats-per-bar (:beats-per-bar previous)) (:bars previous) {})
        entry (get bars bar {:limit (get-in model [:settings settings-scope :retargets-per-bar] 2)
                             :counts {}})]
    {:bar bar :entry entry :beats-per-bar beats-per-bar :bars bars}))

(defn- remember [model {:keys [bar entry beats-per-bar bars]}]
  ;; Retain adjacent bars so a phase nudge across a line cannot refill either one.
  (assoc-in model state-path {:beats-per-bar beats-per-bar
                             :bars (assoc (select-keys bars [(dec bar) (inc bar)]) bar entry)}))

(defn hold-current-limit
  "Keep the old limit for the currently playing bar when the operator edits it."
  [model]
  (remember model (window model)))

(defn clear
  "Start without any prior admission windows when the show is restarted or saved."
  [model]
  (if (get-in model state-path)
    (update model :extensions dissoc (peek state-path))
    model))

(defn admit
  "Charge one successful retarget in the proposed model, or return refusal
  details. The caller runs the bound-budget policy first. A parameter that
  policy protects can still tighten a budget after the retarget limit."
  [before after destination]
  (if (budget-policy/bound-parameter? before destination)
    {:model after}
    (let [{:keys [bar entry] :as window} (window before)
          limit (:limit entry)
          used (get-in entry [:counts destination] 0)]
      (if (< used limit)
        {:model (remember after (assoc-in window [:entry :counts destination] (inc used)))}
        {:refusal {:destination destination :bar bar :limit limit}}))))

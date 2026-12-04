(ns tolglow.agent-retargets
  "Show-owner admission for new agent retargets of a running parameter (#831).
  The count belongs to the destination and the transport bar, across agents.
  State is private to the running show. No clocks or side effects run here."
  (:require [afterglow.control.bounded :as bounded]
            [afterglow.time :as time]
            [clojure.string :as str]
            [tolglow.lighting-budget.agent-policy :as budget-policy])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def settings-scope :agent-rate-limits)

(def ^:private default-limit 2)

(defn configured-limit
  "The operator's limit for each destination in a fresh bar."
  [model]
  (get-in model [:settings settings-scope :retargets-per-bar] default-limit))

(defn validate-settings!
  "Validate the operator's per-destination retarget budget. Empty settings
  select the default of two per bar. Zero disallows new agent retargets."
  [settings]
  (let [limit (:retargets-per-bar settings default-limit)]
    (when-not (and (map? settings) (every? #{:retargets-per-bar} (keys settings))
                   (integer? limit) (not (neg? limit)))
      (throw (ex-info "Agent rate limits require a nonnegative integer :retargets-per-bar"
                      {:code :invalid-agent-rate-limits :settings settings}))))
  settings)

(def ^:private state-path [:extensions ::windows])

(def ^:private refusals-path [:extensions ::refusals])

(def ^:private source-limit 64)

(def ^:private retry-limit 1024)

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
        entry (get bars bar {:limit (configured-limit model)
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
  "Drop admission windows and refusal totals when the show restarts or is saved."
  [model]
  (if (or (get-in model state-path) (get-in model refusals-path))
    (update model :extensions dissoc (peek state-path) (peek refusals-path))
    model))

(defn- refusal-source [{:keys [session-id]}]
  ;; As in scheduler ownership, an agent conversation is the source across runs.
  (cond
    (nil? session-id) {:adapter :agent}
    (and (string? session-id) (<= (count session-id) 128))
    (cond-> {:adapter :agent} (not (str/blank? session-id)) (assoc :session-id session-id))))

(defn- receipt-key [source command-id]
  (when command-id
    (let [text (str command-id)]
      [source (if (<= (count text) 256)
                command-id
                ;; Command history accepts arbitrary ID lengths. Retain a fingerprint here.
                (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                                      (.getBytes text StandardCharsets/UTF_8))]
                  [(keyword? command-id) (.formatHex (HexFormat/of) digest)]))])))

(defn record-refusal
  "Count an owner rate-limit verdict while leaving the refused write unapplied.
  A scheduled target is visited once by its run cursor. Direct and knob writes
  can retry, so retain a bounded set of recently refused command IDs. A retry
  can still become admissible as the show advances. Sources that cannot be
  retained contribute to a single overflow total."
  ([model source] (record-refusal model source nil))
  ([model source command-id]
   (let [source (refusal-source source)
         id (receipt-key source command-id)
         {:keys [rows indices retries retry-order] :or {rows [] indices {} retries #{} retry-order []} :as state}
         (get-in model refusals-path {})]
     (if (contains? retries id)
       model
       (let [index (get indices source)
             counted (cond
                       (some? index) (update-in state [:rows index :count] inc)
                       (and source (< (count rows) source-limit))
                       (assoc state :rows (conj rows {:source source :count 1})
                                    :indices (assoc indices source (count rows)))
                       :else (update state :other-refusals (fnil inc 0)))
             counted (if id
                       (let [[order evicted] (bounded/append retry-order id retry-limit)]
                         (assoc counted :retry-order order :retries (reduce disj (conj retries id) evicted)))
                       counted)]
         (assoc-in model refusals-path counted))))))

(defn projection
  "Rate limits and refusal counts from one committed show model."
  [model]
  (let [{:keys [bar entry]} (window model)
        {:keys [rows other-refusals] :or {rows [] other-refusals 0}} (get-in model refusals-path)]
    {:bar bar
     :current-retargets-per-bar (:limit entry)
     :next-retargets-per-bar (configured-limit model)
     :refusals rows
     :other-refusals other-refusals}))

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

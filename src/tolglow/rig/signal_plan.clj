(ns tolglow.rig.signal-plan
  "The signal plan of a translation (#886, spec
  docs/research/native-agent/cross-rig.md section 2, \"Missing signals\").

  A show depends on live signals in two places: patch routes from a source
  (an audio feature, a stem port, a MIDI or control input, automation) to a
  knob or a cue parameter, and event subscribers that match an audio, sensor
  or sync event. `plan` walks the spec's decision ladder for each such signal
  against the target's signal inventory and returns one decision per signal,
  in the tolglow-xrig/1 decision shape, with the step taken and every other
  valid step kept as a candidate:

  - rebind (XJ10, deterministic): the target has the same signal ID;
  - substitute (XJ10, judgement): a same-meaning signal from the
    substitution table is in the inventory;
  - stand-in (XJ10, judgement): a seeded generator on the beat clock
    (tolglow.signal-tracks.stand-in), gated by audio/energy when the target
    has it;
  - operator (XO3): the signal launches or ends cues. The default is hold, so
    no substitute or stand-in launches a cue until the operator chooses one.

  The inventory is an assertion about the venue (XO3): pass it as :signals
  (IDs, or a map of ID to kind). Without one it is derived from a target show
  (its patch sources and observed ports); a reference rig has none.

  This is the plan only. Applying it to the routes and subscribers of the
  translated show is a later slice. Everything here is pure."
  (:require [afterglow.runtime.replay :as replay]
            [clojure.string :as str]))

(def version "xrig-signals/1")

(def ^:private structural-ops
  "Subscriber actions that change the show's structure, not only a value."
  #{:cue/launch :effect/launch :instance/end :instance/kill :lighting/scene :macro/run :macro/stop})

(defn- text [x]
  (cond (keyword? x) (if-let [ns (namespace x)] (str ns "/" (name x)) (name x))
        (nil? x) nil
        :else (str x)))

(def ^:private stem-port-substitutes
  "Spec table \"Substitute candidates\": a stem port to mix feature ports, in
  order."
  {["kick" "onset"] ["audio/kick-rms"]
   ["kick" "level"] ["audio/kick-rms"]
   ["snare" "onset"] ["audio/mid-rms"]
   ["snare" "level"] ["audio/mid-rms"]
   ["hats" "onset"] ["audio/high-rms"]
   ["hats" "level"] ["audio/high-rms"]
   ["bass" "level"] ["audio/low-rms"]
   ["bass" "onset"] ["audio/low-rms"]
   ["vocals" "level"] ["audio/mid-rms"]
   ["guitar" "level"] ["audio/mid-rms"]
   ["keys" "level"] ["audio/mid-rms"]
   ["full" "level"] ["audio/rms"]
   ["full" "onset"] ["audio/peak"]})

(def ^:private stem-event-substitutes
  "A stem's onset events to mix events. Snare and hats take mix onsets."
  {"kick" ["audio/kick"] "snare" ["audio/onset"] "hats" ["audio/onset"] "full" ["audio/onset"]})

(def ^:private mix-events
  #{:audio/kick :audio/beat :audio/onset :audio/energy :audio/breakdown-start :audio/breakdown-end
    :audio/section-change})

(def ^:private gate-signal "audio/energy")

;; Inventory ------------------------------------------------------------------

(defn- kind-of
  "A signal's kind from its ID's family, or nil when the ID does not say."
  [id]
  (let [id (text id)]
    (cond (or (str/starts-with? id "audio/") (str/starts-with? id "stem/")) :audio
          (str/starts-with? id "midi/") :midi
          (str/starts-with? id "control/") :control
          (str/starts-with? id "automation/") :automation
          :else nil)))

(defn inventory
  "The target's signals, {:signals {id kind-or-nil} :asserted? bool}. IDs are
  text. signals (opts :signals) wins; otherwise a target show's patch sources
  and observed ports."
  [target signals]
  (if (some? signals)
    {:asserted? true
     :signals (into (sorted-map)
                    (if (map? signals)
                      (map (fn [[id kind]] [(text id) (some-> kind keyword)]) signals)
                      (map (fn [id] [(text id) (kind-of id)]) signals)))}
    {:asserted? false
     :signals (into (sorted-map)
                    (when (map? target)
                      (concat (for [[id port] (get-in target [:routing :ports])] [(text id) (:kind port)])
                              (for [[id source] (get-in target [:routing :spec :sources])] [(text id) (:kind source)]))))}))

(defn inventory-digest [{:keys [signals]}] (replay/digest (vec signals)))

(defn- present?
  "The target has signal id, of kind when both sides know their kind."
  ([signals id] (contains? signals id))
  ([signals id kind]
   (and (contains? signals id)
        (let [k (get signals id)] (or (nil? k) (nil? kind) (= k kind))))))

(defn- family? [signals prefix] (boolean (some #(str/starts-with? % prefix) (keys signals))))

(defn- mix? [signals] (boolean (some #(str/starts-with? % "audio/") (keys signals))))

(defn- event-present?
  "Whether the target emits event signal id: a stem's onsets need that stem,
  a mix event (or any audio event) any mix feature, a sensor's gestures that
  sensor, a sync clock any sync source."
  [signals id]
  (or (present? signals id)
      (cond (re-matches #"stem/[a-z][a-z0-9-]*" id) (present? signals (str id "/onset"))
            (or (contains? mix-events (keyword id)) (= "audio/*" id)) (mix? signals)
            (str/starts-with? id "sensor/") (family? signals (str/join "/" (take 2 (str/split id #"/"))))
            (str/starts-with? id "sync/") (family? signals "sync/")
            :else false)))

(defn- reads
  "What an event signal's presence depends on beyond its own ID, for the
  decision's inputs digest."
  [signals id]
  (cond (re-matches #"stem/[a-z][a-z0-9-]*" id) {:stem-onset (present? signals (str id "/onset"))}
        (or (contains? mix-events (keyword id)) (= "audio/*" id)) {:mix (mix? signals)}
        (str/starts-with? id "sensor/") {:sensor (event-present? signals id)}
        (str/starts-with? id "sync/") {:sync (family? signals "sync/")}
        :else nil))

;; What the show depends on ---------------------------------------------------

(defn- stem-port [id]
  (when-let [[_ stem feature] (re-matches #"stem/([a-z][a-z0-9-]*)/(level|onset)" id)] [stem feature]))

(defn- route-uses
  "{signal-id {:kind :uses [...]}} from the show's patch."
  [model]
  (let [spec (get-in model [:routing :spec])
        sources (:sources spec) destinations (:destinations spec)
        lookup (fn [m k] (or (get m k) (get m (keyword (text k))) (get m (text k))))]
    (reduce (fn [acc {:keys [id source destination]}]
              (let [signal (text source)
                    target (lookup destinations destination)]
                (-> acc
                    (assoc-in [signal :kind] (:kind (lookup sources source)))
                    (assoc-in [signal :port?] true)
                    (update-in [signal :uses] (fnil conj [])
                               (cond-> {"route" (text id)}
                                 (contains? target :knob-id) (assoc "knob" (text (:knob-id target)))
                                 (contains? target :cue-id) (assoc "cue" (text (:cue-id target)) "param" (text (:param target))))))))
            {} (sort-by (comp text :id) (:routes spec)))))

(def ^:private signal-events
  "Sensor and sync events that carry a signal. Status events (armed,
  dropout, errors) are facts about a device, not signals to stand in for."
  #{:sensor/gesture :sensor/threshold :sync/clock :sync/observation})

(defn- subscriber-signal
  "The event signal a subscriber's match listens to, or nil when it needs no
  live input. A stem's onsets are the stem's emitter (stem/<id>), apart from
  its stem/<id>/onset port, so a route and a subscriber get their own
  decisions and bindings of their own kind."
  [{:keys [type category emitter-id]}]
  (let [type (some-> type keyword) emitter (text emitter-id)]
    (cond (and (= :audio/onset type) emitter (re-matches #"stem/[a-z][a-z0-9-]*" emitter)) emitter
          (contains? mix-events type) (text type)
          (and (nil? type) (= "audio" (text category))) "audio/*"
          (and (contains? signal-events type) (= "sensor" (namespace type)))
          (str "sensor/" (or emitter "any") "/" (name type))
          (contains? signal-events type) (text type)
          :else nil)))

(defn- subscriber-uses [model]
  (reduce (fn [acc {:keys [id match actions enabled?]}]
            (if-let [signal (when-not (false? enabled?) (subscriber-signal match))]
              (let [ops (mapv (comp keyword :op) actions)
                    structural? (boolean (some structural-ops ops))]
                (-> acc
                    (assoc-in [signal :kind] (if (str/starts-with? signal "sensor/") :sensor :event))
                    (update-in [signal :triggers?] #(or % structural?))
                    (update-in [signal :uses] (fnil conj [])
                               {"subscriber" (text id) "ops" (mapv text ops) "structural" structural?})))
              acc))
          {} (sort-by (comp text :id) (get-in model [:event-subscribers :subscribers]))))

(defn signals
  "Every live signal model depends on: {signal-id {:kind :port? :triggers?
  :uses}}, sorted by ID. Patch routes and subscribers on one signal merge."
  [model]
  (into (sorted-map)
        (merge-with (fn [a b] (-> (merge a b)
                                  (assoc :uses (into (vec (:uses a)) (:uses b)))
                                  (assoc :kind (or (:kind a) (:kind b)))))
                    (route-uses model) (subscriber-uses model))))

;; The ladder -----------------------------------------------------------------

(defn- substitutes
  "Same-meaning candidates present on the target, in table order."
  [signals id {:keys [kind port?] :as use} used]
  (let [[stem feature] (stem-port id)]
    (vec (distinct
           (concat
             (when stem
               (filter #(present? signals %)
                       (if port? (get stem-port-substitutes [stem feature]) [])))
             (when-let [[_ emitted] (and (not port?) (re-matches #"stem/([a-z][a-z0-9-]*)" id))]
               (filter #(event-present? signals %) (get stem-event-substitutes emitted)))
             ;; Another continuous control of the same kind that the source
             ;; show does not already use.
             (when (#{:midi :control} kind)
               (sort (for [[other k] signals :when (and (= kind k) (not (used other)))] other))))))))

(defn decision-id
  "d-signal-<id> with / as dots. An ID that already has dots, or any other
  character outside [A-Za-z0-9_-], gets a digest suffix so two signals never
  share a decision."
  [signal]
  (let [part (str/replace signal #"[^A-Za-z0-9._-]" ".")]
    (if (and (re-matches #"[A-Za-z0-9_/-]+" signal) (not (str/includes? signal ".")))
      (str "d-signal-" part)
      (str "d-signal-" part "-" (subs (replay/digest signal) 0 8)))))

(defn- decide
  [signals used id use]
  (let [direct? (if (:port? use) (present? signals id (:kind use)) (event-present? signals id))
        subs (when-not direct? (substitutes signals id use used))
        stand-ins (if (present? signals gate-signal) [(str "stand-in:gated:" gate-signal) "stand-in"] ["stand-in"])
        alternatives (into (mapv #(str "substitute:" %) subs) stand-ins)]
    (cond
      direct? {:step "rebind" :rule "XJ10" :resolution :resolved :reason "same-signal-on-target"
               :default (str "rebind:" id) :candidates [(str "rebind:" id)]}
      (:triggers? use) {:step "operator" :rule "XO3" :resolution :blocked :reason "signal-launches-or-ends-cues"
                        :default "hold" :candidates (into ["hold"] alternatives)}
      (seq subs) {:step "substitute" :rule "XJ10" :resolution :open :reason "same-meaning-signal-on-target"
                  :default (first alternatives) :candidates (conj alternatives "base")}
      :else {:step "stand-in" :rule "XJ10" :resolution :open :reason "no-signal-of-that-meaning"
             :default (first stand-ins) :candidates (conj alternatives "base")})))

(def ^:private classes {:resolved "deterministic" :open "judgement" :blocked "operator"})

(defn step-of
  "The ladder step a binding takes: rebind, substitute, stand-in, hold or
  base."
  [choice]
  (cond (str/starts-with? choice "rebind:") "rebind"
        (str/starts-with? choice "substitute:") "substitute"
        (str/starts-with? choice "stand-in") "stand-in"
        :else choice))

(defn stand-in
  "The report's stand_ins entry for a signal bound to choice, or nil."
  [signal decision-id choice]
  (when (str/starts-with? choice "stand-in")
    (cond-> {"signal" signal "decision" decision-id}
      (str/starts-with? choice "stand-in:gated:") (assoc "gate" (subs choice (count "stand-in:gated:"))))))

(defn rebind
  "record's signal plan and stand-ins with the signal of decision-id bound
  to choice, as `plan` would have bound it."
  [record decision-id choice]
  (let [entries (mapv #(cond-> % (= decision-id (get % "decision")) (assoc "binding" choice "step" (step-of choice)))
                      (get record "signals"))]
    (-> record
        (assoc "signals" entries)
        (assoc-in ["report" "stand_ins"]
                  (vec (keep #(stand-in (get % "signal") (get % "decision") (get % "binding")) entries))))))

(defn plan
  "The signal plan of translating source-model onto a target with inventory
  inv (see `inventory`): {:decisions [...] :signals [...] :stand-ins [...]},
  JSON-shaped. choices is {decision-id {:chosen :by}} as tolglow.rig.xrig
  passes them; a choice that is no longer a candidate falls back to the
  default."
  [source-model inv rules-id choices]
  (let [have (:signals inv)
        needed (signals source-model)
        used (set (keys needed))
        entries
        (for [[id use] needed
              :let [{:keys [step rule resolution reason default candidates]} (decide have used id use)
                    did (decision-id id)
                    choice (get choices did)
                    chosen (if (some #{(:chosen choice)} candidates) (:chosen choice) default)
                    by (if (= chosen (:chosen choice)) (or (some-> (:by choice) text) "human") "rule")
                    kind (text (:kind use))]]
          {:decision (cond-> {"id" did
                              "kind" "signal"
                              "subject" ["signal" id]
                              "rule" rule
                              "class" (classes resolution)
                              "resolution" (text resolution)
                              "reason" reason
                              ;; What the ladder read: the signal's own entry and
                              ;; event family, and the outcome it reached (its
                              ;; candidates name every other entry it used).
                              "inputs" (replay/digest [rules-id version id use (:asserted? inv)
                                                       (find have id) (when-not (:port? use) (reads have id))
                                                       step resolution candidates default])
                              "depends" []
                              "by" by
                              "default" default
                              "candidates" (mapv (fn [c] {"id" c}) candidates)
                              "chosen" chosen
                              "detail" (cond-> {"ladder" step "inventory" (if (:asserted? inv) "asserted" "derived")}
                                         kind (assoc "signal_kind" kind)
                                         (:triggers? use) (assoc "triggers_cues" true))})
           :signal (cond-> {"signal" id "decision" did "step" (step-of chosen) "binding" chosen
                            "uses" (:uses use)}
                     kind (assoc "kind" kind))
           :stand-in (stand-in id did chosen)})]
    {:decisions (mapv :decision entries)
     :signals (mapv :signal entries)
     :stand-ins (vec (keep :stand-in entries))}))

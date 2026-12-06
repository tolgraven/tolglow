(ns tolglow.operator-owned
  "Protect explicitly operator-only cues and masks such as held blackouts.
  Ordinary show-control cues keep their existing source and selection rules."
  (:require [afterglow.control.categories :as categories]
            [tolglow.registry :as registry]))

(def ^:private roles #{:show-control :code :code-cue})

(defn protected?
  "Whether edits and launches require an operator surface or show restore."
  [entry]
  (or (true? (:operator-only? entry)) (boolean (:blackout-mask? entry))))

(defn definition?
  "Whether an automatic subscriber's musical selection excludes the entry."
  [entry]
  (boolean (and (map? entry)
                (or (:show-control? entry) (:scene-owner entry) (:code-cue? entry) (protected? entry)
                    (roles (:role entry)) (roles (:kind entry)) (some roles (:tags entry))))))

(defn momentary-blackout?
  "A mask effect or its protected held cue. Staging cannot hold a pad open."
  [cue effect]
  (or (:blackout-mask? effect)
      (and (:operator-only? cue) (= :held (:launch-mode cue)))))

(defn momentary-blackout-cue?
  "Whether a cue's current or pinned effect requires a momentary pad."
  [model cue]
  (momentary-blackout? cue (registry/cue-effect (:registry model) cue)))

(defn auto-excluded?
  "Whether the cue or its effect is a show control or requires an operator."
  [model cue-id]
  (let [cue (get-in model [:registry :cues cue-id])
        effect (when cue (registry/cue-effect (:registry model) cue))]
    (or (:show-control? cue) (:show-control? effect) (protected? cue) (protected? effect))))

(def human-adapters
  "Source adapters of operator surfaces. Device sessions use their profile ID
  (afterglow.control.devices): the X-Touch Extender is :x-touch-xt, a Seaboard
  :seaboard-m and an MPE controller :mpe. :surface is a linked control surface.
  Sensors are not here: a phone or watch reading is not an operator decision.
  A custom device profile's ID is not listed, so it is refused on
  operator-owned cues until it is added here."
  #{:web :studio :push-2 :push-3 :x-touch :x-touch-xt :xtouch :seaboard-m :mpe :midi :osc :repl :surface})

(def system-owner-adapters
  "Owners that run their own operator-owned cues on the operator's behalf:
  lighting scenes, rig calibration, show restore, photometry sessions and the
  showcase builder and player, for the showcase's own volume cue."
  #{:lighting-scene :rig-calibration :restore :photometry :showcase})

(def automated-adapters
  "Sources that act without a person pressing anything. They are listed so
  every adapter in the source tree is classified; the rule itself admits only
  human and system-owner sources. :live-midi is the Ableton bridge: Live
  arrangement playback is automated, while a performer's own Live input
  (origin :live-input) counts as a human surface."
  #{:agent :auto :autopilot :event-subscriber :reactive :scheduler :timeline :live-clip :live-run-clip :live-capture-clip
    :live-device :live-midi :audio-return :spatial :spatial-cue :composition :knob :knob-candidate :scene-draft :sensor})

(defn- adapter [source]
  (let [a (when (map? source) (:adapter source))]
    (if (string? a) (keyword a) a)))

(defn classification
  "One of :human, :system-owner or :automated for a source adapter, or nil
  when the adapter is unknown (which the rule refuses)."
  [a]
  (let [a (if (string? a) (keyword a) a)]
    (cond (human-adapters a) :human
          (system-owner-adapters a) :system-owner
          (automated-adapters a) :automated)))

(defn source-class
  "How the rule reads a command source: :missing when there is none at all
  (an in-process caller), the adapter's classification, :human for a
  performer's own Live input, or :unknown for a source map that names no
  known adapter, such as a bridge that forgot to say what it is."
  [source]
  (let [a (adapter source)]
    (cond
      (or (nil? source) (and (map? source) (empty? source))) :missing
      (and (= :live-midi a) (= :live-input (:origin source))) :human
      :else (or (classification a) :unknown))))

(defn- acting-for
  "The source a command is judged by: its requester when it acts for one."
  [source]
  (if (map? (:requested-by source)) (recur (:requested-by source)) source))

(defn- refuse [message]
  {:status :rejected :code :operator-owned :message message})

(defn- push-blackout-refusal
  "Check the resolved cue at admission, including when a grid launch fires."
  [model {:keys [op source cue-id launch gesture-id command-id cue-timing]}]
  (when (and (= :cue/launch op) (#{:push-2 :push-3} (adapter source)))
    (when-let [cue (get-in model [:registry :cues cue-id])]
      (when (and (momentary-blackout-cue? model cue)
                 (not (and (= :held (:mode launch)) (some? (:session-id source))
                           (string? gesture-id) (<= 1 (count gesture-id) 128)
                           (or (nil? cue-timing) (= command-id gesture-id)))))
        {:status :rejected :code :held-cue
         :message "Press the Push pad again to hold this momentary blackout"}))))

(defn- touched
  "The cue, effect and instance definitions a command would act on."
  [model {:keys [op cue-id effect-id instance-id cue kind definition selector]}]
  (let [cues (get-in model [:registry :cues]) effects (get-in model [:registry :effects])
        cue-and-effect (fn [c] (when c [c (registry/cue-effect (:registry model) c)]))
        instance-entries (fn [i] (when i [(:definition i) (get cues (:cue-id i))]))]
    (remove nil?
            (concat (when cue-id (cue-and-effect (get cues cue-id)))
                    (when (and (= :effect/launch op) effect-id) [(get effects effect-id)])
                    (when (and (= :cue/put op) (map? cue))
                      (concat (cue-and-effect cue) (cue-and-effect (get cues (:id cue)))))
                    (when (and (= :registry/publish op) (= :cues kind) (map? definition))
                      (concat (cue-and-effect definition) (cue-and-effect (get cues (:id definition)))))
                    (when (and (= :registry/publish op) (= :effects kind) (map? definition))
                      (list* definition (get effects (:id definition))
                             (filter #(= (:id definition) (:effect-id %)) (vals cues))))
                    (when instance-id (instance-entries (get-in model [:instances instance-id])))
                    (when (= :group/apply op)
                      (mapcat instance-entries (try (categories/select-instances model selector) (catch Exception _ []))))))))

(defn refusal
  "Refuse launches, publications, cue edits and instance changes that touch
  a protected cue or effect. A human surface or show restore can act. Macro
  commands inherit the initiating source through :requested-by. A Push
  blackout also needs the pad's held-launch gesture at execution."
  [model {:keys [source] :as command}]
  (or (when (some protected? (touched model command))
        (let [judged (acting-for source)
              class (source-class judged)]
          (when-not (or (= :human class) (= :restore (adapter judged)))
            (refuse (case class
                      :missing "Name an operator surface to act on this cue"
                      :unknown "The command's source names no known operator surface"
                      "This cue stays with the operator")))))
      (push-blackout-refusal model command)))

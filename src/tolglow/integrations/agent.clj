(ns tolglow.integrations.agent
  "Bounded streaming tool loop. Provider text/tool proposals become validated
  tool data; a supplied dispatcher owns the shared show-control operations.
  Calling run! is an explicit I/O boundary, never a fixture rendering step."
  (:refer-clojure :exclude [run!])
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [tolglow.integrations.providers :as providers])
  (:import [java.util UUID]))

(def ^:private id-schema {:type "string" :minLength 1 :maxLength 256})

(def ^:private page-offset {:type "integer" :minimum 0 :maximum 2147483647})

(def ^:private level-schema {:type "number" :minimum 0 :maximum 1})

(def ^:private musical-duration
  {:type "object" :description "One positive musical duration, for example {beats:0.5}."
   :properties (zipmap [:beats :bars :phrases] (repeat {:type "number" :minimum 0}))
   :additionalProperties false})

(def knob-tool
  "The `knob` tool (#667): propose, audition and reroll a generated knob mapping
  over every destination type, keep it, and edit kept knobs with the same
  :knob/* and :knob-candidate/* commands as the REPL and Studio. The show
  dispatcher translates it with `tolglow.knob-candidates/knob-tool-command`."
  {:name "knob"
   :description (str "Linked knobs: one 0–1 knob driving several typed destinations. "
                     "propose drafts a mapping across the running cues (optional seed, character energy|colour|motion, cue-ids, "
                     "size [min max] links 2–8, types to restrict destination types, include-knob-driven?, or from-knob to repeat a kept knob's recipe). "
                     "Destinations may be numbers, integers, colours, vectors, choices (enums, stepped through declared values) "
                     "and switches (booleans, switching at a knob threshold); stepped links smooth the knob with an envelope, so brief spikes do not change the step. "
                     "reroll tries the next seed with a different mapping. audition sweeps the draft in the Room at value 0–1 (live output unchanged). "
                     "keep turns the draft into a knob (optional knob-id, name, value); discard drops it. "
                     "link adds or replaces one link {id, destination {kind param|lfo|variable, cue-id, param, field|input}, range [from to], "
                     "direction up|down, curve, input [low high], quantize integer|{ratios preferred|free}|{step n}, "
                     "envelope {attack {beats n}, release {beats n}} (beats to cross the whole knob range)}: "
                     "on the draft, or on the kept knob named by knob-id. unlink drops a link by link-id the same way. "
                     "create, rename, set (value) and nudge (delta) act on the kept knob knob-id; set and nudge change live output. "
                     "remove, and unlink on a kept knob, work only on knobs this conversation created. "
                     "Read knobs and the draft, with resolved values and explanations, under knobs and knob-candidates in inspect_show.")
   :parameters {:type "object"
                :properties {:op {:type "string" :enum ["propose" "reroll" "audition" "keep" "discard" "link" "unlink"
                                                        "create" "rename" "remove" "set" "nudge"]}
                             :seed {:type "integer"} :character {:type "string" :enum ["energy" "colour" "motion"]}
                             :cue-ids {:type "array" :items id-schema :maxItems 64}
                             :size {:type "array" :items {:type "integer" :minimum 2 :maximum 8} :minItems 2 :maxItems 2}
                             :types {:type "array" :minItems 1 :maxItems 6
                                     :items {:type "string" :enum ["number" "integer" "colour" "vector" "choice" "switch"]}}
                             :include-knob-driven? {:type "boolean"}
                             :from-knob id-schema :knob-id id-schema
                             :name {:type "string" :minLength 1 :maxLength 128}
                             :value level-schema :delta {:type "number" :minimum -1 :maximum 1}
                             :link {:type "object"} :link-id id-schema}
                :required ["op"] :additionalProperties false}})

(def ^:private position-schema
  {:type "object" :description "Zero-based transport position, for example {bar:16}."
   :properties (zipmap [:beat :bar :phrase] (repeat {:type "number" :minimum 0}))
   :additionalProperties false})

(def suggestion-argument
  "What an agent's change was based on, so the show refuses it once that has
  passed (#670): the auto session it read (inspect_show auto.session, or
  \"off\") and its beat window."
  {:type "object"
   :description (str "Optional. What this change was based on; the show refuses it as stale (code stale-suggestion) once that has passed. "
                     "basis.auto-session is the auto.session you read in inspect_show (\"off\" when auto was off); it ignores auto's own decisions, "
                     "but another start, stop or plan edit since makes the change stale, also when a change you scheduled falls due. "
                     "Each receipt returns the basis after it, so quote that in your next call of the round. "
                     "A configure_auto you schedule with at starts a new session when it applies, which no receipt can name yet: "
                     "for events after that line, leave out basis or read auto.session again after the line. "
                     "from and until are the zero-based start and end of the window the change is meant for, for example the section: "
                     "a reply arriving at or after until, or before from (the song moved back), is refused, and so is any scheduled event or at outside the window.")
   :properties {:basis {:type "object"
                        :properties {:auto-session {:type "string" :minLength 1 :maxLength 256}}
                        :additionalProperties false}
                :from position-schema
                :until position-schema}
   :additionalProperties false})

(def look-preview-tool
  {:name "preview_look"
   :description "Measure a proposed cue launch against the committed packet. Supply optional cue parameter overrides and up to 16 increasing tick offsets from the committed clock. Returns the final measurement and changed look paths."
   :parameters {:type "object"
                :properties {:cue-id id-schema :params {:type "object"}
                             :offsets {:type "array" :maxItems 16
                                       :items (-> musical-duration
                                                  (assoc :description "One positive tick offset in beats, bars, phrases or ms.")
                                                  (assoc-in [:properties :ms] {:type "number" :minimum 0}))}}
                :required ["cue-id"] :additionalProperties false}})

(def default-tools
  "Provider-neutral tool declarations for the studio's semantic dispatcher.
  Definitions/auto policy still undergo domain validation in that dispatcher."
  [{:name "inspect_show" :description "Read rig, registry, pages, active instances and auto policy."
    :parameters {:type "object" :properties {} :additionalProperties false}}
   look-preview-tool
   {:name "publish_effect" :description "Validate and publish a declarative effect definition with stable id and increasing version."
    :parameters {:type "object" :properties {:definition {:type "object"}} :required ["definition"] :additionalProperties false}}
   {:name "put_cue" :description "Create or update a cue referencing a registered effect."
    :parameters {:type "object" :properties {:cue {:type "object"}} :required ["cue"] :additionalProperties false}}
   {:name "launch_cue" :description "Launch a cue persistently, held, once, or for a duration."
    :parameters {:type "object" :properties {:cue-id {:type "string"}
                                             :launch {:type "object"}}
                 :required ["cue-id"] :additionalProperties false}}
   {:name "stop_instance" :description "Release or force-stop an exact active instance, not a cue definition."
    :parameters {:type "object" :properties {:instance-id {:type "string"} :force? {:type "boolean"}}
                 :required ["instance-id"] :additionalProperties false}}
   {:name "set_parameter" :description "Set a bounded parameter on an exact active instance."
    :parameters {:type "object" :properties {:instance-id {:type "string"} :param {:type "string"} :value {}}
                 :required ["instance-id" "param" "value"] :additionalProperties false}}
   {:name "knob_candidate"
    :description (str "Generate, reroll, audition, edit, keep or discard one draft linked-knob mapping across the running cues. "
                      "generate takes an optional integer seed, character (energy, colour or motion), cue-ids to restrict the selection, "
                      "size as two link-count bounds from 2 to 8 in either order, include-knob-driven? true to also offer destinations existing knobs drive "
                      "(left out by default), or from-knob to repeat a kept knob's saved recipe. reroll tries the next seed with a different mapping. "
                      "audition stages the candidate in the Room at knob value 0–1; the live show is unchanged. "
                      "link replaces one candidate link by id and unlink drops one. keep creates an ordinary knob (optional knob-id, name, value); "
                      "discard drops the draft. Read the candidate, its explanation, or why too few parameters were eligible under knob-candidates in inspect_show.")
    :parameters {:type "object"
                 :properties {:op {:type "string" :enum ["generate" "reroll" "audition" "link" "unlink" "keep" "discard"]}
                              :seed {:type "integer"} :character {:type "string" :enum ["energy" "colour" "motion"]}
                              :cue-ids {:type "array" :items id-schema :maxItems 64}
                              :size {:type "array" :items {:type "integer" :minimum 2 :maximum 8} :minItems 2 :maxItems 2}
                              :include-knob-driven? {:type "boolean"}
                              :from-knob id-schema :value level-schema :knob-id id-schema
                              :name {:type "string" :minLength 1 :maxLength 128}
                              :link {:type "object"} :link-id id-schema}
                 :required ["op"] :additionalProperties false}}
   knob-tool
   {:name "inspect_lighting" :description "Discover patched and controlled lighting groups, eligible emitters, actual and target light levels, and current audio energy and fog measurements. Inspect before changing a group and again to check the measured outcome. Each list is paged independently. Optional group-id filters its members."
    :parameters {:type "object" :properties {:group-id id-schema :offset page-offset :fixture-offset page-offset
                                             :limit {:type "integer" :minimum 1 :maximum 64}}
                 :additionalProperties false}}
   {:name "set_lighting_scene"
    :description "Create, vary or release a group's owned look. Supply fixture-ids to create a custom group. Optional target-var binds a normalized show variable by path, e.g. [audio/energy], [fog/level] or [fog/observed-level]."
    :parameters {:type "object" :properties {:op {:type "string" :enum ["apply" "vary" "release"]}
                 :group-id id-schema :target {:type "number" :minimum 0 :maximum 1}
                 :brightness-reference {:type "string" :enum ["global" "local"]}
                 :fixture-ids {:type "array" :items id-schema :minItems 1}
                 :effect-ids {:type "array" :items id-schema}
                 :target-var {:type "array" :items id-schema :minItems 1 :maxItems 16}
                 :params {:type "object"} :allow-generated? {:type "boolean"}}
                 :required ["op" "group-id"] :additionalProperties false}}
   {:name "set_lighting_budget"
    :description "Limit combined emission across active cues. Omit group-id for the rig. limit is the fraction of full weighted output; max-active limits concurrent sources above standby. Proportional shares the available output and priority preserves preferred fixtures first."
    :parameters {:type "object"
                 :properties {:group-id id-schema :enabled? {:type "boolean"}
                              :limit {:type "number" :minimum 0 :maximum 1}
                              :max-active {:type "integer" :minimum 0}
                              :standby-level {:type "number" :minimum 0 :maximum 1}
                              :standby-mode {:type "string" :enum ["shed" "all"]}
                              :strategy {:type "string" :enum ["proportional" "priority"]}
                              :fixture-order {:type "array" :items id-schema}}
                 :additionalProperties false}}
   {:name "configure_energy_autopilot"
    :description "Steer average fixture brightness and visual activity. Edit only the controls you supply. enabled? switches the manual latch. A running mapped enable cue can also keep the conductor active. Use group-id for a patched group, page-id for the emitters on a cue page, or scope=global for the rig. interval sets decision timing, window sets averaging time, and duration sets one-shot cue length. audio-targets follows current audio energy for the named axes. To restore a fixed level, supply that axis in targets."
    :parameters {:type "object"
                 :properties {:enabled? {:type "boolean"} :group-id id-schema :page-id id-schema
                              :scope {:type "string" :enum ["global"]}
                              :targets {:type "object" :properties {:brightness level-schema :activity level-schema}
                                        :additionalProperties false}
                              :audio-targets {:type "array" :items {:type "string" :enum ["brightness" "activity"]}
                                              :minItems 1 :maxItems 2}
                              :interval musical-duration :window musical-duration :duration musical-duration
                              :strategy {:type "string" :enum ["gradual" "instant"]}
                              :preference {:type "string" :enum ["parameters" "cues" "generate" "author"]
                                           :description "generate builds a local one-shot. Choose author only when the performer requests ongoing provider-authored effects."}
                              :rotate? {:type "boolean"}}
                 :additionalProperties false}}
   {:name "configure_energy_scene"
    :description "Save or remove a persistent audio-energy crossing for a group. On rising above 'above', vary its look to target; another rise requires energy to fall back to 'below'. For save supply all three normalized numbers. Saving the binding does not start audio capture."
    :parameters {:type "object" :properties {:op {:type "string" :enum ["save" "remove"]} :group-id id-schema
                                             :below {:type "number" :minimum 0 :maximum 1}
                                             :above {:type "number" :minimum 0 :maximum 1}
                                             :target {:type "number" :minimum 0 :maximum 1}}
                 :required ["op" "group-id"] :additionalProperties false}}
   {:name "configure_auto"
    :description (str "Configure automatic show selection policy using validated cue ids, timing and constraints. "
                      "Without at it applies now. With at it waits on the beat clock and applies on that line, before auto decides there, "
                      "so a mood change lands on the downbeat: at {bar|beat|phrase} (zero-based transport position; one that passed less than a bar ago applies now, marked late; a bar or more is rejected), "
                      "or \"next-bar\", \"next-phrase\" or \"next-section\" (the end of the auto section now playing). "
                      "A pending change is listed by inspect_schedule and withdrawn with cancel_scheduled (in any later turn of this conversation).")
    :parameters {:type "object"
                 :properties {:configuration {:type "object"}
                              :at {:description "Zero-based position object {bar, beat, phrase} or one of next-bar, next-phrase, next-section."}
                              :suggestion suggestion-argument}
                 :required ["configuration"] :additionalProperties false}}
   {:name "schedule_events"
    :description (str "Post up to 64 show events ahead of time on the beat clock. One invalid event rejects the whole batch. "
                      "The shared per-beat agent budget can drop cue or effect launches. The event-ids field lists the scheduled events. "
                      "The refusals field lists drops with event-id, due-beat and reason over-budget. Leave those launches out of the plan for that beat. "
                      "Each event is an action {op, ...} with optional id, label, group (an ID shared by events that mean one thing) and intent (up to four lowercase tags such as build or section:c) "
                      "and one timing key: at {bar|beat|phrase} (zero-based transport position), "
                      "in {beats|bars|phrases} from now, or grid {bars:1} for the next boundary. "
                      "Ops: cue/launch {cue-id, launch}, effect/launch {effect-id, launch}, instance/end {instance-id}, "
                      "param/set {instance-id|cue-id, param, value}, param/ramp {instance-id|cue-id, param, to, over {beats:8}, curve} "
                      "(target opacity|variable instead of param; a cue-id addresses every running instance of that cue), variable/set {variable, value}, macro/run {macro-id}. "
                      "Master and blackout stay with the human operator and cannot be scheduled. A position already passed is rejected. "
                      "Curves: linear, ease-in, ease-out, ease-in-out, sine, smoothstep, step. A ramp starts from the current value; the show animates it.")
    :parameters {:type "object" :properties {:events {:type "array" :minItems 1 :maxItems 64 :items {:type "object"}}
                                             :suggestion suggestion-argument}
                 :required ["events"] :additionalProperties false}}
   {:name "cancel_scheduled"
    :description "Cancel pending scheduled events and running ramps by event-ids, label, group, intent (one tag), destination {target, instance-id, param}, or mine?=true for everything this run posted; every criterion given must match. A cancelled ramp holds its current value."
    :parameters {:type "object" :properties {:event-ids {:type "array" :items id-schema} :label {:type "string"}
                                             :group {:type "string" :minLength 1 :maxLength 256}
                                             :intent {:type "string" :minLength 1 :maxLength 48}
                                             :destination {:type "object"} :mine? {:type "boolean"}}
                 :additionalProperties false}}
   {:name "decide"
    :description (str "Apply one decision (tolglow-agent-act/1) all or nothing: author, then configure, cancel, move and post, on one show state. "
                      "One refused part refuses the whole decision with its path and code, and nothing applies. "
                      "author [{kind effect, definition} | {kind cue, cue}] publishes data definitions as publish_effect and put_cue do, before the rest; audition true on an effect or cue part returns under audition the look it adds (as preview_look, at four positions across its first bar, an effect heard through a cue that launches it), measured after the decision applied. "
                      "configure [{kind auto|autopilot|budget|lighting-scene|energy-scene, configuration, at|at_line}] takes what that kind's tool takes; only auto waits for a line. "
                      "cancel [{ids | group | intent | label | destination | mine}] reaches only this conversation's pending events. "
                      "move [{id, at|in|grid}]. post [{group, intent, events}] posts schedule_events events. "
                      "Give launches and ramps at, in or grid so they land on the music; now applies on the next cycle. Milliseconds are refused. "
                      "inspect [{what fixtures|effect|cue|instance|schedule|lighting, id, offset, limit}] returns those views under inspect, read after the rest applied; a decision may only inspect. "
                      "A post group's id and intent tags go on its events, and cancel takes group and intent. "
                      "A group's until {bar|beat|phrase} cancels its members still pending there (reason expired); on_failure cancel-rest cancels its pending members once one is rejected, missed or cancelled (reason group-failed). "
                      "A group's guard [{var, op lt|lte|gt|gte|eq|ne, value} | {no_event audio/section-change|audio/breakdown-start|audio/breakdown-end, since post} | {human_idle {dest var/<name>|<instance>/<param>|<instance>/opacity, for {bars n} <= 16 bars}} | {budget {max_lit n}}] (show variables such as audio/energy; no such event since the post; no performer write on dest for that long; at most n heads lit: those lit now plus every head the group's launches on that beat light, checked when due) is checked on the frame each member would fire (check continuous: every frame from the post); a failing member is cancelled (reason guard, with the predicate and observed value). "
                      "A group's rank (-8..8) and optional ride on its events for arbitration; decide itself applies every group. "
                      "Other guard kinds (section, for_bars, no_event types other than audio/section-change and audio/breakdown-start|end), cancel by position, and look-views are refused by name for now. "
                      "id names the decision: sending the same id again returns the first receipt and applies nothing twice; "
                      "the same id with different parts is refused. basis {obs} refuses the decision if that observation no longer holds.")
    :parameters {:type "object"
                 :properties {:schema {:type "string" :enum ["tolglow-agent-act/1"]}
                              :id {:type "string" :minLength 1 :maxLength 64}
                              :basis {:type "object"}
                              :note {:type "string" :maxLength 280}
                              :atomic {:type "boolean"}
                              :author {:type "array" :maxItems 4 :items {:type "object"}}
                              :configure {:type "array" :maxItems 8 :items {:type "object"}}
                              :cancel {:type "array" :maxItems 16 :items {:type "object"}}
                              :move {:type "array" :maxItems 64 :items {:type "object"}}
                              :post {:type "array" :maxItems 8 :items {:type "object"}}
                              :inspect {:type "array" :maxItems 4 :items {:type "object"}}}
                 :additionalProperties false}}
   {:name "run_action"
    :description (str "Run a Studio action from the shared action registry (#1326) by id, with its args. "
                      "Agents may run show/play and show/pause; human master, blackout and holds stay with the operator, "
                      "and other ids are refused with the reason.")
    :parameters {:type "object"
                 :properties {:id {:type "string" :description "Action id, e.g. show/pause."}
                              :args {:type "object" :description "The action's arguments, if it takes any."}}
                 :required ["id"] :additionalProperties false}}
   {:name "inspect_connections"
    :description (str "Read connection state: the sync session with each adapter's saved configuration (MIDI, Pro DJ Link, Ableton Link, Live bridge), "
                      "the show clock and its source, MIDI ports, audio capture status and inputs, and how output frames are delivered. "
                      "A list the host could not read comes back as {error}.")
    :parameters {:type "object" :properties {} :additionalProperties false}}
   {:name "configure_connections"
    :description (str "Set up connections, as Studio's Connections view does. target sync: op configure {config} saves adapter pairings without opening a device: "
                      "send only the sections and fields you change (midi, beat-link, link, live, clock, selected-source), laid over the saved config from inspect_connections sync.config. "
                      "Live mappings, parameters, mode and pairing and midi control? stay as the operator saved them and are listed under ignored if sent. "
                      "connect opens every enabled adapter, disconnect closes them, source {source-id} selects the show clock (manual, midi-clock, beat-link, ableton-link, ableton-live). "
                      "target audio: op start {config} starts capture and stop ends it; config takes sample-rate, channels, block-frames, buffer-blocks and one input from audio-inputs: "
                      "default? true, or device-id, or mixer-index with mixer-name set to that input's name. After capture has run, audio.config holds the last one. "
                      "target output: op configure {config {presentation {mode, fade-ms, latency-ms}}} sets how late frames are delivered: "
                      "mode direct, hold-fade or buffered-interpolation, fade-ms 1 to 10000, latency-ms up to two frame periods. "
                      "A refused setting comes back rejected with the service's reason. A preview-only show refuses to open devices. "
                      "Arming output, fog, lighting capacity and paused lighting stay with the operator.")
    :parameters {:type "object"
                 :properties {:target {:type "string" :enum ["sync" "audio" "output"]}
                              :op {:type "string" :enum ["configure" "connect" "disconnect" "source" "start" "stop"]}
                              :config {:type "object"}
                              :source-id {:type "string"}}
                 :required ["target" "op"] :additionalProperties false}}
   {:name "inspect_schedule"
    :description "Compact read-back of the beat clock: current beat/bar, upcoming events [due-beat id op label], active ramps [id destination progress value to end-beat], recent outcomes [id status reason] and performer holds [destination until-beat or touched] you cannot write."
    :parameters {:type "object" :properties {} :additionalProperties false}}])

(defn- field [m k] (if (contains? m k) (get m k) (get m (name k))))

(defn- key-name [k] (if (keyword? k) (name k) (str k)))

(defn- portable? [x]
  (cond (or (nil? x) (string? x) (keyword? x) (boolean? x)) true
        (number? x) (Double/isFinite (double x))
        (vector? x) (every? portable? x)
        (map? x) (every? (fn [[k v]] (and (or (string? k) (keyword? k)) (portable? v))) x)
        :else false))

(def schema-keywords
  "The JSON Schema keywords validate-arguments understands. A schema node
  with any other keyword fails closed. The agent wire checker (#863) reads
  this set, so the wire schemas cannot drift outside it."
  #{"type" "description" "title" "properties" "required" "additionalProperties"
    "items" "enum" "minimum" "maximum" "minLength" "maxLength" "minItems" "maxItems"})

(defn validate-arguments
  "Validate the supported JSON Schema subset: type, properties, required,
  additionalProperties=false, items, enum, minimum/maximum, string and array
  lengths. Return path/message errors. Domain/compiler validation remains the
  dispatcher's job. Unsupported schema constructs fail closed."
  ([schema value] (validate-arguments schema value []))
  ([schema value path]
   (let [type (field schema :type)
         unsupported (remove schema-keywords (map key-name (keys schema)))
         type-valid? (case type
                       nil true "object" (map? value) "array" (vector? value) "string" (string? value)
                       "number" (and (number? value) (Double/isFinite (double value)))
                       "integer" (integer? value) "boolean" (instance? Boolean value) "null" (nil? value) false)
         error (fn [message] {:path path :message message})]
     (vec
      (concat
       (when-not (portable? value) [(error "Tool arguments must be finite JSON data")])
       (when (seq unsupported) [(error (str "Unsupported tool schema keys: " (str/join ", " unsupported)))])
       (when (and (some? (field schema :additionalProperties))
                  (not (instance? Boolean (field schema :additionalProperties))))
         [(error "Only boolean additionalProperties is supported")])
       (when-not type-valid? [(error (str "Expected JSON type " type))])
       (when-let [choices (field schema :enum)]
         (when-not (some #(= value %) choices)
           [(error (str "Value is outside enum; expected one of "
                        (str/join ", " (map pr-str (take 16 choices))) (when (> (count choices) 16) ", …")))]))
       (when (and type-valid? (map? value))
         (let [properties (or (field schema :properties) {})
               by-name (into {} (map (fn [[k v]] [(key-name k) v])) properties)
               value-keys (set (map key-name (keys value)))]
           (concat
            (for [required (field schema :required) :when (not (value-keys (key-name required)))]
              {:path (conj path required) :message "Required tool argument is missing"})
            (mapcat (fn [[k v]]
                      (if-let [property (get by-name (key-name k))]
                        (validate-arguments property v (conj path k))
                        (when (false? (field schema :additionalProperties))
                          [{:path (conj path k) :message "Unknown tool argument"}]))) value))))
       (when (and type-valid? (vector? value))
         (concat
          (when-let [items (field schema :items)]
            (mapcat (fn [[i v]] (validate-arguments items v (conj path i))) (map-indexed vector value)))
          (when (and (field schema :minItems) (< (count value) (field schema :minItems))) [(error "Too few items")])
          (when (and (field schema :maxItems) (> (count value) (field schema :maxItems))) [(error "Too many items")])) )
       (when (and type-valid? (string? value))
         (concat (when (and (field schema :minLength) (< (count value) (field schema :minLength))) [(error "String is too short")])
                 (when (and (field schema :maxLength) (> (count value) (field schema :maxLength))) [(error "String is too long")])))
       (when (and type-valid? (number? value))
         (concat (when (and (field schema :minimum) (< value (field schema :minimum))) [(error "Number is below minimum")])
                 (when (and (field schema :maximum) (> value (field schema :maximum))) [(error "Number is above maximum")]))))))))

(defn- require-running! [cancelled?]
  (when @cancelled? (throw (ex-info "Agent run cancelled" {:agent/error :cancelled}))))

(defn- emit-event! [emit! cancelled? event]
  (try (emit! event)
       (catch Exception exception
         (reset! cancelled? true)
         (throw (ex-info "Agent event consumer disconnected" {:agent/error :cancelled} exception)))))

(def max-logged-reply-chars
  "An upper bound on the raw reply's UTF-16 units before the log measures
  its UTF-8 bytes. Overflow discards the capture and keeps the live reply."
  4194304)

(defn reply-channels
  "Strings from the raw reply, joined in stream order by field path and the
  provider's stream indices. Choices, tool calls and content blocks have
  independent channels even when their fragments arrive interleaved. Paths
  for non-string scalars remain available for name-based redaction. The
  map's ::field-names metadata holds every original decoded JSON key."
  [raw]
  (let [frames (str/split (str/replace (str raw) "\r\n" "\n") #"\n\n")
        field-names (volatile! #{})
        append (fn [acc path ^String s]
                 (if-let [^StringBuilder channel (get acc path)]
                   (do (.append channel s) acc)
                   (assoc acc path (StringBuilder. s))))
        add (fn add [acc path x]
              (cond (string? x) (append acc path x)
                    (map? x) (let [index (get x "index")
                                   indexed-path (cond-> path (integer? index) (conj [:index index]))]
                               (reduce-kv (fn [a k v]
                                            (vswap! field-names conj k)
                                            (add a (conj indexed-path (if (and (empty? path) (= k "content_block")) "delta" k)) v))
                                          acc x))
                    (vector? x) (reduce-kv (fn [a i v]
                                             (add a (cond-> path
                                                      (not (and (map? v) (integer? (get v "index")))) (conj [:index i])) v))
                                           acc x)
                    :else (if (contains? acc path) acc (assoc acc path nil))))
        channels (reduce (fn [acc frame]
                           (let [data (->> (str/split-lines frame) (filter #(str/starts-with? % "data:"))
                                           (map #(str/triml (subs % 5))) (str/join "\n"))]
                             (if (or (str/blank? data) (= "[DONE]" data))
                               acc
                               (try (add acc [] (json/read-str data))
                                    (catch Exception _ (append acc ["unparsed"] data))))))
                         {} frames)]
    (with-meta (update-vals channels str) {::field-names @field-names})))

(defn decode-reply
  "Decode one provider's complete raw streamed reply exactly as a live round
  does: {:text :tools :errors}. Decision replay (#856) feeds a logged reply
  here in place of the model."
  [provider raw]
  (let [{:keys [state events]} (providers/parse-sse provider raw)]
    {:text (apply str (keep #(when (= :text/delta (:type %)) (:text %)) events))
     :errors (vec (keep #(when (= :error (:type %)) (:error %)) events))
     :tools (providers/completed-tools state)}))

(defn call-problems
  "Validation problems for one completed provider tool call against the
  session's declarations (tool name to declaration), before any dispatch."
  [definitions {:keys [id name input error]}]
  (let [declaration (get definitions name)]
    (cond error [{:path [] :message "Provider tool arguments are invalid JSON"}]
          (not (and (string? id) (not (str/blank? id)))) [{:path [:id] :message "Tool call needs an ID"}]
          (nil? declaration) [{:path [:name] :message "Tool is not declared for this session"}]
          :else (validate-arguments (:parameters declaration) input))))

(defn- provider-round! [config credential messages tools transport emit! cancelled? options round]
  (let [req (providers/request (assoc config :stream? true :tools tools) messages credential)
        stream (atom (providers/new-stream (:provider config)))
        text (StringBuilder.)
        raw (StringBuilder.)
        raw-overflow? (volatile! false)
        errors (atom [])
        consume! (fn [events]
                   (doseq [event events]
                     (when (= :text/delta (:type event)) (.append text ^String (:text event)))
                     (when (= :error (:type event)) (swap! errors conj (:error event)))
                     (emit-event! emit! cancelled? (assoc event :round round))))
        response (transport req
                            (fn [chunk]
                              (require-running! cancelled?)
                              (when (and (:on-decision options) (not @raw-overflow?))
                                (if (<= (+ (.length raw) (count chunk)) max-logged-reply-chars)
                                  (.append raw ^String chunk)
                                  (do (.setLength raw 0) (vreset! raw-overflow? true))))
                              (let [parsed (providers/stream-feed @stream chunk)]
                                (reset! stream (:state parsed))
                                (consume! (remove #(= :done (:type %)) (:events parsed)))))
                            (assoc (select-keys options [:timeout-ms :connect-timeout-ms :max-response-chars])
                                   :cancelled? cancelled?))]
    (when-not (and (integer? (:status response)) (<= 200 (:status response) 299))
      (throw (ex-info "Provider returned an unsuccessful HTTP status"
                      {:agent/error :provider-http :status (:status response)})))
    (let [finished (providers/finish-stream @stream)]
      (reset! stream (:state finished))
      (consume! (:events finished)))
    (when (seq @errors) (throw (ex-info "Provider stream failed" {:agent/error :provider-stream :errors @errors})))
    {:text (str text) :raw (when (and (:on-decision options) (not @raw-overflow?)) (str raw))
     ;; Accumulated argument JSON per call, whole even when streamed in fragments.
     :argument-texts (mapv #(str (:arguments %)) (vals (:tools @stream)))
     :tools (providers/completed-tools @stream)}))

(defn- execute-tool! [call definitions executed dispatch! emit! cancelled? metadata]
  (require-running! cancelled?)
  (let [{:keys [id name input]} call
        problems (call-problems definitions call)
        command-id (str (:run-id metadata) "/" id)
        previous (get executed id)
        same-call? (and previous (= name (:name previous)) (= input (:input previous)))
        result (cond
                 (seq problems) {:ok? false :error :invalid-tool-call :errors problems}
                 same-call? (:result previous)
                 previous {:ok? false :error :tool-id-conflict}
                 :else
                 (do
                   (emit-event! emit! cancelled? {:type :tool/start :id id :name name :arguments input})
                   (try
                     (dispatch! name input (assoc metadata :tool-call-id id :command-id command-id))
                     (catch Exception exception
                       {:ok? false :error :tool-failed :message (.getMessage exception)}))))]
    (require-running! cancelled?)
    (when-not (portable? result)
      (throw (ex-info "Tool dispatcher must return portable JSON result data" {:agent/error :invalid-tool-result :tool name})))
    (emit-event! emit! cancelled? {:type :tool/result :id id :name name :result result :replayed? (boolean same-call?)})
    {:executed (if (or previous (seq problems)) executed (assoc executed id {:name name :input input :result result}))
     :message {:role :tool :tool-call-id (or id (str "invalid-" (:round metadata))) :name name :content result}
     :record {:id id :name name :arguments input :command-id command-id :problems problems
              :result result :dispatched? (and (nil? previous) (empty? problems)) :replayed? (boolean same-call?)}}))

(defn- reply-contains-credential? [^String credential response]
  (let [decoded (filter #(or (string? %) (keyword? %)) (tree-seq coll? seq (:tools response)))
        channels (reply-channels (:raw response))]
    (some #(str/includes? (str %) credential)
          (concat [(:text response) (:raw response)] (:argument-texts response)
                  decoded (::field-names (meta channels)) (vals channels)))))

(defn- log-decision!
  "Hand one round's decision to the caller's :on-decision (#856). The
  credential is replaced in every string and keyword, map keys included.
  Streamed text can split it across events, where no string holds it whole:
  when the reply's assembled text, tool arguments or any streamed channel
  (thinking and reasoning deltas too) contain it, the raw reply is dropped
  (:reply-redacted?). :redacted? marks any replacement. A failing logger
  never changes the run."
  [on-decision credential decision response]
  (when on-decision
    (try
      (on-decision
       (if (str/blank? credential)
         decision
         (let [^String credential credential
               in-reply? (reply-contains-credential? credential response)
               replace (fn [x] (cond (string? x) (str/replace x credential "[REDACTED]")
                                     (and (keyword? x) (str/includes? (str x) credential))
                                     (keyword (str/replace (subs (str x) 1) credential "[REDACTED]"))
                                     :else x))
               portable (dissoc decision :raw)
               scrubbed (walk/postwalk replace portable)]
           (cond-> scrubbed
             (not in-reply?) (assoc :raw (:raw decision))
             in-reply? (assoc :raw nil :reply-redacted? true)
             (or in-reply? (not= portable scrubbed)) (assoc :redacted? true)))))
      (catch Throwable _ nil))))

(defn run!
  "Run a bounded provider/tool conversation. Tools are generic declarations.
  dispatch! [tool-name args metadata] executes validated semantic operations;
  emit! receives streamed text and tool/result events. options: :transport
  (defaults to providers/http-transport!), :cancelled? atom, :run-id,
  :conversation-id (passed to dispatch! in metadata), :max-rounds
  (8), :max-tool-calls (32), and HTTP limits. No operation runs at namespace load.
  Same tool IDs/arguments within a run replay their prior result, never execute
  twice. Changed arguments with a reused ID are rejected. Model calls remain
  off the render loop and root dispatch retains final domain authorization.

  :on-decision, when supplied, receives one portable map per provider round
  after its tools ran (#856): :run-id, :round, :conversation-id, :provider,
  :model, :messages (as sent), :tools (declarations), :raw (the streamed reply
  text), :text, :results (per call :id :name :arguments :command-id :problems
  :result :dispatched? :replayed?), :error for a reply rejected before dispatch,
  :timing {:policy-ms :admit-ms} and :basis, the value of :decision-basis (a
  function of no arguments, called on this thread before each round's
  request, so a round records the show it asked about). The credential is
  replaced first; a reply that held it keeps no :raw (:reply-redacted?). The
  raw reply is only captured when :on-decision is supplied. The hook runs on
  this thread, so it must hand off and return (tolglow.agent-log.writer)."
  ([config credential messages tools dispatch! emit!]
   (run! config credential messages tools dispatch! emit! {}))
  ([config credential messages tools dispatch! emit! options]
   (let [cancelled? (or (:cancelled? options) (atom false))
         run-id (or (:run-id options) (str (UUID/randomUUID)))
         max-rounds (get options :max-rounds 8) max-tools (get options :max-tool-calls 32)
         transport (get options :transport providers/http-transport!)
         definitions (into {} (map (juxt :name identity)) tools)
         on-decision (:on-decision options)
         decision-basis (:decision-basis options)
         decision (fn [round sent basis response started dispatched results & [error]]
                    (log-decision! on-decision credential
                                   (cond-> {:run-id run-id :round round :conversation-id (:conversation-id options)
                                            :provider (:provider config) :model (:model config)
                                            :messages sent :tools tools :raw (:raw response) :text (:text response)
                                            :results results
                                            :timing {:policy-ms (/ (- dispatched started) 1e6)
                                                     :admit-ms (/ (- (System/nanoTime) dispatched) 1e6)}}
                                     basis (assoc :basis basis)
                                     error (assoc :error error))
                                   response))
         progress (atom {:messages messages :rounds 0 :tool-calls 0})]
     (when-not (and (every? #(and (integer? %) (pos? %)) [max-rounds max-tools])
                    (instance? clojure.lang.IAtom cancelled?) (ifn? dispatch!) (ifn? emit!)
                    (= (count definitions) (count tools))
                    (every? #(and (string? (:name %)) (map? (:parameters %))) tools))
       (throw (ex-info "Invalid agent limits, tools, dispatcher, or cancellation token" {})))
     (try
       (emit-event! emit! cancelled? {:type :agent/start :run-id run-id :provider (:provider config) :model (:model config)})
       (loop [conversation messages round 0 tool-count 0 executed {}]
         (require-running! cancelled?)
         (when (>= round max-rounds)
           (throw (ex-info "Agent round limit reached" {:agent/error :round-limit})))
         (let [basis (when (and on-decision decision-basis)
                       (try (decision-basis) (catch Throwable _ nil)))
               started (System/nanoTime)
               sent conversation
               response (provider-round! config credential conversation tools transport emit! cancelled? options round)
               dispatched (System/nanoTime)
               calls (:tools response)
               _ (when (some #(or (:error %) (not (and (string? (:id %)) (not (str/blank? (:id %)))))) calls)
                   (decision round sent basis response started dispatched [] :invalid-tool-call)
                   (throw (ex-info "Provider returned invalid tool JSON or identity" {:agent/error :invalid-tool-call})))
               assistant {:role :assistant :content (:text response)
                          :tool-calls (mapv (fn [call] {:id (:id call) :name (:name call) :arguments (:input call)}) calls)}
               conversation (conj (vec conversation) assistant)]
           (reset! progress {:messages conversation :rounds (inc round) :tool-calls tool-count})
           (if (empty? calls)
             (let [_ (decision round sent basis response started dispatched [])
                   result {:status :completed :run-id run-id :text (:text response)
                           :messages conversation :rounds (inc round) :tool-calls tool-count}]
               (emit-event! emit! cancelled? {:type :agent/done :run-id run-id :status :completed})
               result)
             (do
               (when (> (+ tool-count (count calls)) max-tools)
                 (throw (ex-info "Agent tool-call limit reached" {:agent/error :tool-limit})))
               (let [processed (reduce (fn [{:keys [executed messages records]} call]
                                         (let [result (execute-tool! call definitions executed dispatch! emit! cancelled?
                                                                     (cond-> {:run-id run-id :round round}
                                                                       (:conversation-id options)
                                                                       (assoc :conversation-id (:conversation-id options))))]
                                           {:executed (:executed result) :messages (conj messages (:message result))
                                            :records (conj records (:record result))}))
                                       {:executed executed :messages [] :records []} calls)]
                 (decision round sent basis response started dispatched (:records processed))
                 (reset! progress {:messages (into conversation (:messages processed))
                                   :rounds (inc round) :tool-calls (+ tool-count (count calls))})
                 (recur (:messages @progress) (inc round)
                        (+ tool-count (count calls)) (:executed processed)))))))
       (catch Exception exception
         (let [data (ex-data exception)
               status (if (or @cancelled? (= :cancelled (:provider/error data))) :cancelled :error)
               result (merge @progress {:status status :run-id run-id :error (or (:agent/error data) (:provider/error data) :agent-failed)
                                        :message (.getMessage exception)})]
           (when-not @cancelled? (emit-event! emit! cancelled? (assoc result :type :agent/error)))
           result))))))

(ns tolglow.show
  "Executable host for the shared functional lighting engine. Requiring it is inert.
  One owner advances the model; workers return data; physical output is opt-in."
  (:require [clojure.string :as str]
            [afterglow.control.model :as control]
            [afterglow.control.edit-history :as edit-history]
            [afterglow.control.instance-order :as instance-order]
            [afterglow.control.pages :as cue-pages]
            [tolglow.studio.actions :as actions]
            [tolglow.surface.push :as push]
            [afterglow.control.devices.session :as device-session]
            [tolglow.studio.parameter-precision :as precision]
            [afterglow.control.categories :as categories]
            [afterglow.control.effect-selection :as effect-selection]
            [afterglow.control.devices.expressive :as expressive-mapping]
            [afterglow.control.sensors :as sensor-core]
            [afterglow.runtime.engine :as engine]
            [afterglow.runtime.keyframes :as keyframes]
            [tolglow.effects.keyframes :as effect-keyframes]
            [tolglow.effects.cadence :as cadence]
            [tolglow.visualization.cue-pads :as cue-pads]
            [tolglow.visualization.parameter-frames :as parameter-frames]
            [afterglow.runtime.events :as staging]
            [tolglow.events :as show-events]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.human-holds :as human-holds]
            [tolglow.events.callbacks :as event-callbacks]
            [afterglow.runtime.executor :as executor]
            [afterglow.runtime.reuse :as reuse]
            [afterglow.render.compute :as compute]
            [afterglow.render.frame :as render]
            [afterglow.time :as musical-time]
            [tolglow.data :as data]
            [tolglow.autopilot :as autopilot]
            [tolglow.autopilot.config :as autopilot-config]
            [tolglow.effects.authoring :as authoring]
            [tolglow.effects.block-trace :as block-trace]
            [tolglow.effects.parameter-sources :as parameter-sources]
            [tolglow.controllers.page-overview :as page-overview]
            [tolglow.controllers.push-color :as push-color]
            [tolglow.controllers.push-knobs :as push-knobs]
            [tolglow.param-nudge :as param-nudge]
            [tolglow.controllers.push-variations :as push-variations]
            [tolglow.controllers.push-xyz :as push-xyz]
            [tolglow.surface.link :as surface]
            [tolglow.surface.period-picker :as period-picker]
            [tolglow.surface.push-2 :as push-2-surface]
            [tolglow.surface.push-3 :as push-3-surface]
            [tolglow.surface.push-3-roles :as push-3-roles]
            [tolglow.surface.action-bindings :as action-bindings]
            [tolglow.surface.push-3-animations :as push-3-animations]
            [tolglow.surface.push-staging :as push-staging]
            [tolglow.surface.x-touch :as x-touch]
            [tolglow.effects.variable-blocks :as variable-blocks]
            [tolglow.cue-variables :as cue-variables]
            [tolglow.effects.prefabs :as prefabs]
            [tolglow.effects.material-design :as material-design]
            [tolglow.effects.variable-edit :as variable-edit]
            [tolglow.effects.group-channels :as group-channels]
            [tolglow.agents.venue :as venue-tools]
            [clojure.java.io :as io]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.capability :as capability]
            [tolglow.compiler.gradient :as gradient]
            [tolglow.compiler.batch :as batch]
            [tolglow.registry :as registry]
            [tolglow.integrations.ableton :as ableton]
            [tolglow.integrations.live-runs :as live-runs]
            [tolglow.rig.passage-audition :as passage-audition]
            [tolglow.integrations.live-devices :as live-devices]
            [tolglow.integrations.live-launcher :as live-launcher]
            [tolglow.integrations.live-connection :as live-connection]
            [tolglow.integrations.live-capture :as live-capture]
            [tolglow.integrations.phrase-capture :as phrase-capture]
            [tolglow.integrations.phrase-clip :as phrase-clip]
            [tolglow.aim-paths :as aim-paths]
            [tolglow.rig.block-assignment :as block-assignment]
            [tolglow.rig.pixel-layout :as pixel-layout]
            [tolglow.rig.reflections :as reflections]
            [tolglow.rig.surface-aim :as surface-aim]
            [tolglow.modulation :as modulation]
            [tolglow.knob-candidates :as knob-candidates]
            [tolglow.knobs :as knobs]
            [tolglow.audio-lfo :as audio-lfo]
            [tolglow.knob-presets :as knob-presets]
            [tolglow.agent-goals :as agent-goals]
            [tolglow.agent-launch-budget :as launch-budget]
            [tolglow.agent-event-limits :as event-limits]
            [tolglow.agent-retargets :as retargets]
            [tolglow.lighting-capacity :as capacity]
            [tolglow.lighting-scenes :as lighting-scenes]
            [tolglow.lighting-levels :as lighting-levels]
            [tolglow.clock :as show-clock]
            [tolglow.cue-staging :as cue-staging]
            [tolglow.cue-timing :as cue-timing]
            [tolglow.expressive :as expressive]
            [tolglow.signals :as signals]
            [tolglow.signal-tracks :as signal-tracks]
            [tolglow.signal-tracks.legacy :as legacy-tracks]
            [afterglow.reactive :as graph]
            [tolglow.observations :as observations]
            [afterglow.reactive.registry :as reactive-registry]
            [tolglow.spatial :as spatial]
            [tolglow.spatial.cues :as spatial-cues]
            [tolglow.spatial.sampling :as spatial-sampling]
            [tolglow.spatial.targets :as targets]
            [tolglow.authoring.output-patch :as output-patch]
            [tolglow.authoring.variation-control :as variations]
            [tolglow.instance-duration :as instance-duration]
            [tolglow.waveforms :as waveforms]
            [tolglow.automation.policy :as policy]
            [tolglow.automation.suggestion :as suggestion]
            [tolglow.automation.prediction :as prediction]
            [tolglow.automation.prediction-inputs :as prediction-inputs]
            [tolglow.demo :as demo]
            [tolglow.composition :as composition]
            [tolglow.composition.time :as beat-time]
            [tolglow.output :as output]
            [tolglow.studio.display :as display]
            [afterglow.output.retirement :as retirement]
            [afterglow.output.scheduler :as output-scheduler]
            [tolglow.output.pause-look :as pause-look]
            [tolglow.effects.faults :as effect-faults]
            [tolglow.effects.state-migration :as state-migration]
            [tolglow.show.preview :as preview]
            [tolglow.show.push-scene :as push-scene]
            [tolglow.show.scene-draft :as scene-draft]
            [tolglow.show.recovery :as recovery]
            [tolglow.preference :as preference]
            [tolglow.agent-log.writer :as agent-log-writer]
            [tolglow.show.lighting :as lighting]
            [tolglow.lighting-budget.agent-policy :as budget-policy]
            [tolglow.show.position-hold :as position-hold]
            [tolglow.show.programs :as programs]
            [tolglow.show.launch-prep :as launch-prep]
            [tolglow.show.publication :as publication]
            [tolglow.showcase.timeline :as showcase-timeline]
            [tolglow.integrations.analysis :as analysis]
            [tolglow.integrations.mpv-session :as mpv-session]
            [tolglow.integrations.reference-position :as reference-position]
            [tolglow.integrations.section-patterns :as section-patterns]
            [tolglow.timeline :as timeline]
            [tolglow.timeline.reference-waveform :as reference-waveform]
            [tolglow.persistence :as persistence]
            [tolglow.personalities :as personalities]
            [tolglow.operator-history :as operator-history]
            [tolglow.operator-levels :as operator-levels]
            [tolglow.operator-owned :as operator-owned]
            [tolglow.effects.post :as post-effects]
            [tolglow.connections :as connections]
            [tolglow.repl.sessions :as repl-manager]
            [tolglow.development :as development]
            [tolglow.integrations.audience-invitation :as audience-stage]
            [tolglow.sensors :as sensors]
            [tolglow.sensors.audience.zones :as audience-zones]
            [tolglow.sensors.osc :as sensor-osc]
            [tolglow.fixtures.library :as fixture-service]
            [tolglow.rig.aim-calibration :as aim-calibration]
            [tolglow.rig.capability-rules :as capability-rules]
            [tolglow.rig :as rig]
            [tolglow.fixtures.patch :as fixture-patch]
            [tolglow.rig.rdm :as rdm]
            [tolglow.rig.calibration :as calibration]
            [tolglow.rig.venue-scan :as venue-scan]
            [tolglow.rig.photometry :as photometry]
            [tolglow.rig.fog-calibration :as fog-scan]
            [tolglow.venue-fog :as venue-fog]
            [tolglow.atmosphere.control :as fog-control]
            [tolglow.atmosphere.deadline :as fog-deadline]
            [tolglow.calibration.session :as calibration-session]
            [tolglow.audio.capture :as audio]
            [tolglow.integrations.audio-return :as audio-return]
            [tolglow.integrations.audio-duplex :as duplex]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [afterglow.control.devices.core-midi :as core-midi]
            [afterglow.control.devices.transports :as midi-ports]
            [tolglow.integrations.live-sync :as live-sync]
            [tolglow.integrations.live-parameters :as live-params]
            [tolglow.routing :as routing]
            [afterglow.reactive.clock :as reactive-clock]
            [tolglow.agent-observation :as agent-observation]
            [tolglow.agents :as agents]
            [tolglow.integrations.agent :as agent]
            [afterglow.control.devices.repl :as devices]
            [taoensso.timbre :as timbre]
            [tolglow.composition.response :as response]
            [tolglow.composition.envelope :as envelope]
            [tolglow.compiler.video :as video-output]
            [tolglow.video.edit-history :as video-history]
            [tolglow.video.hub :as video-hub]
            [tolglow.video.preview :as video-preview]
            [tolglow.video.sampler :as video-sampler]
            [tolglow.video.shader :as video-shader]
            [tolglow.video.shader-producer :as shader-producer]
            [tolglow.video.source :as video-source]
            [tolglow.video.surface-cues :as video-surface-cues])
  (:import [java.util Arrays UUID]
           [java.util.concurrent ExecutorService Executors LinkedBlockingQueue ThreadFactory]))

(defn- clock-time [clock]
  (let [{:keys [origin-nanos time-ms]} @clock]
    (+ time-ms (/ (- (System/nanoTime) origin-nanos) 1.0e6))))

(defn- now-ms [runtime] (clock-time (:clock runtime)))

(defn agent-manager [runtime] (connections/agents (:connections runtime)))

(defn reactions [runtime] (connections/reactive (:connections runtime)))

(defn repls [runtime] (connections/repls (:connections runtime)))

(defn- error-data [error] {:message (.getMessage ^Throwable error) :details (ex-data error)})

(defn- new-device-retirement-state
  "Retired device sessions (#226): :closing holds the session IDs whose close
  has not returned, :abandoned those still open when stop! stopped waiting.
  :refused counts connects refused with :device/closing (#907), and
  :last-refusal is the latest one, from whichever surface asked, until that
  ID next connects. :lease-lost counts connected sessions retired because
  their MIDI lease ended (#1124, #1130); :last-lease-loss names the latest
  one, {:session-id :reason}."
  []
  {:pending 0 :retired 0 :failed 0 :reopen-failed 0 :abandoned 0 :late 0 :refused 0 :lease-lost 0 :closing #{}})

(defn- device-session-id [device] (get-in device [:options :session-id]))

(defn- close-device!
  "Stop watching the session's MIDI lease (#1124), then close it, so its own
  close is never mistaken for a lost lease."
  [device disconnected?]
  (some-> (::stop-observing-lease! device) (apply []))
  (devices/close! device disconnected?))

(defn- checkpoint-results [before message-receipts]
  (let [finished (keep (fn [[{::keys [checkpoint-request]} [_ ack]]]
                         (when checkpoint-request
                           (cond-> (merge checkpoint-request (select-keys ack [:status :epoch :signal-track-recovery]))
                             (contains? (:details ack) :received-epoch) (assoc :reason :stale-show-session))))
                       message-receipts)]
    (if (seq finished)
      (vec (take-last 32 (concat (:checkpoint-results before) finished)))
      (:checkpoint-results before))))

(defn- rig-edit-results
  "The last 32 outcomes of rig edits a client asked a receipt for (#811), so
  Studio can settle a save the server acknowledged as pending by its
  receipt rather than by watching the rig change."
  [before message-receipts]
  (let [finished (keep (fn [[{::keys [rig-receipt]} [_ ack]]]
                         (when rig-receipt
                           (merge rig-receipt (select-keys ack [:status :message :code :revision]))))
                       message-receipts)]
    (if (seq finished)
      (vec (take-last 32 (concat (:rig-edit-results before) finished)))
      (:rig-edit-results before))))

(defn- count-accepted
  "Accepted messages per [adapter session-id type op], across commits, so a
  host can tell an operator's edits from its own automated ones: the
  rehearsal session (#670) counts what is not its own, its agent's or auto's.
  Studio and REPL messages without a source count under a nil adapter. Agent
  and auto messages are not counted: every agent conversation brings a new
  session ID, so counting them would grow this map for the life of the show."
  [counts message-receipts]
  (reduce (fn [m [message [_ ack _ replayed?]]]
            (let [{:keys [adapter session-id]} (get-in message [:payload :source])
                  adapter (some-> adapter keyword)]
              (if (and (= :accepted (:status ack)) (not replayed?) (not (#{:agent :auto} adapter)))
                (update m [adapter (some-> session-id str) (:type message)
                           (some-> (get-in message [:payload :op]) keyword)]
                        (fnil inc 0))
                m)))
          (or counts {}) message-receipts))

(defn accepted-by-source
  "The committed per-source counts of accepted messages (count-accepted)."
  [runtime]
  (:accepted-by-source @(:state runtime) {}))

(defn- scene-eligible-ids [runtime fixtures]
  (let [cache (:scene-eligible runtime)
        previous @cache]
    (if (identical? fixtures (:fixtures previous)) (:ids previous)
      (let [ids (lighting-scenes/eligible-ids fixtures)]
        (reset! cache {:fixtures fixtures :ids ids}) ids))))

(defn- personality-views
  "The library and device projections, redrawn only when the saved state changes."
  [runtime model]
  (let [cache (:personality-views runtime)
        saved (personalities/state model)
        previous @cache]
    (if (and previous (identical? saved (:state previous))) previous
      (reset! cache {:state saved :projection (personalities/projection model)
                     :push (personalities/push-view model)}))))

(defn- recent-page-snapshot [model]
  (let [{:keys [rows] :as page} (cue-pages/page model cue-pages/recent-page-id)]
    ;; The native pads count from the bottom. Studio counts from the top.
    (update page :cells
            (fn [cells]
              (->> cells
                   (map (fn [[[x y] cue-id]] {:x x :y (- (dec rows) y) :cue-id cue-id}))
                   (sort-by (juxt :y :x))
                   vec)))))

(defn- show-folder-options [value]
  (cond
    (nil? value) nil
    (and (map? value) (string? (:id value)) (seq (:id value)))
    (select-keys value [:id :file :path :new? :copy-of])
    :else (throw (ex-info "Show folder must be a map with an :id" {}))))

(defn- show-folder-view
  "The Mac show folder this show runs from (#742): its identity file, whether
  this launch wrote it (first open, or a detected copy) and the shared
  checkpoint from before per-folder recovery while it is still offered."
  [runtime show-id]
  (when-let [folder (:show-folder runtime)]
    (let [legacy (some-> (:recovery runtime) deref (recovery/legacy-offer show-id))]
      (cond-> folder legacy (assoc :legacy-checkpoints legacy)))))

(declare ^:private audition-projection response-sample-fault-view)

(defn- project-video [runtime {:keys [model video-latch video-admissions]} shaders]
  (let [video (video-preview/project (:video runtime) video-latch (get-in model [:rig :fixtures])
                                     (:video-preview-plans runtime) model (:video-surface-views runtime) shaders)
        configs (get-in model [:settings :video :sources])
        admitted (video-hub/admitted-configs configs video-admissions)
        held (into #{} (remove #(contains? admitted %)) (keys configs))]
    (cond-> video (seq held) (assoc :held-sources held))))

(declare device-reconnect-view push-mode-view push-button-view push-bindable-view controller-session-view controller-learn-view controller-learning? controller-learned! controller-learn-toggle! studio-intent-view studio-claimant push-save! save-show!)

;; Studio streams the projection ~40 times a second. Most sections only change
;; on an edit, but every frame rewrites each instance's engine clock fields, so
;; nothing keeps its identity frame to frame (tolglow#298). Sections whose
;; inputs are unchanged reuse the previous build. With the system property
;; tolglow.verify-projection-memo=true (the test runner sets it) every reuse
;; is checked against a fresh build.

;; Written by the engine each frame and read by no memoized section: per-instance
;; clock bookkeeping and an effect's own running state.
(def ^:private frame-system-keys
  #{:last-frame-number :transport-held-ms :clock-offset-ms :last-clock :last-delta-ms :last-input-state})

(def ^:private frame-instance-keys #{:state})

(defn- same-entries?
  "Whether maps `a` and `b` hold identical values, comparing the entries that
  `same?` returns a predicate for with that predicate instead of `identical?`.
  No allocation per entry."
  [a b same?]
  (or (identical? a b)
      (and (map? a) (map? b) (== (count a) (count b))
           (reduce-kv (fn [_ k v]
                        (let [w (get b k ::absent)]
                          (if (if-let [compare (same? k)] (compare v w) (identical? v w))
                            true
                            (reduced false))))
                      true a))))

(defn- present? [_ w] (not (identical? ::absent w)))

(defn- system-entry [k] (when (contains? frame-system-keys k) present?))

(defn- same-system? [a b] (same-entries? a b system-entry))

(defn- instance-entry [k]
  (cond (contains? frame-instance-keys k) present?
        (= :system k) same-system?))

(defn- same-instance? [a b] (same-entries? a b instance-entry))

(defn- any-instance [_] same-instance?)

(defn- same-instances?
  "Whether no instance changed apart from what the engine writes every frame."
  [a b]
  (same-entries? a b any-instance))

(defn- memoized-section
  "`build`'s value, or the one returned for the same `inputs` last time.
  `inputs` is a vector compared element by element with `identical?`,
  except the instances map at `instances-index`, compared by `same-instances?`."
  ([runtime section inputs build] (memoized-section runtime section inputs nil build))
  ([runtime section inputs instances-index build]
   (if-let [memo (:projection-memo runtime)]
     (let [[previous value] (get @memo section)
           same? (and previous (== (count previous) (count inputs))
                      (loop [i 0]
                        (or (== i (count inputs))
                            (and (if (= i instances-index)
                                   (same-instances? (nth previous i) (nth inputs i))
                                   (identical? (nth previous i) (nth inputs i)))
                                 (recur (inc i))))))]
       (if same?
         (do (when (Boolean/getBoolean "tolglow.verify-projection-memo")
               (let [fresh (build)]
                 (when-not (= fresh value)
                   ;; The state stream turns a projection failure into a closed socket.
                   (timbre/error "Memoized projection section differs from a fresh build" section)
                   (throw (ex-info "Memoized projection section differs from a fresh build"
                                   {:section section})))))
             value)
         (let [value (build)]
           (swap! memo assoc section [inputs value])
           value)))
     (build))))

(defn project-snapshot [runtime {:keys [model output status modulation-view parameter-samples] :as snapshot}]
  (let [sources (parameter-sources/source-index model (assoc parameter-samples :diagnostics (:diagnostics modulation-view)))
        responses? (some #(not= false (:enabled? %)) (:responses model))
        resolve-inputs (waveforms/resolved-inputs snapshot response/monitor-middleware)
        optics (reflections/plan-for (:optics-plan runtime) (:rig model))
        fixtures (get-in model [:rig :fixtures])
        patch @(:patch runtime)
        instances (:instances model)
        model-registry (:registry model)
        definitions (memoized-section runtime :definitions [(:effects model-registry) fixtures instances] 2
                                      #(precision/model-definitions (:parameter-precision runtime) model))
        gains (if (identical? fixtures (:fixtures patch))
                (:brightness-gains patch)
                (preview/brightness-gains fixtures))
        ;; The latest completed audition frame. Live :output stays the committed frame.
        audition (some-> (:scene-draft runtime) deref audition-projection not-empty)]
    (merge (select-keys model [:show-id :epoch :revision :time-ms :master :blackout? :transport :rig :settings])
           {:runtime-id (:id runtime)
            :preview-only (get-in runtime [:preview-only :message])
            :show-folder (show-folder-view runtime (:show-id model))
            :section-patterns-enabled? (some? (:section-patterns runtime))
            :frame-number (get model :frame-number 0)
            :transport-generation (:transport-generation snapshot 0)
            :visualization-clock {:sample-period-ms (cue-pads/sample-period-ms (:cue-pad-previews runtime))}
            :spatial (get-in model [:variables :spatial])
            :reactive-faults (vec (concat (graph/faults (reactions runtime)) (get-in model [:variables :runtime :handler-faults])))
            ;; Who an agent-configured autopilot follows (#901, #1517), for Studio's tag.
            :autopilot (cond-> (get-in model [:variables :lighting/autopilot] {:enabled? false})
                         (get-in model autopilot/configured-by-path)
                         (assoc :configured-by (get-in model autopilot/configured-by-path)))
            :audio/energy (get-in model [:variables :audio/energy])
            :lighting-scenes (lighting-scenes/snapshot model (scene-eligible-ids runtime fixtures))
            :video (let [shaders (when (shader-producer/active? (:shader-video runtime))
                                   (shader-producer/status (:shader-video runtime)))]
                     (when (or shaders (seq (get-in model [:settings :video :sources])) (seq (get-in model [:settings :video :mappings]))
                               (seq (get-in model [:settings :video :surfaces]))
                               (seq (get-in model [:extensions video-history/state-key])))
                       (project-video runtime snapshot shaders)))
            :personalities (:projection (personality-views runtime model))
            :receiver-surfaces (:receivers optics)
            :surface-aim (get-in model [:variables :surface-aim] {})
            :event-subscribers (select-keys (:event-subscribers model {:subscribers []}) [:subscribers :last-error :dropped :agent-owners])
            :parameter-waveforms (parameter-sources/waveform-options model)
            :waveform-revision (get-in model [:waveforms :revision] 0)
            :fixture-types (memoized-section runtime :fixture-types [(:fixtures model-registry)]
                                             #(vec (sort-by (comp str :id) (vals (:fixtures model-registry)))))
            :category-colors registry/category-colors
            ;; Registry entries of `definitions` depend only on these two.
            :effects (memoized-section runtime :effects [(:effects model-registry) fixtures]
                                       #(mapv (fn [effect] (assoc (get definitions [effect nil]) :categories (registry/definition-categories effect)))
                                              (sort-by (comp str :id) (vals (:effects model-registry)))))
            :cues (memoized-section runtime :cues [(:cues model-registry)] #(vec (sort-by (comp str :id) (vals (:cues model-registry)))))
            :held-blackout-cue-ids (cue-staging/held-blackout-cue-ids model)
            :groups (memoized-section runtime :groups [instances] 0 #(categories/group-view model))
            :active-instance-order (mapv :id (instance-order/ordered model))
            :effective-instance-order (mapv :id (instance-order/ordered-with-priorities
                                                 model (:priority-overrides parameter-samples)))
            :layer-priority-destination {:param parameter-sources/priority-param
                                         :schema parameter-sources/priority-schema}
            :instances (mapv #(-> % (dissoc :state :parameter-bindings)
                                  (assoc :definition (get definitions [(:definition %) (:targets %)])
                                         :parameter-sources (parameter-sources/project % (get sources (:id %)) resolve-inputs responses?)
                                         :categories (registry/definition-categories (:definition %)))
                                  ;; Gradients sampled with fewer stops than their value holds (#689).
                                  (as-> instance (let [reduced (gradient/reduced-gradients (:definition %) (:params %))]
                                                   (cond-> instance (seq reduced) (assoc :gradient-reductions reduced))))
                                  (dissoc ::effect-selection/selected)
                                  (update :system (fn [s] (merge {:opacity 1.0 :paused? false}
                                                               (select-keys s [:opacity :gain :paused? :attack :release :steps])))))
                             (sort-by :order (vals (:instances model))))
            :effect-selection (effect-selection/projection model)
            :pending-cue-launches (cue-timing/pending model)
            :cue-launch-outcomes (cue-timing/outcomes model)
            :schedule (subscribers/schedule-view model)
            :knobs (knobs/projection model) ; linked knobs (#666)
            :audio-lfos (audio-lfo/projection model) ; audio-shaped LFOs (#676)
            ;; Generated knob candidates (#667) and their Room audition.
            :knob-candidates (knob-candidates/projection
                              model (when-let [preview (get-in audition [:draft :preview])]
                                      (cond-> (assoc preview :status (:status audition)
                                                     :draft-revision (get-in audition [:draft :revision]))
                                        (:frame-revision audition) (assoc :frame-revision (:frame-revision audition)))))
            :knob-presets (knob-presets/projection model) ; knob looks (#547)
            :agent-goals (agent-goals/projection model) ; operator goals for the agent (#857)
            ;; Agent decisions and outcomes (#853), this show session's only.
            :agent-decisions (into [] (filter #(= (:epoch model) (:epoch %))) (some-> (:agent-decisions runtime) deref))
            :agent-rate-limits (retargets/projection model)
            :agent-event-limits (event-limits/projection model) ; per-bar events, pending, cancels (#831)
            :agent-launches-per-beat (launch-budget/setting-value model)
            :operator-history (operator-history/project (:id runtime) model)
            :staged-cues (cue-staging/projection model) ; staged cue launches (#477)
            :history-command-outcomes (:history-command-outcomes snapshot [])
            :parameter-source-outcomes (:parameter-source-outcomes snapshot [])
            :pages (memoized-section runtime :pages [(:pages model)]
                                     #(mapv (fn [page] (update page :cells
                                                              (fn [cells] (mapv (fn [[[x y] cue]] {:x x :y y :cue-id cue})
                                                                                (sort-by key cells)))))
                                            (sort-by (comp str :id) (vals (:pages model)))))
            :recent-page (recent-page-snapshot model)
            :auto (let [{:keys [started-at duration]} (get-in model [:auto :state :section :timer])
                        pending (subscribers/upcoming model :auto/configure)]
                    (cond-> (select-keys (:auto model) [:enabled? :config :reasons :configured-by])
                      (get-in model [:auto :state :section]) (assoc :section (get-in model [:auto :state :section :id]))
                      ;; The session an agent names as its suggestion's basis (#670).
                      (get-in model [:auto :enabled?]) (assoc :session (suggestion/auto-session model))
                      ;; The beat the playing section ends: the line :next-section waits for.
                      (and (number? started-at) (= :beats (:unit duration)))
                      (assoc :section-end-beat (double (+ started-at (:value duration))))
                      (seq pending) (assoc :pending (mapv #(select-keys % [:event-id :label :due-beat :enabled? :source]) pending))))
            :responses (vec (:responses model))
            :effect-group-channels (memoized-section runtime :effect-group-channels
                                                     [instances (:settings model) (:rig model) (:pages model) model-registry] 0
                                                     #(group-channels/projection model))
            :control-surfaces (surface/with-refusals (surface/projection model) ; surfaces, links, session boxes (#705)
                                                     (some-> (:surface-refusals runtime) deref (dissoc ::sequence)))
            :effect-events (get-in model [:variables :runtime] {:event-sequence 0 :events []})
            :patch (routing/snapshot model)
            :modulation {:controllers (mapv #(select-keys % [:id :config :ticks :next-beat :owner-instance-id])
                                             (get-in model [:modulation :controllers]))
                         :holds (modulation/portable-holds (get-in model [:modulation :holds] {}))
                         :overrides (:overrides modulation-view {})
                         :diagnostics (:diagnostics modulation-view [])}
            :compositions (mapv (fn [definition]
                                  (let [run (get-in model [:composition-runs (:id definition)])]
                                    (cond-> (assoc definition :running? (some? run) :playback (:playback run))
                                      ;; A running member instance carries this layer ID and its
                                      ;; slot index, so views find its card (#795).
                                      run (assoc :layer-id (:owner-id run)
                                                 :member-slots (mapv :id (get-in run [:definition :slots]))))))
                                (sort-by (comp str :id) (vals (:compositions model))))
            :scene-draft (not-empty (dissoc audition :output))
            ;; A translation audition renders another rig's heads; the live
            ;; rig's Room cannot show it (#889).
            :draft-output (when-let [frame (when-not (= :translation (get-in audition [:draft :preview :kind]))
                                             (:output audition))]
                            {:values (reflections/with-footprints optics (preview/values frame fixtures gains))
                             :draft (select-keys (:draft audition) [:id :revision])
                             :frame-revision (:frame-revision audition)
                             :time-ms (:time-ms audition)})
            :output (cond-> {:values (reflections/with-footprints optics (preview/values output fixtures gains))
                             :edge-tracking (:edge-tracking output [])
                             :atmosphere (:atmosphere output)
                             :fog-control (fog-control/view (:fog-control output))
                             :preview-only? true
                             :lighting-capacity (:lighting-capacity output)
                             :lighting-budget (:lighting-budget output)
                             :lighting-activity (:lighting-activity output)
                             :universes (vec (sort (keys (:universes output))))}
                      (:flash-guard output) (assoc :flash-guard (:flash-guard output)))
            :status (merge status {:running? @(:running runtime)
                                   ;; Response-sample lease predicates that threw. The count
                                   ;; ticks every frame, so Studio gets only whether it repeated;
                                   ;; the count and ex-data stay with the REPL record.
                                   :response-sample-faults (response-sample-fault-view runtime)
                                   ;; How grid launches used work prepared off the frame (#918).
                                   :prepared-launches (some-> (:launch-prep runtime) launch-prep/counts)
                                   :compute (compute/status (:compute runtime))
                                   :movement (compute/movement-status (:compute runtime) output)
                                   :effect-logs (effect-faults/status (:effect-logs runtime))
                                   :audio-returns (duplex/status (:audio-returns runtime))
                                   :output-scheduler (output-scheduler/status (:publisher runtime))
                                   :device-retirement (some-> (:device-retirement-state runtime) deref)
                                   :device-reconnect (device-reconnect-view runtime)
                                   :push-modes (push-mode-view runtime)
                                   :push-buttons (push-button-view runtime)
                                   :push-bindable (push-bindable-view runtime)
                                   :studio-intent (studio-intent-view runtime)
                                   :controller-sessions (controller-session-view runtime)
                                   :controller-learn (controller-learn-view runtime (now-ms runtime))
                                   :output (or (get-in runtime [:sink :description]) {:type :preview})})})))

(defn snapshot [runtime] (project-snapshot runtime @(:state runtime)))

(defn look
  "Measured look of one committed output frame. Reads the same L0 meters and
  L1 groups as Studio's Agent observation Debug readout, before paging.

    (show/look runtime)"
  [runtime]
  (agent-observation/committed-look (:agent-observations runtime) @(:state runtime)))

(defn hypothetical-frame
  "Forecast registered cue launches over a copy of the last committed show.
  Existing instances keep their committed revisions, resolved parameters and
  layer priorities. The raw forecast uses the sampled master, authored
  responses, effect groups, pause look and held fixture positions. Pass [] to evaluate the copied
  instances at the committed time. Read the snapshot for the actual packet.
  With :offsets, launch at the committed clock and return the last of the
  requested ticks, using private modulation and fixed owner signal values.
  A missing or failed owner frame refuses the forecast."
  ([runtime cues] (hypothetical-frame runtime cues nil))
  ([runtime cues options]
   (prediction/committed-frame @(:state runtime) cues @(:patch runtime) options)))

(defn- agent-observation-input [runtime state]
  {:runtime-id (:id runtime) :frame-rate (:frame-rate runtime) :state state
   :launch-unit-cost (:launch-unit-cost runtime)})

(defn- hypothetical-look-from [runtime state cues options]
  (let [result (try
                 {:forecast (prediction/committed-look-frame state cues @(:patch runtime) options)}
                 (catch clojure.lang.ExceptionInfo error
                   (let [{:keys [code reason ack]} (ex-data error)]
                     (cond
                       (#{:forecast-snapshot-unavailable :forecast-input-unsupported
                          :forecast-transport-stopped :forecast-effect-failed :invalid-forecast-offsets} code)
                       {:reason (or reason code)}
                       (= :rejected (:status ack)) {:reason (:code ack :launch-rejected)}
                       :else (throw error)))))]
    (agent-observation/look-preview (:agent-observations runtime)
                                    (agent-observation-input runtime state) result)))

(defn hypothetical-look
  "Measure a registered cue launch against the captured committed packet. Both
  readings use the same look version and rig. Changes address the candidate
  cells by path. Pass :offsets as to hypothetical-frame. By default the copied
  launch is sampled at the captured clock. No live activity is sampled.

    (show/hypothetical-look runtime [{:id :ember :params {:level 0.6}}]
      {:offsets [{:bars 1}]})"
  ([runtime cues] (hypothetical-look runtime cues nil))
  ([runtime cues options]
   (hypothetical-look-from runtime @(:state runtime) cues options)))

(defn agent-observation
  "What a show-control agent reads (#849): `tolglow-agent-obs/1` projected on
  the calling thread from the latest committed state. Read-only: it never
  advances or re-evaluates show state. The first call returns a snapshot;
  pass the token you applied as :base to receive a delta. Each :session keeps
  its own bases. Studio serves the same projection at /api/agent/observation.
  See docs/agent-observation.md.

    (def snap (show/agent-observation runtime {:profile :compact :session \"planner\"}))
    (show/agent-observation runtime {:profile :compact :session \"planner\" :base (get snap \"token\")})

  Options: :session, :profile (:tick, :compact or :full), :base, :have (block
  digests already held, sent as the digest alone). An observation worker can
  supply the committed state it sampled to align the projection with its wake."
  ([runtime] (agent-observation runtime {}))
  ([runtime options]
   (agent-observation runtime @(:state runtime) options))
  ([runtime committed options]
   (agent-observation/observe (:agent-observations runtime)
                              (agent-observation-input runtime committed) options)))

(defn agent-observation-page
  "Rows of one observation table past a page marked `more`. The page
  identifies a fitted snapshot of the latest committed state. Pass the
  observation token as :base with the same :session and :profile to
  continue that observation or receive a stale-page refusal.

    (show/agent-observation-page runtime [\"rig\" \"fixtures\"]
      {:offset 25 :session \"planner\" :base (get snap \"token\")})"
  ([runtime path] (agent-observation-page runtime path {}))
  ([runtime path options]
   (agent-observation/inspect (:agent-observations runtime)
                              (agent-observation-input runtime @(:state runtime)) path options)))

(defn operator-history
  "Read the same committed operator history shown in Studio."
  [runtime]
  (operator-history/project (:id runtime) (:model @(:state runtime))))

(defn staged-cues
  "Read the staged cues Studio shows: each stage's cue, status and values (#477)."
  [runtime]
  (cue-staging/projection (:model @(:state runtime))))

(defn variables
  "All show variables from one committed frame, for headless callers and the REPL."
  [runtime]
  (let [{:keys [model variable-observation]} @(:state runtime)]
    (cue-variables/resolve-variables model (:variables (variable-blocks/resolved model variable-observation)))))

(defn parameter-sample
  "The latest committed frame's resolved parameters: its identity and each
  running instance's effective parameters and response values. Reads the
  sample Studio and Push share for that frame, so it never resolves an
  instance a second time. (show/parameter-sample rt)"
  [runtime]
  (waveforms/frame-parameters @(:state runtime)))

(declare prepare-output prepare-safety-output present-output! heartbeat! submit!)

(defn attach-observer!
  "Install a frame observer once under the show owner. Its callbacks enqueue data
  only; they run under the owner lock, so they must not read the run record or
  the phrase capture (`live-runs`, `capture-action!`), which refuse there.
  close! runs outside the owner lock when the show stops."
  [runtime id create!]
  (locking (:lock runtime)
    (when-not @(:running runtime) (throw (ex-info "Show stopped" {})))
    (or (get @(:observers runtime) id)
        (let [observer (create!)]
          (swap! (:observers runtime) assoc id observer)
          observer))))

(defn- take-observer! [runtime id matches?]
  (locking (:lock runtime)
    (when-let [observer (get @(:observers runtime) id)]
      (when (matches? observer)
        (swap! (:observers runtime) dissoc id)
        observer))))

(defn detach-observer!
  "Remove a registered observer from future frame commits and close it once.
  The conditional form calls `detach?` with the current observer under the
  owner lock. It can check identity and enqueue final operations. It returns
  true when the observer was removed."
  ([runtime id]
   (when-let [observer (take-observer! runtime id (constantly true))]
     ((:close! observer))))
  ([runtime id detach?]
   (when-let [observer (take-observer! runtime id detach?)]
     ((:close! observer))
     true)))

(defn lease-response-samples!
  "Ask the show owner to retain exact live response inputs on committed frames
  while a display reads them. demanded? is polled once per owner tick and must
  only read state. A throwing predicate counts as not demanded and is recorded
  for response-sample-faults. Returns an idempotent release function."
  ([runtime] (lease-response-samples! runtime (constantly true)))
  ([runtime demanded?]
   (let [lease (Object.)]
     (swap! (:response-sample-readers runtime) assoc lease {:demanded? demanded?})
     (fn [] (swap! (:response-sample-readers runtime) dissoc lease) nil))))

(defn response-sample-faults
  "The first failure and failure count of each current response-sample lease whose predicate threw."
  [runtime]
  (into [] (keep :fault) (some-> (:response-sample-readers runtime) deref vals)))

(def ^:private fault-message-limit 240)

(defn- response-sample-fault-view
  "The stable part of each response-sample fault for the Studio stream: a
  bounded message and whether it repeated. Steady failures change nothing."
  [runtime]
  (mapv (fn [{:keys [message count]}]
          (let [message (str message)]
            {:message (if (> (clojure.core/count message) fault-message-limit)
                        (subs message 0 fault-message-limit) message)
             :repeated? (> (or count 1) 1)}))
        (response-sample-faults runtime)))

(defn- record-response-sample-fault! [runtime lease error]
  ;; Bounded: one entry per live lease, keeping the first failure and a count.
  (swap! (:response-sample-readers runtime)
         (fn [readers]
           (if (contains? readers lease)
             (update-in readers [lease :fault]
                        #(if % (update % :count inc) (assoc (error-data error) :count 1)))
             readers))))

(defn- interrupted-cause? [^Throwable error]
  (boolean (some #(instance? InterruptedException %) (take-while some? (iterate #(.getCause ^Throwable %) error)))))

(defn- response-samples-demanded? [runtime]
  ;; Poll every lease so each failing reader is recorded. Errors such as
  ;; StackOverflowError propagate to the tick as they would without a lease.
  (reduce (fn [demanded? [lease {reader :demanded?}]]
            (or (try (boolean (reader))
                     (catch Exception error
                       (when (interrupted-cause? error) (.interrupt (Thread/currentThread)))
                       (record-response-sample-fault! runtime lease error)
                       false))
                demanded?))
          false (some-> (:response-sample-readers runtime) deref)))

(defn- release-pure-bindings!
  "A pure binding keeps its last output while its program stays cached, even
  after every instance running it has released. Clear the bindings of
  programs the previous frame ran and this frame did not, so a released or
  replaced cue retains nothing (#875). Keep each program's live collection
  so a worker's first predictive sample is visible to the frame owner."
  [runtime used]
  (when-let [frame-programs (:pure-bindings runtime)]
    (doseq [program @frame-programs :when (not (contains? used program))]
      (batch/retire-pure-bindings! program))
    (reset! frame-programs used)))

(defn retained-pure-bindings
  "Pure bindings of the programs the last frame ran that still retain a value.
  For tests and diagnostics."
  [runtime]
  (into [] (comp (mapcat (comp :bindings deref)) (filter reuse/retains?))
        (some-> (:pure-bindings runtime) deref)))

(defn- compiler-context
  "The rig's compiler and program cache. `submit` runs compiles off the frame
  owner (see tolglow.show.programs), GPU expression groups included (#830):
  preparing a group only captures immutable descriptors (native
  `session/group`) or a distributed packet. The GPU program builds on the
  native session's executor at first draw, or the distributed pool evaluates
  the packet, under the frame deadline with a CPU fallback."
  [fixtures batch? compute-owner submit]
  (let [gpu? (compute/expressions-enabled? compute-owner)
        options (cond-> {:enabled? batch? :bind-pure reuse/evaluator}
                  gpu? (assoc :prepare-group (compute/group-preparer compute-owner)))]
    (assoc (programs/context (batch/compiler-for-rig fixtures options) submit)
           :fixtures fixtures)))

(defn- cached-compile [compiler-context]
  (fn [definition] (programs/compile! @compiler-context definition)))

(defn- open-compute! [{:keys [compute-backend movement-backend batch? frame-rate gpu-budget-ms]
                       :or {batch? true frame-rate 40} :as options}]
  (when (and (contains? #{:native-gpu :distributed} compute-backend) (not batch?))
    (throw (ex-info "GPU expressions require :batch? true" {})))
  (compute/open!
   (cond-> (select-keys options [:compute-backend :movement-backend :gpu-options])
     (or (contains? #{:native-gpu :distributed} compute-backend) (= :native-gpu movement-backend))
     (assoc :budget-ms (or gpu-budget-ms (max 1 (long (/ 500.0 frame-rate))))))))

(defn- preview-only-options [value]
  (cond
    (nil? value) nil
    (and (map? value) (string? (:message value)) (seq (:message value))) (select-keys value [:message :owner])
    :else (throw (ex-info "Preview-only must be a map with a :message" {}))))

(defn preview-only
  "Why this show may not open devices or arm output, as {:message …}, or nil.
  The Mac app starts a show preview-only while another window's show owns the
  Mac's devices and output (#669)."
  [runtime]
  (:preview-only runtime))

(defn require-devices!
  "Refuse a device-opening or output-arming action on a preview-only show with
  a coded refusal (:code :preview-only, HTTP 409). Device actions call this in
  the owner, so Studio, the REPL, configured modules and startup actions are
  refused alike."
  [runtime action]
  (when-let [{:keys [message]} (preview-only runtime)]
    (throw (ex-info message {:code :preview-only :action action :http/status 409}))))

(def ^:private output-arming
  "Owner operations that start driving fixtures through the physical sink."
  {:calibration #{:start} :photometry #{:start :start-surface} :fog-calibration #{:start}})

(defn- new-phrase-capture
  "Owner state for retrospective Capture (#671). options is false to disable,
  or phrase-capture/new-buffer options such as {:bars 8 :grid {:beats 1/4}}."
  [options]
  (if (false? options)
    {:enabled? false}
    {:enabled? true :buffer (phrase-capture/new-buffer options) :layout {}
     :cost {:samples 0 :total-ns 0 :max-ns 0 :last-ns 0} :captures 0 :last nil
     ;; Capture to Live (#671, #680): the capture tracks wanted and last set up,
     ;; the last clips sent and focused, and the decoder for clip playback
     ;; from the capture tracks. The player lock orders playback events with
     ;; the owner's acknowledgements and a setup's rebinding; no IO under it.
     :generation (Object.) :desired nil :setup nil :sent nil :focus nil
     :player nil :player-lock (Object.) :player-epoch nil :inbox [] :inbox-dropped 0 :replies {} :end-replies {}
     ;; {:tracks {track-id channel} :names {track-id name}} from the last
     ;; successful setup read-back; :stale says why a binding was dropped.
     :binding nil :stale nil :unbound-dropped 0 :reported-dropped 0
     :playback {:events 0 :commands 0}}))

(defn- live-capture-save-basis
  "Snapshot the capture layout and track configuration used by show saves."
  [runtime]
  (when-let [state (:phrase-capture runtime)]
    (let [capture @state]
      (when (:enabled? capture) (select-keys capture [:layout :desired])))))

(defn- restore-live-capture!
  "Adopt the capture layout and tracks of a loaded show with an empty buffer.
  Track bindings, sends and the playback decoder belong to the previous show
  and Live session. A rerun of setup binds the saved tracks again."
  [runtime model]
  (when-let [state (:phrase-capture runtime)]
    (when (:enabled? @state)
      (let [{:keys [layout desired]} (get-in model live-capture/saved-path)]
        (locking (:player-lock @state)
          (swap! state (fn [capture]
                         (-> capture
                             (update :buffer phrase-capture/reset-for-epoch (:epoch model))
                             (assoc :generation (Object.) :layout (or layout {}) :desired desired :setup nil :sent nil :focus nil :last nil
                                    :player nil :player-epoch nil :inbox [] :replies {} :end-replies {} :binding nil :stale nil)))))))))

(def default-video-waiters
  "Projector page requests (waiting or being served a frame) a show allows at
  once unless :max-video-waiters says otherwise; more get 503."
  8)

(declare device-writer)

(defn- new-live-runs
  "Owner state for the run record (#683). options is false to disable, or
  live-runs/new-record options; each runtime gets its own record ID so its
  run clips never share a name with another session's in one Set."
  [options model]
  (if (false? options)
    {:enabled? false}
    (let [record-id (or (:record-id options) (subs (str (java.util.UUID/randomUUID)) 0 8))]
      {:enabled? true :record (live-runs/new-record (assoc options :record-id record-id)) :mirror nil
       ;; Run-clip playback decoder, made by the first sync; its lock orders
       ;; playback events with the owner's acknowledgements and moves.
       :player nil :player-lock (Object.) :inbox [] :inbox-dropped 0 :replies {} :end-replies {}
       :cost {:samples 0 :total-ns 0 :max-ns 0 :last-ns 0}
       ;; Parameter devices on run tracks (#625): slot layouts, ownership,
       ;; values reported by the companion and Tolglow writes waiting to be
       ;; sent. :device-send! replaces the bridge sender (tests capture it).
       :devices (assoc (live-devices/new-state) :layouts (get-in model live-devices/saved-layouts-path {}))
       ;; The bridge's device requests run in order across restores. The frame
       ;; owner never takes this lock.
       :device-io-lock (Object.)
       :device-layout-session (random-uuid) :device-inbox [] :device-inbox-dropped 0
       :device-outbox {} :device-flush? false :device-send! (:device-send! options) :device-writer (delay (device-writer))
       :device-sends {:requests 0 :executed 0 :failed 0 :not-connected 0}
       :device-cost {:samples 0 :total-ns 0 :max-ns 0 :max-values 0 :values 0}})))

(defn- compile-worker
  "The :background-compile option: false or nil compiles on the owner, true
  starts an owned worker on first use, and a function receives each compile
  task (tests and replay step it themselves)."
  [options]
  (let [choice (get options :background-compile false)]
    (cond
      (or (nil? choice) (false? choice)) nil
      (true? choice) {:owned (delay (programs/worker)) :progress (atom {:started 0 :finished 0})}
      (fn? choice) {:submit choice :progress (atom {:started 0 :finished 0})}
      :else (throw (ex-info "Background compile must be a boolean or a function" {:background-compile choice})))))

(defn- observer-worker
  "The :background-observers option: true folds each committed model into
  the phrase-capture buffer and the run record on one owned thread after the
  frame, instead of on the owner inside it. False or nil (the default) folds
  on the owner, which keeps manual ticks single-threaded."
  [options]
  (let [choice (get options :background-observers false)]
    (cond
      (or (nil? choice) (false? choice)) nil
      (true? choice) {:pending (atom clojure.lang.PersistentQueue/EMPTY) :lock (Object.) :errors (atom {})
                      ;; Serializes tick! callers across settle and cycle.
                      :tick-lock (Object.)
                      :executor (delay (java.util.concurrent.Executors/newSingleThreadExecutor
                                        (reify java.util.concurrent.ThreadFactory
                                          (newThread [_ task]
                                            (doto (Thread. ^Runnable task "tolglow-committed-observers") (.setDaemon true))))))}
      :else (throw (ex-info "Background observers must be a boolean" {:background-observers choice})))))

(defn- compile-submit
  "Submit to the compile worker. Each task's start and end are counted in
  :progress, a heartbeat that lets a held rig edit tell a dead or idle worker
  from one busy with a long task (#811). A task keeps its metadata, such as
  `programs/ahead`."
  [worker]
  (when-let [submit (cond
                      (:submit worker) (:submit worker)
                      (:owned worker) (fn [task] ((:submit @(:owned worker)) task)))]
    (let [progress (:progress worker)]
      (fn [task]
        (submit (with-meta (fn []
                             (swap! progress update :started inc)
                             (try (task) (finally (swap! progress update :finished inc))))
                  (meta task)))))))

(defn- section-profile-id? [id]
  (and (string? id) (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9._-]{0,63}" id))))

(defn- prepare-section-profiles [{:keys [profile profiles selected-profile-id] :as reference} policy]
  (when (contains? reference :profiles)
    (when-not (and (map? profiles) (seq profiles) (nil? profile) (not (contains? reference :mpv))
                   (or (nil? selected-profile-id) (contains? profiles selected-profile-id)))
      (throw (ex-info "A saved profile catalog requires registered entries and a valid optional selection" {})))
    (into (sorted-map)
          (map (fn [[id {:keys [label profile] :as entry}]]
                 (when-not (and (section-profile-id? id) (map? entry) (= #{:label :profile} (set (keys entry)))
                                (string? label) (not (str/blank? label)) (map? profile))
                   (throw (ex-info "Each saved profile requires an ID, a label and a versioned profile map" {:profile-id id})))
                 [id {:label label
                      :profile (:profile (section-patterns/new-planner profile policy))
                      :waveform (reference-waveform/prepare profile)}]))
          profiles)))

(defn- configure-runtime
  [compute-owner {:keys [model sink workers agent-options batch?] :or {workers 2 batch? true} :as options}]
   (let [model (-> (or model
                       (demo/built-in {:physical? (some? (get-in options [:sink :send!]))}))
                   signal-tracks/prepare-stored-model
                   (assoc-in timeline/window-path (timeline/options (:timeline-window options)))
                   prefabs/startup
                   (update :rig pixel-layout/prepare-startup)
                   calibration/disarm-restored photometry/disarm fog-scan/disarm)
         model (cond-> model
                 (contains? options launch-budget/settings-scope)
                 (assoc-in [:settings launch-budget/settings-scope] (get options launch-budget/settings-scope)))
         _ (launch-budget/validate-settings! (get-in model [:settings launch-budget/settings-scope] {}))
         _ (when-not (or (nil? (:effect-log! options)) (ifn? (:effect-log! options)))
             (throw (ex-info "Effect log sink must be callable" {})))
         _ (when-not (boolean? (get options :typed-layers? true))
             (throw (ex-info "Typed layers must be true or false" {:typed-layers? (:typed-layers? options)})))
         launch-unit-cost (subscribers/validate-launch-unit-cost (:launch-unit-cost options))
         compile-worker (compile-worker options)
         reference (:section-reference options)
         profiles (prepare-section-profiles reference (:section-patterns options))
         selected-profile-id (:selected-profile-id reference)
         music (when-let [policy (:section-patterns options)]
                 (let [planner (section-patterns/new-planner (:profile reference) policy)]
                   (when (get-in planner [:policy :enabled?]) planner)))
         initial-position (when reference
                            (when-not (and music (or (:profile reference) profiles))
                              (throw (ex-info "A section reference requires an enabled pattern policy and a track profile or catalog" {})))
                            (reference-position/new-state (:provenance reference) (:position-options reference)))
         prepared-waveform (reference-waveform/prepare (:profile reference))
         section-player (when (contains? reference :mpv)
                          (mpv-session/create (:mpv reference) (:profile reference) initial-position))
         _ (lighting-scenes/validate-state! model)
         _ (personalities/validate-state! model)
         _ (lighting/validate! (:settings model))
         _ (retargets/validate-settings! (get-in model [:settings retargets/settings-scope] {}))
         _ (capability-rules/settings (get-in model [:settings capability-rules/settings-scope]))
         _ (group-channels/validate-state! model)
         _ (when (contains? (:settings model) :section-patterns)
             (section-patterns/override-settings (get-in model [:settings :section-patterns])))
         _ (variable-blocks/compile-model model)
         _ (registry/validate-public-query-ids! (get-in model [:settings :studio :public-queries]))
         _ (when-let [config (get-in model [:settings :adaptive-keyframes] (:adaptive-keyframes options))]
             (cadence/settings config))
         _ (when-let [s (get-in model [:settings :spatial])] (spatial/settings s))
         _ (when-let [opts (get-in model [:settings :lighting-capacity])] (capacity/settings opts))
         _ (when-let [opts (get-in model [:settings :controllers])]
             (surface/validate-settings! opts)
             (action-bindings/validate-settings! opts)
             (push-3-animations/validate-settings! opts))
         _ (surface/validate-state! model)
         _ (rig/validate-rig (:rig model))
         _ (venue-fog/validate-saved! model)
         _ (when-let [opts (get-in model [:settings :fog-control])] (fog-control/settings opts))
         _ (doseq [definition (vals (get-in model [:registry :effects]))] (compiler/compile-effect definition))
         fixtures (get-in model [:rig :fixtures])
         patch (render/compile-patch fixtures)
         compiler-context (atom (compiler-context fixtures batch? compute-owner (compile-submit compile-worker)))
         clock (atom {:origin-nanos (System/nanoTime) :time-ms (:time-ms model)})
         runtime-ref (atom nil)
         browser-inputs (observations/create (get options :browser-observations observations/defaults))
         rdm-state (rdm/session-state)
         midi-executable (get options :core-midi-bridge (System/getenv "TOLGLOW_MIDI_BRIDGE"))
         midi-provider (when (and (some? midi-executable) (not= "" midi-executable))
                         (core-midi/provider midi-executable))
         sync-options (cond-> (assoc (:sync-options options {}) :now-ms #(clock-time clock))
                        (and midi-provider (not (contains? (:sync-options options) :midi-factory)))
                        (assoc :midi-factory (partial core-midi/clock-transport (:transport midi-provider))))
         owned (connections/create model (-> (select-keys options [:agent-options :fixture-options :sensor-options :credential-store :credential-path])
                                             (assoc :repl-options (assoc (:repl-options options {}) :runtime-supplier #(deref runtime-ref)))
                                             (assoc :audio-options (assoc (:audio-options options {}) :now-ms #(clock-time clock)))
                                             (assoc :sync-options sync-options)
                                             (assoc :reactive-options (:reactive-options options)
                                                    :register-reactive! #(-> % reactive-clock/register! effect-faults/register!
                                                                             effect-keyframes/register! block-trace/register!
                                                                             (observations/register! browser-inputs)
                                                                             (rdm/register-status! rdm-state) (spatial/register! nil)))))
         worker-pool (try (executor/create {:workers workers :queue-size 64
                                            :timeout-ms (:worker-timeout-ms options 500)})
                          (catch Exception error (connections/close! owned) (throw error)))
         field-sampler (try (spatial-sampling/create (:spatial-sampling options))
                            (catch Exception error
                              (.close ^java.io.Closeable worker-pool)
                              (connections/close! owned)
                              (throw error)))]
     (let [development (try (development/create
                             (when-let [workspace-options (if (contains? options :workspace-options)
                                                            (:workspace-options options) (development/default-options))]
                               (assoc workspace-options :app-agent-options
                                      (assoc (merge (:app-agent-options workspace-options) (:app-agent-options options))
                                             :credential-store (get-in owned [:options :agent-options :credential-store])))))
                            (catch Exception error
                              (.close ^java.io.Closeable field-sampler)
                              (.close ^java.io.Closeable worker-pool)
                              (connections/close! owned)
                              (throw error)))
           publisher (output-scheduler/create
                      (cond-> {}
                        (:send! sink)
                        (assoc :receipt-capacity 256
                               :prepare-output (fn [buffers source]
                                                 (prepare-output @runtime-ref (:output-context source) buffers source))
                               :output-valid-until-ms (fn [source checked-at-ms]
                                                        (fog-deadline/next-cutoff (:safety-state source) checked-at-ms))
                               :prepare-safety-output (fn [buffers source] (prepare-safety-output @runtime-ref buffers source))
                               :send! (fn [buffers id] (present-output! @runtime-ref buffers id)))
                        (:physical-now-ms options) (assoc :now-ms (:physical-now-ms options))))
           runtime-id (str (UUID/randomUUID))
           runtime {:id runtime-id
      :event-admit (get options :event-admit subscribers/admit)
      :event-callbacks (event-callbacks/create
                        (merge {:trusted-source? (get-in options [:reactive-options :trusted-source?] false)}
                               (:event-callback-options options)))
      :effect-logs (effect-faults/create {:log! (:effect-log! options) :log-file (:fault-log-file options)})
      :state (atom {:model (-> model effect-keyframes/without-checkpoints retargets/visit)
                    :keyframes (effect-keyframes/restored model)
                    :output (render/resolve-frame patch [] {:include-values? (not batch?) :compact-values? batch?})
                    :status {}})
      :queue (LinkedBlockingQueue. 256) :cue-release-queue (LinkedBlockingQueue. 256)
      :run-signal-session (atom nil)
      :signal-writes {:pending (atom #{}) :outcomes (atom [])
                      :executor (delay (Executors/newSingleThreadExecutor
                                        (reify ThreadFactory
                                          (newThread [_ task]
                                            (doto (Thread. ^Runnable task "tolglow-signal-save-check")
                                              (.setDaemon true))))))}
      ;; Owner only, under the lock: messages a cycle held back, in order (#784).
      :held-messages (atom [])
      ;; Owner only: the rig a held rig edit is compiling for, and the
      ;; compiler context of one released this cycle (#811).
      :rig-preparation (atom nil) :rig-adoption (atom nil)
      :push-gesture-ends (volatile! {})
      :ingress-order (volatile! 0) :lock (Object.) :running (atom true)
      :venue-fog (atom {}) :fog-deadlines (atom nil)
      :clock clock :sink sink :pause-layer-cache (volatile! nil)
      :adaptive-keyframes (:adaptive-keyframes options) :cue-pad-previews (cue-pads/manager)
      :capture-effect-samples? (:capture-effect-samples? options)
      :recorded-auto-launches (:recorded-auto-launches options)
      :recorded-auto-turns (:recorded-auto-turns options)
      :capture-auto-turns? (or (:capture-auto-turns? options) (some? (:recorded-auto-turns options)))
      :browser-observations browser-inputs
      :observers (atom {}) :response-sample-readers (atom {}) :frame-rate (get options :frame-rate 40)
      :grid-lookahead-frames (or (:grid-lookahead-frames options) 0)
      :publisher publisher :presentation-clock (volatile! 0) :wire-retirement (atom nil)
      ;; Owner only: counts the clock discontinuities that move grid launches,
      ;; every presentation-clock step except a phase nudge (#936).
      :grid-clock (volatile! 0)
      ;; Owner only: pure bindings of the programs the last frame ran (#875).
      :pure-bindings (atom #{})
      :independent-output? (boolean (:independent-output? options))
      :preview-only (preview-only-options (:preview-only options))
      :show-folder (show-folder-options (:show-folder options))
      ;; `start!` fills this in. It is part of the map here so that the REPL
      ;; sessions' `runtime`, captured from this map, reaches the checkpoints.
      :recovery (atom nil)
      ;; The preference ledger's writer (#838); start! opens the per-user one.
      :preference-ledger (when-let [path (:preference-ledger options)] (agent-log-writer/open! (str path)))
      :executor worker-pool :serial-effects? (true? (:serial-effects? options))
      :spatial-sampling field-sampler
      :leases (atom {})
      :audio-returns (duplex/create) :open-audio-returns! (get options :open-audio-returns! duplex/open-java!)
      :variable-plan (volatile! nil) :scene-eligible (atom {}) :scene-plans (volatile! {})
      :personality-views (atom nil)
      :agent-observations (agent-observation/create-store)
      ;; The latest agent decisions and what became of them, for Studio (#853).
      :agent-decisions (atom [])
      :launch-unit-cost launch-unit-cost
      :scene-draft (atom nil) :audition-options (:audition options)
      :audition-worker (delay (java.util.concurrent.Executors/newSingleThreadExecutor
                                (reify java.util.concurrent.ThreadFactory
                                  (newThread [_ task]
                                    (doto (Thread. ^Runnable task "tolglow-room-audition") (.setDaemon true))))))
      :capacity-plan (volatile! nil) :capacity-audio (volatile! nil)
      :audio-input (atom {:epoch (:epoch model) :events [] :features nil :shapes {}})
      :section-patterns music
      :section-player section-player
      :section-reference (when initial-position
                           {:initial initial-position
                            :waveform prepared-waveform
                            :profiles profiles
                            :profile-options (mapv (fn [[id {:keys [label]}]] {:id id :label label}) profiles)
                            :input (atom {:epoch (:epoch model) :position initial-position
                                          :selected-profile-id selected-profile-id
                                          :used-sessions #{(get-in initial-position [:provenance :session-id])}})})
      :sync-input (atom {:epoch (:epoch model) :events []})
      :phrase-capture (atom (new-phrase-capture (get options :phrase-capture {})))
      :live-runs (atom (new-live-runs (get options :live-runs {}) model))
      ;; The cue launcher's last Live setup and pad-clip write (#228).
      :live-launcher (atom {})
      ;; Shared parameter-visualization frames (#625), started by the first view.
      :parameter-frames (delay (parameter-frames/create (merge {:snapshot! #(deref (:state @runtime-ref))}
                                                               (:parameter-frames options))))
      :connections owned :midi-provider midi-provider :devices (atom {}) :device-reconnects (atom {}) :controller-learn (atom {}) :studio-link (atom {}) :push-save (atom nil)
      ;; Studio reconnect of MIDI controller sessions (#928).
      :device-recipes (atom {}) :device-reconnect-state (atom {:connecting #{}}) :push-3-display-defaults (atom nil)
      ;; Session IDs whose ports are opening, outside the device monitor (#1318).
      :device-opening (atom {}) :surface-refusals (atom {}) :development development
      ;; Sessions a restore or epoch change retires close on one serial lane
      ;; per session ID, off the render thread (#226, #905). A lane's thread
      ;; exits once its queue is empty; the monitor wakes stop!'s bounded wait.
      :device-retirement-lanes (atom {:lanes {} :stopped? false})
      :device-retirement-idle (Object.)
      :device-retirement-state (atom (new-device-retirement-state))
      :rdm (rdm/create (merge (:rdm-options options)
                             {:state rdm-state :model! #(get @(:state @runtime-ref) :model)
                              :identity! #(let [runtime @runtime-ref]
                                            {:runtime-id (:id runtime) :expected-epoch (get-in @(:state runtime) [:model :epoch])})
                              :publish! #(submit! @runtime-ref :rdm-update (merge %1 %2))}))
      :response-cache (atom {:responses [] :middleware identity})
      :compute compute-owner :compiler-context compiler-context :batch? batch?
      :flash-guard? (true? (:flash-guard? options))
      ;; false composes every native layer on Afterglow's general path (#908).
      :typed-layers? (:typed-layers? options true)
      :state-migrations (atom {})
      :parameter-precision (atom nil)
      ;; Studio projection sections rebuilt only when their inputs change (#298).
      :projection-memo (atom {})
      :optics-plan (atom (reflections/plan (:rig model)))
      :patch (atom {:fixtures fixtures :compiled patch :retirement (retirement/plan nil nil patch)
                    :brightness-gains (preview/brightness-gains fixtures)})
      :compile (cached-compile compiler-context)
      :compile-worker compile-worker
      :observer-worker (observer-worker options)
      :launch-prep (launch-prep/context options)
      ;; Video sources open on their own thread, outside the lighting frame (#672).
      :video (video-hub/create (:video-options options {}))
      ;; Shader cues render on their own cadence, outside the lighting frame (#673).
      :shader-video (shader-producer/create (:shader-options options {}))
      ;; Notified after every committed frame; projector pages wait on it.
      :video-frame-signal (Object.)
      :video-waiters (java.util.concurrent.atomic.AtomicInteger. 0)
      :video-waiter-cap (:max-video-waiters options default-video-waiters)
      :video-preview-plans (video-sampler/plan-cache 16)
      :video-surface-views (video-preview/surface-cache)}]
       (reset! runtime-ref runtime)
       runtime)))

(defn create-runtime
  "Create an unscheduled show. The CPU backend is the default. Explicit
  :compute-backend :native-gpu acquires one session owned by this show.
  :worker-timeout-ms sets the per-frame effect worker deadline (default 500).
  :timeline-window sets this runtime's initial timeline zoom in bars or phrases.
  :launch-unit-cost supplies measured time per supported agent launch to the
  REPL and Studio forecast. See launch-forecast for its measurement scope.
  :agent-launch-budget {:launches-per-beat n} sets the initial model's
  scheduled agent launch limit. The default is 8. Use :unlimited to disable it.
  :serial-effects? true evaluates effects synchronously on logical ticks.
  :background-compile true compiles the programs of published revisions and
  first launches on an owned worker, off the frame: a revision is adopted,
  by all its instances together, once its programs are ready, and a first
  launch renders from then (`start!` turns it on). The default compiles them
  on the owner before the engine runs, which keeps manual ticks
  deterministic; a function receives each compile task instead.
  :preference-ledger names the tolglow-preference/1 ledger file that
  operator preference presses are appended to (#838); `start!` uses
  preference/default-path unless it is false.
  :typed-layers? false composes every native layer on Afterglow's general
  path instead of its typed colour path, for oracle checks and profiling.
  :flash-guard? true opts this runtime into limiting large luminance rises
  from directly agent-launched cues on its delivered lighting frames.
  :background-observers true folds each committed model into the phrase
  capture and the run record on an owned thread after the frame; the owner
  finishes any fold still waiting before its next cycle, and readers before
  they read (`start!` turns it on).
  :prepare-launches true prepares each quantised launch's targets and
  capability verdict on an owned thread as soon as it is scheduled; admission
  at the beat installs that work when nothing it read has changed, and is
  otherwise unchanged (`start!` turns it on). A function receives each task.
  :grid-lookahead-frames n admits grid launches over the n owner cycles
  before their boundary instead of all in the cycle that reaches it; each
  starts at its boundary and renders as it would have (#918). `start!` uses
  4; 0 (the default here) admits at the boundary.
  :spatial-sampling {:workers n :partitions n :min-fixtures n} bounds the
  workers that sample volume fields on a large patch; {:workers 1} is serial.
  An enabled :section-patterns policy publishes pattern intents from opted-in
  capture at owner boundaries. :section-reference can supply a versioned
  :profile or a show-owned :profiles catalog, plus source :provenance and
  :position-options. Use select-section-profile! for a registered profile and
  attach-section-reference! to reattach a source. Actions require an event
  subscriber."
  ([] (create-runtime {}))
  ([options]
   (let [owner (open-compute! options)]
     (try (configure-runtime owner options)
          (catch Throwable error
            (try (compute/close! owner) (catch Throwable cleanup (.addSuppressed error cleanup)))
            (throw error))))))

(declare ^:private command)

(defn- authored-page-id [id]
  (when (= cue-pages/recent-page-id id)
    (throw (ex-info "Recent cues is a read-only page" {:page-id id})))
  id)

(defn- restart-model [model time-ms]
  (let [configs (mapv :config (remove :owner-instance-id (get-in model [:modulation :controllers])))
        clock (musical-time/frame-clock {:time-ms time-ms :transport (:transport model)})]
    (cond-> (-> model
                subscribers/restart
                retargets/clear
                event-limits/clear
                spatial/clear-session
                ;; A candidate (#667) was drafted from launches the restart ends.
                knob-candidates/restart
                surface/detach-all
                (assoc :composition-runs {} :composition-tokens {} :modulation (modulation/new-state))
                (autopilot/clear-session time-ms command)
                (cond-> (get-in model [:extensions :tolglow.autopilot/hdr-clock])
                  (update :extensions dissoc :tolglow.autopilot/hdr-clock))
                (update :variables dissoc :lighting/autopilot :audio :audio/energy :lighting/activity :lighting/budget :sync :surface-aim)
                (update :responses #(mapv (fn [entry] (assoc entry :enabled? false :state (envelope/initial-state clock))) %)))
      (:auto model) (update :auto assoc :enabled? false :state nil :reasons [])
      (seq configs) (assoc-in [:settings :modulation :saved-controllers] configs)
      (:routing model) (routing/restart time-ms)
      (:sensors model) (update-in [:sensors :sources]
                                #(into {} (map (fn [[id source]]
                                                 [id (-> source (assoc :armed-intent? false)
                                                         (update :state (fn [state] (:state (sensor-core/set-armed state false)))))])) %)))))

(defn effect-group-channels
  "Read the effect mixer projection from one committed show model."
  [runtime]
  (group-channels/projection (:model @(:state runtime))))

(def ^:private manual-priority-ops
  "Operator commands that set a running layer's priority or position."
  #{:instance/set-priority :instance/move-after})

(defn- hold-manual-priority
  "A manual priority or reorder command takes precedence over a waveform bound
  to, or a random controller drawing, that launch's layer priority, as a
  parameter edit does over its source.
  The hold records why, and the operator resumes the waveform explicitly."
  [model result {:keys [op instance-id]}]
  (if (and (manual-priority-ops op)
           (or (get-in model [:instances instance-id :parameter-bindings parameter-sources/priority-param])
               (modulation/priority-targeted? model instance-id)))
    (update-in result [:model :modulation] (fnil modulation/hold (modulation/new-state))
               {:instance-id instance-id :params [parameter-sources/priority-param] :until-beat nil
                :reason :manual-priority})
    result))

(defn- hold-manual-params [model result {:keys [op source instance-id param control-id gesture-id component] :as payload} authority]
  (let [result (hold-manual-priority model result payload)
        owner (when (#{:gesture/sample :gesture/end :gesture/cancel} op)
                [(:operator-id authority) control-id gesture-id])]
    (cond
      (#{:gesture/end :gesture/cancel} op)
      (if (get-in result [:model :modulation])
        (let [commit? (and (= :gesture/end op)
                           (or (nil? component)
                               (not= (edit-history/position (get-in model [:control :edit-history]))
                                     (get-in result [:ack :history-position]))))]
          (update-in result [:model :modulation] modulation/settle-gesture-hold instance-id param owner commit?))
        result)

      (or authority (and (not= :patch (:type source)) (not= :live-playback (:origin source))))
      (reduce (fn [result {:keys [type instance-id param]}]
                (if (and (= :param/changed type)
                         (or (seq (get-in model [:modulation :controllers]))
                             (get-in model [:instances instance-id :parameter-bindings param])))
                  (if owner
                    (update-in result [:model :modulation] (fnil modulation/hold-gesture-param (modulation/new-state))
                               instance-id param owner)
                    (update-in result [:model :modulation] (fnil modulation/hold (modulation/new-state))
                               {:instance-id instance-id :params [param] :until-beat nil}))
                  result))
              result (:events result))

      :else result)))

(def ^:private gesture-ops #{:gesture/begin :gesture/sample :gesture/end :gesture/cancel})

(defn- gesture-ramp-destination [{:keys [edit-target instance-id param]}]
  (cond
    (= control/master-edit-target edit-target) {:target :master}
    instance-id {:target :param :instance-id instance-id :param param}))

(defn- written-destinations
  "The destinations a committed command wrote, from its events: parameters,
  master, show variables and, for an opacity command, instance opacity. A
  :gesture/begin writes nothing but takes its parameter."
  [result {:keys [op action] :as payload}]
  (let [;; A group action reports every system change; only its opacity actions write opacity.
        system-op (if (= :group/apply op) (:op action) op)
        gesture-destination (when (= :gesture/begin op) (gesture-ramp-destination payload))]
    (cond-> (vec (keep (fn [{:keys [type] :as event}]
                         (case type
                           :param/changed {:target :param :instance-id (:instance-id event) :param (:param event)}
                           :master/changed {:target :master}
                           :variable/changed {:target :variable :variable (:variable event)}
                           :instance/system-changed
                           (when (#{:instance/opacity-set :instance/opacity-toggle} system-op)
                             {:target :opacity :instance-id (:instance-id event)})
                           nil))
                       (:events result)))
      gesture-destination (conj gesture-destination))))

(defn- human-write?
  "The human-override rule: a gesture, trusted operator authority or a human
  operator surface (subscribers/human-source?)."
  [{:keys [op source]} authority]
  (boolean (or (some? authority) (gesture-ops op) (subscribers/human-source? source))))

(defn- override-ramps
  "A committed write outside the scheduler cancels running ramps on the same
  destination. Gestures and human surfaces record :human-override; other
  sources (agents, reactive actions) record :superseded. Writers that bypass
  this path are caught by subscribers/advance-ramps from the committed value."
  [result {:keys [op source command-id time-ms] :as envelope} authority]
  (if-not (seq (get-in result [:model :event-subscribers :ramps]))
    result
    (let [destinations (written-destinations result envelope)]
      (if (seq destinations)
        (update result :model subscribers/override destinations
                (if (human-write? envelope authority) :human-override :superseded)
                (cond-> {:op op :command-id command-id}
                  (map? source) (assoc :source (select-keys source [:adapter :session-id :device-id :requested-by])))
                time-ms)
        result))))

(defn- hold-human-writes
  "The same human writes that override a ramp hold their destinations against
  agents (#854): a gesture's begin and samples while it lasts, its end or
  cancel releasing it into the grace, and any other human write for the grace
  alone. The gesture's owner is the one modulation holds use."
  [result {:keys [op source instance-id param control-id gesture-id] :as envelope} authority]
  (if-not (human-holds/starts-hold? source (human-write? envelope authority))
    result
    (let [owner (when (and (gesture-ops op) instance-id) [(:operator-id authority) control-id gesture-id])]
      (case op
        (:gesture/end :gesture/cancel) (cond-> result owner (update :model human-holds/release owner))
        (:gesture/begin :gesture/sample)
        (cond-> result instance-id (update :model #(-> (subscribers/ensure-state %)
                                                       (human-holds/touch [{:target :param :instance-id instance-id :param param}]
                                                                          source owner))))
        (let [destinations (remove #(= :master (:target %)) (written-destinations result envelope))]
          (cond-> result (seq destinations) (update :model #(-> (subscribers/ensure-state %)
                                                                (human-holds/touch destinations source nil)))))))))

(defn- agent-write-destinations
  "The destinations a direct agent command would write: a parameter, an
  instance's opacity or ending, or a show variable. Scheduled writes are
  checked by the scheduler when posted and when due."
  [{:keys [op instance-id param variable]}]
  (case op
    (:param/set :param/nudge) (when instance-id [{:target :param :instance-id instance-id :param param}])
    (:instance/opacity-set :instance/opacity-toggle) (when instance-id [{:target :opacity :instance-id instance-id}])
    (:instance/end :instance/kill :instance/release) (when instance-id [{:target :instance :instance-id instance-id}])
    :variable/set [{:target :variable :variable variable}]
    nil))

(defn- held-refusal
  "The rejected receipt for an agent command a performer's hold refuses."
  [model envelope hold]
  (control/apply-domain-command
   model envelope
   (fn [_ _]
     (throw (ex-info (str "A performer holds " (pr-str (:destination hold))
                          "; agents stay off it until the control is released and its grace ends")
                     {:control/error :human-held :details (human-holds/refusal model hold)})))))

(defn- destination-hold
  "The performer's hold, if any, that refuses these destinations now."
  [model destinations]
  (let [beat (double (get-in model [:transport :beat] 0))]
    (some #(human-holds/holding model % beat) destinations)))

(defn- committed-values [runtime]
  (aim-paths/committed-value-lookup (some-> runtime :state deref :output)))

(defn- requester
  "The source a non-command message speaks for: its :origin, which Studio's
  HTTP routes set, or a map :source. A definition's :source is its EDN text."
  [payload]
  (or (:origin payload) (when (map? (:source payload)) (:source payload))))

(declare ^:private command*)

(defn- command-with-budget
  "Apply an owner command and guard lighting limits bound to cue parameters."
  ([model payload time-ms] (command-with-budget model payload time-ms nil))
  ([model payload time-ms authority]
   (let [result (command* model payload time-ms authority)]
     (budget-policy/guard-result
      model (assoc payload :command-id (or (:command-id payload) (get-in result [:ack :command-id]))) result))))

(defn- command
  "Admit a new owner command with the shared per-bar agent retarget limit."
  ([model payload time-ms] (command model payload time-ms nil))
  ([model payload time-ms authority]
   (command model payload time-ms authority true))
  ([model payload time-ms authority charge-retarget?]
   (let [result (command-with-budget model payload time-ms authority)
         command-id (get-in result [:ack :command-id])
         destination (when (and charge-retarget? (= :accepted (get-in result [:ack :status]))
                                (not (:replayed? result))
                                (#{:param/set :param/nudge} (:op payload))
                                (human-holds/agent-source? (:source payload))
                                (not (human-write? payload authority)))
                       (first (written-destinations result payload)))]
     (if (and destination (subscribers/parameter-retarget? model (:model result) destination knobs/parameter-motion-override?))
       (let [{updated :model :keys [refusal]} (retargets/admit model (:model result) destination)]
         (if refusal
           {:model (retargets/record-refusal model (:source payload) command-id) :events []
            :ack (merge (select-keys model [:show-id :epoch :revision])
                        {:command-id command-id :status :rejected :code :rate-limited
                         :message "Agent parameter retarget limit reached for this bar" :details refusal})}
           (assoc result :model updated)))
       result))))

(defn- command*
  ([model payload time-ms] (command* model payload time-ms nil))
  ([model payload time-ms authority]
   (let [model (cond-> model
                 (and (= :transport/set (:op payload)) (get-in payload [:transport :meter])) human-holds/expire)
         ;; A staged cue's own launch reads the stage's values as it fires (#477).
         payload (cue-staging/prepare-launch model payload)
         previous (get-in model [:control :history (:command-id payload) :command])
         time-ms (or (:time-ms previous) time-ms)
         payload (cond-> (prefabs/prepare-command model payload)
                   (::group-channels/text-addresses? (meta payload))
                   (group-channels/resolve-text-address model previous)
                   ;; A relative edit resolves against the committed value and commits as param/set (#813).
                   (= :param/nudge (:op payload))
                   (as-> p (param-nudge/as-set model p previous)))
         ;; Declarative code may use string identities (generated pages do).
         ;; JSON keyword normalization must still address those existing objects.
         payload (reduce (fn [p [field entries]]
                           (let [id (get p field) s (when (keyword? id) (subs (str id) 1))]
                             (if (and s (not (contains? entries id)) (contains? entries s))
                               (assoc p field s) p))) payload
                         [[:cue-id (get-in model [:registry :cues])]
                          [:page-id (:pages model)]])
         command-id (if (contains? payload :command-id)
                      (:command-id payload)
                      (str (random-uuid)))
         envelope (merge {:command-id command-id
                          :show-id (:show-id model) :epoch (:epoch model)
                          :source {:adapter :studio :session-id "studio"}}
                         payload {:time-ms time-ms})
         operation (:op envelope)
         variation? (variations/operations operation)
         ;; Protected cues check the caller's explicit source before the legacy default.
         owned (operator-owned/refusal model (assoc envelope :source (:source payload)))
         ;; An operator-owned refusal wins over the no-op nudge receipt.
         unchanged-nudge? (and (not owned) (= :param/nudge operation) (::param-nudge/unchanged envelope))
         admit (fn [model]
                 (cond
                   owned {:model model :events []
                          :ack (merge (select-keys model [:show-id :epoch :revision])
                                      {:command-id (:command-id envelope)} owned)}
                   variation? (variations/apply-command model envelope)
                   ;; A nudge as-set could not resolve: rejected with its reason.
                   (= :param/nudge operation)
                   (control/apply-domain-command model envelope param-nudge/refuse!)
                   (group-channels/operation? operation)
                   (control/apply-domain-command model envelope group-channels/apply-operation)
                   (surface/operations operation)
                   (control/apply-domain-command model envelope surface/apply-operation)
                   (subscribers/operations operation)
                   (control/apply-domain-command model envelope subscribers/apply-operation)
                   (= :timeline/zoom operation)
                   (control/apply-domain-command model envelope timeline/apply-zoom)
                   ;; Linked knobs (#666).
                   (knobs/operations operation)
                   (control/apply-domain-command model envelope knobs/apply-operation)
                   ;; Audio-shaped LFOs (#676).
                   (audio-lfo/operations operation)
                   (control/apply-domain-command model envelope audio-lfo/apply-operation)
                   ;; Generated knob candidates (#667).
                   (knob-candidates/operations operation)
                   (control/apply-domain-command model envelope knob-candidates/apply-operation)
                   ;; Knob looks (#547).
                   (knob-presets/operations operation)
                   (control/apply-domain-command model envelope knob-presets/apply-operation)
                   ;; Staged cue launches (#477).
                   (cue-staging/domain-operations operation)
                   (control/apply-domain-command model envelope cue-staging/apply-operation)
                   ;; Operator reactions to agent decisions (#838).
                   (preference/operations operation)
                   (control/apply-domain-command model envelope preference/apply-operation)
                   ;; A launch's run length, set after it started (#1433).
                   (instance-duration/operations operation)
                   (control/apply-domain-command model envelope instance-duration/apply-operation)
                   :else (spatial/apply-command model envelope authority)))
         ;; A gesture takes over a ramped parameter from the ramp's current frame
         ;; value. Its begin writes nothing, so without this the parameter would
         ;; return to the ramp's start value until the first sample.
         destination (when (= :gesture/begin operation) (gesture-ramp-destination envelope))
         held (if (and destination (nil? previous)
                       (seq (get-in model [:event-subscribers :ramps])))
                (subscribers/hold model [destination] time-ms)
                model)
         agent? (human-holds/agent-source? (:source envelope))
         hold (when (and agent? (nil? previous))
                (destination-hold model (agent-write-destinations envelope)))
         admit (if hold (fn [model] (held-refusal model envelope hold)) admit)
         result (if unchanged-nudge?
                  ;; A nudge at a bound changes nothing and commits nothing.
                  {:model model :events [] :ack (param-nudge/unchanged-receipt model envelope)}
                  (let [result (admit held)]
                  ;; A refused gesture leaves the ramp and its destination untouched.
                  (if (or (identical? held model) (= :accepted (get-in result [:ack :status])))
                    result
                    (admit model))))
         accepted? (= :accepted (get-in result [:ack :status]))
         changed? (not= (:revision model) (get-in result [:model :revision]))
         held-change (when (and accepted? changed? agent?)
                       ;; The validated group's events name its actual opacity destinations.
                       ;; Ending a held instance through any command is refused as well.
                       (or (when (= :group/apply operation)
                             (destination-hold model (written-destinations result envelope)))
                           (human-holds/ended-held-instance model (:model result)
                                                           (double (get-in model [:transport :beat] 0)))))]
     (cue-staging/complete-launch
      (cond
       unchanged-nudge? result

       (and accepted? (not changed?))
       (assoc result :replayed? true)

       (and accepted? (= :show/restart (:op payload)) (not= (:epoch model) (get-in result [:model :epoch])))
       (update result :model
               (fn [next-model]
                 (cond-> (restart-model next-model time-ms)
                   (contains? model ::staging/pending)
                   (as-> m (staging/collect (staging/begin m) :control
                                            {:kind :command :id (or (get-in payload [:source :adapter]) :studio)}
                                            (:events result))))))

       held-change (held-refusal model envelope held-change)

       (and accepted? (not variation?))
       (cond-> (-> (hold-manual-params model result payload authority)
                   (override-ramps envelope authority)
                   (hold-human-writes envelope authority))
         ;; Saved cue states (#1436): a human edit auto-saves the cue's state.
         (human-write? envelope authority) (update :model #(variations/record-recent model % envelope)))
       :else result)
      envelope))))

(defn- apply-sensor-result [result time-ms]
  (loop [model (:model result) pending (seq (:commands result)) receipts []]
    (if-let [intent (first pending)]
      (let [applied (command model (assoc intent :command-id (str (UUID/randomUUID))
                                                :epoch (:epoch model) :show-id (:show-id model)) time-ms)
            ack (:ack applied)
            follow (if-let [gesture (:gesture-id intent)]
                     (sensors/acknowledge (:model applied) (get-in intent [:source :device-id]) gesture ack)
                     {:model (:model applied) :commands []})]
        (recur (:model follow) (concat (next pending) (:commands follow))
               (conj receipts (select-keys ack [:status :instance-id :reason :message]))))
      (-> model
          (as-> m (reduce (fn [acc event]
                            (staging/collect acc :sensor {:kind :device :id (or (:device-id event) :sensor)} [event]))
                          m (:events result)))
          (assoc-in [:variables :sensors :events] (vec (take-last 64 (:events result))))
          (assoc-in [:variables :sensors :receipts] (vec (take-last 64 receipts)))))))

(defn- advance-sensors! [runtime model time-ms]
  (if (seq (get-in model [:sensors :sources]))
    (apply-sensor-result (sensors/advance! (connections/sensors (:connections runtime)) model
                                         (musical-time/frame-clock {:time-ms time-ms :transport (:transport model)})) time-ms)
    model))

(declare ^:private auto-plans)

(defn- edit-scoped-settings [model scope values device-id]
  (let [current (get-in model [:settings scope] {})]
    (cond
      (= scope :spatial) (spatial/edit-settings current values)
      (= scope capability-rules/settings-scope)
      (capability-rules/edit-settings (get-in model [:settings scope]) values)
      (and (= scope :expressive) device-id)
      (let [id (or (some #(when (= (keyword %) (keyword device-id)) %) (keys (:devices current)))
                   (keyword device-id))]
        (assoc-in current [:devices id] values))
      :else (lighting/edit-settings scope current values))))

(defn- sensor-edit [model]
  (let [updated (update model :revision inc)]
    {:model updated :ack {:status :accepted :revision (:revision updated)}}))

(defn- apply-composition-append [model {:keys [macro-id cue-id command-id base-revision cell] :as request}]
  (let [epoch (:epoch model)
        history (get-in model [:extensions ::composition-append])
        {:keys [floor receipts] :or {floor 0 receipts []}} (when (= epoch (:epoch history)) history)
        intent (select-keys request [:macro-id :cue-id :base-revision :cell])
        previous (some #(when (= command-id (:command-id %)) %) receipts)]
    (when-not (and (string? command-id) (not (str/blank? command-id)) (<= (count command-id) 256)
                   (integer? base-revision) (<= 0 base-revision (:revision model)))
      (throw (ex-info "Macro append needs a command ID and a valid base revision" {})))
    (if previous
      (if (= intent (:intent previous))
        {:model model :ack (:ack previous) :replayed? true}
        (throw (ex-info "Macro append command ID was already used with different data" {:command-id command-id})))
      (let [{:keys [page-id x y]} cell]
        (when (< base-revision floor)
          (throw (ex-info "Macro append is too old to confirm. Review the saved slots before starting a new append." {})))
        (when (and (contains? request :cell) (not= cue-id (get-in model [:pages page-id :cells [x y]])))
          (throw (ex-info "The cue cell changed. Open its actions again." {:cell cell})))
        (let [updated (composition/append-macro-cue model macro-id cue-id)
              ack {:status :accepted :command-id command-id :macro-id macro-id :revision (:revision updated)}
              receipts (conj receipts {:command-id command-id :intent intent :ack ack})
              evicted (when (> (count receipts) 128) (first receipts))]
          {:model (assoc-in updated [:extensions ::composition-append]
                            {:epoch epoch :floor (if evicted (get-in evicted [:ack :revision]) floor)
                             :receipts (if evicted (subvec receipts 1) receipts)})
           :ack ack})))))

(defn- cue-clock-identity
  "The clock a pending grid launch or scheduled Room apply belongs to. A seek,
  loop or source change replaces it; a phase nudge does not (#936)."
  [runtime {:keys [show-id epoch transport]}]
  [show-id epoch (:source transport) (:source-epoch transport)
   (:source-selection-epoch transport) @(:grid-clock runtime)])

(defn- device-gesture-terminal? [payload {::keys [push-source x-touch-source]}]
  (and (#{:gesture/end :gesture/cancel} (:op payload))
       (let [source (case (get-in payload [:source :adapter])
                      (:push-2 :push-3) push-source
                      :x-touch x-touch-source
                      nil)]
         (and (:session-id source) (= source (:source payload))))))

(defn- device-gesture-key [{:keys [control-id gesture-id edit-target stage-id] :as payload} {:keys [operator-id]}]
  [(or edit-target (if stage-id (cue-staging/gesture-target payload) (edit-history/gesture-target payload)))
   operator-id control-id gesture-id])

(defn- open-device-gesture [model [target actor control-id gesture-id]]
  (let [gesture (get-in model [:control :edit-history :open target])]
    (when (and gesture (= [actor control-id gesture-id] ((juxt :actor :control-id :gesture-id) gesture)))
      gesture)))

(defn- dispatch-push-pad-edit [runtime model payload time-ms {:keys [operator-id] ::keys [push-source] :as authority}]
  (let [vector? (= :history/set-vector (:op payload))
        color? (and vector? (contains? payload :color-pad-basis))
        session-id (:session-id push-source)
        trusted? (and (= :push-3 (:adapter push-source)) (= push-source (:source payload))
                      operator-id (= operator-id (get-in @(:devices runtime) [session-id ::pad-overlay-operator])))
        cached (get-in model [:control :history (:command-id payload)])
        failure (cond
                  (not trusted?) [:operator-required "A pad edit needs its connected Push 3 session"]
                  cached nil
                  color? (when-not (push-color/admissible? model payload)
                           [:stale-color-pad "The color or gradient draft no longer matches the current cue"])
                  vector? (when-not (push-xyz/admissible? model payload)
                            [:stale-xyz-pad "The XYZ draft no longer matches the current cue"])
                  (not (push-variations/admissible-ratio-pad-sample? model payload))
                  [:stale-ratio-pad "The shown ratio pad no longer matches the current cue"])]
    (if-let [[code message] failure]
      {:model model :events [] :ack {:status :rejected :command-id (:command-id payload) :code code :message message}}
      (command model payload time-ms authority))))

(def ^:private audition-state-keys
  [:keyframes :variable-observation :spatial-cache :hdr-scope :autopilot-cache :lighting-history
   :parameter-samples :modulation-view :preview-hdr :reload-waits])

(defn- audition-caches
  "Private render resources. The audition compiles for the CPU in its own
  cache and never reads or resets live caches, compute or GPU state, the
  effect worker pool or the spatial sampling pool."
  [runtime model]
  (let [context (atom (compiler-context (get-in model [:rig :fixtures]) (:batch? runtime) nil nil))]
    {:patch (atom nil) :capacity-plan (volatile! nil) :pause-layer-cache (volatile! nil)
     :response-cache (atom {:responses [] :middleware identity})
     :variable-plan (volatile! nil) :scene-plans (volatile! {})
     :optics-plan (atom (reflections/plan (:rig model)))
     :compiler-context context :compile (cached-compile context) :compile-worker nil
     :rig-preparation (atom nil) :rig-adoption (atom nil)
     :pure-bindings (atom #{})
     :state-migrations (atom {})
     :compute nil :executor nil :spatial-sampling nil}))

(defn- begin-audition
  "Start a private timeline from the committed frame state. Its first frame
  renders the staged model with the live frame's previous state, as the live
  show would after applying the draft at the staging time. :timeline names
  this timeline: a retune replaces the draft but keeps the timeline, so the
  worker and the owner's clock steps follow it rather than the draft."
  [runtime draft]
  (let [before @(:state runtime)]
    {:draft draft :timeline (Object.) :caches (audition-caches runtime (:model draft)) :next-model (:model draft)
     :frame (assoc (select-keys before audition-state-keys)
                   :model (:model before)
                   ;; Response smoothing seeds from the previous packets. Copy them so the
                   ;; audition never shares a buffer owned by live output.
                   :output (-> (:output before)
                               (dissoc :fog-demands :fog-control)
                               (update :universes update-vals #(aclone ^bytes %))))}))

(defn- draft-state
  "The owner's draft view for this cycle. Edits commit after the frame commits."
  [runtime]
  (or (::draft-view runtime) (:scene-draft runtime)))

(defn- scene-draft-command
  "Owner admission for Room drafts. Stage and discard change only owner draft
  state. Apply commits through one command transaction, now or at a grid
  boundary on the show transport."
  [runtime model payload time-ms]
  (let [command (merge {:command-id (str (UUID/randomUUID)) :show-id (:show-id model) :epoch (:epoch model)
                        :source {:adapter :studio :session-id "studio"}}
                       payload {:time-ms time-ms})
        {:keys [command-id draft-id op]} command
        state (draft-state runtime)
        {:keys [draft pending-apply]} @state
        reply (fn [status details]
                {:model model
                 :ack (merge (select-keys model [:show-id :epoch :revision])
                             {:status status :command-id command-id} details)})
        reject (fn [code message] (reply :rejected {:code code :message message}))
        cached (get-in model [:control :history command-id])]
    (cond
      (not= [(:show-id model) (:epoch model)] [(:show-id command) (:epoch command)])
      (reject :stale-epoch "The draft command belongs to another show session")

      ;; The draft is gone once applied, so a retry is answered from its receipt.
      (and cached (= op :scene-draft/apply))
      (let [intent #(select-keys % [:op :draft-id :expected-draft-revision])]
        (if (= (intent command) (intent (:command cached)))
          {:model model :ack (:ack cached) :replayed? true}
          (reject :command-id-conflict "Command ID reused with different data")))

      (and pending-apply (= command-id (get-in pending-apply [:command :command-id])))
      (reply :scheduled (merge (select-keys pending-apply [:due-beat :grid]) {:draft-id (:id draft) :duplicate? true}))

      (and pending-apply (not= op :scene-draft/discard))
      (reject :apply-pending "The draft is already scheduled to apply; discard it to cancel")

      (= op :scene-draft/stage)
      (let [{:keys [ack] staged :draft} (scene-draft/stage model draft command time-ms)]
        (when staged (reset! state (begin-audition runtime staged)))
        {:model model :ack (assoc ack :command-id command-id)})

      (nil? draft) (reject :no-draft "No Room draft is staged")

      (not= draft-id (:id draft)) (reject :wrong-draft "Another Room draft is staged")

      (= op :scene-draft/discard)
      (do (reset! state nil)
          (reply :accepted {:draft-id draft-id :draft-revision (:revision draft) :discarded? true
                            :cancelled-apply (get-in pending-apply [:command :command-id])}))

      (not= (:expected-draft-revision command) (:revision draft))
      (reject :stale-draft "The draft changed before application")

      (and (some? (:grid command)) (not= :off (:grid command)))
      (try
        (let [beat (get-in model [:transport :beat])
              due-beat (scene-draft/grid-boundary (:grid command) (:transport model))
              pending {:command (dissoc command :grid :time-ms) :grid (:grid command) :due-beat due-beat
                       :clock (cue-clock-identity runtime model) :last-beat beat
                       :requested-at {:time-ms time-ms :beat beat}}]
          (swap! state assoc :pending-apply pending)
          (reply :scheduled {:draft-id draft-id :draft-revision (:revision draft) :due-beat due-beat :grid (:grid command)}))
        (catch clojure.lang.ExceptionInfo error
          (reject (:code (ex-data error) :invalid-grid) (ex-message error))))

      :else
      (let [result (scene-draft/apply-draft model draft (dissoc command :grid))]
        (when (= :accepted (get-in result [:ack :status]))
          (reset! state {:last-outcome (assoc (select-keys (:ack result) [:command-id :revision :draft-id :draft-revision])
                                              :status :applied :time-ms time-ms)}))
        result))))

(defn- retunable?
  "True when a candidate audition at a new value can keep its private timeline:
  the same candidate on the same committed show, with nothing stale or failed."
  [model {:keys [draft retune error stale]} candidate]
  (and draft retune (not error) (not stale)
       (= knob-candidates/draft-id (:id draft))
       (= (:revision model) (get-in draft [:base :revision]))
       (= (:epoch model) (get-in draft [:base :epoch]))
       (= candidate (:candidate retune))
       (nil? (scene-draft/changed-dependency model draft))))

(defn- stage-candidate-audition
  "Stage the model's knob candidate (#667) in the Room at knob value: an
  audition-only draft whose private show has the candidate's links resolved and
  written in. Returns the staging receipt.

  Sweeping the value coalesces: while the candidate and the committed show are
  unchanged since staging, a new value bumps the draft revision and queues a
  retune that the audition worker writes into its running private model before
  its next frame. The private compile caches and timeline are kept, instead of
  copying the show and recompiling on every encoder step. Another candidate, an
  edit or any committed live change stages a fresh private copy. A retune is
  data (the candidate, the value and a sequence number), which the worker
  resolves with `knob-candidates/audition-model`."
  [runtime model value time-ms]
  (let [state (draft-state runtime)
        {:keys [draft retune] :as current} @state
        candidate (knob-candidates/candidate model)
        preview (knob-candidates/preview candidate value)]
    (if (retunable? model current candidate)
      (let [revision (inc (:revision draft))]
        (swap! state assoc
               :draft (assoc draft :revision revision :preview preview)
               :retune {:seq (inc (:seq retune)) :candidate candidate :value (double value)})
        (merge (select-keys (:base draft) [:show-id :epoch :revision])
               {:status :accepted :draft-id (:id draft) :draft-revision revision :retuned? true}))
      (let [{:keys [ack] staged :draft}
            (scene-draft/stage-preview model draft {:draft-id knob-candidates/draft-id :preview preview} time-ms
                                       #(knob-candidates/audition-model % candidate value))]
        (when staged
          (reset! state (assoc (begin-audition runtime staged)
                               :retune {:seq 0 :candidate candidate :value (double value)} :retuned 0)))
        ack))))

(def translation-draft-id
  "Room draft ID of a cross-rig translation audition (#889)."
  "translation")

(def ^:private translated-keys
  "What a translation replaces in the private copy: the target rig and the
  translated definitions, pages and settings. Running instances are not
  carried; the audition launches the cues it was asked for."
  [:rig :registry :pages :variables :waveforms :settings :extensions])

(defn- translation-audition
  "Owner admission for a :translation-audition message (#889), which only
  tolglow.rig.translation-review submits, with a show it translated off the
  owner. :stage auditions that show as an audition-only Room draft on its own
  rig, with :cue-ids launched in it; :discard drops it. Neither changes the
  show model, and live output keeps the committed frame. The draft can never
  be applied: a translation is applied as a new show document."
  [runtime model {:keys [op cue-ids preview source review-id passage] translated :model} time-ms]
  (let [state (draft-state runtime)
        {:keys [draft pending-apply]} @state
        reply (fn [status details]
                {:model model :ack (merge (select-keys model [:show-id :epoch :revision]) {:status status} details)})
        reject (fn [code message] (reply :rejected {:code code :message message}))]
    (cond
      (and draft (not= translation-draft-id (:id draft)))
      (reject :draft-active "Discard the current Room draft first")

      pending-apply (reject :apply-pending "A Room draft is scheduled to apply")

      ;; A review ends only its own audition.
      (= :discard op)
      (let [own? (and draft (= review-id (get-in draft [:preview :review-id])))]
        (when own? (reset! state nil))
        (reply :accepted {:draft-id translation-draft-id :discarded? (boolean own?)}))

      (not (and (= :stage op) (map? translated) (map? (:rig translated))))
      (reject :invalid-audition "A translation audition needs the translated show")

      :else
      (let [launch (fn [m cue-id]
                     (let [{m' :model ack :ack}
                           (command m {:op :cue/launch :cue-id cue-id :launch {:mode :persistent}
                                       :command-id (str "translation-audition:" (name cue-id))
                                       :source (or source {:adapter :studio})}
                                    time-ms nil)]
                       (if (= :rejected (:status ack))
                         (throw (ex-info (str "Cue " (name cue-id) " cannot launch on the target rig")
                                         {:code :audition-launch-refused :cue-id cue-id :refusal ack}))
                         m')))
            {:keys [ack] staged :draft}
            (scene-draft/stage-preview model draft {:draft-id translation-draft-id :preview preview} time-ms
                                       #(reduce launch (-> % (merge (select-keys translated translated-keys))
                                                           ;; Runs and modulation name source instances.
                                                           (assoc :instances {} :composition-runs {} :composition-tokens {}
                                                                  :modulation (modulation/new-state)))
                                                cue-ids))]
        (when staged
          ;; The live frame's state belongs to another rig: the private
          ;; timeline starts from an empty frame of the target rig.
          (reset! state (cond-> (assoc (begin-audition runtime staged) :frame {:model (:model staged)})
                          ;; A recorded passage replays on the private timeline from this beat.
                          passage (assoc :passage (-> (passage-audition/start passage (get-in model [:transport :beat] 0.0))
                                                      (assoc :source (or source {:adapter :studio})))))))
        {:model model :ack ack}))))

(defn- knob-candidate-audition
  "Owner admission for :knob-candidate/audition. Like a Room stage it leaves the
  show model untouched; the candidate's preview replaces the Room's frame."
  [runtime model payload time-ms]
  (let [{:keys [command-id value]} (merge {:command-id (str (UUID/randomUUID))} payload)
        reply (fn [status details]
                {:model model :ack (merge (select-keys model [:show-id :epoch :revision])
                                          {:status status :command-id command-id} details)})
        reject (fn [code message] (reply :rejected {:code code :message message}))]
    (cond
      (not= [(:show-id model) (:epoch model)]
            [(:show-id payload (:show-id model)) (:epoch payload (:epoch model))])
      (reject :stale-epoch "The audition belongs to another show session")
      (and (contains? payload :expected-revision) (not= (:expected-revision payload) (:revision model)))
      (reject :stale-revision "Show revision changed")
      (nil? (knob-candidates/candidate model)) (reject :no-candidate "Generate a candidate first")
      (not (and (number? value) (Double/isFinite (double value)) (<= 0 value 1)))
      (reject :invalid-value "An audition value is between 0 and 1")
      ;; A cue release (not a restart, which drops the candidate) can leave every
      ;; destination without a launch; the Room would show nothing of the knob.
      (not (knob-candidates/running-destinations? model (knob-candidates/candidate model)))
      (reject :no-running-cues "None of the candidate's cues is running; launch them or generate again")
      :else (let [ack (stage-candidate-audition runtime model value time-ms)]
              {:model model :ack (merge ack {:command-id command-id}
                                        (when (= :accepted (:status ack))
                                          {:value (double value)
                                           :candidate-id (:id (knob-candidates/candidate model))}))}))))

(defn- follow-candidate-audition!
  "After a candidate command, keep a running candidate audition on the current
  candidate at its knob value, or end it when no candidate remains."
  [runtime result time-ms]
  (let [state (draft-state runtime)
        {:keys [draft]} @state
        model (:model result)]
    (when (and (= :accepted (get-in result [:ack :status])) (= knob-candidates/draft-id (:id draft)))
      (if (knob-candidates/candidate model)
        (stage-candidate-audition runtime model (get-in draft [:preview :value] 0.5) time-ms)
        (reset! state nil)))
    result))

(def ^:private plan-edit-markers
  "Request keys only :auto-plan may set."
  [:continue? :plan-delta])

(def ^:private auto-envelope-keys
  "Request keys that say when and for whom an auto configure applies, not how
  auto mode plays."
  [:expected-epoch :runtime-id :at :event-id :label :command-id :source :suggestion])

(defn- auto-request
  "The config an auto request installs on model, checked against the show:
  {:config .. :enabled? ..}. Studio's start and stop keep a plan authored at
  the REPL (#217). Throws when an enabled config is invalid or names a page or
  cue the show does not have."
  [model request]
  (let [enabled? (true? (:enabled? request))
        requested (policy/normalize-config (dissoc request :enabled? :seed :keep-plan? :suggestion :continue? :plan-delta))
        config (cond
                 ;; A plan edit waiting on its line carries only what it changes, applied to the
                 ;; config current when it is checked or installed (#217).
                 (contains? request :plan-delta)
                 (policy/with-plan (get-in model [:auto :config] {}) (policy/normalize-plan (:plan-delta request)))
                 (:keep-plan? request) (policy/keep-plan (get-in model [:auto :config]) requested enabled?)
                 :else requested)]
    (when enabled?
      ;; Section scopes are checked here too, not first when a section begins.
      (when-let [{:keys [path message]} (first (concat (policy/validate-references model config)
                                                       (policy/validate-config config)))]
        (throw (ex-info (str "Invalid auto config: " message (when (seq path) (str " at " (pr-str path))))
                        {:config config}))))
    {:config config :enabled? enabled?}))

(defn- auto-provenance
  "The agent session an auto request came from, kept as [:auto :configured-by]
  so the policy's later launches answer to a bound budget limit as that agent
  would (#901); nil for the operator, Studio and the REPL."
  [source]
  (when (budget-policy/agent-source? source) (select-keys source [:adapter :session-id])))

(defn- configure-auto
  "Install an auto request now: end the looks the previous session still
  owns, then start a new session named owner-id, configured by source.
  Returns the model with the installed :config, :enabled? and :state."
  [model request time-ms owner-id replay-session source]
  (let [{:keys [config enabled?]} (auto-request model request)
        prior-mark (get-in model [:auto :configured-by])
        old-state (get-in model [:auto :state])
        model (if old-state
                (reduce (fn [m c] (:model (command m c time-ms))) model
                        (:commands (policy/stop-plan model old-state time-ms)))
                model)
        state (when enabled?
                (cond-> (policy/initial-state (:seed request 0) time-ms owner-id)
                  replay-session (assoc ::policy/replay-session replay-session)))]
    {:config config :enabled? enabled? :state state
     :model (assoc model :auto (cond-> {:enabled? enabled? :config config :state state}
                                 ;; The mark follows the plan: Start/Stop with :keep-plan? keeps
                                 ;; an agent's plan, so it keeps the agent's mark too.
                                 (or (auto-provenance source) (when (:keep-plan? request) prior-mark))
                                 (assoc :configured-by (or (auto-provenance source) prior-mark))
                                 ;; Settings another build wrote travel with a kept plan.
                                 (and (:keep-plan? request) (get-in model [:auto :unrecognized]))
                                 (assoc :unrecognized (get-in model [:auto :unrecognized]))))}))

(defn- continue-auto
  "Install config on the running auto session, for a plan edit (#217). The
  session keeps its owner, decision count, random stream, timers and owned
  looks, so the edit never replays the plan's opening; the plan edit count
  in the session's basis moves on. A current section the new plan no longer
  has plays out its line under the base settings, then the next section is
  chosen. A plan edit by an agent marks the session as configured by it;
  an operator's edit leaves an agent's mark, since the agent's plan still
  shapes what the policy launches."
  [model config source]
  (cond-> (-> model (assoc-in [:auto :config] config)
              (update-in [:auto :state :plan-edits] (fnil inc 0)))
    (empty? (:sections config)) (update-in [:auto :state] dissoc :section)
    (auto-provenance source) (assoc-in [:auto :configured-by] (auto-provenance source))))

(defn- auto-timing
  "Scheduler timing for an auto request's :at: a zero-based position
  {:bar n :beat n :phrase n}, or :next-bar, :next-phrase or :next-section
  (the end of the auto section now playing). JSON sends the words as text."
  [model at]
  (let [at (if (string? at) (keyword at) at)]
    (cond
      (map? at) {:at at}
      (= :next-bar at) {:grid {:bars 1}}
      (= :next-phrase at) {:grid {:phrases 1}}
      (= :next-section at)
      (let [{:keys [started-at duration]} (get-in model [:auto :state :section :timer])
            beat (get-in model [:transport :beat] 0)]
        (if (and (get-in model [:auto :enabled?]) (number? started-at) (= :beats (:unit duration)))
          ;; Relative, as the section timer is: a seek or loop moves both by
          ;; the same offset and a stop holds both.
          {:in {:beats (max 0 (- (+ started-at (:value duration)) beat))}}
          (throw (ex-info "No auto section is playing, so there is no section line; choose a bar or phrase line" {}))))
      :else
      (throw (ex-info "Auto :at is a zero-based position {:bar n :beat n :phrase n} or :next-bar, :next-phrase or :next-section"
                      {:at at})))))

(defn- late-position
  "Operator policy for a position that has already passed (#767): less than
  one bar late, the change applies now and is marked late by that many beats;
  a bar or more late it is refused. Returns the timing to post."
  [model timing]
  (let [beat (get-in model [:transport :beat] 0)
        meter (get-in model [:transport :meter])
        due (when (contains? timing :at) (subscribers/position-beat (:at timing) meter))
        late (when (and due (< due beat)) (- beat due))
        bar (:beats-per-bar (musical-time/normalize-meter meter))]
    (cond
      (nil? late) timing
      (< late bar) {:late-beats (double late)}
      :else (throw (ex-info (str "Position " (pr-str (:at timing)) " (beat " (double due) ") has already passed by "
                                 (double late) " beats, a bar or more; the transport is at beat " (double beat)
                                 ". Positions are zero-based: {:bar 0} is the first bar.")
                            {:due-beat due :beat beat})))))

(defn- auto-event
  "The :auto/configure event that carries request to its line. The request is
  checked now against the current show and again when it applies."
  [model request at label]
  (auto-request model request)
  (when (and (map? at) (not (and (seq at) (every? #{:beat :bar :phrase} (keys at))
                                 (every? #(and (number? %) (Double/isFinite (double %)) (not (neg? %))) (vals at)))))
    (throw (ex-info "A musical position needs nonnegative :beat, :bar and/or :phrase coordinates" {:at at})))
  (merge {:op :auto/configure :request request
          :label (or label (if (true? (:enabled? request)) "Auto configure" "Stop auto"))}
         (late-position model (auto-timing model at))))

(defn- auto-due-beat
  "The transport beat an :auto/configure event falls due: now for a change
  marked late, else its timing from the current beat."
  [model event]
  (let [beat (get-in model [:transport :beat] 0)]
    (if (:late-beats event) (double beat)
      (first (subscribers/step-due event beat beat (get-in model [:transport :meter]))))))

(defn- scheduled-auto-suggestion-refusal [model given event]
  (when (some? given)
    (or (suggestion/refusal model given)
        (suggestion/refusal model given {:due-beat (auto-due-beat model event)}))))

(defn- schedule-auto
  "Post an auto request with :at on the beat scheduler. It applies on the
  first frame at or after its line, before the planner decides on that frame,
  so the previous settings make no decision on the line and the new ones none
  before it. The receipt names the event and its due beat."
  [model payload time-ms]
  (let [request (apply dissoc payload auto-envelope-keys)
        event (cond-> (auto-event model request (:at payload) (:label payload))
                (:event-id payload) (assoc :id (:event-id payload))
                ;; An agent's suggestion rides with the change and is checked again when it falls due (#670).
                (:suggestion payload) (assoc-in [:request :suggestion] (:suggestion payload)))
        source (if (map? (:source payload)) (:source payload) {:adapter :repl :session-id "repl"})]
    (if-let [refused (scheduled-auto-suggestion-refusal model (:suggestion payload) event)]
      {:model model :ack (suggestion/refusal-ack refused (:command-id payload) model)}
      (update (command model {:op :schedule/post :events [event] :source source
                              :command-id (or (:command-id payload) (str "auto/" (UUID/randomUUID)))}
                       time-ms)
              :ack #(cond-> (assoc % :scheduled? true)
                      (:late-beats event) (assoc :late? true :late-beats (:late-beats event)))))))

(defn- prepare-auto-events
  "Check and normalize the :auto/configure events of a schedule post the way
  schedule-auto does, so a post through schedule_events cannot hold a config
  the show would refuse and meets the same late policy: a position passed by
  less than a bar applies at once, marked late; a bar or more is refused.
  Only that policy marks an event late; a post that supplies the marker is
  refused."
  [model payload]
  (if-not (and (= :schedule/post (:op payload)) (vector? (:events payload)))
    payload
    (update payload :events
            (partial mapv (fn [event]
                            (if (and (map? event) (#{:auto/configure "auto/configure"} (:op event)))
                              (let [request (:request event)]
                                (when-not (map? request)
                                  (throw (ex-info "An auto/configure event needs a request map" {})))
                                (when (or (contains? event :late-beats) (contains? event :late?))
                                  (throw (ex-info "Only the show's late policy marks an auto change late" {})))
                                (when (some #(contains? request %) plan-edit-markers)
                                  (throw (ex-info "Only an :auto-plan edit marks a plan edit" {})))
                                (auto-request model request)
                                (let [prepared (cond-> (assoc event :request (cond-> (policy/normalize-config (dissoc request :suggestion))
                                                                                (:suggestion request) (assoc :suggestion (:suggestion request)))
                                                              :op :auto/configure)
                                                 (map? (:at event))
                                                 (as-> e (merge (dissoc e :at) (late-position model {:at (:at e)}))))]
                                  (when-let [refused (scheduled-auto-suggestion-refusal model (:suggestion request) prepared)]
                                    (throw (ex-info (:message refused) (assoc (dissoc refused :message :code) :control/error (:code refused)))))
                                  prepared))
                              event))))))

(defn- trial-auto-plan
  "Plan one decision with the config and session just installed on model and
  throw if the planner fails, so a config it cannot run is refused before it
  is committed. Returns the planned {:state :commands :reasons}, or nil when
  auto is off; an immediate configure discards it, a due change commits it."
  [runtime model time-ms]
  (when (get-in model [:auto :enabled?])
    (let [fixtures (get-in model [:rig :fixtures])
          ;; An earlier queued rig edit may still be provisional. Validation
          ;; can reuse a matching cache without changing the output patch.
          plans (if (and runtime (= fixtures (:fixtures @(:patch runtime))))
                  (auto-plans runtime fixtures)
                  (select-keys runtime [:recorded-auto-launches :recorded-auto-turns]))]
      (policy/advance (assoc model :fixtures fixtures) (get-in model [:auto :config]) (get-in model [:auto :state])
                      time-ms plans))))

(declare ^:private advance-auto-plan)

(defn- scheduled-auto-configure
  "The owner's handler for a due :auto/configure step (#767). It installs the
  request through the same path as an immediate configure, checked against
  the show as it is now, and commits the new session's first decision on
  this frame, so the planner plans once (advance-auto then finds that
  decision's interval running). A request refused, by validation or by the
  planner, is rejected and recorded in the schedule's recent outcomes,
  leaving auto mode and its looks as they were. The step's command ID names
  the new session, so a replay is deterministic."
  [runtime model {:keys [request command-id time-ms ::subscribers/auto-post] :as step}]
  (when-let [refused (suggestion/refusal model (:suggestion request))]
    (throw (ex-info (:message refused) {:control/error suggestion/code})))
  (try
    (if (:continue? request)
      ;; A plan edit on its line (#217) goes on with the running session; it never starts auto.
      (let [{:keys [config]} (auto-request model request)]
        (if (get-in model [:auto :enabled?])
          (let [model (continue-auto model config (:source step))]
            (trial-auto-plan runtime model time-ms)
            {:model model :events [] :result {:enabled? true :plan-edit? true}})
          {:model (cond-> (assoc-in model [:auto :config] config)
                    (auto-provenance (:source step)) (assoc-in [:auto :configured-by] (auto-provenance (:source step))))
           :events [] :result {:enabled? false :plan-edit? true}}))
      (let [replay-session (when auto-post [:schedule (:command-id auto-post) (:event-id auto-post)])
            {:keys [model enabled?]} (configure-auto model request time-ms command-id replay-session (:source step))
            planned (trial-auto-plan runtime model time-ms)
            model (if planned (advance-auto-plan runtime model time-ms planned) model)]
        {:model model :events [] :result {:enabled? enabled?}}))
    (catch InterruptedException error
      (.interrupt (Thread/currentThread))
      (throw error))
    (catch Exception error
      (throw (ex-info (str (or (.getMessage error) (.getName (class error))))
                      {:control/error :invalid-auto-config})))))

(declare patch! capacity-plan!)

(defn- scheduler-host
  "Host operations the beat scheduler applies through the show owner."
  [runtime]
  {:auto/configure #(scheduled-auto-configure runtime %1 %2)
   :parameter-motion-override? knobs/parameter-motion-override?
   :capture-auto-turns? (:capture-auto-turns? runtime)
   ;; A scheduled budget guard (#645): heads lit in the last committed frame
   ;; plus every head the launches write light to (policy/lit-bound).
   :forecast-lit (fn [model launches _]
                   ;; No committed frame, or one rendered for another rig: no bound.
                   (let [fixtures (get-in model [:rig :fixtures])
                         {committed :model output :output} @(:state runtime)
                         universes (:universes output)]
                     (when (and (seq universes) (= fixtures (get-in committed [:rig :fixtures])))
                       (let [meter (capacity-plan! runtime (patch! runtime fixtures))]
                         (policy/lit-bound model launches (policy/emitting-heads meter universes)
                                           (set (keys (:writers-by-head meter))))))))})

(def ^:private edit-history-ops
  #{:gesture/begin :gesture/sample :gesture/end :gesture/cancel :history/undo :history/redo :history/select})

(defn- trusted-mixer-gesture? [{:keys [op source edit-target temporary?] :as payload}
                              {:keys [operator-id] ::keys [x-touch-source]}]
  (and operator-id (= :x-touch (:adapter x-touch-source)) (:session-id x-touch-source)
       (= source x-touch-source) (gesture-ops op) (operator-levels/target? edit-target)
       (not temporary?) (not (contains? payload :stage-id))))

(defn- admit-gesture
  "A gesture naming a staged cue (#477) goes through the stage's history
  target; any other through the ordinary reducer."
  [model payload time-ms authority]
  (if (cue-staging/routes? payload)
    (cue-staging/route (cue-staging/refresh model) payload #(command %1 %2 time-ms authority))
    (command model payload time-ms authority)))

(defn- finish-device-gesture [model {:keys [final-sample command-id] :as payload} time-ms authority]
  (let [key (device-gesture-key payload authority)
        open (open-device-gesture model key)
        ;; The terminal has an independent slot. If the ingress queue refused
        ;; the last absolute position, validate it here before ending the edit.
        prior (when (and open (trusted-mixer-gesture? payload authority)
                         (pos-int? (:sequence final-sample))
                         (> (:sequence final-sample) (:last-sequence open)))
                (admit-gesture model (merge (dissoc payload :final-sample :last-sequence)
                                            (select-keys final-sample [:sequence :value])
                                            {:op :gesture/sample :command-id (str command-id "/final-sample")})
                               time-ms authority))
        model (or (:model prior) model)
        sequence (or (:last-sequence (open-device-gesture model key))
                     (get-in model [:control :history command-id :command :last-sequence]))
        result (admit-gesture model (cond-> payload sequence (assoc :last-sequence sequence)) time-ms authority)]
    (cond-> result (seq (:events prior)) (update :events #(into (vec (:events prior)) %)))))

(declare apply-message)

(def ^:private decision-configure-limit
  "The most configure parts one decision may carry: each runs a whole owner
  message (auto a planner trial) inside one cycle."
  8)

(defn- decision-configure-message
  "[type payload] for one configure part of an agent decision (#853), built
  as the agent tool of that kind builds it, so the same policies apply. An
  auto request may be configure_auto's {:configuration ..} or the bare
  configuration."
  [model {:keys [kind request at]} source command-id]
  (let [request (or request {})
        envelope {:source source :command-id command-id}]
    (when (and at (not= :auto (keyword kind)))
      (throw (ex-info "Only auto can wait for a musical line; other configure parts apply now"
                      {:control/error :timed-configure-unsupported})))
    (case (some-> kind keyword)
      :auto [:auto (merge (if (contains? request :configuration)
                            (merge (:configuration request) (select-keys request [:at :suggestion]))
                            request)
                          (when at {:at at}) envelope)]
      :autopilot [:settings (merge (venue-tools/autopilot-request model request) envelope)]
      :budget [:settings (merge (venue-tools/budget-request model request) envelope)]
      :lighting-scene [:lighting-scene (merge (venue-tools/scene-request model request) envelope)]
      :energy-scene [:event-subscriber (merge (venue-tools/energy-binding model request) envelope)]
      (throw (ex-info "A configure part is auto, autopilot, budget, lighting-scene or energy-scene"
                      {:control/error :invalid-configure})))))

(defn- configure-decision
  "{:model :configured} with an agent decision's configure parts applied in
  order, each through its own owner message and held to the bound budget
  limits like any message (admit-bound-message), or {:refused {:code :message
  :path ..}} for the first part that fails."
  [runtime model {:keys [configure source command-id]} time-ms authority]
  (if (> (count configure) decision-configure-limit)
    {:refused {:code :invalid-configure :path [:configure]
               :message (str "A decision configures at most " decision-configure-limit " things")}}
    (reduce
     (fn [{m :model :as done} [i part]]
       (let [refuse (fn [code message details]
                      (reduced {:refused (cond-> {:code (or code :invalid-configure) :path [:configure i]
                                                  :message (str "configure " i ": " message)}
                                           details (assoc :details details))}))]
         (try
           (let [[type p] (decision-configure-message m part source (str command-id "/configure/" i))
                 result (apply-message m {:type type :payload p :authority authority} time-ms runtime)
                 ack (:ack result)]
             (if (= :rejected (:status ack))
               (refuse (:code ack) (:message ack "refused") (:details ack))
               (-> done
                   (assoc :model (budget-policy/admit-bound m (:model result) source))
                   (update :configured conj (cond-> {:kind (keyword (:kind part))}
                                              (map? ack) (assoc :ack (dissoc ack :status)))))))
           (catch clojure.lang.ExceptionInfo e
             (let [data (ex-data e)]
               (refuse (or (:control/error data) (:code data)) (ex-message e) (:details data))))
           (catch Exception e (refuse :invalid-configure (or (ex-message e) (str (class e))) nil)))))
     {:model model :configured []}
     (map-indexed vector configure))))

(defn- dispatch-owner-command [runtime model payload time-ms authority]
  (let [authority (cond-> authority
                    (and (:operator-id authority) (edit-history-ops (:op payload)))
                    (-> cue-staging/with-edit-targets (update ::control/edit-targets merge operator-levels/edit-targets)))]
   (cond
    (and (contains? payload :edit-target) (not (trusted-mixer-gesture? payload authority)))
    {:model model :events []
     :ack (merge (select-keys model [:show-id :epoch :revision])
                 {:status :rejected :command-id (:command-id payload) :code :invalid-command
                  :message "An explicit edit target requires a trusted mixer gesture"})}

    (and (= :gesture/begin (:op payload))
         (or (and (contains? payload ::x-touch/target-generation)
                  (not= (::x-touch/target-generation payload)
                        (get-in model [:control :edit-history :generations (first (device-gesture-key payload authority))] 0)))
             (and (contains? payload ::x-touch/group-opening)
                  (not= (::x-touch/group-opening payload)
                        (group-channels/level-opening model (group-channels/level-edit-address (:edit-target payload)))))))
    {:model model :events []
     :ack (merge (select-keys model [:show-id :epoch :revision])
                 {:status :rejected :command-id (:command-id payload) :code :target-changed
                  :message "The fader target changed before the gesture could begin"})}

    ;; Staged cue launches (#477): stage edits share the operator history.
    (cue-staging/operations (:op payload))
    (let [identity (cue-clock-identity runtime model)]
      (cue-staging/dispatch model payload authority
                            {:command #(command %1 %2 time-ms %3)
                             :schedule #(cue-timing/schedule %1 identity time-ms %2 command)}))

    (scene-draft/operations (:op payload))
    (scene-draft-command runtime model payload time-ms)

    ;; Generated knob candidates (#667): auditions stage in the Room; edits follow it.
    (knob-candidates/audition-operations (:op payload))
    (knob-candidate-audition runtime model payload time-ms)

    (knob-candidates/operations (:op payload))
    (follow-candidate-audition! runtime (command model payload time-ms authority) time-ms)

    (subscribers/schedulable? payload)
    (command model (prepare-auto-events model (subscribers/as-post payload)) time-ms authority)

    (and (= :cue/launch (:op payload)) (contains? payload :grid))
    (cue-timing/schedule model (cue-clock-identity runtime model) time-ms
                         (assoc (select-keys payload [:grid :raw]) :command (dissoc payload :grid :raw))
                         command)

    (and (cue-timing/active? model) (cue-timing/receipt model (:command-id payload)))
    {:model model :ack {:status :rejected :reason :command-id-conflict :command-id (:command-id payload)}}

    ;; A schedule post an agent based on a session or beat window that has passed (#670).
    (and (= :schedule/post (:op payload)) (contains? payload :suggestion))
    ;; The suggestion stays on the post: the scheduler checks each event's due beat
    ;; against the window now and the session and window again when it fires.
    (if-let [refused (try (suggestion/refusal model (:suggestion payload))
                          (catch clojure.lang.ExceptionInfo error
                            {:code (:control/error (ex-data error)) :message (ex-message error)}))]
      {:model model :ack (suggestion/refusal-ack refused (:command-id payload) model)}
      (update (command model (prepare-auto-events model payload) time-ms authority)
              :ack #(assoc % :basis (suggestion/basis model))))

    (= :schedule/post (:op payload))
    (command model (prepare-auto-events model payload) time-ms authority)

    ;; One agent decision (#853): configure parts first, each through its
    ;; own owner message, then cancel, move and post on that model; a refusal
    ;; anywhere leaves the model as it was. The post part gets the same auto
    ;; preparation. A repeated decision ID answers from history.
    (= :schedule/decide (:op payload))
    (let [decide (fn [m payload]
                   (command m (assoc (prepare-auto-events m (assoc payload :op :schedule/post)) :op :schedule/decide)
                            time-ms authority))]
      (if (and (seq (:configure payload)) (not (get-in model [:control :history (:command-id payload)]))
               ;; A stale basis is refused by the reducer before anything is configured.
               (or (nil? (:expected-revision payload)) (= (:expected-revision payload) (:revision model))))
        (let [{configured :model :keys [refused] :as done} (configure-decision runtime model payload time-ms authority)]
          (if refused
            {:model model :events []
             :ack (merge (select-keys model [:show-id :epoch :revision])
                         {:status :rejected :command-id (:command-id payload) :code (:code refused)
                          :message (:message refused) :details (select-keys refused [:path :details])})}
            ;; The basis was checked against the model before the configure parts.
            (let [result (decide configured (dissoc payload :expected-revision))]
              (if (= :accepted (get-in result [:ack :status]))
                (update result :ack assoc :configured (:configured done))
                (assoc result :model model)))))
        (decide model payload)))

    (= :cue/cancel-launch (:op payload))
    (cue-timing/cancel-owned model (cue-clock-identity runtime model) time-ms payload command)

    (or (= :history/set-vector (:op payload))
        (and (= :gesture/sample (:op payload)) (contains? payload :sample-context)))
    (dispatch-push-pad-edit runtime model payload time-ms authority)

    (and (= :gesture/end (:op payload)) (device-gesture-terminal? payload authority))
    (finish-device-gesture model payload time-ms authority)

    ;; After the Push terminal and ratio-pad branches, so a Push gesture on a stage (#871) keeps them.
    (cue-staging/routes? payload)
    (admit-gesture model payload time-ms authority)

    ;; Linked knobs (#666): the knob value commits, then each linked write uses `command`.
    (knobs/value-operations (:op payload))
    (knobs/set-value model payload time-ms authority command)

    ;; Knob looks (#547): every stored knob commits at once, then the linked writes fan out the same way.
    (knob-presets/value-operations (:op payload))
    (knobs/set-value model payload time-ms authority command)

    :else (command model payload time-ms authority))))

(defn- routing-command
  "Signal patch writes. A linked-knob destination (#675) fans out to the
  knob's links exactly like a knob turn; parameter writes use `command`."
  [model payload time-ms]
  (if (knobs/value-operations (:op payload))
    (knobs/set-value model payload time-ms nil command)
    (command model payload time-ms)))

(defn device-restore-registered?
  "Read whether the owner has registered this exact in-process checkpoint lease."
  [runtime {:keys [session-id lease]}]
  (and lease (identical? lease (get-in @(:devices runtime) [session-id ::restore-lease]))))

(defn- require-import-device! [runtime device]
  (when-not (device-restore-registered? runtime device)
    (throw (ex-info "Checkpoint restore belongs to a retired device session" {:code :stale-device-session}))))

(def ^:private publication-types
  "Messages that publish an effect revision checked on the worker (#784,
  #811)."
  #{:definition :aim-path :modulation-cue})

(defn- modulation-cue-definition [model {:keys [id modulation] :as payload}]
  {:id id :version (inc (get-in model [:registry :effects id :version] 0)) :name (:name payload "Parameter rhythm")
   :params {} :outputs {} :modulation modulation :categories [:modulation]
   :tags [:modulation] :duration {:bars 4}})

(defn- publication-kind [{:keys [type payload]}]
  (if (= :definition type) (:kind payload) :effects))

(defn- published-definition
  "The revision a publication `message` derives against `model`. An aim path
  reads the `committed` frame's head values."
  [model {:keys [type payload]} committed]
  (case type
    :definition (publication/revision model payload)
    :aim-path (aim-paths/definition model payload committed)
    :modulation-cue (modulation-cue-definition model payload)))

(defn- prepare-publication!
  "Check a publication `message` on the compile worker, ahead of the compiles
  queued there, and return it carrying the promise of that check (#784).
  `model` is the model to check against, or nil for the last committed one
  when the worker runs; `committed` likewise the head values an aim path
  reads. Without a worker the message is returned unchanged and the owner
  checks it itself."
  ([runtime message model] (prepare-publication! runtime message model nil))
  ([runtime message model committed]
  (if-let [submit (some-> (:compile-worker runtime) compile-submit)]
    (let [prepared (promise)
          task (programs/ahead
                (fn [] (deliver prepared (publication/prepare-derived
                                          (or model (:model @(:state runtime))) (publication-kind message)
                                          #(published-definition % message (or committed (committed-values runtime)))))))]
      (try (submit task)
           (catch java.util.concurrent.RejectedExecutionException _ (deliver prepared {:unchecked true})))
      (assoc message ::prepared prepared))
    message)))

(defn- publication-verdict
  "The owner's check of the revision `definition` (captured as `captured`)
  that publication `message` derives against `model`, or {::hold message}.
  A worker checked it before the owner saw it (#784). Until its verdict is
  ready, or when it checked another revision than the owner now derives, the
  owner holds it, and the messages that depend on it, for one cycle. A
  publication already held once, or whose second preparation is stale too,
  is checked on the owner instead: a short inline check costs less than
  holding input any longer."
  [runtime message model kind definition captured]
  (let [prepared (::prepared message)
        checked (cond
                  (nil? prepared) (publication/check kind definition captured)
                  (not (realized? prepared)) (if (::held? message)
                                               (publication/check kind definition captured)
                                               ::pending)
                  :else (or (publication/verdict-for @prepared definition captured)
                            (if (::reprepared? message)
                              (publication/check kind definition captured)
                              ::stale)))]
    (case checked
      ::pending {::hold (assoc message ::held? true)}
      ::stale {::hold (prepare-publication! runtime (assoc message ::reprepared? true ::held? true) model
                                            aim-paths/*committed-values*)}
      checked)))

(declare rig-submit)

(declare ^:private auto-plan-edit auto-request-result)

(defn- apply-message [model {:keys [type payload expected-epoch authority] :as message} time-ms & [runtime]]
  (when (and (some? expected-epoch) (not= expected-epoch (:epoch model)))
    (throw (ex-info "Operation belongs to a previous show session" {:expected-epoch (:epoch model)
                                                                    :received-epoch expected-epoch})))
  (case type
    :command (dispatch-owner-command runtime model payload time-ms authority)
    :cue-schedule (cue-timing/schedule model (cue-clock-identity runtime model) time-ms payload command)
    :cue-cancel (cue-timing/cancel model (cue-clock-identity runtime model) payload)
    :spatial-cue (spatial-cues/spawn model payload time-ms command)
    :autopilot-authored (autopilot/accept-authored model payload time-ms (autopilot/guard-command model command))
    :lighting-scene
    (let [updated (budget-policy/admit-scene model (lighting-scenes/apply-request model payload time-ms) (:source payload))
          ;; A scene change that relaunches or ends a held instance is refused to an agent (#854).
          hold (when (human-holds/agent-source? (:source payload))
                 (human-holds/ended-held-instance model updated (double (get-in model [:transport :beat] 0))))]
      (if hold
        {:model model
         :ack {:status :rejected :code :human-held :details (human-holds/refusal model hold)
               :message (str "A performer holds " (pr-str (:destination hold)) "; this scene change would replace it")}}
        {:model updated :ack {:status :accepted}}))
    :video-mapping (case (:op payload)
                     :surface-cue (video-surface-cues/spawn model payload time-ms command)
                     :activate-source (if (get-in model [:settings :video :sources (:id payload)])
                                        {:model model :ack {:status :accepted}}
                                        (throw (ex-info "Video source is unavailable" {:code :video/unknown-source})))
                     ;; Undo and redo of video settings edits share this queue (#672, #674).
                     ;; :expected-entry names the step the caller saw.
                     (:undo :redo) (let [next (video-history/step model (:op payload) (:expected-entry payload))]
                                     {:model next :ack {:status :accepted :history (video-history/summary next)}})
                     (do
                       ;; Refuse a file source outside the show directory here,
                       ;; with its code, rather than saving it and listing it unavailable.
                       (when (and (= :put-source (:op payload)) (#{:image :feed} (get-in payload [:source :kind]))
                                  (contains? (:source payload) :file))
                         (video-source/resolve-file (get-in payload [:source :file]) (:roots (:video runtime))))
                       {:model (video-history/apply-edit model payload)
                        :ack {:status :accepted}}))
    :translation-audition (translation-audition runtime model payload time-ms)
    :personality (personalities/apply-operation model payload)
    :signal-tracks {:model model :ack {::deferred-signal-write true}}
    :event-subscriber (let [inline-registration (::inline-registration payload)]
                        (when (and inline-registration (nil? (get-in runtime [:event-callbacks :inline-handlers])))
                          (throw (ex-info "Restart the runtime to enable process-local callback registrations" {})))
                        {:model (subscribers/configure model payload)
                         :ack {:status :accepted}
                         :inline-registration inline-registration})
    :rdm-update (do (when (and (:rdm-session-id payload)
                              (not (rdm/session-current? (:rdm runtime) (:rdm-session-id payload))))
                      (throw (ex-info "RDM result belongs to a retired device session" {})))
                    {:model (rdm/update-model model payload) :ack {:status :accepted}})
    :venue-surface (do
                     (when (or (:armed? (calibration/current model)) (photometry/current model) (fog-scan/current model))
                       (throw (ex-info "Finish the active calibration before changing the rig" {})))
                     (venue-scan/admit model payload))
    :fog-calibration (fog-scan/operation model payload ((:now-ms (:publisher runtime))))
    :photometry (photometry/apply-operation model payload ((:now-ms (:publisher runtime)))
                                           (and (:independent-output? runtime) (some? (get-in runtime [:sink :send!]))))
    :calibration (do (when (and (= :start (:op payload)) (photometry/current model))
                       (throw (ex-info "Finish photometry calibration first" {})))
                     (calibration/apply-operation model payload time-ms ((:now-ms (:publisher runtime)))
                                              (and (:independent-output? runtime) (some? (get-in runtime [:sink :send!])))))
    :sensor-audience-zone
    (sensor-edit (audience-zones/select-zone model (:device-id payload) (:included? payload)))
    :sensor-configure
    {:model (apply-sensor-result
             (sensors/configure model (:device-id payload)
                                (if (:source payload) (data/read-edn (:source payload)) (:config payload))
                                (or (:pairing payload) (get-in model [:sensors :sources (:device-id payload) :pairing]))) time-ms)
     :ack {:status :accepted}}
    :sensor-arm
    (sensor-edit (apply-sensor-result (sensors/arm! (connections/sensors (:connections runtime)) model
                                                   (:device-id payload) (:session-id payload) (:armed? payload)) time-ms))
    :sensor-calibrate
    {:model (apply-sensor-result (sensors/calibrate (connections/sensors (:connections runtime)) model (:device-id payload)) time-ms)
     :ack {:status :accepted}}
    :patch-save
    (let [saved (routing/save model (data/read-edn (:source payload)) time-ms)]
      {:model (if (:enable? payload) (routing/set-enabled saved (:enable? payload) time-ms) saved)
       :ack {:status :accepted}})
    :patch-enabled
    {:model (routing/set-enabled model (:enabled? payload) time-ms)
     :ack {:status :accepted}}
    :definition
    (let [{:keys [kind]} payload
          definition (publication/revision model payload)
          captured (publication/captured model kind definition)
          checked (publication-verdict runtime message model kind definition captured)]
      (if (::hold checked)
        checked
        (do
          (some-> (:failure checked) throw)
          ;; A shader cue that alone exceeds the show's pixel budget could never render (#673).
          (when (and (= :effects kind) runtime (video-shader/shader? definition))
            (let [[w h] (get-in definition [:shader :size])
                  rate (* w h (get-in definition [:shader :fps] video-shader/default-fps))
                  budget (shader-producer/pixel-budget (:shader-video runtime))]
              (when (> rate budget)
                (let [message (str "This shader renders " rate " pixels per second; the show's budget is " budget)]
                  (throw (ex-info message {:code :shader/over-budget :rate rate :budget budget
                                           :errors [{:path [:shader :size] :message message}]}))))))
          ;; A Studio or REPL shader edit (#673) carries its undo history step.
          (when-let [edit (:video/shader-edit payload)]
            (when-not (and (= :effects kind) (= (:effect-id edit) (:id definition)))
              (throw (ex-info "A shader edit names another effect" {:code :shader/history-moved})))
            (video-history/check-shader-edit! model edit definition))
          (let [publication (cond-> {:op :registry/publish :kind kind :definition definition}
                              (requester payload) (assoc :source (requester payload))
                              ;; An agent decision's author part (#853) is recorded under its own ID.
                              (:decision-part-id payload) (assoc :command-id (:decision-part-id payload)))
                result (update (binding [spatial/*checked* checked]
                                 (command model publication time-ms))
                               :ack merge {:kind kind :id (:id definition) :version (:version definition)})
                edit (:video/shader-edit payload)]
            (cond-> result
              (and edit (not= :rejected (get-in result [:ack :status])))
              (update :model video-history/record-shader edit (:version definition))
              ;; A publication without a step leaves nothing safe to undo.
              (and (nil? edit) (= :effects kind) (not= :rejected (get-in result [:ack :status])))
              (update :model video-history/forget-shader (:id definition)))))))
    :material-edit
    (let [{:keys [settings] :as result} (material-design/edit model payload)]
      (if settings
        (apply-message model {:type :settings :payload settings} time-ms runtime)
        result))
    :agent-cue
    (let [cue (:cue payload)
          page-id (authored-page-id (:page-id payload :agent))
          errors (registry/validate-definition :cues cue)
          _ (when (seq errors) (throw (ex-info "Invalid cue" {:errors errors})))
          result (command model (merge (select-keys payload [:command-id :source :epoch])
                                       {:op :cue/put :cue cue}) time-ms)]
      (if (or (= :rejected (get-in result [:ack :status]))
              (some (fn [page] (some #{(:id cue)} (vals (:cells page)))) (vals (:pages (:model result)))))
        result
        (let [page (get-in result [:model :pages page-id] {:id page-id :name "Created cues" :cells {}})
              position (first (for [y (range 8) x (range 8) :when (not (contains? (:cells page) [x y]))] [x y]))]
          (if position
            (update result :model assoc-in [:pages page-id] (assoc-in page [:cells position] (:id cue)))
            (update result :ack assoc :page-full? true)))))
    :rig
    (let [{:keys [basis rig]} payload]
      (when-not (identical? basis (:rig model))
        (throw (ex-info "Rig changed while editing; reload the current patch before saving" {})))
      {:model (cond-> (-> model (assoc :rig rig) (update :revision inc))
                (get-in model [:variables :surface-aim])
                (update-in [:variables :surface-aim] select-keys
                           (for [{:keys [id channels]} (:fixtures rig) :when (and (:pan channels) (:tilt channels))] id)))
       :ack {:status :accepted}})
    :fixture-patch
    (let [types (get-in model [:registry :fixtures])
          id (:fixture-type-id payload)
          definition (or (get types id) (when (string? id) (get types (keyword id))))
          _ (when-not definition (throw (ex-info "Fixture type not found" {:id id})))
          result (fixture-service/instantiate definition payload)
          _ (when-not (:valid? result) (throw (ex-info "Fixture cannot be patched" (select-keys result [:diagnostics]))))
          fixture (:fixture result)
          fixtures (get-in model [:rig :fixtures])
          _ (when (some #(= (:id fixture) (:id %)) fixtures)
              (throw (ex-info "Fixture ID already exists" {:id (:id fixture)})))
          fixtures (conj (vec fixtures) fixture)
          ;; With a worker the held edit compiles its patch there and is
          ;; refused with the same failure (#811).
          _ (when-not (rig-submit runtime) (render/compile-patch fixtures))]
      {:model (-> model (assoc-in [:rig :fixtures] fixtures) (update :revision inc))
       :ack {:status :accepted :fixture-id (:id fixture)}})
    :composition {:model (composition/save model payload) :ack {:status :accepted}}
    :composition-append (apply-composition-append model payload)
    :composition-cards {:model (composition/set-cards model (:id payload) (select-keys payload composition/card-changes))
                        :ack {:status :accepted :id (:id payload)}}
    :composition-capture (let [result (composition/capture-macro model (select-keys payload [:id :name :instance-ids :replace?]))]
                           {:model (:model result)
                            :ack (merge {:status :accepted} (select-keys result [:id :slot-count :skipped]))})
    ;; Hold the velocity button and touch an encoder (#470).
    :expressive-velocity-target
    (let [settings (expressive/velocity-target model (:device-id payload) (:cue-id payload) (:param payload)
                                               (:defaults payload) (true? (:legacy-velocity? payload)))
          updated (-> model (assoc-in [:settings :expressive] settings) (update :revision inc))]
      {:model updated :ack {:status :accepted :revision (:revision updated)}})
    :composition-record (let [result (composition/capture-recording model (select-keys payload [:instance-ids]))]
                          {:model (:model result) :ack (merge {:status :accepted} (dissoc result :model))})
    :composition-draft (let [result (composition/save-draft model (select-keys payload [:slots]))]
                         {:model (:model result) :ack (merge {:status :accepted} (dissoc result :model))})
    :composition-step (let [result (composition/edit-step model (:id payload) (select-keys payload [:op :step-id :after-id :new-id :muted? :duration :param :value]) time-ms)]
                        {:model (:model result)
                         :ack (merge {:status :accepted :id (:id payload)}
                                     (select-keys result [:step-id :saved? :live? :live-refusal]))})
    :composition-run {:model (composition/start model (:id payload) time-ms (requester payload)) :ack {:status :accepted}}
    :composition-stop {:model (composition/stop model (:id payload) time-ms) :ack {:status :accepted}}
    ;; Dependent on any held definition, so cleanup admits releases against the latest protection.
    :showcase-stop (showcase-timeline/stop-owned model payload time-ms command)
    :response
    (let [definition (assoc payload :enabled? true :state (envelope/initial-state
                                            (musical-time/frame-clock {:time-ms time-ms :transport (:transport model)})))
          _ (response/compile-response definition)
          responses (conj (vec (remove #(= (:id definition) (:id %)) (:responses model))) definition)]
      {:model (-> model (assoc :responses responses) (update :revision inc)) :ack {:status :accepted}})
    :response-release
    {:model (-> model
                (update :responses (fn [responses]
                                     (mapv #(if (= (:id payload) (:id %))
                                              (update % :state (fn [state]
                                                                 (envelope/release (:envelope %) state
                                                                                   (musical-time/frame-clock
                                                                                    {:time-ms time-ms :transport (:transport model)}))))
                                              %) responses)))
                (update :revision inc)) :ack {:status :accepted}}
    :response-delete
    {:model (-> model (update :responses #(vec (remove (fn [r] (= (:id payload) (:id r))) %)))
                (update :revision inc)) :ack {:status :accepted}}
    :page-generate
    (let [id (authored-page-id (:page-id payload :generated))
          page (get-in model [:pages id] {:id id :name "Effect registry" :cells {}})
          result (registry/reconcile-page (:registry model) page (:options payload {}))]
      {:model (-> model (assoc :registry (:registry result)) (assoc-in [:pages id] (:page result))
                  (update :revision inc))
       :ack (assoc (select-keys result [:placements :collisions :overflow]) :status :accepted :page-id id)})
    (:modulation-bind :modulation-unbind)
    (let [;; Validate against the definitions the last frame sampled: its
          ;; deferred compiles keep their captured definition (#774).
          hold (when runtime (:program-hold @(:state runtime)))
          updated (update (if (= type :modulation-bind)
                            ;; A move to another activation carries its phase at this command's clock.
                            (parameter-sources/bind model payload {:time-ms time-ms :transport (:transport model)}
                                                    (when hold (programs/frame-view model hold)))
                            (parameter-sources/unbind model payload))
                          :revision inc)]
      {:model updated
       :ack {:status :accepted :instance-id (:instance-id payload) :param (:param payload)
             :revision (:revision updated)}})
    :modulation-start
    {:model (-> model (update :modulation #(modulation/start (or % (modulation/new-state)) payload
                                                            {:time-ms time-ms :transport (:transport model)}))
                (update :revision inc)) :ack {:status :accepted :id (:id payload)}}
    :waveform
    (let [definition (data/read-edn (:source payload))
          next-registry (signals/publish (or (:waveforms model) (signals/new-registry)) definition)]
      {:model (-> model (assoc :waveforms next-registry) (update :revision inc))
       :ack {:status :accepted :id (:id definition) :version (:version definition)}})
    :modulation-stop
    (let [id (:id payload)
          id (if (and (vector? id) (= "cue" (first id))) (assoc id 0 :cue) id)
          controller (some #(when (= id (:id %)) %) (get-in model [:modulation :controllers]))
          ;; A refused controller has no schedule; stopping clears its record.
          refused (get-in model [:modulation :refused id])]
      (when-not (or controller refused) (throw (ex-info "Modulator is not active" {:id id})))
      (if-let [owner (:owner-instance-id (or controller refused))]
        (command model {:op :instance/end :instance-id owner} time-ms)
        {:model (-> model (update :modulation modulation/stop id) (update :revision inc))
         :ack {:status :accepted}}))
    :modulation-hold
    {:model (-> model (update :modulation #(modulation/hold (or % (modulation/new-state)) payload))
                (update :revision inc)) :ack {:status :accepted}}
    :modulation-resume
    {:model (-> model (update :modulation #(modulation/release-hold (or % (modulation/new-state))
                                                                  (:instance-id payload) (:params payload)))
                (update :revision inc)) :ack {:status :accepted}}
    :surface-aim (surface-aim/apply-operation model payload)
    :aim-path
    (let [definition (aim-paths/definition model payload aim-paths/*committed-values*)
          ;; Checked once, on the worker when there is one (#811).
          checked (publication-verdict runtime message model :effects definition
                                       (publication/captured model :effects definition))]
      (if (::hold checked)
        checked
        (let [id (:id definition)
              synchronized? (get-in definition [:editor :sync-arrival?])
              requested-cue-id (:cue-id payload id)
              wire-id (fn [v] (if (keyword? v) (subs (str v) 1) (str v)))
              previous (some #(when (= (wire-id requested-cue-id) (wire-id (:id %))) %)
                             (vals (get-in model [:registry :cues])))
              cue-id (:id previous requested-cue-id)
              _ (when (and previous (not= id (:effect-id previous)))
                  (throw (ex-info "That cue belongs to another effect; choose a new cue ID" {:cue-id cue-id})))
              _ (some-> (:failure checked) throw)
              published (binding [spatial/*checked* checked]
                          (command model {:op :registry/publish :kind :effects :definition definition} time-ms))
              _ (when (= :rejected (get-in published [:ack :status]))
                  (throw (ex-info "Cannot publish aim path" (:ack published))))
              cue (merge previous {:id cue-id :effect-id id :name (:name definition)
                                   :version (aim-paths/next-version (:registry model) :cues cue-id)
                                   :reload-policy (if synchronized? :pinned :preserve-state)})
              result (apply-message (:model published)
                                    {:type :agent-cue :payload {:page-id (:page-id payload :paths) :cue cue}} time-ms)]
          (when (= :rejected (get-in result [:ack :status]))
            (throw (ex-info "Cannot publish aim path cue" (:ack result))))
          (update result :ack merge
                  (cond-> {:effect-id id :cue-id cue-id :version (:version definition)}
                    synchronized?
                    (assoc :arrival-duration (get-in definition [:editor :arrival-duration])
                           :arrival-duration-ms (get-in definition [:editor :arrival-duration-ms])))))))
    :modulation-cue
    (let [id (:id payload)
          definition (modulation-cue-definition model payload)
          ;; Checked once, on the worker when there is one (#811).
          checked (publication-verdict runtime message model :effects definition
                                       (publication/captured model :effects definition))]
      (if (::hold checked)
        checked
        (let [_ (some-> (:failure checked) throw)
              published (binding [spatial/*checked* checked]
                          (command model {:op :registry/publish :kind :effects :definition definition} time-ms))
              _ (when (= :rejected (get-in published [:ack :status]))
                  (throw (ex-info "Cannot publish modulation effect" (:ack published))))
              cue-result (apply-message (:model published)
                                        {:type :agent-cue :payload {:page-id (:page-id payload :agent)
                                                                   :cue {:id id :effect-id id :name (:name definition)
                                                                        :version (inc (get-in model [:registry :cues id :version] 0))
                                                                        :reload-policy :preserve-state}}} time-ms)]
          (update cue-result :ack assoc :effect-id id :cue-id id))))
    :variable-block (variable-edit/apply-edit model payload)
    ;; Operator goals for the agent (#857): one command for the REPL and Studio.
    :agent-goal (agent-goals/apply-command model payload)
    :audio-return-configure
    (apply-message model {:type :settings :payload {:scope :audio-returns :values (:config payload)}} time-ms runtime)
    :settings
    (let [{:keys [scope source values]} payload]
      (when-not (and (keyword? scope) (map? values) (registry/data? values))
        (throw (ex-info "Settings require a named scope and portable values" {})))
      (when (and (= scope capability-rules/settings-scope) (human-holds/agent-source? (:source payload)))
        (throw (ex-info "Capability substitutions are operator settings" {:code :operator-required})))
      (when (= scope launch-budget/settings-scope)
        (let [adapter (:adapter source)]
          (when-not (or (nil? source) (= :repl adapter)
                        (and (= :web adapter) (string? (:operator-id authority))))
            (throw (ex-info "The agent launch budget requires a trusted operator" {:code :operator-required}))))
        (when (contains? payload :expected-launches-per-beat)
          (let [current (launch-budget/setting-value model)]
            (when (not= current (:expected-launches-per-beat payload))
              (throw (ex-info "The configured limit changed. Edit your value again or use the configured limit."
                              {:code :stale-agent-launch-budget :current current}))))))
      (when (= scope retargets/settings-scope)
        (when (human-holds/agent-source? (:source payload))
          (throw (ex-info "Agent rate limits are operator settings" {:code :operator-required})))
        (when (contains? payload :expected-retargets-per-bar)
          (let [current (retargets/configured-limit model)]
            (when (not= current (:expected-retargets-per-bar payload))
              (throw (ex-info "Another operator changed the retarget limit. Review the current value before applying."
                              {:code :stale-retarget-limit :current current}))))))
      (when (and (= scope :output) (contains? values :presentation))
        (output-scheduler/validate-options (:presentation values)))
      ;; Video settings are validated and recorded for undo only through :video-mapping.
      (when (= scope :video)
        (throw (ex-info "Edit video settings with :video-mapping operations (tolglow.video.mapping)"
                        {:code :video/use-video-mapping})))
      (if (= scope :effect-group-channels)
        (dispatch-owner-command runtime model
                                (assoc (select-keys payload [:command-id :show-id :epoch :expected-revision :source])
                                       :op :effect-groups/configure :config-patch values)
                                time-ms authority)
        (let [values (cond-> values (and (= scope :output) (contains? values :pause-look))
                       (update :pause-look pause-look/normalize))
              settings (edit-scoped-settings model scope values (:device-id payload))
              _ (when (= scope :prefabs)
                  (prefabs/validate! settings)
                  (variable-blocks/compile-settings (get-in model [:settings :variable-blocks]) (:definitions settings)))
              _ (when (= scope :variable-blocks)
                  (variable-blocks/compile-settings settings (prefabs/catalog model)))
              _ (when (= scope :adaptive-keyframes) (cadence/settings settings))
              _ (when (= scope :section-patterns) (section-patterns/override-settings settings))
              _ (when (= scope :studio) (registry/validate-public-query-ids! (:public-queries settings)))
              _ (when (= scope :lighting-capacity) (capacity/settings settings))
              settings (cond-> settings (= scope :controllers) (-> action-bindings/normalize-settings push-3-animations/normalize-settings))
              _ (when (= scope :controllers)
                  (surface/validate-settings! settings)
                  (action-bindings/validate-settings! settings)
                  (push-3-animations/validate-settings! settings))
              ;; The grace that keeps agents off a touched control is the operator's (#854).
              _ (when (= scope human-holds/settings-scope)
                  (when (human-holds/agent-source? (:source payload))
                    (throw (ex-info "Agents cannot change how long a performer's hold keeps them off a control" {})))
                  (human-holds/validate-settings! settings))
              _ (when (= scope retargets/settings-scope) (retargets/validate-settings! settings))
              _ (when (= scope launch-budget/settings-scope) (launch-budget/validate-settings! settings))
              _ (when (= scope event-limits/settings-scope)
                  (when (human-holds/agent-source? (:source payload))
                    (throw (ex-info "Agent rate limits are operator settings" {:code :operator-required})))
                  ;; A Studio edit names the values it was made against (#831).
                  (when-let [expected (:expected-event-limits payload)]
                    (let [current (event-limits/settings model)]
                      (when-not (and (map? expected) (= expected (select-keys current (keys expected))))
                        (throw (ex-info "Another operator changed this limit. Review the current value before applying."
                                        {:code :stale-agent-event-limits :current current})))))
                  (event-limits/validate-settings! settings))
              _ (when (= scope :audio-returns) (audio-return/validate-config model settings))
              settings (if (= scope :expressive) (expressive-mapping/normalize-config settings) settings)
              model (cond-> model
                      (= scope human-holds/settings-scope) human-holds/expire
                      (= scope retargets/settings-scope) retargets/visit)
              updated (-> (if (= scope :fog-control)
                            (fog-control/configure model values)
                            (assoc-in model [:settings scope] settings))
                           (cond-> (= scope human-holds/settings-scope) human-holds/expire)
                          ;; An agent may only tighten the budget (agent-policy/policy).
                          (cond-> (= scope :lighting-budget) (as-> m (budget-policy/admit model m (:source payload))))
                          ;; Who the autopilot follows decides how its launches are admitted (#901).
                          (cond-> (= scope :autopilot) (as-> m (autopilot/mark-configured model m (:source payload) values)))
                          (update :revision inc))]
          {:model updated :ack {:status :accepted :revision (:revision updated)}})))
    :auto
    ;; Every receipt names the basis after it, so an agent's round can chain (#670).
    ;; Only :auto-plan marks a plan edit, so an :auto request cannot pose as one.
    (let [result (auto-request-result runtime model (apply dissoc payload plan-edit-markers) time-ms)]
      (update result :ack assoc :basis (suggestion/basis (:model result))))
    ;; Author the section plan, palette and filters (#217): Studio's plan editor
    ;; and the REPL send the same edit.
    :auto-plan (auto-plan-edit runtime model payload time-ms)
    :import
    (do
      (when authority (require-import-device! runtime authority))
      {:model (staging/collect (staging/begin
                                (assoc-in (:model payload) timeline/window-path (timeline/selected-window model)))
                               :show {:kind :studio :id :import} [{:type :show/restored}])
       :restore? true :restored-output (:frame-output payload)
       :candidate (:candidate payload)
       :ack (cond-> {:status :accepted :epoch (get-in payload [:model :epoch])}
              (:signal-track-recovery payload) (assoc :signal-track-recovery (:signal-track-recovery payload)))})
    (throw (ex-info "Unknown studio operation" {:type type}))))

(defn- operator-plan-edit?
  "A pending run that is an operator's plan edit (:auto-plan), which Stop
  auto leaves waiting. Only :auto-plan marks a plan edit, and only one an
  operator posted is spared: an agent's change never outlives a Stop."
  [run]
  (and (get-in run [:steps (:index run) :request :continue?])
       (not (#{:agent :auto} (some-> (get-in run [:scheduled :source :adapter]) keyword)))))

(defn- auto-request-result
  "Apply an :auto request: post it on its line when it has :at, refuse a
  stale agent suggestion, or install it now as a new session."
  [runtime model payload time-ms]
  (cond
    ;; A musical :at waits on the beat scheduler and applies on its line (#767).
    (some? (:at payload))
    (schedule-auto model payload time-ms)
    ;; An agent's suggestion whose basis or beat window has passed (#670).
    (suggestion/refusal model (:suggestion payload))
    {:model model :ack (suggestion/refusal-ack (suggestion/refusal model (:suggestion payload)) (:command-id payload) model)}
    ;; An agent's change now counts against the mood and palette limits like a posted one (#831).
    (:refusal (subscribers/admit-immediate-auto model (:source payload) (apply dissoc payload auto-envelope-keys)))
    (let [refusal (:refusal (subscribers/admit-immediate-auto model (:source payload) (apply dissoc payload auto-envelope-keys)))]
      {:model model :ack {:status :rejected :code :rate-limited :details refusal
                          :message (str "Agent event limit reached (" (name (:limit refusal)) " " (:max refusal) ")")}})
    :else
    (let [request (apply dissoc payload auto-envelope-keys)
          ;; The epoch and revision name the session: unique within a show
          ;; session and the same on replay.
          owner-id (str "auto/" (:epoch model) "/" (:revision model))
          replay-session (when (:capture-auto-turns? runtime) [:configure (or (:command-id payload) owner-id)])
          model (:model (subscribers/admit-immediate-auto model (:source payload) request))
          {:keys [model enabled?]} (configure-auto model request time-ms owner-id replay-session (:source payload))
          ;; Stop auto means stop: a change still waiting on its line would start it again.
          {model :model withdrawn :event-ids} (if enabled? {:model model}
                                                ;; A plan edit on its line is authoring, not a start: it stays,
                                                ;; applies to the stored config on its line and plays on the next start.
                                                (subscribers/withdraw model #{:auto/configure} :auto-stopped
                                                                      (:source payload) time-ms operator-plan-edit?))
          waiting (mapv :event-id (subscribers/upcoming model :auto/configure))]
      (trial-auto-plan runtime model time-ms)
      {:model (update model :revision inc)
       :ack (cond-> {:status :accepted}
              (seq withdrawn) (assoc :withdrawn-event-ids withdrawn)
              ;; What still waits on a line, so a stop that could not withdraw it says so.
              (seq waiting) (assoc :pending-event-ids waiting))})))

(defn- auto-plan-edit
  "Apply an :auto-plan edit {:plan {:sections :categories :max-lit :palette}}
  to the auto config (#217). The whole resulting config is checked against
  the show whether auto runs or not, so a plan saved while auto is off is one
  Start can play. With auto off it is stored and auto stays off; an :at is
  refused, since there is no running session to wait for. With auto on the
  edit goes on with the running session (continue-auto): its decision count,
  random stream, current section and owned looks carry on, now or from the
  line :at names, and the new plan takes effect from the next decision and
  section line."
  [runtime model payload time-ms]
  (let [plan (policy/normalize-plan (:plan payload))
        current (get-in model [:auto :config] {})
        config (when (map? plan) (policy/with-plan current plan))
        enabled? (boolean (get-in model [:auto :enabled?]))
        errors (concat (policy/validate-plan plan)
                       (when config (concat (policy/validate-config config) (policy/validate-references model config))))]
    (when-let [{:keys [path message]} (first errors)]
      (throw (ex-info (str "Invalid auto plan: " message (when (seq path) (str " at " (pr-str path)))) {:plan plan})))
    (when (and (some? (:at payload)) (not enabled?))
      (throw (ex-info "Auto is off, so a plan edit is stored at once and Start auto plays it; leave out :at" {})))
    (cond
      (not enabled?)
      ;; A show that never ran auto gets a complete auto entry, so it still saves.
      {:model (-> model (update :auto #(cond-> (-> (or % {}) (assoc :config config) (update :enabled? boolean))
                                         (auto-provenance (:source payload)) (assoc :configured-by (auto-provenance (:source payload)))))
                  (update :revision inc))
       :ack {:status :accepted :enabled? false :plan (policy/plan config) :basis (suggestion/basis model)}}

      (some? (:at payload))
      (update (schedule-auto model (merge {:enabled? true :continue? true :plan-delta plan :label (:label payload "Plan edit")}
                                          (select-keys payload [:at :command-id :source :event-id]))
                             time-ms)
              :ack assoc :plan (policy/plan config) :basis (suggestion/basis model))

      :else
      (let [model (continue-auto model config (:source payload))]
        (trial-auto-plan runtime model time-ms)
        {:model (update model :revision inc)
         :ack {:status :accepted :enabled? true :plan (policy/plan config) :basis (suggestion/basis model)}}))))

(defn- adopt-equal-rig!
  "Store `fixtures` as the patched rig when it equals the stored one, so later
  identity checks against the model's vector hit again: a restore of the same
  show, or an edit that rewrites the rig to equal content, keeps the compiled
  patch and its capability index (#798)."
  [runtime fixtures]
  (swap! (:patch runtime) #(if (and (not (identical? fixtures (:fixtures %))) (= fixtures (:fixtures %)))
                             (assoc % :fixtures fixtures)
                             %)))

(defn- patch! [runtime fixtures]
  (let [cached @(:patch runtime)]
    (if (= fixtures (:fixtures cached))
      (do (when-not (identical? fixtures (:fixtures cached)) (adopt-equal-rig! runtime fixtures))
          (:compiled cached))
        (let [patch (render/compile-patch fixtures)]
          (reset! (:patch runtime) {:fixtures fixtures :compiled patch :brightness-gains (preview/brightness-gains fixtures)
                                  :retirement (retirement/plan (:retirement cached) (:compiled cached) patch)})
          patch))))

(defn- rig-indexer
  "The capability rig index for launches admitted in one owner cycle (#798),
  kept with this runtime's compiled patch: built on first use for the
  patched rig and dropped when a rig edit replaces the patch. A rig equal to
  the patched one, such as a restored copy, adopts it and keeps the index; a
  different rig is indexed for that call alone."
  [runtime]
  (fn [fixtures]
    (let [cached @(:patch runtime)
          cached (if (or (identical? fixtures (:fixtures cached)) (not= fixtures (:fixtures cached)))
                   cached
                   (adopt-equal-rig! runtime fixtures))]
      (if (identical? fixtures (:fixtures cached))
        (or (:capability-index cached)
            (let [index (capability/rig-index fixtures)]
              (swap! (:patch runtime) #(if (identical? fixtures (:fixtures %)) (assoc % :capability-index index) %))
              index))
        (capability/rig-index fixtures)))))

(defn- capacity-plan! [runtime patch]
  (let [cache (:capacity-plan runtime)]
    (when-not (identical? patch (:patch @cache))
      (vreset! cache {:patch patch :plan (capacity/prepare patch)}))
    (:plan @cache)))

(defn- measure-sources [runtime {:keys [model output]} ids]
  (when (seq (:universes output))
    (let [fixtures (get-in model [:rig :fixtures])
          cached @(:patch runtime)
          patch (if (identical? fixtures (:fixtures cached)) (:compiled cached) (render/compile-patch fixtures))
          meter @(:capacity-plan runtime)
          plan (if (identical? patch (:patch meter)) (:plan meter) (capacity/prepare patch))]
      (capacity/measure-sources plan (:universes output) ids))))

(defn source-brightness
  "Measure selected fixture IDs from one committed frame, on their own and rig-wide full-white references."
  [runtime ids]
  (measure-sources runtime @(:state runtime) ids))

(defn- advance-light-scenes [runtime model patch frame now-ms bypass?]
  (if (empty? (lighting-scenes/groups model))
    (do (when (seq @(:scene-plans runtime)) (vreset! (:scene-plans runtime) {})) model)
    (let [cache (:scene-plans runtime)
          next-cache (lighting-scenes/meter-frame @cache patch (lighting-scenes/groups model) (:universes frame))
          measured (update-vals (:plans next-cache) :measurement)]
      (vreset! cache next-cache)
      (lighting-scenes/feedback model measured now-ms bypass?))))

(defn- response-middleware! [runtime responses]
  (let [cached @(:response-cache runtime)]
    (if (= responses (:responses cached)) (:middleware cached)
      (let [middleware (response/compile-middleware (filterv #(not= false (:enabled? %)) responses))]
        (reset! (:response-cache runtime) {:responses responses :middleware middleware}) middleware))))

(defn- take-adopted-rig!
  "The compiler context of a rig edit released this cycle (#811) when it was
  compiled for `fixtures`, else nil. The slot is emptied either way; a
  context the frame does not render is retired."
  [runtime fixtures]
  (when-let [{:keys [context] :as adopted} (some-> (:rig-adoption runtime) deref)]
    (reset! (:rig-adoption runtime) nil)
    (if (= fixtures (:fixtures adopted))
      context
      (do (programs/retire! context) nil))))

(defn- prepare-compiler! [runtime fixtures]
  (let [adopted (take-adopted-rig! runtime fixtures)]
    (if (= fixtures (:fixtures @(:compiler-context runtime)))
      (some-> adopted programs/retire!)
      (do (programs/retire! @(:compiler-context runtime))
          (reset! (:compiler-context runtime)
                  (or adopted
                      (compiler-context fixtures (:batch? runtime) (:compute runtime) (compile-submit (:compile-worker runtime)))))))))

(defn- advance-transport [model time-ms segment]
  (let [{:keys [beat bpm playing?] :or {beat 0.0} :as transport} (:transport model)
        previous-ms (:time-ms transport (:time-ms model 0))
        same-position? (and segment (= previous-ms (:sample-ms segment)) (= beat (:sample-beat segment)))
        ;; Tempo and playback edits start a segment at the last sample; a
        ;; seek or restore supplies its own origin.
        segment (if (and same-position? (>= time-ms previous-ms)
                         (= bpm (:bpm segment)) (= playing? (:playing? segment)))
                  segment
                  {:origin-ms (rationalize (min time-ms previous-ms))
                   :origin-beat (if same-position? (:exact-beat segment) (rationalize beat))
                   :rate (/ (rationalize bpm) 60000)
                   :bpm bpm :playing? playing?})
        ;; Round once at publication. Rounding elapsed beats before adding the
        ;; origin can reach a line early, even within one tempo segment.
        exact-beat (if playing?
                     (+ (:origin-beat segment) (* (- (rationalize time-ms) (:origin-ms segment)) (:rate segment)))
                     (:origin-beat segment))
        beat (beat-time/beat-double exact-beat)]
    [(assoc transport :time-ms time-ms :beat beat)
     (assoc segment :sample-ms time-ms :sample-beat beat :exact-beat exact-beat)]))

(defn- auto-plans [runtime fixtures]
  (delay
    (let [patch (patch! runtime fixtures)]
      {:patch patch :meter (delay (capacity-plan! runtime patch))
       :previous-budget (get-in @(:state runtime) [:lighting-history :budget])
       :recorded-auto-launches (:recorded-auto-launches runtime)
       :recorded-auto-turns (:recorded-auto-turns runtime)})))

(defn- advance-auto-plan [runtime model time-ms {:keys [state commands reasons]}]
  (let [fixtures (get-in model [:rig :fixtures])
        before (get-in model [:auto :state])
        capture? (and (:capture-auto-turns? runtime) (not= (:tick before) (:tick state)))
        configured-by (get-in model [:auto :configured-by])
        [model state rejected launches]
        (reduce (fn [[m s rejected launches] c]
                  (let [{:keys [model ack]} (cond->> (command m c time-ms)
                                              ;; Auto an agent configured launches as that agent for a bound budget limit (#901).
                                              configured-by (budget-policy/guard-result m (assoc c :source configured-by)))
                        launch? (= :cue/launch (:op c))]
                    (cond
                      (and launch? (= :accepted (:status ack)) (:instance-id ack))
                      [model (policy/record-launch s (:instance-id ack) (get-in model [:instances (:instance-id ack)])) rejected
                       (cond-> launches capture? (conj {:cue-id (:cue-id c) :params (get-in c [:launch :params])}))]
                      ;; A launch the show refuses at dispatch is remembered too (#217).
                      (and launch? (= :rejected (:status ack)))
                      [model (policy/record-refusal s (assoc model :fixtures fixtures) (:cue-id c) ack (get-in c [:launch :params]))
                       (conj rejected {:cue-id (:cue-id c) :code (:code ack) :message (:message ack)}) launches]
                      :else [model s rejected launches])))
                [model state [] []] commands)
        reasons (cond-> reasons (seq rejected) (conj {:reason :launch-refused :refused rejected}))]
    ;; Keep the last decision's reasons visible between decisions.
    (cond-> (assoc-in model [:auto :state] state)
      (seq reasons) (assoc-in [:auto :reasons] reasons)
      capture? (update ::auto-turns (fnil conj []) {:key (policy/replay-turn-key before time-ms) :launches launches}))))

(defn- stop-failed-auto
  "Switch auto mode off after a planner failure and end the looks it still
  owns, as Stop auto would, so nothing it launched keeps running while the
  panel reads off. Looks a performer took over stay."
  [model time-ms failure]
  (let [state (get-in model [:auto :state])
        commands (try (:commands (policy/stop-plan model state time-ms)) (catch Exception _ []))
        model (reduce (fn [m c] (:model (command m c time-ms))) model commands)]
    (-> model
        (assoc-in [:auto :enabled?] false)
        (assoc-in [:auto :state] nil)
        (assoc-in [:auto :reasons] [(assoc failure :released (count commands))]))))

(defn- advance-auto [model time-ms runtime]
  (if (get-in model [:auto :enabled?])
    (let [fixtures (get-in model [:rig :fixtures])
          planned (try (policy/advance (assoc model :fixtures fixtures)
                                       (get-in model [:auto :config]) (get-in model [:auto :state])
                                       time-ms (auto-plans runtime fixtures))
                       ;; A planner failure stops auto mode with its reason; the
                       ;; show keeps rendering (#217).
                       (catch Throwable e
                         (when (instance? VirtualMachineError e) (throw e))
                         ;; Shutdown interrupts the owner: keep the interrupt, never switch auto off for it.
                         (when (instance? InterruptedException e)
                           (.interrupt (Thread/currentThread))
                           (throw e))
                         {:failed {:reason :planner-failed :message (or (.getMessage e) (.getName (class e)))}}))]
      (if-let [failure (:failed planned)]
        (stop-failed-auto model time-ms failure)
        (advance-auto-plan runtime model time-ms planned)))
    model))

(defn- output-retirement [runtime {:keys [compiled retirement] :as context}]
  (let [{wire-context :context wire-plan :plan :keys [possible] :as wire} @(:wire-retirement runtime)]
    (if (and (identical? context wire-context) (nil? possible))
      wire
      (let [previous (:compiled wire-context)
            ;; A partial handoff can already drive a pump. Keep its off byte ahead
            ;; of light off bytes for unclaimed slots. Within fog, prefer the last
            ;; complete handoff, then the most recent possible fog encoding.
            fog-off (merge (:fog-off-bytes possible) (:fog-off-bytes wire))
            plan (if (or wire-context possible)
                   (retirement/plan {:known (into (:known retirement) (concat (:known wire-plan) (:known possible)))
                                     :held (merge (:held retirement) (:held possible) (:held wire-plan)
                                                  (render/physical-off-bytes previous) fog-off)}
                                    nil compiled)
                   retirement)]
        {:context context :plan plan
         ;; The current patch claims slots on a complete handoff, clearing any
         ;; old fog byte there. A retired, still unclaimed fog slot keeps its byte.
         :fog-off-bytes (merge (select-keys fog-off (keys (:held plan))) (:fog-off-bytes compiled))}))))

(defn- guard-output [runtime compiled retirement universes {:keys [safety-state stale-source?]}]
  (let [packet (retirement/include-retired retirement universes)]
    (if (seq safety-state)
      (fog-deadline/guard-source @(:fog-deadlines runtime) compiled packet safety-state
                                 ((get-in runtime [:publisher :now-ms])) stale-source?)
      packet)))

(defn- prepare-output [runtime context universes source]
  (let [{:keys [plan] :as wire} (output-retirement runtime context)]
    (vary-meta (guard-output runtime (:compiled context) plan universes source)
               assoc ::wire-retirement wire)))

(defn- hold-unchanged-fixtures
  "Start with current idle output. Preserve complete wire values for compatible
  channels and use current off values for fog."
  [compiled wire-patch universes]
  (let [output (render/idle-universes compiled)
        mapping [:universe :address :footprint :channels]]
    (doseq [{:keys [id compiled-channels] :as fixture} (:fixtures compiled)
            :let [previous (get-in wire-patch [:by-id id])]
            :when (and previous (= (select-keys fixture mapping) (select-keys previous mapping)))
            [attribute channel] compiled-channels
            :when (not= :fog attribute)
            :let [slots (keep channel [:coarse :fine])]
            :when (every? (fn [[universe _]] (contains? universes universe)) slots)
            [universe index] slots]
      (aset-byte ^bytes (get output universe) (int index)
                 (aget ^bytes (get universes universe) (int index))))
    output))

(defn- prepare-safety-output
  [runtime universes {:keys [output-context wire-patch stale-source? uncertain?] :as source}]
  (let [compiled (:compiled output-context)
        {retirement :plan :as wire} (output-retirement runtime output-context)
        layout-changed? (and (contains? source :wire-patch) (not= wire-patch compiled))
        off-bytes (:fog-off-bytes compiled)
        corrected (if layout-changed?
                    (retirement/include-retired retirement (hold-unchanged-fixtures compiled wire-patch universes))
                    (guard-output runtime compiled retirement universes source))
        corrected (if (and (not layout-changed?) (or stale-source? uncertain?) (seq off-bytes))
                    (let [missing (into #{} (comp (map (comp first key)) (remove #(contains? corrected %))) off-bytes)
                          packet (if (seq missing) (merge corrected (select-keys (render/idle-universes compiled) missing)) corrected)]
                      (fog-deadline/apply-off-bytes packet off-bytes))
                    corrected)]
    ;; A transport can fail after writing only part of the attempted packet.
    (when (or (and uncertain? (or layout-changed? (seq off-bytes) (seq (:held retirement))))
              (and (not (identical? universes corrected))
                   (some (fn [[universe ^bytes bytes]]
                           (not (Arrays/equals ^bytes (get universes universe) bytes)))
                         corrected)))
      (vary-meta corrected assoc ::wire-retirement wire))))

(defn- present-output! [runtime packet frame-number]
  (let [metadata (meta packet)
        {:keys [context plan] :as wire} (::wire-retirement metadata)]
    (try
      ((get-in runtime [:sink :send!]) (with-meta packet (dissoc metadata ::wire-retirement)) frame-number)
      (when (:plan @(:venue-fog runtime))
        (venue-fog/presented! (:venue-fog runtime) ((get-in runtime [:publisher :now-ms])) packet))
      (catch Exception error
        ;; A failed handoff may already have driven some universes. Remember one
        ;; possible off byte per slot and one possible fog off byte per fog slot.
        (let [compiled (:compiled context)
              off-bytes (render/physical-off-bytes compiled)]
          (swap! (:wire-retirement runtime) update :possible
                 (fn [{:keys [known held fog-off-bytes]}]
                   {:known (into (or known #{}) (:known plan))
                    :held (merge held (:held plan) off-bytes)
                    :fog-off-bytes (merge fog-off-bytes (:fog-off-bytes compiled))})))
        (throw error)))
    (reset! (:wire-retirement runtime) wire)))

(defn- send-output! [runtime universes frame-number fog-demands]
  (when (get-in runtime [:sink :send!])
    (present-output! runtime (prepare-output runtime @(:patch runtime) universes {:safety-state fog-demands}) frame-number)))

(defn audio-callbacks
  "Capture epoch-bound callbacks for explicitly started audio. Features use a
  coalescing mailbox and events a bounded queue; only tick! writes show state."
  [runtime]
  (let [epoch (get-in @(:state runtime) [:model :epoch])
        current? #(and @(:running runtime) (= epoch (get-in @(:state runtime) [:model :epoch])))]
    {:clock! (fn []
               (let [{:keys [model audio-clock-confidence section-clock-session]} @(:state runtime)
                     {:keys [source time-ms] :as transport} (:transport model)
                     confidence (if (= :manual source) 1.0 audio-clock-confidence)]
                 (when (and @(:running runtime) (= epoch (:epoch model))
                            (some? time-ms) (some? source) (some? confidence))
                   (cond-> (assoc transport :confidence confidence)
                     section-clock-session (assoc :session-id section-clock-session)))))
     :events! (fn [events]
                (if-not (current?) false
                  (let [accepted? (volatile! false)]
                    (locking (:audio-input runtime)
                      (let [state @(:audio-input runtime)]
                        (when (and (= epoch (:epoch state)) (<= (+ (count (:events state)) (count events)) 256))
                          (reset! (:audio-input runtime) (update state :events into events))
                          (vreset! accepted? true))))
                    @accepted?)))
     :features! (fn [features]
                  (when (current?)
                    (locking (:audio-input runtime)
                      (when (= epoch (:epoch @(:audio-input runtime)))
                        (swap! (:audio-input runtime) assoc :features features
                               :arrived-at-ms ((get-in runtime [:publisher :now-ms])))))))
     ;; Audio-shaped LFOs (#676): keep the latest current window per LFO.
     :shape-specs! (fn []
                     (let [model (get-in @(:state runtime) [:model])]
                       (when (and @(:running runtime) (= epoch (:epoch model)))
                         (audio-lfo/extractor-specs model))))
     :shapes! (fn [shapes]
                (when (current?)
                  (locking (:audio-input runtime)
                    (let [model (:model @(:state runtime))]
                      (when (= epoch (:epoch model) (:epoch @(:audio-input runtime)))
                        (swap! (:audio-input runtime) update :shapes
                               #(audio-lfo/collect-extractions model % shapes)))))))
     :done! (fn [result]
              (when (current?)
                (swap! (:state runtime)
                       #(if (= epoch (get-in % [:model :epoch]))
                          (assoc-in % [:status :audio-result] (select-keys result [:status :error])) %))))}))

(defn- consume-audio! [runtime model time-ms]
  (let [captured (locking (:audio-input runtime)
                   (let [before @(:audio-input runtime)]
                     (reset! (:audio-input runtime) {:epoch (:epoch model) :events [] :features nil :shapes {}})
                     before))]
    (when (and (:features captured) (= (:epoch model) (:epoch captured)))
      (let [age (max 0 (- ((get-in runtime [:publisher :now-ms])) (:arrived-at-ms captured)))]
        (vreset! (:capacity-audio runtime) {:epoch (:epoch model) :received-ms (- time-ms age)
                                           :audio/energy (get-in captured [:features :audio/energy])})))
    (if (= (:epoch model) (:epoch captured))
      (let [;; Stems drive show progress (#675): while the transport is stopped
            ;; their onsets launch nothing and their levels stop feeding routes,
            ;; and play resumes from fresh audio with no backlog.
            stopped? (false? (get-in model [:transport :playing?]))
            onset? #(= :audio/onset (:type %))
            suppressed (if stopped? (count (filter onset? (:events captured))) 0)
            captured (cond-> captured
                       stopped? (update :events #(vec (remove onset? %)))
                       (and stopped? (:features captured)) (update :features assoc :stems-held? true))]
      (cond-> model
        (pos? suppressed) (update-in [:variables :audio :suppressed-onsets] (fnil + 0) suppressed)
        (seq (:shapes captured)) (audio-lfo/admit (:shapes captured))
        (:features captured) (routing/admit-audio (:features captured))
        (:features captured) (analysis/publish-features (:features captured))
        (seq (:events captured)) (as-> m (reduce
            (fn [acc event] (staging/collect acc :audio {:kind :audio :id (or (get-in event [:source :id]) :analysis)} [event]))
            m (:events captured)))
        (seq (:events captured)) (assoc-in [:variables :audio :events] (:events captured))
        (seq (:events captured)) (timeline/remember-sections (:events captured))
        (seq (:events captured)) (timeline/remember-breakdowns (:events captured))
        (seq (:events captured)) (update-in [:variables :audio :event-count] (fnil + 0) (count (:events captured))))) model)))

(defn section-reference-callbacks
  "Get callbacks for the attached reference session in the current show epoch.
  Capture timestamps with :now-ms! and submit reference-position state with
  :publish!. Construct the adapter with the returned :provenance and
  :alignment-options. :state! projects the reference lock. After reattach,
  restart or restore, old callbacks reject publication and return no state.
  A saved profile selection supplies its expected recording in :reference."
  [runtime]
  (when-let [{:keys [input profiles]} (:section-reference runtime)]
    (let [{:keys [epoch position selected-profile-id] :as attached} @input
          {:keys [provenance options]} position
          now-ms! (get-in runtime [:publisher :now-ms])
          current? (fn [stored]
                     (and @(:running runtime)
                          (= epoch (:epoch stored) (get-in @(:state runtime) [:model :epoch]))
                          (= provenance (get-in stored [:position :provenance]))))]
      (when (and (current? attached) (or (nil? profiles) selected-profile-id))
        (cond-> {:provenance provenance
                 :alignment-options options
                 :now-ms! now-ms!
                 :state! (fn []
                           (let [stored @input]
                             (when (current? stored)
                               (reference-position/snapshot (:position stored) (now-ms!)))))
                 :publish! (fn [{candidate-time :now-ms :keys [occurrence generation] :as candidate}]
                             (when (current? @input)
                               (let [now (now-ms!)]
                                 (locking input
                                   (let [{previous :position :as stored} @input]
                                     (when (and (current? stored)
                                                (= provenance (:provenance candidate))
                                                (= options (:options candidate))
                                                (number? candidate-time) (Double/isFinite (double candidate-time))
                                                (<= (:now-ms previous candidate-time) candidate-time now)
                                                (integer? occurrence) (<= (:occurrence previous) occurrence)
                                                (integer? generation) (<= (:generation previous) generation))
                                       ;; Verify the candidate without storing a projection for future frames.
                                       (reference-position/snapshot candidate now)
                                       (reset! input (assoc stored :position candidate))
                                       true))))))}
          profiles (assoc :reference (get-in profiles [selected-profile-id :profile :reference])))))))

(defn- replace-reference-session [stored initial epoch session-id]
  (assoc stored :epoch epoch
         :position (reference-position/new-state (assoc (:provenance initial) :session-id session-id)
                                                 (:options initial))
         :used-sessions (conj (:used-sessions stored) session-id)))

(defn attach-section-reference!
  "Replace the attached reference session with a fresh caller-chosen ID and
  return its callbacks. Source, clock, profile and alignment options stay bound
  to the running show. Call after a player reconnect, show restart or restore.
  Session IDs are unique for the lifetime of this show runtime."
  [runtime session-id]
  (when-let [{:keys [initial input]} (:section-reference runtime)]
    ;; Serialize with frame commits and restore. Old publishers also check
    ;; the exact session again under input before storing a candidate.
    (locking (:lock runtime)
      (when @(:running runtime)
        (locking input
          (let [{:keys [used-sessions] :as stored} @input]
            (when (contains? used-sessions session-id)
              (throw (ex-info "Section reference session was already used" {:session-id session-id})))
            (reset! input (replace-reference-session stored initial (get-in @(:state runtime) [:model :epoch]) session-id))
            (section-reference-callbacks runtime)))))))

(defn select-section-profile!
  "Select a saved track profile registered by this host, or clear it with nil.
  Studio sends the same request with its runtime ID and expected show epoch.
  A change revokes the old lock. Trusted observers must obtain fresh callbacks
  before publishing position for the selected recording."
  [runtime {:keys [runtime-id expected-epoch profile-id] :as request}]
  (let [{:keys [initial input profiles]} (:section-reference runtime)
        refuse (fn [reason message] {:status :rejected :operation :select-profile :reason reason :message message})]
    (cond
      (not (and (map? request) (= #{:runtime-id :expected-epoch :profile-id} (set (keys request)))
                (string? runtime-id) (nat-int? expected-epoch)
                (or (nil? profile-id) (section-profile-id? profile-id))))
      (refuse :invalid-request "Selection requires a registered profile ID or nil and the current show session")

      (nil? profiles)
      (refuse :not-configured "No saved track profiles are registered for this show")

      :else
      (locking (:lock runtime)
        (let [{:keys [show-id epoch]} (:model @(:state runtime))]
          (cond
            (not (and @(:running runtime) (= runtime-id (:id runtime)) (= epoch expected-epoch)))
            (refuse :stale-show-session "Selection belongs to a previous show session")

            (and profile-id (not (contains? profiles profile-id)))
            (refuse :unknown-profile "This saved track profile is no longer registered")

            :else
            (locking input
              (let [stored @input]
                (when-not (and (= profile-id (:selected-profile-id stored)) (= epoch (:epoch stored)))
                  (reset! input (assoc (replace-reference-session stored initial epoch (str (random-uuid)))
                                       :selected-profile-id profile-id))))
              {:status :accepted :operation :select-profile :runtime-id runtime-id :show-id show-id
               :epoch epoch :selected-profile-id profile-id})))))))

(defn- saved-section-reference-status [runtime {:keys [profiles profile-options input]} context]
  (let [{:keys [epoch position selected-profile-id]} @input
        reference (get-in profiles [selected-profile-id :profile :reference])
        alignment (cond
                    (not @(:running runtime)) {:status :unavailable :reason :show-stopped}
                    (nil? selected-profile-id) {:status :unavailable :reason :no-profile-selected}
                    (not= epoch (:epoch context)) {:status :stale :reason :show-changed}
                    :else (let [{:keys [status reason] :as lock}
                                (reference-position/snapshot position ((get-in runtime [:publisher :now-ms])))]
                            (case status
                              :locked (if (= reference (:reference lock))
                                        {:status :aligned}
                                        {:status :unavailable :reason :different-recording})
                              :unavailable {:status (if (= :expired reason) :stale :unavailable) :reason reason}
                              (select-keys lock [:status :reason]))))]
    (merge context alignment {:profiles profile-options :selected-profile-id selected-profile-id})))

(defn section-reference-status
  "Project reference alignment and registered profile choices for the committed show."
  ([runtime] (section-reference-status runtime @(:state runtime)))
  ([runtime {:keys [model]}]
   (let [context (assoc (select-keys model [:show-id :epoch])
                        :runtime-id (:id runtime)
                        :override? (get-in model [:settings :section-patterns :override?] false))
         reference (:section-reference runtime)]
     (if (:profiles reference)
       (saved-section-reference-status runtime reference context)
       (mpv-session/status (:section-player runtime) context)))))

(defn reconnect-section-reference!
  "Reconnect the configured local player through the active show's reference
  session. The request carries the runtime identity and the expected show epoch."
  [runtime {:keys [runtime-id expected-epoch] :as request}]
  (let [refuse (fn [reason message] {:status :rejected :reason reason :message message})
        result (cond
                 (not (and (map? request) (= #{:runtime-id :expected-epoch} (set (keys request)))
                           (string? runtime-id) (nat-int? expected-epoch)))
                 (refuse :invalid-request "Reconnect requires only the runtime ID and expected show epoch")

                 (nil? (:section-player runtime))
                 (refuse :not-configured "No local mpv reference is configured for this show")

                 :else
                 (mpv-session/reconnect! (:section-player runtime)
                   (fn []
                     (locking (:lock runtime)
                       (let [{:keys [show-id epoch]} (:model @(:state runtime))]
                         (if (and @(:running runtime) (= runtime-id (:id runtime)) (= epoch expected-epoch))
                           (let [session-id (str (random-uuid))]
                             {:status :accepted :runtime-id runtime-id :show-id show-id :epoch epoch
                              :session-id session-id :callbacks (attach-section-reference! runtime session-id)})
                           (refuse :stale-show-session "Reconnect belongs to a previous show session")))))))]
    (assoc result :operation :reconnect)))

(defn- reference-evidence [runtime show-epoch]
  (when-let [{:keys [input profiles]} (:section-reference runtime)]
    (let [{:keys [epoch position selected-profile-id]} @input]
      (when (and (= show-epoch epoch) (or (nil? profiles) selected-profile-id))
        {:reference-state position :selected-profile-id selected-profile-id
         :reference-now-ms ((get-in runtime [:publisher :now-ms]))}))))

(defn- section-clock-session [runtime model]
  (str (:epoch model) "/" (get-in model [:transport :source-selection-epoch]) "/" @(:presentation-clock runtime)))

(defn- section-capture-stream
  [connection {capture-state :state :keys [run-id timing-valid? closed? config]}]
  (let [source-id (get-in config [:analyzer-options :source-id] :audio-input)]
    (when (and run-id timing-valid? (not closed?) (#{:running :completed} capture-state)
               (not= "" source-id) (connections/restart-requested? connection :audio))
      {:source-id source-id :session-id run-id})))

(defn- advance-section-patterns [runtime before next-state reset?]
  (if-let [initial (:section-patterns runtime)]
    (if reset?
      (dissoc next-state :section-pattern-state :section-clock-session)
      (let [{:keys [model audio-clock-confidence]} next-state
            previous (:model before)
            {:keys [source source-epoch playing? beat]} (:transport model)
            clock-session (section-clock-session runtime model)
            connection (:connections runtime)
            capture-status (audio/status (connections/audio connection))
            analyzer-options (get-in capture-status [:config :analyzer-options])
            active-clock? (and (true? playing?) (integer? source-epoch) (number? audio-clock-confidence)
                               (>= audio-clock-confidence (get analyzer-options :beat-clock-confidence-min 0.5)))
            stream (section-capture-stream connection capture-status)
            causal-events (into [] (comp (filter #(= :audio (:category %))) (map :event)
                                         (filter #(and (= :audio/section-change (:type %))
                                                       (= (:run-id capture-status) (:capture-run-id %))
                                                       (true? (get-in % [:timing :capture-clock-valid?])))))
                                (staging/pending model))
            boundaries (when (and active-clock? (= clock-session (:section-clock-session before))
                                  (true? (get-in previous [:transport :playing?])))
                         (into #{} (map (comp keyword name :type))
                               (show-events/emitted {:before previous :after model})))
            metrics {:now-ms (:time-ms model) :causal-stream stream :causal-events causal-events
                     :override? (get-in model [:settings :section-patterns :override?] false)
                     :transport {:show-epoch (:epoch model) :source (or source :manual)
                                 :source-epoch (or source-epoch 0) :session-id clock-session
                                 :playing? (boolean active-clock?) :beat beat :boundaries boundaries}}
            evidence (reference-evidence runtime (:epoch model))
            profiles (get-in runtime [:section-reference :profiles])
            planner (cond-> (or (:section-pattern-state before) initial)
                      profiles (assoc :profile (get-in profiles [(:selected-profile-id evidence) :profile])))
            result (section-patterns/advance planner (merge metrics evidence))]
        (-> next-state
            (assoc :section-pattern-state (:state result) :section-clock-session clock-session)
            (update :model staging/collect :music {:kind :music :id :section-patterns} (:events result)))))
    next-state))

(defn- section-pattern-run? [{:keys [event]}]
  (and (= :music (:category event)) (= :music/section-pattern (:type event))))

(defn- fence-section-pattern-runs [model runtime clock-confidence]
  ;; Subscriber actions can be due well after the pattern was admitted.
  (let [path [:event-subscribers :runs]
        runs (get-in model path)]
    (if-not (some section-pattern-run? runs)
      model
      (let [{:keys [playing? source source-epoch]} (:transport model)
            scope {:show-epoch (:epoch model) :clock [(or source :manual) source-epoch (section-clock-session runtime model)]}
            connection (:connections runtime)
            capture-status (audio/status (connections/audio connection))
            min-confidence (get-in capture-status [:config :analyzer-options :beat-clock-confidence-min] 0.5)
            active? (and (:section-patterns runtime) (true? playing?) (integer? source-epoch)
                         (number? clock-confidence) (>= clock-confidence min-confidence)
                         (not (get-in model [:settings :section-patterns :override?])))
            projection (when active?
                         (when-let [{:keys [reference-state reference-now-ms]} (reference-evidence runtime (:epoch model))]
                           (reference-position/snapshot reference-state reference-now-ms)))
            fence (select-keys projection [:provenance :occurrence :generation])
            capture-stream (section-capture-stream connection capture-status)]
        (assoc-in model path
                  (filterv (fn [{:keys [event] :as run}]
                             (or (not (section-pattern-run? run))
                                 (let [{:keys [mode reference] :as receipt} (:data event)]
                                   (and active? (= scope (:scope receipt))
                                        (case mode
                                          :causal (and (some? capture-stream) (= capture-stream (:stream receipt)))
                                          :reference (and (= :locked (:status projection))
                                                          (= fence (:fence receipt))
                                                          (= reference (:reference projection)))
                                          false)))))
                           runs))))))

(declare submit!)

(defn- sync-envelope [runtime epoch]
  (let [model (:model @(:state runtime))]
    (when (and @(:running runtime) (= epoch (:epoch model)))
      {:command-id (str (UUID/randomUUID)) :show-id (:show-id model)
       :epoch epoch :time-ms (now-ms runtime)})))

(defn- acknowledge-sync! [runtime manager command ack epoch]
  (when (and (= :cue/launch (:op command)) (some? (get-in command [:source :note])))
    (when-let [envelope (sync-envelope runtime epoch)]
      (live-sync/acknowledge! manager (get-in command [:source :note])
                         (assoc ack :sync-run-id (get-in command [:source :sync-run-id])) envelope))))

(declare live-run-clip! live-parameter-device-value! live-capture-playback! release-capture-runs! interrupt-capture-return!)

(defn- capture-forwarding?
  "Does the companion's recent status confirm it still knows the bound
  capture host (and, with :playing, that a clip plays there)? true or false
  from a fresh status, nil when no fresh status says (before the first poll,
  the bridge offline, inspections failing). A reloaded companion forgets its
  host and forwards nothing in Live mode."
  ([runtime] (capture-forwarding? runtime nil))
  ([runtime playing]
   (when-let [{:keys [capture-host capture-playing?]}
              (live-sync/companion-capture (connections/sync (:connections runtime)))]
     (boolean (and capture-host (get-in @(:phrase-capture runtime) [:binding :tracks capture-host])
                   (or (not= :playing playing) capture-playing?))))))

(defn- capture-clip-event?
  "A clip start or stop the companion reports for the capture host, not a run track."
  [runtime event]
  (boolean (or (:capture? event)
               (when-let [state (:phrase-capture runtime)]
                 (get-in @state [:binding :tracks (:track-id event)])))))

(defn- push-sync-event!
  "Hand one event to the owner's next cycle, as bridge events arrive."
  [runtime epoch event]
  (locking (:sync-input runtime)
    (let [before @(:sync-input runtime)]
      (when (and (= epoch (:epoch before)) (< (count (:events before)) 256))
        (reset! (:sync-input runtime) (update before :events conj event))
        true))))

(defn sync-callbacks
  "Bounded external transport callbacks. Commands enter the same owner queue;
  the callback never waits for rendering or writes the show model."
  [runtime]
  (let [runs (:live-runs runtime)
        ownership #(vector (get-in @(:state runtime) [:model :epoch])
                           (some-> runs deref :device-layout-session)
                           (some-> (:phrase-capture runtime) deref :generation))
        [epoch device-session capture-generation]
        (if-let [lock (some-> runs deref :player-lock)]
          (locking lock (ownership))
          (ownership))
        manager (connections/sync (:connections runtime))
        current? #(and @(:running runtime) (= epoch (get-in @(:state runtime) [:model :epoch])))]
    {:envelope! #(sync-envelope runtime epoch)
     :pads (fn [mappings] (ableton/mapped-pads (get-in @(:state runtime) [:model :registry]) mappings))
     :resolve-instance! (fn [cue-id]
                          (when (current?)
                            (->> (vals (get-in @(:state runtime) [:model :instances]))
                                 (filter #(and (= cue-id (:cue-id %)) (= :running (:phase %))))
                                 (sort-by :order) last :id)))
     :run-clip! (fn [event]
                  (when (current?)
                    (if (capture-clip-event? runtime event)
                      (when (= "clip-stopped" (name (:type event)))
                        (release-capture-runs! runtime capture-generation :clip-stopped))
                      (live-run-clip! runtime event device-session))))
     ;; True when the event is clip playback from a capture track, which the
     ;; capture decoder takes instead of the pad mappings (#680).
     :capture-playback! (fn [event]
                          (and (current?) (live-capture-playback! runtime event capture-generation)))
     ;; The bridge's surface changed hands (refused handoffs rolled back
     ;; included): capture playback runs end (#680), except on a handoff into
     ;; Live mode while the companion confirms it forwards the bound capture
     ;; clip, whose own note-offs will still arrive.
     ;; Back to lighting the companion forwards all host playback, so held
     ;; runs end with their own note-offs while the binding is current.
     :surface-mode! (fn [mode]
                      (when (and (current?)
                                 (if (= :live mode)
                                   (not (true? (capture-forwarding? runtime :playing)))
                                   (nil? (get-in @(:phrase-capture runtime) [:binding]))))
                        (release-capture-runs! runtime capture-generation :surface-handoff)))
     :parameter-device! (fn [event] (when (current?) (live-parameter-device-value! runtime event device-session)))
     :events! (fn [event]
                (when (current?)
                  (when (= :live/capture-return-lost (:type event))
                    (interrupt-capture-return! runtime capture-generation (:reason event)))
                  (push-sync-event! runtime epoch event)))
     :commands! (fn [commands]
                  (if-not (current?) false
                    (reduce (fn [accepted? command]
                              (let [reply (submit! runtime (assoc command :expected-epoch epoch))]
                                (if (realized? reply)
                                  (let [ack @reply]
                                    (when (= :rejected (:status ack))
                                      (acknowledge-sync! runtime manager command ack epoch))
                                    (and accepted? (not= :rejected (:status ack))))
                                  accepted?))) true commands)))}))

(defn- pause-layer! [runtime model]
  (when-let [look (pause-look/ambient-look model)]
    (let [fixtures (get-in model [:rig :fixtures])
          cache (:pause-layer-cache runtime)
          previous @cache]
      (if (and (identical? fixtures (:fixtures previous)) (= look (:look previous)))
        (:block previous)
        (let [block (pause-look/ambient-layer fixtures look)]
          (vreset! cache {:fixtures fixtures :look look :block block})
          block)))))

(defn- source-clock-model [runtime model time-ms segment]
  (let [{:keys [selected-source selection-epoch clock follow-transport?]}
        (session/clock-at (connections/sync (:connections runtime)) time-ms)
        local-fallback? (and (false? follow-transport?) (or (nil? clock) (:stale? clock)))
        before (:transport model)
        model (assoc-in model [:transport :source-selection-epoch] selection-epoch)
        [local-clock segment] (when (or (= :manual selected-source) local-fallback?)
                                (advance-transport model time-ms segment))]
    (if-let [captured (cond
                        (= :manual selected-source)
                        (assoc local-clock :source :manual :source-epoch 0 :confidence 1.0)

                        local-fallback?
                        ;; Tempo-only Link must never change local playback just
                        ;; because a peer has not arrived or has disconnected.
                        (assoc local-clock :source selected-source :source-epoch nil :confidence nil)

                        clock
                        (cond-> (assoc clock :source selected-source)
                          (false? follow-transport?) (assoc :playing? (get-in model [:transport :playing?]))
                          (and (false? follow-transport?) (false? (get-in model [:transport :playing?])))
                          (assoc :beat (get-in model [:transport :beat]))))]
      (let [source-changed? (or (not= (:source before :manual) (:source captured))
                                (not= (:source-selection-epoch before 0) selection-epoch))
            source-discontinuity? (or source-changed?
                                      (not= (:source-epoch before 0) (:source-epoch captured))
                                      (and (some? follow-transport?) (not local-fallback?) (:playing? captured)
                                           (or (false? (:playing? before)) (:link-phase-held? before))))
            backward? (< (:beat captured) (:beat before))
            discontinuity? (or source-discontinuity? backward?)
            ;; A small backward correction from the same running source is a
            ;; phase nudge (#936): it rebases, but grid launches keep their target.
            nudge? (and backward? (not source-discontinuity?)
                        (subscribers/phase-nudge? (- (:beat captured) (:beat before))))
            confidence (:confidence captured)
            captured (select-keys captured [:time-ms :beat :bpm :playing? :meter :source :source-epoch])
            ;; Entering tempo-only fallback advances the local beat. Fence the
            ;; former peer's work, but keep the scheduler's phase tolerance.
            explicit-seek? (and source-discontinuity? (or source-changed? (not local-fallback?)))
            clock-rebase (when discontinuity?
                           (assoc captured :discontinuity? (boolean explicit-seek?)))
            ;; Rebase from the original model once, before applying the captured beat.
            model (if clock-rebase
                    (show-clock/rebase model clock-rebase)
                    (update model :transport merge captured))]
        (when discontinuity? (vswap! (:presentation-clock runtime) inc))
        (when (and discontinuity? (not nudge?)) (vswap! (:grid-clock runtime) inc))
        ;; A local Play command may already have flipped :playing? before the
        ;; subsequent Link sample arrives. Remember that musical anchors were
        ;; frozen until we have the resumed peer phase to rebase them against.
        [(if (and (false? follow-transport?) (false? (:playing? captured)))
           (assoc-in model [:transport :link-phase-held?] true)
           (update model :transport dissoc :link-phase-held?))
         confidence clock-rebase segment])
      [(update model :transport assoc :time-ms time-ms :playing? false
               :source selected-source :source-epoch nil)
       nil nil nil])))

(defn- consume-sync! [runtime model]
  (let [captured (locking (:sync-input runtime)
                   (let [before @(:sync-input runtime)]
                     (reset! (:sync-input runtime) {:epoch (:epoch model) :events []}) before))]
    (if (and (= (:epoch model) (:epoch captured)) (seq (:events captured)))
      (-> (reduce (fn [acc event]
                    (staging/collect acc :sync {:kind :sync :id (or (:source-id event) :sync)} [event]))
                  model (:events captured))
          (assoc-in [:variables :sync :events] (:events captured))
          (routing/admit-sync (:events captured))) model)))

(declare advance-capture-player! report-capture-drops!)

(defn- observer-error!
  "Report an observer failure in status. With background observers the
  worker keeps it until the owner's next cycle publishes it, since only the
  owner writes the committed state."
  [runtime k error]
  (if-let [worker (:observer-worker runtime)]
    (swap! (:errors worker) assoc k (error-data error))
    (swap! (:state runtime) assoc-in [:status k] (error-data error))))

(defn- observe-phrase-capture!
  "Fold the committed model into the capture buffer and record what it cost,
  then decode queued capture-clip playback. The fold is pure; a failure is
  reported in status and never stops a frame."
  [runtime model]
  (when-let [state (:phrase-capture runtime)]
    (when (:enabled? @state)
      (let [start (System/nanoTime)]
        (try
          (let [buffer (phrase-capture/observe-model (:buffer @state) model)
                ns (- (System/nanoTime) start)]
            (swap! state (fn [s] (-> s (assoc :buffer buffer)
                                     (update :cost #(-> % (update :samples inc) (update :total-ns + ns)
                                                        (update :max-ns max ns) (assoc :last-ns ns))))))
            (advance-capture-player! runtime state model)
            (report-capture-drops! runtime state model))
          (catch Exception error
            (observer-error! runtime :phrase-capture-error error)))))))

(defn- run-clip-envelope [runtime model]
  {:command-id (str (UUID/randomUUID)) :show-id (:show-id model) :epoch (:epoch model) :time-ms (now-ms runtime)})

(def ^:private run-clip-inbox-limit 256)

(defn- advance-run-player!
  "Playback of run clips, after each committed frame: on the owner, or with
  :background-observers on the observer thread (or whichever thread settles
  the observers). Decode the queued run-clip events, bind
  launch receipts from their reply promises (accepted or rejected), and send
  the moves and releases playing takes have reached. The player lock is held
  only while the pure player runs; commands are submitted after it is
  released, so a callback or a sync can never wait on the owner while the
  owner waits on them. An end the owner queue refused is sent again while
  its instance still runs, so a replayed cue cannot keep running."
  [runtime state model]
  (when (:player @state)
    (let [envelope #(run-clip-envelope runtime model)
          instances (:instances model)
          ;; At most 8 attempts per end, so a refusal that persists cannot loop.
          resend (into [] (keep (fn [[_ {:keys [reply instance-id attempt]}]]
                                  (when (and (realized? reply) (= :rejected (:status @reply)) (contains? instances instance-id)
                                             (< (or attempt 1) 8))
                                    (merge (envelope) {:op :instance/end :instance-id instance-id ::attempt (inc (or attempt 1))
                                                       :source (get-in @state [:player :source])}))))
                       (:end-replies @state))
          _ (swap! state update :end-replies
                   (fn [rs] (into {} (remove (fn [[_ {:keys [reply]}]] (realized? reply))) rs)))
          commands (locking (:player-lock @state)
                     (let [[old _] (swap-vals! state assoc :inbox [])
                           replies (:replies old {})
                           played (reduce (fn [{:keys [player commands]} event]
                                            (let [r (live-runs/play player (:record old) event envelope)]
                                              {:player (:player r) :commands (into commands (:commands r))}))
                                          {:player (:player @state) :commands []}
                                          (:inbox old))
                           acked (reduce (fn [{:keys [player commands]} id]
                                           (let [reply (get replies id)]
                                             (if (and reply (realized? reply))
                                               (let [r (live-runs/acknowledge player @reply envelope)]
                                                 {:player (:player r) :commands (into commands (:commands r))})
                                               {:player player :commands commands})))
                                         {:player (:player played) :commands (:commands played)}
                                         (live-runs/pending-launches (:player played)))
                           advanced (live-runs/advance (:player acked) (get-in model [:transport :beat] 0) envelope
                                                       (set (keys (:instances model))))
                           pending (live-runs/pending-launches (:player advanced))]
                       (swap! state #(-> % (assoc :player (:player advanced))
                                         (update :replies (fn [rs] (select-keys rs pending)))))
                       (into (:commands acked) (:commands advanced))))]
      (doseq [c (into resend commands)]
        (let [reply (submit! runtime (-> c (dissoc ::attempt) (assoc :expected-epoch (:epoch model))))]
          (case (:op c)
            :cue/launch (swap! state assoc-in [:replies (:command-id c)] reply)
            :instance/end (swap! state assoc-in [:end-replies (:command-id c)]
                                 {:reply reply :instance-id (:instance-id c) :attempt (get c ::attempt 1)})
            nil))))))

(def ^:private device-inbox-limit 1024)

(def ^:private device-events-per-cycle 256)

(defn- device-catalog [model] (parameter-sources/waveform-options model))

(defn- device-layouts
  "Slot layouts follow the record's channels and the registry. They are
  refreshed only when either changed, not on every owner cycle."
  [s model]
  (let [registry (:registry model) channels (:channel-order (:record s))
        [r c] (:device-layout-key s)]
    (if (and (identical? r registry) (= c channels))
      s
      (-> s (update :devices live-devices/ensure-layouts model (:record s) (device-catalog model))
          (assoc :device-layout-key [registry channels])))))

(defn- restore-live-device-layouts! [state model]
  (swap! state assoc
         :devices (assoc (live-devices/new-state) :layouts (get-in model live-devices/saved-layouts-path {}))
         :device-layout-session (random-uuid) :device-layout-key nil :device-specs nil
         :device-inbox [] :device-inbox-dropped 0 :device-outbox {}
         :mirror nil :player nil :inbox [] :inbox-dropped 0 :replies {} :end-replies {}))

(declare live-bridge-connection)

(defn- device-writer
  "The runtime's one writer to Live parameter devices: a single daemon thread,
  so sends leave in the order the owner accepted them and never pile up."
  []
  (java.util.concurrent.Executors/newSingleThreadExecutor
   (reify java.util.concurrent.ThreadFactory
     (newThread [_ r] (doto (Thread. ^Runnable r "tolglow-live-parameter-devices") (.setDaemon true))))))

(defn- device-write-sequences [values]
  (into {} (keep (fn [{:keys [slot seq]}] (when seq [slot [seq]]))) values))

(defn- send-device-writes!
  "Send one batch, one request per run track in track order. A write that did
  not execute forgets only its own expected echo (by sequence number)."
  [runtime state session outbox]
  (let [send! (or (:device-send! @state)
                  (fn [payload]
                    (if (live-sync/bridge-connected? (connections/sync (:connections runtime)))
                      (live-connection/request! (live-bridge-connection runtime) :set-parameter-values payload)
                      {:status :rejected :code :not-connected})))]
    (doseq [[track-id {:keys [cue-id lane values parameter-layout-id]}] (sort-by key outbox)
            :while (identical? session (:device-layout-session @state))]
      (let [ordered (map val (sort-by key values))
            payload {:track-id track-id :expected-name (live-runs/lane-track-name cue-id lane)
                     :parameter-layout-id parameter-layout-id
                     :values (mapv #(dissoc % :slot :seq) ordered)}
            receipt (try (send! payload) (catch Exception error {:status :indeterminate :message (.getMessage error)}))
            status (:status receipt)
            sequences (device-write-sequences ordered)]
        (locking (:player-lock @state)
          (when (identical? session (:device-layout-session @state))
            (swap! state (fn [s]
                           (cond-> (-> (update-in s [:device-sends :requests] inc)
                                       (update-in [:device-sends :last-seq] (fnil max 0) (reduce max 0 (keep :seq ordered))))
                             (= :executed status)
                             (-> (update-in [:device-sends :executed] inc)
                                 ;; The companion suppresses echoes for slots covered by its receipt.
                                 (update :devices live-devices/writes-confirmed track-id (get-in receipt [:result :own]) sequences))
                             (= :not-connected (:code receipt)) (update-in [:device-sends :not-connected] inc)
                             (not= :executed status)
                             (-> (update-in [:device-sends :failed] inc)
                                 (assoc-in [:device-sends :last-failure] (select-keys receipt [:status :code :message]))
                                 (update :devices live-devices/forget-writes track-id sequences)))))))))))

(defn- drain-device-writes!
  "On the writer thread: send what waits, then look again, until the outbox
  is empty; only then may the owner schedule another drain."
  [runtime state]
  (try
    (loop []
      (let [[old _] (swap-vals! state assoc :device-outbox {})]
        (when (seq (:device-outbox old))
          (locking (:device-io-lock old)
            (send-device-writes! runtime state (:device-layout-session old) (:device-outbox old)))))
      (let [[old _] (swap-vals! state (fn [s] (if (empty? (:device-outbox s)) (assoc s :device-flush? false) s)))]
        (when (seq (:device-outbox old)) (recur))))
    (finally
      ;; Never leave the flag set by an escaped exception: the owner would stop
      ;; scheduling drains and writes would pile up unsent.
      (swap! state assoc :device-flush? false))))

(defn- device-present?
  "From the last sync: is device d bound to the inspected slot layout?"
  [mirror]
  (let [status (:parameter-devices mirror)
        layout-id (:parameter-layout-id mirror)]
    (fn [cue-id lane device]
      (let [{:keys [present stale]} (get status [cue-id lane])]
        (and (string? layout-id) (not (str/blank? layout-id)) (some #{device} present) (not (some #{device} stale)))))))

(defn- queue-device-writes [state layout-id writes]
  (reduce (fn [s {:keys [track-id cue-id lane values]}]
            (let [pending (get-in s [:device-outbox track-id])
                  same-layout? (= layout-id (:parameter-layout-id pending))
                  previous (:values pending)
                  replaced (if same-layout? (select-keys previous (map :slot values)) previous)]
              (-> s
                  (update :devices live-devices/forget-writes track-id (device-write-sequences (vals replaced)))
                  (assoc-in [:device-outbox track-id]
                            {:cue-id cue-id :lane lane :parameter-layout-id layout-id
                             :values (into (if same-layout? (or previous {}) {}) (map (juxt :slot identity)) values)}))))
          (assoc state :device-flush? true) writes))

(defn- advance-live-devices!
  "Step for parameter devices (#625) after each committed frame, on the owner
  or, with :background-observers, on the observer thread: decode slot values
  Live reported into commands, and collect Tolglow's accepted writes for Live.
  Only pure work happens here; requests to the companion leave on the
  runtime's one writer thread and commands go through submit!, so neither
  thread waits on Live."
  [runtime state model]
  (let [start (System/nanoTime)
        catalog (device-catalog model)
        lock (:player-lock @state)
        [commands start-writer decoded]
        (locking lock
          (if (not= (:epoch model) (get-in @(:state runtime) [:model :epoch]))
            [[] nil 0]
            (let [;; At most device-events-per-cycle values are decoded per owner
                  ;; step; the rest stay queued, in order, for the next one.
                  [old _] (swap-vals! state update :device-inbox #(vec (drop device-events-per-cycle %)))
                  events (vec (take device-events-per-cycle (:device-inbox old)))
                  s (device-layouts @state model)
                  ctx {:model model :record (:record s) :mirror (:mirror s) :player (:player s) :catalog catalog
                       :now-ms (now-ms runtime) :present? (device-present? (:mirror s))
                       :envelope-fn #(run-clip-envelope runtime model)}
                  in (if (or (seq events) (live-devices/waiting? (:devices s)))
                       ;; Live's data never costs the cycle its Tolglow writes.
                       (try (live-devices/ingest (:devices s) ctx events)
                            (catch Exception error
                              {:state (-> (:devices s) (update-in [:counts :ingest-errors] (fnil inc 0))
                                          (assoc :last-error (.getMessage error)))
                               :commands []}))
                       {:state (:devices s) :commands []})
                  {:keys [writes] :as out} (live-devices/mirror-writes (:state in) ctx)
                  layout-id (get-in s [:mirror :parameter-layout-id])
                  [previous _] (swap-vals! state (fn [s']
                                                  (cond-> (assoc s' :devices (:state out) :device-layout-key (:device-layout-key s))
                                                    (seq writes) (queue-device-writes layout-id writes))))]
              [(:commands in) (when (and (seq writes) (not (:device-flush? previous))) (:device-writer previous))
               (count events)])))]
    (doseq [c commands]
      (submit! runtime (assoc c :expected-epoch (:epoch model))))
    (when start-writer
      (.execute ^java.util.concurrent.ExecutorService @start-writer #(drain-device-writes! runtime state)))
    (let [ns (- (System/nanoTime) start)]
      (swap! state update :device-cost #(-> % (update :samples inc) (update :total-ns + ns) (update :max-ns max ns)
                                            (update :max-values (fnil max 0) decoded) (update :values (fnil + 0) decoded))))))

(defn- queue-device-event [state event]
  (if (< (count (:device-inbox state)) device-inbox-limit)
    (update state :device-inbox conj event)
    (update state :device-inbox-dropped inc)))

(defn live-parameter-device-value!
  "Queue one slot value a Tolglow parameters device reported through the
  companion (#625) for the owner, which decodes it at its next cycle
  (live-devices/ingest): automation playback steers the run its clip
  launched, a performer's turn in Live is a performance the run record keeps.
  The Live bridge calls this for `parameter-device` callbacks; the REPL can
  call it with the same event:
    {:type :parameter-device-value :track-id t :slot n :value v
     :parameter-layout-id layout
     :automation-state 0|1|2 :watch-session w :serial k}
  At most 1024 events wait; more are counted and dropped."
  ([runtime event]
   (let [{:keys [device-layout-session mirror]} (some-> runtime :live-runs deref)]
     (live-parameter-device-value! runtime (merge (select-keys mirror [:parameter-layout-id]) event) device-layout-session)))
  ([runtime event session]
   (let [state (:live-runs runtime)]
     (if-not (and state (:enabled? @state))
       {:status :ignored :reason :disabled}
       (let [event (update event :type #(if (string? %) (keyword %) %))
             [old _] (swap-vals! state (fn [s] (cond-> s
                                                (identical? session (:device-layout-session s)) (queue-device-event event))))]
         (cond
           (not (identical? session (:device-layout-session old))) {:status :ignored :reason :stale-show}
           (< (count (:device-inbox old)) device-inbox-limit) {:status :queued}
           :else {:status :dropped :reason :inbox-full}))))))

(defn- observe-live-runs!
  "Fold the committed model into the run record. Pure fold; a failure is
  reported in status and never stops a frame."
  [runtime model]
  (when-let [state (:live-runs runtime)]
    (when (:enabled? @state)
      (let [start (System/nanoTime)]
        (try
          (let [{:keys [record take-watches]} @state
                watches (some-> take-watches deref)
                {:keys [record bound completed]} (if (seq watches)
                                                   (live-runs/observe-with-completions record model
                                                                                       (update-vals watches #(deref (:instance %))))
                                                   {:record (live-runs/observe-model record model)})
                ns (- (System/nanoTime) start)]
            (swap! state (fn [s] (-> s (assoc :record record)
                                     (update :cost #(-> % (update :samples inc) (update :total-ns + ns)
                                                        (update :max-ns max ns) (assoc :last-ns ns))))))
            (doseq [[watch-key instance-id] bound :when instance-id]
              (vreset! (:instance (get watches watch-key)) instance-id))
            (doseq [[watch-key take] completed
                    :let [watch (get watches watch-key)]]
              (deliver (:completion watch) take)
              (swap! take-watches #(if (identical? watch (get % watch-key)) (dissoc % watch-key) %)))
            (advance-run-player! runtime state model)
            (advance-live-devices! runtime state model))
          (catch Exception error
            (observer-error! runtime :live-runs-error error)))))))

(defn- fold-observers! [runtime model]
  (observe-phrase-capture! runtime model)
  (observe-live-runs! runtime model))

(defn- settle-observers!
  "Fold every committed model the background observers have not folded yet,
  in commit order, on the calling thread. The owner calls this before each
  cycle, outside its lock, and readers call it before reading a buffer or
  record, so each sees exactly what inline folding would have produced; the
  worker has normally finished already.

  It refuses to run on a thread holding the owner lock (a frame or event
  observer, say): a fold submits commands, which takes that lock, so waiting
  there for a fold in progress could deadlock. Models are taken one at a
  time, and a fold that throws anything is reported in status and does not
  keep the models after it from being folded."
  [runtime]
  (when-let [{:keys [pending lock]} (:observer-worker runtime)]
    (when (Thread/holdsLock (:lock runtime))
      (throw (ex-info "Read the run record and phrase capture outside the show owner lock" {})))
    (locking lock
      (loop []
        (let [[queued _] (swap-vals! pending #(if (seq %) (pop %) %))]
          (when-let [model (peek queued)]
            (try (fold-observers! runtime model)
                 (catch Throwable error (observer-error! runtime :observer-error error)))
            (recur)))))))

(defn- publish-observer-errors!
  "Write failures the background observers kept into status. Only the owner
  (or the thread stopping the show) calls this."
  [runtime]
  (when-let [errors (get-in runtime [:observer-worker :errors])]
    (when-let [failed (not-empty (first (swap-vals! errors (constantly {}))))]
      (swap! (:state runtime) update :status merge failed))))

(defn- observe-committed!
  "After the frame is handed to output: fold the committed model on the
  owner, or queue it for the background observers."
  [runtime model]
  (if-let [{:keys [pending executor]} (:observer-worker runtime)]
    (do ;; Failures of earlier folds, where inline folding would have put them.
        (publish-observer-errors! runtime)
        (swap! pending conj model)
        (.execute ^java.util.concurrent.ExecutorService @executor #(settle-observers! runtime)))
    (fold-observers! runtime model)))

(defn live-run-clip!
  "Queue one run-clip playback event from the companion's run-track watch
  (live-runs/player) for the owner. The event's :beat is stamped here with the
  show transport beat at arrival, the one place Live song time meets the show
  clock; Live's :song-beat is kept only for diagnostics. Decoding and every
  command happen after the next committed frame (on the owner, or on the
  observer thread with :background-observers), so this never waits for
  rendering. Needs a previous sync-live-runs!, which binds clips to takes.
  The Live bridge calls this for `run-clip` callbacks; the REPL can call it
  too. At most 256 events wait; more are counted and dropped."
  ([runtime event]
   (live-run-clip! runtime event (some-> runtime :live-runs deref :device-layout-session)))
  ([runtime event session]
   (let [state (:live-runs runtime)]
     (if-not (and state (:enabled? @state))
       {:status :ignored :reason :disabled}
       (let [model (:model @(:state runtime))
             {:keys [beat bpm playing? time-ms]} (:transport model)
             elapsed (if (and playing? time-ms) (/ (* (- (now-ms runtime) time-ms) (or bpm 120.0)) 60000.0) 0)
             event (-> event
                       (update :type #(if (string? %) (keyword %) %))
                       (assoc :beat (live-runs/snap (+ (or beat 0) (max 0 elapsed)))))
             [old _] (swap-vals! state (fn [s]
                                         (if (and (identical? session (:device-layout-session s)) (:player s))
                                           (cond-> (if (< (count (:inbox s)) run-clip-inbox-limit)
                                                     (update s :inbox conj event)
                                                     (update s :inbox-dropped inc))
                                             ;; A clip start hands its track's slots back to Live playback (#625).
                                             (= :clip-started (:type event))
                                             (queue-device-event {:type :clip-started :track-id (:track-id event)}))
                                           s)))]
         (cond
           (not (identical? session (:device-layout-session old))) {:status :ignored :reason :stale-show}
           (nil? (:player old)) {:status :ignored :reason :not-synced}
           (< (count (:inbox old)) run-clip-inbox-limit) {:status :queued}
           :else {:status :dropped :reason :inbox-full}))))))

(def ^:private capture-inbox-limit
  "Capture playback events waiting to be decoded after the next committed
  frame (on whichever thread settles observers). Past it a controller value
  a later value replaces goes first, then the oldest controller, then the
  oldest launch (each counted). Releases can use the space up to the hard limit."
  512)

(def ^:private capture-inbox-hard-limit 4096)

(defn- capture-release? [{:keys [type velocity]}]
  (or (= ::release type) (= :note-off type) (and (= :note-on type) (not (pos? (or velocity 0))))))

(defn- superseded-controller
  "Index of the oldest controller value a later value of the same controller
  and channel replaces before any launch (so no launch took it), counting
  the incoming event as the latest, or nil. Controllers coalesce by number,
  so a coarse value can go while its fine value stays: at most one transient
  value within one coarse step, which the decoder's collapse of a value's
  coarse and fine writes usually hides."
  [inbox event]
  (let [key (juxt :channel :controller)
        launch? #(and (= :note-on (:type %)) (pos? (or (:velocity %) 0)))]
    (loop [i (dec (count inbox))
           later (if (= :cc (:type event)) #{(key event)} #{})
           found nil]
      (if (neg? i)
        found
        (let [e (nth inbox i)]
          (cond
            (launch? e) (recur (dec i) #{} found)
            (= :cc (:type e)) (recur (dec i) (conj later (key e)) (if (contains? later (key e)) i found))
            :else (recur (dec i) later found)))))))

(defn- enqueue-capture
  "Add one event (or a ::release marker) to the capture inbox, keeping
  releases and launches: on overflow a controller value a later one replaces
  goes first, then the oldest controller, then the oldest launch. At the hard
  limit, a release with no evictable event left collapses the backlog into one
  release of every capture run. Count the MIDI events it replaces."
  [s event]
  (let [inbox (:inbox s)
        release? (capture-release? event)
        oldest (fn [pred] (first (keep-indexed (fn [i e] (when (pred e) i)) inbox)))
        drop-at (fn [i] (-> s (assoc :inbox (conj (into (subvec inbox 0 i) (subvec inbox (inc i))) event))
                            (update :inbox-dropped inc)))
        launch? #(and (= :note-on (:type %)) (pos? (or (:velocity %) 0)))
        i (when (>= (count inbox) capture-inbox-limit)
            (or (superseded-controller inbox event) (oldest #(= :cc (:type %))) (oldest launch?)))]
    (cond
      (< (count inbox) capture-inbox-limit) (update s :inbox conj event)
      i (drop-at i)
      (and release? (< (count inbox) capture-inbox-hard-limit)) (update s :inbox conj event)
      release? (-> s
                   (assoc :inbox [{:type ::release :reason :release-overflow}])
                   (update :inbox-dropped + (count (remove #(= ::release (:type %)) inbox))
                           (if (= ::release (:type event)) 0 1)))
      :else (update s :inbox-dropped inc))))

(defn- claim-capture
  "Pure claim of one bridge MIDI event: [state' claimed?]. Every companion
  event comes from the companion's own track, so an event from a track the
  binding does not hold (or under another name) means the Set was reloaded,
  the device moved or the track changed: the binding is dropped and its runs
  released. Clip playback named like a capture track that no binding holds
  is claimed and dropped, never handed to the pad mappings."
  [s event]
  (let [{:keys [binding desired player]} s
        {:keys [origin track-id track-name]} event
        bound-name (get-in binding [:names track-id])
        stale? (and binding track-id (or (not (contains? (:tracks binding) track-id))
                                          (and track-name bound-name (not= track-name bound-name))))
        s (if stale?
            (cond-> (assoc s :binding nil :stale {:reason :track-changed :track-id track-id :track-name track-name})
              player (-> (update :player #(phrase-clip/rebind-player % (:layout %) {}))
                         (enqueue-capture {:type ::release :reason :binding-stale})))
            s)
        capture-name? (and (string? track-name) (some #(= track-name (:name %)) (:tracks desired)))]
    (cond
      (not= :live-playback origin) [s false]
      (and (not stale?) (:player s) (get-in s [:binding :tracks track-id])) [(enqueue-capture s event) true]
      capture-name? [(update s :unbound-dropped inc) true]
      :else [s false])))

(defn live-capture-playback!
  "Offer one MIDI event the Live bridge received to the capture decoder
  (#680). Returns true when it is claimed: clip playback (origin
  :live-playback) from a capture track the last setup bound, queued for the
  owner, or playback from a track named like a capture track while no valid
  binding holds it, which is dropped and counted. The bridge leaves a claimed
  event out of its pad mappings. Anything else returns false. Queued events
  are decoded after the next committed frame, on whichever thread settles
  observers (see advance-capture-player!). An event from
  another track than the bound one (a Set reload, a moved companion) drops
  the binding until the next setup. Beyond 512 events, evict a superseded
  controller value, the oldest controller or the oldest launch, in that
  order. If 4096 events wait and a release cannot evict any of them, replace
  the backlog with one release of every capture run. The
  Live bridge calls this for every MIDI callback; the REPL can call it with
  the same event:
    {:type :note-on|:note-off|:cc :note n :velocity v :controller c :value v
     :channel 1 :origin :live-playback :track-id id :track-name name :time-ms t}"
  ([runtime event]
   (live-capture-playback! runtime event (some-> runtime :phrase-capture deref :generation)))
  ([runtime event generation]
   (let [state (:phrase-capture runtime)
         kw #(if (string? %) (keyword %) %)]
     (if-not (and state (:enabled? @state))
       false
       (let [event (-> event (update :type kw) (update :origin kw))]
         ;; A stale binding rewrites the player: under the player lock, briefly.
         (locking (:player-lock @state)
           (loop []
             (let [old @state]
               ;; A retired callback is consumed without forwarding it to the pads.
               (if-not (identical? generation (:generation old))
                 true
                 (let [[new claimed?] (claim-capture old event)]
                   (if (compare-and-set! state old new) claimed? (recur))))))))))))

(defn- release-capture-runs!
  "Queue a release of every capture-decoder run, in order with playback (a
  clip stop, a surface handoff or a dropped binding). The ends are sent when
  observers next settle, after the next committed frame."
  [runtime generation reason]
  (when-let [state (:phrase-capture runtime)]
    (when-let [lock (:player-lock @state)]
      (locking lock
        (let [capture @state]
          (when (and (identical? generation (:generation capture)) (:player capture))
            (swap! state enqueue-capture {:type ::release :reason reason})
            true))))))

(defn- interrupt-capture-return!
  "Discard queued playback from the interrupted return and release its held
  runs even when their launch receipts are still pending. Keep track bindings
  so a reconnect to the same Set can resume without changing the layout."
  [runtime generation reason]
  (when-let [state (:phrase-capture runtime)]
    (when-let [lock (:player-lock @state)]
      (locking lock
        (let [capture @state]
          (when (and (identical? generation (:generation capture)) (:player capture))
            (swap! state assoc :inbox [{:type ::release :reason reason}])))))))

(def ^:private capture-batch-window-ms
  "A wall-clock bound on arrival time (the bridge's receive clock), not a
  musical unit: consecutive capture playback events that reached Tolglow
  within this many milliseconds of the first of their batch are decoded as
  one beat. It only groups events already queued at the owner cycle and
  never delays one. 10 ms keeps one Live beat's burst together across a JVM
  pause; a short note whose note-off lands in the same batch is still ended
  (phrase-clip/play applies a note-off after its same-batch launch)."
  10.0)

(defn- playback-batches
  "Split queued playback into the events Live played together: consecutive
  events that arrived within capture-batch-window-ms of the first of their
  batch. The decoder
  orders each batch as one beat (releases, controllers, launches), so a short
  note whose start and end reach one owner cycle still starts first. A
  release marker is a batch of its own."
  [events]
  (reduce (fn [batches event]
            (let [batch (peek batches)
                  t (:time-ms event)
                  t0 (:time-ms (first batch))
                  marker? #(= ::release (:type %))]
              (if (and batch (not (marker? event)) (not (marker? (first batch)))
                       (or (and (nil? t) (nil? t0)) (and t t0 (<= (Math/abs (double (- t t0))) capture-batch-window-ms))))
                (conj (pop batches) (conj batch event))
                (conj batches [event]))))
          [] events))

(declare push-sync-event!)

(defn- advance-capture-player!
  "Decoding of capture-clip playback after each committed frame: on the
  owner, or with :background-observers on the observer thread (or whichever
  thread settles the observers: Studio HTTP, Push MIDI or the REPL through
  capture-action!), as advance-run-player! does. Queued events become
  launches, values and releases with origin :live-playback, release markers
  end every run, and launch receipts bind the runs they started
  (phrase-clip/player). An end the owner queue refused is sent again while
  its instance runs, at most 8 times. A new epoch forgets runs of the old
  one. Commands are submitted after the player lock is released; new drops
  are reported as a :live/capture-playback-dropped event."
  [runtime state model]
  (when (:player @state)
    (let [envelope (fn [_] (run-clip-envelope runtime model))
          epoch (:epoch model)
          instances (:instances model)
          resend (into [] (keep (fn [[_ {:keys [reply instance-id attempt source]}]]
                                  (when (and (realized? reply) (= :rejected (:status @reply)) (contains? instances instance-id)
                                             (< attempt 8))
                                    (merge (envelope nil) {:op :instance/end :instance-id instance-id :source source
                                                           ::attempt (inc attempt)}))))
                       (:end-replies @state))
          _ (swap! state update :end-replies (fn [rs] (into {} (remove (fn [[_ {:keys [reply]}]] (realized? reply))) rs)))
          commands
          (locking (:player-lock @state)
            (let [[old _] (swap-vals! state assoc :inbox [])
                  ;; Runs and queued events of an earlier epoch (a restart) are gone.
                  fresh? (and (:player-epoch old) (not= epoch (:player-epoch old)))
                  player (cond-> (:player @state)
                           fresh? (assoc :runs [] :held {} :registers {} :lane-values {}))
                  replies (if fresh? {} (:replies old))
                  inbox (if fresh? [] (:inbox old))
                  played (reduce (fn [{:keys [player commands]} batch]
                                   (let [r (if (= ::release (:type (first batch)))
                                             (phrase-clip/release-all player envelope)
                                             (phrase-clip/play player batch envelope))]
                                     {:player (:player r) :commands (into commands (:commands r))}))
                                 {:player player :commands []}
                                 (playback-batches inbox))
                  pending #(set (keep (fn [run] (when-not (:instance-id run) (:command-id run))) (:runs %)))
                  acked (reduce (fn [{:keys [player commands] :as acc} id]
                                  (let [reply (get replies id)]
                                    (if (and reply (realized? reply))
                                      (let [r (phrase-clip/acknowledge player @reply envelope)]
                                        {:player (:player r) :commands (into commands (:commands r))})
                                      acc)))
                                played (sort (pending (:player played))))]
              (swap! state #(-> % (assoc :player (:player acked) :player-epoch epoch
                                         :replies (select-keys replies (pending (:player acked))))
                                (update-in [:playback :events] + (count (remove (comp #{::release} :type) inbox)))
                                (update-in [:playback :commands] + (count (:commands acked)))))
              (:commands acked)))]
      (doseq [c (into resend commands)]
        (let [reply (submit! runtime (-> c (dissoc ::attempt) (assoc :expected-epoch epoch)))]
          (case (:op c)
            :cue/launch (swap! state assoc-in [:replies (:command-id c)] reply)
            :instance/end (swap! state assoc-in [:end-replies (:command-id c)]
                                 {:reply reply :instance-id (:instance-id c) :attempt (get c ::attempt 1) :source (:source c)})
            nil))))))

(defn- report-capture-drops!
  "Announce capture playback dropped since the last cycle, on overflow or
  for want of a binding, as a :live/capture-playback-dropped event."
  [runtime state model]
  (let [{:keys [inbox-dropped unbound-dropped reported-dropped]} @state
        dropped (+ inbox-dropped unbound-dropped)]
    (when (> dropped (or reported-dropped 0))
      (swap! state assoc :reported-dropped dropped)
      (push-sync-event! runtime (:epoch model) {:type :live/capture-playback-dropped :dropped inbox-dropped
                                                :unbound-dropped unbound-dropped}))))

(defn- accepted-since
  "IDs of the commands `after` accepted that `before` had not, in acceptance
  order. Accepted commands append to the history order, so within an epoch
  they are its tail after the last ID `before` held: reading them costs the
  new commands, not a pass over the bounded history."
  [before after]
  (let [order (get-in after [:control :history-order])]
    (if (= (:epoch before) (:epoch after))
      (let [known (get-in before [:control :history])]
        (reverse (take-while #(not (contains? known %)) (if (vector? order) (rseq order) (reverse order)))))
      order)))

(defn- observe-sync-commands! [runtime before after receipts events fired-outcomes]
  (let [manager (connections/sync (:connections runtime))
        epoch (:epoch after)
        fired (filter #(= epoch (get-in % [:ack :epoch])) fired-outcomes)
        fired-ids (into #{} (map #(get-in % [:ack :command-id])) fired)
        history (get-in after [:control :history])
        gesture-writes (into {} (keep (fn [[_ ack _ _ write]]
                                        (when write [(:command-id ack) write])))
                             receipts)
        from-history (keep #(when-not (fired-ids %) (get history %)) (accepted-since before after))
        outcomes (if (seq fired) (sort-by #(get-in % [:ack :revision]) (concat fired from-history)) from-history)]
    (doseq [[_ ack command] receipts :when (#{:rejected :pending :cancelled} (:status ack))]
      (acknowledge-sync! runtime manager command ack epoch))
    ;; Include automation, composition and controller commands, not only HTTP.
    (doseq [{:keys [command ack]} outcomes]
      (let [write (get gesture-writes (:command-id command))
            command (cond-> command write (assoc :op :param/set :value (:value write)))
            instance (get-in after [:instances (:instance-id ack)])
            timing (or (:duration instance) (when-let [ms (:duration-ms instance)] {:ms ms}))]
        (live-sync/record! manager (cond-> command
                               (:instance-id command)
                               (assoc :cue-id (or (get-in after [:instances (:instance-id command) :cue-id])
                                                  (get-in before [:instances (:instance-id command) :cue-id])))
                               (and (= :cue/launch (:op command)) timing) (assoc :recording-duration timing))
                      ack))
      (acknowledge-sync! runtime manager command ack epoch))
    (doseq [{:keys [type emitter data]} events
            :when (and (= {:kind :runtime :id :cue-timing} emitter)
                       (#{:cue/launch-cancelled :cue/launch-missed} type))
            :let [source (cue-timing/source after (:command-id data))]
            :when source]
      (acknowledge-sync! runtime manager {:op :cue/launch :source source} data epoch))))

(def ^:private device-retirement-stop-ms
  "How long stop! waits for queued device retirements."
  1000)

(defn- detach-devices!
  "Owner lock only: take every connected session out of the device map and
  mark its ID :closing in the same critical section, so no connect can claim
  the ID before retire-devices! has closed the old session (#226)."
  [runtime]
  (let [detached (vals (first (swap-vals! (:devices runtime) (constantly {}))))]
    (when-let [state (:device-retirement-state runtime)]
      (swap! state update :closing into (map device-session-id detached)))
    detached))

(defn- run-retirement-lane!
  "Run one session ID's queued retirement tasks in order until its queue is
  empty, then drop the lane and wake stop!. Each task records its own errors."
  [runtime id]
  (let [lanes (:device-retirement-lanes runtime)]
    (loop []
      (when-let [task (peek (get-in @lanes [:lanes id]))]
        (try ((:run! task)) (catch Throwable _))
        (let [after (swap! lanes (fn [s]
                                   (let [queue (pop (get-in s [:lanes id]))]
                                     (if (seq queue) (assoc-in s [:lanes id] queue) (update s :lanes dissoc id)))))]
          (if (contains? (:lanes after) id)
            (recur)
            (let [^Object idle (:device-retirement-idle runtime)]
              (locking idle (.notifyAll idle)))))))))

(defn- start-lane-thread!
  "Start the daemon thread that runs session ID id's retirement lane."
  [runtime id]
  (.start (doto (Thread. ^Runnable #(run-retirement-lane! runtime id) (str "tolglow-device-retirement " id))
            (.setDaemon true))))

(defn- enqueue-retirement!
  "Append tasks, {:run! f :unstarted! g} maps, to session ID id's lane. The
  first task of an idle lane starts that lane's daemon thread, so a lane
  exists only while it has work and holds at most one thread. If no thread
  can start, the lane is dropped and each of its tasks records that it never
  ran; a close never runs on the caller, which may be the render thread.
  Returns whether stop! had already run."
  [runtime id tasks]
  (let [lanes (:device-retirement-lanes runtime)
        [before] (swap-vals! lanes update-in [:lanes id] (fnil into clojure.lang.PersistentQueue/EMPTY) tasks)]
    (when-not (contains? (:lanes before) id)
      (try (start-lane-thread! runtime id)
           (catch Throwable error
             (let [[dropped] (swap-vals! lanes update :lanes dissoc id)]
               (doseq [task (get-in dropped [:lanes id])]
                 (try ((:unstarted! task) error) (catch Throwable _))))
             (let [^Object idle (:device-retirement-idle runtime)]
               (locking idle (.notifyAll idle))))))
    (:stopped? before)))

(defn- retire-devices!
  "Close retired device sessions off the render thread that committed the
  retirement (#226), on one serial lane per session ID (#905). A display or
  MIDI write that never returns holds only its own session's lane: other
  sessions close and other restored devices reopen without waiting for it.
  reopen, {:session-id id :run! f}, queues f on id's lane after that ID's
  close, so a restored device reopens once the session it replaces has
  closed. Until its close returns, a session ID stays in :closing and
  connect-device! refuses it. The status :device-retirement counts sessions
  :pending, :retired, :failed (close threw, :last-error has :stage :close,
  or no lane thread could start, :stage :lane) and :reopen-failed (:stage
  :reopen). A retirement queued after stop! is counted as :late; its lane
  is still a daemon thread of its own."
  [runtime devices {reopen-id :session-id reopen! :run! :as reopen}]
  (when (or (seq devices) reopen)
    (let [state (or (:device-retirement-state runtime) (atom (new-device-retirement-state)))
          ids (mapv device-session-id devices)
          failed! (fn [state counter stage error]
                    (-> state (update counter (fnil inc 0))
                        (assoc :last-error {:stage stage
                                            :message (or (.getMessage ^Throwable error) (.getName (class error)))
                                            :class (.getName (class error))})))
          close-task (fn [device id]
                       {:run! (fn []
                                (let [error (try (close-device! device false) nil
                                                 (catch Throwable error error))]
                                  (swap! state (fn [s] (cond-> (-> s (update :pending dec) (update :closing disj id))
                                                         error (failed! :failed :close error)
                                                         (nil? error) (update :retired inc))))))
                        ;; The session was never closed: it keeps its ID in :closing.
                        :unstarted! (fn [error]
                                      (swap! state #(-> % (update :pending dec) (failed! :failed :lane error))))})
          reopen-task {:run! (fn []
                               (try (reopen!)
                                    (catch Throwable error (swap! state failed! :reopen-failed :reopen error))))
                       :unstarted! (fn [error] (swap! state failed! :reopen-failed :lane error))}
          ;; Grouped by ID in their original order; the reopen joins its own ID's lane.
          lanes (cond-> (reduce (fn [lanes [device id]] (update lanes id (fnil conj []) (close-task device id)))
                                {} (map vector devices ids))
                  reopen (update reopen-id (fnil conj []) reopen-task))]
      (swap! state #(-> % (update :pending + (count devices)) (update :closing into ids)))
      (if (:device-retirement-lanes runtime)
        (when (some true? (mapv (fn [[id tasks]] (enqueue-retirement! runtime id tasks)) lanes))
          (swap! state update :late (fnil inc 0)))
        ;; A runtime created before a REPL reload has no retirement lanes.
        (doseq [task (mapcat val lanes)] ((:run! task)))))))

(defn- finish-resource-work! [runtime retired candidates restored-generation restarted-generation]
  (when (and restarted-generation @(:running runtime))
    (try (connections/rebind-restart! (:connections runtime) restarted-generation
                                      (audio-callbacks runtime) (sync-callbacks runtime))
         (catch Exception error
           (when @(:running runtime)
             (swap! (:state runtime) assoc-in [:status :restart-input-error] (error-data error))))))
  ;; User/device callbacks can dispatch while they close. Never run this under
  ;; the model owner lock, and attempt every resource even after a failure.
  ;; Retired device sessions close on their own worker (retire-devices!).
  (doseq [cleanup (concat (map #(fn [] (connections/retire! %)) retired)
                          (map #(fn [] (connections/abort-prepared! %)) candidates))]
    (try (cleanup)
         (catch Exception error
           (swap! (:state runtime) assoc-in [:status :cleanup-error] (error-data error)))))
  (when (and restored-generation @(:running runtime)
             (= restored-generation (:generation (connections/status (:connections runtime)))))
    (try (connections/resume-audio! (:connections runtime) (audio-callbacks runtime))
         (connections/resume-sync! (:connections runtime) (sync-callbacks runtime))
         (catch Exception error
           (when @(:running runtime)
             (swap! (:state runtime) assoc-in [:status :audio-resume-error] (error-data error)))))))

(defn- reopen-restoring-device! [runtime {:keys [session-id lease after-restore!]}]
  ;; Startup can acquire a display process and must stay off the show clock.
  (when (and after-restore! (identical? lease (get @(:device-reconnects runtime) session-id)))
    (.start (doto (Thread.
                   (fn []
                     (try (after-restore! lease)
                          (catch Exception error
                            (locking (:lock runtime)
                              (when (identical? lease (get @(:device-reconnects runtime) session-id))
                                (swap! (:device-reconnects runtime) dissoc session-id)
                                (when @(:running runtime)
                                  (swap! (:state runtime) assoc-in [:status :device-reconnect-error]
                                         (error-data error))))))))
                   "tolglow-restored-device")
              (.setDaemon true)))))

(defn- capture-render-time [runtime time-ms slot]
  (if-not slot [time-ms nil]
    (let [physical ((get-in runtime [:publisher :now-ms]))
          remaining (- (:deadline-ms slot) physical)]
      (when (pos? remaining)
        [(+ (now-ms runtime) remaining) (assoc slot :inputs-at-ms physical)]))))

(defn- begin-presentation! [runtime model slot]
  (let [clock-id [@(:presentation-clock runtime) (get-in model [:transport :playing?])]
        options (merge {:period-ms (/ 1000.0 (:frame-rate runtime))}
                       (get-in model [:settings :output :presentation]))
        compiled (patch! runtime (get-in model [:rig :fixtures]))]
    (output-scheduler/begin-frame! (:publisher runtime) (:epoch model)
                                   compiled
                                   options (or (pause-look/blackout? model) (zero? (:master model)))
                                   (assoc slot :timeline-id clock-id :output-context @(:patch runtime)))))

(defn- with-random-priorities
  "Add the layer tiers random modulation controllers drew this frame to the
  waveform samples' frame-local priority overrides. A waveform binding on the
  same instance's priority wins. Hysteresis state (:priorities) is untouched."
  [samples modulation-result]
  (if-let [drawn (not-empty (:priority-overrides modulation-result))]
    (-> samples
        (update :priority-overrides #(merge drawn %))
        (assoc :random-priority-overrides drawn))
    samples))

(defn- last-good-inputs
  "Sample modulation for the frame that rejects a pending hot reload, from the
  same prior controller state as the candidate samples. Return the engine's
  reload fallback and the state behind it, or nil when both outcomes read the
  same inputs. Modulation whose own controllers cannot advance for that
  outcome keeps the candidate's samples. Ramp overlays do not follow a
  candidate, so both outcomes rest on the same ones. `spatial-overrides` are
  the spatial cues' committed parameter fields; `spatial-differs?` says a
  candidate changes the spatial inputs, which always needs a fallback."
  [model candidate candidate-samples samples ramp-params spatial-overrides spatial-differs? time-ms]
  (let [result (try (modulation/advance (:modulation model) (modulation/last-good-view model)
                                        {:time-ms time-ms :transport (:transport model)})
                    (catch clojure.lang.ExceptionInfo _ nil))
        sampled #(select-keys % [:overrides :priorities :priority-overrides])
        modulation-differs? (and result
                                 (or (not= (:state result) (:state candidate)) (not= (:overrides result) (:overrides candidate))
                                     (not= (:priority-overrides result) (:priority-overrides candidate))
                                     (not= (sampled samples) (sampled candidate-samples))))]
    (when (or modulation-differs? spatial-differs?)
      (let [[result samples] (if modulation-differs? [result samples] [candidate candidate-samples])
            samples (with-random-priorities samples result)
            overrides (merge-with merge ramp-params (:overrides result) (:overrides samples) spatial-overrides)]
        {:modulation result :parameter-samples samples :overrides overrides
         :frame (assoc modulation/last-good-frame
                       :keyframe-params overrides
                       ::engine/priority-overrides (:priority-overrides samples {}))}))))

(defn- cue-effect [model cue]
  (if-let [version (:effect-version cue)]
    (or (get-in model [:registry :versions [:effects (:effect-id cue) version]])
        (let [current (get-in model [:registry :effects (:effect-id cue)])]
          (when (= version (:version current)) current)))
    (get-in model [:registry :effects (:effect-id cue)])))

(defn- launch-effect [model command]
  (if-let [cue (get-in model [:registry :cues (:cue-id command)])]
    (cue-effect model cue)
    (get-in model [:registry :effects (:effect-id command)])))

(defn- launch-targets
  "The launch targets `command` resolves to, or ::unresolved."
  [model command]
  (try (get-in (targets/resolve-command model command) [:launch :targets])
       (catch Exception _ ::unresolved)))

(defn- command-program
  "The program a launch of `command` (a cue or effect launch) compiles, or nil."
  ([model command] (command-program model command (launch-targets model command)))
  ([model command targets]
   (let [effect (launch-effect model command)]
     (when (and effect (not= ::unresolved targets)) (programs/program effect {:targets targets})))))

(def ^:private scheduled-warm-limit
  "Scheduled launches added to the warm tier between rebuilds before the
  next frame rebuilds it, dropping what no longer applies (#774)."
  256)

(defn- take-launches
  "The distinct launches recorded live-run takes replay: cue and targets, the
  only parts of a take its program depends on."
  [takes]
  (into #{} (map (fn [take] {:op :cue/launch :cue-id (:cue-id take)
                             :launch (select-keys (:launch take) [:targets])}))
        (vals takes)))

(defn- warm-programs!
  "Compile ahead, off the frame, what a launch is likely to need (#774):
  every registered effect's untargeted program, each cue's fixture or group
  selection, each recorded live-run take's targets, and each quantized launch
  as soon as it is scheduled. A changed takes map only offers its distinct
  launches to the tier: under the autopilot a take's lifecycle steps and the
  takes cap change it several times a second, and a full rebuild per change
  kept the compile worker busy (#298); each change counts toward the
  scheduled-warm-limit rebuild that drops stale ones. The owner only compares identities and submits;
  the worker resolves selections from the immutable snapshot, reusing each
  cue's resolution while the cue, the rig and the scene groups it can name
  are unchanged. Volume selections follow moving volumes and are left to the
  launch."
  [runtime context model]
  (when (:submit context)
    (let [registry (:registry model)
          takes (some-> (:live-runs runtime) deref :record :takes)
          ;; What selector resolution reads, besides the cue (spatial.targets).
          basis [(:rig model) (get-in model [:extensions :tolglow.lighting-scenes/control :groups])]
          scheduled (cue-timing/scheduled-commands model)
          scheduled-key #(or (:command-id %) %)
          seen @(:scheduled-seen context)
          fresh (remove #(contains? seen (scheduled-key %)) scheduled)
          takes-changed? (not (identical? takes @(:warm-takes context)))]
      (reset! (:warm-takes context) takes)
      ;; Each takes change may warm launches no take still replays; counting
      ;; it lets a periodic rebuild drop them.
      (when (> (swap! (:scheduled-added context) + (count fresh) (if takes-changed? 1 0)) scheduled-warm-limit)
        (reset! (:warm-key context) ::rebuild))
      (if (programs/warm! context [registry basis]
                          (fn []
                            (swap! (:resolutions context) select-keys (keys (:cues registry)))
                            (concat
                             ;; In a stable order, so the worker's first-in-first-out queue is reproducible.
                             (map #(programs/program (val %) {}) (sort-by (comp str key) (:effects registry)))
                             (keep (fn [[id cue]]
                                     (when (and (:selector cue) (not (:volume-id (:selector cue))))
                                       (let [command {:op :cue/launch :cue-id id}]
                                         ;; The program follows the effect's current revision.
                                         (command-program model command
                                                         (programs/resolved! context id cue basis #(launch-targets model command))))))
                                   (sort-by (comp str key) (:cues registry)))
                             (keep #(command-program model %) (sort-by str (take-launches takes)))
                             (keep #(command-program model %) scheduled))))
        (reset! (:scheduled-added context) 0)
        ;; Ready programs are skipped, so a launch whose warm compile failed
        ;; or was skipped is offered again on the next change.
        (when takes-changed?
          (programs/warm-more! context #(keep (fn [launch] (command-program model launch))
                                              (sort-by str (take-launches takes))))))
      (reset! (:scheduled-seen context) (into #{} (map scheduled-key) scheduled))
      (when (seq fresh)
        (programs/warm-more! context (fn [] (keep #(command-program model %) fresh)))))))

(def ^:private rig-edit-idle-ms
  "Owner-clock milliseconds a held rig edit waits while its worker runs no
  task at all, neither starting nor finishing one, before it treats the
  worker as lost (#811): its work was dropped or never started."
  2000)

(def ^:private rig-edit-task-ms
  "Owner-clock milliseconds one worker task may run, with no other task
  starting or finishing, before a held rig edit treats the worker as hung
  (#811). Far longer than any compile; the edit's own patch compile is waited
  for regardless."
  10000)

(defn- rig-submit
  "The worker a rig edit compiles on, or nil when this show has no compile
  worker (auditions are built without one) and compiles on the owner."
  [runtime]
  (when runtime
    (some-> (:compile-worker runtime) compile-submit)))

(defn- running-programs
  "The programs the engine compiles for `model`'s instances, in launch order."
  [model]
  (into [] (comp (map #(programs/program (:definition %) %)) (distinct)) (sort-by :order (vals (:instances model)))))

(defn- compile-rig-patch
  "`fixtures`' patch, brightness gains, capability index (#798) and output
  retirement from the patch `cached` holds. Throws as `render/compile-patch`
  refuses the rig."
  [fixtures cached]
  (let [patch (render/compile-patch fixtures)]
    {:compiled patch :brightness-gains (preview/brightness-gains fixtures) :previous (:compiled cached)
     :capability-index (capability/rig-index fixtures)
     :retirement (retirement/plan (:retirement cached) (:compiled cached) patch)}))

(defn- prepared-patch
  "`compile-rig-patch` on the worker, or the failure the edit is refused
  with. {:unchecked true} when the worker could not finish it: the owner
  then compiles it itself."
  [fixtures cached]
  (try
    (compile-rig-patch fixtures cached)
    (catch Exception failure (if (instance? InterruptedException failure) {:unchecked true} {:failure failure}))
    (catch Throwable _ {:unchecked true})))

(defn- retire-rig-preparation!
  "Drop the preparation of a rig edit that will not be applied (#811): the
  held edit was refused, became a no-op or was replaced. Its queued compiles
  and warm-tier work stop."
  [runtime]
  (when-let [prepared (some-> (:rig-preparation runtime) deref)]
    (programs/retire! (:context prepared))
    (reset! (:rig-preparation runtime) nil)))

(defn- start-rig-preparation!
  "Compile, off the frame, what the edited rig in `model` needs before the
  owner applies the edit (#811): the patch and its capability index first,
  then each running effect's program on a new compiler context, both ahead
  of other queued compiles, and then that context's warm tier."
  [runtime submit model time-ms]
  (let [fixtures (get-in model [:rig :fixtures])
        cached @(:patch runtime)
        context (compiler-context fixtures (:batch? runtime) (:compute runtime) submit)
        patch (promise)
        prepared {:fixtures fixtures :rig (:rig model) :context context :patch patch
                  :since-frame (inc (get model :frame-number 0))
                  ;; Instances running when it was first held; later ones were
                  ;; launched on the old rig and are re-targeted at release.
                  :instance-ids (set (keys (:instances model))) :launches {}
                  :heartbeat-seen nil :heartbeat-at time-ms :patch-started (atom false)}]
    (retire-rig-preparation! runtime)
    (reset! (:rig-preparation runtime) prepared)
    (try (submit (programs/ahead (fn []
                                   (reset! (:patch-started prepared) true)
                                   (deliver patch (prepared-patch fixtures cached)))))
         (catch java.util.concurrent.RejectedExecutionException _ (deliver patch {:unchecked true})))
    (programs/prepare! context (running-programs model))
    (warm-programs! runtime context model)
    prepared))

(defn- install-rig-patch!
  "Make `patch` (from `compile-rig-patch`) the runtime's compiled patch for
  `fixtures`, with its capability index, so launches admitted later in the
  same cycle index the new rig once (#798, #811)."
  [runtime fixtures {:keys [compiled brightness-gains previous retirement capability-index]}]
  (let [cached @(:patch runtime)]
    (when-not (identical? fixtures (:fixtures cached))
      (reset! (:patch runtime) {:fixtures fixtures :compiled compiled :brightness-gains brightness-gains
                                :capability-index capability-index
                                :retirement (if (identical? previous (:compiled cached))
                                              retirement
                                              (retirement/plan (:retirement cached) (:compiled cached) compiled))}))))

(defn- release-rig-edit!
  "Apply a held rig edit's `result` with what its preparation compiled: the
  patch is installed now, and the compiler context moves to the adoption slot
  that the frame's `prepare-compiler!` takes, where a later preparation in the
  same cycle cannot retire it. Prepared programs of instances that ended
  while the edit waited are dropped."
  [runtime result {:keys [context fixtures] :as prepared} patch needed]
  (reset! (:rig-preparation runtime) nil)
  (programs/keep-prepared! context needed)
  (some-> (:rig-adoption runtime) deref :context programs/retire!)
  (reset! (:rig-adoption runtime) {:fixtures fixtures :context context})
  (install-rig-patch! runtime fixtures patch)
  ;; The rig the worker compiled for, so identity checks keep hitting.
  (if (= (get-in result [:model :rig]) (:rig prepared))
    (assoc-in result [:model :rig] (:rig prepared))
    (assoc-in result [:model :rig :fixtures] fixtures)))

(defn- held-launches
  "{instance-id launch} for `instance-ids` from `model`'s command history:
  the launch map each one was admitted with, its :selector included."
  [model instance-ids]
  (into {} (keep (fn [[_ {:keys [ack command]}]]
                   (when (contains? instance-ids (:instance-id ack)) [(:instance-id ack) (:launch command)])))
        (get-in model [:control :history])))

(defn- retargeted
  "`instance`'s targets on `model`'s rig, whose fixture IDs are `ids`: a
  selector is resolved again, as the launch resolved it, from the launch's
  own selector or, when the launch has left the command history (evicted, or
  started outside a command such as a Room draft), from its cue's. Explicit
  targets lose fixtures the rig no longer has. An untargeted instance is
  unchanged."
  [model ids instance launch]
  (let [kept (when (some? (:targets instance)) (filterv ids (:targets instance)))
        selector (if launch
                   (:selector launch)
                   (get-in model [:registry :cues (:cue-id instance) :selector]))]
    (cond
      selector (try (targets/resolve-ids model selector) (catch Exception _ kept))
      (some? (:targets instance)) kept
      :else nil)))

(defn- retarget-held-launches
  "`edited` with each instance launched while the rig edit waited (on the old
  rig) re-targeted for the edited rig, so fixtures the edit adds are included
  and removed ones dropped, as a launch after the edit resolves them (#811).
  Their programs are then compiled on the worker like the others. Each
  instance is resolved once per preparation: its rig is fixed, and scene
  groups change only through messages that wait behind the edit."
  [runtime edited]
  (let [prepared @(:rig-preparation runtime)
        fresh (into [] (remove (:instance-ids prepared)) (keys (:instances edited)))]
    (if (empty? fresh)
      edited
      (let [cached (:retargets prepared)
            unseen (into #{} (remove #(contains? cached %)) fresh)
            retargets (if (empty? unseen)
                        cached
                        (let [launches (held-launches edited unseen)
                              ids (into #{} (map :id) (get-in edited [:rig :fixtures]))
                              found (into (or cached {})
                                          (map (fn [id]
                                                 (let [instance (get-in edited [:instances id])]
                                                   [id {:from (:targets instance)
                                                        :to (retargeted edited ids instance (get launches id))}])))
                                          unseen)]
                          (swap! (:rig-preparation runtime) assoc :retargets found)
                          found))]
        (reduce (fn [model id]
                  (let [{:keys [from to]} (get retargets id)]
                    (if (or (= from to) (not= from (get-in model [:instances id :targets])))
                      model
                      (assoc-in model [:instances id :targets] to))))
                edited fresh)))))

(defn- worker-stall
  "Why a held rig edit should stop waiting for its worker (#811), from the
  worker's heartbeat on the owner clock `time-ms`: :dead when the owned
  worker has terminated, :stalled when no task has started or finished for
  `rig-edit-idle-ms` while none runs, or for `rig-edit-task-ms` while one
  does. Otherwise nil."
  [runtime time-ms]
  (let [{:keys [heartbeat-seen heartbeat-at]} @(:rig-preparation runtime)
        worker (:compile-worker runtime)
        {:keys [started finished] :as heartbeat} (some-> worker :progress deref)
        owned (:owned worker)]
    (cond
      (and owned (realized? owned) ((:terminated? @owned))) :dead
      (not= heartbeat heartbeat-seen)
      (do (swap! (:rig-preparation runtime) assoc :heartbeat-seen heartbeat :heartbeat-at time-ms) nil)
      (>= (- time-ms heartbeat-at) (if (> started finished) rig-edit-task-ms rig-edit-idle-ms)) :stalled
      :else nil)))

(defn- hold-rig-edit
  "Apply `message`'s `result` now, or hold the message while the worker
  compiles for the rig it edits (#811). A message whose result changes the
  patched fixtures is held, in its order, until the new patch and every
  running effect's program for the new rig are compiled, however long the
  worker takes. The cycle that then applies it renders the new rig with
  them, so no frame compiles them and no frame mixes the two rigs. While it
  is held, launches go ahead on the current rig and their programs join what
  the edit waits for; messages that may read or write the rig wait behind it
  (see `waits-behind?`).

  Instances launched while it waits are re-targeted for the edited rig, and
  their programs compiled with the rest.

  If the worker refused a task, could not finish the patch, has died, or
  stalled (see `worker-stall`), the edit is applied now: its patch compiles
  here, so a patch that fails refuses this message alone, and the frame
  compiles the programs. A stalled worker that is running the edit's own
  patch compile is waited for instead of compiling a second copy. A patch the worker
  could not compile refuses the edit. Without a worker, for a restore or a
  new show session, the result applies as before and the frame compiles."
  [runtime model message result time-ms]
  (let [before (get-in model [:rig :fixtures])
        edited (:model result)
        fixtures (get-in edited [:rig :fixtures])
        submit (when-not (or (::hold result) (:restore? result) (:candidate result)
                             (identical? fixtures before) (nil? edited)
                             (not= (:epoch model) (:epoch edited))
                             (= :rejected (get-in result [:ack :status])))
                 (rig-submit runtime))]
    (if (or (nil? submit) (= fixtures before))
      result
      (let [prepared (let [prepared @(:rig-preparation runtime)]
                       (if (and prepared (= fixtures (:fixtures prepared)))
                         prepared
                         (start-rig-preparation! runtime submit edited time-ms)))
            {:keys [context patch]} prepared
            done (when (realized? patch) @patch)
            edited (retarget-held-launches runtime edited)
            result (assoc result :model edited)
            needed (running-programs edited)]
        (when-let [failure (:failure done)]
          (retire-rig-preparation! runtime)
          (throw failure))
        (cond
          (and (:compiled done) (every? #(programs/ready? context %) needed))
          (release-rig-edit! runtime result prepared done needed)

          (let [stall (worker-stall runtime time-ms)]
            (and (or (programs/worker-failed? context) (:unchecked done) stall)
                 ;; Its own patch compile, started and still running, is waited for.
                 (not (and (= :stalled stall) (nil? done) @(:patch-started prepared)))))
          (let [patch (or (when (:compiled done) done)
                          (try (compile-rig-patch fixtures @(:patch runtime))
                               (catch Exception failure (retire-rig-preparation! runtime) (throw failure))))]
            (release-rig-edit! runtime result prepared patch needed))

          :else
          (do (programs/prepare! context needed)
              (swap! (:rig-preparation runtime) assoc :needed needed)
              {::hold (assoc message ::rig-edit true)}))))))

(defn- rig-edit-status
  "The rig edit the owner holds while the worker compiles for it (#811), or
  nil: the frame it was first held, and how many of the programs it waits
  for, and whether its patch, are ready."
  [runtime model]
  (when-let [{:keys [context patch since-frame needed]} (some-> (:rig-preparation runtime) deref)]
    (let [needed (or needed (running-programs model))]
      {:since-frame since-frame :patch-ready? (realized? patch)
       :programs (count needed) :programs-ready (count (filter #(programs/ready? context %) needed))})))

(defn- prepare-held-rig-edit!
  "Queue on the worker the programs a held rig edit needs for `model`, the
  cycle's committed model, so instances launched this cycle do not delay its
  release by another cycle (#811)."
  [runtime model]
  (when-let [{:keys [context rig]} (some-> (:rig-preparation runtime) deref)]
    (let [needed (running-programs (retarget-held-launches runtime (assoc model :rig rig)))]
      (programs/prepare! context needed)
      (swap! (:rig-preparation runtime) assoc :needed needed))))

(defn- spatial-levels
  "Split the frame's group levels into those the spatial native-member mix
  applies to `groups` and those the engine applies itself."
  [group-levels groups]
  (let [spatial (when (and group-levels groups) (not-empty (select-keys group-levels (keys groups))))]
    {:spatial spatial :engine (if spatial (not-empty (apply dissoc group-levels (keys spatial))) group-levels)}))

(defn composition
  "How Afterglow composed a frame's native layers: :typed (typed colour
  columns), the general-path fallback reason (such as :member-writes or
  :fault-replay), or :none when nothing was recorded: no native layers,
  only direct groups, or `:typed-layers? false`. Reported in
  `[:status :composition]` so profiling and Studio can see which shows pay
  for the general path."
  [output]
  (let [m (meta output)]
    (cond
      (:afterglow.render.typed-layers/typed m) :typed
      (:afterglow.render.typed-layers/fallback m) (:afterglow.render.typed-layers/fallback m)
      :else :none)))

(defn- render-frame
  "Render one lighting frame from a model whose inputs this cycle already owns.
  The live owner and a private Room audition call this same path. Callers
  supply `before`, the previous frame state of that same timeline. With
  :audition? the frame uses the audition's private caches and compiler,
  renders on the CPU, samples serially, and never plans fog, polls display
  leases or keeps cadence samples. An audition has no schedule of its own: it
  takes the live show's ramp overlay for this frame from its caller.
  Nothing here sends output, invokes callbacks or performs device IO."
  [runtime before model time-ms {:keys [started frame-start-ns photo-session sampling-session audition? live-ramps]}]
  (let [;; Ramp values are a frame overlay; committed values move only when a ramp commits.
        ramp-frame (if audition? live-ramps (subscribers/frame-overlays model time-ms))
        frame-master (get ramp-frame :master (:master model))
        ;; A pending revision must accept a ramped parameter's committed and
        ;; frame values alike; modulation reads which revision to follow here.
        ;; Programs are compiled ahead of launches and of pending revisions,
        ;; off the frame. Until a revision's programs are ready the engine and
        ;; modulation read its instances on their captured definition (#774).
        _ (prepare-compiler! runtime (get-in model [:rig :fixtures]))
        programs (let [context @(:compiler-context runtime)
                       frame-number (inc (get model :frame-number 0))
                       plan (programs/plan model (modulation/with-frame-params model (:params ramp-frame) (:param-targets ramp-frame))
                                           (:reload-waits before) frame-number)]
                   (warm-programs! runtime context model)
                   (programs/request! context (:programs plan))
                   (assoc (programs/hold context plan) :frame frame-number))
        attempting #(programs/frame-view % programs)
        reading #(modulation/with-frame-params (attempting %) (:params ramp-frame) (:param-targets ramp-frame))
        parameter-samples (parameter-sources/sample (reading model) {:time-ms time-ms :transport (:transport model)}
                                                   (:parameter-samples before))
        pending-reloads (let [view (reading model)]
                          (into #{} (keep #(when (modulation/reload-candidate view %) (:id %))) (vals (:instances view))))
        ;; This frame's engine pass may reject a pending hot reload. Sample the
        ;; waveforms for that outcome too, from the same prior state.
        last-good-samples (when (seq pending-reloads)
                            (parameter-sources/sample (modulation/last-good-view model)
                                                      {:time-ms time-ms :transport (:transport model)}
                                                      (:parameter-samples before)))
        control-view (fn [samples]
                       (if (seq (:overrides samples))
                         (update (:modulation-view before) :overrides #(merge-with merge % (:overrides samples)))
                         (:modulation-view before)))
        ;; Spatial, autopilot and HDR read sampled parameters before the
        ;; engine decides a pending reload, and the first two commit what
        ;; they decide. They read the revisions that run (#770).
        candidate-view (control-view parameter-samples)
        control-view (if last-good-samples (control-view last-good-samples) candidate-view)
        patch (patch! runtime (get-in model [:rig :fixtures]))
        space (when (or (get-in model [:settings :spatial :enabled?]) (get-in model spatial/state-path) (spatial-cues/needed? model))
                ;; Spatial cues read opacity and parameters from the model: give them the frame overlay.
                ;; The audition samples spatial fields serially, off the live worker pool.
                (spatial/advance (subscribers/with-frame-overlays model ramp-frame)
                                 (assoc before :modulation-view control-view) time-ms (reactions runtime) command
                                 (when-not audition? (:spatial-sampling runtime))
                                 (when last-good-samples
                                   {:candidates (spatial-cues/reload-candidates model pending-reloads)
                                    :candidate-view candidate-view})))
        ;; The committed fields serve a frame that keeps the running
        ;; revisions; candidate fields, when a pending reload changes them,
        ;; serve the frame that accepts it. The engine's decision picks one.
        committed-fields (:fields space)
        candidate-fields (:candidate-fields space)
        spatial-fields (or candidate-fields committed-fields)
        model (if (:model space) (subscribers/without-frame-overlays (:model space) model ramp-frame) model)
        conductor? (autopilot-config/enabled? model)
        calibrating? (or photo-session (calibration/current model) (get-in model [:extensions :tolglow.rig.fog-calibration/session]))
        bypass? (or calibrating? (false? (get-in model [:transport :playing?])) (pause-look/blackout? model))
        hard-off? (or (pause-look/blackout? model) (zero? frame-master))
        suspended? (or bypass? hard-off?)
        guard-enabled? (and (:flash-guard? runtime) (not audition?))
        guard? (and guard-enabled? (lighting/guard-active? model before))
        meter-plan (when (or conductor? guard? (lighting/needs-meter? (:settings model))) (capacity-plan! runtime patch))
        ;; An audition has no compute owner: it always renders on the CPU.
        resolve-frame (compute/frame-renderer (when-not audition? (:compute runtime)) frame-start-ns)
        previous-cache (when (= (:epoch model) (get-in before [:model :epoch])) (:autopilot-cache before))
        prior-output (when (and (= (:epoch model) (get-in before [:model :epoch]))
                                (identical? (:rig model) (get-in before [:model :rig])))
                       (:output before))
        prepared (when (or conductor? (get-in model autopilot/run-path))
                   (autopilot/prepare model previous-cache patch meter-plan time-ms suspended?
                     (delay (if (and (:blocks previous-cache) (identical? patch (get-in previous-cache [:plan :patch])))
                              (resolve-frame patch (:blocks previous-cache) (:raw-options previous-cache))
                              prior-output)) (autopilot/guard-command model command) control-view prior-output))
        model (autopilot/start-hdr-clock (or (:model prepared) model) time-ms)
        hdr? (or conductor? (get-in model [:settings :hdr :enabled?]))
        ;; The transport holds HDR signals on show time. Keep applying them
        ;; to the running-cues pause look while the conductor's decisions wait.
        hdr-bypass? (or calibrating? hard-off? (pause-look/ambient-look model))
        hdr-scope (when hdr? (autopilot/standalone-scope (:hdr-scope before) model patch))
        hdr-opts (when hdr? (or (autopilot/render-options (assoc model :time-ms time-ms) prepared hdr-bypass?
                                                           control-view hdr-scope) {}))
        ;; HDR values apply after the engine, so they can follow its reload
        ;; decision as the spatial masks do. Autopilot decisions above cannot:
        ;; they commit before the engine runs, from the running revisions.
        candidate-hdr (when (and hdr? last-good-samples (not= candidate-view control-view))
                        (or (autopilot/render-options (assoc model :time-ms time-ms)
                                                      (some-> prepared (assoc-in [:context :modulation-view] candidate-view))
                                                      hdr-bypass? candidate-view hdr-scope) {}))
        hdr-for (fn [result] (if (and candidate-hdr (not= :fallback (:reload-inputs result))) candidate-hdr hdr-opts))
        modulation-result (modulation/advance (:modulation model) (reading model)
                                               {:time-ms time-ms :transport (:transport model)})
        last-good (when last-good-samples
                    (last-good-inputs model modulation-result parameter-samples last-good-samples
                                      (:params ramp-frame) (:overrides committed-fields) (some? candidate-fields) time-ms))
        model (assoc model :modulation (:state modulation-result))
        ;; Random controllers can draw layer tiers too; a waveform bound to
        ;; the same instance's priority wins.
        parameter-samples (with-random-priorities parameter-samples modulation-result)
        ;; Active modulation and waveform bindings take precedence over a ramp overlay.
        ;; A ramp does not follow a pending reload: its candidate reads only
        ;; the ramped parameters its schemas still accept.
        ramp-params (modulation/candidate-overrides (reading model) (:params ramp-frame))
        input-overrides (merge-with merge ramp-params
                                    (:overrides modulation-result) (:overrides parameter-samples)
                                    (:overrides spatial-fields))
        modulation-middleware (if last-good
                                (modulation/reload-middleware input-overrides (:overrides last-good))
                                (modulation/middleware input-overrides))
        _ (prepare-compiler! runtime (get-in model [:rig :fixtures]))
        variable-plan (variable-blocks/prepare! (:variable-plan runtime) (get-in model [:settings :variable-blocks]) (prefabs/catalog model))
        variables (variable-blocks/sample variable-plan model time-ms (:variable-observation before))
        model (variable-blocks/collect-events model (:variable-observation before) variables)
        variable-inputs (when variables (:variables (variable-blocks/resolved model variables)))
        sampling (when sampling-session (vreset! sampling-session (cadence/begin runtime before model)))
        active-responses? (some #(not= false (:enabled? %)) (:responses model))
        ;; Display response leases poll external predicates; only the live owner reads them.
        response-frame (when (and (not audition?) active-responses? (response-samples-demanded? runtime))
                         {:show-id (:show-id model) :epoch (:epoch model) :time-ms time-ms
                          :transport-generation @(:presentation-clock runtime)
                          :frame-number (inc (get model :frame-number 0))
                          :responses (:responses model)
                          :adaptive-intervals (get-in sampling [:inputs :keyframe-intervals])})
        ;; Video frames latch once per lighting frame and hold while stopped (#672).
        video-latch (video-hub/latch (:video runtime) model (:video-latch before)
                                     (shader-producer/frames (:shader-video runtime)) (:video-admissions before))
        frame-input (merge {:time-ms time-ms :epoch (:epoch model) :show-id (:show-id model)
                            video-output/input-key video-latch
                            :keyframes (:keyframes before) :keyframe-params input-overrides
                            :keyframe-generation (:responses model) :spatial-aims (:aims spatial-fields)
                            :hdr? (boolean (or hdr? (:observe-hdr? space))) :fixtures (get-in model [:rig :fixtures])}
                           (connections/effect-frame-inputs (:connections runtime) (:epoch model))
                           (:inputs sampling))
        group-levels (group-channels/frame-levels model)
        ;; Spatial membership is attached after the engine runs. Keep
        ;; those contributions intact until their native member mix.
        levels (spatial-levels group-levels (:groups spatial-fields))
        committed-levels (if candidate-fields (spatial-levels group-levels (:groups committed-fields)) levels)
        engine-levels (:engine levels)
        ;; The spatial masks and their group levels for the inputs the engine read.
        masks (fn [result]
                (if (= :fallback (:reload-inputs result))
                  [(:groups committed-fields) (:spatial committed-levels)]
                  [(:groups spatial-fields) (:spatial levels)]))
        frame-input (cond-> frame-input
                      variables (assoc :resolved-variables variable-inputs)
                      (seq (:variables ramp-frame))
                      (update :resolved-variables #(merge (or % (:variables model)) (:variables ramp-frame)))
                      ;; Running cues' :variables cover the stored values (#1523).
                      (cue-variables/active? model)
                      (update :resolved-variables #(cue-variables/resolve-variables model (or % (:variables model))))
                      ;; Modulated layer priority is resolved once here and
                      ;; orders only this frame; the model keeps its own tiers.
                      (seq (:priority-overrides parameter-samples))
                      (assoc ::engine/priority-overrides (:priority-overrides parameter-samples))
                      response-frame (assoc ::waveforms/response-frame response-frame)
                      engine-levels (assoc ::engine/opacity-factors engine-levels)
                      ;; The engine reads these instead, for the whole frame,
                      ;; if it rejects any pending reload.
                      last-good (assoc ::engine/reload-fallback
                                       (cond-> (:frame last-good)
                                         candidate-fields (assoc :spatial-aims (:aims committed-fields)
                                                                 ::engine/opacity-factors (or (:engine committed-levels) {})))))
        response (response-middleware! runtime (:responses model []))
        inputs (if response-frame
                 (fn [context]
                   (let [dry (modulation-middleware context)]
                     (waveforms/capture-response dry (response dry))))
                 (comp response modulation-middleware))
        used-program-bindings (java.util.concurrent.ConcurrentHashMap/newKeySet)
        compile-step (fn [definition]
                       (let [compiled ((:compile runtime) definition)
                             _ (when-let [program (batch/pure-bindings compiled)]
                                 (when (.add used-program-bindings program)
                                   (batch/activate-pure-bindings! program)))
                             step (spatial-cues/with-aims definition compiled)]
                         ;; Certified literals have no parameter schemas, and
                         ;; these transforms touch only declared parameters.
                         ;; :migrate reloads call this pure transform once, at takeover.
                         ;; Its compiled form is cached per declaration and version.
                         (state-migration/attach (:state-migrations runtime) definition
                                                 (keyframes/with-inputs step inputs {:preserve-time-invariance? true}))))
        ;; The engine prepares a revision from the model it receives. Where the
        ;; revision refuses a ramped parameter's committed value or its target,
        ;; it receives that value, so it turns the revision down instead of
        ;; adopting one that cannot hold what the model keeps or the ramp
        ;; commits. The ramp still reaches evaluation through the overrides.
        engine-model (programs/frame-view model programs)
        engine-ramps (reduce (fn [frame id]
                               (if-let [values (modulation/ramp-preparation engine-model (get-in engine-model [:instances id])
                                                                            (get-in ramp-frame [:params id])
                                                                            (get-in ramp-frame [:param-targets id]))]
                                 (if (seq values) (assoc-in frame [:params id] values) (update frame :params dissoc id))
                                 frame))
                             ramp-frame (keys (:param-targets ramp-frame)))
        result (try
                 (update (engine/advance (subscribers/with-frame-overlays engine-model engine-ramps) frame-input compile-step
                                         (if (or audition? (:serial-effects? runtime))
                                           mapv
                                           (executor/mapper (:executor runtime))))
                         :model subscribers/without-frame-overlays model engine-ramps)
                 (catch Throwable error
                   ;; A worker can still be sampling when the executor cancels it.
                   (when-let [programs (:pure-bindings runtime)]
                     (swap! programs into used-program-bindings))
                   (throw error)))
        _ (release-pure-bindings! runtime (set used-program-bindings))
        manual-aim (surface-aim/contribution model patch)
        pause-layer (pause-layer! runtime model)
        meter-opts (get-in model [:settings :lighting-capacity])
        plan (when (:enabled? meter-opts) meter-plan)
        audio @(:capacity-audio runtime)
        previous (when (= (:epoch model) (get-in before [:model :epoch]))
                   (get-in before [:output :lighting-capacity]))
        budget (lighting/prepare-budget before model patch meter-plan calibrating? hard-off?)
        standby (when-not bypass? (:standby-block budget))
        observation (when (identical? (:rig model) (get-in before [:model :rig])) (get-in before [:output :atmosphere]))
        observation (if (and (not audition?) (get-in model [:settings :fog-control :enabled?]))
                      (fog-control/with-forecast (:plan @(:venue-fog runtime)) observation) observation)
        previous-control (get-in before [:output :fog-control])
        fog-bypass? (or bypass? (zero? frame-master) (get-in model [:extensions :tolglow.rig.fog-calibration/session]))
        limit (when plan
                (capacity/control (merge capacity/defaults meter-opts)
                  previous
                  frame-master time-ms (when (= (:epoch model) (:epoch audio)) audio)
                  bypass?))
        fog (when (and plan (not audition?) (or (:fog? meter-opts) (:fog previous)))
              (capacity/fog-policy meter-opts plan (:fog previous) time-ms limit fog-bypass?
                                   (:reference-rms meter-opts (:reference-rms capacity/defaults))))
        ;; Fog arbitration checks whether a manual source is visible.
        ;; Spatial member levels apply later, so omit muted sources here.
        fog-levels (second (masks result))
        fog-blocks (cond->> (:contributions result)
                     (some #(if (map? %) (some zero? (vals %)) (zero? %)) (vals fog-levels))
                     (filterv (fn [{{:keys [instance-id effect-version]} :source}]
                                (pos? (engine/opacity-factor fog-levels instance-id effect-version)))))
        ;; An audition never plans fog: its private frame has no fog leases.
        setpoint (when-not audition?
                   (fog-control/frame model patch observation previous-control
                     (if (get-in runtime [:sink :send!]) ((get-in runtime [:publisher :now-ms])) time-ms)
                     fog-bypass? fog-blocks (:block fog)))
        extra-blocks (cond-> (fog-control/with-demands [] (:feedback setpoint))
                       manual-aim (conj manual-aim)
                       (:music setpoint) (conj (:music setpoint))
                       (:block photo-session) (conj (:block photo-session))
                       pause-layer (conj pause-layer))
        render-options (cond-> {:master (get limit :effective-master frame-master)
                                :blackout? (pause-look/blackout? model)
                                :include-values? (not (:batch? runtime)) :compact-values? (:batch? runtime)
                                :edge-tracking (when (seq (get-in model [:rig :edge-tracking]))
                                                 (:links (reflections/plan-for (:optics-plan runtime) (:rig model))))
                                :previous-values (or (get-in before [:output :values]) {})
                                :previous-compact (get-in before [:output :compact])}
                         hdr? (assoc :hdr hdr-opts)
                         (:observe-hdr? space) (assoc :observe-hdr? true)
                         (false? (:typed-layers? runtime)) (assoc :typed-layers? false)
                         (post-effects/masks? model) (assoc :blackout-ids (post-effects/blackout-ids model))
                         ;; The effect workers are idle once advance returns, so a large rig
                         ;; packs its DMX in fixture ranges on them.
                         (not (or audition? (:serial-effects? runtime)))
                         (assoc :pack-mapper (executor/mapper (:executor runtime))
                                :pack-workers (executor/workers (:executor runtime))))
        followers (into #{} (keep :follower) (get-in model [:rig :edge-tracking]))
        resolved (effect-faults/resolve-output result
                   ;; A head no effect positions this frame holds its last committed pose.
                   (fn [contributions prepared]
                     (resolve-frame patch (position-hold/with-hold patch (:output before)
                                            (lighting/contributions standby contributions extra-blocks) followers)
                                    (cond-> render-options candidate-hdr (assoc :hdr (hdr-for prepared)))))
                   (fn [result]
                     (let [[groups levels] (masks result)]
                       (if (seq groups) (spatial-cues/mask-contributions result groups levels) result))))
        ;; A renderer rejection rebuilds the result from the engine's frame
        ;; model, which carries the ramp overlay: take it out of that one too.
        ;; Both results come from the engine's view, so deferred and hidden
        ;; instances are restored here, once, for either path.
        result (update (:result resolved) :model (comp #(programs/restore % model programs) subscribers/without-frame-overlays)
                       model engine-ramps)
        [adopted-intents adopted-emissions] (programs/mark-adoptions (:intents result) (:intent-emissions result) (:waits programs)
                                                                     #(get-in model [:instances % :effect-id]) (:frame programs))
        result (cond-> result
                 (seq adopted-intents) (assoc :intents adopted-intents)
                 (seq adopted-emissions) (assoc :intent-emissions adopted-emissions))
        ;; Commit the controller and waveform state behind the inputs the
        ;; engine read, so a rejected reload leaves no trace in either.
        last-good? (= :fallback (:reload-inputs result))
        modulation-result (if last-good? (:modulation last-good) modulation-result)
        parameter-samples (if last-good? (:parameter-samples last-good) parameter-samples)
        input-overrides (if last-good? (:overrides last-good) input-overrides)
        spatial-fields (if last-good? committed-fields spatial-fields)
        result (cond-> result
                 last-good? (assoc-in [:model :modulation] (:state modulation-result))
                 ;; The scene view shows the field the fixtures rendered.
                 (and (not last-good?) (:candidate-view space))
                 (update :model spatial/accept-candidate space))
        finished (when (or (get-in model [:settings :output-response :enabled?])
                           (get-in model [:settings :lighting-budget :enabled?])
                           (get-in model [:settings :lighting-activity :enabled?])
                           guard?)
                   (lighting/finish-frame before (:model result) patch meter-plan budget (:output resolved)
                     (lighting/contributions standby (:contributions result) extra-blocks) time-ms
                     calibrating? hard-off?
                     (get limit :effective-master frame-master) (:blackout-ids render-options) guard?))
        delivered (or (:frame finished) (:output resolved))
        frame (cond-> delivered
                setpoint (assoc :fog-control (:status setpoint) :fog-demands (:leases setpoint))
                plan (assoc :lighting-capacity
                            (merge limit (capacity/measure plan (:universes delivered))
                                   (cond-> {:writers (if (or (pause-look/blackout? model) (zero? frame-master)) []
                                                       (capacity/writers plan (into (:contributions result) extra-blocks)))}
                                     fog (assoc :fog (:state fog))))))]
    (let [observation (when (:plan prepared)
                        (autopilot/observe (:model result) prepared previous-cache frame
                          (lighting/contributions standby (:contributions result) extra-blocks)
                          {:suspended? suspended? :calibrating? calibrating?}
                          (assoc (select-keys render-options [:master :edge-tracking :previous-values :previous-compact])
                            :hdr {} :compact-values? false :include-values? false)
                          (:contributions result)))]
    {:model (let [with-fog (cond-> (or (:model observation) (:model result))
                             setpoint (fog-control/publish previous-control (:status setpoint)))
                  published (lighting/publish with-fog frame guard-enabled? (:output before))
                  updated (advance-light-scenes runtime published patch frame time-ms bypass?)]
              (lighting-levels/publish updated (lighting-scenes/groups updated) (:lighting-capacity frame)))
     :output frame :variable-observation variables :video-latch video-latch
     ::prediction/frame-master frame-master
     ::prediction/owner-inputs (prediction-inputs/capture-frame-inputs frame-input model)
     ::prediction/ramp-params (if last-good? (:params ramp-frame) ramp-params)
     ;; Only the authored transform is pure. Lease predicates and capture stay owner-only.
     ::prediction/authored-response (when active-responses? response)
     ;; The light gain the fixtures rendered with; projector outputs follow it (#673).
     :projector-gain (if (:blackout? render-options) 0.0 (double (:master render-options)))
     ::waveforms/response-frame response-frame
     ::show-events/intent-emissions (:intent-emissions result)
     :preview-hdr (when (:hdr? frame-input) (or (hdr-for result) {}))
     :keyframes (:keyframes result) :spatial-cache (:cache space) :hdr-scope hdr-scope :autopilot-cache (:cache observation) :autopilot-author-request (:author-request prepared)
     :lighting-history (:state finished) :fault-events (:fault-events result)
     :parameter-samples (assoc parameter-samples :spatial-overrides (:overrides spatial-fields)
                               :live-routing (when-not audition? (live-sync/parameter-routing (connections/sync (:connections runtime)))))
     :resolved-param-overrides input-overrides
     :reload-waits (:waits programs)
     ;; The definitions this frame sampled; binds validate against the same view.
     :program-hold (select-keys programs [:deferred :downgraded])
     :modulation-view (select-keys modulation-result [:overrides :diagnostics])
     :status (let [failures (programs/repeated-failures @(:compiler-context runtime))
                   rig-edit (rig-edit-status runtime model)]
               (cond-> {:frame-ms (/ (- (System/nanoTime) started) 1.0e6) :last-intents (:intents result)
                        :composition (composition (:output resolved))}
                 ;; A rig edit waiting for the worker's compiles (#811).
                 rig-edit (assoc :rig-edit-pending rig-edit)
                 ;; A program that keeps failing transiently is still retried; this says so.
                 (seq failures) (assoc :compile-failures failures)))})))

(defn- fire-scene-draft
  "Apply a quantized draft once the transport reaches its boundary. The owner
  calls this where grid cue launches fire, after this cycle's queued input.
  Steps commit at the boundary's logical time and beat when the cycle allows
  it, otherwise at the earliest consistent time and beat after it; the
  sampled transport is then restored. A clock change or a backward beat jump
  misses the boundary; a phase nudge keeps it. Edits go to the cycle's draft view."
  [runtime state model time-ms]
  (let [{:keys [draft pending-apply]} @state
        {:keys [command due-beat clock grid last-beat]} pending-apply
        {:keys [beat playing?] :as transport} (:transport model)
        outcome (fn [status details]
                  (merge {:status status :command-id (:command-id command) :draft-id (:id draft)
                          :draft-revision (:revision draft) :grid grid :due-beat due-beat} details))
        missed (fn [code]
                 (swap! state #(-> % (dissoc :pending-apply) (assoc :last-outcome (outcome :missed {:code code}))))
                 model)]
    (cond
      (nil? pending-apply) model

      (not= clock (cue-clock-identity runtime model)) (missed :clock-changed)

      (and (number? last-beat) (< beat last-beat) (not (subscribers/phase-nudge? (- beat last-beat))))
      (missed :clock-moved-back)

      (or (not playing?) (< beat due-beat))
      (do (swap! state assoc-in [:pending-apply :last-beat] beat) model)

      :else
      (let [;; Time and beat stay on one transport line, even after a long stall.
            {at :time-ms at-beat :beat} (scene-draft/boundary-commit transport time-ms due-beat (:time-ms model))
            {:keys [ack] applied :model}
            (scene-draft/apply-draft (update model :transport assoc :beat at-beat :time-ms at)
                                     draft (assoc command :time-ms at))]
        (if (= :accepted (:status ack))
          (do (reset! state {:last-outcome (outcome :applied {:revision (:revision ack) :time-ms at :beat at-beat})})
              (assoc applied :transport transport))
          (do (swap! state #(-> % (dissoc :pending-apply)
                                ;; A refusal is not a missed boundary (#901).
                                (assoc :last-outcome (outcome (if (= :agent-budget-loosening (:code ack)) :rejected :missed)
                                                              (select-keys ack [:code :message])))))
              model))))))

(def ^:private owner-draft-keys
  "Draft fields the owner writes. A candidate retune (#667) replaces :draft and
  :retune on the same timeline; the worker writes the frame fields and :retuned."
  [:pending-apply :last-outcome :draft :retune])

(defn- commit-draft-view!
  "Publish the cycle's draft edits after its frame has committed. Render
  fields written by the audition worker for the same timeline are kept."
  [runtime initial view]
  (when-not (identical? initial view)
    (swap! (:scene-draft runtime)
           (fn [current]
             (cond
               (nil? view) nil
               (and current (some? (:timeline view)) (identical? (:timeline view) (:timeline current)))
               (merge (apply dissoc current owner-draft-keys) (select-keys view owner-draft-keys))
               :else view)))))

(defn- audition-projection [{:keys [draft frame pending-apply last-outcome error stale skipped rendered frame-revision]}]
  (cond-> {}
    draft (assoc :draft (scene-draft/summary draft) :time-ms (get-in frame [:model :time-ms])
                 :status (cond error :error stale :stale pending-apply :scheduled :else :auditioning)
                 :frames {:rendered (or rendered 0) :skipped (or skipped 0)})
    (and draft (not error) (not stale) (pos? (or rendered 0)) (:output frame))
    (assoc :output (select-keys (:output frame) [:values :compact :target-order])
           ;; Compare with the draft revision to tell whether the frame shows the current value.
           :frame-revision frame-revision)
    pending-apply (assoc :pending-apply (assoc (select-keys pending-apply [:due-beat :grid :requested-at])
                                               :command-id (get-in pending-apply [:command :command-id])))
    last-outcome (assoc :last-outcome last-outcome)
    error (assoc :error error)
    stale (assoc :stale stale)))

(defn- audition-ramps
  "The live show's master ramp overlay for this frame, or nil. Master follows
  the live show in an audition, so its ramped frame value does too. Parameter,
  opacity and variable ramps edit state the draft's snapshot does not follow,
  and stay out of the Room like any live edit after staging. Sampling reads the
  committed live model: no ramp is advanced, committed, held or cancelled."
  [live time-ms]
  (let [master? #(= :master (get-in % [:destination :target]))]
    (when (some master? (get-in live [:event-subscribers :ramps]))
      (subscribers/frame-overlays (update-in live [:event-subscribers :ramps] #(filterv master? %)) time-ms))))

(defn- render-audition-frame
  "Render one private frame. A separate var so tests can slow the audition."
  [runtime frame model time-ms live-ramps]
  (let [started (System/nanoTime)]
    (render-frame runtime frame model time-ms
                  {:audition? true :started started :frame-start-ns started :live-ramps live-ramps})))

(defn- taken-rebases
  "Drop the first n pending clock rebases; the owner may have queued more."
  [state n]
  (let [pending (subvec (:rebases state []) n)]
    (if (seq pending) (assoc state :rebases pending) (dissoc state :rebases))))

(defn- render-audition!
  "Worker task: render one audition frame from the staged timeline. The
  result installs only while the same timeline is staged. Pending clock rebases
  and stopped-transport holds are applied first, in the order the live show
  took them, then any candidate retune queued since the last frame. `live` is the
  committed model of the frame that queued this one: its transport, master,
  blackout, master ramp and track feel reach the private timeline."
  [runtime timeline live time-ms]
  (let [state (:scene-draft runtime)
        same? #(identical? timeline (:timeline %))]
    (try
      (when-let [{:keys [draft frame caches next-model rebases retune retuned passage]} (let [current @state] (when (same? current) current))]
        (let [retune? (and retune (not= (:seq retune) retuned))
              ;; Shift the private musical anchors by each offset the live model took.
              model (-> (reduce (fn [model step]
                                  (if (contains? step :held-ms)
                                    (show-clock/hold model (:held-ms step))
                                    (show-clock/rebase model step)))
                                (or next-model (:model frame)) rebases)
                        (cond-> retune? (knob-candidates/audition-model (:candidate retune) (:value retune)))
                        (merge (select-keys live [:transport :master :blackout?]))
                        ;; A draft cannot stage a feel and applying replays it on the live
                        ;; model, so the Room shows the live track feel.
                        (personalities/adopt-state live)
                        (composition/advance time-ms))
              [passage model] (if passage
                                (passage-audition/step passage model (get-in model [:transport :beat] 0.0)
                                                       #(command %1 (assoc %2 :source (:source passage)) time-ms nil))
                                [nil model])
              rendered (render-audition-frame (merge runtime caches) frame model time-ms
                                              (audition-ramps live time-ms))]
          (swap! state #(if (same? %)
                        (-> % (dissoc :next-model)
                            (taken-rebases (count rebases))
                            (cond-> retune? (assoc :retuned (:seq retune))
                                    passage (assoc :passage passage))
                            ;; The draft revision this frame rendered: a retune bumps the
                            ;; revision before the worker renders the new value.
                            (assoc :frame-revision (:revision draft))
                            (update :rendered (fnil inc 0))
                            (assoc :frame (assoc (select-keys rendered audition-state-keys)
                                                 :model (staging/finish (:model rendered))
                                                 :output (:output rendered) :status (:status rendered))))
                        %))))
      (catch Exception failure
        (swap! state #(if (same? %) (assoc % :error (error-data failure)) %)))
      (finally
        (swap! state #(if (same? %) (dissoc % :in-flight) %))))))

(defn- schedule-audition!
  "After the live frame is published and its owner time measured, queue one
  audition frame on the audition worker. It runs outside the owner lock, so
  it cannot delay a live slot. A frame is skipped, and counted, while the
  previous one is still rendering or when the live frame used more than
  :max-live-share (default 0.5) of its period. `steps` are the clock steps the
  live model took this cycle: a beat rebase {:timeline :from-beat :beat} and a
  stopped-transport hold {:timeline :held-ms}. A timeline staged before the cycle
  queues them, also when this frame is skipped."
  [runtime live time-ms elapsed-ms steps]
  (let [state (:scene-draft runtime)
        _ (doseq [step steps :when (:timeline step)]
            (swap! state #(if (identical? (:timeline step) (:timeline %))
                            (update % :rebases (fnil conj []) (dissoc step :timeline))
                            %)))
        {:keys [draft timeline error stale in-flight]} @state
        share (get-in runtime [:audition-options :max-live-share] 0.5)
        period (/ 1000.0 (:frame-rate runtime))
        changed (when (and draft (not error) (not stale)) (scene-draft/changed-dependency live draft))]
    (cond
      (nil? draft) nil

      (not= (:epoch live) (get-in draft [:base :epoch])) (reset! state nil)

      (or error stale) nil

      ;; Applying would be refused with this code. Stage again to audition the changed show.
      changed (swap! state assoc :stale changed)

      (or in-flight (> elapsed-ms (* share period))) (swap! state update :skipped (fnil inc 0))

      :else
      (do (swap! state assoc :in-flight true)
          (try (.execute ^java.util.concurrent.ExecutorService @(:audition-worker runtime)
                         #(render-audition! runtime timeline live time-ms))
               (catch java.util.concurrent.RejectedExecutionException _
                 (swap! state dissoc :in-flight)))))))

(defn- look-snapshot
  "A frame as a Room snapshot on its own rig, values projected as the live
  Room's are."
  [model output optics]
  (let [rig (:rig model)
        fixtures (:fixtures rig)]
    {:show-id (:show-id model) :epoch (:epoch model) :frame-number (:frame-number model) :time-ms (:time-ms model)
     :rig rig
     :output {:values (reflections/with-footprints optics
                        (preview/values output fixtures (preview/brightness-gains fixtures)))}}))

(defn translation-look
  "The live show's committed frame and the newest frame of a translation
  audition (#889), each as a Room snapshot on its own rig, for the
  side-by-side fixed-camera look: {:review-id :source :target}. nil without
  a rendered, current translation draft."
  [runtime]
  (let [{:keys [draft frame rendered error stale caches]} @(:scene-draft runtime)
        {live :model live-output :output} @(:state runtime)]
    (when (and (= :translation (get-in draft [:preview :kind])) (not error) (not stale)
               (pos? (or rendered 0)) (:output frame) live-output)
      {:review-id (get-in draft [:preview :review-id]) :draft-revision (:revision draft)
       ;; The live side reuses the show's cached optics plan; the audition's
       ;; private caches hold the target rig's.
       :source (look-snapshot live live-output (reflections/plan-for (:optics-plan runtime) (:rig live)))
       :target (look-snapshot (:model frame) (:output frame)
                              (reflections/plan-for (:optics-plan caches) (get-in frame [:model :rig])))})))

(defn scene-draft
  "Read the staged Room draft, its audition status and frame counts, any
  scheduled apply and the last apply outcome. Returns nil without a draft."
  [runtime]
  (not-empty (dissoc (audition-projection @(:scene-draft runtime)) :output)))

(defn await-audition
  "Wait up to timeout-ms for an in-flight audition frame. For tests and tools."
  [runtime timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (cond (not (:in-flight @(:scene-draft runtime))) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 1) (recur))))))

(def ^:private independent-commands
  "Commands that neither read nor write the registry or pages, so they never
  wait behind a held publication (#784): blackout, master, transport,
  parameters and ramps, gestures and holds, edit history, instance controls,
  group and selection controls, knobs, audio LFOs and control-surface links. Any
  command not listed here waits, so a new command is safe until classified."
  #{:blackout/set :master/set :transport/set :cue-stage/cancel
    :param/set :param/nudge :param/ramp :variable/set
    :gesture/begin :gesture/sample :gesture/end :gesture/cancel
    :holds/clear :holds/release-session
    :history/set-vector :history/undo :history/redo :history/select
    :instance/end :instance/remove :instance/set-priority :instance/move-after :instances/shuffle :instance/set-duration :instance/steps-set
    :instance/pause :instance/resume :instance/opacity-set :instance/gain-set :instance/opacity-toggle
    :instance/envelope-set
    :group/apply :effect-selection/configure :effect-selection/toggle
    :effect-groups/configure :effect-groups/overlay-set :effect-groups/level-set :effect-groups/assign-instance
    :knob/create :knob/link :knob/nudge :knob/remove :knob/rename :knob/set :knob/unlink
    :knob-preset/capture :knob-preset/clear :knob-preset/recall
    :audio-lfo/configure :audio-lfo/remove
    :control-surface/attach :control-surface/bank :control-surface/detach :control-surface/layout
    :control-surface/link :control-surface/remove :control-surface/unlink})

(def ^:private launch-commands
  "Commands that wait only when they launch a held effect or cue, or a cue
  the show does not know yet."
  #{:cue/launch :effect/launch})

(def ^:private independent-message-types
  "Message types that neither read nor write the registry or pages: device
  and sensor input, parameter sources and surface aim. Every other type
  waits behind a held publication unless `waits-behind?` says otherwise."
  #{:rdm-update :sensor-audience-zone :sensor-configure :sensor-arm :sensor-calibrate
    :modulation-bind :modulation-unbind :modulation-hold :modulation-resume :surface-aim})

(def ^:private rig-independent-message-types
  "Independent message types that also go ahead of a held rig edit (#811).
  Device, sensor and surface aim input may read or write the rig, so they
  wait behind one."
  #{:modulation-bind :modulation-unbind :modulation-hold :modulation-resume})

(defn- message-class
  "How a message of `type` (and command `op`) relates to a held publication:
  :independent never waits; :launch waits when it launches what is held;
  :cancel waits when a held message is a launch it could cancel; :dependent
  always waits. Unknown messages are :dependent."
  [type op]
  (cond
    (= :command type) (cond
                        (contains? independent-commands op) :independent
                        (contains? launch-commands op) :launch
                        (= :cue/cancel-launch op) :cancel
                        :else :dependent)
    (contains? independent-message-types type) :independent
    (= :cue-schedule type) :launch
    (= :cue-cancel type) :cancel
    :else :dependent))

(defn- waits-behind?
  "True when `message` must wait behind the `held` messages, a publication
  waiting for its check, a rig edit waiting for its compiles (#811), and what
  waits with them (#784). Safe by default: only messages `message-class`
  lists as independent go ahead (blackout, master, transport, parameters,
  gestures, instance and controller input), and launches of cues and effects
  nothing held touches. A launch goes ahead of a held rig edit on the current
  rig, keeping its quantize boundary, and the edit waits for its program too;
  device, sensor and surface aim input, which may read or write the rig, wait
  behind one. Everything else, any message that may read or write the
  registry included, waits in order."
  [model held {:keys [type payload]}]
  (let [held-ids (fn [kind]
                   (into #{} (keep (fn [{held-type :type held-payload :payload}]
                                     (case held-type
                                       :definition (when (= kind (:kind held-payload)) (get-in held-payload [:definition :id]))
                                       :aim-path (if (= :effects kind) (:id held-payload) (:cue-id held-payload (:id held-payload)))
                                       :modulation-cue (:id held-payload)
                                       :command (when (= :cues kind)
                                                  (or (get-in held-payload [:cue :id]) (:cue-id held-payload)))
                                       nil)))
                         held))
        launch-waits? (fn [{:keys [cue-id effect-id]}]
                        (let [cue (when (some? cue-id) (get-in model [:registry :cues cue-id]))
                              effect-id (or effect-id (:effect-id cue))]
                          (or (and (some? cue-id) (nil? cue))
                              (nil? effect-id)
                              (contains? (held-ids :cues) cue-id)
                              (contains? (held-ids :effects) effect-id))))
        held-launch? (fn [{held-type :type held-payload :payload}]
                       (or (= :cue-schedule held-type)
                           (and (= :command held-type) (contains? launch-commands (:op held-payload)))))
        rig-edit? (some ::rig-edit held)]
    (if (and (= :command type) (= :cue-stage/cancel (:op payload)))
      ;; A committed stage can cancel its waiting launch while a publication
      ;; is held. An open that still waits keeps its place ahead of Cancel.
      (nil? (cue-staging/stage model (:stage-id payload)))
      (case (message-class type (:op payload))
        :independent (boolean (and rig-edit? (not= :command type) (not (contains? rig-independent-message-types type))))
        :launch (launch-waits? (if (= :cue-schedule type) (:command payload) payload))
        :cancel (boolean (some held-launch? held))
        :dependent true))))

(defn- push-stage-cancel? [{:keys [op source]} {::keys [push-source]}]
  (and (= :cue-stage/cancel op) (:session-id push-source) (= source push-source)))

(defn- stage-opening-key [{:keys [type payload expected-epoch]}]
  (when (and (= :command type) (some? (:stage-id payload)) (some? (:stage-sequence payload)))
    [expected-epoch (select-keys payload [:show-id :epoch :source :stage-id :stage-sequence])]))

(defn- cancel-before-stage-launch
  "Keep an unadmitted launch behind an authenticated Push cancellation of
  that exact opening, including launches held in an earlier owner cycle.
  All other messages retain their intake order."
  [messages]
  (let [cancels (into #{} (keep (fn [{:keys [payload authority] :as message}]
                                 (when (push-stage-cancel? payload authority)
                                   (stage-opening-key message)))) messages)]
    (if (empty? cancels)
      messages
      (first
        (reduce (fn [[ready held remaining] {:keys [payload authority] :as message}]
                  (let [key (stage-opening-key message)]
                    (cond
                      (and (remaining key) (= :cue-stage/launch (:op payload)))
                      [ready (update held key (fnil conj []) message) remaining]

                      (and (remaining key) (push-stage-cancel? payload authority))
                      [(into (conj ready message) (get held key)) (dissoc held key) (disj remaining key)]

                      :else [(conj ready message) held remaining])))
                [[] {} cancels] messages)))))

(def ^:private ingress-order
  (reify java.util.Comparator
    (compare [_ left right]
      (Long/compare (:ingress-order left) (:ingress-order right)))))

(declare ^:private owner-cycle! ^:private enqueue-signal-write!)

(def ^:private ^:dynamic *owner-cycle-thread* nil)

(defn- on-owner-thread? [runtime]
  (or (identical? *owner-cycle-thread* (Thread/currentThread))
      (Thread/holdsLock (:lock runtime))))

(defn- require-off-owner-import! [runtime]
  (when (on-owner-thread? runtime)
    (throw (ex-info "Imports must be submitted outside the lighting owner cycle" {}))))

(defn tick!
  "Advance one owner cycle; restore resources/model together, then retire IO
  outside the owner lock. Reactive actions from the previous publication enter
  this cycle with fresh command identity and the captured source epoch."
  ([runtime] (tick! runtime (now-ms runtime)))
  ([runtime time-ms] (tick! runtime time-ms nil))
  ([runtime time-ms output-slot]
   (binding [*owner-cycle-thread* (Thread/currentThread)]
     (if-let [{:keys [tick-lock]} (:observer-worker runtime)]
       ;; The previous cycle's observers finish before this cycle reads its
       ;; inputs, so commands they submit land as they would inline. The tick
       ;; lock keeps a second caller from starting a cycle between another
       ;; caller's settle and commit; it is never held by a fold.
       (locking tick-lock
         (settle-observers! runtime)
         (owner-cycle! runtime time-ms output-slot))
       (owner-cycle! runtime time-ms output-slot)))))

(defn- admit-bound-message
  "Hold every message to the budget limits bound to a cue parameter (#901).
  A command checks itself in `command`, which also serves grid launches and
  linked writes; every other message is checked here for its payload's
  source, and a refusal throws, so the owner rejects the message with code
  :agent-budget-loosening and the model stays as it was."
  [model {:keys [type payload]} result]
  (if (and (not= :command type) (map? (:model result)) (not (::hold result)) (not (:restore? result)))
    (update result :model #(budget-policy/admit-bound model % (requester payload)))
    result))

(defn- restored-frame-model [model]
  (cond-> (effect-keyframes/without-checkpoints model)
    (get-in model fog-deadline/saved-ids-path) (update :extensions dissoc ::fog-deadline/saved-automatic-pumps)))

(defn- restored-frame [patch model saved-output]
  (if saved-output
    (update saved-output :universes
            #(fog-deadline/restore-packet patch (get-in model fog-deadline/saved-ids-path)
                                          (into {} (map (fn [[u values]] [u (byte-array (map unchecked-byte values))])) %)))
    (render/resolve-frame patch [] {:blackout? true})))

(defn- owner-cycle!
  "The body of one owner cycle (see tick!)."
  [runtime time-ms output-slot]
   (let [frame-start-ns (System/nanoTime)
         retired (volatile! []) candidates (volatile! []) retired-devices (volatile! [])
         restored-generation (volatile! nil) restarted-generation (volatile! nil)
         timeline-restored? (volatile! false)
         restoring-device (volatile! nil)
         committed-fault-events (volatile! [])
         author-request (volatile! nil)
         committed-bound? (volatile! false)]
     (try
       (locking (:lock runtime)
         ;; Launch checks read the last committed frame only on this owner
         ;; thread, under the lock and before the next frame is resolved.
         (push-thread-bindings {#'aim-paths/*committed-values* (committed-values runtime)
                                #'capability/*rig-index* (rig-indexer runtime)
                                ;; Quantised launches prepared off the frame (#918).
                                #'spatial/*prepared-launches* (some-> (:launch-prep runtime) :bindings)})
         (vreset! committed-bound? true)
         (when-let [[target output-slot] (when @(:running runtime) (capture-render-time runtime time-ms output-slot))]
           (let [before @(:state runtime)
                 time-ms (max target (get-in before [:model :time-ms]))
                 messages (java.util.ArrayList.)
                 inline-registrations (volatile! {})
                 ordinary-count (.drainTo ^LinkedBlockingQueue (:queue runtime) messages 256)
                 release-count (.drainTo ^LinkedBlockingQueue (:cue-release-queue runtime) messages 256)
                 gesture-ends (vals @(:push-gesture-ends runtime))
                 _ (when gesture-ends
                     (vreset! (:push-gesture-ends runtime) {})
                     (doseq [message gesture-ends] (.add messages message)))
                 _ (when (or gesture-ends (and (pos? ordinary-count) (pos? release-count)))
                     (.sort messages ingress-order))
                 ;; Messages the previous cycle held back come first, in their order.
                 _ (when-let [held (seq @(:held-messages runtime))]
                     (reset! (:held-messages runtime) [])
                     (.addAll messages 0 ^java.util.Collection (vec held)))
                 messages (if (pos? release-count) (cancel-before-stage-launch messages) messages)
                 _ (vreset! candidates (vec (keep #(get-in % [:payload :candidate]) messages)))
                 reactive-error (volatile! nil)
                 actions (try (connections/drain-actions! (:connections runtime))
                              (catch Exception error (vreset! reactive-error (error-data error)) []))
                 _ (doseq [action actions]
                     (.add messages {:type :command :reply (promise) :expected-epoch (get-in before [:model :epoch])
                                     :payload (assoc action :command-id (str (UUID/randomUUID))
                                                     :source {:adapter :reactive :session-id (:id runtime)})}))
                 physical-receipts (output-scheduler/drain-receipts! (:publisher runtime))
                 physical-now ((:now-ms (:publisher runtime)))
                 frame-reference (when-let [input (get-in runtime [:section-reference :input])]
                                   (assoc @input :frame-at-ms (or (:deadline-ms output-slot) physical-now)))
                 [clock-model audio-clock-confidence clock-rebase segment]
                 (source-clock-model runtime (:model before) time-ms (::clock-segment before))
                 ;; Millisecond show progress stands still over an interval that
                 ;; began stopped, as beat progress does (#699).
                 held-ms (let [previous (:model before)]
                           (if (false? (get-in previous [:transport :playing?]))
                             (max 0 (- time-ms (get-in previous [:transport :time-ms] (:time-ms previous 0)))) 0))
                 clock-model (retargets/visit (show-clock/hold clock-model held-ms))
                 ;; Draft commands edit this cycle's view; it is published only after the frame commits.
                 draft-initial @(:scene-draft runtime)
                 draft-view (atom draft-initial)
                 video-admissions (volatile! (:video-admissions before))
                 owner-runtime (assoc runtime ::draft-view draft-view)
                 record-gestures? (some :record-gestures? (vals @(:observers runtime)))
                 [model receipts restored? restored-output processed held]
                 (reduce
                  (fn [[model receipts restored? restored-output processed held :as acc] {:keys [reply authority] :as message}]
                    (cond
                      ;; A message that depends on a publication waiting for
                      ;; its check waits with it, in order; everything else,
                      ;; blackout, master, transport and controller input
                      ;; included, goes ahead (#784).
                      (and held (waits-behind? model held message))
                      (assoc acc 5 (conj held (cond-> message (contains? publication-types (:type message)) (assoc ::held? true))))
                      :else
                    (try
                      (let [cycle-ms (if restored? (:time-ms model) time-ms)
                            applied (apply-message model message cycle-ms owner-runtime)
                            admitted (admit-bound-message model message applied)
                            result (hold-rig-edit runtime model message admitted cycle-ms)]
                       (if-let [waiting (::hold result)]
                        (assoc acc 5 (conj (or held []) waiting))
                      (let [command (when (= :command (:type message)) (:payload message))
                            ;; The reducer supplies the committed edit or rollback value.
                            gesture-write (when (#{:gesture/sample :gesture/cancel :history/set-vector} (:op command))
                                            (first (filter (comp #{:param/changed} :type) (:events result))))
                            gesture-write (if (and record-gestures? gesture-write (:operator-id authority)
                                                   (#{:gesture/sample :gesture/cancel} (:op command))
                                                   (nil? (:component command)))
                                            (let [{:keys [cue-id definition]} (get-in model [:instances (:instance-id gesture-write)])
                                                  schema (get-in definition [:params (:param gesture-write)])
                                                  accepted (get-in result [:model :control :history (get-in result [:ack :command-id])])]
                                              (if (and (:operator-id accepted) (#{:number :integer} (:type schema)))
                                                (assoc gesture-write
                                                       ::signal-tracks/target {:cue-id cue-id :schema (select-keys schema [:type :bounds :unit])}
                                                       ::signal-tracks/owner (select-keys accepted [:command :operator-id]))
                                                gesture-write))
                                            gesture-write)]
                        (when-let [candidate (:candidate result)]
                          (vswap! retired conj (connections/commit-restore! (:connections runtime) candidate))
                          (restore-live-capture! runtime (:model result))
                          (if (get-in message [:payload :timeline-restore?])
                            (do (vreset! timeline-restored? true)
                                (vreset! video-admissions (video-hub/owned-configs (:video runtime))))
                            (do (vreset! video-admissions nil)
                                (vreset! restored-generation (:generation (connections/status (:connections runtime))))))
                          (let [{:keys [session-id lease after-restore!]} authority]
                            (vreset! restoring-device (when after-restore! (assoc authority :receipt reply)))
                            (reset! (:device-reconnects runtime) (if after-restore! {session-id lease} {})))
                          ;; Detach atomically; opening sessions also verify their captured epoch.
                          (vswap! retired-devices into (detach-devices! runtime)))
                        (when (and (not (:candidate result)) (not= (:epoch model) (get-in result [:model :epoch])))
                          (vreset! restarted-generation (connections/commit-restart! (:connections runtime) (:model result)))
                          (reset! (:device-reconnects runtime) {})
                          (vswap! retired-devices into (detach-devices! runtime)))
                        (when (and @video-admissions (= :video-mapping (:type message))
                                   (#{:put-source :activate-source} (get-in message [:payload :op])))
                          (let [id (get-in message [:payload :id])]
                            (vswap! video-admissions assoc id (get-in (:model result) [:settings :video :sources id]))))
                        (when-let [[key handler] (:inline-registration result)]
                          (when (fn? handler) (vswap! inline-registrations assoc key handler)))
                        [(cond-> (preference/observe model (:model result) {:attention? true :message message})
                           (or (not (identical? (:transport model) (get-in result [:model :transport])))
                               (not= (:epoch model) (get-in result [:model :epoch]))
                               (:restore? result))
                           retargets/visit)
                         (conj receipts [reply (:ack result) command (:replayed? result) gesture-write])
                         (or restored? (:restore? result))
                         (if (:restore? result) (:restored-output result) restored-output)
                         (conj processed message) held])))
                      (catch Exception error
                        [model (conj receipts [reply (merge {:status :rejected} (error-data error)) (when (= :command (:type message)) (:payload message))])
                         restored? restored-output (conj processed message) held]))))
                  [(-> (consume-sync! runtime (consume-audio! runtime (staging/collect (staging/begin clock-model)
                                                       :reactive {:kind :runtime :id :reactive} (:pending-reactive-faults before)) time-ms))
                       (calibration/advance physical-receipts physical-now)
                       (photometry/advance physical-receipts physical-now)
                       (fog-scan/expire physical-now)) [] false nil [] nil] messages)
                 ;; Held messages keep their prepared restore for a later cycle.
                 _ (reset! (:held-messages runtime) (vec held))
                 ;; A rig edit refused on re-apply, or now a no-op, leaves its
                 ;; preparation behind: stop its compiles (#811).
                 _ (when-not (some ::rig-edit held) (retire-rig-preparation! runtime))
                 _ (when held (vreset! candidates (vec (keep #(get-in % [:payload :candidate]) processed))))
                 time-ms (if restored? (:time-ms model) time-ms)
                 _ (when (or restored? @restarted-generation)
                     (reset! draft-view nil)
                     (when restored? (reset! (:clock runtime) {:origin-nanos (System/nanoTime) :time-ms time-ms}))
                     (reset! (:leases runtime) {})
                     (locking (:sync-input runtime)
                       (reset! (:sync-input runtime) {:epoch (:epoch model) :events []}))
                     (locking (:audio-input runtime)
                       (reset! (:audio-input runtime) {:epoch (:epoch model) :events [] :features nil})))
                 ;; Staged cues follow their cue's definition before a grid launch fires (#477).
                 model (cue-staging/refresh model)
                 model (if (cue-timing/active? model)
                         (cue-timing/advance model (cue-clock-identity runtime model) time-ms @(:leases runtime) command
                                             (when (pos? (:grid-lookahead-frames runtime))
                                               {:period-ms (/ 1000.0 (:frame-rate runtime))
                                                :frames (:grid-lookahead-frames runtime)}))
                         model)
                 ;; A quantized Room draft fires at the same point as grid cue launches.
                 model (if (and (not restored?) (:pending-apply @draft-view))
                         (fire-scene-draft runtime draft-view model time-ms)
                         model)
                 model (reduce (fn [m instance]
                                 (let [session (get-in instance [:source :session-id])
                                       seen (get @(:leases runtime) session (:started-at-ms instance))]
                                   (if (and session (#{:web "web"} (get-in instance [:source :adapter]))
                                            (= :held (:launch-mode instance))
                                            (= :running (:phase instance)) (> (- time-ms seen) 10000))
                                     ;; The lapsed web session ends its own hold.
                                     (:model (command m {:op :instance/end :instance-id (:id instance)
                                                         :source (:source instance)} time-ms)) m)))
                               model (vals (:instances model)))
                 photo-session (photometry/current model)
                 model (if (and photo-session (not= (:base-rig photo-session) (:rig model))) (photometry/disarm model) model)
                 photo-session (photometry/current model)
                 presentation-token (when (:independent-output? runtime) (begin-presentation! runtime model output-slot))
                 presentation-token (cond-> presentation-token
                                      presentation-token (assoc :calibration (or (photometry/marker photo-session) (calibration/marker model))))
                 sampling-session (volatile! nil)
                 started (System/nanoTime)
                 next-state
                 (if restored?
                   (let [params (-> (parameter-sources/sample model {:time-ms time-ms :transport (:transport model)} {})
                                    (with-random-priorities {:priority-overrides (modulation/captured-priority-overrides model)}))
                         random (modulation/captured-overrides model)]
                     {:parameter-samples params :modulation-view {:overrides random}
                      :resolved-param-overrides (merge-with merge random (:overrides params))
                      :keyframes (effect-keyframes/restored model)
                      :model (restored-frame-model model)
                      :output (restored-frame (patch! runtime (get-in model [:rig :fixtures])) model restored-output)
                      :status {:restored? true :frame-ms 0}})
                   (try
                     (let [model (-> (advance-sensors! runtime model time-ms)
                                     (fence-section-pattern-runs runtime audio-clock-confidence)
                                     (subscribers/advance time-ms (event-callbacks/results (:event-callbacks runtime)) (scheduler-host runtime))
                                     (composition/advance time-ms) (advance-auto time-ms runtime)
                                     (audio-return/advance (duplex/frame-input! (:audio-returns runtime)) time-ms routing/admit-sync)
                                     (routing/advance time-ms routing-command)
                                     ;; The derived samples of a linked-knob envelope are not new retargets.
                                     (knobs/advance-envelopes time-ms command-with-budget)
                                     ;; Macro, automation and routing writes above can override a ramp this frame.
                                     (subscribers/advance-ramps time-ms))]
                       (render-frame runtime before model time-ms
                                     {:started started :frame-start-ns frame-start-ns
                                      :photo-session photo-session :sampling-session sampling-session}))
                     (catch Exception error
                       (assoc before :model model :status {:error (error-data error)} :fault-events []
                              :output (if (or (pause-look/blackout? model) (zero? (:master model)))
                                        (render/resolve-frame (patch! runtime (get-in model [:rig :fixtures])) [] {:blackout? true})
                                        (:output before))))))
                 message-receipts (map vector processed receipts)
                 signal-outcomes (get-in runtime [:signal-writes :outcomes])
                 operations (concat @signal-outcomes
                                    (keep (fn [[message [_ ack _ replayed?]]]
                                            (when-not (or replayed? (::deferred-signal-write ack))
                                              {:operation (:type message) :command (get-in message [:payload :op])
                                               :ack ack :emitter-id (or (get-in message [:authority :operator-id])
                                                                      (get-in message [:payload :source :adapter]))}))
                                          message-receipts))
                 ;; The local segment and confidence belong to this clock sample and its resource generation.
                 next-state (assoc next-state
                                   ::clock-segment (when-not (or restored? @restarted-generation) segment)
                                   :checkpoint-results (checkpoint-results before message-receipts)
                                   :video-admissions (when-let [admissions @video-admissions]
                                                       (select-keys admissions (keys (get-in model [:settings :video :sources]))))
                                   :rig-edit-results (rig-edit-results before message-receipts)
                                   :transport-generation @(:presentation-clock runtime)
                                   :audio-clock-confidence (when-not (or restored? @restarted-generation) audio-clock-confidence))
                 next-state (cond-> next-state frame-reference (assoc :timeline-reference frame-reference))
                 ;; Agent changes from this cycle's scheduled steps, for preference credit (#838);
                 ;; operator input counts only from the messages above, never the owner's own writes.
                 next-state (update next-state :model #(preference/observe model % {:attention? false}))
                 [preference-model preference-events] (preference/take-pending (:model next-state))
                 next-state (cond-> next-state preference-events (assoc :model preference-model))
                 next-state (if (:capture-auto-turns? runtime)
                              (-> next-state
                                  (assoc :auto-turns (get-in next-state [:model ::auto-turns] []))
                                  (update :model dissoc ::auto-turns))
                              next-state)
                 fired-outcomes (cue-timing/fired-outcomes (:model next-state))
                 next-state (if (seq fired-outcomes) (update next-state :model cue-timing/clear-fired-outcomes) next-state)
                 next-state (advance-section-patterns runtime before next-state (or restored? @restarted-generation))
                 committed (show-events/commit (:event-admit runtime) (:model before) next-state operations)
                 next-state (venue-fog/commit! runtime (:state committed)
                              (patch! runtime (get-in next-state [:model :rig :fixtures])) restored?)
                 epoch (get-in next-state [:model :epoch])
                 previous-outcomes (if (= epoch (get-in before [:model :epoch]))
                                     (:history-command-outcomes before []) [])
                 previous-source-outcomes (if (= epoch (get-in before [:model :epoch]))
                                            (:parameter-source-outcomes before []) [])
                 previous-staged-outcomes (if (= epoch (get-in before [:model :epoch]))
                                            (:staged-command-outcomes before []) [])
                 next-state (assoc next-state
                                   :accepted-by-source (count-accepted (:accepted-by-source before) message-receipts)
                                   :history-command-outcomes
                                   (operator-history/committed-outcomes previous-outcomes epoch message-receipts)
                                   :parameter-source-outcomes
                                   (parameter-sources/committed-outcomes previous-source-outcomes epoch message-receipts)
                                   :staged-command-outcomes
                                   (cue-staging/committed-outcomes previous-staged-outcomes epoch message-receipts))]
             (when (or (seq (get-in next-state [:output :fog-demands])) @(:fog-deadlines runtime))
               (swap! (:fog-deadlines runtime) fog-deadline/remember
                      (or (:frame-id presentation-token) (get-in next-state [:model :frame-number] 0))
                      (when-not restored? (get-in next-state [:output :fog-demands]))))
             ;; Every consumer of this committed state shares one parameter
             ;; sample, held beside it rather than inside it (#533).
             (let [state (:live-runs runtime)
                   committed (waveforms/remember-frame! (:state runtime)
                                                        (dissoc next-state :autopilot-author-request :pending-reactive-faults))]
               (if (and restored? (:enabled? @state))
                 (locking (:player-lock @state)
                   (restore-live-device-layouts! state (:model committed))
                   (reset! (:state runtime) committed))
                 (reset! (:state runtime) committed)))
             (when (seq @signal-outcomes) (reset! signal-outcomes []))
             (prepare-held-rig-edit! runtime (:model next-state))
             (commit-draft-view! runtime draft-initial @draft-view)
             (vreset! author-request (:autopilot-author-request next-state))
             (event-callbacks/publish! (:event-callbacks runtime) (:model next-state) @inline-registrations)
             (vreset! committed-fault-events
                      (into (vec (:fault-events next-state)) (keep (fn [event]
                              (when (= :event/handler-failed (:type event))
                                (assoc (:data event) :type :event/handler-failed)))) (:events committed)))
             ;; Committed preference presses go to the ledger's own thread; log! never waits (#838).
             (when-let [ledger (and preference-events (:preference-ledger runtime))]
               (doseq [event preference-events]
                 (try (agent-log-writer/log! ledger {:record (preference/json-record event)})
                      (catch Exception error (agent-log-writer/refuse! ledger {:errors [(.getMessage error)]})))))
             (doseq [[message [reply ack]] message-receipts]
               (if (::deferred-signal-write ack)
                 (enqueue-signal-write! runtime message)
                 (deliver reply ack)))
             (when-not restored?
               (try (observe-sync-commands! runtime (:model before) (:model next-state) receipts
                                           (:events committed) fired-outcomes)
                    (catch Exception error
                      (swap! (:state runtime) assoc-in [:status :sync-error] (error-data error)))))
             ;; The restored snapshot can supply a preview. The next regular
             ;; frame renders fresh data for the current physical output owner.
             (when-not @timeline-restored?
               (try (if (:independent-output? runtime)
                      (when-not (get-in next-state [:status :error])
                        (output-scheduler/complete! (:publisher runtime)
                                                    (cond-> presentation-token
                                                      output-slot (assoc :show-time-ms (get-in next-state [:model :time-ms])
                                                                         :beat (get-in next-state [:model :transport :beat])))
                                                    (assoc (:output next-state) :safety-state (get-in next-state [:output :fog-demands]))))
                      (send-output! runtime (get-in next-state [:output :universes]) (get-in next-state [:model :frame-number] 0)
                                    (get-in next-state [:output :fog-demands])))
                    (catch Exception error
                      (swap! (:state runtime) assoc-in [:status :output-error] (error-data error)))))
             ;; After the frame is handed to output, so the fold never delays it.
             (when-not restored? (observe-committed! runtime (:model next-state)))
             ;; Launches now waiting for a grid boundary are prepared off the frame (#918).
             (when-let [prep (:launch-prep runtime)] (launch-prep/submit! prep (:model next-state)))
             (let [observers (vals @(:observers runtime))
                   publication (try (connections/publish! (:connections runtime) (effect-keyframes/source (block-trace/source next-state) (:keyframes next-state))
                                            (boolean (some (fn [observer] ((:tracing? observer))) observers)))
                                    (catch Exception error (vreset! reactive-error (error-data error)) nil))
                   trace (:delivery-trace publication)]
               (when (seq (:faults publication))
                 (vswap! committed-fault-events into (:faults publication))
                 (swap! (:state runtime) assoc :pending-reactive-faults (:faults publication)))
               (doseq [observer observers]
                 ((:events! observer) (show-events/clock-context (:model next-state))
                  (:events committed) (:deliveries committed) trace)))
             (when @reactive-error
               (swap! (:state runtime) assoc-in [:status :reactive-error] @reactive-error))
             (let [gesture-writes (when record-gestures?
                                    (into {} (keep (fn [[_ ack _ replayed? write]]
                                                     (when (and (not replayed?) (::signal-tracks/target write)
                                                                (= :accepted (:status ack))
                                                                (= (:epoch ack) (get-in next-state [:model :epoch])))
                                                       [(:command-id ack) (assoc (::signal-tracks/owner write)
                                                                                 :ack ack :write (dissoc write ::signal-tracks/owner))])))
                                          receipts))]
               (doseq [observer (vals @(:observers runtime))]
                 ((:frame! observer) (cond-> @(:state runtime)
                                       (and (:record-gestures? observer) (seq gesture-writes))
                                       (assoc ::signal-tracks/gesture-writes gesture-writes)))))
             (let [elapsed (/ (- (System/nanoTime) frame-start-ns) 1.0e6)
                   defer? (cue-pads/govern! (:cue-pad-previews runtime) elapsed (/ 1000.0 (:frame-rate runtime)))]
               (when-let [sampling @sampling-session]
                 (swap! (:state runtime) assoc :cadence
                        (cadence/finish (assoc sampling :defer-live-slowdown? defer?) (:model next-state) elapsed)))
               ;; Queued after the live frame's owner time is measured and published.
               (schedule-audition! runtime (:model next-state) (get-in next-state [:model :time-ms]) elapsed
                                   ;; A transport discontinuity rebased the live model by this beat
                                   ;; step; a stopped interval held its millisecond progress.
                                   (cond-> []
                                     clock-rebase
                                     (conj {:timeline (:timeline draft-initial)
                                            :from-beat (get-in before [:model :transport :beat])
                                            :beat (get-in next-state [:model :transport :beat])
                                            :discontinuity? (:discontinuity? clock-rebase)})
                                     (pos? held-ms) (conj {:timeline (:timeline draft-initial) :held-ms held-ms})))))))
       (finally
         (when @committed-bound? (pop-thread-bindings))
         ;; First, so a later failure cannot leave detached IDs in :closing.
         (retire-devices! runtime @retired-devices nil)
         (when-let [request @author-request]
           (authoring/request! (agent-manager runtime) request #(submit! runtime :autopilot-authored %)))
         (effect-faults/offer! (:effect-logs runtime) @committed-fault-events)
         (finish-resource-work! runtime @retired @candidates
                                @restored-generation @restarted-generation)
         ;; Queued on the restored device's own lane, behind only its old session's close.
         (retire-devices! runtime []
                          (when-let [{:keys [receipt session-id] :as device} @restoring-device]
                            (when (and (realized? receipt) (= :accepted (:status @receipt)))
                              {:session-id session-id :run! #(reopen-restoring-device! runtime device)})))
         (rdm/reconcile! (:rdm runtime))
         (let [{:keys [model video-admissions]} @(:state runtime)]
           (when @(:running runtime)
             (video-hub/request-reconcile! (:video runtime)
                                           (video-hub/admitted-configs (get-in model [:settings :video :sources]) video-admissions)))
           ;; Hand the committed shader uniforms to their producer; it never
           ;; renders here, and a stopped producer ignores them (#673).
           (shader-producer/sync! (:shader-video runtime) (video-shader/requests model))
           (let [^Object signal (:video-frame-signal runtime)] (locking signal (.notifyAll signal))))))))

(defn- prepare-rig-edit [model proposed]
  (let [basis (:rig model)
        proposed (dissoc proposed :runtime-id :expected-epoch)
        types (get-in model [:registry :fixtures])
        proposed (cond-> proposed
                   (map? (:fixtures proposed))
                   (update :fixtures (partial fixture-patch/expand types))
                   ;; Entries marked :placement? are instantiated from their
                   ;; published type, as :fixture-patch does (#226).
                   (vector? (:fixtures proposed))
                   (update :fixtures (partial fixture-service/admit-placements types)))]
    {:basis basis :rig (rig/prepare-edit basis proposed)}))

(defn- ingress-queue [runtime type payload authority]
  (if (or (= type :cue-cancel)
          (and (= type :command)
               (or (= :cue/cancel-launch (:op payload))
                   (push-stage-cancel? payload authority))))
    (:cue-release-queue runtime)
    (:queue runtime)))

(defn- enqueue-device-gesture-end! [runtime {:keys [payload authority reply expected-epoch] :as message}]
  ;; Under the owner lock, each open gesture or queued begin can reserve only
  ;; one end or cancel. Both sources are bounded and drained in the same owner cycle.
  (let [ends (:push-gesture-ends runtime)
        key (device-gesture-key payload authority)
        queued-begin? (fn [queued]
                        (and (= :command (:type queued)) (= :gesture/begin (get-in queued [:payload :op]))
                             (= expected-epoch (:expected-epoch queued)) (= authority (:authority queued))
                             (= key (device-gesture-key (:payload queued) (:authority queued)))))]
    (cond
      (contains? @ends key)
      (deliver reply {:status :rejected :code :gesture-end-queued :command-id (:command-id payload)})

      (or (open-device-gesture (:model @(:state runtime)) key)
          (some queued-begin? (iterator-seq (.iterator ^LinkedBlockingQueue (:queue runtime))))
          (some queued-begin? @(:held-messages runtime)))
      (vswap! ends assoc key message)

      :else (deliver reply {:status :rejected :code :unknown-gesture :command-id (:command-id payload)}))))

(declare ^:private check-restored-signal-save!)

(declare push-mode-set! enqueue-owner! studio-intent! studio-report)

(defonce ^:private push-mode-queue (agent nil))

(defonce ^:private push-save-queue (agent nil))

(defn- enqueue! [runtime type payload authority {:keys [checkpoint-request staged-outcome? sidecar-directory timeline-restore?] :as options}]
   (cond
     (and (= :command type) (= :studio/intent (keyword (:op payload))))
     ;; Studio intents are runtime state for the claiming tab, not the model (#1415).
     (let [epoch (get payload :expected-epoch (:epoch (:model @(:state runtime))))
           current? (and @(:running runtime) (= epoch (:epoch (:model @(:state runtime))))
                         (or (nil? (:runtime-id payload)) (= (:id runtime) (:runtime-id payload))))]
       (doto (promise) (deliver (cond-> (if current?
                                          (studio-intent! runtime payload)
                                          {:status :rejected :code :stale-epoch :message "Show stopped or session changed"})
                                  (:command-id payload) (assoc :command-id (:command-id payload))))))

     (and (= :command type) (= :push/mode-set (keyword (:op payload))))
     ;; Push modes live in device sessions, not the model (#1326). Off the
     ;; caller's thread: a bound Push button arrives holding its session lock.
     (let [reply (promise)
           epoch (get payload :expected-epoch (:epoch (:model @(:state runtime))))]
       ;; One transition at a time, in submission order: two quick presses
       ;; must not both see :push/live and undo each other.
       (send-off push-mode-queue
                 (fn [_] (deliver reply (try (if (and @(:running runtime) (= epoch (:epoch (:model @(:state runtime))))
                                            (or (nil? (:runtime-id payload)) (= (:id runtime) (:runtime-id payload))))
                                     (push-mode-set! runtime payload)
                                     {:status :rejected :code :stale-epoch :message "Show stopped or session changed"
                                      :command-id (:command-id payload)})
                                   (catch Exception error {:status :rejected :message (.getMessage error)})))))
       reply)

     (and (= :command type) (= :show/save (keyword (:op payload))))
     ;; File IO, off the caller's thread (a Push press holds its session lock),
     ;; on its own queue so a slow write never holds up Push mode changes.
     (let [reply (promise)
           epoch (get payload :expected-epoch (:epoch (:model @(:state runtime))))]
       (send-off push-save-queue
                 (fn [_] (deliver reply (try (if (and @(:running runtime) (= epoch (:epoch (:model @(:state runtime))))
                                                      (or (nil? (:runtime-id payload)) (= (:id runtime) (:runtime-id payload))))
                                               (push-save! runtime payload)
                                               {:status :rejected :code :stale-epoch :message "Show stopped or session changed"
                                                :command-id (:command-id payload)})
                                             (catch Exception error {:status :rejected :message (.getMessage error)})))))
       reply)

     :else (enqueue-owner! runtime type payload authority options)))

(defn- enqueue-owner! [runtime type payload authority {:keys [checkpoint-request staged-outcome? sidecar-directory timeline-restore?]}]
   (let [reply (promise) candidate (volatile! nil)]
     (try
       (let [before (:model @(:state runtime))
             launch-budget? (and (= :settings type) (= launch-budget/settings-scope (:scope payload)))
             web-launch-budget? (and launch-budget? (= :web (get-in payload [:source :adapter]))
                                     (string? (:operator-id authority)))
             epoch (get payload :expected-epoch (:epoch before))]
         (when web-launch-budget?
           (when-not (launch-budget/valid-limit? (:expected-launches-per-beat payload))
             (throw (ex-info "Agent launch budget edits need the previously configured limit"
                             {:code :invalid-agent-launch-budget})))
           (when-not (and (= epoch (:expected-epoch payload) (:epoch before)) (= (:id runtime) (:runtime-id payload)))
             (throw (ex-info "The show changed. Reload its launch limit and try again." {:code :stale-epoch}))))
         (when-not (and @(:running runtime) (= epoch (:epoch before))
                        (or (not (#{:photometry :fog-calibration :venue-surface} type)) (and (= epoch (:expected-epoch payload)) (= (:id runtime) (:runtime-id payload))))
                        (or (nil? (:runtime-id payload)) (= (:id runtime) (:runtime-id payload))))
           (throw (ex-info "Show stopped or session changed" {})))
         (when (and (= :import type) authority) (require-import-device! runtime authority))
         (when (contains? (get output-arming type) (keyword (:op payload)))
           (require-devices! runtime [type (keyword (:op payload))]))
         (when (or (= :import type) (and (= :signal-tracks type) (signal-tracks/put-operation? payload)))
           (require-off-owner-import! runtime))
         (let [;; A client's receipt for a rig edit travels beside the payload (#811).
               receipt-id (when (#{:rig :fixture-patch} type) (:receipt-id payload))
               payload (cond-> payload (#{:rig :fixture-patch} type) (dissoc :receipt-id))
               payload (if (= :rig type) (prepare-rig-edit before payload) payload)
               payload (if (= :signal-tracks type) (signal-tracks/prepare-operation payload) payload)
               payload (if (and (= :fog-calibration type) (= :fit (:op payload)))
                         (merge payload (fog-scan/prepare-fit before (:session-id payload) (:trace @(:venue-fog runtime))))
                         payload)
               payload (if (= :import type)
                         (let [document (persistence/read-string (:source payload))
                               expected-show-id (:expected-source-show-id payload)
                               _ (when (and expected-show-id (not= expected-show-id (get-in document [:model :show-id])))
                                   (throw (ex-info "Checkpoint belongs to a different show" {:code :wrong-show})))
                               calibration-armed? (or (photometry/current (:model document))
                                                      (get-in document (into [:model] (conj calibration-session/artifact-path :armed?))))
                               ;; Strip scoped ownership before thaw rekeys instance sources.
                               document (update document :model (comp fog-control/disarm-restored fog-scan/disarm photometry/disarm calibration/disarm-restored))
                               _ (venue-fog/validate-saved! (:model document))
                               restored-before (persistence/thaw before document)
                               restored (calibration/disarm-restored restored-before)
                               frame-output (when-not (or calibration-armed?
                                                          (and timeline-restore? (get-in runtime [:sink :send!])))
                                              (:frame-output document))
                               prepared (connections/prepare-restore (:connections runtime) restored)
                               _ (vreset! candidate prepared)
                               {model :model result :result}
                               (legacy-tracks/prepare restored sidecar-directory
                                                     #(check-restored-signal-save! runtime prepared % frame-output))]
                           (cond-> {:model model :frame-output frame-output :candidate (assoc prepared :model model)
                                    :signal-track-recovery result}
                             timeline-restore? (assoc :timeline-restore? true)))
                         (if (= :calibration type)
                           (do
                             (when (= :solved (:op payload)) (throw (ex-info "Solve results must be computed by the host" {})))
                             (if (= :solve (:op payload))
                               (let [scan (calibration/current before)]
                                 (when (:armed? scan) (throw (ex-info "Cancel/finish output before fitting a stable capture" {})))
                                 (assoc payload :op :solved :expected-evidence-revision (:evidence-revision scan)
                                        :result (calibration-session/solve scan (calibration/resolve-fixture-ids before (:verified-axis-fixture-ids payload)))))
                               (dissoc payload :runtime-id :expected-epoch)))
                           (dissoc payload :runtime-id :expected-epoch)))
               queue (ingress-queue runtime type payload authority)
               rejection (locking (:lock runtime)
                           (when (and (= :import type) authority)
                             (require-import-device! runtime authority))
                           (if-not (and @(:running runtime) (= epoch (get-in @(:state runtime) [:model :epoch])))
                             :stale-epoch
                             (let [message (cond-> {:type type :payload payload :reply reply :expected-epoch epoch
                                                    :ingress-order (vswap! (:ingress-order runtime) inc)}
                                             (and authority (or (#{:command :import} type) web-launch-budget?)) (assoc :authority authority)
                                             checkpoint-request (assoc ::checkpoint-request checkpoint-request)
                                             staged-outcome? (assoc ::cue-staging/stream-outcome? true)
                                             (string? receipt-id)
                                             (assoc ::rig-receipt {:id receipt-id
                                                                   :identity {:runtime-id (:id runtime) :show-id (:show-id before)
                                                                              :epoch epoch}}))]
                               (if (and (= :command type) (device-gesture-terminal? payload authority))
                                 (do (enqueue-device-gesture-end! runtime message) nil)
                                 ;; Messages a cycle held back still count against the
                                 ;; queue's 256 slots (#784).
                                 ;; Blackout, master, transport and the other commands
                                 ;; that never wait are not crowded out by held messages (#811).
                                 (when-not (and (< (+ (.size ^LinkedBlockingQueue queue)
                                                      (if (and (= :command type) (= :independent (message-class type (:op payload))))
                                                        0 (count @(:held-messages runtime))))
                                                   256)
                                                (.offer ^LinkedBlockingQueue queue
                                                        (if (contains? publication-types type) (prepare-publication! runtime message nil) message)))
                                   :queue-full)))))]
           (when rejection (throw (ex-info "Show changed or command queue is full" {:code rejection})))))
       (catch Exception error
         (when @candidate (connections/abort-prepared! @candidate))
         (let [command-id (or (:command-id payload) (get-in payload [:command :command-id]))]
           (deliver reply (cond-> (merge {:status :rejected} (error-data error))
                            (#{:preview-only :queue-full :stale-epoch} (:code (ex-data error)))
                            (assoc :code (:code (ex-data error)))
                            command-id (assoc :command-id command-id))))))
     reply))

(defn submit!
  "Enqueue an operation. Full restores are validated and resource-prepared off
  the frame-owner lock, then committed atomically by the next owner cycle.
  Signal track puts validate on the submitting thread before enqueuing.
  Their receipts resolve after the complete save check and model commit.
  Submit them outside the owner cycle.
  Use :cue-schedule and :cue-cancel for explicit musical launch timing.
  Host adapters pass authenticated operator authority as a separate argument.
  Serialized payloads cannot confer operator privileges."
  ([runtime payload] (submit! runtime :command payload))
  ([runtime type payload] (submit! runtime type payload nil))
  ([runtime type payload authority] (enqueue! runtime type payload authority nil)))

(defn submit-staged-action!
  "Submit a stage action from Studio's trusted listener and retain its owner
  reply for the committed Studio stream."
  [runtime payload]
  (enqueue! runtime :command payload nil {:staged-outcome? (cue-staging/stage-actions (:op payload))}))

(defn quantized-cue-status
  "Return a queued, fired, cancelled or missed launch receipt by command ID."
  [runtime command-id]
  (cue-timing/receipt (:model @(:state runtime)) command-id))

(defn clear-holds!
  "Clear performer holds at once so agents may write again (#854): every hold,
  or the one on destination. Studio's Clear in the Scheduled list sends the
  same command. Returns the receipt promise.

    @(clear-holds! runtime)
    @(clear-holds! runtime {:target :param :instance-id \"1:3\" :param :level})"
  ([runtime] (clear-holds! runtime nil))
  ([runtime destination]
   (submit! runtime (cond-> {:op :holds/clear :source {:adapter :repl :session-id "repl"}}
                      destination (assoc :destination destination)))))

(defn schedule
  "Read the beat-clock schedule Studio shows: upcoming events (scheduled and
  subscriber steps), active ramps and recent outcomes. Pass :compact for the
  low-token agent form. See docs/scheduler.md."
  ([runtime] (subscribers/schedule-view (:model @(:state runtime))))
  ([runtime form]
   (case form
     :compact (subscribers/compact-view (:model @(:state runtime)))
     :full (schedule runtime))))

(defn agent-launch-limit
  "Read the committed limit for scheduled agent launches per beat.
  A nil result means unlimited. Studio Debug shows the same limit."
  [runtime]
  (launch-budget/configured-limit (:model @(:state runtime))))

(defn configure-agent-launch-budget!
  "Queue a local operator's limit change and return an acknowledgement promise.

    @(configure-agent-launch-budget! runtime 12)
    @(configure-agent-launch-budget! runtime :unlimited)"
  [runtime limit]
  (submit! runtime :settings {:scope launch-budget/settings-scope :values {:launches-per-beat limit}
                             :source {:adapter :repl}}))

(defn launch-forecast
  "Read committed agent cue launch demand per due beat. This uses the same
  projection as Studio's agent observation. Pass a measured cost per supported
  launch in nanoseconds, microseconds or milliseconds to override the runtime's
  :launch-unit-cost calibration for this read.

    (launch-forecast runtime)
    (launch-forecast runtime {:value 0.12 :unit :milliseconds})

  See tolglow.event-subscribers/launch-forecast for scope and provenance."
  ([runtime] (launch-forecast runtime (:launch-unit-cost runtime)))
  ([runtime unit-cost]
   (subscribers/launch-forecast (:model @(:state runtime)) unit-cost)))

(defn- timeline-lock
  "Place recording geometry at the physical instant of the committed beat.
  The current lock can revoke that forecast while a timeline query is queued."
  [captured current now]
  (let [{:keys [position frame-at-ms]} captured
        live (reference-position/snapshot current now)
        same-session? (and (= (:provenance position) (:provenance current))
                           (= (:occurrence position) (:occurrence current))
                           (= (:generation position) (:generation current)))]
    (cond
      (not= :locked (:status live)) live
      (and same-session? (<= (:now-ms position 0) frame-at-ms))
      (let [at-frame (reference-position/snapshot position frame-at-ms)]
        (if (= :locked (:status at-frame))
          (let [remaining (- (:valid-for-ms at-frame) (max 0.0 (- now frame-at-ms)))]
            (if (pos? remaining)
              (assoc at-frame :valid-for-ms (min remaining (:valid-for-ms live)))
              {:status :unavailable :reason :expired}))
          at-frame))
      :else {:status :unavailable :reason :waiting})))

(defn- timeline-reference [runtime committed]
  (let [epoch (get-in committed [:model :epoch])
        captured (:timeline-reference committed)]
    (when (and captured (= epoch (:epoch captured)))
      (when-let [{:keys [reference-state reference-now-ms selected-profile-id]} (reference-evidence runtime epoch)]
        (assoc (if selected-profile-id
                 (select-keys (get-in runtime [:section-reference :profiles selected-profile-id]) [:profile :waveform])
                 {:profile (:profile (or (:section-pattern-state committed) (:section-patterns runtime)))
                  :waveform (get-in runtime [:section-reference :waveform])})
               :lock (timeline-lock captured reference-state reference-now-ms))))))

(defn timeline
  "Read the musical timeline Studio draws around now. By default it follows
  the runtime's committed zoom. Pass {:bars n} or {:phrases n} for an explicit
  window on either side of now. Phrases follow the live meter. The three-
  argument form projects a given committed state. See docs/timeline.md."
  ([runtime] (timeline runtime timeline/follow-options))
  ([runtime options] (timeline runtime @(:state runtime) options))
  ([runtime {:keys [model output] :as committed} options]
   (let [follow? (= timeline/follow-options options)
         request (if follow? (timeline/selected-window model) options)
         view (timeline/view {:model model :output output
                              :waveform (audio/history-waveform (connections/audio (:connections runtime)))
                              :reference (timeline-reference runtime committed)
                              ;; The same cached track-feel projection as the snapshot.
                              :feel (get-in (personality-views runtime model) [:projection :active])}
                             request)]
     (cond-> view follow? (assoc :request request)))))

(defn post-events!
  "Validate and enqueue a batch of beat-clock events atomically. Returns the
  receipt promise from submit!, whose :event-ids lists the scheduled events."
  ([runtime events] (post-events! runtime events {}))
  ([runtime events envelope]
   (submit! runtime (merge {:source {:adapter :repl :session-id "repl"}} envelope
                           {:op :schedule/post :events (vec events)}))))

(defn cancel-events!
  "Cancel scheduled events and running ramps by :event-ids, :posted-by (a
  source submap), :label, :intent (one tag), :group or :destination. A
  cancelled ramp holds its current value."
  [runtime selection]
  (submit! runtime (merge {:source {:adapter :repl :session-id "repl"}} selection {:op :schedule/cancel})))

(defn register-event-subscriber!
  "Register show data from the REPL. A raw :middleware function is bound to its
  callback identity in this runtime. Use a Var or source for portable code."
  [runtime {:keys [id middleware] :as registration}]
  (let [inline-id (when (fn? middleware) (str (random-uuid)))
        registration (if middleware
                       (let [_ (when-not (or (fn? middleware) (var? middleware))
                                 (throw (ex-info "Expected middleware function or Var" {:id id})))
                             implementation (if (var? middleware)
                                              {:type :var :symbol (str (symbol middleware))}
                                              {:type :inline :callback-id inline-id})
                             definition (-> registration (dissoc :middleware)
                                            (update :actions (fnil conj []) {:op :callback :implementation implementation}))]
                         (subscribers/validate-definition definition)
                         definition)
                       registration)]
    (submit! runtime :event-subscriber (cond-> {:op :save :subscriber registration}
                                         inline-id (assoc ::inline-registration [[id inline-id] middleware])))))

(defmacro reg-event-subscriber!
  "Register a literal middleware fn as restorable REPL source. Supply lexical
  values through :bindings, e.g. {\"gain\" gain}. Other maps use the ordinary
  register-event-subscriber! API."
  [runtime registration]
  (let [middleware (when (map? registration) (:middleware registration))]
    (if (and (seq? middleware) (#{'fn 'fn* 'clojure.core/fn} (first middleware)))
      `(register-event-subscriber!
        ~runtime
        (update ~(dissoc registration :middleware :bindings) :actions (fnil conj [])
                {:op :callback
                 :implementation (assoc ~(reactive-registry/source-description *ns* middleware)
                                        :bindings ~(:bindings registration {}))}))
      `(register-event-subscriber! ~runtime ~registration))))

(defn stop! [runtime]
  (let [candidates (volatile! [])
        stop? (locking (:lock runtime)
                (when (compare-and-set! (:running runtime) true false)
                  (reset! (:device-reconnects runtime) {})
                  (doseq [queue [(:queue runtime) (:cue-release-queue runtime)]]
                    (loop []
                      (when-let [message (.poll ^LinkedBlockingQueue queue)]
                        (when-let [candidate (get-in message [:payload :candidate])]
                          (vswap! candidates conj candidate))
                        (deliver (:reply message) {:status :rejected :message "Show stopped"})
                        (recur))))
                  (doseq [message @(:held-messages runtime)]
                    (when-let [candidate (get-in message [:payload :candidate])]
                      (vswap! candidates conj candidate))
                    (deliver (:reply message) {:status :rejected :message "Show stopped"}))
                  (reset! (:held-messages runtime) [])
                  (doseq [reply (first (reset-vals! (get-in runtime [:signal-writes :pending]) #{}))]
                    (deliver reply {:status :rejected :message "Show stopped"}))
                  (doseq [message (vals @(:push-gesture-ends runtime))]
                    (deliver (:reply message) {:status :rejected :message "Show stopped"}))
                  (vreset! (:push-gesture-ends runtime) {})
                  true))]
    ;; No cleanup waits while holding the owner lock: a closing device or agent
    ;; may synchronously dispatch, and must receive its stopped receipt promptly.
    (when stop?
      (doseq [cleanup (concat [#(release-pure-bindings! runtime #{})]
                             (map :close! (vals (first (swap-vals! (:observers runtime) (constantly {})))))
                             (map #(fn [] (connections/abort-prepared! %)) @candidates)
                             [#(some-> (:recovery runtime) deref recovery/close!)
                              #(some-> (:preference-ledger runtime) agent-log-writer/close!)
                              #(waveforms/forget-frames! (:state runtime))
                              #(when (realized? (:parameter-frames runtime)) (parameter-frames/stop! @(:parameter-frames runtime)))
                              ;; The last committed folds finish here, as inline folding
                              ;; finished them in their own cycle; the worker is then
                              ;; let go without interrupting a fold, and fold failures
                              ;; reach status.
                              #(when-let [{:keys [executor]} (:observer-worker runtime)]
                                 (try (settle-observers! runtime)
                                      (finally
                                        (publish-observer-errors! runtime)
                                        (when (realized? executor) (.shutdown ^java.util.concurrent.ExecutorService @executor)))))
                              #(when-let [watches (some-> (:live-runs runtime) deref :take-watches)]
                                 (reset! watches {}))
                              #(when-let [writer (some-> (:live-runs runtime) deref :device-writer)]
                                 (when (realized? writer) (.shutdownNow ^java.util.concurrent.ExecutorService @writer)))
                              #(event-callbacks/close! (:event-callbacks runtime))
                              #(rdm/close! (:rdm runtime))
                              #(output-scheduler/close! (:publisher runtime))
                              #(send-output! runtime (render/idle-universes (:compiled @(:patch runtime))) 0 nil)
                              #(mpv-session/close! (:section-player runtime))
                              #(effect-faults/close! (:effect-logs runtime))
                              #(let [executor (get-in runtime [:signal-writes :executor])]
                                 (when (realized? executor) (.shutdownNow ^ExecutorService @executor)))
                              #(compute/close! (:compute runtime))
                              #(programs/retire! @(:compiler-context runtime))
                              #(some-> (:rig-preparation runtime) deref :context programs/retire!)
                              #(some-> (:rig-adoption runtime) deref :context programs/retire!)
                              #(some-> (:launch-prep runtime) launch-prep/close!)
                              #(when-let [worker (get-in runtime [:compile-worker :owned])]
                                 (when (realized? worker) ((:close! @worker))))
                              #(when (realized? (:audition-worker runtime))
                                 (.shutdownNow ^java.util.concurrent.ExecutorService @(:audition-worker runtime)))
                              #(duplex/stop! (:audio-returns runtime))
                              #(video-hub/stop! (:video runtime))
                              #(shader-producer/stop! (:shader-video runtime))
                              #(development/close! (:development runtime))
                              #(connections/close! (:connections runtime))
                              (fn [] (locking (:devices runtime)
                                       (doseq [device (vals @(:devices runtime))]
                                         (try (close-device! device false) (catch Exception _)))
                                       (reset! (:devices runtime) {})))
                              ;; Opens run outside the device monitor (#1318). Each closes its
                              ;; own session once it sees the show stopped; wait for them as
                              ;; for retirements, and count any still open as :abandoned-opens.
                              (fn [] (when-let [opening (:device-opening runtime)]
                                       (let [deadline (+ (System/nanoTime) (* 1000000 device-retirement-stop-ms))]
                                         (while (and (seq @opening) (< (System/nanoTime) deadline))
                                           (Thread/sleep 5))
                                         (when-let [left (seq @opening)]
                                           (some-> (:device-retirement-state runtime)
                                                   (swap! assoc :abandoned-opens (count left)))))))
                              ;; Queued retirements still run, for up to one second. A close that
                              ;; is still blocked after that keeps its device claimed until its
                              ;; write returns; it is reported as :abandoned. A late tick's
                              ;; retirement still closes on a lane thread and counts as :late.
                              (fn [] (when-let [lanes (:device-retirement-lanes runtime)]
                                 (swap! lanes assoc :stopped? true)
                                 (let [^Object idle (:device-retirement-idle runtime)
                                       deadline (+ (System/nanoTime) (* 1000000 device-retirement-stop-ms))]
                                   ;; Lanes notify under this monitor, so no wakeup is lost.
                                   (locking idle
                                     (loop []
                                       (let [remaining (quot (- deadline (System/nanoTime)) 1000000)]
                                         (when (and (seq (:lanes @lanes)) (pos? remaining))
                                           (.wait idle remaining)
                                           (recur))))))
                                 (when (seq (:lanes @lanes))
                                   (let [{:keys [pending closing]}
                                         (swap! (:device-retirement-state runtime) #(assoc % :abandoned (:pending %)))]
                                     (swap! (:state runtime) assoc-in [:status :cleanup-error]
                                            {:message "Retired device sessions were still closing when the show stopped"
                                             :details {:pending pending :closing closing}})))))

                              #(when-let [close! (get-in runtime [:midi-provider :close!])] (close!))
                              #(.close ^java.io.Closeable (:executor runtime))
                              #(some-> ^java.io.Closeable (:spatial-sampling runtime) .close)
                              (fn [] (when-let [close! (get-in runtime [:sink :close!])] (close!)))])]
        (try (cleanup) (catch Exception error
                         (swap! (:state runtime) assoc-in [:status :cleanup-error] (error-data error)))))))
  nil)

(defn heartbeat! [runtime session]
  (when (and (string? session) (<= 1 (count session) 128))
    (swap! (:leases runtime)
           (fn [leases]
             (let [now (now-ms runtime)]
               (assoc (into {} (filter (fn [[_ seen]] (< (- now seen) 60000))) leases) session now))))))

(defn- show-identity [model]
  (select-keys model [:epoch :show-id]))

(defn- require-show-identity! [expected model]
  (when-not (= expected (show-identity model))
    (throw (ex-info "Agent run belongs to a previous show session" {:code :stale-show-session}))))

(defn- agent-inspection [runtime state inspect]
  (let [identity (show-identity (:model state))
        result (inspect)]
    ;; Projection reads live diagnostics as well as the committed frame.
    ;; Wait for an active restore to publish before comparing identities.
    (locking (:lock runtime)
      (require-show-identity! identity (:model @(:state runtime))))
    result))

(defn- agent-snapshot
  "The Studio projection without the pictures a text agent cannot use, nor the
  session ids of the agents that set up auto, the autopilot or a subscriber
  (#1517): Studio names them for the operator, but one agent never reads
  another's conversation id (agent_observation aliases them the same way)."
  [runtime state]
  (-> (project-snapshot runtime state)
      (update :personalities personalities/without-icons)
      ;; Studio's list names every session's decisions; an agent has its receipts.
      (dissoc :agent-decisions)
      (as-> s (reduce (fn [s [k mark]] (cond-> s (map? (get s k)) (update k dissoc mark))) s
                      [[:auto :configured-by] [:autopilot :configured-by] [:event-subscribers :agent-owners]]))))

(defn- agent-actor? [actor]
  (and (string? actor) (not (str/blank? actor)) (<= (count actor) 128)))

(declare sync-action! audio-action!)

(defn- readable
  "A device list for an agent: the list, or why the host could not read it.
  A missing native MIDI or audio library fails as a LinkageError."
  [read]
  (try (read)
       (catch Exception error {:error (or (ex-message error) (str (class error)))})
       (catch LinkageError error {:error (or (ex-message error) (str (class error)))})))

(defn- portable-result
  "Connection state as data an agent run can carry: Chat refuses a tool result
  with a map key that is not text (integrations.agent/portable?), and the sync
  status keys Live mappings by MIDI note and controller number."
  [value]
  (cond
    (map? value) (into {} (map (fn [[k v]] [(if (or (string? k) (keyword? k)) k (str k)) (portable-result v)])) value)
    (or (sequential? value) (set? value)) (mapv portable-result value)
    (or (nil? value) (string? value) (keyword? value) (boolean? value)) value
    (number? value) (when (Double/isFinite (double value)) value)
    :else (str value)))

(defn- inspect-connections
  "Connection state for the inspect_connections tool: what Studio's
  Connections view reads from /api/sync, /api/sync/ports, /api/audio and
  /api/audio/inputs, and the output presentation setting."
  [runtime model]
  (portable-result
   {:sync (sync-action! runtime :status nil)
    :midi-ports (readable #(sync-action! runtime :ports nil))
    :audio (audio-action! runtime :status nil)
    :audio-inputs (readable #(audio-action! runtime :inputs nil))
    :output {:presentation (get-in model [:settings :output :presentation])}
    :preview-only (get-in runtime [:preview-only :message])}))

(def ^:private connection-tool-operations
  "The target and op pairs configure_connections accepts."
  #{["sync" "configure"] ["sync" "connect"] ["sync" "disconnect"] ["sync" "source"]
    ["audio" "start"] ["audio" "stop"] ["output" "configure"]})

(def ^:private operator-sync-settings
  "Synchronization settings an agent's configure leaves as saved. The Live
  cue and parameter tables, the learned parameters and MIDI control mode decide
  which pad or controller reaches which cue and parameter, and those later
  writes run as the adapter, not the agent, so no agent limit would apply to
  them (#901). Mode and pairing say which side owns Live and which clip a
  recording lands in: an operator's call."
  {:live #{:mappings :parameters :observed-parameters :mode :pairing}
   :midi #{:control?}})

(defn- agent-sync-config
  "The saved sync configuration with an agent's sections laid over it, and
  the operator-owned settings the agent sent, as [config ignored]. A section
  the agent leaves out keeps what is saved, and so does a field it leaves out
  of a section it sends. An unknown section or field is the validator's to
  refuse."
  [saved patch]
  (reduce-kv
   (fn [[config ignored] section values]
     (if (and (map? values) (map? (get saved section)))
       (let [kept (operator-sync-settings section #{})]
         [(update config section merge (apply dissoc values kept))
          (into ignored (keep #(when (contains? values %) (str (name section) "." (name %)))) (sort kept))])
       [(assoc config section values) ignored]))
   [saved []] patch))

(def ^:private presentation-modes #{"direct" "hold-fade" "buffered-interpolation"})

(defn- agent-presentation
  "The saved presentation with an agent's mode, fade and latency laid over it,
  held to what Studio's form accepts: a named mode, a fade of 1 ms to 10 s and
  at most two frame periods of latency. The frame period is not an agent's to
  set: a hold-fade with a period shorter than the render fades to black on
  ordinary jitter. Answers {:values ...} or {:message ...}."
  [saved patch]
  (let [mode (:mode patch) number (fn [k] (let [v (get patch k)] (or (nil? v) (and (number? v) (Double/isFinite (double v))))))
        merged (merge {:mode :direct :fade-ms 100 :latency-ms 25} saved
                      (cond-> (select-keys patch [:fade-ms :latency-ms]) (some? mode) (assoc :mode (keyword mode))))]
    (cond
      (not (every? #{:mode :fade-ms :latency-ms} (keys patch))) {:message "presentation takes mode, fade-ms and latency-ms"}
      (not (or (nil? mode) (presentation-modes mode))) {:message "presentation mode is direct, hold-fade or buffered-interpolation"}
      (not (and (number :fade-ms) (number :latency-ms))) {:message "fade-ms and latency-ms are numbers"}
      (not (<= 1 (:fade-ms merged) 10000)) {:message "fade-ms is 1 to 10000"}
      (not (<= 0 (:latency-ms merged) (* 2 (:period-ms merged 25)))) {:message "latency-ms is at most two frame periods"}
      :else {:values merged})))

(defn- configure-connections!
  "The configure_connections tool: the sync and audio operations Studio's
  Connections view posts, under the agent's show epoch, and the output
  presentation setting through the owner. Opening a device stays an explicit
  call (connect, start), and a preview-only show refuses it as it does for
  Studio. Other settings scopes are not reachable from here: lighting
  capacity, fog and the pause look move light or hardware. A setting the
  services refuse comes back as a rejection naming their reason."
  [runtime {:keys [target op config source-id]} envelope]
  (let [session (select-keys envelope [:expected-epoch])
        command (when-let [id (:command-id envelope)] {:command-id id})
        accepted (fn [result] (merge {:status :accepted :result (portable-result result)} command))
        refused (fn refused
                  ([message] (refused message nil))
                  ([message reason]
                   (merge {:status :rejected :code :invalid-connection-request :message message}
                          (when reason {:reason reason}) command)))
        ;; A stop answers {:stopped? false} when the worker outlived the bounded wait.
        stopped (fn [stop status] (accepted (cond-> status (and (map? stop) (false? (:stopped? stop))) (assoc :stopped? false))))]
    (cond
      (not (connection-tool-operations [target op]))
      (refused (str "No " op " operation for " target))

      (and (#{["sync" "configure"] ["audio" "start"] ["output" "configure"]} [target op]) (not (map? config)))
      (refused (str target " " op " needs a config"))

      :else
      (try
        (case [target op]
          ;; One step under the session lock, so a save Studio makes meanwhile
          ;; is not laid over with what this call read before it.
          ["sync" "configure"] (locking (:lock runtime)
                                 (let [saved (:config (sync-action! runtime :status nil))
                                       [config ignored] (agent-sync-config saved config)
                                       result (sync-action! runtime :configure (assoc session :config config))]
                                   (cond-> (accepted result) (seq ignored) (assoc :ignored ignored))))
          ["sync" "connect"] (accepted (sync-action! runtime :start session))
          ["sync" "disconnect"] (stopped (sync-action! runtime :stop session) (sync-action! runtime :status nil))
          ["sync" "source"] (if (and (string? source-id) (not (str/blank? source-id)))
                              (accepted (sync-action! runtime :source (assoc session :source-id source-id)))
                              (refused "sync source needs a source-id"))
          ;; Studio has no recording picker, and neither does an agent: a :file
          ;; replay names a path on this machine (#675).
          ["audio" "start"] (if (some #(contains? config %) [:file "file" :file-paced? "file-paced?"])
                              (refused "Replay a recording from the REPL (tolglow.stems/replay-file!), not from an agent tool")
                              (accepted (audio-action! runtime :start (merge (dissoc config :runtime-id :expected-epoch) session))))
          ["audio" "stop"] (stopped (audio-action! runtime :stop session) (audio-action! runtime :status nil))
          ["output" "configure"] (let [{:keys [values message]}
                                       (if (and (= #{:presentation} (set (keys config))) (map? (:presentation config)))
                                         (agent-presentation (get-in @(:state runtime) [:model :settings :output :presentation])
                                                             (:presentation config))
                                         {:message "output configure takes {presentation {mode, fade-ms, latency-ms}} only"})]
                                   (if message
                                     (refused message)
                                     (merge (deref (submit! runtime :settings
                                                            (merge {:scope :output :values {:presentation values}}
                                                                   (select-keys envelope [:expected-epoch :source])))
                                                   5000 {:status :pending :message "Command remains queued"})
                                            command))))
        (catch clojure.lang.ExceptionInfo error
          ;; The sync manager and the capture validator refuse with their own
          ;; code; anything else (a stale show, a preview-only show) is the
          ;; boundary's to report as it does for every tool.
          (if-let [reason (some (ex-data error) [:sync/error :audio/error])]
            (refused (ex-message error) reason)
            (throw error)))))))

(defn- decide-tool-id
  "The ID of a decide tool call's decision when it names none: its run-scoped
  command ID, as a decision ID may be written."
  [metadata]
  (some-> (or (:command-id metadata) (:tool-call-id metadata)) str
          (str/replace #"[^A-Za-z0-9_.:-]" "_")
          (as-> id (if (> (count id) 64)
                     (str (subs id 0 47) "-" (format "%016x" (hash id)))
                     id))))

(defn- record-unresolved-decision!
  "List a decision whose IDs did not resolve, as agent-decision/record! lists
  every other outcome (agent-decision requires this namespace)."
  [runtime session act decision-id refusal]
  (let [{:keys [decision]} ((requiring-resolve 'tolglow.agent-decision/lower-act) act decision-id)
        decision (cond-> decision (nil? (:id decision)) (assoc :id decision-id))]
    (when (and session (:id decision))
      ((requiring-resolve 'tolglow.agent-decision/record!) runtime session decision refusal))))

(defn- dispatch-resolved-tool!
  "Agent and REPL tool boundary; all mutation uses the same owner queue as UI."
  [runtime {:keys [model] :as state} tool arguments metadata]
  (let [;; The envelope below names the agent; a tool argument cannot.
        ;; dispatch-tool! normalized and resolved the arguments already.
        arguments (apply dissoc (if (= "set_lighting_scene" tool)
                                  (venue-tools/scene-request model arguments)
                                  arguments)
                         [:source :command-id :epoch :show-id :expected-epoch :expected-revision :observation])
        ;; An agent owns what its conversation posted, across runs (turns), so it
        ;; can cancel or stop a change it scheduled in an earlier turn (#767).
        ;; :expected-revision carries a proposer reply's basis revision (#863):
        ;; the owner refuses the command as :stale-revision once the show moved on.
        envelope (merge (select-keys metadata [:epoch :show-id :expected-epoch :expected-revision])
                        {:command-id (:command-id metadata)
                         :source (cond-> (if-let [conversation (:conversation-id metadata)]
                                           {:adapter :agent :session-id conversation :run-id (:run-id metadata)}
                                           {:adapter :agent :session-id (:run-id metadata)})
                                   ;; The session stays the poster; :actor attributes the subagent or
                                   ;; profile whose proposal it posted (#854).
                                   (agent-actor? (:actor metadata)) (assoc :actor (:actor metadata)))})
        [type payload]
        (case tool
          "configure_energy_scene" [:event-subscriber (merge (select-keys envelope [:expected-epoch :source])
                                                            (venue-tools/energy-binding model arguments))]
          "inspect_show" [:inspect nil]
          "inspect_lighting" [:inspect-lighting arguments]
          "preview_look" [:preview-look arguments]
          "publish_effect" [:definition (merge envelope {:kind :effects :definition (:definition arguments)})]
          "put_cue" [:agent-cue (merge envelope {:cue (:cue arguments)})]
          "launch_cue" [:command (merge envelope arguments {:op :cue/launch})]
          "stop_instance" [:command (merge envelope arguments {:op :instance/end})]
          "set_parameter" [:command (merge envelope arguments {:op :param/set})]
          "knob_candidate" [:command (merge (dissoc arguments :op)
                                            {:op (keyword "knob-candidate" (name (:op arguments)))}
                                            ;; Last, so tool fields cannot replace its source or command ID.
                                            envelope)]
          ;; The envelope is merged last, so tool fields cannot replace its source or command ID.
          "knob" [:command (merge (knob-candidates/knob-tool-command model arguments (:source envelope)) envelope)]
          "schedule_events" [:command (merge envelope {:op :schedule/post :events (vec (:events arguments))}
                                             (select-keys arguments [:suggestion]))]
          "cancel_scheduled" [:command (merge envelope (select-keys arguments [:event-ids :label :group :intent :destination])
                                              (when (:mine? arguments) {:posted-by (select-keys (:source envelope) [:adapter :session-id])})
                                              {:op :schedule/cancel})]
          "decide" [:decide arguments]
          "inspect_schedule" [:inspect-schedule nil]
          "inspect_connections" [:inspect-connections nil]
          "configure_connections" [:configure-connections arguments]
          ;; The registry resolves the command; the envelope goes last, so an
          ;; argument cannot replace its source or command ID (#1326).
          "run_action" (let [command (actions/surface-command (:id arguments) (:args arguments) :agent)]
                         (if-let [error (:error command)]
                           [:refusal (merge {:status :rejected :code :action-refused :message error}
                                            (select-keys envelope [:command-id]))]
                           [:command (merge command envelope)]))
          "set_lighting_scene" [:lighting-scene (merge envelope arguments)]
          "configure_energy_autopilot" [:settings (merge (venue-tools/autopilot-request model arguments)
                                                         (select-keys envelope [:expected-epoch :source]))]
          "set_lighting_budget" [:settings (merge (venue-tools/budget-request model arguments) (select-keys envelope [:expected-epoch :source]))]
          ;; An :at waits for its line on the scheduler, posted by this agent run (#767).
          "configure_auto" [:auto (merge (:configuration arguments) (select-keys arguments [:at :suggestion])
                                         (select-keys envelope [:expected-epoch :command-id :source]))]
          (throw (ex-info "Unknown studio tool" {:tool tool})))]
    (case type
      :refusal payload
      :inspect (agent-inspection runtime state #(agent-snapshot runtime state))
      :inspect-schedule (agent-inspection runtime state #(subscribers/compact-view model))
      :inspect-connections (agent-inspection runtime state #(inspect-connections runtime model))
      :configure-connections (configure-connections! runtime payload envelope)
      ;; agent-decision requires this namespace, so it is resolved at call time.
      ;; A decision without an id is named by its tool call, so a redelivered
      ;; call returns its first receipt.
      ;; The default ID comes from the run-scoped command ID, since providers
      ;; reuse tool-call IDs across turns. A basis holds from resolution on.
      :decide ((requiring-resolve 'tolglow.agent-decision/decide-act!)
               runtime payload
               (cond-> {:session (get-in envelope [:source :session-id])
                        :scopes @(requiring-resolve 'tolglow.agent-decision/chat-scopes)
                        :expected-epoch (:expected-epoch envelope)
                        :timeout-ms 5000
                        :decision-id (decide-tool-id metadata)}
                 (get-in payload [:basis :obs]) (assoc :expected-revision (:revision model))))
      :inspect-lighting (agent-inspection runtime state
                          (fn [] (venue-tools/inspect state payload #(measure-sources runtime state %))))
      :preview-look (let [{:keys [cue-id params offsets] :or {offsets []}} payload]
                      (agent-inspection runtime state
                        #(hypothetical-look-from runtime state [{:id cue-id :params params}] {:offsets offsets})))
      (deref (submit! runtime type payload) 5000 {:status :pending :message "Command remains queued"}))))

(defn- unresolved-refusal
  "An owner-style refusal for an invalid observation basis or reference. An
  event in a batch keeps the schedule's :details {:index}, and every error
  keeps its path."
  [errors]
  (let [{:keys [path reason message]} (first errors)
        [root index] path
        event? (and (= :events root) (integer? index))]
    {:status :rejected :code (if (= :stale-basis reason) :stale-basis :unresolved-id)
     :message (str (when event? (str "Event " index ": ")) message)
     :details (cond-> {:errors errors} event? (assoc :index index))
     :errors errors}))

(defn dispatch-tool!
  "Agent and REPL tool boundary; all mutation uses the same owner queue as UI.
  IDs an agent observation sent as `~` digests (#923) are first resolved to
  the real cue, effect, instance, fixture, group, event and parameter IDs of
  the committed show, and so are plain textual IDs (\"wash\" names the cue
  :wash, including in an event's select.ids). A tool call naming an unknown
  or ambiguous one is refused whole, with the path of each, before anything
  is submitted. Trusted host metadata can name :observation {:session :basis}
  to require a retained basis and report a removed observed ID as stale."
  [runtime tool arguments metadata]
  (let [{:keys [model] :as state} @(:state runtime)
        _ (when (or (and (contains? metadata :show-id) (not= (:show-id metadata) (:show-id model)))
                    (and (:expected-epoch metadata) (not= (:expected-epoch metadata) (:epoch model))))
            (throw (ex-info "Agent run belongs to a previous show session" {:code :stale-show-session})))
        ;; Resolve after the textual normalization, so a resolved string ID is
        ;; not turned into a keyword of the same name afterwards. Venue tools
        ;; translate their own arguments. A preview resolves the cue as sent.
        ;; configure_connections matches its target and op as text, lays the
        ;; config over the saved one and leaves text choices to the sync,
        ;; capture and presentation validators.
        arguments (if (#{"set_lighting_scene" "preview_look" "configure_connections"} tool) arguments (data/normalize-json arguments))
        problems (when (= "preview_look" tool)
                   (agent/validate-arguments (:parameters agent/look-preview-tool)
                                             (cond-> arguments (keyword? (:cue-id arguments))
                                               (update :cue-id #(subs (str %) 1)))))]
    (if (seq problems)
      {:status :rejected :code :invalid-look-preview :message (:message (first problems)) :errors problems}
      (let [observation (:observation metadata)
            {:keys [value errors]} (cond
                                     ;; A decision names its own basis (basis.obs), observed by this
                                     ;; conversation; a basis the host requires stands in when it names none.
                                     (= "decide" tool)
                                     (agent-observation/resolve-decision
                                      model (cond-> arguments
                                              (and (:basis observation) (not (get-in arguments [:basis :obs])))
                                              (assoc-in [:basis :obs] (:basis observation)))
                                      {:store (:agent-observations runtime)
                                       :session (or (:session observation) (:conversation-id metadata) (:run-id metadata))})
                                     observation
                                     (agent-observation/resolve-tool model tool arguments
                                                                     (assoc (select-keys observation [:session :basis])
                                                                            :store (:agent-observations runtime)))
                                     :else (agent-observation/resolve-tool model tool arguments))]
        (if (seq errors)
          (let [refusal (unresolved-refusal errors)]
            (when (= "decide" tool)
              (record-unresolved-decision! runtime (or (:conversation-id metadata) (:run-id metadata))
                                           arguments (decide-tool-id metadata) refusal))
            refusal)
          ;; The owner must use the epoch that supplied the references even if the
          ;; caller did not pass a chat admission epoch (for example, in the REPL).
          (dispatch-resolved-tool! runtime state tool value
                                   (assoc metadata :expected-epoch (get metadata :expected-epoch (:epoch model)))))))))

(defn resolve-observed-ids
  "Resolve the show IDs in one tool call's arguments as dispatch-tool! does
  (#923), without dispatching: `~` digests from an agent observation and
  textual IDs, at the tool's declared reference paths, against the latest
  committed show. With :session and :basis (a token that session observed),
  an ID the basis showed and the show no longer has is :stale-id. An invalid
  or expired basis is refused at [:basis]. #853's
  decision lowering calls
  agent-observation/resolve-decision.

    (show/resolve-observed-ids runtime \"launch_cue\" {:cue-id \"~5e7cb0d6de07\"})
    ;; => {:value {:cue-id <the real cue ID>} :errors []}"
  ([runtime tool arguments] (resolve-observed-ids runtime tool arguments {}))
  ([runtime tool arguments options]
   (agent-observation/resolve-tool (:model @(:state runtime)) tool
                                   (if (= "set_lighting_scene" tool) arguments (data/normalize-json arguments))
                                   (assoc (select-keys options [:session :basis])
                                          :store (:agent-observations runtime)))))

(def ^:private agent-decision-limit 24)

(defn record-agent-decision!
  "Keep one agent decision's outcome for Studio's decision list (#853): the
  latest agent-decision-limit, oldest first, in the runtime (not the show,
  not saved). entry is {:command-id :decision-id :session :epoch :note
  :parts :status :code :message :event-ids :authored :configured :at-beat};
  a later entry with the same command ID replaces the earlier one. The
  projection lists only the current epoch's."
  [runtime entry]
  (when-let [store (:agent-decisions runtime)]
    (swap! store (fn [entries]
                   (let [kept (into [] (remove #(= (:command-id entry) (:command-id %))) entries)]
                     (vec (take-last agent-decision-limit (conj kept entry))))))))

(def ^:private max-audition-chars (* 256 1024))

(defn decision-audition
  "Hear the cues a decision's audition parts name (#853), after the decision
  applied: each {:part :cue-id} (or {:part :effect-id}, heard through a
  registered cue that launches it) is measured with hypothetical-look at four
  positions across its first bar (beat 0 and each quarter bar), all from one
  committed state, so a moving look shows its motion. A cue the decision
  already launched is in the baseline. Gives {:part :cue-id :baseline
  :samples [{:beats :status :changes}]}, or {:part :status \"unavailable\"
  :reason}. Runs on the calling thread; never touches the live show."
  [runtime parts]
  (let [state @(:state runtime)
        model (:model state)
        text #(if (keyword? %) (subs (str %) 1) (str %))
        cues (get-in model [:registry :cues])
        bpb (double (:beats-per-bar (musical-time/normalize-meter (get-in model [:transport :meter])) 4))
        hear (fn [{:keys [part cue-id effect-id]}]
               (try
                 (let [cue (if cue-id
                             (some (fn [k] (when (= (text cue-id) (text k)) k)) (keys cues))
                             (some (fn [[k c]] (when (= (text effect-id) (text (:effect-id c))) k)) (sort-by (comp text key) cues)))]
                   (if-not cue
                     {:part part :status "unavailable" :reason (if cue-id "no-cue" "no-cue-launches-this-effect")}
                     (let [looks (mapv (fn [k] (let [beats (* k (/ bpb 4.0))]
                                                 [beats (hypothetical-look-from runtime state [{:id cue}]
                                                                                {:offsets (if (zero? k) [] [{:beats beats}])})]))
                                       (range 4))
                           ok (filter #(= "ok" (get (second %) "status")) looks)]
                       (cond-> {:part part :cue-id cue
                                :samples (mapv (fn [[beats look]]
                                                 (cond-> {:beats beats :status (get look "status")}
                                                   (= "ok" (get look "status")) (assoc :changes (get look "changes"))
                                                   (get look "reason") (assoc :reason (get look "reason"))))
                                               looks)}
                         (seq ok) (assoc :baseline (get (second (first ok)) "baseline"))))))
                 (catch clojure.lang.ExceptionInfo error
                   ;; The decision has committed: a reading that fails is named, not thrown.
                   {:part part :status "unavailable" :reason (or (some-> (ex-data error) :code name) "audition-failed")})))
        heard (try (agent-inspection runtime state #(mapv hear parts))
                   ;; A restore published since: the readings belong to another show.
                   (catch clojure.lang.ExceptionInfo _
                     (mapv (fn [{:keys [part]}] {:part part :status "unavailable" :reason "show-changed"}) parts)))]
    (if (<= (count (pr-str heard)) max-audition-chars)
      heard
      (mapv (fn [{:keys [part]}] {:part part :status "unavailable" :reason "audition-too-large"}) parts))))

(defn decision-inspection
  "The read-only views a decision's :inspect parts ask for (#853), from the
  same projections as inspect_show, inspect_schedule and inspect_lighting:
  each part {:what :id :offset :limit} gives {:what :id :view}, or {:what :id
  :error} when the ID names nothing or the view cannot be read. :fixtures
  pages the rig (limit at most 64, default 16) and :lighting pages as
  inspect_lighting does. Views are read live, each time this is called.
  Changes nothing."
  [runtime parts]
  (let [state @(:state runtime)
        model (:model state)
        snapshot (delay (agent-inspection runtime state #(agent-snapshot runtime state)))
        same? (fn [id x] (or (= id x) (and (some? x) (= (if (keyword? id) (name id) (str id)) (if (keyword? x) (name x) (str x))))))
        by-id (fn [k id] (some #(when (same? id (:id %)) %) (get @snapshot k)))]
    (mapv (fn [{:keys [what id offset limit]}]
            (let [what (keyword what)
                  offset (or offset 0)
                  limit (or limit (if (= :lighting what) 24 16))
                  ;; A part that cannot be read answers with its error: the
                  ;; decision it rides on may already have committed.
                  [view failure]
                  (try
                    [(case what
                         :cue (by-id :cues id)
                         :effect (by-id :effects id)
                         :instance (some #(when (or (same? id (:instance-id %)) (same? id (:id %))) %) (:instances @snapshot))
                         :fixtures (let [fixtures (cond->> (get-in @snapshot [:rig :fixtures])
                                                    (some? id) (filter #(same? id (:id %))))]
                                     (when (or (nil? id) (seq fixtures))
                                       {:total (count fixtures) :offset offset
                                        :fixtures (vec (take (min 64 limit) (drop offset fixtures)))}))
                         :schedule (agent-inspection runtime state #(subscribers/compact-view model))
                         :lighting (agent-inspection runtime state
                                     (fn [] (venue-tools/inspect state (cond-> {:offset offset :limit (min 64 limit)}
                                                                         (some? id) (assoc :group-id id))
                                                                 #(measure-sources runtime state %)))))
                     nil]
                    (catch clojure.lang.ExceptionInfo error [nil (ex-message error)]))]
              (cond-> {:what what}
                (some? id) (assoc :id id)
                (some? view) (assoc :view view)
                (nil? view) (assoc :error (or failure (str "No " (name what) " " (pr-str id)))))))
          parts)))

(defn agent-decide!
  "Apply one agent decision from the REPL as the decide tool does (#853):
  act is a `tolglow-agent-act/1` decision (post, cancel, move, configure,
  author), its IDs resolved as tool calls resolve theirs, then lowered and
  applied all or nothing by tolglow.agent-decision. opts: :session
  (required, the agent session the decision speaks for), :scopes (default
  agent-decision/chat-scopes), :timeout-ms. A decision needs an :id; the same
  id again returns the first receipt.

    (show/agent-decide! runtime {:id \"d1\" :post [{:events [{:op \"cue/launch\" :cue-id \"wash\" :grid {:bars 1}}]}]}
                        {:session \"repl\"})"
  [runtime act {:keys [session] :as opts}]
  (let [model (:model @(:state runtime))
        {:keys [value errors]} (agent-observation/resolve-decision
                                model (data/normalize-json act)
                                {:store (:agent-observations runtime) :session session})]
    (if (seq errors)
      (let [refusal (unresolved-refusal errors)]
        (record-unresolved-decision! runtime session act nil refusal)
        refusal)
      ((requiring-resolve 'tolglow.agent-decision/decide-act!)
       runtime value (cond-> (merge {:scopes @(requiring-resolve 'tolglow.agent-decision/chat-scopes)}
                                    (select-keys opts [:session :scopes :timeout-ms]))
                       ;; A basis holds from resolution on, as for the decide tool.
                       (get-in value [:basis :obs]) (assoc :expected-revision (:revision model)))))))

(defn start-chat!
  "Start a chat on this show. The initial snapshot and tool calls are bound to
  the show session captured at admission. Supply :emit! and :done! callbacks.
  Returns the cancellable agent run handle, including its :result promise."
  [runtime payload {:keys [emit! done!]}]
  (let [[manager identity] (locking (:lock runtime)
                            [(agent-manager runtime) (show-identity (:model @(:state runtime)))])
        admission (assoc identity :expected-epoch (:epoch identity))]
    (agents/start-chat! manager payload
                        {:snapshot! (fn []
                                      (let [state @(:state runtime)]
                                        (require-show-identity! identity (:model state))
                                        (agent-inspection runtime state #(agent-snapshot runtime state))))
                         :dispatch! #(dispatch-tool! runtime %1 %2 (merge %3 admission))
                         :emit! emit! :done! done!})))

(defn- block-assignment-index [runtime {:keys [fixtures pixel-layouts] :as rig}]
  (let [owner (:patch runtime)
        cached @owner
        current? (identical? fixtures (:fixtures cached))
        existing (:block-assignment-index cached)]
    (if (and current? existing (identical? pixel-layouts (:layouts existing)))
      (:index existing)
      (let [index (delay (block-assignment/target-index rig (when current? (:compiled cached))))]
        (when current?
          (compare-and-set! owner cached
                            (assoc cached :block-assignment-index {:layouts pixel-layouts :index index})))
        index))))

(defn block-assignment-query
  "Inspect saved cue assignments against one installed destination snapshot.
  For example, (block-assignment-query runtime {:source saved-show :cue-id :steps
  :target-layouts {:wash-5 :tube-5}}). Supply saved-show as export text. Studio
  Rig & space uses the same query. The result is a routing preflight."
  [runtime request]
  (let [model (:model @(:state runtime))]
    (block-assignment/query (assoc model :runtime-id (:id runtime)) request
                            (block-assignment-index runtime (:rig model)))))

(defn cue-variation-preview
  "Read the running cue's two variation layouts and saved row from one commit.
  Apply a selection through submit! with :cue-variation/apply and the returned
  :basis, :instance-id, :seed, :layout, :row-page and the chosen :position."
  [runtime {:keys [runtime-id epoch] :as request}]
  (let [model (:model @(:state runtime))]
    (when (or (and runtime-id (not= runtime-id (:id runtime)))
              (and epoch (not= epoch (:epoch model))))
      (throw (ex-info "Show session changed" {:http/status 409})))
    (variations/project model request)))

(defn cue-recent-states
  "Every cue's auto-saved parameter states, running cues first (#1436)."
  [runtime]
  (variations/recent-states (:model @(:state runtime))))

(defn- push-parameter-projector []
  (let [cache (waveforms/create-cache)
        precision-cache (atom nil)]
    (fn
      ([snapshot view capture]
       (->> (waveforms/project-display cache snapshot view capture)
            (precision/push-view precision-cache (:model snapshot))))
      ([snapshot room-view]
       (some->> (waveforms/project-room-display snapshot room-view)
                (precision/push-view precision-cache (:model snapshot)))))))

(defn- leasing-response-samples
  "Retain exact response inputs on committed frames only while this display is
  open and, with demanded?, only while it shows parameter readings."
  ([runtime transport] (leasing-response-samples runtime (constantly true) transport))
  ([runtime demanded? transport]
   (assoc transport
          :open! (fn []
                   (let [release (lease-response-samples! runtime demanded?)]
                     (try (assoc ((:open! transport)) ::release-response-samples release)
                          (catch Throwable error (release) (throw error)))))
          :close! (fn [handle]
                    (try ((:close! transport) handle)
                         (finally (when-let [release (::release-response-samples handle)] (release))))))))

(defn push-browser-display
  "Build a Push display transport using Studio's shared reactive components.
  Capture and waveform projection run on the display worker, not the show clock.
  Supply the browser executable and optional injected sink in options.
  For Push 3 pad variations, set :presentation-receipts? true. Projection
  keeps the device view's metadata, so the presentation receipt and overlay
  frame identity reach the session in every display mode."
  [runtime options]
  (let [project-parameters (push-parameter-projector)
        pages (volatile! nil)
        scene-cache (push-scene/create-cache)
        ;; Only the parameter and audio pages need retained response inputs.
        ;; The Room strip reads committed values at the display cadence.
        reading? (atom true)]
    (leasing-response-samples runtime #(deref reading?)
     (display/browser-display
     (assoc options :project!
            (fn [requested]
              (let [snapshot (assoc @(:state runtime) :runtime-id (:id runtime))
                    model (:model snapshot)
                    config (get-in model [:settings :controllers :push-display])
                    view (push-knobs/project-display model requested)
                    mode (if (:pad-overlay view) :parameters
                             (or (:display-mode view) (:mode config) :parameters))
                    _ (reset! reading? (and (not (:pad-overlay view)) (contains? #{:parameters :audio} mode)))
                    view (cond-> (assoc view :display-mode mode)
                           (#{:parameters :audio} mode)
                           (assoc-in [:visualization-clock :sample-period-ms]
                                     (cue-pads/sample-period-ms (:cue-pad-previews runtime))))
                    visual (cond
                             (:pad-overlay view) (dissoc view :scene :parameters)
                             (#{:parameters :audio} mode)
                             (let [capture (when (= mode :audio)
                                             (audio/waveform (connections/audio (:connections runtime))))]
                               (project-parameters snapshot view capture))
                             (= :block-trace mode) (block-trace/project-display (:id runtime) model view)
                             (#{:simulator :rig} mode)
                             (let [scene (push-scene/project-display scene-cache snapshot (assoc view :runtime-id (:id runtime)))]
                               (cond-> scene
                                 (and (= :simulator mode) (:scene scene) (:room-parameter-overlay? config true))
                                 (merge (project-parameters snapshot view)
                                        {:room-parameter-overlay? true})))
                             :else view)
                    projected (cond-> (page-overview/project-display pages model visual)
                                (personalities/active model) (assoc :personality (:push (personality-views runtime model))))]
                ;; Parameter projection rebuilds the view map. The blank frame
                ;; must still acknowledge the generation that closed the pad grid.
                (vary-meta projected #(merge (meta requested) %)))))))))

(defn- push-native-display [runtime]
  (let [project-parameters (push-parameter-projector)]
    (leasing-response-samples runtime
      (display/native-display
        {:project! (fn [view]
                     (let [snapshot @(:state runtime)]
                       (project-parameters snapshot (push-knobs/project-display (:model snapshot) view) nil)))}))))

(defn set-push-3-display-defaults!
  "Make every later Push 3 connection on this host open its tethered screen
  through push-browser-display, unless it passes :display or :browser-display
  false. defaults is nil (off) or a map of push-3-auto-display settings
  (:browser-executable, :node-executable, :playwright-module, :url, :usb,
  :library). The :push-3-display startup module sets it (#1447)."
  [runtime defaults]
  (some-> (:push-3-display-defaults runtime) (reset! (when defaults (dissoc defaults :enabled)))))

(def ^:private auto-display-keys
  [:browser-executable :node-executable :playwright-module :url :usb :library :no-sandbox? :presentation-receipts?])

(defn- push-3-auto-display
  "The tethered Push 3 screen for a connection that asked for it with
  :browser-display (true or a settings map) or inherits the host default.
  Missing settings are found on this machine: the single Push 3 on USB, an
  installed Chromium-family browser and node. Returns nil, with a warning,
  when the screen can't be opened, so the controls still connect."
  [runtime options]
  (let [requested (:browser-display options)
        settings (merge @(:push-3-display-defaults runtime)
                        (when (map? requested) (select-keys requested auto-display-keys)))]
    (try
      (let [browser (or (:browser-executable settings) (display/default-browser-executable)
                        (throw (ex-info "No Chromium-family browser found: set :browser-executable or TOLGLOW_BROWSER"
                                        {:code :push-3-display-browser})))
            usb (or (:usb settings) (display/push-3-location (select-keys settings [:library])))]
        (push-browser-display runtime
                              (cond-> (assoc (select-keys settings auto-display-keys)
                                             :device :push-3 :usb usb :browser-executable browser
                                             :node-executable (or (:node-executable settings) (display/default-node-executable)))
                                (true? (:cue-variation-pads? options)) (assoc :presentation-receipts? true))))
      (catch Exception error
        (timbre/warn "Push 3 screen not opened:" (.getMessage error) (ex-data error))
        nil))))

(defn- push-3-auto-display? [runtime options]
  (and (not (contains? options :display))
       (not (false? (:browser-display options)))
       (or (some? (:browser-display options)) (some? (some-> (:push-3-display-defaults runtime) deref)))))

(def ^:private device-command-wait-ms 5000)

(defn- external-transport-fn
  "model -> true while an external clock owns play and stop: any selected
  source other than :manual, except Ableton Link with start/stop sync off
  (tempo-only Link leaves playback local). A surface's PLAY and STOP then
  stay quiet instead of fighting Live (#706 slice 2)."
  [runtime]
  (fn [model]
    (boolean
     (when-let [manager (try (connections/sync (:connections runtime)) (catch Exception _ nil))]
       (let [{:keys [selected-source follow-transport?]}
             (session/clock-at manager (get-in model [:transport :time-ms] (now-ms runtime)))]
         (and (some? selected-source) (not= :manual selected-source) (not (false? follow-transport?))))))))

(defn- surface-command!
  "Enqueue a host surface command without waiting: the owner may be ticked by
  the caller, and a device reads a missing surface as strip 0. A watcher off
  the owner thread logs a refusal and keeps it for the snapshot's
  :control-surfaces until that surface's next accepted host command."
  [runtime epoch surface-id command]
  (let [refusals (:surface-refusals runtime)
        ;; Watchers finish in any order; only the latest command for a surface
        ;; may record or clear its refusal.
        sequence (-> (swap! refusals update-in [::sequence surface-id] (fnil inc 0)) (get-in [::sequence surface-id]))
        latest? #(= sequence (get-in % [::sequence surface-id]))
        receipt (submit! runtime (merge {:source {:adapter :surface :session-id surface-id} :expected-epoch epoch}
                                        command))]
    (.start (doto (Thread. (fn []
                             (let [{:keys [status] :as ack} (deref receipt 30000 {:status :timeout})
                                   refusal (merge {:op (:op command)} (select-keys ack [:status :code :message]))]
                               (cond
                                 (= :accepted status)
                                 (swap! refusals #(cond-> % (latest? %) (dissoc surface-id)))
                                 @(:running runtime)
                                 (do (timbre/warn "Control surface command refused" surface-id (:op command)
                                                  (select-keys ack [:status :code :message]))
                                     (swap! refusals #(cond-> % (latest? %) (assoc surface-id refusal)))))))
                           "tolglow-surface-command")
              (.setDaemon true)))
    receipt))

(declare capture-action!)

(defn- midi-device-options [runtime kind options]
  (if-let [factory (get-in runtime [:midi-provider :transport])]
    (case kind
      :push-2 (assoc options :midi (or (:midi options) (:transport options) (factory options)))
      :push-3 (if (or (:midi options) (:transport options)) options (assoc options :transport (factory options)))
      (:push-3-midi :seaboard :x-touch :midi) (if (:transport options) options (assoc options :transport (factory options)))
      options)
    options))

(def ^:private studio-reconnect-kinds
  "Device kinds Studio may reopen (#928, operator decision 2026-12-07): MIDI
  controllers only. OSC and sensors stay at the REPL."
  #{:push-2 :push-3 :push-3-midi :x-touch :seaboard :midi})

(defn- plain-data?
  "Options Studio may replay: nested maps, vectors, sets and lists of
  keywords, strings, numbers, booleans and nil. Functions, records,
  transports, displays and other objects belong to the session they were
  made for."
  [x]
  (cond (or (nil? x) (keyword? x) (string? x) (number? x) (boolean? x)) true
        (record? x) false
        (map? x) (and (every? plain-data? (keys x)) (every? plain-data? (vals x)))
        (or (vector? x) (set? x) (list? x)) (every? plain-data? x)
        :else false))

(defn- record-reconnect-recipe!
  "Remember how session id connected, for reconnect-device!. Only plain data
  is kept; any other session is listed as reconnectable at the REPL only."
  [runtime id kind requested]
  (when-let [recipes (:device-recipes runtime)]
    ;; Options name cues and parameters of this show only.
    (swap! recipes assoc id (assoc (if (and (studio-reconnect-kinds kind) (plain-data? requested))
                                     {:kind kind :options requested}
                                     {:kind kind :repl-only? true})
                                   :show-id (get-in @(:state runtime) [:model :show-id])))))

(defn- device-reconnect-view
  "Retired sessions Studio can see (#928): each ID's kind and whether it can
  reconnect now (:reconnectable) or is :connecting, :closing, :restoring or
  :repl-only, plus the last reconnect's result. Options are never projected."
  [runtime]
  (when-let [recipes (some-> (:device-recipes runtime) deref)]
    (let [connected @(:devices runtime)
          restoring @(:device-reconnects runtime)
          closing (some-> (:device-retirement-state runtime) deref :closing)
          {:keys [connecting last-result]} @(:device-reconnect-state runtime)
          connecting (into (set connecting) (keys (some-> (:device-opening runtime) deref)))]
      (cond-> {:sessions (vec (for [[id {:keys [kind repl-only?]}] (sort-by key recipes)
                                    :when (not (contains? connected id))]
                                {:session-id id :kind kind
                                 :state (cond (contains? connecting id) :connecting
                                              (contains? restoring id) :restoring
                                              (contains? closing id) :closing
                                              repl-only? :repl-only
                                              :else :reconnectable)}))}
        last-result (assoc :last-result last-result)))))

(def controller-learn-ms
  "How long Studio's learn waits for a press."
  10000)

(defn- controller-learning? [runtime time-ms]
  (when-let [learn (:controller-learn runtime)]
    (let [{:keys [until]} @learn] (and until (< (or time-ms (now-ms runtime)) until)))))

(defn controller-learn!
  "Turn learn on ({:on? true}) or off (#1326). While it is on, for
  controller-learn-ms, the next press of a free button on any connected Push
  or free control of a generic MIDI session
  runs nothing; it is published at [:status :controller-learn :learned] as
  {:device-kind :control :session-id :at} for Studio to bind, and learn ends.
  With :pick? true (a Push's Learn button, #1447) the learned control also
  carries :pick? and the Studio claimant's :tab-id, so that tab opens the
  palette to pick its action."
  [runtime {:keys [on? pick?]}]
  (let [now (now-ms runtime)]
    (swap! (:controller-learn runtime)
           #(if (true? on?)
              (-> % (dissoc :learned) (assoc :until (+ now controller-learn-ms) :started now :pick? (true? pick?)))
              (dissoc % :until :pick?)))
    {:status :accepted :learning? (true? on?)}))

(defn- controller-learn-toggle!
  "A Push's Learn button (#1447): end a pick it armed, else arm one (over a
  learn a Studio row started, whose capture then just finds no press)."
  [runtime]
  (let [{:keys [pick?]} @(:controller-learn runtime)]
    (controller-learn! runtime {:on? (not (and pick? (controller-learning? runtime nil))) :pick? true})))

(defn- controller-learned! [runtime session-id {:keys [device-kind control time-ms]}]
  (let [learn (:controller-learn runtime)
        result (atom nil)]
    (swap! learn (fn [{:keys [until] :as current}]
                   (if (and until (< (or time-ms (now-ms runtime)) until))
                     (do (reset! result :accepted)
                         (-> current (dissoc :until :pick?)
                             (assoc :learned (cond-> {:device-kind device-kind :control control :session-id session-id
                                                      :at (or time-ms (now-ms runtime))}
                                               (:pick? current) (assoc :pick? true :tab-id (studio-claimant runtime))))))
                     (do (reset! result :rejected) current))))
    {:status @result}))

(defn- controller-learn-view [runtime now]
  (when-let [learn (some-> (:controller-learn runtime) deref not-empty)]
    (cond-> (select-keys learn [:learned])
      (and (:until learn) (< now (:until learn))) (assoc :learning? true :until (:until learn))
      (and (:until learn) (< now (:until learn)) (:pick? learn)) (assoc :pick? true))))

(defn- controller-session-view
  "{session-id kind} for each connected session that learns and runs stored
  action bindings: Push 2, Push 3 and generic MIDI (#1326)."
  [runtime]
  (not-empty (into (sorted-map)
                   (keep (fn [[id device]] (when-let [kind (::controller-kind device)] [id kind])))
                   @(:devices runtime))))

(defn- push-mode-view
  "{session-id mode} for each connected Push session: the mode of
  tolglow.studio.actions/modes its overlays put it in (#1326)."
  [runtime]
  (not-empty (into (sorted-map)
                   (keep (fn [[id device]]
                           (when-let [mode-of (::push-mode device)]
                             [id (mode-of (:local @(:state device)))])))
                   @(:devices runtime))))

(defn- push-button-view
  "{session-id {button-id \"#rrggbb\"}} for each connected Push 3: the
  colour each button LED shows now (#1439), for Studio's mirror."
  [runtime]
  (not-empty (into (sorted-map)
                   (keep (fn [[id device]]
                           (when-let [colors (::push-button-colors device)]
                             (when-let [shown (colors (:local @(:state device)))] [id shown]))))
                   @(:devices runtime))))

(defn- push-bindable-view
  "{session-id #{button-id}} for each connected Push 3: the buttons a
  stored binding takes, which Studio's mirror offers to bind (#1439)."
  [runtime]
  (not-empty (into (sorted-map)
                   (keep (fn [[id device]]
                           (when-let [bindable (::push-bindable device)]
                             (when-let [ids (bindable (:local @(:state device)))] [id ids]))))
                   @(:devices runtime))))

(def studio-claim-ms
  "How long a Studio tab's claim lasts without a renewal (#1415)."
  30000)

(defn- studio-claimant [runtime]
  (when-let [{:keys [tab-id at]} (:claim (some-> (:studio-link runtime) deref))]
    (when (< (- (now-ms runtime) at) studio-claim-ms) tab-id)))

(defn- studio-intent-view
  "The live claimant and the last Studio action a Push asked for (#1415):
  {:tab-id :runtime-id :seq :action :args}, :seq nil before the first
  intent. The tab runs an intent once, when :seq is above the last it ran
  for that :runtime-id. nil without a live claim."
  [runtime]
  (when-let [tab-id (studio-claimant runtime)]
    (let [{:keys [intent]} @(:studio-link runtime)]
      ;; :runtime-id tells a tab that outlived a show restart to reset its last :seq.
      (merge {:tab-id tab-id :runtime-id (:id runtime) :seq nil :action nil :args nil}
             (when (= tab-id (:tab-id intent)) (select-keys intent [:seq :action :args]))))))

(defn studio-claim!
  "A Studio tab claims Push intents (#1415). Studio posts a claim on
  pointerdown or keydown, at most once a second, so the tab the operator
  touched last runs what a Push asks for. With :renew? true it only
  refreshes a claim the tab already holds (the claimant renews every 10 s),
  so a renewal never takes over. A claim lasts studio-claim-ms."
  [runtime {:keys [tab-id renew?]}]
  (cond
    (not (and (string? tab-id) (seq tab-id) (<= (count tab-id) 128)))
    {:status :rejected :code :invalid-tab-id :message "A claim needs a tab-id"}
    (and (true? renew?) (not= tab-id (studio-claimant runtime)))
    {:status :rejected :code :not-claimant :message "Another tab holds the claim"}
    :else
    (do (swap! (:studio-link runtime) assoc :claim {:tab-id tab-id :at (now-ms runtime)})
        {:status :accepted :tab-id tab-id})))

(defn- report-action [{:keys [id title category available? running?]}]
  (let [id (cond-> id (string? id) keyword)]
    (when (keyword? id)
      {:id id :title (if (string? title) (subs title 0 (min 80 (count title))) (name id))
       :category (cond-> category (string? category) keyword)
       :available? (not (false? available?)) :running? (true? running?)})))

(defn studio-report!
  "The claiming tab reports its view and the actions available there, in
  palette order (#1415), for the Push Studio mode's pads and display.
  Another tab's report is refused."
  [runtime {:keys [tab-id view actions]}]
  (if (and tab-id (= tab-id (studio-claimant runtime)))
    (let [report {:tab-id tab-id :view (cond-> view (string? view) keyword)
                  :actions (into [] (comp (keep report-action) (take 64)) (when (sequential? actions) actions))}]
      (swap! (:studio-link runtime) assoc :report report)
      {:status :accepted :count (count (:actions report))})
    {:status :rejected :code :not-claimant :message "Only the tab that claimed Push intents reports"}))

(defn studio-report
  "The live claimant's latest report {:tab-id :view :actions}, or nil."
  [runtime]
  (let [{:keys [report]} (some-> (:studio-link runtime) deref)]
    (when (and report (= (:tab-id report) (studio-claimant runtime))) report)))

(def ^:private studio-intent-adapters
  #{:push-2 :push-3 :x-touch :midi :seaboard :web :studio :repl})

(defn studio-intent!
  "Ask the claiming Studio tab to run a registry action offered on :push
  (#1415): published at [:status :studio-intent] with the next :seq. The
  Push Studio mode sends {:op :studio/intent :action :args}. Refused
  without a live Studio claim, and from agents and the scheduler."
  [runtime {:keys [action args source]}]
  (let [action (cond-> action (string? action) keyword)
        entry (actions/by-id action)
        tab-id (studio-claimant runtime)]
    (cond
      ;; People's controllers and UIs only: never automation, agents or the scheduler.
      (not (or (nil? source) (studio-intent-adapters (keyword (:adapter source)))))
      {:status :rejected :code :human-only :message "Studio intents come from people's controllers"}
      (not (and entry (actions/allowed? entry :push)))
      {:status :rejected :code :unknown-action :message (str action " is not an action offered on push")}
      (nil? tab-id)
      {:status :rejected :code :no-studio :message "No Studio tab has claimed Push intents"}
      :else
      (let [{:keys [intent]} (swap! (:studio-link runtime) update :intent
                                    (fn [{:keys [seq]}]
                                      (cond-> {:seq (inc (or seq 0)) :tab-id tab-id :action action}
                                        (map? args) (assoc :args args))))]
        {:status :accepted :seq (:seq intent) :tab-id tab-id}))))

(defn studio-ack!
  "The claiming tab ran (or refused) intent :seq (#1415); the last ack is
  kept for the Push to show."
  [runtime {:keys [tab-id seq status message]}]
  (if (and (integer? seq) (= tab-id (studio-claimant runtime)))
    (do (swap! (:studio-link runtime) assoc :ack (cond-> {:seq seq :status (cond-> status (string? status) keyword)}
                                                   (string? message) (assoc :message message)))
        {:status :accepted})
    {:status :rejected :code :invalid-ack :message "An ack comes from the claimant and names the intent's :seq"}))

(defn studio-ack
  "The last ack {:seq :status :message}, or nil."
  [runtime]
  (:ack (some-> (:studio-link runtime) deref)))

(defn studio-refusal
  "The last intent the claiming tab refused, {:seq :action :message}, while
  it is still the latest intent; nil otherwise. The Push Studio mode flashes
  that action's pads."
  [runtime]
  (let [{:keys [ack intent]} (some-> (:studio-link runtime) deref)]
    (when (and ack (not= :accepted (:status ack)) (= (:seq ack) (:seq intent)))
      (cond-> {:seq (:seq ack) :action (:action intent)}
        (:message ack) (assoc :message (:message ack))))))

(defn push-save!
  "Save the show again where it was last saved by hand (#1447), for the
  Push 3 Save button ({:op :show/save}). Only people's controllers and UIs
  may save this way (a source adapter of studio-intent-adapters); refused
  without a hand-saved file to save to. A press from a Push keeps its
  result, with :at and :session-id, for that button's light
  (push-save-status)."
  [runtime {:keys [source command-id]}]
  (let [owner (some-> (:recovery runtime) deref)
        show-id (:show-id (:model @(:state runtime)))
        adapter (some-> (:adapter source) keyword)
        file (when owner (recovery/latest-file owner show-id :named))
        result (cond
                 (not (studio-intent-adapters adapter))
                 {:status :rejected :code :human-only :message "Saving from a controller stays with people"}
                 (nil? owner)
                 {:status :rejected :code :no-recovery :message "This host keeps no save bookmark, so the Push can't save"}
                 (nil? file)
                 {:status :rejected :code :no-save-path
                  :message "No hand-saved file to save to: save the show from Studio, then Save saves it there again"}
                 :else
                 (try {:status :accepted :path (str (save-show! runtime (.getPath ^java.io.File file)))}
                      (catch Exception error {:status :rejected :code :save-failed :message (.getMessage error)})))]
    (when (#{:push-2 :push-3} adapter)
      (reset! (:push-save runtime) (assoc (select-keys result [:status :code]) :at (now-ms runtime)
                                          :session-id (:session-id source))))
    (cond-> result command-id (assoc :command-id command-id))))

(defn push-save-status
  "The last Push save {:status :code :at :session-id}, or nil."
  [runtime]
  (some-> (:push-save runtime) deref))

(defn push-mode-set!
  "Move connected Push sessions to a mode of tolglow.studio.actions/modes
  (#1326) by pressing their overlay buttons, as a player would: the open
  overlay's button until it closes, then the target's. Acts on session-id,
  or on every Push session that has the target's overlay when it is nil.
  Returns {:status :accepted :sessions {id mode}}; :rejected (with
  :message) when no Push has that overlay, a Push did not get there, learn
  is on (a press would be learned), or the source is an agent or the
  scheduler. Commands {:op :push/mode-set :mode :session-id} from Studio,
  the API and bound controls end up here.

    (push-mode-set! runtime {:mode :push/step-editor})"
  [runtime {:keys [session-id mode source command-id]}]
  (let [mode (cond-> mode (string? mode) keyword)
        title (get-in actions/modes [mode :title] (str mode))
        candidates (filter (fn [[id device]]
                             (let [buttons (::push-mode-buttons device)]
                               (and (::push-mode device) (seq buttons)
                                    (or (nil? session-id) (= session-id id))
                                    (or (= :push/live mode) (contains? buttons mode)))))
                           @(:devices runtime))
        reject (fn [code message & [extra]]
                 (cond-> (merge {:status :rejected :code code :message message} extra)
                   command-id (assoc :command-id command-id)))]
    (cond
      (not= :push (get-in actions/modes [mode :source]))
      (reject :invalid-push-mode (str mode " is not a Push mode"))
      (#{:agent :scheduler} (keyword (:adapter source)))
      (reject :human-only "Push modes stay with people: agents and the scheduler can't switch them")
      (controller-learning? runtime nil)
      (reject :controller-learning "Studio is learning a control; finish or cancel learn first")
      (empty? candidates)
      (reject :unavailable-push-mode (str (if session-id (str "Push " session-id) "No connected Push") " can't open " title))
      :else
      (let [sessions (into (sorted-map)
                           (for [[id device] candidates
                                 :let [buttons (::push-mode-buttons device)
                                       now #((::push-mode device) (:local @(:state device)))
                                       press! #(doseq [message %] (device-session/receive! device message))]]
                             (locking (:lock device)
                               ;; The deepest stack is Studio over the step editor over a Reorder grid:
                               ;; Browse, Clip, then Select twice.
                               (loop [n 0]
                                 (let [current (now)]
                                   (when (and (< n 4) (not= :push/live current) (not= mode current))
                                     (when-let [b (get buttons current)] (press! b) (recur (inc n))))))
                               (when (and (not= :push/live mode) (not= mode (now)))
                                 (press! (get buttons mode)))
                               [id (now)])))]
        (if (every? #(= mode %) (vals sessions))
          (cond-> {:status :accepted :sessions sessions} command-id (assoc :command-id command-id))
          (reject :push-mode-not-reached (str "A Push did not reach " title) {:sessions sessions}))))))

(defn- midi-lease
  "[transport handle] of a device session's open MIDI lease, or nil."
  [device]
  (let [transport (get-in device [:options :midi])
        resources (:resources device)
        handle (when (instance? clojure.lang.IDeref resources) (:midi @resources))]
    (when (and (map? transport) (some? handle)) [transport handle])))

(defn- midi-lease-lost
  "The transport's reason when the session's exact MIDI lease has ended,
  e.g. :midi/endpoint-removed or :midi/helper-exited. Only transports with
  :connection-status (the CoreMIDI helper) can report loss."
  [device]
  (when-let [[{:keys [connection-status]} handle] (midi-lease device)]
    (when connection-status
      (let [{:keys [state reason]} (try (connection-status handle) (catch Exception _ nil))]
        (when (= :disconnected state) (or reason :midi/disconnected))))))

(defn- observe-midi-lease!
  "Call on-change! whenever the session's MIDI lease changes state; returns a
  function that stops observing, or nil when the transport cannot report."
  [device on-change!]
  (when-let [[{:keys [observe-connection!]} handle] (midi-lease device)]
    (when observe-connection! (observe-connection! handle on-change!))))

(declare retire-device-session!)

(defn- lease-lost!
  "Retire exactly device, still registered as session id, once its MIDI lease
  has ended (#1124, #1130). The transport notifies from its own reader or
  close path, so teardown runs on a thread of its own and takes the same
  route as disconnect-device!: held gestures settle through the owner, the
  surface detaches so links repack, and the session closes as disconnected.
  An ordinary close also ends the lease; by then the session has left the
  device map and nothing happens. Only an explicit connect replaces it.
  The lease observed is the one opened at connect: after a REPL
  devices/reconnect! of the session itself, disconnect and connect instead
  to keep loss detection."
  [runtime id device]
  (when-let [reason (midi-lease-lost device)]
    (when (identical? device (get @(:devices runtime) id))
      (.start (doto (Thread. (fn []
                               (try
                                 (when (retire-device-session! runtime id device true)
                                   (some-> (:device-retirement-state runtime)
                                           (swap! #(-> % (update :lease-lost (fnil inc 0))
                                                       (assoc :last-lease-loss {:session-id id :reason reason})))))
                                 (catch Throwable error
                                   (timbre/warn error "Retiring a device whose MIDI lease ended failed" id))))
                             (str "tolglow-lease-lost " id))
                (.setDaemon true))))))

(defn connect-device!
  "Explicit connection from the REPL, or from Studio through reconnect-device!
  for a retired MIDI controller session (#928); no devices open at
  application startup. kind is
  :push-2/:push-3/:push-3-midi/:seaboard/:x-touch/:midi/:osc/:sensor. Options select ports,
  expression modes and bindings; imported namespaces never acquire devices.
  On Push 2 and Push 3, hold Accent as you touch a cue encoder to make a
  temporary edit that restores the previous value on lift. Shift adjusts
  the step size. Override Accent with :temporary-encoder-modifier in the
  connection options, using a button CC on Push 2 or a button ID on Push 3.
  Temporary edits cover typed cue params on Push 2 and numeric params on Push 3.
  Undo uses a free native Push 2 CC 119 or a captured Push 3 :undo button.
  Shift + Undo redoes a single available branch. Choose between branches in
  Studio. :history-button remaps general history to another free button CC
  or captured button ID, or disables it with false.
  To stage a cue, enable :staged-cue-launch true on Push 2 or set
  :staged-cue-launch {:cancel-button :delete :undo-button :undo} on Push 3
  using IDs from that device's captured layout. Hold Shift and a cue pad,
  then touch and turn its numeric parameter encoders. Release the pad to
  launch immediately or at :launch-grid. Delete cancels, Undo travels this
  stage's last step, and Shift + Undo redoes it. Push 3 uses its configured
  :encoder-bindings to find parameters.
  Push 2 accepts :native-display? true for the Wayang parameter display.
  An explicit :display transport takes precedence. Set :cue-variations? true
  for exact beat-ratio edits on both models and the Push 2 Note-button overlay.
  Set :cue-variation-pads? true on Push 3 with captured pads and a dedicated
  :variation/cycle button in :button-bindings. The display must support
  presentation receipts. This option also enables exact beat-ratio edits and
  the bounded XYZ chooser for encoder bindings to authored XYZ vectors.
  Push 3 accepts :cue-grid {:buttons {id action}} with captured, unbound
  User Mode buttons for :cue-grid/select, :cue-grid/reorder,
  :cue-grid/page-up and :cue-grid/page-down (tolglow.surface.push-3). It
  registers a control surface under its session ID whose :grid shows the
  running launches; Select commits that surface's :selected and Reorder
  sends :instance/move-after, as Studio does. :columns (8) widens the
  content for a Push extended to the right.
  Push 2 accepts the same :cue-grid with button CCs ({48 :cue-grid/select
  88 :cue-grid/reorder 62 :cue-grid/page-up 63 :cue-grid/page-down}, which
  :active-cue-grid? true also selects) and registers an
  :ableton/push-2-grid surface whose :grid runs the same Tolglow grid
  (tolglow.surface.push-2); Afterglow's own Push 2 active cue grid is not
  used. Push 2 and Push 3 grids link with each other like any cue grids.
  :capture-button (a button CC on Push 2, a captured User Mode button ID on
  Push 3) runs the retrospective Capture of capture-action! on each press,
  as Studio's Capture button and capture-phrase! do (#671).
  X-Touch accepts :effect-group-view :manual or :overlay. Group faders occupy
  the first strips, followed by any configured cue channels. Each X-Touch or
  extender registers a control surface under its session ID; its window is
  show data, moved by its bank buttons, Studio and :control-surface/bank. Join
  separately connected surfaces with link-surfaces!. X-Touch units run the
  Tolglow mixer layout (tolglow.surface.x-touch): encoder modes, selection,
  Solo/Mute and the other layout state are committed per logical surface,
  see surface-layout!. Cue faders hold a running cue's captured numeric
  parameter against agents while touched. :color-match (:hue, :rgb or :off)
  picks how strip colours map to the eight scribble colours.
  Vector encoders (#813): with :vector-encoders, touching the encoder of a
  ring, XY or XY+Z vector parameter spreads its components over
  neighbouring encoders, one each, even over a full bank, until no taken
  encoder has been touched for :linger-ms (1000). Each detent sends
  {:op :param/nudge :component i :detents n}, which the owner resolves
  against the committed vector and commits as param/set. On Push 2 pass
  true (or {:linger-ms :buttons :leds}); the upper-row buttons under the
  taken encoders light in component colours from the device's palette. On Push 3 pass {:encoders
  [captured encoder IDs, left to right] :buttons [captured IDs]} and bind
  the vector to an encoder with :encoder-bindings {id {:param k}}.
  Linked knobs: on Push 3 bind a captured encoder with :encoder-bindings
  {id {:target :knob :knob-id k}}; on Push 2 set :knob-page {:button cc
  :knob-ids [k ...]} to toggle the track encoders onto up to eight knobs;
  its button is lit while the page is shown.
  To edit an attached LFO's period, hold its parameter encoder and press the
  free Fixed Length button on Push 2 or the captured Right button on a Push 3
  with a supported layout and display. Select a pad, then press the button
  again to apply. Set :period-button false to disable the picker.
  On Push 3, :period-buttons {captured-button-id beats} jumps the touched
  encoder's LFO straight to a period in one press, e.g. the scene buttons
  with tolglow.surface.push-3/note-value-beats (\"1/4\" is one beat).
  They light while a period can be set, full on the current one. On Push 2,
  :period-buttons {cc beats} does the same; tolglow.surface.push-2/scene-period-buttons
  maps the scene buttons (CC 36-43) to their printed note values.
  On Push 3, :step-editor {:button id :mute-button id :page-buttons [prev
  next] :sequence-id id} shows a running sequence's steps on the pads while
  :button is on; hold :mute-button and tap a step to mute or unmute it live
  (tolglow.surface.push-steps). Not with :cue-grid or :cue-variation-pads?.
  On Push 3, :macro-editor {:button id :save-button id :cancel-button id
  :capture-button id} drafts a composition macro on the pads without playing
  it: tap cues in and out, Capture takes the running cues, Save stores it as
  :push-macro-N (tolglow.surface.push-macro-draft). Same pad limits."
  [runtime kind {:keys [session-id ::restore-lease ::reconnect-lease] :as options}]
  (require-devices! runtime [:connect-device kind])
  (let [id session-id epoch (get-in @(:state runtime) [:model :epoch])
        requested (dissoc options ::restore-lease ::reconnect-lease)
        ;; The port and display open runs outside the device monitor (#1318):
        ;; this token reserves the ID until the session registers or fails.
        opening (or (:device-opening runtime) (atom {}))
        token (Object.)]
    (when-not (and (string? id) (seq id)) (throw (ex-info "Device requires session-id" {})))
    (locking (:devices runtime)
      (locking (:lock runtime)
        (when-not @(:running runtime) (throw (ex-info "Show is stopped" {})))
        (when-let [{:keys [cancelled?]} (get @opening id)]
          ;; A cancelled open still holds its port until its open! returns.
          (throw (if cancelled?
                   (ex-info "Previous device session is still closing" {:session-id id :code :device/closing})
                   (ex-info "Device session is already connecting" {:session-id id :code :device/connecting}))))
        (when (get @(:devices runtime) id) (throw (ex-info "Device session already connected" {:session-id id :code :device/connected})))
        ;; A retired session with this ID may still own its port or display (#226).
        (when (contains? (some-> (:device-retirement-state runtime) deref :closing) id)
          (let [message "Previous device session is still closing"
                data {:session-id id :code :device/closing}]
            ;; Studio shows the latest refusal from any surface the way the REPL reads it (#907).
            (swap! (:device-retirement-state runtime)
                   #(-> % (update :refused (fnil inc 0)) (assoc :last-refusal (assoc data :message message))))
            (throw (ex-info message data))))
        (if reconnect-lease
          (when-not (identical? reconnect-lease (get @(:device-reconnects runtime) id))
            (throw (ex-info "Device reconnect was retired" {:session-id id})))
          (swap! (:device-reconnects runtime) dissoc id))
        (swap! opening assoc id {:token token})))
    (try
      (let [effect-group-view (when (= :x-touch kind) (:effect-group-view options))
            _ (when (and (some? effect-group-view) (not (#{:manual :overlay} effect-group-view)))
                (throw (ex-info "X-Touch effect-group view must be :manual or :overlay" {:view effect-group-view})))
            ;; Linked knobs (#666): validated before any port opens.
            knob-page (when (and (= :push-2 kind) (contains? options :knob-page))
                        (push-knobs/push-2-encoder-overlay (:knob-page options) options))
            options (cond-> options (= :push-3 kind) push-knobs/push-3-options)
            period-button (case kind
                            :push-2 (push-2-surface/period-button! options)
                            :push-3 (push-3-surface/period-button! options)
                            nil)
            options (cond-> options
                      (#{:push-2 :push-3} kind) (assoc :period-button (or period-button false)))
            ;; Every Push 3 button works without a capture (#1447): roles, learn and bindings
            ;; see it. Added after the Period default, which follows the capture alone; a
            ;; session still needs a capture with at least one control.
            options (cond-> options
                      (and (= :push-3 kind) (not (false? (:factory-buttons? options)))
                           (map? (:layout options)) (some #(and (map? %) (seq %)) (vals (:layout options))))
                      (update :layout push-3-roles/factory-layout))
            ;; Session opens the cue grid and Browse the Studio mode by default (#1447).
            options (cond-> options
                      (= :push-3 kind)
                      (push-3-roles/with-default-modes {:cue-grid push-3-surface/validate-options!
                                                        :step-editor push-3-surface/validate-step-editor!
                                                        :studio-mode push-3-surface/validate-studio-mode!
                                                        :auto-page push-3-surface/validate-auto-page!
                                                        :spread-mode push-3-surface/validate-spread-mode!}
                                                       (get-in (:model @(:state runtime)) (conj action-bindings/settings-path :push-3))))
            ;; :step-editor false keeps the default step editor off (#1447).
            options (cond-> options
                      (false? (:step-editor options)) (dissoc :step-editor)
                      (false? (:auto-page options)) (dissoc :auto-page)
                      (false? (:spread-mode options)) (dissoc :spread-mode))
            _ (when (and (some? (:spread-mode options)) (not= :push-3 kind))
                (throw (ex-info "Spread mode is available on Push 3 only" {:kind kind :code :invalid-spread-mode})))
            _ (when (and (some? (:auto-page options)) (not= :push-3 kind))
                (throw (ex-info "The auto page is available on Push 3 only" {:kind kind :code :invalid-auto-page})))
            ;; The Push 3 Select/Reorder pad grid (#545), validated before any port opens.
            push-3-grid? (and (= :push-3 kind) (some? (:cue-grid options)))
            _ (when push-3-grid? (push-3-surface/validate-options! options))
            ;; Push 2 surface parts (#706): cue grid, knob page LED, Capture button.
            push-2-surface? (and (= :push-2 kind) (push-2-surface/surface? options))
            push-2-grid? (and push-2-surface? (some? (push-2-surface/grid-options options)))
            ;; Period buttons (#470) send the same Period command as the picker.
            push-period? (or (some? period-button) (and (#{:push-2 :push-3} kind) (some? (:period-buttons options))))
            _ (when (and (some? (:period-buttons options)) (not (#{:push-2 :push-3} kind)))
                (throw (ex-info "Period buttons are available on Push 2 and Push 3 only" {:kind kind :code :invalid-period-buttons})))
            ;; Buttons bound to registry actions (#1326).
            _ (when (and (some? (:velocity-button options)) (not (#{:push-2 :push-3} kind)))
                (throw (ex-info "The velocity button is available on Push 2 and Push 3 only" {:kind kind :code :invalid-velocity-button})))
            _ (when (and (some? (:action-bindings options)) (not (#{:push-2 :push-3} kind)))
                (throw (ex-info "Action bindings are available on Push 2 and Push 3 only" {:kind kind :code :invalid-action-bindings})))
            _ (when (and (some? (:step-editor options)) (not= :push-3 kind))
                (throw (ex-info "The step editor is available on Push 3 only" {:kind kind :code :invalid-step-editor})))
            _ (when (= :push-3 kind) (push-3-surface/validate-step-editor! options))
            _ (when (and (some? (:studio-mode options)) (not (#{:push-2 :push-3} kind)))
                (throw (ex-info "The Studio mode is available on Push 2 and Push 3 only" {:kind kind :code :invalid-studio-mode})))
            _ (when (and (some? (:macro-editor options)) (not= :push-3 kind))
                (throw (ex-info "The macro editor is available on Push 3 only" {:kind kind :code :invalid-macro-editor})))
            _ (when (= :push-3 kind) (push-3-surface/validate-macro-editor! options))
            _ (when (= :push-3 kind) (push-3-surface/validate-studio-mode! options))
            _ (when (= :push-3 kind) (push-3-surface/validate-auto-page! options))
            _ (when (= :push-3 kind) (push-3-surface/validate-spread-mode! options))
            _ (when push-2-surface? (push-2-surface/validate-options! options))
            _ (when (and (= :push-3 kind) (some? (:capture-button options)))
                (push-3-surface/validate-capture! options))
            push-3-surface? (and (= :push-3 kind)
                                 (or push-3-grid? push-period? (some? (:capture-button options)) (true? (:cue-variation-pads? options))
                                     (some? (:vector-encoders options)) (some? (:staged-cue-launch options))
                                     (some? (:period-buttons options)) (some? (:step-editor options))
                                     (some? (:macro-editor options)) (some? (:studio-mode options))
                                     (some? (:auto-page options)) (some? (:spread-mode options)) (some? (:action-bindings options))
                                     (some? (:button-animations options))
                                     (seq (get-in (:model @(:state runtime)) (conj push-3-animations/settings-path :push-3)))
                                     ;; Bindings the show stores for Push 3 (#1326).
                                     (seq (get-in (:model @(:state runtime)) (conj action-bindings/settings-path :push-3)))
                                     (some? (:velocity-button options))
                                     ;; Factory roles and the button backlight (#1447).
                                     (not (false? (:factory-buttons? options)))
                                     (push-3-surface/timeline-encoder! options)))
            push-3-history? (and (= :push-3 kind) (push-3-surface/history-button! options))
            surface-grid? (or push-2-grid? push-3-grid?)
            x-touch? (= :x-touch kind)
            push-source (when (#{:push-2 :push-3} kind)
                          {:adapter kind :session-id id})
            gesture-source (or push-source (when x-touch? {:adapter kind :session-id id}))
            operator-id (when gesture-source (str (name kind) "/" id "/" (UUID/randomUUID)))
            open! (case kind :push-2 (if push-2-surface? push-2-surface/connect! devices/open-push-2!)
                         :push-3 (if (or push-3-surface? push-3-history?) push-3-surface/connect! devices/open-push-3!)
                         :push-3-midi devices/open-push-3-midi! :seaboard devices/open-seaboard! :x-touch x-touch/connect!
                         :midi action-bindings/connect-midi! :osc devices/open-osc! :sensor devices/open-sensor!
                         (throw (ex-info "Unknown device kind" {:kind kind})))
            push-3-variation-pads? (and (= kind :push-3) (true? (:cue-variation-pads? options)))
            ;; Validates the cue channel bindings before any port opens.
            _ (when x-touch?
                (x-touch/validate-channels! (vec (:channels options [])))
                ;; A fresh connection only: a reconnect or restore keeps its session,
                ;; and a strip that lost its range shows !range instead.
                (when-not (or restore-lease reconnect-lease)
                  (x-touch/validate-channel-ranges! (:model @(:state runtime)) (vec (:channels options [])))))
            surface-content (when x-touch?
                              {:type :mixer-strips :effect-group-view effect-group-view
                               :cue-strips (vec (:channels options []))})
            options (cond-> (dissoc options ::restore-lease ::reconnect-lease)
                      (and push-3-history? (not push-3-surface?) (:display options) (not (contains? options :refresh-ms)))
                      (assoc :refresh-ms 40)
                      ;; Push 2 keeps :knob-page for its button LED (tolglow.surface.push-2).
                      (not= :push-2 kind) (dissoc :knob-page)
                      knob-page (assoc :encoder-overlay knob-page)
                      ;; A selection the Push picks itself is published without waiting on the owner.
                      surface-grid? (assoc :surface-id id :publish! #(surface-command! runtime epoch id %))
                      ;; Studio's learn (#1326): the next free button press names a control.
                      ;; The Push Studio mode reads the claiming tab's report (#1415).
                      (and (#{:push-2 :push-3} kind) (map? (:studio-mode options)))
                      (update :studio-mode assoc :report #(studio-report runtime) :refusal #(studio-refusal runtime))
                      ;; The factory Save button's light (#1447).
                      (= :push-3 kind) (assoc :save-status #(let [status (push-save-status runtime)]
                                                              (when (= id (:session-id status)) status)))
                      (or push-2-surface? push-3-surface? (= :midi kind))
                      (assoc action-bindings/learning-key (fn [time-ms] (controller-learning? runtime time-ms)))
                      ;; Capture runs outside the session lock, after the press (#671).
                      ;; Sending to Live from Push, (capture-action! runtime :send {:handoff? true}), is tracked in #706.
                      (and (#{:push-2 :push-3} kind) (some? (:capture-button options)))
                      (assoc :capture! #(try (capture-action! runtime :capture {})
                                             (catch Exception error
                                               (timbre/warn "Push Capture refused" id (.getMessage error)))))
                      x-touch?
                      ;; The Tolglow mixer layout (#706 slice 2) reads strips, window and
                      ;; layout state from the committed surface link.
                      (assoc :surface-id id
                             :operator-gestures? true
                             :rows #(surface/strip-channels % id surface-content)
                             :placement #(surface/strip-placement % id)
                             :external-transport? (external-transport-fn runtime))
                      push-source (assoc :operator-gestures? true :target-search targets/search
                                         :requires-held-launch? operator-owned/momentary-blackout-cue?
                                         :launch-receipt cue-timing/receipt)
                      (or push-3-variation-pads? (and push-source (true? (:cue-variations? options))))
                      (assoc :parameter-editor variations/edit-parameter)
                      push-3-variation-pads? (assoc :pad-overlay push-variations/push-3-pad-overlay)
                      (and (= kind :push-2) (true? (:cue-variations? options)))
                      (assoc :pad-overlay push-variations/pad-overlay)
                      (and (= kind :push-2) (:native-display? options) (not (:display options)))
                      (assoc :display (push-native-display runtime))
                      ;; Open the tethered Push 3 screen without a hand-built display (#1447).
                      (and (= kind :push-3) (push-3-auto-display? runtime options))
                      (as-> opts (let [d (push-3-auto-display runtime opts)]
                                   (cond-> (dissoc opts :browser-display) d (assoc :display d))))
                      (= kind :push-3) (dissoc :browser-display)
                      (and (= kind :push-2) (not (contains? options :feedback-source)))
                      (assoc :feedback-source (cue-pads/push-feedback (:cue-pad-previews runtime) #(deref (:state runtime)))))
            device (open! (merge (midi-device-options runtime kind options) {:model! #(let [{:keys [model parameter-samples]} @(:state runtime)]
                                                      (when-not (= epoch (:epoch model))
                                                        (throw (ex-info "Device belongs to a previous show epoch" {})))
                                                      (cond-> model push-period? (period-picker/with-samples (:sources parameter-samples))))
                                          :now-ms! #(now-ms runtime)
                                          :dispatch! (fn [command]
                                                       (heartbeat! runtime id)
                                                       (let [payload (assoc command :expected-epoch epoch)
                                                             period-edit? (and push-period? (= :modulation-bind (:op command)))
                                                             gesture? (and gesture-source (= gesture-source (:source command))
                                                                           (or (#{:gesture/begin :gesture/sample :gesture/end :gesture/cancel}
                                                                                (:op command))
                                                                               (and push-source (= :history/set-vector (:op command)))))
                                                             quantized? (or (= :cue/cancel-launch (:op command))
                                                                            (and (= :cue/launch (:op command))
                                                                                 (contains? command :grid)))
                                                             deferred? (or period-edit? quantized?
                                                                           ;; Pressing this Push's own overlay buttons needs its lock (#1326).
                                                                           (= :push/mode-set (:op command))
                                                                           ;; A Push save writes a file; never under the session lock (#1447).
                                                                           (= :show/save (:op command))
                                                                           (and x-touch? gesture?
                                                                                (or (= :gesture/sample (:op command))
                                                                                    (::x-touch/retried-begin? command))))
                                                             history? (and push-source (= push-source (:source command))
                                                                           (#{:history/undo :history/redo} (:op command)))
                                                             staged-action? (and push-source (= push-source (:source command))
                                                                                 (push-staging/stage-operations (:op command)))
                                                             step-edit? (= :composition/step (:op command))
                                                             draft-save? (= :composition/save-draft (:op command))
                                                             record? (= :composition/record (:op command))
                                                             velocity-target? (= :expressive/velocity-target (:op command))
                                                             learned? (= :controllers/learned (:op command))
                                                             learn-toggle? (= :controllers/learn-toggle (:op command))
                                                             reply (cond
                                                                     learned?
                                                                     (doto (promise) (deliver (controller-learned! runtime id command)))

                                                                     learn-toggle?
                                                                     ;; A Push's Learn button (#1447): the learned control opens Studio's palette.
                                                                     (doto (promise) (deliver (controller-learn-toggle! runtime)))

                                                                     velocity-target?
                                                                     ;; Hold the velocity button and touch an encoder (#470).
                                                                     (submit! runtime :expressive-velocity-target
                                                                              (select-keys payload [:device-id :cue-id :param :defaults :legacy-velocity? :expected-epoch]))

                                                                     record?
                                                                     ;; Push 3 Record (#1447) saves what it recorded through the owner.
                                                                     (submit! runtime :composition-record (select-keys payload [:instance-ids :expected-epoch]))

                                                                     draft-save?
                                                                     ;; The macro draft overlay (#546) saves through the owner.
                                                                     (submit! runtime :composition-draft (select-keys payload [:slots :expected-epoch]))

                                                                     step-edit?
                                                                     ;; The step overlay (#554) edits through the shared owner command.
                                                                     (submit! runtime :composition-step
                                                                              (assoc (select-keys payload [:id :step-id :muted? :after-id :new-id
                                                                                                           :duration :param :value :expected-epoch])
                                                                                     :op (:step-op payload)))

                                                                     period-edit?
                                                                     ;; Surface picks may change its period and one supported shape axis.
                                                                     (submit! runtime :modulation-bind
                                                                              (assoc (select-keys payload [:instance-id :param :expected-source :expected-epoch])
                                                                                     :binding (select-keys (:binding payload) [:period :inputs])))

                                                                     (or gesture? history?)
                                                                     (submit! runtime :command
                                                                              (update payload :command-id #(str operator-id "/" %))
                                                                              {:operator-id operator-id
                                                                               (if x-touch? ::x-touch-source ::push-source) gesture-source})

                                                                     (and staged-action? (= :cue-stage/cancel (:op command)))
                                                                     (submit! runtime :command payload {::push-source push-source})

                                                                     :else (submit! runtime payload))
                                                             receipt (deref reply (if deferred? 0 device-command-wait-ms)
                                                                            (cond-> {:status :pending :command-id (:command-id command)}
                                                                              (or gesture? period-edit?) (assoc :completion reply)))
                                                             group-address (when (and x-touch? gesture?)
                                                                             (group-channels/level-edit-address (:edit-target command)))
                                                             receipt (cond-> receipt
                                                                       group-address (assoc :channel-id group-address)
                                                                       (and group-address (= :gesture/sample (:op command))
                                                                            (= :accepted (:status receipt)))
                                                                       (assoc :level (double (:value command))))]
                                                         (cond
                                                           (and staged-action? (#{:pending :fired} (:status receipt))
                                                                (some? (:due-beat receipt)))
                                                           (assoc receipt :status :accepted :launch-status (:status receipt))

                                                           (and staged-action? (= :pending (:status receipt)))
                                                           (push-staging/pending-ack receipt reply)

                                                           (and history? (= :pending (:status receipt)))
                                                           (assoc receipt :status :accepted :admission-status :pending)

                                                           (and staged-action? (#{:cancelled :missed} (:status receipt)))
                                                           (assoc receipt :status :rejected :launch-status (:status receipt))

                                                           :else receipt)))}))
            registered (atom nil)
            device (cond-> device
                     ;; Its Push mode, for bindings and Studio (#1326).
                     (= :push-2 kind) (assoc ::push-mode push-2-surface/mode)
                     (= :push-3 kind) (assoc ::push-mode push-3-surface/mode)
                     ;; The overlay buttons push-mode-set! presses (#1326).
                     push-2-surface? (assoc ::push-mode-buttons (push-2-surface/mode-buttons options))
                     push-3-surface? (assoc ::push-mode-buttons (push-3-surface/mode-buttons options)
                                            ;; Button colours for Studio's mirror (#1439).
                                            ::push-button-colors (push-3-surface/button-colors options)
                                            ::push-bindable push-3-surface/bindable-buttons)
                     ;; Sessions whose free controls learn and run stored bindings (#1326).
                     ;; Same test as the learn hook above.
                     (or push-2-surface? push-3-surface? (= :midi kind)) (assoc ::controller-kind kind)
                     (or x-touch? surface-grid?) (assoc ::surface-id id)
                     push-3-variation-pads? (assoc ::pad-overlay-operator operator-id)
                     restore-lease (assoc ::restore-lease restore-lease))
            ;; Lease loss retires only the session registered below (#1124, #1130).
            device (if-let [stop-observing! (observe-midi-lease! device #(when-let [current @registered]
                                                                          (lease-lost! runtime id current)))]
                     (assoc device ::stop-observing-lease! stop-observing!)
                     device)]
        ;; Register and attach under the monitor, so no disconnect interleaves.
        (locking (:devices runtime)
        (if (locking (:lock runtime)
              (when (and (identical? token (:token (get @opening id))) (not (:cancelled? (get @opening id)))
                         (nil? (get @(:devices runtime) id))
                         @(:running runtime) (= epoch (get-in @(:state runtime) [:model :epoch]))
                         (or (nil? reconnect-lease)
                             (identical? reconnect-lease (get @(:device-reconnects runtime) id))))
                (swap! (:devices runtime) assoc id device)
                (swap! opening dissoc id)
                (record-reconnect-recipe! runtime id kind requested)
                (swap! (:device-reconnects runtime) dissoc id)
                ;; A refusal of this ID is answered once it connects again.
                (some-> (:device-retirement-state runtime)
                        (swap! (fn [s] (cond-> s
                                         (= id (get-in s [:last-refusal :session-id])) (dissoc :last-refusal)
                                         ;; So is a lost lease (#1124).
                                         (= id (get-in s [:last-lease-loss :session-id])) (dissoc :last-lease-loss)))))
                true))
          (do (when x-touch?
                (surface-command! runtime epoch id
                                  {:op :control-surface/attach :surface-id id
                                   :descriptor (if (:extender? options) :behringer/x-touch-ext :behringer/x-touch)
                                   :role (if (:extender? options) :extender :main)
                                   :viewports {:strips surface-content}}))
              (when push-3-grid?
                (surface-command! runtime epoch id
                                  {:op :control-surface/attach :surface-id id :descriptor :ableton/push-3
                                   :role :main :viewports {:grid (push-3-surface/content options)}}))
              (when push-2-grid?
                (surface-command! runtime epoch id
                                  {:op :control-surface/attach :surface-id id :descriptor push-2-surface/descriptor-id
                                   :role :main :viewports {:grid (push-2-surface/content options)}}))
              ;; A lease lost before registration is retired now.
              (reset! registered device)
              (when (midi-lease-lost device) (lease-lost! runtime id device))
              device)
          (let [cancelled? (:cancelled? (get @opening id))]
            (close-device! device false)
            (throw (if cancelled?
                     (ex-info "Device connect was cancelled" {:session-id id :code :device/cancelled})
                     (ex-info "Show stopped or changed while connecting device" {})))))))
      (finally
        (swap! opening #(cond-> % (identical? token (:token (get % id))) (dissoc id)))))))

(defn- retire-device-session!
  "Take session id out of the device map, close it and detach its surface.
  With expected, only that exact session is retired: a later session under
  the same ID is left alone. disconnected? skips the protocol restoration
  a gone transport cannot receive."
  [runtime id expected disconnected?]
  (locking (:devices runtime)
    (when-let [device (locking (:lock runtime)
                        (let [current (get @(:devices runtime) id)
                              retire? (and current (or (nil? expected) (identical? expected current)))]
                          ;; An operator's disconnect also cancels a restore's pending reopen.
                          (when (or retire? (nil? expected))
                            (swap! (:device-reconnects runtime) dissoc id))
                          (when retire?
                            (swap! (:devices runtime) dissoc id)
                            current)))]
      (try
        (close-device! device disconnected?)
        (finally
          ;; Gestures this session left open no longer hold their controls (#854),
          ;; even when its close threw.
          (when @(:running runtime)
            (submit! runtime {:op :holds/release-session :session-id id
                              :source {:adapter :studio :session-id "device-disconnect"}}))
          (when (and (::surface-id device) @(:running runtime))
            (surface-command! runtime (get-in @(:state runtime) [:model :epoch]) id
                              {:op :control-surface/detach :surface-id id}))))
      device)))

(defn disconnect-device!
  "Close session id on purpose. Unlike a lost lease or a restore, this also
  forgets how to reconnect it, so Studio no longer offers it (#928)."
  [runtime id]
  ;; A connect of this ID still opening is cancelled (#1318); the ID stays
  ;; reserved until that open returns and closes its session.
  (some-> (:device-opening runtime) (swap! #(cond-> % (contains? % id) (assoc-in [id :cancelled?] true))))
  (retire-device-session! runtime id nil false)
  (some-> (:device-recipes runtime) (swap! dissoc id))
  (some-> (:device-reconnect-state runtime)
          (swap! #(cond-> % (= id (get-in % [:last-result :session-id])) (dissoc :last-result))))
  nil)

(defn reconnect-device!
  "Reopen a retired MIDI controller session with the options it last
  connected with (#928). Studio and the REPL send the same request:
  {:session-id :runtime-id :expected-epoch}, all required. Only Push 2,
  Push 3, Push 3 MIDI, X-Touch, Seaboard and generic MIDI sessions whose
  options were plain data qualify; OSC, sensors and sessions built with
  injected transports, displays or callbacks reconnect at the REPL with
  connect-device!. A session that is connected, still closing, reopening
  after a restore or already connecting is refused with :code
  :device/connected, :device/closing, :device/restoring or
  :device/connecting, and one connected to another show (show-id) with
  :stale-show-session. The open itself runs on its own thread, so a
  hanging USB or display open never holds the caller: the reply is
  {:status :accepted :state :connecting}, and :status :device-reconnect
  shows the session connecting and then the :last-result. The open holds
  only its own session ID (#1318); disconnect-device! cancels it.

    (show/reconnect-device! runtime {:session-id \"xt-ext\" :runtime-id (:id runtime)
                                     :expected-epoch (:epoch (show/snapshot runtime))})"
  [runtime {:keys [session-id runtime-id expected-epoch] :as request}]
  (let [refuse (fn [code message] {:status :rejected :operation :reconnect :session-id session-id
                                   :code code :message message})
        state (:device-reconnect-state runtime)]
    (cond
      (not (and (map? request) (= #{:session-id :runtime-id :expected-epoch} (set (keys request)))
                (string? session-id) (seq session-id) (string? runtime-id) (nat-int? expected-epoch)))
      (refuse :invalid-request "Reconnect requires the session ID, runtime ID and expected show epoch")

      (nil? state)
      (refuse :device/unknown "This runtime predates Studio reconnect; reconnect at the REPL")

      :else
      (let [[verdict message kind options]
            (locking (:lock runtime)
              (let [{:keys [kind options repl-only? show-id]} (get @(:device-recipes runtime) session-id)
                    model (:model @(:state runtime))]
                (cond
                  (not (and @(:running runtime) (= runtime-id (:id runtime)) (= expected-epoch (:epoch model))))
                  [:stale-show-session "Reconnect belongs to a previous show session"]
                  (nil? kind) [:device/unknown "No retired device session has this ID"]
                  (not= show-id (:show-id model))
                  [:stale-show-session "This device session was connected to another show; connect it at the REPL"]
                  (contains? @(:devices runtime) session-id) [:device/connected "This device session is already connected"]
                  (contains? @(:device-reconnects runtime) session-id)
                  [:device/restoring "This device session is reopening after a restore"]
                  (contains? (some-> (:device-retirement-state runtime) deref :closing) session-id)
                  [:device/closing "Previous device session is still closing"]
                  repl-only?
                  [:device/repl-only (str "Reconnect this session at the REPL with show/connect-device!: "
                                          "only MIDI controllers connected with plain-data options reconnect from Studio")]
                  (or (contains? (:connecting @state) session-id)
                      (contains? (some-> (:device-opening runtime) deref) session-id))
                  [:device/connecting "This device session is already connecting"]
                  :else (do (swap! state update :connecting conj session-id)
                            [:ok nil kind options]))))]
        (if (= :ok verdict)
          (let [finish! (fn [result]
                          ;; A disconnect that cancelled this open already forgot the session.
                          (swap! state #(cond-> (update % :connecting disj session-id)
                                          (not= :device/cancelled (:code result))
                                          (assoc :last-result (merge {:session-id session-id} result)))))]
            (try
              (.start (doto (Thread. (fn []
                                       (finish! (try (let [device (connect-device! runtime kind options)]
                                                       ;; A lease already lost retires the new session at once.
                                                       (if (identical? device (get @(:devices runtime) session-id))
                                                         {:status :accepted}
                                                         {:status :rejected :code :device/lease-lost
                                                          :message "The device went away again while reconnecting"}))
                                                     (catch Throwable error
                                                       {:status :rejected
                                                        :code (or (:code (ex-data error)) :device/open-failed)
                                                        :message (or (.getMessage error) (.getName (class error)))}))))
                                     (str "tolglow-device-reconnect " session-id))
                        (.setDaemon true)))
              {:status :accepted :operation :reconnect :session-id session-id :state :connecting}
              (catch Throwable error
                (finish! {:status :rejected :code :device/open-failed :message (.getMessage error)})
                (refuse :device/open-failed (or (.getMessage error) "Could not start the reconnect")))))
          (refuse verdict message))))))

(defn link-surfaces!
  "Join attached surfaces into one logical surface with one window. Members
  are surface IDs or {:surface-id :viewport :offset} maps; each uses its first
  viewport unless :viewport is given. Modes:
  {:mode :extend :direction :right} (the default) packs each next surface
  beside the previous one by its actual width (:left, :down, :up too);
  {:mode :mirror} shows the leader's window on every member;
  {:mode :follow :offset {:x 1}} keeps each follower that many pages after the
  leader, which still pages by its own width. Returns the receipt promise.

    @(link-surfaces! runtime \"desk\" [\"xt-main\" \"xt-ext\"])
    @(link-surfaces! runtime \"twins\" [\"xt-main\" \"xt-ext\"] {:mode :mirror})"
  ([runtime link-id surface-ids] (link-surfaces! runtime link-id surface-ids {}))
  ([runtime link-id surface-ids options]
   (submit! runtime (merge {:op :control-surface/link :link-id link-id
                            :source {:adapter :repl :session-id "repl"}}
                           (surface/link-command surface-ids options)))))

(defn unlink-surfaces!
  "Dissolve a link; each member keeps the window it was showing."
  [runtime link-id]
  (submit! runtime {:op :control-surface/unlink :link-id link-id :source {:adapter :repl :session-id "repl"}}))

(defn bank-surface!
  "Move a surface's or link's window: a move keyword (:previous :next
  :channel-previous :channel-next :first :last :up :down) or a map with :to
  {:x :y} or :reveal cell-key. Returns the receipt promise."
  [runtime target move]
  (submit! runtime (merge {:op :control-surface/bank :target target :source {:adapter :repl :session-id "repl"}}
                          (if (keyword? move) {:move move} move))))

(defn surface-layout!
  "Change a surface's or link's committed layout state: a map with
  :encoder-mode (:pan :send :plug-in :user), :page, :selected (a cell key such
  as [:cue :ember] or [:group [:manual :mix]], or nil) and :flip?. The
  X-Touch buttons commit the same command. Returns the receipt promise.

    @(surface-layout! runtime \"desk\" {:encoder-mode :plug-in :selected [:cue :ember]})"
  [runtime target patch]
  (submit! runtime {:op :control-surface/layout :target target :set patch
                    :source {:adapter :repl :session-id "repl"}}))

(defn expressive-preview
  "Preview the selected cue's expressive mapping using the connected device's
  axes and defaults when :device-id matches its mapping ID (or session ID when
  no mapping ID is configured). Otherwise use the requested device kind."
  [runtime request]
  (let [[model connected] (locking (:lock runtime)
                            [(:model @(:state runtime)) @(:devices runtime)])
        wire-id #(if (keyword? %) (subs (str %) 1) %)
        requested-id (wire-id (:device-id request))
        options (some (fn [[id {:keys [options]}]]
                        (when (= requested-id (wire-id (or (:mapping-id options) id)))
                          options))
                      connected)
        profile (when options
                  {:id (get-in options [:profile :id])
                   :axes (keys (get-in options [:profile :capabilities :available-axes]))
                   :defaults (select-keys options [:mapping-policy :param-mappings :cue-mappings])})]
    (expressive/preview model request profile)))

(defn- save-model [model output atmosphere integration-state]
  (let [model (merge (surface/detach-all (fog-scan/disarm (preference/without-live-state model))) integration-state)]
    (cond-> (fog-deadline/save-ids model output)
      atmosphere (assoc-in venue-fog/saved-path atmosphere))))

(defn- live-layout-save-basis [runtime]
  (let [{:keys [enabled? devices]} @(:live-runs runtime)]
    {:enabled? enabled? :layouts (:layouts devices)}))

(defn- show-save-model [runtime model output atmosphere capture {:keys [enabled? layouts]}]
  (let [capture (live-capture/saved-state capture)
        integrations (connections/export-state (:connections runtime) model)
        model (save-model model output atmosphere (cond-> integrations
                                                   capture (assoc-in live-capture/saved-path capture)))]
    (cond
      (seq layouts) (assoc-in model live-devices/saved-layouts-path layouts)
      (and enabled? (contains? (:extensions model) (peek live-devices/saved-layouts-path)))
      (update model :extensions dissoc (peek live-devices/saved-layouts-path))
      :else model)))

(defn- format-show [model output windows format]
  (format (effect-keyframes/for-save model windows) (render/portable-frame output)))

(defn- capture-show [runtime format]
  ;; Model/output come from one commit. Serialize after releasing the frame
  ;; owner so that large pixel runs can keep rendering during a download.
  (let [[model output windows] (locking (:lock runtime)
                                 (let [{:keys [model output keyframes]} @(:state runtime)]
                                   [(show-save-model runtime model output (venue-fog/for-save runtime output)
                                                     (live-capture-save-basis runtime)
                                                     (live-layout-save-basis runtime))
                                    output keyframes]))]
    (format-show model output windows format)))

(defn- require-signal-session! [runtime epoch]
  (when-not (and @(:running runtime) (= epoch (get-in @(:state runtime) [:model :epoch])))
    (throw (ex-info "Signal write belongs to a stopped or previous show session" {}))))

(defn- bound-fog-numbers [sample fields]
  (reduce (fn [sample field]
            (let [value (get sample field)]
              (cond-> sample
                (and (or (float? value) (int? value)) (Double/isFinite (double value)))
                ;; A plain Transit value string is uncached and takes more
                ;; bytes than any finite primitive float or integer here.
                (assoc field "------------------------------------------------"))))
          sample fields))

(defn- bound-save-atmosphere [sample]
  (if (= :sent-dmx (:basis sample))
    ;; Physical delivery advances these numbers even between rendered
    ;; frames. Size them at their bound without freezing the fog clock.
    (-> sample
        (bound-fog-numbers [:sample-time-ms :mixed-m3 :mixed-density :fog-level :fog-level-change-per-s])
        (update :sources (fn [sources]
                           (mapv #(bound-fog-numbers % [:local-m3 :emitted-m3 :flow-m3-s]) sources))))
    sample))

(defn- signal-save-atmosphere [runtime output]
  (bound-save-atmosphere (venue-fog/for-save runtime output)))

(defn- check-restored-signal-save! [runtime prepared model saved-output]
  (let [patch (render/compile-patch (get-in model [:rig :fixtures]))
        output (restored-frame patch model saved-output)
        physical? (some? (get-in runtime [:sink :send!]))
        now (if physical? ((get-in runtime [:publisher :now-ms])) (:time-ms model))
        atmosphere (some-> (venue-fog/restored-sample model patch now)
                           (assoc :basis (if physical? :sent-dmx :rendered-dmx))
                           bound-save-atmosphere)
        windows (effect-keyframes/restored model)
        model (restored-frame-model model)
        integrations (connections/prepared-export-state prepared model)]
    ;; The restored model already contains the Live device layouts being checked.
    (format-show (save-model model output atmosphere integrations) output windows persistence/write-string)))

(defn- signal-save-basis [runtime]
  (let [{:keys [model output keyframes]} @(:state runtime)]
    {:model model :output output :keyframes keyframes
     :connections (connections/save-basis (:connections runtime))
     :capture (live-capture-save-basis runtime)
     :live-layouts (live-layout-save-basis runtime)
     :atmosphere (signal-save-atmosphere runtime output)}))

(defn- current-signal-save-basis? [runtime basis]
  (let [{:keys [model output keyframes]} @(:state runtime)
        {:keys [enabled? layouts]} (live-layout-save-basis runtime)
        expected-layouts (:live-layouts basis)]
    (and (identical? model (:model basis))
         (identical? output (:output basis))
         (identical? keyframes (:keyframes basis))
         (= (:capture basis) (live-capture-save-basis runtime))
         (= enabled? (:enabled? expected-layouts))
         (identical? layouts (:layouts expected-layouts))
         (= (:atmosphere basis) (signal-save-atmosphere runtime output))
         (let [expected (:connections basis)
               current (connections/save-basis (:connections runtime))]
           (and (= (count expected) (count current)) (every? true? (map identical? expected current)))))))

(defn- finish-signal-write! [runtime {:keys [reply payload expected-epoch]} ack]
  (let [{:keys [pending outcomes]} (:signal-writes runtime)]
    (swap! pending disj reply)
    (when @(:running runtime)
      (swap! outcomes conj {:operation :signal-tracks :command (:op payload)
                            :ack (assoc ack :epoch expected-epoch)}))
    (deliver reply ack)))

(defn- signal-write-result [model payload]
  (try (signal-tracks/apply-prepared-operation model payload)
       (catch Exception error {:ack (merge {:status :rejected} (error-data error))})))

(defn- propose-signal-write [model payload cache]
  (let [path [:extensions signal-tracks/state-key]
        before (get-in model path)
        prior (::signal-proposal @cache)]
    (if (and prior (identical? before (:before prior)))
      {:model (assoc-in model path (:store prior)) :ack (:ack prior)}
      (let [{:keys [ack] :as result} (signal-write-result model payload)]
        (when-let [updated (:model result)]
          (vswap! cache assoc ::signal-proposal {:before before :store (get-in updated path) :ack ack}))
        result))))

(defn- check-signal-write [runtime {:keys [model output keyframes atmosphere capture live-layouts]} payload cache]
  (try
    (let [result (propose-signal-write model payload cache)]
      (when-let [proposed (:model result)]
        (format-show (show-save-model runtime proposed output atmosphere capture live-layouts) output keyframes
                     #(persistence/check-prepared-signal-save! %1 %2 cache)))
      result)
    (catch Exception error {:ack (merge {:status :rejected} (error-data error))})))

(defn- commit-signal-write! [runtime message {:keys [model ack]} basis]
  (let [state (:state runtime)
        before (:model @state)
        committed? (volatile! false)]
    (try
      (when model (swap! state assoc :model model))
      ;; Save inputs such as REPL scratch can change under their own locks.
      ;; Fence the model update on both sides. Saves and signal readers take
      ;; the host lock, so an invalidated proposal is never visible to them.
      (when (or (nil? model) (nil? basis) (current-signal-save-basis? runtime (assoc basis :model model)))
        (vreset! committed? true)
        (finish-signal-write! runtime message ack))
      @committed?
      (finally
        (when (and model (not @committed?))
          (swap! state assoc :model before))))))

(defn- run-signal-write! [runtime {:keys [payload expected-epoch] :as message}]
  (try
    (if (= :remove (:op payload))
      (locking (:lock runtime)
        (require-signal-session! runtime expected-epoch)
        (commit-signal-write! runtime message (signal-write-result (:model @(:state runtime)) payload) nil))
      (let [cache (volatile! {})]
        (loop [remaining 8]
          (let [basis (locking (:lock runtime)
                        (require-signal-session! runtime expected-epoch)
                        (signal-save-basis runtime))
                result (check-signal-write runtime basis payload cache)
                committed? (locking (:lock runtime)
                             (require-signal-session! runtime expected-epoch)
                             (when (current-signal-save-basis? runtime basis)
                               (commit-signal-write! runtime message result basis)))]
            (when-not committed?
              (if (> remaining 1)
                (recur (dec remaining))
                (throw (ex-info "Show changed while checking the 16 MiB UTF-8 save limit. Retry the signal import."
                                {:signal-tracks/error :stale-save-basis}))))))))
    (catch Exception error
      (locking (:lock runtime)
        (finish-signal-write! runtime message (merge {:status :rejected} (error-data error)))))))

(defn- enqueue-signal-write! [runtime {:keys [reply] :as message}]
  ;; Called after a frame commits, under the owner lock. The single worker
  ;; preserves write order and validates against the frame actually published.
  (let [{:keys [pending executor]} (:signal-writes runtime)]
    (if (< (count @pending) 256)
      (do (swap! pending conj reply)
          (.execute ^ExecutorService @executor ^Runnable #(run-signal-write! runtime message)))
      (finish-signal-write! runtime message {:status :rejected :message "Signal write queue is full"}))))

(defn export-show
  "Freeze the full domain state and last output from one committed snapshot."
  [runtime]
  (capture-show runtime persistence/freeze))

(defn export-show-source [runtime] (capture-show runtime persistence/write-string))

(defn- capture-checkpoint [runtime]
  (capture-show runtime (fn [model output]
                          (assoc (select-keys model [:show-id :epoch :revision :frame-number])
                                 :source (persistence/write-string model output)))))

(defn- publish-checkpoint! [runtime captured replace!]
  ;; Prepared files are closed and forced. Only the final same-directory moves
  ;; must be ordered with a change of show ownership or shutdown.
  (locking (:lock runtime)
    (when (and @(:running runtime)
               (= (show-identity captured) (show-identity (:model @(:state runtime)))))
      (replace!))))

(defn preference!
  "Record an operator reaction to the last agent change (#838): signal is
  :like, :dislike, :keep, :reroll, :veto or :never; options take a :reason
  (preference/reasons) and a :decision-id to name the decision instead of
  binding by position. The receipt names the event, its weight and the
  decision it bound to. Studio, Push and the HTTP API send the same command
  through the action registry (:agent/like, :agent/dislike, :agent/keep).

      (show/preference! runtime :dislike {:reason :too-busy})"
  ([runtime signal] (preference! runtime signal {}))
  ([runtime signal options]
   (deref (submit! runtime :command (merge {:op :preference/signal :signal signal
                                            :source {:adapter :repl :session-id "repl"}}
                                           (select-keys options [:reason :decision-id :command-id :source])))
          5000 {:status :rejected :message "The show did not answer"})))

(defn preference-ledger
  "Where preference events are written and the writer's counts, or nil when
  this runtime keeps no ledger."
  [runtime]
  (when-let [ledger (:preference-ledger runtime)]
    (assoc (agent-log-writer/stats ledger) :path (:path ledger))))

(defn recovery-status
  "Report available checkpoints for the current show, including after restart."
  [runtime]
  (when-let [owner (some-> (:recovery runtime) deref)]
    (let [{:keys [show-id] :as identity} (show-identity (:model @(:state runtime)))
          status (recovery/status owner)
          checkpoints (into {} (keep (fn [kind]
                                       (when-let [file (recovery/latest-file owner show-id kind)]
                                         [kind {:modified-at-ms (.lastModified ^java.io.File file)}])))
                            (into [:recovery :named :prior] (keys recovery/legacy-kinds)))]
      (cond-> (assoc (merge status identity) :runtime-id (:id runtime)
                     :checkpoints checkpoints :available (set (keys checkpoints))
                     :timeline (recovery/timeline-status owner show-id))
        (not= show-id (get-in status [:last-saved :show-id])) (dissoc :last-saved)
        (:show-folder runtime) (assoc :folder (:show-folder runtime))))))

(defn save-show!
  "Save a complete snapshot using a forced temporary file and atomic replacement."
  [runtime path]
  (let [owner (some-> (:recovery runtime) deref)
        path (if owner (recovery/manual-path! owner path) path)
        {:keys [show-id source]} (capture-checkpoint runtime)
        saved (recovery/write-source! path source)]
    (when owner
      (recovery/remember-manual! owner show-id saved))
    saved))

(defn- read-checkpoint-source [path] (recovery/read-source path))

(defn submit-local-restore!
  "Enqueue captured show bytes from a trusted local file selected by the host.
  The file and optional archived store are host-resolved paths."
  [runtime payload authority file store-directory]
  (enqueue! runtime :import payload authority
            {:sidecar-directory (or store-directory (legacy-tracks/sibling-directory file))}))

(defn load-show!
  "Read a local show file and enqueue its atomic restore. By default an
  archived show looks for signal bundles beside this file. A local caller
  can select the old persistent store with :legacy-signal-track-directory."
  ([runtime path] (load-show! runtime path {}))
  ([runtime path {:keys [legacy-signal-track-directory]}]
   (require-off-owner-import! runtime)
   (let [epoch (get-in @(:state runtime) [:model :epoch])]
     (enqueue! runtime :import {:expected-epoch epoch :source (read-checkpoint-source path)} nil
               {:sidecar-directory (or legacy-signal-track-directory (legacy-tracks/sibling-directory path))}))))

(defn- read-local-checkpoint [store-directory file]
  {:source (read-checkpoint-source file)
   :sidecar-directory (or store-directory (legacy-tracks/sibling-directory file))})

(defn- capture-checkpoint-identity [runtime expected]
  (let [identity (show-identity (:model @(:state runtime)))]
    (when (and expected (not= (assoc identity :runtime-id (:id runtime)) expected))
      (throw (ex-info "Checkpoint operation belongs to a previous show session" {:code :stale-checkpoint-session})))
    identity))

(defn- legacy-details [runtime]
  (let [{:keys [id path]} (:show-folder runtime)]
    (cond-> {} id (assoc :folder-id id) path (assoc :folder path))))

(def ^:private legacy-kinds (set (keys recovery/legacy-kinds)))

(defn- import-checkpoint! [runtime show-id epoch {:keys [source sidecar-directory timeline-restore?]} receipt-id]
  (enqueue! runtime :import {:runtime-id (:id runtime) :expected-epoch epoch
                             :expected-source-show-id show-id :source source}
            nil
            (cond-> {:sidecar-directory sidecar-directory}
              timeline-restore? (assoc :timeline-restore? true)
              receipt-id (assoc :checkpoint-request {:id receipt-id
                                                     :identity {:runtime-id (:id runtime) :show-id show-id :epoch epoch}}))))

(defn- load-legacy!
  "Restore a checkpoint from before the update while holding it, so no other
  window can apply or dismiss it meanwhile. Once the restore is accepted the
  SHA-256 of the restored bytes is recorded and no folder offers it again; a
  refused restore releases it, still offered. The reply carries
  :legacy-resolution-error when the record could not be written."
  [runtime owner show-id epoch kind receipt-id]
  (let [reservation (recovery/reserve-legacy! owner show-id)]
    (try
      (let [^java.io.File file (recovery/latest-file owner show-id kind)]
        (when-not file
          (throw (ex-info "Show checkpoint is unavailable" {:kind kind :show-id show-id})))
        (let [checkpoint (read-local-checkpoint (:legacy-signal-track-directory owner) file)
              reply (import-checkpoint! runtime show-id epoch checkpoint receipt-id)
              details (assoc (legacy-details runtime) :kind kind :file (.getName file)
                             :sha256 (recovery/source-hash (:source checkpoint)))
              result (promise)]
          (future
            (let [ack @reply]
              (deliver result
                       (if (= :accepted (:status ack))
                         (try (recovery/finish-legacy! owner reservation :applied details)
                              ack
                              (catch Exception error
                                (assoc ack :legacy-resolution-error (ex-message error))))
                         (do ((:release! reservation)) ack)))))
          result))
      (catch Throwable error
        ((:release! reservation))
        (throw error)))))

(defn load-latest-show!
  "Load the active show's latest :recovery, :named, or prior-session checkpoint.
  In a Mac show folder, :legacy and :legacy-prior load the working or prior
  checkpoint frozen from before per-folder recovery and, once the restore is
  accepted, stop offering both to every folder (their files stay). Another
  window applying or dismissing them at the same time is refused. A remote
  caller can supply the exact runtime/show/epoch it received in status and a
  receipt ID for the committed result stream."
  ([runtime kind] (load-latest-show! runtime kind nil))
  ([runtime kind expected] (load-latest-show! runtime kind expected nil))
  ([runtime kind expected receipt-id]
   (require-off-owner-import! runtime)
   (let [{:keys [show-id epoch]} (capture-checkpoint-identity runtime expected)
         owner (some-> (:recovery runtime) deref)]
     (if (and owner (contains? legacy-kinds kind))
       (load-legacy! runtime owner show-id epoch kind receipt-id)
       (let [read! (partial read-local-checkpoint
                            (when-not (= :named kind) (:legacy-signal-track-directory owner)))
             checkpoint (when owner
                          (if (= :prior kind)
                            (recovery/read-prior owner show-id read!)
                            (some-> (recovery/latest-file owner show-id kind) read!)))]
         (when-not checkpoint (throw (ex-info "Show checkpoint is unavailable" {:kind kind :show-id show-id})))
         (import-checkpoint! runtime show-id epoch checkpoint receipt-id))))))

(defn load-timeline-checkpoint!
  "Restore an exact retained snapshot and its committed edit tree. The normal
  import validation and epoch fence apply. Saved audio and sync requests stay
  stopped. A live sink receives newly rendered frames from the restored model.
  See recovery-status for retained IDs and identity."
  ([runtime id] (load-timeline-checkpoint! runtime id nil nil))
  ([runtime id expected receipt-id]
   (require-off-owner-import! runtime)
   (let [{:keys [show-id epoch]} (capture-checkpoint-identity runtime expected)
         owner (some-> (:recovery runtime) deref)
         selected (when owner
                    (recovery/read-selected-source #(recovery/timeline-file owner show-id id) [show-id id]))]
     (when-not selected
       (throw (ex-info "That timeline checkpoint is unavailable. Refresh to see retained snapshots."
                       {:code :timeline-unavailable})))
     (import-checkpoint! runtime show-id epoch (assoc selected :timeline-restore? true) receipt-id))))

(defn dismiss-legacy-recovery!
  "Stop offering the checkpoints from before per-folder recovery to this and
  every other Mac show folder, without applying them. Their files stay.
  Returns true when they were offered and are now dismissed, false when none
  was offered or they were already resolved. Refused on a stopped show and
  while another window is restoring them."
  ([runtime] (dismiss-legacy-recovery! runtime nil))
  ([runtime expected]
   (let [{:keys [show-id]} (capture-checkpoint-identity runtime expected)]
     (when-not @(:running runtime)
       (throw (ex-info "Show stopped" {:code :show-stopped})))
     (boolean
       (when-let [owner (some-> (:recovery runtime) deref)]
         (recovery/dismiss-legacy! owner show-id (legacy-details runtime)))))))

(defn discard-prior-recovery!
  "Dismiss the active show's prior-session checkpoint. Working and named saves
  keep their files. Returns true when the dismissal was published."
  ([runtime] (discard-prior-recovery! runtime nil))
  ([runtime expected]
   (let [captured (capture-checkpoint-identity runtime expected)]
     (boolean
       (when-let [owner (some-> (:recovery runtime) deref)]
         (recovery/discard-prior! owner (:show-id captured) (partial publish-checkpoint! runtime captured)))))))

(defn activate-recovery!
  "Admit background checkpoints once the configured startup has settled."
  [runtime]
  (some-> (:recovery runtime) deref recovery/activate!))

(defn rdm-action!
  "Explicit, independently owned RDM service. Status never touches a device."
  [runtime operation payload]
  (if (= :status operation)
    (assoc (rdm/status (:rdm runtime)) :runtime-id (:id runtime)
           :epoch (get-in @(:state runtime) [:model :epoch]))
    (let [identity (locking (:lock runtime)
                     (let [epoch (get-in @(:state runtime) [:model :epoch])]
                       (when-not (and @(:running runtime)
                                      (= (:runtime-id payload) (:id runtime))
                                      (= (:expected-epoch payload) epoch))
                         (throw (ex-info "RDM action belongs to a previous show session" {})))
                       {:runtime-id (:id runtime) :expected-epoch epoch}))]
      (case operation
        :connect (do (require-devices! runtime :rdm-connect)
                     (rdm/connect! (:rdm runtime) (:config payload {}) identity))
        :disconnect (rdm/disconnect-session! (:rdm runtime) (:session-id payload))
        :cancel (rdm/cancel! (:rdm runtime) (:job-id payload))
        (:associate :unassociate :adopt)
        (deref (submit! runtime :rdm-update (merge payload identity {:operation operation})) 5000 {:status :pending})
        (:discover :read :command) (rdm/submit! (:rdm runtime) operation payload)
        (throw (ex-info "Unknown RDM action" {:operation operation}))))))

(defn fixture-action!
  "Fixture library operations; publication and patching join the owner queue."
  [runtime operation payload]
  (let [manager (connections/fixtures (:connections runtime))
        identity {:expected-epoch (get-in @(:state runtime) [:model :epoch])}
        payload (merge identity payload)]
    (case operation
      :snapshot (fixture-service/snapshot manager)
      :search (fixture-service/search! manager payload)
      :refresh (fixture-service/refresh! manager payload)
      :fetch (fixture-service/fetch! manager payload)
      :import (let [result (fixture-service/import! manager payload)]
                (assoc result :source (some-> (or (:definition result) (:candidate result)) pr-str)))
      :publish (let [definition (if (:source payload) (data/read-edn (:source payload))
                                    (:definition payload))]
                 (deref (submit! runtime :definition
                                  (merge (select-keys payload [:expected-epoch :runtime-id :expected-version])
                                         {:kind :fixtures :definition definition}))
                        5000 {:status :pending :message "Publication remains queued"}))
      :patch (deref (submit! runtime :fixture-patch payload)
                    5000 (cond-> {:status :pending :message "Patch remains queued"}
                           (string? (:receipt-id payload)) (assoc :receipt-id (:receipt-id payload))))
      ;; Read-only aim calibration against the committed rig plus draft
      ;; overrides (#226). Live test aims use :surface-aim.
      :aim-check (let [rig (get-in @(:state runtime) [:model :rig])]
                   (aim-calibration/check (aim-calibration/fixture rig payload) (:point payload)))
      :aim-fit (let [rig (get-in @(:state runtime) [:model :rig])]
                 (aim-calibration/fit (aim-calibration/fixture rig payload) (:samples payload) (:axis-verified? payload)))
      (throw (ex-info "Unknown fixture operation" {:operation operation})))))

(defn- session-operation!
  "Admit short resource operations in the same transaction as restore. Device
  startup creates owned workers here; blocking shutdown is returned as work."
  [runtime payload operation!]
  (locking (:lock runtime)
    (let [epoch (get-in @(:state runtime) [:model :epoch])]
      (when-not (and @(:running runtime)
                     (or (nil? (:expected-epoch payload)) (= epoch (:expected-epoch payload)))
                     (or (nil? (:runtime-id payload)) (= (:id runtime) (:runtime-id payload))))
        (throw (ex-info "Connection operation belongs to a previous show session" {})))
      (operation! (dissoc payload :runtime-id :expected-epoch)))))

(defn audio-action! [runtime operation payload]
  (case operation
    :status (assoc (audio/status (connections/audio (:connections runtime)))
                   :received-event-count (get-in @(:state runtime) [:model :variables :audio :event-count] 0))
    :inputs (audio/list-inputs (connections/audio (:connections runtime)))
    :return-mixers (duplex/mixers)
    :return-status (duplex/status (:audio-returns runtime))
    :return-start (session-operation! runtime payload
                    (fn [_] (require-devices! runtime :audio-return-start)
                      (duplex/start! (:audio-returns runtime) (:model @(:state runtime))
                                           #(get @(:state runtime) :model) #(now-ms runtime)
                                           (:open-audio-returns! runtime))))
    :return-stop (let [manager (:audio-returns runtime)
                       id (session-operation! runtime payload (fn [_] (:session (duplex/status manager))))]
                   (duplex/stop! manager id))
    :start (session-operation! runtime payload
                               (fn [config]
                                 (require-devices! runtime :audio-start)
                                 (connections/start-audio! (:connections runtime) config (audio-callbacks runtime))
                                 (audio/status (connections/audio (:connections runtime)))))
    :stop (let [shutdown! (session-operation! runtime payload
                             (fn [_] (connections/admit-audio-stop! (:connections runtime))))]
            (shutdown!))
    (throw (ex-info "Unknown audio operation" {:operation operation}))))

(defn- capture-download-id [runtime {:keys [epoch id]}]
  (str (:id runtime) "." epoch "." id))

(defn- capture-details [{:keys [id phrase layout summary]}]
  (or summary
      (let [bpb (get-in phrase [:meter :beats-per-bar] 4)]
        {:capture-id id :length-beats (double (:length-beats phrase)) :bars (long (/ (:length-beats phrase) bpb))
         :start-beat (some-> (get-in phrase [:source :start-beat]) double)
         :notes (count (:notes phrase)) :cues (vec (distinct (map :cue-id (:notes phrase))))
         :lane-points (reduce + 0 (map (comp count :points) (:lanes phrase)))
         :unassigned (:unassigned layout)})))

(defn- capture-summary [runtime entry]
  (assoc (capture-details entry) :download-id (capture-download-id runtime entry)))

(declare live-capture-setup! live-capture-send! live-capture-focus!)

(defn- capture-live-status
  [{:keys [desired setup player inbox inbox-dropped unbound-dropped playback binding stale]} surface-mode companion? connected?]
  (let [bound? (boolean (and connected? binding (seq (:track-channels player))))]
    {:desired (when desired (select-keys desired [:route :tracks]))
     :setup setup
     :playback (cond-> (assoc playback :bound? bound?
                              :tracks (if bound? (count (:track-channels player)) 0)
                              :running (count (filter :instance-id (:runs player)))
                              :pending (count (remove #(or (:instance-id %) (:ended? %)) (:runs player)))
                              :queued (count (remove (comp #{::release} :type) inbox)) :dropped inbox-dropped
                              :unbound-dropped unbound-dropped
                              :surface-mode surface-mode
                              ;; The companion forwards capture-clip playback in Live mode
                              ;; too, while its status shows it knows the bound host.
                              :live-mode-return? (boolean (and bound? (= :live surface-mode) (true? companion?)))
                              :companion-host? companion?)
                 stale (assoc :stale stale))}))

(defn- capture-entry [state field epoch]
  (let [entry (get state field)]
    (when (= epoch (:epoch entry)) entry)))

(defn- capture-readout [runtime state]
  (let [manager (connections/sync (:connections runtime))]
    {:enabled? true
     :live (capture-live-status state (get-in (sync/export-state manager) [:config :live :mode])
                               (capture-forwarding? runtime) (live-sync/capture-return-connected? manager))}))

(defn- capture-receipts [runtime {:keys [last sent focus]}]
  {:last (when last {:epoch (:epoch last) :result (capture-summary runtime last)})
   :sent sent :focus focus})

(defn- capture-receipts-at-epoch [readout receipts epoch]
  (-> readout
      (assoc :last (:result (capture-entry receipts :last epoch)))
      (assoc-in [:live :sent] (:result (capture-entry receipts :sent epoch)))
      (assoc-in [:live :focus] (:result (capture-entry receipts :focus epoch)))))

(defn capture-projection-at-commit
  "Freeze the Live readout and filter Capture receipts by the committed epoch."
  [runtime]
  (let [state (some-> (:phrase-capture runtime) deref)]
    (when (:enabled? state)
      (let [readout (capture-readout runtime state)
            receipts (capture-receipts runtime state)]
        (fn [committed]
          (capture-receipts-at-epoch readout receipts (get-in committed [:model :epoch])))))))

(defn capture-projection
  "Return the same Capture readout that Studio projects for the current show."
  [runtime]
  (when-let [project (capture-projection-at-commit runtime)]
    (project @(:state runtime))))

(defn observe-capture-status!
  "Invalidate an interested status reader when a visible capture field changes.
  The callback only wakes the reader; projection runs off the capture owner."
  [runtime invalidate!]
  (when-let [state (:phrase-capture runtime)]
    (let [key (Object.)
          fields [:enabled? :last :desired :setup :sent :focus :player :inbox
                  :inbox-dropped :unbound-dropped :playback :binding :stale]]
      (add-watch state key
        (fn [_ _ before after]
          (when (some #(not (identical? (get before %) (get after %))) fields)
            (try (invalidate!)
                 (catch Throwable error
                   (observer-error! runtime :capture-status-observer-error error))))))
      (fn [] (remove-watch state key)))))

(defn- current-capture-state! [state generation]
  (let [snapshot @state]
    (when-not (identical? generation (:generation snapshot))
      (throw (ex-info "The show changed during Live capture"
                      {:http/status 409 :reason :show-replaced})))
    snapshot))

(defn- capture-show-changed []
  (ex-info "The show changed. Capture again." {:http/status 409 :reason :show-replaced}))

(defn- stale-capture-session []
  (ex-info "Capture belongs to a previous show session" {:code :stale-show-session :http/status 409}))

(defn- require-take-epoch! [expected actual]
  (when-not (= expected actual)
    (throw (capture-show-changed))))

(defn- capture-operation [runtime state stale-error]
  (let [epoch (get-in @(:state runtime) [:model :epoch])
        generation (:generation @state)]
    {:epoch epoch :generation generation :stale-error stale-error
     :current? #(and @(:running runtime)
                     (= epoch (get-in @(:state runtime) [:model :epoch]))
                     (identical? generation (:generation @state)))}))

(defn- require-current-capture! [{:keys [current? stale-error]}]
  (when-not (current?) (throw (stale-error))))

(defn- capture-outcome [runtime entry]
  (if entry
    (assoc (capture-summary runtime entry) :status :captured :phrase (:phrase entry))
    {:status :empty :message "Nothing ran in the captured bars"}))

(defn last-capture-at-commit
  "Freeze the latest take for the Studio status worker. An outcome from a
  retired show epoch cannot become the new show's downloadable take."
  [runtime]
  (let [entry (some-> (:phrase-capture runtime) deref :last)
        epoch (:epoch entry)
        summary (when entry (capture-summary runtime entry))]
    (fn [committed]
      (when (= epoch (get-in committed [:model :epoch])) summary))))

(defn observe-last-capture!
  "Notify status consumers only when the saved take changes."
  [runtime invalidate!]
  (let [state (:phrase-capture runtime)
        key (Object.)]
    (add-watch state key (fn [_ _ before after]
                           (when-not (identical? (:last before) (:last after))
                             (invalidate!))))
    #(remove-watch state key)))

(defn- require-capture-session! [runtime {:keys [runtime-id expected-epoch]}]
  (let [{:keys [epoch] :as model} (:model @(:state runtime))]
    (when-not (and @(:running runtime)
                   (or (nil? runtime-id) (= runtime-id (:id runtime)))
                   (or (nil? expected-epoch) (= expected-epoch epoch)))
      (throw (stale-capture-session)))
    model))

(defn- save-capture! [runtime state {:keys [epoch] :as session} registry phrase]
  (let [targets (phrase-clip/phrase-targets phrase)]
    (loop []
      (let [previous-layout (:layout @state)
            layout (phrase-clip/allocate-layout previous-layout registry targets)
            take {:epoch epoch :phrase phrase :layout layout}
            summary (capture-details take)
            ;; Restore uses this same lock order. Playback submits its commands
            ;; after releasing the player lock.
            entry (locking (:lock runtime)
                    (require-current-capture! session)
                    (locking (:player-lock @state)
                      (let [{:keys [captures player] current-layout :layout} @state]
                        (when (identical? previous-layout current-layout)
                          (let [id (inc captures)
                                entry (assoc take :id id :summary (assoc summary :capture-id id))
                                player (when player (phrase-clip/rebind-player player layout (:track-channels player)))]
                            (swap! state #(cond-> (assoc % :layout layout :captures id :last entry)
                                           player (assoc :player player)))
                            entry)))))]
        ;; A concurrent capture or setup can change the layout during allocation.
        (if entry entry (recur))))))

(defn- capture-phrase-entry! [runtime state {:keys [epoch] :as session} {:keys [bars end-beat] :as options}]
  (let [[registry buffer]
        (locking (:lock runtime)
          (require-current-capture! session)
          [(get-in @(:state runtime) [:model :registry]) (:buffer @state)])
        _ (when (and bars (> bars (:bars buffer)))
            (throw (ex-info (str "Capture takes 1-" (:bars buffer) " bars and a non-negative end beat")
                            {:bars bars :end-beat end-beat :http/status 400})))
        ;; A show can commit before the first observer fold of the new epoch.
        phrase (when (= epoch (:epoch buffer)) (phrase-capture/capture buffer options))]
    (if (seq (:notes phrase))
      (save-capture! runtime state session registry phrase)
      (locking (:lock runtime)
        (require-current-capture! session)))))

(defn- saved-capture! [runtime state epoch download-id]
  (let [take (capture-entry @state :last epoch)]
    (when (and download-id (or (nil? take) (not= download-id (capture-download-id runtime take))))
      (throw (ex-info "The displayed capture is no longer available"
                      {:http/status 409 :code :capture-superseded})))
    (or take (throw (ex-info "Capture a phrase first" {:http/status 409})))))

(defn- capture-midi-file [runtime state download-id]
  (let [{:keys [id phrase layout]} (locking (:lock runtime)
                                     (let [{:keys [epoch]} (require-capture-session! runtime {})]
                                       (saved-capture! runtime state epoch download-id)))
        channel (:channel layout)
        clip (get (phrase-clip/phrase->clips phrase layout) channel)]
    {:filename (str "tolglow-capture-" id ".mid")
     :bytes (phrase-clip/clip->smf clip channel {:bpm (or (get-in phrase [:source :bpm]) 120)})}))

(defn capture-action!
  "Retrospective Capture (#671) and capture to Live (#680) for the REPL,
  Studio and the Push Capture button: one validated command
  (live-capture/validate-command). The runtime folds every committed owner
  cycle into a bounded buffer (create-runtime option :phrase-capture,
  default 8 bars; false disables).
    :status  {} -> buffer size, running activations, per-cycle cost, last
                capture and :live (capture tracks, last setup, last send and
                focus, playback decoder)
    :capture {:bars :end-beat} -> capture the last bars as a phrase, extend
                the MIDI layout and keep it as the last capture
    :smf     {:download-id optional} -> {:filename :bytes} Standard MIDI File of the last capture
                on the layout's cue channel (cue notes and lanes share it by
                default)
    :setup   {} -> create or repair the capture tracks in Live (idempotent,
                verified by read-back) and bind the playback decoder to them
    :send    {:bars :end-beat :capture? :download-id :name :slot-index :focus? :handoff?}
                -> capture (unless :capture? false, which sends the last
                capture), set up, write one clip per capture track and,
                unless :focus? false, focus the first clip as :focus does
    :focus   {:clip-id :handoff?} -> select the clip (default the first one
                last sent) and open Live's Clip View; with :handoff? true the
                bridge first hands the surface to Live and waits for the
                companion's receipt
  Pass the displayed :download-id to :smf or to :send with :capture? false
  to reject superseded takes before MIDI encoding or any writes.
  :setup, :send and :focus go through the running Live bridge
  (live-bridge-connection) and return Live's receipts. If the show changes
  during a send, its caller still receives the results of admitted writes.
  Studio supplies :runtime-id and :expected-epoch with all four writes.
  The layout and capture tracks are saved with the show
  ([:integrations :live-capture]) and restored when a show is loaded."
  [runtime operation payload]
  (settle-observers! runtime)
  (let [[operation payload] (live-capture/validate-command operation payload)
        state (:phrase-capture runtime)]
    (when-not (some-> state deref :enabled?)
      (throw (ex-info "Phrase capture is disabled for this show" {:operation operation :http/status 409})))
    (case operation
      :status (let [{:keys [buffer cost captures] :as s} @state
                    epoch (get-in @(:state runtime) [:model :epoch])
                    n (max 1 (:samples cost))]
                (assoc (capture-receipts-at-epoch (capture-readout runtime s) (capture-receipts runtime s) epoch)
                       :bars (:bars buffer) :grid-beats (double (:grid-beats buffer))
                       :retained-events (count (:events buffer)) :running (count (:open buffer))
                       :latest-beat (:last-beat buffer)
                       :cost {:cycles (:samples cost) :mean-us (/ (:total-ns cost) n 1000.0)
                              :max-us (/ (:max-ns cost) 1000.0) :last-us (/ (:last-ns cost) 1000.0)}
                       :captures captures))
      :smf (capture-midi-file runtime state (:download-id payload))
      (:capture :setup :send :focus)
      (let [{:keys [current?] :as session}
            (locking (:lock runtime)
              (let [{:keys [epoch]} (require-capture-session! runtime payload)
                    session (capture-operation runtime state (if (= :capture operation)
                                                               stale-capture-session
                                                               capture-show-changed))]
                (cond-> session
                  (and (= :send operation) (false? (:capture? payload)))
                  (assoc :take (saved-capture! runtime state epoch (:download-id payload))))))]
        (if (= :capture operation)
          (capture-outcome runtime (capture-phrase-entry! runtime state session (select-keys payload [:bars :end-beat])))
          (let [conn (live-bridge-connection runtime #(locking (:lock runtime) (current?)))]
            (case operation
              :setup (live-capture-setup! runtime conn session)
              :send (live-capture-send! runtime conn payload session)
              :focus (live-capture-focus! runtime conn payload session))))))))

(defn capture-phrase!
  "Capture the last bars from the REPL; returns the summary with :phrase.
  Studio's Capture button runs the same operation."
  ([runtime] (capture-phrase! runtime {}))
  ([runtime options] (capture-action! runtime :capture options)))

(defn- base-layout [runtime layout]
  (if (:layout/version layout)
    layout
    (phrase-clip/allocate-layout layout (get-in @(:state runtime) [:model :registry]) {})))

(defn- bind-capture-player
  "Update the decoder only when the companion inspected the Set. Release
  old runs when a bound track disappears, in order with pending playback."
  [state layout verdict]
  (if-not (:set verdict)
    state
    (let [tracks (live-connection/track-channels verdict)
          names (into {} (keep (fn [{:keys [track-id name]}]
                                 (when (contains? tracks track-id) [track-id name])))
                      (get-in verdict [:set :tracks]))
          player (:player state)
          dropped? (some #(not (contains? tracks %)) (keys (get-in state [:binding :tracks])))]
      (cond-> (assoc state
                     :player (if player
                               (phrase-clip/rebind-player player layout tracks)
                               (phrase-clip/player layout {:adapter :live-capture-clip} tracks))
                     :binding (when (seq tracks) {:tracks tracks :names names
                                                  :companion-session-id (live-connection/companion-session-id (:set verdict))})
                     :stale nil)
        (and player dropped?) (enqueue-capture {:type ::release :reason :tracks-dropped})))))

(defn- apply-capture-setup [state initial-layout desired verdict]
  ;; A capture can allocate new pitches and controllers while setup waits
  ;; for the companion. Publish the track binding with those same addresses.
  (let [latest (:layout state)
        layout (if (:layout/version latest) latest initial-layout)]
    (-> state
        (assoc :layout layout :desired desired :setup (live-capture/setup-summary verdict))
        (bind-capture-player layout verdict))))

(defn- live-track-conflict [track-name track-id]
  (cond-> {:code :capture-run-track-conflict :name track-name
           :message (str "Live track " (pr-str track-name) " is shared by Capture and Live runs. "
                         "Choose a separate track and a distinct name for Capture.")}
    track-id (assoc :track-id track-id)))

(defn- capture-setup-conflict [{:keys [record mirror]} desired inspected]
  (let [session (live-connection/companion-session-id inspected)
        run-session (:companion-session-id mirror)
        same-session? (and session (= session run-session))
        run-ids (when same-session? (set (vals (:tracks mirror))))
        run-names (when (or same-session? (nil? run-session) (nil? session))
                    (live-runs/lane-track-names record))]
    (some (fn [{:keys [name host?]}]
            (let [owned (some (fn [{track-name :name :keys [track-id companion? kind] :as track}]
                                (when (and (= :midi kind) (contains? run-ids track-id)
                                           (if host? companion? (and (= track-name name) (not companion?))))
                                  track))
                              (:tracks inspected))]
              (when (or owned (contains? run-names name))
                (live-track-conflict (or (:name owned) name) (:track-id owned)))))
          (:tracks desired))))

(defn- capture-setup-verdict!
  "Set the capture tracks up through conn, bind the playback decoder and
  return the full verdict. Serialized with sends; IO never runs under the
  player lock."
  [runtime conn session]
  (let [state (:phrase-capture runtime)
        runs (:live-runs runtime)
        io-lock (or (:device-io-lock @runs) state)]
    (locking state
      (locking io-lock
        (require-current-capture! session)
        (let [{:keys [layout desired]} @state
              layout (base-layout runtime layout)
              live (get-in (sync/export-state (connections/sync (:connections runtime))) [:config :live])
              desired (live-capture/desired layout desired {:port (:feed-port live)})
              verdict (live-capture/setup! conn desired #(capture-setup-conflict @runs desired %))]
          (locking (:lock runtime)
            (require-current-capture! session)
            (locking (:player-lock @state)
              (swap! state apply-capture-setup layout desired verdict)))
          verdict)))))

(defn- live-capture-setup! [runtime conn session]
  (live-capture/setup-summary (capture-setup-verdict! runtime conn session)))

(defn- publish-capture-receipt! [state field {:keys [epoch current?]} result]
  (locking (:player-lock @state)
    (when (current?)
      (swap! state assoc field {:epoch epoch :result result}))))

(defn- capture-handoff! [runtime {:keys [epoch current?]}]
  (let [manager (connections/sync (:connections runtime))
        request-id (str "capture-handoff-" (UUID/randomUUID))
        refusal (locking (:lock runtime)
                  (cond
                    (not (current?)) :show-replaced
                    (not (live-sync/bridge-connected? manager)) :not-connected
                    (not (live-sync/handoff! manager :live (sync-envelope runtime epoch) request-id)) :not-sent))
        wait-ms (+ 1000 (* 4 (get-in (sync/export-state manager) [:config :live :timeout-ms] 2000)))]
    (if refusal
      {:status :rejected :code refusal}
      (let [deadline (+ (System/currentTimeMillis) wait-ms)]
        (loop []
          (if-let [r (live-sync/handoff-receipt manager request-id)]
            (let [code (or (:code r) (get-in r [:error :code]))]
              (cond-> {:status (:status r)} code (assoc :code (if (string? code) (keyword code) code))))
            (if (< (System/currentTimeMillis) deadline)
              (do (Thread/sleep 10) (recur))
              {:status :indeterminate :code :no-receipt})))))))

(defn- live-capture-focus!
  "Select a captured clip and open Live's Clip View, after an acknowledged
  surface handoff when :handoff? is true. Every outcome is reported."
  [runtime conn {:keys [clip-id handoff?]} {:keys [epoch current?] :as session}]
  (let [state (:phrase-capture runtime)
        clip-id (or clip-id (get-in (capture-entry @state :sent epoch) [:result :clips 0 :clip-id])
                    (throw (ex-info "Send a capture to Live first, or name a clip" {:http/status 409})))
        handoff (when (and handoff? (current?)) (capture-handoff! runtime session))
        result (cond
                 (and handoff (not= :executed (:status handoff)))
                 {:status (:status handoff) :code (or (:code handoff) :handoff-failed) :clip-id clip-id}
                 (not (current?)) {:status :rejected :code :show-replaced :clip-id clip-id}
                 :else (live-capture/show-clip! conn clip-id))
        result (cond-> result (and handoff (not= :show-replaced (:code handoff))) (assoc :handoff handoff))]
    (publish-capture-receipt! state :focus session result)
    result))

(defn- live-capture-send!
  "The Capture command's send to Live: capture (unless :capture? false), set
  up, write the phrase as one clip per capture track and focus it."
  [runtime conn {:keys [capture? focus? handoff?] :as options} {:keys [epoch generation current?] :as session}]
  (let [state (:phrase-capture runtime)]
    (locking state
      (require-current-capture! session)
      (let [fresh? (not (false? capture?))
            take (if fresh?
                   (do (settle-observers! runtime)
                       (capture-phrase-entry! runtime state session (select-keys options [:bars :end-beat])))
                   (:take session))]
        (cond
          (and fresh? (nil? take)) (assoc (capture-outcome runtime nil) :live {:status :nothing-to-send})
          (nil? take) (throw (ex-info "Capture a phrase first" {:http/status 409}))
          :else
          (let [{:keys [id epoch phrase]} take
                summary (assoc (capture-summary runtime take) :status :captured)
                verdict (capture-setup-verdict! runtime conn session)
                setup (live-capture/setup-summary verdict)
                ;; Later captures only add addresses, so the current layout
                ;; encodes this phrase exactly as its own did.
                layout (:layout (current-capture-state! state generation))
                _ (require-take-epoch! epoch (get-in @(:state runtime) [:model :epoch]))
                written (if (:ready? verdict)
                          (live-capture/write! conn verdict phrase layout
                                               {:name (or (:name options) (str "Tolglow capture " id))
                                                :slot-index (:slot-index options)})
                          {:status :not-ready :clips [] :partial-clips []})
                _ (when (and (= :rejected (:status written)) (= :show-replaced (:code written)))
                    (throw (capture-show-changed)))
                sent (assoc written :capture-id id)
                _ (publish-capture-receipt! state :sent session sent)
                clip-id (get-in written [:clips 0 :clip-id])
                focus (when (and (not (false? focus?)) clip-id)
                        (live-capture-focus! runtime conn {:clip-id clip-id :handoff? handoff?} session))]
            (assoc summary :live (cond-> (assoc sent :setup setup)
                                   (and (not (current?)) (nil? (:code sent))) (assoc :code :show-replaced)
                                   focus (assoc :focus focus)))))))))

(defn setup-live-capture!
  "Create or repair the capture tracks in Live through the running Live
  bridge and bind the playback decoder (Studio's Set up capture tracks)."
  [runtime]
  (capture-action! runtime :setup {}))

(defn send-capture!
  "Capture the last bars and send them to Live as clips, then focus the
  first (Studio's Send to Live). options as capture-action! :send. The Push
  Capture button runs :capture today; sending to Live from Push, with
  {:handoff? true}, is tracked in #706."
  ([runtime] (send-capture! runtime {}))
  ([runtime options] (capture-action! runtime :send options)))

(defn focus-capture!
  "Select the last sent capture clip (or :clip-id) and open Live's Clip
  View; :handoff? true hands the surface to Live first."
  ([runtime] (focus-capture! runtime {}))
  ([runtime options] (capture-action! runtime :focus options)))

(defn- live-runs-state [runtime operation]
  (settle-observers! runtime)
  (let [state (:live-runs runtime)]
    (when-not (and state (:enabled? @state))
      (throw (ex-info "The run record is disabled for this show" {:operation operation})))
    state))

(defn watch-run-take!
  "Watch the completion of a fresh run launch without pinning its full take
  in the bounded run record. Returns its epoch, completion promise and a
  release function. Register outside the owner lock before submitting the launch."
  [runtime launch-command-id]
  (let [state (live-runs-state runtime :watch-take)]
    (locking (:lock runtime)
      (when-not @(:running runtime) (throw (ex-info "Show stopped" {})))
      (let [fresh (atom {})
            watches (or (:take-watches @state) (:take-watches (swap! state update :take-watches #(or % fresh))))
            epoch (get-in @(:state runtime) [:model :epoch])
            watch-key [epoch launch-command-id]
            watch {:completion (promise) :instance (volatile! nil)}
            [before after] (swap-vals! watches (fn [entries]
                                                (if (or (contains? entries watch-key)
                                                        (>= (count entries) signal-tracks/max-stored-recordings))
                                                  entries
                                                  (assoc entries watch-key watch))))]
        (when (identical? before after)
          (throw (ex-info "A run take watch is already armed or the watch limit is full"
                          {:signal-tracks/error :run-watch-unavailable :launch-command-id launch-command-id})))
        {:epoch epoch :completion (:completion watch)
         :release! (fn [] (swap! watches #(if (identical? watch (get % watch-key)) (dissoc % watch-key) %)))}))))

(declare sync-live-runs! live-parameter-devices)

(defn live-runs-action!
  "The run record (#683) for the REPL and Studio. The runtime folds every
  committed owner cycle into it (create-runtime option :live-runs; false
  disables): one channel per launched cue, one take per activation, lanes for
  overlapping runs and the manual effect-group tree.
    :status -> live-runs/projection with the last Live sync, plus fold cost;
               payload {:limit n} lists the newest n takes (default 256)
    :parameter-devices -> live-parameter-devices (#625)
    :sync   -> sync-live-runs! over the running Live bridge, as Studio's
               Sync to Live runs it; payload {:groups? false} skips groups
  From the REPL, sync-live-runs! also takes any companion connection."
  [runtime operation payload]
  (let [state (live-runs-state runtime operation)]
    (case operation
      :status (let [{:keys [record mirror cost]} @state
                    n (max 1 (:samples cost))
                    limit (some-> (:limit payload) str parse-long)]
                (when (and (:limit payload) (not (and limit (<= 1 limit 4096))))
                  (throw (ex-info "limit takes 1-4096" {:limit (:limit payload)})))
                (assoc (live-runs/projection record mirror (cond-> {} limit (assoc :limit limit)))
                       :playback-events {:queued (count (:inbox @state)) :dropped (:inbox-dropped @state 0)}
                       :cost {:cycles (:samples cost) :mean-us (/ (:total-ns cost) n 1000.0)
                              :max-us (/ (:max-ns cost) 1000.0)}))
      :parameter-devices (live-parameter-devices runtime)
      ;; Studio's Sync to Live: the same sync-live-runs! over the Live bridge.
      :sync (-> (sync-live-runs! runtime (live-bridge-connection runtime) (select-keys payload [:groups?]))
                (dissoc :set)
                (update :tracks #(mapv (fn [[[_ cue-id lane] track-id]] {:cue-id cue-id :lane lane :track-id track-id}) %))
                (update :groups #(mapv (fn [[[_ group-id] track-id]] {:group-id group-id :track-id track-id}) %))
                (update :parameter-devices #(mapv (fn [[[cue-id lane] st]] (assoc (dissoc st :devices) :cue-id cue-id :lane lane)) %)))
      (throw (ex-info "Unknown run record operation" {:operation operation})))))

(defn live-runs
  "What ran, as Studio's Live runs panel shows it (see live-runs-action!)."
  [runtime]
  (live-runs-action! runtime :status {}))

(defn live-runs-record
  "The run record itself: exact beats, every take's launch values and moves."
  [runtime]
  (:record @(live-runs-state runtime :record)))

(declare live-bridge-connection)

(defn- require-live-device-layout-session! [state session]
  (when-not (identical? session (:device-layout-session @state))
    (throw (ex-info "Show was restored during Live run sync" {:code :stale-show :http/status 409}))))

(defn- require-run-tracks! [runtime record inspected]
  (let [{:keys [desired binding]} (some-> runtime :phrase-capture deref)
        run-names (live-runs/lane-track-names record)
        session (live-connection/companion-session-id inspected)
        capture-session (:companion-session-id binding)
        same-session? (and session (= session capture-session))
        capture-ids (cond-> #{}
                      same-session? (into (keys (:tracks binding)))
                      (:capture-host inspected) (conj (:capture-host inspected)))
        owned (some (fn [{:keys [name track-id kind] :as track}]
                      (when (and (= :midi kind) (contains? run-names name) (contains? capture-ids track-id))
                        track))
                    (:tracks inspected))
        name (or (:name owned)
                 (when (or same-session? (nil? capture-session) (nil? session))
                   (some run-names (map :name (:tracks desired)))))]
    (when name
      (let [problem (live-track-conflict name (:track-id owned))]
        (throw (ex-info (:message problem) (assoc problem :http/status 409)))))))

(defn- sync-live-runs-in-session! [runtime state session conn options]
  (let [check-current! #(require-live-device-layout-session! state session)
        [initial initial-model] (locking (:player-lock @state)
                                  (check-current!)
                                  [@state (:model @(:state runtime))])
        layouts (get-in (device-layouts initial initial-model) [:devices :layouts])
        unseeded? (some #(when-let [layout (get layouts %)] (not (:seeded? layout)))
                        (get-in initial [:record :channel-order]))
        ;; A channel without an established layout can still recover slots
        ;; from an existing Set, including when restoring an older show file.
        before (when unseeded?
                 (let [r (live-connection/request! conn :inspect-set {})]
                   (when (= :executed (:status r)) (:result r))))
        _ (when before (require-run-tracks! runtime (:record initial) before))
        [model catalog record devices] (locking (:player-lock @state)
                                         (check-current!)
                                         (let [model (:model @(:state runtime))
                                               catalog (device-catalog model)
                                               s (device-layouts @state model)
                                               record (:record s)
                                               s (cond-> s
                                                   before (update :devices live-devices/seed-from-set model before live-runs/lane-track-name
                                                                  (into {} (map (fn [[cue-id ch]] [cue-id (:lanes ch)])) (:channels record))
                                                                  catalog))]
                                           (swap! state assoc :devices (:devices s) :device-layout-key (:device-layout-key s))
                                           [model catalog record (:devices s)]))
        specs (live-devices/specs devices model catalog)
        envelopes (fn [take spec]
                    (live-devices/take-envelopes model spec (get-in devices [:layouts (:cue-id take)]) take
                                                 (live-runs/held-beats take) catalog))
        result (live-runs/sync! conn record
                                (-> (merge {:parameter-devices {:specs specs :envelopes envelopes}} (dissoc options :watch?))
                                    (assoc :check-current! check-current!
                                           :check-tracks! #(require-run-tracks! runtime record %)
                                           :parameter-layout-binding (str session))))
        ;; Clip playback can be watched while the parameter layout is unsettled.
        track-ids (vec (sort (distinct (vals (:tracks result)))))
        watch (when (and (not (false? (:watch? options))) (seq track-ids))
                (check-current!)
                (let [payload (assoc (select-keys (:set result) [:parameter-layout-id :run-watch-revision])
                                     :track-ids track-ids :parameter-devices? (some? (:parameter-layout-id result)))
                      r (live-connection/request! conn :watch-run-tracks payload)
                      code (or (:code r) (get-in r [:error :code]))]
                  (cond-> (select-keys r [:status :result]) code (assoc :code code))))
        mirror (cond-> (assoc (dissoc result :set) :companion-session-id (live-connection/companion-session-id (:set result)))
                 watch (assoc :watch watch))]
    (locking (:player-lock @state)
      (check-current!)
      (swap! state (fn [s] (assoc s :mirror mirror :device-specs specs
                                  :player (if-let [p (:player s)] (live-runs/with-mirror p mirror) (live-runs/player mirror))))))
    (cond-> result watch (assoc :watch watch))))

(defn sync-live-runs!
  "Mirror the run record into a Live Set over a companion connection, keep
  the result for the projection and return it. With no connection it uses the
  running Live bridge (live-bridge-connection); a connection with its own
  session would take the companion's callbacks from a running bridge.
  options as live-runs/sync! (:groups?, :arrangement-offset-beats)."
  ([runtime] (sync-live-runs! runtime (live-bridge-connection runtime) {}))
  ([runtime conn] (sync-live-runs! runtime conn {}))
  ([runtime conn options]
   (let [state (live-runs-state runtime :sync)
         {:keys [device-layout-session device-io-lock]} @state]
     (locking device-io-lock
       (sync-live-runs-in-session! runtime state device-layout-session conn options)))))

(defn parameter-frames-action!
  "Shared parameter-visualization frames (#625) for Studio, the Push display,
  a Live parameter device and the REPL. Views of the same instance,
  parameter, beat window and style at sizes within 10% share one render.
    :subscribe   {:instance-id :param :window-beats :style :width :height
                  :dpr :consumer :queue} -> {:lease :key :render :shared?}
    :frame       {:lease} -> the oldest waiting frame (removed), else nil
    :latest      {:lease} -> the key's newest frame, without reading a mailbox
    :unsubscribe {:lease} -> nil; the last view of a key stops its rendering
    :status      {} -> renders, presentations, drops, cost and views per key
  Rendering runs on its own worker thread from committed snapshots, never on
  the show owner. A lease not read for five seconds expires."
  [runtime operation payload]
  (let [service @(:parameter-frames runtime)]
    (case operation
      :subscribe (parameter-frames/subscribe! service (dissoc payload :consumer :queue)
                                              {:id (or (:consumer payload) "view") :queue (or (:queue payload) 1)})
      :frame (parameter-frames/take-frame! service (:lease payload))
      :lease? (parameter-frames/lease? service (:lease payload))
      :latest (parameter-frames/latest-frame service (:lease payload))
      :unsubscribe (parameter-frames/unsubscribe! service (:lease payload))
      :status (parameter-frames/status service)
      (throw (ex-info "Unknown parameter frame operation" {:operation operation})))))

(defn live-parameter-devices
  "Each run channel's parameter-device spec (#625): slot names, ranges,
  units, choices, Push banks and unsupported parameters, where the devices
  are on the last synced Live tracks, and the ownership counters (applied,
  echo, held, no-instance; Tolglow writes mirrored and sent). Studio's
  Connections -> Live runs panel shows the same data
  (GET /api/live-parameter-devices). sync-live-runs! configures the devices
  and writes run clips with envelopes."
  [runtime]
  (let [state (live-runs-state runtime :parameter-devices)
        [model s] (locking (:player-lock @state)
                    (let [model (:model @(:state runtime))
                          s (device-layouts @state model)]
                      (swap! state assoc :devices (:devices s) :device-layout-key (:device-layout-key s))
                      [model s]))
        specs (live-devices/specs (:devices s) model (device-catalog model))
        status (get-in s [:mirror :parameter-devices] {})
        tracks (get-in s [:mirror :tracks] {})
        by-cue (reduce-kv (fn [m [cue-id lane] st]
                            (update m cue-id (fnil conj [])
                                    (merge {:lane lane :track-id (get tracks [:lane cue-id lane])
                                            :track-name (live-runs/lane-track-name cue-id lane)}
                                           (select-keys st [:present :missing :stale]))))
                          {} status)
        n (max 1 (get-in s [:device-cost :samples]))]
    (assoc (live-devices/projection (:devices s) specs by-cue)
           :inbox {:queued (count (:device-inbox s)) :dropped (:device-inbox-dropped s)}
           :sends (:device-sends s)
           :watch (get-in s [:mirror :watch])
           :cost {:cycles (get-in s [:device-cost :samples]) :mean-us (/ (get-in s [:device-cost :total-ns]) n 1000.0)
                  :max-us (/ (get-in s [:device-cost :max-ns]) 1000.0)
                  ;; Work, not time: Live values decoded in all and in the busiest
                  ;; cycle (never above the per-cycle cap).
                  :values (get-in s [:device-cost :values] 0) :max-values (get-in s [:device-cost :max-values] 0)
                  :values-per-cycle-cap device-events-per-cycle})))

(defn- wire-name [x] (if (keyword? x) (subs (str x) 1) (str x)))

(defn- launcher-page
  "The cue page a Live bridge maps: page-id when given, otherwise the first
  page by ID, as sync-action! :configure chooses it."
  [model page-id]
  (let [pages (sort-by (comp str :id) (vals (:pages model)))]
    (if (some? page-id)
      (or (some #(when (= (wire-name page-id) (wire-name (:id %))) %) pages)
          (throw (ex-info "No such cue page" {:page-id page-id :http/status 404})))
      (first pages))))

(defn- launcher-for [runtime page-id]
  (let [model (:model @(:state runtime))
        live (get-in (sync/export-state (connections/sync (:connections runtime))) [:config :live])
        page (launcher-page model page-id)]
    (when-not page (throw (ex-info "This show has no cue page" {:http/status 404})))
    (live-launcher/pads (ableton/bind-registry-ids live (:registry model)) (:registry model) page)))

(defn live-bridge-connection
  "A live-connection over the runtime's running Live bridge: operations go to
  the bridge's companion under the bridge's own sync session, in order with
  its polls, so they never take the companion's callbacks from the bridge.
  Refused as :not-connected until the bridge is connected (sync-action!
  :start, or Connect on Studio's Adapters row). An optional predicate
  fences requests that belong to a particular show session."
  ([runtime] (live-bridge-connection runtime nil))
  ([runtime admit?]
   (live-connection/open (live-sync/companion-transport (connections/sync (:connections runtime)) (or admit? (constantly true)))
                         {:session-id (str "tolglow-" (subs (str (UUID/randomUUID)) 0 8))})))

(declare live-launcher-setup! live-launcher-write-clip!)

(defn live-launcher-action!
  "The cue launcher (#228) for the REPL and Studio: a cue page played from one
  Drum Rack track in Push's 64 Pads layout.
    :status     {:page-id id} -> live-launcher/pads for that page (default the
                first page, as the Live bridge maps it) under the bridge's saved
                note mappings and :pad-layout, with :setup (the last Live setup)
                and :clip (the last pad clip written).
    :setup      {:page-id id} -> live-launcher/setup! on the Live bridge's
                companion: name its track after the page, insert a Drum Rack
                after the companion, name and colour one chain per mapped pad,
                read it back and verify it (input routing included).
    :write-clip {:page-id :from-beat :to-beat :name :slot-index :looping?} ->
                the run record as a clip of pad hits on the launcher track.
  :setup and :write-clip go through the running Live bridge (see
  live-bridge-connection), so connect it first; Studio's Cue launcher panel
  and the REPL call the same operations."
  [runtime operation payload]
  (case operation
    :status (let [launcher (launcher-for runtime (:page-id payload))
                  {:keys [setup clip]} @(:live-launcher runtime)]
              (cond-> launcher
                (= (wire-name (:page-id launcher)) (wire-name (:page-id setup))) (assoc :setup (dissoc setup :page-id))
                (= (wire-name (:page-id launcher)) (wire-name (:page-id clip))) (assoc :clip (dissoc clip :page-id))))
    :setup (live-launcher-setup! runtime (live-bridge-connection runtime) payload)
    :write-clip (live-launcher-write-clip! runtime (live-bridge-connection runtime) payload)
    (throw (ex-info "Unknown launcher operation" {:operation operation :http/status 404}))))

(defn live-launcher
  "The 64 pads of a cue page as Studio's Cue launcher panel shows them (see
  live-launcher-action!)."
  ([runtime] (live-launcher runtime nil))
  ([runtime page-id] (live-launcher-action! runtime :status {:page-id page-id})))

(defn- live-launcher-setup! [runtime conn {:keys [page-id]}]
  (let [launcher (launcher-for runtime page-id)]
    ;; One setup or clip write at a time: Studio and the REPL share the record.
    (locking (:live-launcher runtime)
      (let [live (get-in (sync/export-state (connections/sync (:connections runtime))) [:config :live])
            result (assoc (live-launcher/setup! conn (live-launcher/desired launcher (select-keys live [:feed-port])))
                          :page-id (:page-id launcher))]
        (swap! (:live-launcher runtime) assoc :setup result)
        result))))

(defn- live-launcher-write-clip! [runtime conn options]
  (let [launcher (launcher-for runtime (:page-id options))]
    (locking (:live-launcher runtime)
      (let [setup (:setup @(:live-launcher runtime))
            _ (when-not (and setup (= (wire-name (:page-id setup)) (wire-name (:page-id launcher))) (:ready? setup))
                (throw (ex-info "Set the launcher up for this page first"
                                {:page-id (:page-id launcher) :problems (:problems setup) :http/status 409})))
            bpb (get-in @(:state runtime) [:model :transport :meter :beats-per-bar] 4)
            clip (live-launcher/pad-clip (live-runs-record runtime) launcher
                                         (merge {:beats-per-bar bpb} (select-keys options [:from-beat :to-beat])))
            receipt (when (:clip clip) (live-launcher/write-clip! conn setup (:clip clip) options))
            result (cond-> (-> (dissoc clip :clip)
                               (assoc :page-id (:page-id launcher) :notes (count (get-in clip [:clip :notes]))
                                      :length-beats (get-in clip [:clip :length-beats])))
                     receipt (assoc :status (:status receipt) :clip-id (get-in receipt [:result :clip-id])
                                    :slot-index (get-in receipt [:result :slot-index])
                                    :error (or (:error receipt) (when (:code receipt) {:code (:code receipt)})))
                     (nil? receipt) (assoc :status :nothing-to-write))]
        (swap! (:live-launcher runtime) assoc :clip result)
        result))))

(defn setup-live-launcher!
  "Set the cue launcher up in Live through the running Live bridge (the same
  operation as Studio's Set up in Live). Keeps the result for live-launcher
  and returns it. options: {:page-id id}."
  ([runtime] (setup-live-launcher! runtime {}))
  ([runtime options] (live-launcher-action! runtime :setup options)))

(defn write-live-launcher-clip!
  "Write the runtime's run record as a clip of pad hits on the launcher track,
  through the running Live bridge (the same operation as Studio's Write pad
  clip). options: :page-id, :from-beat/:to-beat (show-transport beats;
  default the whole bars around the takes), :name, :slot-index, :looping?.
  Returns the clip ID and the takes it holds and skipped."
  ([runtime] (write-live-launcher-clip! runtime {}))
  ([runtime options] (live-launcher-action! runtime :write-clip options)))

(defn sync-action!
  "Explicit synchronization and Live ownership operations for Ring/REPL."
  [runtime operation payload]
  (let [operation! (fn [payload]
                     (let [manager (connections/sync (:connections runtime))]
                       (case operation
      :status (cond-> (assoc (sync/status manager) :clock (session/clock-at manager (now-ms runtime)))
                (:midi-provider runtime) (assoc :midi-provider ((get-in runtime [:midi-provider :status]))))
      :ports (if-let [list-ports! (get-in runtime [:midi-provider :list-ports!])]
               (list-ports!)
               (midi-ports/midi-ports))
      :configure (let [config (live-sync/validate-config (:config payload payload))
                       model (:model @(:state runtime))
                       config (update config :live ableton/bind-registry-ids (:registry model))
                       pages (sort-by (comp str :id) (vals (:pages model)))
                       wire-id #(if (keyword? %) (subs (str %) 1) %)
                       page (if-let [id (:page-id payload)]
                              (some #(when (= (wire-id id) (wire-id (:id %))) %) pages)
                              (first pages))
                       map? (and page (get-in config [:live :enabled?]) (get-in config [:live :automap?]))
                       config (if map? (update config :live ableton/map-page (:registry model) page) config)]
                   (cond-> (sync/configure! manager config)
                     map? (assoc :unmapped (ableton/unmapped-fields (:live config) (:registry model) page))))
      (:learn-parameter :forget-parameter) {:accepted? (live-sync/edit-observed-parameter! manager operation (live-params/wire-id (:id payload)))}
      :arrange {:accepted? (live-sync/place-in-arrangement! manager (:song-beat payload) (:request-id payload))}
      :start (do (require-devices! runtime :sync-start)
                 (connections/start-sync! (:connections runtime) (sync-callbacks runtime))
                 (sync/status manager))
      :stop (let [generation (:generation (connections/status (:connections runtime)))]
              #(connections/stop-sync! (:connections runtime) generation))
      :source (sync/select-source! manager (:source-id payload))
      :handoff {:accepted? (live-sync/handoff! manager (:mode payload)
                                          (sync-envelope runtime (get-in @(:state runtime) [:model :epoch])))}
      :live (do
              (when-not (= 1 (:protocol-version payload))
                (throw (ex-info "Unsupported Live bridge protocol" {})))
              {:accepted? (live-sync/ingest-live! manager payload)})
      (throw (ex-info "Unknown synchronization operation" {:operation operation})))))]
    (if (#{:status :ports} operation) (operation! payload)
        (let [result (session-operation! runtime payload operation!)]
          (if (= :stop operation) (result) result)))))

(defn waveform-action! [runtime operation payload]
  (let [snapshot @(:state runtime)
        registry (or (get-in snapshot [:model :waveforms]) (signals/new-registry))]
    (case operation
      :registry registry
      :preview (waveforms/preview snapshot payload)
      (throw (ex-info "Unknown waveform operation" {:operation operation})))))

(defn sensor-action!
  "Authenticated sensor admission and explicit pairing/configuration. Source
  samples only enter a bounded mailbox; the lighting owner applies their intents."
  [runtime operation payload]
  (let [manager (connections/sensors (:connections runtime))]
    (case operation
      :status
      (let [model (:model @(:state runtime)) status (sensors/status manager)]
        (assoc status :runtime-id (:id runtime) :epoch (:epoch model)
               :sources (mapv (fn [[id source]]
                                (let [device (get-in status [:devices id])]
                                  {:device-id id :label (get-in source [:pairing :label] id)
                                   :config (:config source)
                                   :armed? (and (:armed-intent? source) (:armed? device)
                                                (get-in source [:state :armed?]))
                                   :session-id (:session-id device)
                                   :channels (get-in source [:state :channels])
                                   :baseline (get-in source [:state :baseline])
                                   :latest (sensors/latest manager id)}))
                              (sort-by key (get-in model [:sensors :sources])))))
      :sample
      (sensors/ingest! manager (sensor-osc/validate-observation (dissoc payload :runtime-id :expected-epoch)))
      :pair
      (let [captured (session-operation! runtime payload
                                        (fn [_] {:manager (connections/sensors (:connections runtime))
                                                 :epoch (get-in @(:state runtime) [:model :epoch])}))
            pairing (sensors/pair! (:manager captured) (:device-id payload) (:label payload))
            ack (deref (submit! runtime :sensor-configure
                               {:device-id (:device-id pairing) :pairing (:pairing pairing) :config {:version 1}
                                :runtime-id (:id runtime) :expected-epoch (:epoch captured)})
                       5000 {:status :pending :message "Pairing publication remains queued"})]
        (merge pairing ack))
      (:configure :arm :calibrate)
      (deref (submit! runtime ({:configure :sensor-configure :arm :sensor-arm :calibrate :sensor-calibrate} operation) payload)
             5000 {:status :pending :message "Sensor configuration remains queued"})
      (:stage-start :stage-stop)
      (let [current (session-operation! runtime payload (fn [_] (connections/sensors (:connections runtime))))]
        (when (= :stage-start operation) (require-devices! runtime :sensor-stage-start))
        (if (= :stage-start operation)
          (sensors/start-stage! current payload)
          (audience-stage/stop-current! (:stage current) (:stage-id payload))))
      :stage-qr (audience-stage/png (:stage manager) (:id payload))
      :osc-start
      (let [manager (session-operation! runtime payload (fn [_] (require-devices! runtime :sensor-osc-start)
                                                          (connections/sensors (:connections runtime))))]
        (sensors/start-osc! manager (select-keys payload [:host :port]))
        (:udp (sensors/status manager)))
      :osc-stop
      (let [manager (session-operation! runtime payload (fn [_] (connections/sensors (:connections runtime))))]
        (sensors/stop-osc! manager))
      (throw (ex-info "Unknown sensor operation" {:operation operation})))))

(defn projector-gain
  "Light gain a projector output follows: what the fixtures rendered with in
  the last committed frame (0 in blackout, else the effective master, which
  includes master ramps and lighting-capacity limits). Before the first frame,
  the committed blackout and master."
  [state]
  (or (:projector-gain state)
      (let [model (:model state)]
        (if (pause-look/blackout? model) 0.0 (double (:master model 1.0))))))

(defn- known-video-source? [model id]
  (or (contains? (get-in model [:settings :video :sources]) id)
      (some #(and (video-shader/shader? %) (= id (video-shader/feed-id %)))
            (vals (get-in model [:registry :effects])))))

(defn- next-video-frame!
  "Wait up to :wait-ms for a latched frame of :source other than sequence
  :after (or for a different projector gain than :gain-after). Returns
  {:status :frame :frame :gain :pixels}, :none after the wait, :unknown for a
  source the show does not have, or :busy past the show's :max-video-waiters
  (default `default-video-waiters`). Waits on
  the frame signal, never polls. :follow-master? false gives the raw feed."
  [runtime {:keys [source after gain-after wait-ms follow-master?] :or {after -1 wait-ms 1000 follow-master? true}}]
  (let [^java.util.concurrent.atomic.AtomicInteger waiters (:video-waiters runtime)
        signal (:video-frame-signal runtime)
        current (fn []
                  (let [{:keys [model video-latch] :as state} @(:state runtime)]
                    [model (get-in video-latch [:frames source])
                     (if follow-master? (projector-gain state) 1.0)]))
        fresh? (fn [f gain] (and f (or (not= (long (:sequence f 0)) (long after))
                                       (and gain-after (not= (double gain) (double gain-after))))))
        deadline (+ (System/nanoTime) (* 1000000 (long (max 0 (min 2000 wait-ms)))))
        [model f gain] (current)]
    (cond
      (not (or f (known-video-source? model source))) {:status :unknown}
      ;; Serving a frame counts as well as waiting for one: the cap bounds
      ;; both Jetty threads and frame bandwidth.
      (> (.incrementAndGet waiters) (long (:video-waiter-cap runtime default-video-waiters)))
      (do (.decrementAndGet waiters) {:status :busy})
      :else
      (try
        (if (fresh? f gain)
          {:status :frame :frame f :gain gain :pixels (video-source/scaled-pixels f gain)}
          (loop []
            (let [remaining (quot (- deadline (System/nanoTime)) 1000000)]
              (if (pos? remaining)
                (do (locking signal (.wait ^Object signal (long remaining)))
                    (let [[_ f gain] (current)]
                      (if (fresh? f gain)
                        {:status :frame :frame f :gain gain :pixels (video-source/scaled-pixels f gain)}
                        (recur))))
                {:status :none}))))
        (finally (.decrementAndGet waiters))))))

(def ^:private shader-edit-keys
  "The :shader keys Studio and the REPL edit (#673); a nil value removes one."
  [:glsl :size :fps :viewport :uniforms :kind])

(defn- submit-shader-version!
  "Publish effect with this :shader block and :params as its next version
  through the ordinary definition command, carrying the undo history step
  `edit` (see `tolglow.video.edit-history/record-shader`). Guarded by the
  caller's session and expected version like every definition edit."
  [runtime effect shader params edit payload expected-version]
  (submit! runtime :definition (cond-> (merge {:kind :effects
                                               :definition (-> effect (assoc :shader shader :params params) (update :version inc))
                                               :video/shader-edit edit}
                                              (select-keys payload [:runtime-id :expected-epoch]))
                                 expected-version (assoc :expected-version expected-version))))

(defn video-action!
  "Video sources, strip mappings (#672) and 3D surfaces (#674) for Ring and the REPL.
  :status       source status, sampled strip colours from the latched frame and
                each surface with the heads in contact
  :edit         apply one `tolglow.video.mapping/apply-operation` edit through
                the show queue; sources reconcile after it commits.
                {:op :surface-cue :surface id} spawns and launches a cue
                projecting that surface (`tolglow.video.surface-cues/spawn`)
                {:op :activate-source :id id} connects a saved source held
                after a timeline restore, using its current configuration
  :syphon       list Syphon servers through the native helper
  :frame-jpeg   bytes of a latched frame, {:source id :max-width px}
  :frame        the latched frame record of {:source id}, or nil
  :next-frame   what a projector page draws next: wait for a newer latched
                frame of {:source id :after seq}, scaled by blackout and grand
                master unless {:follow-master? false}; see next-video-frame!
  :shaders      shader producer status (#673): per instance cadence, frames,
                drops, timings and compile errors
  :audition     compile {:effect-id id :glsl text} (or a whole {:shader …}
                with {:params …}) on the GPU worker without publishing;
                returns {:compiled? …} with the driver log. Blocks the
                caller, never the lighting frame
  :save-glsl    publish {:effect-id :glsl :expected-version} as the effect's
                next version through the definition command; returns its
                receipt. Running instances reload it, and a version that
                does not compile keeps rendering the last working one
  :save-shader  publish {:effect-id :shader {…} :params {…} :expected-version}:
                the :shader keys :glsl :size :fps :viewport :uniforms :kind
                and :params entries replace the effect's (nil removes one),
                as its next version, recorded for :undo-shader (#673)
  :undo-shader / :redo-shader
                publish {:effect-id :expected-version}'s previous (or undone)
                :shader block and parameters as the next version
  :edit {:op :undo} / {:op :redo}
                undo or redo the newest video settings edit (strips, sources,
                mappings, surfaces); see `tolglow.video.edit-history`"
  [runtime operation payload]
  (case operation
    :status (project-video runtime @(:state runtime) (shader-producer/status (:shader-video runtime)))
    :frame (get-in @(:state runtime) [:video-latch :frames (:source payload)])
    :next-frame (next-video-frame! runtime payload)
    :shaders (shader-producer/status (:shader-video runtime))
    :audition (let [{:keys [effect-id shader]} payload
                    ;; Studio's projection carries ids as text.
                    effect-id (cond-> effect-id (string? effect-id) keyword)
                    effect (when effect-id (get-in @(:state runtime) [:model :registry :effects effect-id]))
                    shader (or shader (:shader effect))
                    ;; The cue's own parameters type the uniform expressions:
                    ;; the registered effect's when it names one.
                    errors (compiler/definition-errors :effects {:id :shader/audition :version 1
                                                                 :params (if effect (:params effect) (:params payload {}))
                                                                 :shader (cond-> shader (:glsl payload) (assoc :glsl (:glsl payload)))})]
                (if (seq errors)
                  {:compiled? false :message (:message (first errors)) :errors errors}
                  (shader-producer/audition! (:shader-video runtime)
                                             (video-shader/afterglow-shader (cond-> shader (:glsl payload) (assoc :glsl (:glsl payload)))))))
    :save-glsl (video-action! runtime :save-shader (-> payload (dissoc :glsl) (assoc :shader {:glsl (:glsl payload)})))
    :save-shader (let [{:keys [effect-id shader params expected-version]} payload
                       effect-id (cond-> effect-id (string? effect-id) keyword)
                       effect (get-in @(:state runtime) [:model :registry :effects effect-id])
                       patch (select-keys shader shader-edit-keys)]
                   (if-not (video-shader/shader? effect)
                     (doto (promise) (deliver {:status :rejected :message "No shader effect with that id"}))
                     (submit-shader-version! runtime effect
                                             (reduce-kv (fn [s k v] (if (nil? v) (dissoc s k) (assoc s k v))) (:shader effect) patch)
                                             (reduce-kv (fn [ps k v] (if (nil? v) (dissoc ps k) (assoc ps k v))) (:params effect {}) (or params {}))
                                             {:effect-id effect-id :op :edit :from (:version effect)}
                                             payload expected-version)))
    (:undo-shader :redo-shader)
    (let [{:keys [effect-id expected-version]} payload
          effect-id (cond-> effect-id (string? effect-id) keyword)
          direction (if (= :undo-shader operation) :undo :redo)
          model (:model @(:state runtime))
          effect (get-in model [:registry :effects effect-id])
          restore (video-history/shader-restore model effect-id direction)
          older (when restore (get-in model [:registry :versions [:effects effect-id restore]]))]
      (cond
        (not (video-shader/shader? effect))
        (doto (promise) (deliver {:status :rejected :message "No shader effect with that id"}))
        (not (video-shader/shader? older))
        (doto (promise) (deliver {:status :rejected :code (keyword "video" (str "nothing-to-" (name direction)))
                                  :message (str "Nothing to " (name direction) " for this shader")}))
        :else
        ;; The older block and the parameters it reads, as the next version.
        (submit-shader-version! runtime effect (:shader older) (:params older)
                                {:effect-id effect-id :op direction :from (:version effect) :restore restore}
                                payload expected-version)))
    :edit (submit! runtime :video-mapping payload)
    :syphon (video-hub/list-syphon (:video runtime))
    :frame-jpeg (video-preview/frame-jpeg (:video-latch @(:state runtime)) (:source payload) (:max-width payload 640))
    (throw (ex-info "Unknown video operation" {:operation operation}))))

(defn repl-action!
  "Session operations for the explicit development REPL. Restoring history never
  evaluates it. Mutations are admitted against the current runtime and epoch."
  [runtime operation payload]
  (let [operate! (fn [payload]
                   (let [manager (repls runtime) id (:session-id payload "main")]
                     (case operation
                       :snapshot (assoc (repl-manager/snapshot manager id)
                                        :runtime-id (:id runtime) :epoch (get-in @(:state runtime) [:model :epoch]))
                       :complete (repl-manager/complete manager id (:prefix payload ""))
                       :doc (repl-manager/lookup manager id (:symbol payload))
                       :session (repl-manager/open-session! manager id)
                       :scratch (repl-manager/set-scratch! manager id (:name payload "main") (:source payload))
                       :interrupt (repl-manager/interrupt! manager id (:request-id payload))
                       (throw (ex-info "Unknown REPL operation" {:operation operation})))))]
    (if (#{:snapshot :complete :doc} operation) (operate! payload)
        (session-operation! runtime payload operate!))))

(defn repl-eval!
  "Admit one streamed evaluation. The evaluator owns the worker and the serial
  queue; Ring output never runs on the show frame thread."
  [runtime payload emit! done!]
  (let [manager (session-operation! runtime payload (fn [_] (repls runtime)))
        id (:session-id payload "main")
        detached? (atom false)
        result (repl-manager/submit! manager id (:source payload)
                  {:request-id (:request-id payload)
                   :on-event (fn [event]
                               (when-not @detached?
                                 (try (emit! event)
                                      (catch java.io.IOException _ (reset! detached? true))))
                               (when (= :done (:type event)) (done! event)))})]
    (if (= :rejected (:status result))
      (do (emit! {:type :done :status :rejected :reason (:reason result)
                  :session-id id :request-id (:request-id payload)})
          (done! result) {})
      ;; Hiding the drawer or closing a popup detaches its stream. Accepted
      ;; source remains owned by the named session until explicit interruption.
      {:cancel! #(reset! detached? true)})))

(defn application-operation!
  "Development sessions belong to the server process, independently of show
  loads. File/container work executes outside the lighting owner lock."
  [runtime service operation payload]
  (when-not (and @(:running runtime)
                 (or (nil? (:runtime-id payload)) (= (:id runtime) (:runtime-id payload))))
    (throw (ex-info "Development operation belongs to a previous server process" {})))
  (service (:development runtime) operation payload))

(defn render-slot!
  "Take the latest inputs at render start and evaluate them for the scheduled
  output time. The physical clock and the restorable show clock have distinct
  origins; only the time remaining to the deadline crosses that boundary."
  [runtime slot]
  (tick! runtime nil slot))

(defn start!
  "Start the scheduled show in preview or with :ola, :artnet, :sacn or :outputs. An embedded
  host may supply its own sink opener. Set :recovery false to disable the
  automatic working checkpoint, or supply :interval-ms and :directory. An opt-in
  :timeline map under :recovery independently defines its :interval-ms and :retain."
  ([] (start! {}))
  ([options] (start! options output/open-sink!))
  ([{:keys [frame-rate defer-recovery?] :or {frame-rate 40} :as options} open-sink!]
   (when-not (and (number? frame-rate) (<= 1 frame-rate 120)) (throw (ex-info "Frame rate must be 1..120" {})))
   (let [recovery-options (recovery/options (:recovery options))
         sink (open-sink! options)
         runtime (try (create-runtime (merge {:adaptive-keyframes {:enabled? true} :background-compile true :background-observers true
                                              :prepare-launches true :grid-lookahead-frames 4
                                              :preference-ledger (preference/default-path)} options
                                             {:sink sink :independent-output? true}))
                      (catch Throwable error
                        (when sink
                          (try ((:close! sink)) (catch Throwable cleanup (.addSuppressed error cleanup))))
                        (throw error)))]
     (try
       (output-scheduler/start! (:publisher runtime) (/ 1000.0 frame-rate) #(render-slot! runtime %))
       (reset! (:recovery runtime)
               (recovery/start! recovery-options (not defer-recovery?)
                                #(when @(:running runtime) (capture-checkpoint runtime))
                                (partial publish-checkpoint! runtime)))
       ;; Find the shared checkpoint a Mac show folder offers before Studio asks.
       (recovery/refresh-legacy! @(:recovery runtime) (get-in @(:state runtime) [:model :show-id]))
       runtime
       (catch Throwable error (stop! runtime) (throw error))))))

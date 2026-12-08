(ns tolglow.studio.connections
  "Explicit connection controls. Reading status never acquires a device; every
  start, stop, clock selection and Live handoff is a named re-frame event."
  (:require [tolglow.studio.ui.knob :as knob]
            [clojure.string :as str]
            [tolglow.studio.show-window :as show-window]
            [afterglow.sync.peer :as pairing]
            [re-frame.core :as rf]
            [tolglow.studio.checkbox :as checkbox]
            [tolglow.studio.compute-client :as compute-client]
            [reagent.core :as r]
            [tolglow.audio.pcm :as pcm]
            [tolglow.studio.audience-invitation :as invitation]
            [tolglow.studio.patchbay :as patchbay]
            [tolglow.studio.sensors :as sensors]
            [tolglow.studio.audience :as audience]
            [tolglow.studio.lighting-capacity :as capacity]
            [tolglow.studio.fog-control :as fog-control]
            [tolglow.studio.audio-scope :as audio-scope]
            [tolglow.studio.audio-lfo :as audio-lfo]
            [tolglow.studio.device-retirement :as device-retirement]
            [tolglow.studio.stems :as stems]
            [tolglow.studio.clock :as clock]
            [tolglow.studio.events :as events]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.ui.help :as help]
            [tolglow.studio.ui.row :as row]
            [tolglow.studio.agent-access :as agent-access]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.expressive-mapping :as expressive]))

(def sync-defaults
  {:selected-source "manual"
   :midi {:enabled? false :input-index "" :output-index "" :control? false}
   :link {:enabled? false :port 17000 :follow-transport? true}
   :beat-link {:enabled? false :status? false :align-bars? false :peer nil}
   :live {:enabled? false :endpoint "http://127.0.0.1:8750/live" :bridge-id "tolglow-m4l" :record-route "bridge"
          :mode "lighting" :channel 1 :automap? true :observed-parameters {} :poll-ms 500 :timeout-ms 2000 :pairing nil
          :mappings {} :parameters {} :pad-layout "push-64-pads"}})

(def audio-defaults {:input "" :sample-rate "48000" :channels "1" :input-channel ""
                     :block-frames "480" :buffer-blocks "8" :big-endian? false :analyzer-options {} :stems []})

(def defaults {:visible? false :generation 0 :pending #{} :errors {} :sync nil :audio nil :section-reference nil
               :ports [] :inputs [] :sync-form sync-defaults :audio-form audio-defaults
               :sync-dirty? false :audio-dirty? false :notes [] :parameters []})

(defn state [db] (merge defaults (:connections db)))

(defn token [db] [(get-in db [:show :runtime-id]) (get-in db [:show :epoch]) (:generation (state db))])

(defn current? [db request-token] (= request-token (token db)))

;; Acquiring CoreMIDI can wait for two startup attempts, child cleanup and the list reply.
(def ^:private midi-inventory-timeout-ms 14000)

(defn- req [db key path body success]
  [:studio/http (cond-> {:path path :on-success [success (token db) key]
                         :on-failure [:connections/failed (token db) key]
                         :timeout-ms (if (= key :ports) midi-inventory-timeout-ms 6000)}
                  (= key :configure) (assoc :raw-response? true)
                  (some? body) (assoc :body body))])

(defn- text [event] (.. event -target -value))

(defn- edit! [path value] (rf/dispatch-sync [:connections/edit path value]))

(defn- integer! [value label low high]
  (let [n (js/Number value)]
    (when-not (and (not (str/blank? (str value))) (js/Number.isInteger n) (<= low n high))
      (throw (js/Error. (str label " must be an integer from " low " to " high ".")))) n))

(defn- finite! [value label]
  (let [n (js/Number value)]
    (when-not (and (not (str/blank? (str value))) (js/Number.isFinite n))
      (throw (js/Error. (str label " must be a finite number.")))) n))

(def ^:private midi-fields
  {:input {:id :input-port-id :index :input-index :name :expected-input-name :capability :input?}
   :output {:id :output-port-id :index :output-index :name :expected-output-name :capability :output?}})

(defn- midi-port-value [{:keys [port-id index]}] (or port-id (str index)))

(defn- midi-selection? [midi {:keys [id index]}]
  (or (seq (get midi id)) (seq (str (get midi index)))))

(defn- selected-midi-port [ports midi {:keys [id index name capability]}]
  (let [port-id (get midi id) ordinal (get midi index) expected (get midi name)
        candidates (filter capability ports)]
    (cond
      (seq port-id) (some #(when (= port-id (:port-id %)) %) candidates)
      (not (seq (str ordinal))) nil
      (some :port-id candidates)
      (let [matches (when (seq expected) (filter #(= expected (:name %)) candidates))]
        (when (= 1 (count matches)) (first matches)))
      :else (some #(when (and (= (str ordinal) (str (:index %)))
                              (or (nil? expected) (= expected (:name %)))) %) candidates))))

(defn- set-midi-port [midi {:keys [id index name]} port]
  (let [midi (dissoc midi id index name)]
    (cond-> midi
      port (assoc name (:name port))
      (:port-id port) (assoc id (:port-id port))
      (and port (nil? (:port-id port))) (assoc index (:index port)))))

(defn- midi-payload [{:keys [ports sync-form]}]
  (let [{:keys [enabled?] :as midi} (:midi sync-form)]
    (if enabled?
      (let [selected (mapv (fn [fields]
                             (let [port (selected-midi-port ports midi fields)]
                               (when (and (nil? port) (midi-selection? midi fields))
                                 (throw (js/Error. "Refresh ports and choose the saved MIDI port again.")))
                               [fields port])) [(midi-fields :input) (midi-fields :output)])]
        (when-not (some second selected)
          (throw (js/Error. "Choose at least one MIDI input or output before enabling it.")))
        (reduce (fn [result [fields port]] (set-midi-port result fields port)) midi selected))
      (reduce (fn [result key]
                (let [value (get result key)]
                  (if (seq (str value)) (assoc result key (integer! value "MIDI port" 0 4096)) (dissoc result key))))
              midi [:input-index :output-index]))))

(defn- duration-parts [mapping]
  (if-let [[unit value] (first (:duration mapping))] [(str value) (name unit)]
    (if-let [ms (:duration-ms mapping)] [(str ms) "ms"] ["1" "beats"])))

(defn mapping-rows [config key]
  (mapv (fn [[control mapping]]
          (let [[value unit] (duration-parts mapping)]
            (merge mapping {:control (events/wire-id control) :duration-value value :duration-unit unit
                            :low (str (first (:bounds mapping [0 1]))) :high (str (second (:bounds mapping [0 1])))})))
        (sort-by (comp str first) (get-in config [:live key]))))

(defn parameter-rows [form typed-config]
  (let [values (into {} (keep (fn [[control mapping]] (when-let [choices (:values mapping)] [(events/wire-id control) choices])))
                     (get-in typed-config [:live :parameters]))]
    (mapv (fn [row] (if-let [choices (get values (:control row))] (assoc row :values choices) row))
          (mapping-rows form :parameters))))

(defn- mappings! [rows kind]
  (let [pairs (mapv (fn [row]
                      (let [control (integer! (:control row) "MIDI note/controller" 0 127)
                            cue-id (:cue-id row)]
                        (when (str/blank? cue-id) (throw (js/Error. "Choose a cue for every mapping.")))
                        [(str control)
                         (if (= kind :notes)
                           (let [mode (:mode row "one-shot") value (finite! (:duration-value row "1") "Mapping duration")]
                             (when-not (pos? value) (throw (js/Error. "Mapping duration must be positive.")))
                             (cond-> (merge (select-keys row [:disabled? :velocity-param]) {:cue-id cue-id :mode mode})
                               (contains? #{"one-shot" "timed"} mode)
                               (assoc :duration (events/musical-duration value (:duration-unit row "beats")))))
                           (let [low (finite! (:low row) "Lower bound") high (finite! (:high row) "Upper bound")]
                             (when (or (str/blank? (:param row)) (>= low high))
                               (throw (js/Error. "Choose a parameter and increasing bounds for each controller.")))
                             (cond-> (merge (select-keys row [:type :values :disabled?]) {:cue-id cue-id :param (:param row) :bounds [low high]})
                               (seq (str (:lane-note row)))
                               (assoc :lane-note (integer! (:lane-note row) "Parameter lane pitch" 0 127)))))])) rows)]
    (when-not (= (count pairs) (count (distinct (map first pairs)))) (throw (js/Error. "Each MIDI note/controller can have only one mapping.")))
    (into {} pairs)))

(defn sync-payload [db]
  (let [s (state db) form (:sync-form s)
        midi (midi-payload s)
        live (:live form) pairing (:pairing live)
        pairing (when pairing
                  (cond-> {:track-index (integer! (:track-index pairing 0) "Live track index" 0 9999)
                           (if (contains? pairing :arrangement-index) :arrangement-index :clip-slot-index)
                           (integer! (or (:arrangement-index pairing) (:clip-slot-index pairing) 0) "Live clip index" 0 9999)}
                    (seq (str (:rack-device-index pairing)))
                    (assoc :rack-device-index (integer! (:rack-device-index pairing) "Rack device index" 0 9999))
                    (seq (:expected-track-name pairing)) (assoc :expected-track-name (:expected-track-name pairing))
                    (seq (:expected-clip-name pairing)) (assoc :expected-clip-name (:expected-clip-name pairing))))]
    (assoc form :midi midi :link (update (:link form) :port #(integer! % "Carabiner port" 1 65535))
           :live (assoc (dissoc live :paired?) :pairing pairing
                                      :channel (integer! (:channel live) "MIDI channel" 1 16)
                                      :observed-parameters (get-in s [:sync :config :live :observed-parameters] (:observed-parameters live {}))
                                      :poll-ms (integer! (:poll-ms live) "Live polling interval" 100 10000)
                                      :timeout-ms (integer! (:timeout-ms live) "Live request timeout" 50 10000)
                                      :mappings (mappings! (:notes s) :notes)
                                      :parameters (mappings! (:parameters s) :parameters)))))

(defn- audio-input-value [{:keys [device-id mixer-index]}]
  (cond
    (seq device-id) (str "device:" device-id)
    (some? mixer-index) (str mixer-index)
    :else ""))

(defn- exact-audio-input [inputs value]
  (when (seq value)
    (let [[input duplicate] (filter #(= value (audio-input-value %)) inputs)]
      (when-not duplicate input))))

(defn- changed-audio-name? [input expected-name]
  (and input (not (:device-id input)) expected-name (not= expected-name (:name input))))

(defn- selected-audio-input [{:keys [audio-form inputs]}]
  (let [{:keys [input expected-name]} audio-form
        exact (exact-audio-input inputs input)]
    (if (and exact (not (changed-audio-name? exact expected-name)))
      exact
      (let [[named duplicate] (when (and (seq expected-name) (re-matches #"[0-9]+" (or input "")))
                                (filter #(and (:device-id %) (= expected-name (:name %))) inputs))]
        (if (and named (not duplicate))
          (exact-audio-input inputs (audio-input-value named))
          exact)))))

(defn audio-payload [db]
  (let [s (state db) form (:audio-form s) selection (:input form)
        mixer (selected-audio-input s)]
    (when-not (or (= "system" selection) mixer) (throw (js/Error. "Choose an audio input explicitly before starting capture.")))
    (when (changed-audio-name? mixer (:expected-name form))
      (throw (js/Error. "The audio input name changed. Select the device again.")))
    (let [channels (integer! (:channels form) "PCM channel count" 1 pcm/max-channels)
          input-channel (when-not (str/blank? (str (:input-channel form)))
                          (integer! (:input-channel form) "Input channel" 1 channels))]
      (when-not (pcm/valid-layout? channels input-channel)
        (throw (js/Error. "Choose an input channel for this PCM channel count.")))
      (cond-> (merge {:sample-rate (integer! (:sample-rate form) "Sample rate" 8000 192000)
                       :channels channels
                       :block-frames (integer! (:block-frames form) "Block size" 1 16384)
                       :buffer-blocks (integer! (:buffer-blocks form) "Buffer blocks" 2 64)
                       :big-endian? (:big-endian? form false) :analyzer-options (:analyzer-options form {})}
                      (cond
                        (:device-id mixer) {:device-id (:device-id mixer) :mixer-name (:name mixer)}
                        mixer {:mixer-index (:mixer-index mixer) :mixer-name (:name mixer)}
                        :else {:default? true}))
        input-channel (assoc :input-channel input-channel)
        (seq (:stems form)) (assoc :stems (stems/payload (:stems form) channels))))))

(defn- audio-form [config]
  (merge audio-defaults (select-keys config [:sample-rate :channels :input-channel :block-frames :buffer-blocks :big-endian? :analyzer-options])
         {:expected-name (:mixer-name config) :stems (stems/form-rows config)
          :input (if (:default? config) "system" (audio-input-value config))}))

(rf/reg-sub :connections/state (fn [db _] (state db)))

(rf/reg-sub :connections/capture-status
  (fn [db _] (get-in db [:server-presentation :connection-status :capture])))

(rf/reg-sub-raw :connections/live
  ;; Capture levels, waveform, counters and the sync clock from the
  ;; :connections frame lane. Only the readouts that show them re-render.
  (fn [_ _] (clock/presented :connections)))

(def ^:private live-parts
  {:audio-features [:audio :features] :audio-waveform [:audio :waveform] :audio-metrics [:audio :metrics]
   :audio-samples [:audio :sample-counter] :audio-events [:audio :received-event-count]
   :sync-clock [:sync :clock]})

(defn with-live
  "Restore the per-frame parts of the :connections lane into a connection
  status or Connections state with :audio and :sync, where those are present."
  [status live]
  (reduce-kv (fn [status part [top key]]
               (if (and (contains? live part) (map? (get status top)))
                 (assoc-in status [top key] (get live part))
                 status))
             status live-parts))
(rf/reg-event-fx :connections/open
  (fn [{:keys [db]} _]
    {:db (update db :connections #(cond-> (assoc (merge defaults %) :visible? true :devices-requested? false)
                                    (not (:sync-dirty? %)) (assoc :sync-form-loaded? false)
                                    (not (:audio-dirty? %)) (assoc :audio-form-loaded? false)))
     :studio/connections-interest true}))
(rf/reg-event-fx :connections/close
  (fn [{:keys [db]} _]
    {:db (update db :connections #(-> (merge defaults %) (assoc :visible? false :pending #{} :sync nil :audio nil :section-reference nil)
                                      (dissoc :audio-start-from-run :last-capture-download-id :capture-attempt :profile-choice)
                                      (update :generation inc)))
     :studio/connections-interest false}))
(rf/reg-event-db :connections/runtime-change
  (fn [db _]
    (let [s (state db)]
      (assoc db :connections (assoc defaults :visible? (:visible? s) :generation (inc (:generation s)))))))
(rf/reg-event-db :connections/edit
  (fn [db [_ path value]]
    (cond-> (assoc-in db (into [:connections] path) value)
      (= :sync-form (first path)) (assoc-in [:connections :sync-dirty?] true)
      (= :audio-form (first path)) (assoc-in [:connections :audio-dirty?] true))))
(rf/reg-event-fx :connections/refresh-devices
  (fn [{:keys [db]} _]
    (when (:visible? (state db))
      {:fx [(req db :ports "/api/sync/ports" nil :connections/loaded)
            (req db :inputs "/api/audio/inputs" nil :connections/loaded)]})))
(rf/reg-event-fx :connections/pushed
  (fn [{:keys [db]} _]
    (let [s (state db)
          {:keys [sync audio section-reference capture]} (get-in db [:show :connection-status])
          last-capture-download-id (get-in capture [:last :download-id])
          selection-changed? (not= (:selected-profile-id section-reference)
                                   (get-in s [:section-reference :selected-profile-id]))
          config (:config sync)
          initialize-sync? (and config (not (:sync-dirty? s))
                                (or (not (:sync-form-loaded? s)) (not= config (get-in s [:sync :config]))))
          initialize-audio? (and (:config audio) (not (:audio-dirty? s))
                                 (or (not (:audio-form-loaded? s)) (not= (:config audio) (get-in s [:audio :config]))))
          enumerate? (and sync (not (:devices-requested? s)))]
      (when (:visible? s)
        (cond-> {:db (update db :connections
                       #(cond-> (assoc % :sync sync :audio audio :section-reference section-reference
                                         :last-capture-download-id last-capture-download-id)
                          (not= last-capture-download-id (:last-capture-download-id s)) (dissoc :capture-attempt)
                          selection-changed? (dissoc :profile-choice)
                          initialize-sync?
                          (merge {:sync-form-loaded? true
                                  :sync-form (reduce (fn [out k] (update out k (partial merge (get sync-defaults k))))
                                                     (merge sync-defaults config) [:midi :beat-link :link :live])
                                  :notes (mapping-rows config :mappings) :parameters (parameter-rows config (get-in db [:server-projection :view :connection-status :sync :config]))})
                          initialize-audio? (assoc :audio-form (audio-form (:config audio)) :audio-form-loaded? true)
                          enumerate? (assoc :devices-requested? true)))}
          enumerate? (assoc :dispatch [:connections/refresh-devices]))))))
(rf/reg-event-fx :connections/loaded
  (fn [{:keys [db]} [_ request-token key data]]
    (when (current? db request-token)
      {:db (-> db (assoc-in [:connections key] data) (update-in [:connections :errors] dissoc key))})))
(rf/reg-event-fx :connections/failed
  (fn [{:keys [db]} [_ request-token key error]]
    (when (current? db request-token)
      {:db (-> db (assoc-in [:connections :errors key] (str error))
               (update-in [:connections :pending] disj key)
               (cond-> (= key :pause) (update :connections dissoc :pause-save)
                       (= key :audio-start) (update :connections dissoc :audio-start-from-run)
                       (= key :lighting-capacity) (update :connections dissoc :capacity-draft)))})))
(rf/reg-event-fx :connections/configure
  (fn [{:keys [db]} [_ start?]]
    (try
      {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :configure)
                (update-in [:connections :errors] dissoc :configure))
       :fx [(req db :configure "/api/sync/configure" (cond-> {:config (sync-payload db)} (get-in db [:ui :page-id]) (assoc :page-id (get-in db [:ui :page-id]))) (if start? :connections/configured-start :connections/configured))]}
      (catch :default error {:db (assoc-in db [:connections :errors :configure] (events/error-message error))}))))
(defn configured [db request-token typed-data]
  (when (current? db request-token)
    (let [data (projection/presentation typed-data)]
      {:db (-> db (assoc-in [:connections :sync-dirty?] false)
                (assoc-in [:connections :sync-form-loaded?] true)
                (assoc-in [:connections :unmapped] (:unmapped data))
                (assoc-in [:connections :notes] (mapping-rows (:config data) :mappings))
                (assoc-in [:connections :parameters] (parameter-rows (:config data) (:config typed-data)))
                (update-in [:connections :pending] disj :configure))})))
(rf/reg-event-fx :connections/configured
  (fn [{:keys [db]} [_ request-token _ data]] (configured db request-token data)))
(rf/reg-event-fx :connections/configured-start
  (fn [{:keys [db]} [_ request-token _ data]]
    (when-let [result (configured db request-token data)] (assoc result :dispatch [:connections/action :start]))))
(rf/reg-event-fx :connections/action
  (fn [{:keys [db]} [_ operation value]]
    (let [[path body] (case operation
                        :start ["/api/sync/start" {}] :stop ["/api/sync/stop" {}]
                        :learn-parameter ["/api/sync/learn-parameter" {:id value}]
                        :forget-parameter ["/api/sync/forget-parameter" {:id value}]
                        :arrange ["/api/sync/arrange" {:request-id (str (random-uuid)) :song-beat (js/Number value)}]
                        :source ["/api/sync/source" {:source-id value}]
                        :handoff ["/api/sync/handoff" {:mode value}]
                        :reference-select-profile ["/api/section-reference/select-profile"
                                                   {:runtime-id (get-in db [:show :runtime-id])
                                                    :expected-epoch (get-in db [:show :epoch])
                                                    :profile-id (not-empty value)}]
                        :reference-reconnect ["/api/section-reference/reconnect"
                                              {:runtime-id (get-in db [:show :runtime-id])
                                               :expected-epoch (get-in db [:show :epoch])}]
                        :audio-stop ["/api/audio/stop" {}])]
      {:db (-> db (update-in [:connections :pending] (fnil conj #{}) operation)
                (cond-> (= operation :source) (assoc-in [:connections :sync-form :selected-source] value))
                (update-in [:connections :errors] dissoc operation))
       :fx [(req db operation path body :connections/action-complete)]})))
(rf/reg-event-fx :connections/capture
  (fn [{:keys [db]} _]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :capture)
             (update :connections dissoc :capture-attempt)
             (update-in [:connections :errors] dissoc :capture))
     :fx [(req db :capture "/api/capture/capture" {} :connections/captured)]}))
(rf/reg-event-fx :connections/captured
  (fn [{:keys [db]} [_ request-token _ result]]
    (when (current? db request-token)
      {:db (cond-> (update-in db [:connections :pending] disj :capture)
             (not= "captured" (some-> (:status result) name))
             (assoc-in [:connections :capture-attempt] result))})))

(defn capture-live-timeout-ms
  "How long Studio waits for Send to Live: up to eight operations through the
  Live bridge (inspect, create, configure, inspect again, write, extend,
  handoff, show), each waiting at most 1 s plus four bridge timeouts."
  [s]
  (let [bridge-timeout (get-in s [:sync :config :live :timeout-ms] 2000)]
    (+ 5000 (* 8 (+ 1000 (* 4 bridge-timeout))))))

(rf/reg-event-fx :connections/capture-live
  ;; :setup, :send and :focus: the same capture command as
  ;; show/setup-live-capture!, send-capture! and focus-capture! at the REPL.
  (fn [{:keys [db]} [_ operation options]]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :capture-live)
             (update-in [:connections :errors] dissoc :capture-live)
             (cond-> (= :send operation) (update :connections dissoc :capture-attempt)))
     :fx [[:studio/http {:path (str "/api/capture/" (name operation)) :body (or options {})
                         :timeout-ms (capture-live-timeout-ms (state db))
                         :on-success [:connections/capture-live-acted (token db) operation]
                         :on-failure [:connections/capture-live-failed (token db) :capture-live]}]]}))

(rf/reg-event-fx :connections/capture-live-acted
  ;; Accepted captures arrive over the stream. Only this action's empty result
  ;; needs a local message.
  (fn [{:keys [db]} [_ request-token operation result]]
    (when (current? db request-token)
      {:db (cond-> (update-in db [:connections :pending] disj :capture-live)
             (and (= :send operation) (= "empty" (some-> (:status result) name)))
             (assoc-in [:connections :capture-attempt] result))})))

(rf/reg-event-fx :connections/capture-live-failed
  (fn [{:keys [db]} [_ request-token key error]]
    (when (current? db request-token)
      {:db (-> db (assoc-in [:connections :errors key] (str error))
               (update-in [:connections :pending] disj key))})))

(defn capture-live-text
  "One line for the capture tracks in Live, the last send and the playback
  return (the :live part of show/capture-action! :status)."
  [{:keys [desired setup sent focus playback]}]
  (let [status #(some-> % name)
        tracks (or (seq (:tracks setup)) (:tracks desired))
        names (str/join ", " (map #(str (:name %) " (ch " (:channel %) ")") tracks))]
    (str (cond (nil? tracks) "Capture tracks not set up in Live"
               (nil? setup) (str "Saved capture tracks " names " · set up in Live to bind playback")
               (:ready? setup) (str "Capture tracks ready in Live: " names)
               :else (str "Capture tracks " names " · " (count (:problems setup))
                          (if (= 1 (count (:problems setup))) " problem in Live" " problems in Live")))
         (cond (:live-mode-return? playback) " · playback return active in Live mode"
               (and (:bound? playback) (= "live" (some-> (:surface-mode playback) name)) (nil? (:companion-host? playback)))
               " · playback return in Live mode: waiting for the companion's status"
               (and (:bound? playback) (= "live" (some-> (:surface-mode playback) name)))
               " · playback return paused in Live mode: the companion lost its capture track, set up again"
               (:bound? playback) " · playback returns to the show"
               (:stale playback) " · Live's tracks changed: set up again to bind playback")
         (let [dropped (+ (or (:dropped playback) 0) (or (:unbound-dropped playback) 0))]
           (when (pos? dropped) (str " · " dropped (if (= 1 dropped) " playback event" " playback events") " dropped")))
         (when sent (str " · last send " (if (= "sent" (status (:status sent)))
                                            (str "wrote " (count (:clips sent)) (if (= 1 (count (:clips sent))) " clip" " clips"))
                                            (str (status (:status sent)) (some->> (:code sent) status (str " · "))))))
         (when focus (str " · clip " (if (= "executed" (status (:status focus)))
                                       "open in Live"
                                       (str "not opened · " (or (some-> (:code focus) status) (status (:status focus))))))))))

(defn capture-text
  "One line describing the server's capture summary (the same operation as
  show/capture-phrase! at the REPL)."
  [{:keys [status bars notes cues lane-points capture-id message]}]
  (if (= "captured" (some-> status name))
    (str "Capture " capture-id " · " bars (if (= 1 bars) " bar · " " bars · ") notes
         (if (= 1 notes) " activation of " " activations of ") (str/join ", " (map #(if (keyword? %) (name %) (str %)) cues))
         " · " lane-points (if (= 1 lane-points) " parameter move" " parameter moves"))
    (or message "Nothing ran in the captured bars")))
(rf/reg-event-fx :connections/live-runs-refresh
  (fn [{:keys [db]} _]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :live-runs)
             (update-in [:connections :errors] dissoc :live-runs))
     :fx [(req db :live-runs "/api/live-runs" nil :connections/live-runs-loaded)]}))

(rf/reg-event-fx :connections/live-runs-loaded
  (fn [{:keys [db]} [_ request-token _ result]]
    (when (current? db request-token)
      {:db (-> db (update-in [:connections :pending] disj :live-runs)
               (assoc-in [:connections :live-runs] result))})))

(rf/reg-event-fx :connections/live-runs-sync
  (fn [{:keys [db]} _]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :live-runs-sync)
             (update-in [:connections :errors] dissoc :live-runs-sync))
     :fx [[:studio/http {:path "/api/live-runs/sync" :body {} :timeout-ms 30000
                         :on-success [:connections/live-runs-synced (token db) :live-runs-sync]
                         :on-failure [:connections/failed (token db) :live-runs-sync]}]]}))

(rf/reg-event-fx :connections/live-runs-synced
  (fn [{:keys [db]} [_ request-token _ result]]
    (when (current? db request-token)
      {:db (-> db (update-in [:connections :pending] disj :live-runs-sync)
               (assoc-in [:connections :live-runs-sync] result))
       :dispatch-n [[:connections/live-runs-refresh] [:connections/parameter-devices-refresh]]})))

;; Parameter devices on run tracks (#625): the projection show/live-parameter-devices returns.
(rf/reg-event-fx :connections/parameter-devices-refresh
  (fn [{:keys [db]} _]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :parameter-devices)
             (update-in [:connections :errors] dissoc :parameter-devices))
     :fx [(req db :parameter-devices "/api/live-parameter-devices" nil :connections/parameter-devices-loaded)]}))

(rf/reg-event-fx :connections/parameter-devices-loaded
  (fn [{:keys [db]} [_ request-token _ result]]
    (when (current? db request-token)
      {:db (-> db (update-in [:connections :pending] disj :parameter-devices)
               (assoc-in [:connections :parameter-devices] result))})))

;; A shared parameter frame (#625): the view subscribes while mounted and reads
;; the newest frame; the server renders once for every compatible view.
(rf/reg-event-fx :connections/frame-subscribe
  (fn [{:keys [db]} [_ request]]
    {:fx [(req db :frame-preview "/api/parameter-frames/subscribe" (assoc request :consumer "studio-connections")
               :connections/frame-subscribed)]}))

(rf/reg-event-fx :connections/frame-subscribed
  (fn [{:keys [db]} [_ request-token _ result]]
    (when (current? db request-token)
      {:db (assoc-in db [:connections :frame-preview] result)})))

(rf/reg-event-fx :connections/frame-unsubscribe
  (fn [{:keys [db]} [_ lease]]
    {:db (update db :connections dissoc :frame-preview)
     :fx (if lease [(req db :frame-preview "/api/parameter-frames/unsubscribe" {:lease lease} :connections/frame-unsubscribed)] [])}))

(rf/reg-event-fx :connections/frame-unsubscribed (fn [_ _] nil))

(rf/reg-event-fx :connections/launcher-refresh
  (fn [{:keys [db]} _]
    (let [page-id (get-in db [:ui :page-id])]
      {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :launcher)
               (update-in [:connections :errors] dissoc :launcher))
       :fx [(req db :launcher (str "/api/live-launcher" (when page-id (str "?page-id=" (js/encodeURIComponent (str page-id)))))
                 nil :connections/launcher-loaded)]})))

(rf/reg-event-fx :connections/launcher-loaded
  (fn [{:keys [db]} [_ request-token _ result]]
    (when (current? db request-token)
      {:db (-> db (update-in [:connections :pending] disj :launcher)
               (assoc-in [:connections :launcher] result))})))

(defn launcher-timeout-ms
  "How long Studio waits for Set up in Live or Write pad clip. The host sends
  up to three operations through the Live bridge, each waiting at most 1 s
  plus four bridge timeouts, so the client outlasts that."
  [s]
  (let [bridge-timeout (get-in s [:sync :config :live :timeout-ms] 2000)]
    (+ 5000 (* 3 (+ 1000 (* 4 bridge-timeout))))))

(rf/reg-event-fx :connections/launcher-action
  (fn [{:keys [db]} [_ operation]]
    (let [page-id (get-in db [:ui :page-id])]
      {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :launcher)
               (update-in [:connections :errors] dissoc :launcher))
       :fx [[:studio/http {:path (str "/api/live-launcher/" (name operation))
                           :body (cond-> {} page-id (assoc :page-id (str page-id)))
                           :timeout-ms (launcher-timeout-ms (state db))
                           :on-success [:connections/launcher-acted (token db) :launcher]
                           :on-failure [:connections/launcher-failed (token db) :launcher]}]]})))

(rf/reg-event-fx :connections/launcher-failed
  ;; Show the failure, then the projection: the host keeps what it did.
  (fn [{:keys [db]} [_ request-token key error]]
    (when (current? db request-token)
      {:db (-> db (assoc-in [:connections :errors key] (str error))
               (update-in [:connections :pending] disj key))
       :dispatch [:connections/launcher-refresh]})))

(rf/reg-event-fx :connections/launcher-acted
  ;; The host answers with the setup or clip result; show the projection again.
  (fn [{:keys [db]} [_ request-token _ _]]
    (when (current? db request-token)
      {:db (update-in db [:connections :pending] disj :launcher)
       :dispatch [:connections/launcher-refresh]})))

(defn- plural [n one many] (str n " " (if (= 1 n) one many)))

(defn- id-text [x] (if (keyword? x) (name x) (str x)))

(defn launcher-text
  "One line summarizing the cue launcher (the same projection as
  show/live-launcher at the REPL)."
  [{:keys [layout pads setup clip elsewhere unmapped]}]
  (let [playing (count (filter :cue-id pads))
        loose (+ (count elsewhere) (count unmapped))]
    (str (if (= "rows" (id-text layout)) "Rows of eight" "Push 64 Pads") " · "
         playing " of " (count pads) " pads play cues"
         (when (pos? loose) (str " · " (plural loose "cue is" "cues are") " not under its pad"))
         " · " (cond (nil? setup) "not set up in Live"
                     (:ready? setup) (str "set up in Live as " (:name setup))
                     :else (str (plural (count (:problems setup)) "setup problem" "setup problems") " in Live"))
         (when (and clip (= "executed" (some-> (:status clip) id-text)))
           (str " · last pad clip " (plural (:notes clip) "hit" "hits"))))))

(defn launcher-problems
  "Setup problems as lines, one per kind: pad problems list their notes."
  [problems]
  (for [[code group] (sort-by (comp id-text key) (group-by (comp id-text :code) problems))
        :let [notes (keep :note group)]]
    (if (seq notes)
      (str code " · " (if (= 1 (count notes)) "note " "notes ") (str/join ", " notes)
           (when (= 1 (count group)) (some->> (:expected (first group)) (str " · "))))
      (str/join " · " (cons code (keep #(some-> (:expected %) str) group))))))

(defn pad-rows
  "The launcher's 64 pads as eight rows of eight, top row first, as Push's
  64 Pads layout shows them."
  [pads]
  (mapv vec (partition-all 8 (sort-by (fn [{[x y] :cell}] [y x]) pads))))

(defn- color-css [n]
  (when (number? n) (str "#" (.padStart (.toString (js/Math.round n) 16) 6 "0"))))

(defn live-runs-text
  "One line summarizing the run record (the same projection as show/live-runs
  at the REPL)."
  [{:keys [channels takes running mirror truncated? shown playback-events]}]
  (let [clips (mapcat :takes (mapcat :lanes channels))
        in-live (count (filter #(= "in-live" (some-> % :clip :status name)) clips))]
    (if (zero? (or takes 0))
      "Nothing has run yet"
      (str (plural (count channels) "launched cue" "launched cues") " · " (plural takes "take" "takes")
           (when (pos? (or running 0)) (str " (" running " running)"))
           " · " (if mirror (str in-live " of " (count clips) " in Live") "not synced with Live")
           (when truncated? (str " · newest " shown " shown"))
           (when (pos? (or (:dropped playback-events) 0))
             (str " · " (plural (:dropped playback-events) "playback event" "playback events") " dropped"))))))

(defn- beat-text [b] (if (number? b) (.toFixed b 2) "—"))

(defn take-text
  "One take: run number, start beat, held beats and where its clip is."
  [{:keys [run start-beat length-beats phase clip]}]
  (str "run " run " · beat " (beat-text start-beat) " · "
       (if length-beats (str "held " (beat-text length-beats)) (name phase))
       " · " (case (some-> clip :status name)
               "in-live" "in Live"
               "recording" "recording"
               "not-in-live" "not in Live yet"
               (some-> clip :status name))))

(rf/reg-event-fx :connections/action-complete
  (fn [{:keys [db]} [_ request-token operation result]]
    (when (current? db request-token)
      (let [start? (= operation :audio-start)
            rejected? (false? (:accepted? result))
            accepted-start? (and start? (not rejected?))
            {:keys [audio audio-start-from-run]} (state db)
            current-run (:run-id audio)
            ;; The status at click time and a push for this receipt are both compatible with it.
            superseded? (and current-run (not= current-run audio-start-from-run)
                             (not= current-run (:run-id result)))
            config (when accepted-start? (:config (if superseded? audio result)))]
        {:db (cond-> (update-in db [:connections :pending] disj operation)
               start? (update :connections dissoc :audio-start-from-run)
               accepted-start? (update :connections assoc :audio-dirty? false :audio-form-loaded? (boolean config))
               config (assoc-in [:connections :audio-form] (audio-form config))
               (and (= operation :reference-select-profile) (= "accepted" (:status result)))
               (update :connections dissoc :profile-choice)
               rejected? (assoc-in [:connections :errors operation] "The connection could not accept that action. Check its current status."))}))))
(rf/reg-event-fx :connections/audio-start
  (fn [{:keys [db]} _]
    (try {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :audio-start)
                  (assoc-in [:connections :audio-start-from-run] (get-in db [:connections :audio :run-id]))
                  (update-in [:connections :errors] dissoc :audio-start))
          :fx [(req db :audio-start "/api/audio/start" (audio-payload db) :connections/action-complete)]}
         (catch :default error {:db (assoc-in db [:connections :errors :audio-start] (events/error-message error))}))))
(rf/reg-event-db :connections/select-port
  (fn [db [_ direction value]]
    (let [{:keys [capability] :as fields} (midi-fields direction)
          port (some #(when (and (capability %) (= value (midi-port-value %))) %) (:ports (state db)))]
      (-> db (update-in [:connections :sync-form :midi] set-midi-port fields port)
          (assoc-in [:connections :sync-dirty?] true)))))
(rf/reg-event-db :connections/select-audio-input
  (fn [db [_ value]]
    (let [mixer (exact-audio-input (:inputs (state db)) value)]
      (-> db (assoc-in [:connections :audio-form :input] value)
          (assoc-in [:connections :audio-form :expected-name] (:name mixer))
          (assoc-in [:connections :audio-dirty?] true)))))
(rf/reg-event-db :connections/select-audio-width
  (fn [db [_ value]]
    (let [form (:audio-form (state db))
          width (js/Number value)
          channel (js/Number (:input-channel form))]
      (-> db
          (assoc-in [:connections :audio-form]
                    (cond-> (assoc form :channels value)
                      (or (= 1 width) (not (pcm/valid-layout? width channel))) (assoc :input-channel "")))
          (assoc-in [:connections :audio-dirty?] true)))))
(rf/reg-event-db :connections/pairing
  (fn [db [_ enabled?]]
    (-> db (assoc-in [:connections :sync-form :live :pairing]
                    (when enabled? {:track-index "0" :clip-slot-index "0" :rack-device-index "0"}))
        (assoc-in [:connections :sync-dirty?] true))))
(rf/reg-event-db :connections/peer
  (fn [db [_ index]]
    (assoc-in (assoc-in db [:connections :sync-dirty?] true) [:connections :sync-form :beat-link :peer]
              (when (seq index) (select-keys (get-in db [:connections :sync :peers (js/parseInt index 10)])
                                              [:device-number :address :hardware-address :device-name])))))
(rf/reg-event-db :connections/mapping-add
  (fn [db [_ kind]]
    (let [rows (get-in db [:connections kind] []) used (set (map #(js/parseInt (:control %) 10) rows))
          next-control (first (remove used (range (if (= kind :notes) 36 0) 128)))
          cue-id (:id (first (get-in db [:show :cues])))]
      (if (and next-control cue-id)
        (-> db (update-in [:connections kind] (fnil conj [])
                         {:control (str next-control) :cue-id cue-id :mode "one-shot" :duration-value "1" :duration-unit "beats"
                          :param "level" :low "0" :high "1"})
            (assoc-in [:connections :sync-dirty?] true)) db))))
(rf/reg-event-db :connections/mapping-edit
  (fn [db [_ kind index key value]]
    (-> db (assoc-in [:connections kind index key] value) (assoc-in [:connections :sync-dirty?] true))))
(rf/reg-event-db :connections/mapping-remove
  (fn [db [_ kind index]]
    (-> db (update-in [:connections kind] #(vec (concat (subvec % 0 index) (subvec % (inc index)))))
        (assoc-in [:connections :sync-dirty?] true))))

(defn- value-text [value & [digits]]
  (cond (nil? value) "—" (number? value) (.toFixed value (or digits 0)) :else (str value)))
(declare status-chip)

(defn output-payload [db]
  (let [form (merge {:mode "direct" :fade-ms 100 :latency-ms 25}
                    (get-in db [:show :settings :output :presentation])
                    (get-in db [:connections :output-form]))
        mode (:mode form) fade (finite! (:fade-ms form) "Fade duration")
        latency (finite! (:latency-ms form) "Buffer latency")]
    (when-not (and (contains? #{"direct" "hold-fade" "buffered-interpolation"} mode)
                   (pos? fade) (<= 0 latency (* 2 (:period-ms form 25))))
      (throw (js/Error. "Choose an output mode, a positive fade, and at most two frames of latency.")))
    (assoc form :fade-ms fade :latency-ms latency)))

(defn pause-form [db]
  (merge {:mode "show" :color [1.0 0.4 0.12] :level 0.08}
         (get-in db [:show :settings :output :pause-look])
         (let [{:keys [baseline form]} (get-in db [:connections :pause-save])]
           (when (= baseline (get-in db [:show :settings :output :pause-look])) form))
         (get-in db [:connections :pause-form])))

(rf/reg-sub :connections/pause-look (fn [db _] (pause-form db)))

(defn- color-hex [rgb]
  (str "#" (apply str (map #(.padStart (.toString (js/Math.round (* 255 %)) 16) 2 "0") rgb))))

(defn- color-components [hex]
  (mapv #(/ (js/parseInt (subs hex % (+ % 2)) 16) 255) [1 3 5]))

(rf/reg-event-fx :connections/save-pause
  (fn [{:keys [db]} _]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :pause)
             (assoc-in [:connections :pause-save] {:baseline (get-in db [:show :settings :output :pause-look])
                                                   :form (pause-form db) :draft (get-in db [:connections :pause-form])}))
     :fx [(req db :pause "/api/settings" {:scope "output" :values {:pause-look (pause-form db)}}
               :connections/settings-saved)]}))

(rf/reg-event-fx :connections/set-fog-control
  (fn [{:keys [db]} [_ values]]
    {:db (update-in db [:connections :pending] (fnil conj #{}) :fog-control)
     :fx [(req db :fog-control "/api/settings" {:scope "fog-control" :values values} :connections/settings-saved)]}))

(rf/reg-event-fx :connections/set-capacity
  (fn [{:keys [db]} [_ values]]
    {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :lighting-capacity)
             (assoc-in [:connections :capacity-draft] values))
     :fx [(req db :lighting-capacity "/api/settings" {:scope "lighting-capacity" :values values}
               :connections/settings-saved)]}))

(rf/reg-event-fx :connections/save-output
  (fn [{:keys [db]} _]
    (try
      {:db (-> db (update-in [:connections :pending] (fnil conj #{}) :output)
                (update-in [:connections :errors] dissoc :output))
       :fx [(req db :output "/api/settings" {:scope "output" :values {:presentation (output-payload db)}} :connections/settings-saved)]}
      (catch :default error {:db (assoc-in db [:connections :errors :output] (events/error-message error))}))))
(rf/reg-event-fx :connections/push-mode
  (fn [{:keys [db]} [_ mode]]
    (when (contains? #{"parameters" "audio" "simulator" "rig"} mode)
      {:db (update-in db [:connections :pending] (fnil conj #{}) :push-display)
       :fx [(req db :push-display "/api/settings"
                 {:scope "controllers" :values {:push-display (assoc (get-in db [:show :settings :controllers :push-display] {}) :mode mode)}}
                 :connections/settings-saved)]})))
(rf/reg-event-fx :connections/parameter-view
  (fn [{:keys [db]} [_ field value]]
    (when (case field
            :parameter-view (#{"auto" "spatial" "history" "controls"} value)
            :history-beats (#{0.5 1 2 4 8 16} value)
            :room-parameter-overlay? (boolean? value)
            false)
      (let [settings (assoc (get-in db [:show :settings :controllers :push-display] {}) field value)]
        {:db (update-in db [:connections :pending] (fnil conj #{}) :push-display)
         :fx [(req db :push-display "/api/settings" {:scope "controllers" :values {:push-display settings}}
                   :connections/settings-saved)]}))))
(rf/reg-event-fx :connections/settings-saved
  (fn [{:keys [db]} [_ request-token key _ack]]
    (when (current? db request-token)
      {:db (-> db (update-in [:connections :pending] disj key) (update-in [:connections :errors] dissoc key)
               (cond-> (and (= key :pause) (= (get-in db [:connections :pause-save :draft])
                                               (get-in db [:connections :pause-form])))
                       (update :connections dissoc :pause-form)
                       (= key :lighting-capacity) (update :connections dissoc :capacity-draft)))})))

(defn- pause-panel [pending?]
  (let [{:keys [mode color level]} @(rf/subscribe [:connections/pause-look])]
    [:section.panel
     [:div.form-body
      [:label "When playback stops"
       [:select#pause-mode {:value mode :disabled pending? :on-change #(edit! [:pause-form :mode] (text %))}
        [:option {:value "show"} "Use the running cues"]
        [:option {:value "blackout"} "Blackout"]
        [:option {:value "ambient"} "Ambient color"]]]
      (when (= mode "ambient")
        [:div.form-row
         [:label "Ambient color" [:input#pause-color {:type "color" :value (color-hex color) :disabled pending?
                                                      :on-change #(edit! [:pause-form :color] (color-components (text %)))}]]
         [:label (str "Brightness · " (js/Math.round (* 100 level)) "%")
          [:input#pause-level {:type "range" :min 0 :max 100 :step 1 :value (* 100 level) :disabled pending?
                               :on-change #(edit! [:pause-form :level] (/ (js/Number (text %)) 100))}]]])
      [:button#pause-save.button {:data-icon "check" :type "button" :disabled pending? :on-click #(rf/dispatch [:connections/save-pause])}
       "Apply pause lighting"]]]))

(rf/reg-sub ::output-clock-display
  :<- [:studio/clock-part :output-scheduler]
  (fn [{:keys [scheduled? last]} _]
    {:scheduled? scheduled?
     :message (when last
                (cond (:blackout? last) "Blackout is active."
                      (:waiting? last) "Waiting for a completed frame."
                      (:fallback? last) "Fallback active while rendering catches up."
                      :else "Completed frames are arriving."))}))

(defn- output-clock-text []
  [:span (if (:scheduled? @(rf/subscribe [::output-clock-display])) "independent clock" "manual output")])

(defn- output-clock-message []
  (when-let [message (:message @(rf/subscribe [::output-clock-display]))]
    [:p.small.muted message]))

(defn- output-panel [db s]
  (let [form (merge {:mode "direct" :fade-ms 100 :latency-ms 25}
                    (get-in db [:show :settings :output :presentation]) (:output-form s))
        pending? (contains? (:pending s) :output)
        mode (:mode form)]
    [:section.panel.output-connection
     [:div.form-body
      [:label "When rendering falls behind"
       [:select#output-mode {:value mode :disabled pending? :on-change #(edit! [:output-form :mode] (text %))}
        [:option {:value "direct"} "Hold the last frame"]
        [:option {:value "hold-fade"} "Gently fade the last frame"]
        [:option {:value "buffered-interpolation"} "Buffer and interpolate"]]]
      [:p.small.muted
       (case mode "hold-fade" "After a missed frame, fade emitted light while the next frame finishes. Fixture movement and discrete controls hold."
                  "buffered-interpolation" "Play a little behind the render clock and blend completed frames. If a frame is late, fade the held light output."
                  "Send completed frames in order and keep the last one unchanged during a delay.")]
      (when (not= mode "direct")
        [:div.form-row
         [:label "Fallback fade · ms" [:input#output-fade {:type "number" :min 1 :step 1 :value (:fade-ms form) :disabled pending?
                                                          :on-change #(edit! [:output-form :fade-ms] (text %))}]]
         (when (= mode "buffered-interpolation")
           [:label "Buffer latency · ms" [:input#output-latency {:type "number" :min 0 :max (* 2 (:period-ms form 25)) :step 1
                                                                :value (:latency-ms form) :disabled pending?
                                                                :on-change #(edit! [:output-form :latency-ms] (text %))}]])])
      [:button#output-save.button {:data-icon "check" :type "button" :disabled pending? :on-click #(rf/dispatch [:connections/save-output])} "Apply output mode"]
      [:p.small.muted "These are physical output deadlines. Cue, envelope and sequence timing remains musical."]
      [output-clock-message]
      [:label "Push display view"
       [:select#push-display-mode {:value (get-in db [:show :settings :controllers :push-display :mode] "parameters")
                                   :disabled (contains? (:pending s) :push-display)
                                   :on-change #(rf/dispatch [:connections/push-mode (text %)])}
        [:option {:value "parameters"} "Effect parameters"] [:option {:value "audio"} "Captured audio + encoder values"]
        [:option {:value "simulator"} "Room preview"] [:option {:value "rig"} "Rig view"]]]
      [:label.checkbox-label
       [checkbox/input
        {:id "push-room-parameter-overlay"
         :checked (get-in db [:show :settings :controllers :push-display :room-parameter-overlay?] true)
         :disabled (contains? (:pending s) :push-display)
         :on-change #(rf/dispatch [:connections/parameter-view :room-parameter-overlay? (.. % -target -checked)])}]
       "Show parameters over Room preview"]
      [:label "Parameter visualization"
       [:select {:value (get-in db [:show :settings :controllers :push-display :parameter-view] "auto")
                 :disabled (contains? (:pending s) :push-display)
                 :on-change #(rf/dispatch [:connections/parameter-view :parameter-view (text %)])}
        [:option {:value "auto"} "Automatic by type"] [:option {:value "spatial"} "3D space"]
        [:option {:value "history"} "Time graph"] [:option {:value "controls"} "Control values"]]]
      [:label "History window"
       [:select {:value (get-in db [:show :settings :controllers :push-display :history-beats] 4)
                 :disabled (contains? (:pending s) :push-display)
                 :on-change #(rf/dispatch [:connections/parameter-view :history-beats (js/Number (text %))])}
        (for [n [0.5 1 2 4 8 16]] ^{:key n} [:option {:value n} (str n " beats")])]]]]))

(defn- field [s path title & [attrs]]
  [:label title [:input (merge {:type "text" :value (get-in s path "") :on-change #(edit! path (text %))} attrs)]])

(defn- checkbox [s path title disabled?]
  [:label.checkbox-label [checkbox/input {:checked (boolean (get-in s path)) :disabled (boolean disabled?)
                                          :on-change #(edit! path (.. % -target -checked))}] title])

(defn- status-chip [active? title] [:span.connection-chip {:class (when active? "active")} [:i] title])

(defn- section-reference-panel [s]
  (let [{:keys [status reason configured? override? profiles selected-profile-id]} (:section-reference s)
        pending? (contains? (:pending s) :reference-reconnect)
        selecting? (contains? (:pending s) :reference-select-profile)
        selected (or selected-profile-id "")
        choice (get s :profile-choice selected)
        reapply? (and selected-profile-id (= "show-changed" reason))
        title (get {"unavailable" "Unavailable" "acquiring" "Acquiring"
                    "aligned" "Aligned" "ambiguous" "Ambiguous" "stale" "Stale"}
                   status "Loading")
        message (case reason
                  "not-configured" "No local mpv reference is configured."
                  "not-attached" "Connect to the configured local mpv player."
                  "show-changed" (if (seq profiles) "Apply the saved profile for the current show session."
                                     "Reconnect for this show session.")
                  "session-replaced" "The reference session changed."
                  "expired" "The last matching observation expired."
                  "no-profile-selected" "Select a saved profile to use as the track reference."
                  "waiting" "Waiting for a trusted position observation."
                  "confirming" "Confirming position observations."
                  "different-recording" "The position source reports a different recording or profile version."
                  "error" "The configured mpv connection is unavailable."
                  (some-> reason name (str/replace "-" " ")))]
    [:section.panel.track-reference-panel {:aria-label "Track reference"}
     [:div.form-body
      (when message [:p.small.muted {:role "status"} message])
      (when override? [:p.small.muted "Patterns suspended"])
      (if (seq profiles)
        [:<>
         [:label "Saved track profile"
          [:select#reference-profile {:value choice :disabled selecting?
                                      :on-change #(edit! [:profile-choice] (text %))}
           [:option {:value ""} "No saved profile"]
           (for [{:keys [id label]} profiles] ^{:key id} [:option {:value id} label])]]
         [:div.button-row
          [:button.button {:type "button" :disabled (or selecting? (and (= choice selected) (not reapply?)))
                           :on-click #(rf/dispatch [:connections/action :reference-select-profile choice])}
           (if selecting? "Applying…" "Apply profile")]]]
        [:div.button-row
         [:button#reference-reconnect.button {:type "button" :disabled (or (not configured?) pending?)
                                              :on-click #(rf/dispatch [:connections/action :reference-reconnect])}
          (if pending? "Reconnecting…" "Reconnect mpv")]])]]))

(defn- clock-panel [s]
  (let [transport @(rf/subscribe [:studio/transport])
        status (:sync (with-live s @(rf/subscribe [:connections/live]))) clock-projection (:clock status)
        clock (or (:clock clock-projection) (when (= "manual" (get-in status [:config :selected-source] "manual")) transport))
        source (or (:selected-source clock-projection) (get-in status [:config :selected-source]) "manual")]
    [:section.panel.clock-panel
     [:div.form-body
      [:label "Clock source" [:select#clock-source {:value source :disabled (or (nil? status) (boolean (get-in s [:pending :source])))
                                                   :on-change #(rf/dispatch [:connections/action :source (text %)])}
                              [:option {:value "manual"} "Manual · studio transport"]
                              (for [[section fallback title] [[:midi "midi-clock" "MIDI clock"] [:beat-link "beat-link" "Beat Link / Pro DJ Link"]
                                                             [:link "ableton-link" "Ableton Link"] [:live "ableton-live" "Ableton Live bridge"]]]
                                ^{:key section} [:option {:value (get-in status [:config section :source-id] fallback)} title])]]
      [:div.connection-metrics
       [:div [:span "Tempo"] [:strong (value-text (:bpm clock) 1) [:small " BPM"]]]
       [:div [:span "Position"] [:strong (value-text (:beat clock) 2) [:small " beats"]]]
       [:div [:span "Source age"] [:strong (value-text (:source-age-ms clock) 0) [:small " ms"]]]
       [:div [:span "Confidence"] [:strong (if (number? (:confidence clock)) (str (js/Math.round (* 100 (:confidence clock))) "%") "—")]]]
      [:p.small.muted "Choose a source, then connect its adapter."]]]))

(defn- mapping-editor [s kind cues disabled?]
  [:details.connection-mappings
   [:summary (if (= kind :notes) "Drum pads → cues" "MIDI controllers → parameters")]
   (for [[index row] (map-indexed vector (get s kind))]
     ^{:key index}
     [:div.connection-mapping-row
      [:label (if (= kind :notes) "Note" "CC") [:input {:type "text" :input-mode "numeric" :value (:control row) :disabled disabled?
                                                         :aria-label (str (name kind) " " (inc index) " number")
                                                         :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :control (text %)])}]]
      [:label.checkbox-label [checkbox/input {:checked (not (:disabled? row)) :disabled disabled?
                                              :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :disabled? (not (.. % -target -checked))])}] "Enabled"]
      [:label "Cue" [:select {:value (:cue-id row) :disabled disabled? :aria-label (str (name kind) " " (inc index) " cue")
                              :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :cue-id (text %)])}
                     (for [cue cues] ^{:key (:id cue)} [:option {:value (:id cue)} (or (:name cue) (:id cue))])]]
      (if (= kind :notes)
        [:<>
         [:label "Launch" [:select {:value (:mode row) :disabled disabled?
                                    :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :mode (text %)])}
                           [:option {:value "one-shot"} "One-shot"] [:option {:value "held"} "Held"]
                           [:option {:value "persistent"} "Persistent"] [:option {:value "timed"} "Timed"]]]
         [:label "Duration"
          ;; Saving parses this with js/Number, so store the number, not "1/4".
          [knob/<step-knob> {:value (knob/number-value (:duration-value row)) :unit (:duration-unit row "beats")
                             :steps (remove zero? (knob/musical-steps (:duration-unit row "beats") (knob/musical-steps "beats")))
                             :positive? true :min 0 :disabled? disabled?
                             :label (str "Notes " (inc index) " duration")
                             :entry-label (str "notes " (inc index) " duration value")
                             :on-change (fn [n _] (rf/dispatch-sync [:connections/mapping-edit kind index :duration-value (str n)]))}]
          [:select {:aria-label "Mapping duration unit" :value (:duration-unit row) :disabled disabled?
                    :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :duration-unit (text %)])}
           (for [unit ["beats" "bars" "phrases" "ms"]] ^{:key unit} [:option {:value unit} unit])]]]
        [:<>
         [:label "Clip note" [:input {:value (str (:lane-note row)) :input-mode "numeric" :disabled disabled?
                                      :aria-label "Parameter velocity lane pitch"
                                      :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :lane-note (text %)])}]]
         [:label "Parameter" [:input {:value (:param row) :disabled disabled? :placeholder "level"
                                      :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index :param (text %)])}]]
         [:label "Range" [:div.connection-bounds
                           (for [[key label] [[:low "Minimum"] [:high "Maximum"]]]
                             ^{:key key} [:input {:type "text" :input-mode "decimal" :value (get row key) :aria-label label :disabled disabled?
                                                  :on-change #(rf/dispatch-sync [:connections/mapping-edit kind index key (text %)])}])]]])
      [:button.icon-button {:data-icon "x" :type "button" :aria-label (str "Remove mapping " (inc index)) :disabled disabled?
                            :on-click #(rf/dispatch [:connections/mapping-remove kind index])}]])
   [:button.text-button {:data-icon "plus" :type "button" :disabled disabled? :on-click #(rf/dispatch [:connections/mapping-add kind])}
    (if (= kind :notes) "Add pad mapping" "Add parameter mapping")]])

(defn- midi-panel [s disabled?]
  [:section.panel
   [:div.form-body
    (case (get-in s [:sync :midi-connection :state])
      "connected" [status-chip true "MIDI connected"]
      "disconnected" [:p.connection-error {:role "status"} "MIDI connection lost. Use Disconnect, then Connect, on the Adapters row."]
      nil)
    [:div.form-row
     (for [[direction title capability] [[:input "Input port" :input?] [:output "Output port" :output?]]
           :let [midi (get-in s [:sync-form :midi])
                 fields (midi-fields direction)
                 port (selected-midi-port (:ports s) midi fields)
                 missing? (and (midi-selection? midi fields) (nil? port))]]
       ^{:key direction} [:label title
                           [:select {:id (str "midi-" (name direction))
                                     :value (cond missing? "missing" port (midi-port-value port) :else "")
                                     :disabled disabled?
                                     :on-change #(rf/dispatch-sync [:connections/select-port direction (text %)])}
                            [:option {:value ""} "Not connected"]
                            (when missing? [:option {:value "missing" :disabled true} "Saved port unavailable · choose again"])
                            (for [port (filter capability (:ports s))]
                              ^{:key (midi-port-value port)} [:option {:value (midi-port-value port)}
                                                            (str (:index port) " · " (:name port))])]])]
    [checkbox s [:sync-form :midi :control?] "Use mapped notes and controllers to perform cues" disabled?]
    [:p.small.muted "CoreMIDI selections keep their device identity. A missing saved port requires reselection."]]])

(defn- beat-link-panel [s disabled?]
  (let [peers (get-in s [:sync :peers]) selected (get-in s [:sync-form :beat-link :peer])
        index (first (keep-indexed #(when (pairing/matches-pairing? selected %2) %1) peers))]
    [:section.panel
     [:div.form-body
      [:label "Paired player" [:select#beat-link-peer {:value (if (some? index) (str index) "") :disabled disabled?
                                                      :on-change #(rf/dispatch-sync [:connections/peer (text %)])}
                              [:option {:value ""} (if selected (str "Saved: " (:device-name selected) " · " (:address selected)) "No player selected")]
                              (for [[i peer] (map-indexed vector peers)] ^{:key i}
                                [:option {:value (str i)} (str (:device-number peer) " · " (:device-name peer) " · " (:address peer))])]]
      [checkbox s [:sync-form :beat-link :align-bars?] "Align to the player's bar position" disabled?]
      [checkbox s [:sync-form :beat-link :status?] "Request player status (announces a virtual device)" disabled?]
      [:p.small.muted "Connect to discover players. Disconnect before changing the pairing. Passive beat/device reception is the default; status mode also sends network announcements."]]]))

(defn- link-panel [s disabled?]
  [:section.panel
   [:div.form-body
    [field s [:sync-form :link :port] "Local Carabiner port"
     {:id "link-port" :type "number" :min 1 :max 65535 :disabled disabled?}]
    [checkbox s [:sync-form :link :follow-transport?] "Follow Link play and stop" disabled?]
    [:p.small.muted "Enable Link and Start Stop Sync in Live, then select Ableton Link as the show clock. Turn off transport following to operate the show’s play button independently."]]])

(defn- live-panel [s cues disabled?]
  (let [live (get-in s [:sync-form :live]) recording (get-in s [:sync :recording]) execution (get-in s [:sync :last-execution])
        active? (and (get-in s [:sync :active?]) (:enabled? live))]
    [:section.panel.live-connection
     [:div.form-body
      [field s [:sync-form :live :endpoint] "Local bridge endpoint" {:id "live-endpoint" :type "url" :disabled disabled?}]
      [field s [:sync-form :live :bridge-id] "Bridge identity" {:id "live-bridge-id" :disabled disabled?}]
      [:p.small.muted "Connect the local Live bridge explicitly. This endpoint must use loopback HTTP on the computer running the studio."]
      [:div.form-row
       [:label "Recording route" [:select#live-record-route {:value (:record-route live) :disabled disabled?
                                                             :on-change #(edit! [:sync-form :live :record-route] (text %))}
                                  [:option {:value "bridge"} "Bridge · confirmed clip writes"] [:option {:value "midi"} "MIDI · delivery only"]]]
       [field s [:sync-form :live :channel] "MIDI channel · 1–16" {:id "live-channel" :input-mode "numeric" :disabled disabled?}]]
      [:label.checkbox-label [checkbox/input {:checked (:automap? live true) :disabled disabled?
                                              :on-change #(edit! [:sync-form :live :automap?] (.. % -target -checked))}]
       "Map this cue page and its parameters when saving"]
      [:label.checkbox-label [checkbox/input {:checked (boolean (:pairing live)) :disabled disabled?
                                               :on-change #(rf/dispatch-sync [:connections/pairing (.. % -target -checked)])}]
       "Pair a track, clip slot and drum rack"]
      (when (:pairing live)
        [:div.connection-pairing
         [:label "Destination" [:select {:value (if (contains? (:pairing live) :arrangement-index) "arrangement" "session") :disabled disabled?
                                         :on-change #(let [k (if (= "arrangement" (text %)) :arrangement-index :clip-slot-index)]
                                                       (edit! [:sync-form :live :pairing]
                                                              (assoc (dissoc (:pairing live) :clip-slot-index :arrangement-index :expected-clip-name) k "0")))}
                                [:option {:value "session"} "Session clip"] [:option {:value "arrangement"} "Arrangement clip"]]]
         [:div.form-row
          [field s [:sync-form :live :pairing :track-index] "Track index · from 0" {:id "live-track" :input-mode "numeric" :disabled disabled?}]
          [field s [:sync-form :live :pairing (if (contains? (:pairing live) :arrangement-index) :arrangement-index :clip-slot-index)] "Clip index · from 0" {:id "live-slot" :input-mode "numeric" :disabled disabled?}]
          [field s [:sync-form :live :pairing :rack-device-index] "Rack device index · optional" {:id "live-rack" :input-mode "numeric" :disabled disabled?}]]
         [:div.form-row
          [field s [:sync-form :live :pairing :expected-track-name] "Expected track name · optional" {:disabled disabled?}]
          [field s [:sync-form :live :pairing :expected-clip-name] "Expected clip name · optional" {:disabled disabled?}]]])
      [:label "Pad layout"
       [:select#live-pad-layout {:value (id-text (or (:pad-layout live) "push-64-pads")) :disabled disabled?
                                 :on-change #(edit! [:sync-form :live :pad-layout] (text %))}
        [:option {:value "push-64-pads"} "Push 64 Pads · cells match Push's drum grid"]
        [:option {:value "rows"} "Rows of eight · earlier shows"]]]
      [:p.small.muted "New pad assignments follow this layout. Existing assignments keep their notes, so recorded clips still address the same cues."]
      [:div.button-row
       (for [[mode title] [["lighting" "Lighting mode"] ["live" "Live mode"]]]
         ^{:key mode} [:button.button {:type "button" :disabled (not active?) :aria-pressed (= mode (get-in s [:sync :config :live :mode]))
                                      :on-click #(rf/dispatch [:connections/action :handoff mode])} title])]
      [:p.small.muted (cond (true? (:recording? recording)) "Live is recording. Accepted lighting actions follow the configured recording route."
                           (map? recording) "Live status received; recording is inactive." :else "No Live recording status received yet.")]
      (when (and active? (:destination-id recording))
        [:div.form-row
         [field s [:arrangement-beat] "Arrangement start · song beats" {:id "live-arrangement-beat" :input-mode "decimal"}]
         [:button.button {:data-icon "map-pin" :type "button" :disabled (or (:recording? recording) (str/blank? (:arrangement-beat s)))
                          :on-click #(rf/dispatch [:connections/action :arrange (:arrangement-beat s)])} "Place clip in Arrangement"]])
      (when execution [:p.small.muted (str "Last write: " (:status execution) (when (:clip-write-confirmed? execution) " · clip write confirmed"))])
      (when active?
        [:details.connection-mappings
         [:summary "Live automation sources"]
         [:p.small.muted "Select a knob, mixer fader or send in Live, name the source, then map it in the patchbay."]
         [:div.form-row
          [field s [:parameter-source-name] "Source name" {:placeholder "filter-cutoff" :max-length 64}]
          [:button.button {:data-icon "ear" :type "button" :disabled (not (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]{0,63}" (:parameter-source-name s "")))
                           :on-click #(rf/dispatch [:connections/action :learn-parameter (:parameter-source-name s)])}
           "Learn selected parameter"]]
         (for [{:keys [id reason]} (get-in s [:sync :parameter-watch :skipped])]
           ^{:key id} [:p.connection-error {:role "status"} (str (events/wire-id id) " · " reason)])
         (for [[id spec] (sort-by (comp str key) (get-in s [:sync :config :live :observed-parameters]))]
           ^{:key id} [:div.form-row
                       [:span (str (events/wire-id id) " · " (:track-name spec) " / " (:device-name spec) " / " (:name spec))]
                       [:button.text-button {:data-icon "x" :type "button" :on-click #(rf/dispatch [:connections/action :forget-parameter (events/wire-id id)])}
                        "Forget"]])])
      (when (seq (:unmapped s))
        [:details.connection-mappings [:summary (str "Unassigned cue and parameter mappings · " (count (:unmapped s)))]
         (for [{:keys [cue-id param reason]} (:unmapped s)]
           ^{:key [cue-id param]} [:p.small (str cue-id (when param (str " / " param)) " · " reason)])])
      [mapping-editor s :notes cues disabled?] [mapping-editor s :parameters cues disabled?]]]))

(defn- clock-estimate [ppm correction-ms]
  (when (and (js/Number.isFinite ppm) (js/Number.isFinite correction-ms))
    (let [ppm-text (value-text ppm)
          rounded-ppm (js/Number ppm-text)
          correction (value-text correction-ms 2)]
      (str (when (pos? rounded-ppm) "+") (if (zero? rounded-ppm) "0" ppm-text)
           " ppm · " (if (= "-0.00" correction) "0.00" correction) " ms"))))

(defn- clock-drift-text [audio]
  (let [{:keys [tracking? state ppm correction-ms]} (get-in audio [:metrics :clock-drift])
        state (some-> state name)
        reason (when tracking?
                 (case state
                   "behind" "catching up"
                   "out-of-bound" "out of bound"
                   nil))
        reading (cond
                  (false? tracking?) "host clock"
                  (not tracking?) nil
                  (= state "measuring") "measuring"
                  :else (clock-estimate ppm correction-ms))
        invalid? (or reason (false? (:timing-valid? audio)))
        parts (keep identity [reading reason (when invalid? "timing invalid")])]
    (if (seq parts) (str/join " · " parts) "—")))

(defn- audio-level []
  (let [features (:features (:audio (with-live {:audio {}} @(rf/subscribe [:connections/live]))))]
    [:div.audio-level [:label {:html-for "audio-level"} "Signal energy · RMS"] [:meter#audio-level {:min 0 :max 1 :value (max 0 (min 1 (:rms features 0)))}]]))

(defn- audio-readouts
  "Capture levels and counters, which change on every frame while audio
  runs: only this part of the panel follows the :connections lane."
  [audio]
  (let [audio (:audio (with-live {:audio audio} @(rf/subscribe [:connections/live])))
        features (:features audio) metrics (:metrics audio)
        clock-drift (clock-drift-text audio)]
    [:<>
     [:div.connection-metrics
      [:div [:span "Level"] [:strong (value-text (:energy-dbfs features) 1) [:small " dBFS"]]]
      [:div [:span "Confidence"] [:strong (if (number? (:confidence features)) (str (js/Math.round (* 100 (:confidence features))) "%") "—")]]
      [:div [:span "Events"] [:strong (value-text (or (:received-event-count audio) (:events metrics)))]]
      [:div [:span "Blocks"] [:strong (value-text (:blocks metrics))]]
      [:div.connection-clock-drift
       [:span (if (and (not (:running? audio)) (not= "—" clock-drift)) "Last clock drift" "Clock drift")]
       [:strong clock-drift]]]
     (when features [:p.small.muted (str "Energy: " (:energy-class features) " · " (if (:breakdown? features) "low-energy passage" "normal passage")
                                       " · input age " (value-text (:input-age-ms features)) " ms")])]))

(defn- audio-panel [s]
  (let [audio (:audio s) running? (contains? #{"starting" "running" "stopping"} (:state audio))
        pending? (boolean (some (:pending s) [:audio-start :audio-stop]))
        width (js/Number (get-in s [:audio-form :channels]))
        {:keys [input expected-name]} (:audio-form s)
        mixer (selected-audio-input s)
        missing? (and (seq input) (not= input "system")
                      (or (nil? mixer) (changed-audio-name? mixer expected-name)))
        selected (if mixer (audio-input-value mixer) input)]
    [:section.panel.audio-connection
     [:div.form-body
      [:label "Capture device" [:select#audio-input {:value (if missing? "missing" selected) :disabled (or running? pending?)
                                                     :on-change #(rf/dispatch-sync [:connections/select-audio-input (text %)])}
                                [:option {:value ""} "Choose an input…"] [:option {:value "system"} "System default input"]
                                (when missing? [:option {:value "missing" :disabled true} "Saved device unavailable · choose again"])
                                (for [mixer (:inputs s) :let [value (audio-input-value mixer)]] ^{:key value}
                                  [:option {:value value} (:name mixer)])]]
      [:div.form-row
       [field s [:audio-form :sample-rate] "Sample rate · Hz" {:id "audio-rate" :input-mode "numeric" :disabled (or running? pending?)}]
       [:label "PCM channels" [:select#audio-channels {:value (str width) :disabled (or running? pending?)
                                                      :on-change #(rf/dispatch-sync [:connections/select-audio-width (text %)])}
                               [:option {:value "1"} "1 · Mono"] [:option {:value "2"} "2 · Stereo"]
                               (for [n (range 3 (inc pcm/max-channels))]
                                 ^{:key n} [:option {:value (str n)} n])]]
       (when (and (> width 1) (pcm/valid-layout? width 1))
         [:label "Input channel"
          [:select#audio-input-channel {:value (str (get-in s [:audio-form :input-channel]))
                                        :disabled (or running? pending?)
                                        :on-change #(edit! [:audio-form :input-channel] (text %))}
           (if (= 2 width)
             [:option {:value "" :aria-label "Mix both stereo channels"} "Mix"]
             [:option {:value "" :aria-label "Select an input channel"} "Select"])
           (for [n (range 1 (inc width))]
             ^{:key n} [:option {:value (str n) :aria-label (str "Channel " n)} n])]])]
      [:details [:summary "Capture buffering"] [:div.form-row
                                               [field s [:audio-form :block-frames] "Frames per block" {:input-mode "numeric" :disabled (or running? pending?)}]
                                               [field s [:audio-form :buffer-blocks] "Buffer blocks" {:input-mode "numeric" :disabled (or running? pending?)}]]]
      [:div.button-row
       [:button#audio-start.button.primary (show-window/device-control {:data-icon "play" :type "button" :disabled (or (nil? audio) running? pending? (str/blank? (get-in s [:audio-form :input])))
                                             :on-click #(rf/dispatch [:connections/audio-start])}
                                            @(rf/subscribe [:show-window/preview-only])) "Start capture"]
       [:button#audio-stop.button {:data-icon "square" :type "button" :disabled (or (not running?) pending?)
                                  :on-click #(rf/dispatch [:connections/action :audio-stop])} "Stop capture"]]
      [audio-level]
      [audio-scope/panel]
      [stems/panel s]
      [audio-readouts audio]
      (when-let [error (or (:error audio) (:last-callback-error audio))] [:p.connection-error (:message error)])
      [:p.small.muted "Capture continues when you change views."]]]))

(defn- capture-panel [s]
  (let [{:keys [last live enabled?]} @(rf/subscribe [:connections/capture-status])
        download-id (:download-id last)
        attempt (:capture-attempt s)
        busy? (contains? (:pending s) :capture-live)
        bridge? (get-in s [:sync :active?])
        unavailable? (or busy? (not enabled?) (not bridge?))]
    [:section.panel {:aria-label "Capture"}
     [:div.form-body
      [:p.small.muted "Keep the last bars as an editable phrase. Send the displayed take to the Live capture tracks, or capture fresh bars and send them in one step."]
      [:div.button-row
       [:button#capture-phrase.button.primary {:data-icon "circle-dot" :type "button" :disabled (or (not enabled?) (contains? (:pending s) :capture))
                                               :on-click #(rf/dispatch [:connections/capture])} "Capture last bars"]
       (when download-id
         [:a#capture-download.button {:href (str "/api/capture/last.mid?take=" (js/encodeURIComponent download-id))
                                      :download true} "Download MIDI clip"])]
      (when last [:p.small {:role "status"} (capture-text (assoc last :status :captured))])
      (when attempt [:p.small {:role "status"} (capture-text attempt)])
      [:div.button-row
       [:button#capture-send-take.button {:data-icon "send" :type "button" :disabled (or unavailable? (nil? download-id))
                                          :on-click (when download-id
                                                      #(rf/dispatch [:connections/capture-live :send
                                                                     {:capture? false :download-id download-id}]))}
        "Send take to Live"]
       [:button#capture-send.button {:data-icon "circle-dot" :type "button" :disabled unavailable?
                                     :on-click #(rf/dispatch [:connections/capture-live :send {:capture? true}])}
        "Capture and send"]
       [:button#capture-setup.button {:data-icon "check" :type "button" :disabled unavailable?
                                      :on-click #(rf/dispatch [:connections/capture-live :setup])} "Set up capture tracks"]
       [:button#capture-focus.button {:data-icon "external-link" :type "button" :disabled (or unavailable? (empty? (get-in live [:sent :clips])))
                                      :on-click #(rf/dispatch [:connections/capture-live :focus])} "Open clip in Live"]]
      [:p.small {:role "status" :id "capture-live-status"} (capture-live-text live)]
      (for [line (launcher-problems (get-in live [:setup :problems]))]
        ^{:key line} [:p.connection-error.small line])
      (when-let [error (get-in s [:errors :capture-live])] [:p.connection-error.small error])
      (when-not bridge?
        [:p.small.muted "Connect the Live bridge to send captures (show/send-capture! at the REPL)."])]]))

(defn- launcher-panel [s]
  (let [{:keys [pads setup clip] :as launcher} (:launcher s)]
    [:section.panel {:aria-label "Cue launcher"}
     [:div.form-body
      [help/<help> "Cue launcher" "Launch cues from a Drum Rack in Live: each pad is the cue in that grid cell."
       "The rack is the selected cue page on the Live track the bridge's companion talks to, laid out as Push's 64 Pads layout. A clip of pad hits replays them without recording them again; hits played while a clip plays on that track count as playback."]
      [:div.button-row
       [:button#launcher-refresh.button {:data-icon "eye" :type "button" :disabled (contains? (:pending s) :launcher)
                                         :on-click #(rf/dispatch [:connections/launcher-refresh])} "Show pads"]
       [:button#launcher-setup.button {:data-icon "check" :type "button" :disabled (or (contains? (:pending s) :launcher) (not (get-in s [:sync :active?])))
                                       :on-click #(rf/dispatch [:connections/launcher-action :setup])} "Set up in Live"]
       [:button#launcher-write.button {:data-icon "pencil-line" :type "button" :disabled (or (contains? (:pending s) :launcher) (not (:ready? setup)))
                                       :on-click #(rf/dispatch [:connections/launcher-action :write-clip])} "Write pad clip"]]
      (when launcher
        [:<>
         [:p.small {:role "status"} (launcher-text launcher)]
         (into [:div.launcher-pads {:role "grid" :aria-label "Launcher pads"}]
               (for [row (pad-rows pads)]
                 (into [:div.launcher-row {:role "row"}]
                       (for [{:keys [note cue-id label live-color]} row]
                         ^{:key note}
                         [:div.launcher-pad {:role "gridcell" :class (when-not cue-id "empty")
                                             :title (str "Note " note (when cue-id (str " · " (or label (id-text cue-id)))))
                                             :style (when cue-id {:border-color (color-css live-color)})}
                          [:span.launcher-note note]
                          (when cue-id [:span.launcher-label (or label (id-text cue-id))])]))))
         (for [line (launcher-problems (:problems setup))]
           ^{:key line} [:p.connection-error.small line])
         (for [line (launcher-problems (:warnings setup))]
           ^{:key line} [:p.small.muted (str "Warning · " line)])
         (when (and clip (not= "executed" (some-> (:status clip) id-text)))
           [:p.connection-error.small (str "Pad clip " (id-text (:status clip)))])
         (when-not setup
           [:p.small.muted "Connect the Live bridge, then Set up in Live (show/setup-live-launcher! at the REPL) to put a Drum Rack after the companion and name its pads."])])]]))

(defn parameter-devices-text
  "One line per channel's devices on its run tracks (the projection of
  show/live-parameter-devices)."
  [{:keys [cue-id devices slots tracks unsupported]}]
  (let [placed (fn [{:keys [present missing stale]}]
                 (cond (seq missing) (str "drop " (plural (count missing) "Tolglow parameters device" "Tolglow parameters devices") " here")
                       (seq stale) "configuring"
                       (seq present) "ready"
                       :else "not synced"))]
    (str (id-text cue-id) " · " (plural (count (remove :retired? slots)) "slot" "slots") " on " (plural devices "device" "devices")
         (when (seq unsupported) (str " · " (count unsupported) " not in Live"))
         (when (seq tracks) (str " · " (str/join ", " (map #(str (:track-name %) ": " (placed %)) tracks)))))))

(defn slot-text
  "A slot as Live shows it: name, range or choices, and unit."
  [{:keys [name type min max choices unit places retired?]}]
  (if retired?
    (str name " (unused)")
    (str name " · "
         (if (= "enum" (id-text type))
           (str/join " / " choices)
           (str (if (number? min) (.toFixed min (if (= "int" (id-text type)) 0 (or places 3))) min) " – "
                (if (number? max) (.toFixed max (if (= "int" (id-text type)) 0 (or places 3))) max)
                (when unit (str " " unit)))))))

(defn- frame-preview
  "The shared parameter frame of one running instance, as the Live device
  and the Push display can mount it too."
  [instance-id param]
  (let [tick (r/atom 0)
        timer (atom nil)
        mounted-lease (atom nil)
        resubscribed (atom 0)
        request {:instance-id instance-id :param param :window-beats 4 :style "history" :width 320 :height 64
                 :dpr (min 2 (max 1 (or js/window.devicePixelRatio 1)))}]
    (r/create-class
     {:display-name "Shared parameter frame"
      :component-did-mount
      (fn [_]
        (reset! resubscribed (js/Date.now))
        (rf/dispatch [:connections/frame-subscribe request])
        (reset! timer (js/setInterval #(swap! tick inc) 250)))
      :component-will-unmount
      (fn [_]
        (js/clearInterval @timer)
        (rf/dispatch [:connections/frame-unsubscribe @mounted-lease]))
      :reagent-render
      (fn [_ _]
        (let [{:keys [lease shared?]} @(rf/subscribe [:connections/frame-preview])]
          (reset! mounted-lease lease)
          [:figure.parameter-frame
           (when lease
             [:img {:width 320 :height 64 :alt (str "Shared frame of " (id-text param))
                    ;; An image error is either 204 (no frame yet) or 410 (the lease
                    ;; expired while the tab was hidden or asleep). Only a 410
                    ;; subscribes again, at most every two seconds.
                    :on-error (fn [_]
                                (when (> (- (js/Date.now) @resubscribed) 2000)
                                  (-> (js/fetch (str "/api/parameter-frames/frame?latest=true&lease=" (js/encodeURIComponent lease)))
                                      (.then (fn [response]
                                               (when (and (= 410 (.-status response))
                                                          (> (- (js/Date.now) @resubscribed) 2000))
                                                 (reset! resubscribed (js/Date.now))
                                                 (rf/dispatch [:connections/frame-unsubscribe lease])
                                                 (rf/dispatch [:connections/frame-subscribe request]))))
                                      (.catch (fn [_] nil)))))
                    :src (str "/api/parameter-frames/frame?latest=true&lease=" (js/encodeURIComponent lease) "&n=" @tick)}])
           [:figcaption.small.muted (str (id-text param) " · 4 beats" (when shared? " · shared with another view"))]]))})))

(rf/reg-sub :connections/frame-preview (fn [db _] (get-in db [:connections :frame-preview])))

;; Only instance identities: the panel re-renders when a run starts or ends,
;; not on every state update.
(rf/reg-sub :connections/running-instances
  (fn [db _] (mapv #(select-keys % [:id :cue-id]) (get-in db [:show :instances]))))

(defn- parameter-devices-section [s instances]
  (let [{:keys [channels counts sends] :as devices} (:parameter-devices s)]
    [:div.parameter-devices
     [:div.button-row
      [:button#parameter-devices-refresh.button {:data-icon "eye" :type "button" :disabled (contains? (:pending s) :parameter-devices)
                                                 :on-click #(rf/dispatch [:connections/parameter-devices-refresh])} "Show parameter devices"]]
     (when devices
       [:<>
        (into [:ul.parameter-device-channels]
              (for [[index {:keys [cue-id slots banks] :as channel}] (map-indexed vector channels)
                    :let [running (some #(when (= (id-text cue-id) (id-text (:cue-id %))) %) instances)
                          first-slot (first (remove :retired? slots))
                          ;; One preview at a time: the first channel with a running instance.
                          previewed (first (keep-indexed (fn [i c] (when (some #(= (id-text (:cue-id c)) (id-text (:cue-id %))) instances) i)) channels))]]
                ^{:key (str cue-id)}
                [:li [:span.small (parameter-devices-text channel)]
                 (into [:ol.parameter-device-slots {:aria-label (str (id-text cue-id) " slots")}]
                       (for [slot slots] ^{:key (:slot slot)} [:li.small (slot-text slot)]))
                 [:p.small.muted (str "Banks: " (str/join " | " (map #(str/join " " (map (fn [i] (inc (mod i 32))) %)) (first banks))))]
                 (when (and running (= index previewed) first-slot (#{"float" "int"} (id-text (:type first-slot))))
                   ^{:key (str (:id running) (:param first-slot))}
                   [frame-preview (:id running) (id-text (:param first-slot))])]))
        [:p.small.muted (str "Values from Live: " (or (:applied counts) 0) " applied · " (or (:echo counts) 0) " echoes dropped · "
                             (or (:held counts) 0) " held by Tolglow · Tolglow writes sent: " (or (:executed sends) 0)
                             (when (pos? (or (:failed sends) 0)) (str " (" (:failed sends) " not sent)")))]])]))

(defn- live-runs-panel [s]
  (let [{:keys [channels mirror] :as runs} (:live-runs s)]
    [:section.panel {:aria-label "Live runs"}
     [:div.form-body
      [help/<help> "Live runs" "What actually ran, one take per run, synced to Live as clips."
       "One channel per launched cue and a lane for each overlapping run, grouped as the effect groups are. Each take becomes one clip on its cue's run track in Live."]
      [:div.button-row
       [:button#live-runs-refresh.button {:data-icon "eye" :type "button" :disabled (contains? (:pending s) :live-runs)
                                          :on-click #(rf/dispatch [:connections/live-runs-refresh])} "Show what ran"]
       [:button#live-runs-sync.button {:data-icon "refresh-cw" :type "button" :disabled (or (contains? (:pending s) :live-runs-sync) (not (get-in s [:sync :active?])))
                                       :on-click #(rf/dispatch [:connections/live-runs-sync])} "Sync to Live"]]
      (when runs
        [:<>
         [:p.small {:role "status"} (live-runs-text runs)]
         (into [:ul.live-runs]
               (for [{:keys [cue-id name group-path lanes]} channels]
                 ^{:key (str cue-id)}
                 [:li [:strong name] (when (seq group-path) [:span.small.muted (str " · in " (str/join " / " (map #(if (keyword? %) (cljs.core/name %) (str %)) group-path)))])
                  (into [:ul]
                        (for [{:keys [lane track-name takes]} lanes]
                          ^{:key lane}
                          [:li [:span.small track-name]
                           (into [:ul] (for [t takes] ^{:key (:take-id t)} [:li.small (take-text t)]))]))]))
         (for [{:keys [code name]} (:problems mirror)]
           ^{:key (str code name)} [:p.connection-error.small (str (cljs.core/name code) (when name (str " · " name)))])
         (when-not mirror
           [:p.small.muted "Sync to Live (show/sync-live-runs! at the REPL) mirrors the record into Live; this panel then shows each take's clip."])])
      [:p.small.muted "A Tolglow parameters device on a run track shows that effect's parameters as Studio does. Live automation on it steers the run; Sync writes each take's moves as its envelopes."]
      [parameter-devices-section s @(rf/subscribe [:connections/running-instances])]]]))

(defn- clock-reading
  "Tempo or confidence of the show clock, read from the frame lane here so
  only this cell re-renders at frame rate."
  [s part]
  (let [status (:sync (with-live s @(rf/subscribe [:connections/live])))
        clock (or (get-in status [:clock :clock])
                  (when (= "manual" (get-in status [:config :selected-source] "manual")) @(rf/subscribe [:studio/transport])))]
    [:span (case part
             :bpm (str (value-text (:bpm clock) 1) " BPM")
             :confidence (if (number? (:confidence clock)) (str (js/Math.round (* 100 (:confidence clock))) "%") "—"))]))

(def ^:private source-titles
  {"manual" "studio transport" "midi-clock" "MIDI clock" "beat-link" "Pro DJ Link" "ableton-link" "Ableton Link" "ableton-live" "Live bridge"})

(rf/reg-sub :connections/clock-state
  ;; The clock's lock state and source live on the frame lane, not in the
  ;; Connections state; this changes only when they do.
  :<- [:connections/live]
  (fn [live _] (select-keys (:sync-clock live) [:status :selected-source])))

(defn- clock-row [s]
  (let [{:keys [status selected-source]} @(rf/subscribe [:connections/clock-state])
        source (or selected-source (get-in s [:sync :config :selected-source]) "manual")]
    [row/row {:id "connections/clock" :title "Show clock" :status (if (= "locked" status) :success :info)
              :values [["from" (get source-titles source source)] ["" (when-not (= "manual" status) status)]
                       ["" [clock-reading s :bpm]] ["conf" [clock-reading s :confidence]]]}
     [clock-panel s]]))

(defn- adapter-status
  "A sync adapter's square: green while the session is up and it is enabled,
  blue when enabled but not connected, faint when off."
  [s section]
  (let [enabled? (get-in s [:sync-form section :enabled?])]
    (cond (and enabled? (get-in s [:sync :active?])) :success enabled? :info :else :faint)))

(def form-class
  "Body class for rows whose forms use the Connections form styles
  (connections.css)."
  "connection-form")

(defn- form-row [opts body] [row/row (assoc opts :body-class form-class) body])

(defn- adapter-row
  "One sync adapter. Its Enabled switch is the row's inline control, so the
  board shows at a glance what Connect will open."
  [s disabled? section {:keys [id title values]} body]
  [form-row {:id (str "connections/" id) :title title :status (adapter-status s section) :values values
             :control [checkbox s [:sync-form section :enabled?] "Enabled" disabled?]}
   body])

(defn- expressive-body [db] [expressive/panel (:show db)])

(defn- midi-port-names [s]
  (let [midi (get-in s [:sync-form :midi])
        names (keep (fn [direction] (:name (selected-midi-port (:ports s) midi (midi-fields direction)))) [:input :output])]
    (when (seq names) (str/join ", " (distinct names)))))

(defn- sync-row
  "The adapters' session: connect or disconnect every enabled adapter, and
  save the pairings without opening devices."
  [s]
  (let [active? (boolean (get-in s [:sync :active?])) pending? (boolean (seq (:pending s)))
        disabled? (or (nil? (:sync s)) active? pending?)
        preview-only @(rf/subscribe [:show-window/preview-only])]
    [row/row {:id "connections/sync" :title "Adapters" :status (if active? :success :faint)
              :values [["" (or (get-in s [:sync :state]) "loading")]]
              :control (if active?
                         ;; Keyed: one button turning into the other would keep
                         ;; focus, and a second Enter would undo the first.
                         ^{:key "stop"}
                         [:button#sync-stop.button {:data-icon "unplug" :type "button" :disabled pending?
                                                    :on-click #(rf/dispatch [:connections/action :stop])} "Disconnect"]
                         ^{:key "start"}
                         [:button#sync-start.button.primary (show-window/device-control
                                                              {:data-icon "plug" :type "button" :title "Connect every enabled adapter"
                                                               :disabled (or disabled? (not-any? #(get-in s [:sync-form % :enabled?]) [:midi :beat-link :link :live]))
                                                               :on-click #(rf/dispatch [:connections/configure true])}
                                                              preview-only) "Connect"])}
     [:div.connection-actions
      [show-window/device-note preview-only]
      [:p.small.muted "Connect opens every enabled adapter. Save keeps the pairings without opening devices."]
      [:div.button-row
       [:button#sync-save.button {:data-icon "save" :type "button" :disabled disabled? :on-click #(rf/dispatch [:connections/configure false])} "Save configuration"]
       [:button.button {:data-icon "refresh-cw" :type "button" :on-click #(rf/dispatch [:connections/refresh-devices])} "Refresh device lists"]]]]))

(def ^:private output-mode-titles
  {"direct" "hold last frame" "hold-fade" "fade last frame" "buffered-interpolation" "buffer and interpolate"})

(defn connection-view [db s]
  (let [active? (boolean (get-in s [:sync :active?])) pending? (boolean (seq (:pending s))) disabled? (or (nil? (:sync s)) active? pending?)
        audio (:audio s)
        midi-state (get-in s [:sync :midi-connection :state])
        reference (:section-reference s)
        sync-error (get-in s [:sync :last-error])
        ;; These three work through the Live bridge; the row says whether it is up.
        live-up? (= :success (adapter-status s :live))
        live-need {:status (if live-up? :success :faint) :values [["" (if live-up? "bridge connected" "needs Live bridge")]]}]
    [:section#view-connections.view
     [:div.view-heading [:h1 "Connections"]
      [row/view-filter {:placeholder "Filter devices, ports, settings…"}]]
     (for [[key message] (:errors s)]
       ^{:key key} [:p.connection-error {:role "status"} message])
     ;; Above the rows: the Adapters row may be closed.
     (when sync-error [:p.connection-error {:role "status"} (or (:message sync-error) (str sync-error))])
     [row/columns
      [[row/group {:id "timing" :title "Timing"}
        [clock-row s]
        [sync-row s]
        [adapter-row s disabled? :midi {:id "midi" :title "MIDI"
                                        :values [["" (midi-port-names s)] ["" (when (= "disconnected" midi-state) "connection lost")]]}
         [midi-panel s disabled?]]
        [adapter-row s disabled? :beat-link {:id "beat-link" :title "Pro DJ Link"
                                             :values [["players" (count (get-in s [:sync :peers]))]]}
         [beat-link-panel s disabled?]]
        [adapter-row s disabled? :link {:id "link" :title "Ableton Link"
                                        :values [["port" (get-in s [:sync-form :link :port])]]}
         [link-panel s disabled?]]]
       [row/group {:id "live" :title "Ableton Live"}
        [adapter-row s disabled? :live {:id "live-bridge" :title "Live bridge"
                                        :values [["" (when (get-in s [:sync :recording]) "recording")]]}
         [live-panel s (get-in db [:show :cues]) disabled?]]
        [form-row (assoc live-need :id "connections/launcher" :title "Cue launcher") [launcher-panel s]]
        [form-row (assoc live-need :id "connections/capture" :title "Capture") [capture-panel s]]
        [form-row (assoc live-need :id "connections/live-runs" :title "Live runs") [live-runs-panel s]]]
       [row/group {:id "audio" :title "Audio"}
        [form-row {:id "connections/audio-input" :title "Audio input" :status (if (:running? audio) :success :faint)
                   :values [["" (or (:state audio) "loading")]]}
         [audio-panel s]]
        [form-row {:id "connections/track-reference" :title "Track reference" :status (if (= "aligned" (:status reference)) :success :faint)
                   :values [["" (or (:status reference) "loading")]]}
         [section-reference-panel s]]
        [audio-lfo/row]]]
      [[row/group {:id "controllers" :title "Controllers and sensors"}
        [sensors/row db]
        [patchbay/row db]
        [row/row {:id "connections/expressive" :title "Expressive controllers"} [db-slice/view [[:show]] expressive-body]]]
       [row/group {:id "venue" :title "Venue"}
        [fog-control/row (contains? (:pending s) :fog-control)]
        [capacity/row (contains? (:pending s) :lighting-capacity)]
        [form-row {:id "connections/pause" :title "Paused lighting"
                   :values [["shows" (get {"show" "running cues" "blackout" "blackout" "ambient" "ambient colour"}
                                          (:mode @(rf/subscribe [:connections/pause-look])))]]}
         [pause-panel (contains? (:pending s) :pause)]]
        [audience/row]
        [invitation/row]]
       [row/group {:id "output" :title "Output"}
        [form-row {:id "connections/frame-delivery" :title "Frame delivery" :status :info
                   :values [["late frames" (get output-mode-titles (or (get-in s [:output-form :mode])
                                                                       (get-in db [:show :settings :output :presentation :mode]) "direct"))]
                            ["" [output-clock-text]]]}
         [output-panel db s]]
        [device-retirement/row]
        [compute-client/row]]
       [row/group {:id "agents" :title "Agents"}
        [agent-access/row]]]]]))

(def panel
  (r/create-class
    {:display-name "Connections"
     :component-did-mount (fn [_] (rf/dispatch [:connections/open]))
     :component-will-unmount (fn [_] (rf/dispatch [:connections/close]))
     :reagent-render (fn [db] [connection-view db @(rf/subscribe [:connections/state])])}))

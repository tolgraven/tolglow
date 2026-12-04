(ns tolglow.signal-tracks.session
  "Opt-in selected run capture for a show operator. The caller owns the
  arming token and submits an ordinary cue launch. Recording, finishing and
  saving use the same operations available to a REPL."
  (:require [tolglow.show :as show]
            [tolglow.signal-tracks :as signal-tracks]
            [tolglow.signal-tracks.recorder :as recorder]))

(defn- identity-of [runtime]
  {:runtime-id (:id runtime) :epoch (get-in @(:state runtime) [:model :epoch])})

(defn- wire-name [id] (if (keyword? id) (subs (str id) 1) id))

(defn- cue [runtime id]
  (let [cues (get-in @(:state runtime) [:model :registry :cues])]
    (or (get cues id) (some (fn [[key cue]] (when (= (wire-name id) (wire-name key)) cue)) cues))))

(defn- active? [capture] (#{:armed :launched :saving :save-failed} (:phase capture)))

(defn- terminal-capture [capture phase message]
  (when-not (= :expired phase)
    (-> capture (dissoc :writer :launch-reply :save-reply :bundle)
        (assoc :phase phase :message message))))

(defn- end-capture! [state capture phase message]
  (try (when-let [writer (:writer capture)] (recorder/cancel! writer))
       (finally (compare-and-set! state capture (terminal-capture capture phase message))))
  @state)

(defn- settlement [runtime expected {:keys [phase writer launch-reply save-reply identity launch-id] :as capture}]
  (cond
    (and capture (not= identity expected))
    {:phase :expired}

    (= :launched phase)
    (let [reply (deref launch-reply 0 nil)
          launch (show/quantized-cue-status runtime launch-id)
          {:keys [phase message]} (recorder/run-status writer)
          failures #{:rejected :cancelled :missed}]
      (when (or (failures (:status reply)) (failures (:status launch)) (#{:rejected :invalidated} phase))
        {:phase :failed
         :message (or (:message reply) (:message launch) message
                      (case (or (:status launch) (:status reply))
                        :cancelled "The queued cue launch was cancelled."
                        :missed "The cue missed its scheduled launch."
                        "The selected cue launch did not run."))}))

    (= :saving phase)
    (when-let [reply (deref save-reply 0 nil)]
      (if (= :accepted (:status reply))
        {:phase :saved}
        {:phase :save-failed :message (or (:message reply) "The recording could not be saved.")}))))

(defn- current-capture! [runtime state identity]
  (let [capture @state
        {:keys [phase message] :as settled} (settlement runtime identity capture)]
    (case phase
      :save-failed (reset! state (merge (dissoc capture :save-reply) settled))
      (:expired :saved :failed) (end-capture! state capture phase message)
      capture)))

(defn- projection [runtime capture]
  (when capture
    (let [{:keys [phase writer launch-id]} capture
          recorded (when writer (recorder/run-status writer))
          phase (if (= :launched phase)
                  (case (:phase recorded)
                    :ready :ready
                    :ended :ending
                    :running :recording
                    (if (= :pending (:status (show/quantized-cue-status runtime launch-id))) :queued :launching))
                  phase)]
      (merge (select-keys capture [:id :cue-id :cue-name :session-id :take-id :message :sources :frames-dropped :truncated?])
             (select-keys recorded [:instance-id :take-id :frames-dropped])
             {:phase phase}))))

(def query-id :run-signals/status)

(declare action!)

(defn studio-surface
  "A single per-show lease. The stream samples when the capture projection
  changes. Session mutations wake it directly and ordinary owner publication
  carries run and store receipts. Cleanup runs on the sampler, off the owner."
  [runtime query]
  (when (= [query-id] query)
    (let [state (:run-signal-session runtime)
          source (volatile! nil)]
      {:observe! (fn [wake!]
                   (let [key (Object.)]
                     (add-watch state key (fn [_ _ old new] (when-not (identical? old new) (wake!))))
                     #(remove-watch state key)))
       :source! (fn []
                  (let [identity (identity-of runtime)
                        capture @state
                        settled (settlement runtime identity capture)
                        view {:identity identity
                              :capture (when-not (= :expired (:phase settled))
                                         (projection runtime (if settled (merge (dissoc capture :writer) settled) capture)))}]
                    (if (= @source view) @source (vreset! source view))))
       :sample! (fn [_] (action! runtime :status {}))})))

(defn- abandon-writer [runtime state id]
  (fn []
    (let [capture @state]
      (when (and (= id (:id capture)) (= :launched (:phase capture)))
        (let [{:keys [phase message]} (settlement runtime (identity-of runtime) capture)]
          (when (#{:expired :failed} phase)
            #(compare-and-set! state capture (terminal-capture capture phase message))))))))

(defn submit!
  "Submit an ordinary show command, attaching a recorder just before the
  matching armed launch is queued. The command ID and cue semantics are unchanged."
  [runtime payload]
  (let [token (:signal-capture-id payload)
        command (dissoc payload :signal-capture-id)
        state (:run-signal-session runtime)]
    (if (and state (string? token) (= :cue/launch (:op command)))
      (locking state
        (let [{:keys [id phase identity session-id cue-id] :as capture} (current-capture! runtime state (identity-of runtime))
              epoch (:epoch identity)]
          (if (and (= id token) (= :armed phase) (= session-id (get-in command [:source :session-id]))
                   (= epoch (get command :expected-epoch epoch))
                   (= cue-id (:id (cue runtime (:cue-id command)))) (= identity (identity-of runtime)))
            (let [launch-id (:command-id command)
                  writer (try (recorder/attach-run! runtime {:id id :launch-command-id launch-id :sources (:sources capture)
                                                            :record-gestures? (contains? (:sources capture) :control)
                                                            ::recorder/abandon (abandon-writer runtime state id)})
                              (catch Exception error (end-capture! state capture :failed (ex-message error)) nil))]
              (if writer
                (let [receipt (show/submit! runtime :command (merge {:expected-epoch epoch} command))]
                  (reset! state (assoc capture :phase :launched :writer writer :launch-id launch-id :launch-reply receipt))
                  receipt)
                (show/submit! runtime :command command)))
            (show/submit! runtime :command command))))
      (show/submit! runtime :command command))))

(defn- require-capture! [{:keys [id]} payload]
  (when-not (and id (= id (:id payload)))
    (throw (ex-info "This signal capture has changed. Check the current selection." {:http/status 409}))))

(defn- arm! [runtime state capture identity {:keys [cue-id session-id sources]}]
  (when (active? capture)
    (throw (ex-info "Finish or cancel the current signal capture before arming another." {:http/status 409})))
  (when-not (and (string? session-id) (<= 1 (count session-id) 128))
    (throw (ex-info "A signal capture needs the window's session ID." {})))
  (let [{:keys [id name]} (cue runtime cue-id)
        selected (when (and (coll? sources) (<= 1 (count sources) 3))
                   (into #{} (map #(case % ("port" :port) :port ("event" :event) :event ("control" :control) :control nil)) sources))]
    (when-not (and (seq selected) (every? signal-tracks/track-sources selected))
      (throw (ex-info "Choose at least one kind of signal track." {})))
    (when-not id (throw (ex-info "Choose a cue that is still in the show." {:http/status 404})))
    (reset! state {:id (str (random-uuid)) :cue-id id :cue-name (or name (wire-name id))
                   :session-id session-id :identity identity :sources selected :phase :armed})))

(defn- finish! [runtime state {:keys [phase writer identity bundle] :as capture}]
  (when-not (or (= :save-failed phase) (= :ready (:phase (recorder/run-status writer))))
    (throw (ex-info "Wait for the selected run to finish before saving its signals." {:http/status 409})))
  (try
    (let [bundle (or bundle (recorder/finish! writer))
          {:keys [frames-dropped truncated? attached-to]} (:recording bundle)
          receipt (recorder/store! runtime bundle {:expected-epoch (:epoch identity)})]
      (reset! state (-> capture (dissoc :writer :launch-reply :message)
                        (assoc :phase :saving :bundle bundle :save-reply receipt :take-id (:take-id attached-to)
                               :frames-dropped frames-dropped :truncated? truncated?))))
    (catch Exception error (end-capture! state capture :failed (ex-message error)))))

(defn- summary [runtime {:keys [recording-id track-id from]}]
  (let [bundle (when (and (string? recording-id) (<= 1 (count recording-id) 128))
                 (recorder/bundle runtime recording-id))
        track (when (and (string? track-id) (<= 1 (count track-id) 256))
                (or (signal-tracks/track bundle track-id) (signal-tracks/track bundle (keyword track-id))))
        beats (map #(:beat (signal-tracks/row-map track %)) (:rows track))
        parsed (if (string? from) (parse-double from) from)]
    (when-not track (throw (ex-info "That recorded signal track is unavailable." {:http/status 404})))
    (when-not (or (nil? from) (and (number? parsed) (Double/isFinite (double parsed))))
      (throw (ex-info "Choose a finite starting beat." {})))
    (let [first-beat (when (seq beats) (reduce min beats))
          last-beat (when first-beat (reduce max beats))
          start (when first-beat (Math/floor (min last-beat (max first-beat (or parsed first-beat)))))]
      {:recording-id recording-id :track-id (:id track) :first-beat first-beat :last-beat last-beat
       :cells (if first-beat (signal-tracks/summary track {:grid {:beats 1} :from start :to (min (+ start 16) (inc (Math/floor last-beat)))}) [])})))

(defn action!
  "The selected-run capture session shared by Studio and the REPL. The
  status, recordings and summary operations are read views. Arming returns
  a capture ID for submit!, and finish and cancel address that same ID."
  [runtime operation payload]
  (case operation
    :recordings {:recordings (recorder/recordings runtime)}
    :summary (summary runtime payload)
    (let [state (:run-signal-session runtime)]
      (when-not state (throw (ex-info "Signal capture is unavailable for this show." {:http/status 503})))
      (locking state
        (let [id (identity-of runtime)
              capture (current-capture! runtime state id)]
          (when-not (= :status operation)
            (when-not (= id (select-keys payload [:runtime-id :epoch]))
              (throw (ex-info "The show changed. Refresh its signal capture controls." {:http/status 409}))))
          (case operation
            :status nil
            :arm (arm! runtime state capture id payload)
            :finish (do (require-capture! capture payload) (finish! runtime state capture))
            :cancel (do (require-capture! capture payload)
                        (when-not (#{:armed :launched :save-failed} (:phase capture))
                          (throw (ex-info "This signal capture can no longer be cancelled." {:http/status 409})))
                        (end-capture! state capture :cancelled "Signal capture cancelled."))
            (throw (ex-info "Unknown signal capture operation." {})))
          {:identity id :capture (projection runtime @state)})))))

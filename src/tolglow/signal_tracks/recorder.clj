(ns tolglow.signal-tracks.recorder
  "The owned writer for signal tracks (#885) on a running show, and the REPL
  operations Studio would share.

    (require '[tolglow.signal-tracks.recorder :as tracks])
    (def recorder (tracks/attach! runtime {:id \"set-2026-11-28\"
                                           :attached-to {:kind :run-take :take-id \"run-12\"}}))
    ;; ... perform ...
    (def bundle (tracks/finish! recorder))
    @(tracks/store! runtime bundle)      ; into the show, so full backups keep it
    (tracks/recordings runtime)
    (tracks/summary runtime \"set-2026-11-28\" \"stem/bass/level\" {:grid {:beats 1}})

  The recorder is a show frame observer. Under the owner lock it only offers
  the committed model and optional gesture writes to a bounded queue; it
  never waits. One owned thread folds the queue with
  `tolglow.signal-tracks/observe`. A frame the full queue refuses is counted
  and marks the recording truncated; a blocked writer never delays a frame."
  (:require [tolglow.show :as show]
            [tolglow.signal-tracks :as signal-tracks])
  (:import (java.util.concurrent ArrayBlockingQueue TimeUnit)
           (java.util.concurrent.atomic AtomicLong)))

(def default-queue-capacity 1024)

(defn- attach-writer!
  [runtime {:keys [id queue-capacity before-fold record-gestures? sources ::abandon]
            :or {queue-capacity default-queue-capacity sources signal-tracks/track-sources}}
   start fold project]
  (let [queue (ArrayBlockingQueue. (int queue-capacity))
        state (atom nil)
        offered (AtomicLong.) folded (AtomicLong.) refused (AtomicLong.)
        stopping (volatile! false)
        errors (atom [])
        observer-id [::recorder id]
        detached (delay
                   (show/detach-observer! runtime observer-id)
                   (vreset! stopping true))
        writer (Thread.
                ^Runnable
                (fn []
                  (loop []
                    (if-let [discard! (when (and abandon (not @stopping)) (abandon))]
                      (do @detached (discard!))
                      (let [[model gesture-writes] (.poll queue 20 TimeUnit/MILLISECONDS)]
                        (cond
                          model (do (try (when before-fold (before-fold))
                                         (swap! state fold model gesture-writes)
                                         (catch Throwable error
                                           (swap! errors #(vec (take-last 16 (conj % (ex-message error)))))))
                                    (.incrementAndGet folded)
                                    (recur))
                          ;; A final offer can race the poll's timeout before detach.
                          (and @stopping (.isEmpty queue)) nil
                          :else (recur))))))
                (str "tolglow-signal-tracks-" id))
        observer {:record-gestures? (and (true? record-gestures?) (contains? sources :control))
                  :frame! (fn [{:keys [model ::signal-tracks/gesture-writes]}]
                            (when-let [frame (project model)]
                              (if (.offer queue [frame gesture-writes])
                                (.incrementAndGet offered)
                                (.incrementAndGet refused))))
                  :events! (fn [& _])
                  :tracing? (constantly false)
                  :close! (fn [] (vreset! stopping true))}]
    (.setDaemon writer true)
    (when-not (identical? observer
                          (show/attach-observer! runtime observer-id
                                                 (fn []
                                                   ;; The owner lock protects the committed baseline.
                                                   (reset! state (start (:model @(:state runtime))))
                                                   (.start writer)
                                                   observer)))
      (throw (ex-info "A signal recorder with this ID is already attached"
                      {:signal-tracks/error :already-recording :id id})))
    {:runtime runtime :observer-id observer-id :state state :queue queue :writer writer
     :offered offered :folded folded :refused refused :errors errors
     :detached detached}))

(defn attach!
  "Start recording runtime's committed frames. Options as
  signal-tracks/new-recording (:id, :attached-to, :max-rows, :record-gestures?), plus
  :queue-capacity (default 1024 frames) and :before-fold, a function the
  writer thread calls before folding each frame (tests use it to stall the
  writer). Returns the recorder for finish!. A second attachment with the
  same ID is rejected until the active recorder is detached."
  [runtime options]
  (let [recording (signal-tracks/new-recording options)
        fold (fn [state model gesture-writes] (signal-tracks/observe state model nil gesture-writes))]
    (attach-writer! runtime options #(signal-tracks/start recording %) fold identity)))

(defn- run-active? [model instance-id]
  (let [phase (get-in model [:instances instance-id :phase])]
    (and phase (not= :ended phase))))

(defn- select-run-frame! [window launch-command-id model]
  (let [{:keys [phase epoch instance-id] :as run} @window]
    (case phase
      :armed
      (cond
        (not= epoch (:epoch model)) (do (vreset! window {:phase :invalidated}) nil)
        :else
        (if-let [{:keys [command ack]} (get-in model [:control :history launch-command-id])]
          (if (and (= :cue/launch (:op command)) (= :accepted (:status ack)) (:instance-id ack))
            (let [instance-id (:instance-id ack)]
              (vreset! window (assoc run :instance-id instance-id
                                     :phase (if (run-active? model instance-id) :running :ended)))
              model)
            (do (vreset! window {:phase :rejected :ack ack}) nil))
          (do (vswap! window assoc :baseline model) nil)))

      :running
      (if (= epoch (:epoch model))
        (do (when-not (run-active? model instance-id)
              (vswap! window assoc :phase :ended))
            model)
        (do (vswap! window assoc :phase :ended) nil))

      nil)))

(defn attach-run!
  "Arm an ordinary cue launch by its fresh command ID on a runtime with the
  run record enabled. Submit the same :command-id with :cue/launch. The
  bounded writer captures through the instance's last committed frame.
  Options are as for attach!, with :launch-command-id in place of :attached-to.
  Call finish! once the take ends, or cancel! to abandon the capture."
  [runtime {:keys [launch-command-id] :as options}]
  (when-not (or (keyword? launch-command-id) (and (string? launch-command-id) (seq launch-command-id)))
    (throw (ex-info "A run signal recording needs a keyword or nonempty string launch ID"
                    {:signal-tracks/error :invalid-launch-id})))
  (let [recording (signal-tracks/new-recording (assoc options :attached-to {:kind :run-take}))
        watch (show/watch-run-take! runtime launch-command-id)
        options (if-let [abandon (::abandon options)]
                  (assoc options ::abandon (fn []
                                             (when-let [discard! (abandon)]
                                               (fn [] ((:release! watch)) (discard!)))))
                  options)
        window (volatile! nil)
        start (fn [model]
                (when-not (= (:epoch watch) (:epoch model))
                  (throw (ex-info "The show restarted while arming the run signal recorder"
                                  {:signal-tracks/error :invalidated :launch-command-id launch-command-id})))
                (when (contains? (get-in model [:control :history]) launch-command-id)
                  (throw (ex-info "Arm the run recorder before submitting a fresh launch ID"
                                  {:signal-tracks/error :launch-already-seen :launch-command-id launch-command-id})))
                (vreset! window {:phase :armed :epoch (:epoch model) :baseline model})
                recording)
        fold (fn [state model gesture-writes]
               (let [{:keys [baseline instance-id]} @window]
                 (signal-tracks/observe (cond-> state (nil? (:show state)) (signal-tracks/start baseline))
                                        model instance-id gesture-writes)))]
    (try
      (assoc (attach-writer! runtime options start fold #(select-run-frame! window launch-command-id %))
             :launch-command-id launch-command-id :watch watch :window window :finished (atom nil))
      (catch Throwable error
        ((:release! watch))
        (throw error)))))

(defn settle!
  "Wait until the writer has folded every frame offered so far (default up
  to 10 s). Returns true when it has. Never call it under the owner lock."
  ([recorder] (settle! recorder 10000))
  ([{:keys [^AtomicLong offered ^AtomicLong folded]} timeout-ms]
   (let [deadline (+ (System/nanoTime) (* timeout-ms 1000000))]
     (loop []
       (cond (>= (.get folded) (.get offered)) true
             (> (System/nanoTime) deadline) false
             :else (do (Thread/sleep 1) (recur)))))))

(defn progress
  "Frames offered, folded and refused so far, and writer errors."
  [{:keys [^AtomicLong offered ^AtomicLong folded ^AtomicLong refused errors]}]
  {:offered (.get offered) :folded (.get folded) :refused (.get refused) :errors @errors})

(defn run-status
  "The selected recorder's committed boundary and completed run identity.
  This read does not wait for the take or the writer."
  [{:keys [window watch] :as recorder}]
  (when window
    (let [{:keys [phase instance-id ack]} @window
          take (when (= :ended phase) (deref (:completion watch) 0 nil))]
      (cond-> {:phase (if take :ready phase) :frames-dropped (:refused (progress recorder))}
        instance-id (assoc :instance-id instance-id)
        take (assoc :take-id (:take-id take))
        (:message ack) (assoc :message (:message ack))))))

(defn- stop-writer! [{:keys [detached ^Thread writer] :as recorder}]
  @detached
  (.join writer 10000)
  (when (.isAlive writer)
    (throw (ex-info "The signal track writer did not finish" (progress recorder)))))

(defn cancel!
  "Detach a signal recorder and abandon its recording."
  [{:keys [watch] :as recorder}]
  (try (stop-writer! recorder)
       (finally (when watch ((:release! watch))))))

(defn- finish-run-bundle! [{:keys [runtime state window watch launch-command-id ^AtomicLong refused] :as recorder}]
  (let [{:keys [phase ack instance-id]} @window]
    (when-not (= :ended phase)
      (when (#{:rejected :invalidated} phase) (cancel! recorder))
      (throw (ex-info "No completed run signal recording is ready"
                      {:signal-tracks/error phase :launch-command-id launch-command-id :ack ack})))
    (show/live-runs-record runtime)
    (let [take (deref (:completion watch) 5000 nil)]
      (when-not (= instance-id (:instance-id take))
        (throw (ex-info "The run record did not confirm the selected instance's take was completed"
                        {:signal-tracks/error :missing-run-take :launch-command-id launch-command-id :instance-id instance-id})))
      (cancel! recorder)
      (when (seq (:errors (progress recorder)))
        (throw (ex-info "The run signal writer could not fold a frame" (progress recorder))))
      (signal-tracks/finish (assoc @state :attached-to (assoc take :kind :run-take)) (.get refused)))))

(defn finish!
  "Return the finished bundle. A recorder armed with attach-run! can finish
  after its instance ends. An earlier call leaves the recorder active for a
  later finish. Other recorders stop immediately and fold their queued frames.
  Repeated successful calls return the same bundle."
  [{:keys [runtime state finished ^AtomicLong refused] :as recorder}]
  (if finished
    (do (when (Thread/holdsLock (:lock runtime))
          (throw (ex-info "Finish a run signal recording outside the show owner lock" {})))
        (locking finished
          (or @finished (reset! finished (finish-run-bundle! recorder)))))
    (do (stop-writer! recorder)
        (signal-tracks/finish @state (.get refused)))))

(defn store!
  "Store a finished bundle in the show, replacing a recording with the same
  ID. Prepares it on the calling thread, outside the lighting owner cycle.
  Returns a receipt promise for preparation rejection or the owner commit."
  ([runtime bundle] (store! runtime bundle {}))
  ([runtime bundle {:keys [expected-epoch]}]
   (show/submit! runtime :signal-tracks (cond-> {:op :put :bundle bundle}
                                         (some? expected-epoch) (assoc :expected-epoch expected-epoch)))))

(defn remove!
  "Remove a stored recording and the tracks only it named. Returns the receipt promise."
  [runtime id]
  (show/submit! runtime :signal-tracks {:op :remove :id id}))

(defn- committed-model [runtime]
  (locking (:lock runtime) (:model @(:state runtime))))

(defn recordings
  "The stored recordings: ID, attachment, frames, truncation and each
  track's ID, kind, unit, range, row count and dropped count."
  [runtime]
  (let [model (committed-model runtime)
        {:keys [recordings tracks]} (signal-tracks/stored model)]
    (mapv (fn [[id recording]]
            (assoc (signal-tracks/copy-recording-attachment
                    (select-keys recording [:id :attached-to :frames :frames-dropped :truncated?]))
                   :tracks (mapv (fn [[track-id hash]]
                                   (let [track (get tracks hash)]
                                     (assoc (select-keys track [:kind :unit :range :dropped :truncated?])
                                            :id track-id :rows (count (:rows track)) :hash hash)))
                                 (:tracks recording))))
          (sort-by key recordings))))

(defn bundle
  "The stored bundle of recording id."
  [runtime id]
  (signal-tracks/stored-bundle (committed-model runtime) id))

(defn summary
  "The per-grid summary of one stored track (signal-tracks/summary)."
  ([runtime id track-id] (summary runtime id track-id {}))
  ([runtime id track-id options]
   (some-> (bundle runtime id) (signal-tracks/track track-id) (signal-tracks/summary options))))

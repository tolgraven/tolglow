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
  the committed model, an immutable value, to a bounded queue; it never
  waits. One owned thread folds the queue with
  `tolglow.signal-tracks/observe`. A frame the full queue refuses is counted
  and marks the recording truncated; a blocked writer never delays a frame."
  (:require [tolglow.show :as show]
            [tolglow.signal-tracks :as signal-tracks])
  (:import (java.util.concurrent ArrayBlockingQueue TimeUnit)
           (java.util.concurrent.atomic AtomicLong)))

(def default-queue-capacity 1024)

(defn- attach-writer!
  [runtime {:keys [id queue-capacity before-fold] :or {queue-capacity default-queue-capacity}}
   start fold accepting?]
  (let [queue (ArrayBlockingQueue. (int queue-capacity))
        state (atom nil)
        offered (AtomicLong.) folded (AtomicLong.) refused (AtomicLong.)
        stopping (volatile! false)
        errors (atom [])
        writer (Thread.
                ^Runnable
                (fn []
                  (loop []
                    (let [model (.poll queue 20 TimeUnit/MILLISECONDS)]
                      (cond
                        model (do (try (when before-fold (before-fold))
                                       (swap! state fold model)
                                       (catch Throwable error
                                         (swap! errors #(vec (take-last 16 (conj % (ex-message error)))))))
                                  (.incrementAndGet folded)
                                  (recur))
                        ;; A final offer can race the poll's timeout before detach.
                        (and @stopping (.isEmpty queue)) nil
                        :else (recur)))))
                (str "tolglow-signal-tracks-" id))
        observer-id [::recorder id]
        observer {:frame! (fn [committed]
                            (when (or (nil? accepting?) (accepting? @state))
                              (if (.offer queue (:model committed))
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
     :detached (delay
                 (show/detach-observer! runtime observer-id)
                 (vreset! stopping true))}))

(defn attach!
  "Start recording runtime's committed frames. Options as
  signal-tracks/new-recording (:id, :attached-to, :max-rows), plus
  :queue-capacity (default 1024 frames) and :before-fold, a function the
  writer thread calls before folding each frame (tests use it to stall the
  writer). Returns the recorder for finish!. A second attachment with the
  same ID is rejected until the active recorder is detached."
  [runtime options]
  (let [recording (signal-tracks/new-recording options)]
    (attach-writer! runtime options #(signal-tracks/start recording %) signal-tracks/observe nil)))

(defn- observe-run-frame [{:keys [epoch instance-id] :as run} model]
  (if (not= epoch (:epoch model))
    (assoc run :phase :ended)
    (cond-> (update run :recording signal-tracks/observe model instance-id)
      (not (contains? (:instances model) instance-id)) (assoc :phase :ended))))

(defn- observe-run-launch [recording launch-command-id {:keys [epoch previous] :as run} model]
  (if (not= epoch (:epoch model))
    (assoc run :phase :invalidated)
    (if-let [{:keys [command ack]} (get-in model [:control :history launch-command-id])]
      (if (and (= :cue/launch (:op command)) (= :accepted (:status ack)) (:instance-id ack))
        (observe-run-frame {:phase :running :epoch epoch :instance-id (:instance-id ack)
                            :recording (signal-tracks/start recording previous)}
                           model)
        (assoc run :phase :rejected :ack ack))
      (assoc run :previous model))))

(defn attach-run!
  "Arm an ordinary cue launch by its fresh command ID on a runtime with the
  run record enabled. Submit the same :command-id with :cue/launch. The
  bounded writer captures through the instance's last committed frame.
  Options are as for attach!, with :launch-command-id in place of :attached-to.
  Call finish! once the take ends, or cancel! to abandon the capture."
  [runtime {:keys [launch-command-id] :as options}]
  (when-not (some? launch-command-id)
    (throw (ex-info "A run signal recording needs the launch command ID" {:signal-tracks/error :missing-launch-id})))
  (show/live-runs-record runtime)
  (let [recording (signal-tracks/new-recording (assoc options :attached-to {:kind :run-take}))
        start (fn [model]
                (when (contains? (get-in model [:control :history]) launch-command-id)
                  (throw (ex-info "Arm the run recorder before submitting a fresh launch ID"
                                  {:signal-tracks/error :launch-already-seen :launch-command-id launch-command-id})))
                {:phase :armed :epoch (:epoch model) :previous model})
        fold (fn [{:keys [phase] :as run} model]
               (case phase
                 :armed (observe-run-launch recording launch-command-id run model)
                 :running (observe-run-frame run model)
                 run))]
    (assoc (attach-writer! runtime options start fold #(#{:armed :running} (:phase %)))
           :launch-command-id launch-command-id :finished (atom nil))))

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

(defn- stop-writer! [{:keys [detached ^Thread writer] :as recorder}]
  @detached
  (.join writer 10000)
  (when (.isAlive writer)
    (throw (ex-info "The signal track writer did not finish" (progress recorder)))))

(defn cancel!
  "Detach a signal recorder and abandon its recording."
  [recorder]
  (stop-writer! recorder))

(defn- run-attachment [runtime launch-command-id instance-id epoch]
  (let [take (some (fn [take]
                     (when (= [launch-command-id instance-id epoch]
                              ((juxt :command-id :instance-id :epoch) take))
                       take))
                   (vals (:takes (show/live-runs-record runtime))))]
    (when-not (= :ended (:phase take))
      (throw (ex-info "The matching completed take is missing from the run record"
                      {:signal-tracks/error :missing-run-take :instance-id instance-id :launch-command-id launch-command-id})))
    (assoc (select-keys take [:take-id :cue-id :instance-id :start-beat :end-beat :interrupted]) :kind :run-take)))

(defn- finish-run-bundle! [{:keys [runtime state launch-command-id ^AtomicLong refused] :as recorder}]
  (when-not (settle! recorder)
    (throw (ex-info "The run signal writer did not settle" (progress recorder))))
  (when (seq (:errors (progress recorder)))
    (throw (ex-info "The run signal writer could not fold a frame" (progress recorder))))
  (let [{:keys [phase instance-id epoch recording ack]} @state]
    (when-not (= :ended phase)
      (when (#{:rejected :invalidated} phase) (stop-writer! recorder))
      (throw (ex-info "No completed run signal recording is ready"
                      {:signal-tracks/error phase :launch-command-id launch-command-id :ack ack})))
    (stop-writer! recorder)
    (signal-tracks/finish (assoc recording :attached-to (run-attachment runtime launch-command-id instance-id epoch))
                         (.get refused))))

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
  [runtime bundle]
  (show/submit! runtime :signal-tracks {:op :put :bundle bundle}))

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

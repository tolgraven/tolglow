(ns tolglow.show.launch-prep
  "Prepare quantised launches ahead of their beat, off the frame (#918).

  After each committed frame the owner hands the launches newly waiting for a
  grid boundary, with that committed model, to an owned worker. The worker
  processes one batch at a time and the owner coalesces changes into one
  pending batch. The worker resolves each launch's targets and its capability
  verdict (`tolglow.spatial/prepare-launch`). At the beat, admission reuses
  work whose inputs are unchanged and computes the remainder inline, also
  covering work the worker has yet to finish. There is no frame budget or deadline:
  prepared work is only ever a shortcut to the same values. The instance
  itself, its ID, order, clock and history are still built by Afterglow's
  admission on the owner, in launch order."
  (:require [tolglow.compiler.capability :as capability]
            [tolglow.cue-timing :as cue-timing]
            [tolglow.spatial :as spatial])
  (:import (java.util.concurrent ArrayBlockingQueue ExecutorService RejectedExecutionException
                                ThreadFactory ThreadPoolExecutor TimeUnit)))

(defn- owned-executor []
  (ThreadPoolExecutor. 1 1 0 TimeUnit/MILLISECONDS
                       (ArrayBlockingQueue. 1)
                       (reify ThreadFactory
                         (newThread [_ task]
                           (doto (Thread. ^Runnable task "tolglow-launch-preparation") (.setDaemon true))))))

(defn context
  "The :prepare-launches option: false or nil admits every launch inline, true
  prepares on one owned thread, and a function receives each preparation task
  (tests and replay run them themselves). Nil when off."
  [options]
  (let [choice (get options :prepare-launches false)
        executor (when (true? choice) (owned-executor))
        submit (cond
                 (or (nil? choice) (false? choice)) nil
                 (true? choice) (fn [task] (.execute ^ExecutorService executor ^Runnable task))
                 (fn? choice) choice
                 :else (throw (ex-info "Prepare launches must be a boolean or a function" {:prepare-launches choice})))]
    (when submit
      (let [state (atom {:requests {} :prepared {} :counts {}})]
        {:submit submit :executor executor :state state
         ;; Bound for the owner's cycle as spatial/*prepared-launches*.
         :bindings {:lookup (fn [id]
                              (let [{:keys [requests prepared]} @state]
                                (cond
                                  (contains? prepared id) (get prepared id)
                                  (contains? requests id) :not-ready)))
                    :outcome (fn [_ outcome] (swap! state update-in [:counts outcome] (fnil inc 0)))}}))))

(defn- prepare-one
  "One launch's prepared work, or :unpreparable. Any failure, a malformed
  launch included, leaves only that launch to inline admission, which
  reports it; the rest of its batch is still prepared."
  [model command index]
  (try (or (spatial/prepare-launch model command index) :unpreparable)
       (catch Throwable _ :unpreparable)))

(defn- prepare-batch
  "Prepare commands against one committed model, sharing one rig index."
  [{:keys [model commands]}]
  (let [index (delay (capability/rig-index (get-in model [:rig :fixtures])))]
    (mapv (fn [[request command]]
            [(:command-id command) request (prepare-one model command index)])
          commands)))

(defn- install-results [state results]
  (if (:closed? state)
    state
    (-> state
        (update :prepared
                (fn [prepared]
                  (reduce (fn [current [id request result]]
                            ;; Work that was superseded or stopped waiting never becomes visible.
                            (if (identical? request (get-in state [:requests id]))
                              (assoc current id result)
                              current))
                          prepared results)))
        (update-in [:counts :prepared] (fnil + 0) (count results)))))

(defn- drain! [state]
  (loop []
    ;; Releasing the drain and checking for another batch are one transition.
    ;; An owner that queues work after release will start the next drain.
    (let [[previous] (swap-vals! state #(if (:batch %) (dissoc % :batch) (assoc % :draining? false)))]
      (when-let [batch (:batch previous)]
        (let [results (prepare-batch batch)]
          (swap! state install-results results))
        (recur)))))

(defn- basis [model]
  [(:epoch model) (get-in model [:rig :fixtures]) (:registry model)
   (get-in model [:extensions :tolglow.lighting-scenes/control :groups] {})
   ;; Declared fixture roles resolve as groups (#858) and can change without the fixtures.
   (get-in model [:rig :roles])])

(defn- same-basis? [[epoch rig registry groups roles] [old-epoch old-rig old-registry old-groups old-roles]]
  (and (= epoch old-epoch) (identical? rig old-rig) (identical? registry old-registry)
       (= roles old-roles)
       ;; Scene feedback may rewrite the group map on each frame. Membership is what is read.
       (or (identical? groups old-groups)
           (= (update-vals groups :fixture-ids) (update-vals old-groups :fixture-ids)))))

(defn- refresh-requests [state model pending current-basis changed?]
  (let [{:keys [requests prepared intents batch]} state
        commands (cue-timing/scheduled-commands model)
        fresh (into {}
                    (keep (fn [{:keys [command-id] :as command}]
                            (when (some? command-id)
                              (let [request (get requests command-id)
                                    same-intent? (and request (identical? (get intents command-id)
                                                                         (get pending command-id)))]
                                (when (or changed? (not same-intent?))
                                  (let [inputs (spatial/launch-inputs model command)]
                                    (when (or (not same-intent?)
                                              (not (spatial/same-launch-inputs? inputs (:inputs request))))
                                      [command-id {:inputs inputs}])))))))
                    commands)
        requests (into (select-keys requests (keys pending)) fresh)
        queued (into (set (keys fresh)) (map (comp :command-id second)) (:commands batch))
        work (into []
                   (keep (fn [{:keys [command-id] :as command}]
                           (when (contains? queued command-id)
                             [(get requests command-id) command])))
                   commands)]
    (assoc state :intents pending :basis current-basis :requests requests
           :prepared (select-keys prepared (remove fresh (keys pending)))
           :batch (when (seq work) {:model model :commands work}))))

(defn- queue-work [state model pending]
  (if (:closed? state)
    state
    (let [current-basis (when (seq pending) (basis model))
          changed? (not (same-basis? current-basis (:basis state)))
          next-state (if (or changed? (not (identical? pending (:intents state))))
                       (refresh-requests state model pending current-basis changed?)
                       state)]
      (cond-> next-state (:batch next-state) (assoc :draining? true)))))

(defn submit!
  "Offer preparation for committed grid launches. One batch can be in flight
  and one can wait. Edits replace pending work and invalidate old results.
  No owner waits for the worker."
  [{:keys [submit state]} model]
  (let [pending (cue-timing/pending-launches model)]
    (when (or (seq pending) (seq (:requests @state)))
      (let [[previous next-state] (swap-vals! state queue-work model pending)]
        (when (and (:draining? next-state) (not (:draining? previous)))
          (try
            (submit (fn prepare-launches [] (drain! state)))
            ;; The owner can retry the pending batch on its next frame.
            (catch RejectedExecutionException _
              (swap! state assoc :draining? false))))))))

(defn counts
  "Launches prepared, and how admission used them: :installed, :verdict-stale
  (targets reused, capability worked out again), :stale (inline: something it
  read changed after its last preparation), :not-ready (inline: the worker
  had not finished), :unpreparable (inline: admission reads more than the
  snapshot, or preparing it failed), :rejected (Afterglow or the capability
  check refused the launch) and :refused (an aim-path check refused a launch
  the owner had queued for preparation)."
  [context]
  (:counts @(:state context)))

(defn close!
  "Stop an owned worker without waiting for a preparation in progress."
  [{:keys [executor state]}]
  (swap! state #(-> % (assoc :closed? true :draining? false :requests {} :prepared {})
                    (dissoc :intents :basis :batch)))
  (when executor (.shutdownNow ^ExecutorService executor)))

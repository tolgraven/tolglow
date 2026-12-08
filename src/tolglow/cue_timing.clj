(ns tolglow.cue-timing
  "Owner boundary for grid-scheduled cue launches and their local receipts."
  (:require [afterglow.control.model :as control]
            [afterglow.control.quantization :as quantization]
            [afterglow.runtime.events :as staging]))

(def ^:private path [:control ::queue])

(def ^:private state-path (conj path :state))

(def ^:private early-path (conj path :early-releases))

(def ^:private held-lease-ms 10000)

(def ^:private feedback-path (conj path :feedback))

;; Launches admitted ahead of their grid boundary (#918), by command ID:
;; {:instance-id :outcome}. Each waits in the model, as a launch with
;; :start-at-beat, until the first playing frame at its boundary.
(def ^:private ahead-path (conj path :ahead))

;; Launches admitted ahead that a clock change or cancel withdrew before their
;; start: [[command-id instance-id]]. The next advance removes the instances.
(def ^:private withdrawn-path (conj path :withdrawn))

(def ^:private max-ahead-ms
  "Afterglow's limit on how soon a launch's :start-at-beat must come."
  1000)

;; Keep a full tick's clock-fenced pending launches plus ordinary intake.
(def ^:private feedback-limit 384)

(defn active? [model] (some? (get-in model path)))

(defn without-queue
  "The model without the live launch queue, for saving: launches admitted
  ahead that have not started go with it, as pending ones do."
  [model]
  (let [waiting (keep (fn [{:keys [instance-id]}]
                        (when (get-in model [:instances instance-id ::control/waiting]) instance-id))
                      (vals (get-in model ahead-path)))]
    (-> (dissoc model ::fired-outcomes)
        (update :control dissoc ::queue)
        (cond-> (seq waiting) (update :instances #(apply dissoc % waiting))))))

(defn fired-outcomes [model] (::fired-outcomes model))

(defn clear-fired-outcomes [model] (dissoc model ::fired-outcomes))

(defn receipt [model id]
  (quantization/receipt (get-in model state-path) id))

(defn pending [model]
  (mapv #(update % :due-beat quantization/beat-double) (quantization/pending (get-in model state-path))))

(defn pending-launches
  "The immutable pending queue for the launch preparation worker."
  [model]
  (get-in model (conj state-path :pending)))

(defn scheduled-commands
  "The launch commands waiting for their grid boundary, in intake order, so
  the owner can prepare what they will need before they fire."
  [model]
  (mapv #(get-in % [:request :command])
        (sort-by #(get-in % [:receipt :order]) (vals (pending-launches model)))))

(defn outcomes [model] (get-in model feedback-path []))

(defn source [model id] (quantization/source (get-in model state-path) id))

(defn- source-owner [source]
  (if (map? source)
    (let [fields (select-keys source [:adapter :session-id :type :bridge-id :sync-run-id :source-id :note])]
      (cond
        (= "web" (:adapter source)) (assoc fields :adapter :web)
        (seq fields) fields))
    source))

(defn- web-source? [{:keys [adapter session-id]}]
  (and (#{:web "web"} adapter) (string? session-id) (seq session-id)))

(defn- held-source? [{:keys [adapter session-id type sync-run-id note] :as source}]
  (or (web-source? source)
      (and (#{:push-2 :push-3} adapter) (some? session-id))
      (and (= :ableton type) sync-run-id (some? note))))

(defn- emit [model event receipt]
  (let [status (:status receipt)
        owner (when (= :missed status)
                (source-owner (source model (:command-id receipt))))
        model (if (web-source? owner)
                (let [outcome (assoc (select-keys receipt [:command-id :cue-id :status :reason :code :instance-id])
                                     :source (select-keys owner [:adapter :session-id]))]
                  (update-in model feedback-path
                             (fn [previous] (->> (conj (or previous []) outcome)
                                                 (take-last feedback-limit)
                                                 vec))))
                model)]
    (staging/collect model :control {:kind :runtime :id :cue-timing}
                     [(assoc receipt :type event)])))

(defn- clock [model state time-ms]
  (assoc (select-keys (:transport model) [:beat :meter :playing?])
         :time-ms time-ms :clock-epoch (:clock-epoch state)))

(defn- waiting-ahead?
  "A launch admitted ahead whose instance has not started."
  [model command-id]
  (when-let [{:keys [instance-id]} (get-in model (conj ahead-path command-id))]
    (true? (get-in model [:instances instance-id ::control/waiting]))))

(defn waiting?
  "Whether a launch has yet to start: pending, or admitted ahead and waiting
  for its boundary. Either can still be cancelled or withdrawn."
  [model command-id]
  (or (= :pending (:status (receipt model command-id))) (boolean (waiting-ahead? model command-id))))

(defn- withdraw-ahead
  "Withdraw a launch admitted ahead before its start: its receipt becomes
  `status` with `reason`, as a pending launch's would, and the next advance
  removes its waiting instance."
  [model command-id status reason]
  (let [{:keys [instance-id]} (get-in model (conj ahead-path command-id))
        state (get-in model state-path)
        receipt (-> (or (quantization/receipt state command-id) {:command-id command-id})
                    (assoc :status status :reason reason) (dissoc :admitted-at :instance-id))
        state (cond-> state
                (get-in state [:history command-id]) (assoc-in [:history command-id :receipt] receipt))]
    (-> model
        (assoc-in state-path state)
        (update-in ahead-path dissoc command-id)
        (update-in withdrawn-path (fnil conj []) [command-id instance-id])
        (emit (if (= :cancelled status) :cue/launch-cancelled :cue/launch-missed)
              (assoc receipt :cue-id (get-in state [:history command-id :request :command :cue-id]))))))

(defn- sync-clock [model identity]
  (if-let [{:keys [owner state]} (get-in model path)]
    (if (= identity owner)
      model
      (let [old-state state
            {:keys [state missed]} (quantization/invalidate state (:clock-epoch state) :clock-changed)
            cues (when (seq missed) (into {} (map (juxt :command-id :cue-id)) (quantization/pending old-state)))
            same-show? (= (subvec identity 0 2) (subvec owner 0 2))
            model (cond-> (-> model (assoc-in (conj path :owner) identity) (assoc-in state-path state))
                    (not same-show?) (update-in path dissoc :early-releases :feedback))
            model (reduce #(emit %1 :cue/launch-missed (assoc %2 :cue-id (get cues (:command-id %2))))
                          model missed)]
        ;; A launch admitted ahead under the old clock is missed as a pending
        ;; one is: its instance never starts.
        (reduce (fn [model command-id]
                  (cond-> model
                    (waiting-ahead? model command-id) (withdraw-ahead command-id :missed :clock-changed)))
                model (keys (get-in model ahead-path)))))
    model))

(defn- wrong-target [model command]
  (cond
    (and (contains? command :show-id) (not= (:show-id model) (:show-id command))) :wrong-show
    (and (contains? command :epoch) (not= (:epoch model) (:epoch command))) :stale-epoch))

(defn- fire [model state clock decisions apply-command]
  (reduce
   (fn [model {:keys [command command-id dispatched-at] :as decision}]
     (let [timing (-> decision
                      (select-keys [:raw :requested-at :grid :due-beat :dispatched-at])
                      (assoc :admitted-at dispatched-at))
           result (try
                    (apply-command model (assoc command :cue-timing timing) (:time-ms clock))
                    (catch Exception error
                      {:model model :ack {:status :rejected :code (:code (ex-data error) :invalid-launch)}}))
           ack (:ack result)
           accepted? (= :accepted (:status ack))
           state (get-in model state-path)
           settled (quantization/settle state command-id clock accepted? ack)
           committed (:model result)
           outcome (when accepted? (get-in committed [:control :history command-id]))
           start (get-in command [:launch :start-at-beat])]
       (-> (:model result)
           (assoc-in state-path (:state settled))
           ;; A launch admitted ahead reports its fire to recorders when it
           ;; starts (`advance`), so recordings keep the beat it starts on.
           (cond-> (and outcome start) (assoc-in (conj ahead-path command-id)
                                                 {:instance-id (:instance-id ack) :outcome outcome})
                   (and outcome (not start)) (update ::fired-outcomes (fnil conj []) outcome))
           (emit (if accepted? :cue/launch-fired :cue/launch-missed)
                 (assoc (:receipt settled) :cue-id (:cue-id command))))))
   (assoc-in model state-path state) decisions))

(defn schedule [model identity time-ms request apply-command]
  (let [model (sync-clock model identity)
        state (or (get-in model state-path) (quantization/new-state))
        id (get-in request [:command :command-id])
        source (source-owner (get-in request [:command :source]))
        early-key [source id]
        early? (and (= :held (get-in request [:command :launch :mode]))
                    (some #{early-key} (get-in model early-path)))
        clock (clock model state time-ms)
        reason (or (wrong-target model (:command request))
                   (when (and (get-in model [:control :history id]) (nil? (quantization/receipt state id)))
                     :command-id-conflict))]
    (if reason
      {:model model :ack {:status :rejected :reason reason :command-id id}}
      (let [{:keys [state due duplicate?] initial :receipt}
            (quantization/admit state request clock (when early? :held-release))]
        (if (= :rejected (:status initial))
          {:model model :ack initial}
          (let [model (cond-> (-> model (assoc-in (conj path :owner) identity) (assoc-in state-path state))
                        early? (update-in early-path #(into [] (remove #{early-key}) %)))
                model (cond
                        duplicate? model
                        early? (emit model :cue/launch-cancelled (assoc initial :cue-id (get-in request [:command :cue-id])))
                        (seq due) (fire model state clock due apply-command)
                        :else (emit model :cue/launch-scheduled initial))]
            {:model model :ack (cond-> (receipt model id)
                                 duplicate? (assoc :duplicate? true))}))))))

(defn- cancel* [model target-error {:keys [command-id reason]}]
  (if-let [state (when-not target-error (get-in model state-path))]
    (let [status (:status (quantization/receipt state command-id))
          result (quantization/cancel state command-id (:clock-epoch state) (or reason :operator-cancel))
          receipt (:receipt result)]
      {:model (cond-> (assoc-in model state-path (:state result))
                (and (= :pending status) (= :cancelled (:status receipt)))
                (emit :cue/launch-cancelled receipt))
       :ack receipt})
    {:model model :ack {:command-id command-id :status :rejected
                        :reason (or target-error :unknown-intent)}}))

(defn cancel [model identity {:keys [command-id reason] :as request}]
  (let [model (sync-clock model identity)
        target-error (wrong-target model request)]
    (cond
      ;; Before its start a launch admitted ahead cancels as a pending one.
      (and (not target-error) (waiting-ahead? model command-id)
           (or (not= reason :held-release) (= :held (:mode (receipt model command-id)))))
      (let [model (withdraw-ahead model command-id :cancelled (or reason :operator-cancel))]
        {:model model :ack (receipt model command-id)})

      :else (cancel* model target-error request))))

(defn withdraw
  "Cancel a pending launch, or one admitted ahead that has not started, under
  the queue's current clock, for a host that no longer wants it, such as a
  cancelled or stale staged cue. Anything else is left as it is."
  [model command-id reason]
  (let [owner (get-in model (conj path :owner))]
    (if (and owner (waiting? model command-id))
      (:model (cancel model owner {:command-id command-id :reason reason}))
      model)))

(defn queued-command
  "The launch command admitted under a command ID, pending or remembered."
  [model command-id]
  (let [state (get-in model state-path)]
    (get-in (or (get-in state [:pending command-id]) (get-in state [:history command-id])) [:request :command])))

(defn cancel-owned
  "Cancel a source's pending launch, or release its exact fired hold."
  [model identity time-ms {:keys [launch-command-id reason source] :as request} apply-command]
  (let [model (sync-clock model identity)
        state (get-in model state-path)
        current (receipt model launch-command-id)
        owner (source-owner source)
        target-error (wrong-target model request)
        held-release? (= reason :held-release)
        instance (when (and held-release? (some? launch-command-id) (held-source? owner))
                   (if current
                     (get-in model [:instances (:instance-id current)])
                     (some (fn [instance]
                             (when (and (= launch-command-id (:gesture-id instance))
                                        (= owner (source-owner (:source instance))))
                               instance))
                           (vals (:instances model)))))]
    (cond
      target-error
      {:model model :ack {:command-id launch-command-id :status :rejected :reason target-error}}

      ;; Released before its start, a launch admitted ahead cancels as a
      ;; pending one does.
      (and (some? owner) (waiting-ahead? model launch-command-id)
           (= owner (source-owner (quantization/source state launch-command-id))))
      (cancel model identity {:command-id launch-command-id :reason reason})

      (and (= :held (:launch-mode instance)) (= :running (:phase instance))
           (= owner (source-owner (:source instance))))
      (apply-command model (-> request (select-keys [:source :command-id :epoch :show-id])
                               (assoc :op :instance/end :instance-id (:id instance))) time-ms)

      (and (some? owner) current (= owner (source-owner (quantization/source state launch-command-id))))
      (cancel model identity {:command-id launch-command-id :reason reason})

      (and (nil? current) held-release? (held-source? owner)
           (string? launch-command-id) (<= 1 (count launch-command-id) 128))
      (let [key [owner launch-command-id]
            releases (get-in model early-path [])]
        {:model (cond-> (assoc-in model (conj path :owner) identity)
                  (nil? state) (assoc-in state-path (quantization/new-state))
                  (not (some #{key} releases)) (assoc-in early-path (vec (take-last 128 (conj releases key)))))
         :ack {:command-id launch-command-id :status :cancelled :reason :held-release}})

      :else {:model model :ack {:command-id launch-command-id :status :rejected :reason :unknown-intent}})))

(defn- remove-withdrawn
  "Remove the waiting instances of launches withdrawn before their start."
  [model time-ms apply-command]
  (if-let [withdrawn (seq (get-in model withdrawn-path))]
    (reduce (fn [model [_ instance-id]]
              (let [instance (get-in model [:instances instance-id])]
                (if (::control/waiting instance)
                  (:model (apply-command model {:op :instance/end :instance-id instance-id
                                                :source (:source instance)} time-ms))
                  model)))
            (update-in model path dissoc :withdrawn) withdrawn)
    model))

(defn- report-started
  "Report each launch admitted ahead to recorders in the cycle whose frame
  starts it (`control/starts-at?`), as it would have fired then. One whose
  instance ended before its start is cancelled, as a pending launch would be."
  [model time-ms]
  (if-let [ahead (not-empty (get-in model ahead-path))]
    (let [clock (assoc (select-keys (:transport model) [:beat :playing?]) :time-ms time-ms)]
      (reduce-kv (fn [model command-id {:keys [instance-id outcome]}]
                   (let [instance (get-in model [:instances instance-id])]
                     (cond
                       (nil? instance) (withdraw-ahead model command-id :cancelled :instance-ended)
                       (or (not (::control/waiting instance)) (control/starts-at? instance clock))
                       (-> model (update-in ahead-path dissoc command-id)
                           (update ::fired-outcomes (fnil conj [])
                                   (update-in outcome [:command :launch] dissoc :start-at-beat)))
                       :else model)))
                 model ahead))
    model))

(defn- ahead-candidates
  "Pending launches whose boundary the transport reaches within `horizon-ms`
  at its current tempo, in due order, each with its projected :start-ms."
  [model state clock horizon-ms]
  (let [{:keys [beat time-ms]} clock
        bpm (get-in model [:transport :bpm])]
    (when (and (:playing? clock) (number? bpm) (pos? bpm) (number? beat))
      (let [ms-per-beat (/ 60000.0 (double bpm))]
        (->> (vals (:pending state))
             (keep (fn [entry]
                     (let [start (+ (double time-ms) (* (- (double (get-in entry [:boundary :double])) (double beat))
                                                        ms-per-beat))]
                       (when (and (> start time-ms) (<= start horizon-ms))
                         (assoc entry ::start-ms start)))))
             (sort-by (juxt #(get-in % [:receipt :due-beat]) #(get-in % [:receipt :order]))))))))

(defn- ahead-share
  "How many of the due-ordered `candidates` to admit this cycle, spread
  evenly over the cycles left before each one's start."
  [candidates time-ms period-ms]
  (reduce max 0 (map-indexed (fn [i {::keys [start-ms]}]
                               (let [cycles (max 1 (long (Math/ceil (/ (- start-ms time-ms) period-ms))))]
                                 (long (Math/ceil (/ (inc i) (double cycles))))))
                             candidates)))

(defn- fire-ahead
  "Admit pending launches whose boundary falls within the next `frames`
  owner cycles, ahead of it, each starting at its boundary (#918). Their
  admission spreads over those cycles, so the cycle that reaches the
  boundary only starts them."
  [model state clock {:keys [period-ms frames]} apply-command]
  (if-not (and (pos-int? frames) (number? period-ms) (pos? period-ms))
    model
    (let [time-ms (:time-ms clock)
          horizon (min (+ time-ms (* frames period-ms)) (+ time-ms (dec max-ahead-ms)))
          candidates (ahead-candidates model state clock horizon)
          capacity (- (:pending-limit state) (count (:dispatched state)))
          chosen (take (min capacity (ahead-share candidates time-ms period-ms)) candidates)]
      (if (empty? chosen)
        model
        (let [ids (mapv #(get-in % [:receipt :command-id]) chosen)
              starts (into {} (map (juxt #(get-in % [:receipt :command-id]) #(get-in % [:boundary :double]))) chosen)
              at (select-keys clock [:time-ms :beat])
              ;; Dispatch just the chosen launches, at a clock past their boundary.
              {dispatched :state due :due}
              (quantization/tick (update state :pending select-keys ids)
                                 (assoc clock :beat (reduce max (map #(get-in % [:boundary :double]) chosen))))
              state (-> dispatched
                        (assoc :pending (apply dissoc (:pending state) ids))
                        (update :dispatched (fn [entries] (reduce #(assoc-in %1 [%2 :receipt :dispatched-at] at)
                                                                  entries ids))))
              due (mapv (fn [{:keys [command-id] :as decision}]
                          (-> decision
                              (assoc :dispatched-at at)
                              (assoc-in [:command :launch :start-at-beat] (get starts command-id))))
                        due)]
          (fire model state clock due apply-command))))))

(defn- advance-due [model identity time-ms leases apply-command]
  (let [state (get-in model state-path)
        pending (:pending state)]
    (if (seq pending)
      (let [;; Only held launches need the ordered projection for lease expiry.
            lease-candidates (when (some #(= :held (get-in % [:receipt :mode])) (vals pending))
                               (quantization/pending state))
            model (reduce (fn [model {:keys [command-id mode requested-at source]}]
                            (if (and (= :held mode) (web-source? source)
                                     (> (- time-ms (get leases (:session-id source) (:time-ms requested-at))) held-lease-ms))
                              (:model (cancel model identity {:command-id command-id :reason :lease-expired}))
                              model))
                          model lease-candidates)
            state (get-in model state-path)
            clock (clock model state time-ms)
            {:keys [state due]} (quantization/tick state clock)]
        (if (seq due) (fire model state clock due apply-command) model))
      model)))

(defn advance
  "Fire grid launches whose boundary this owner cycle reached. With
  `lookahead` {:period-ms :frames}, also admit those due within the next
  `frames` cycles ahead of their boundary, spread over those cycles; they
  start at their boundary, and a clock change or cancel before it withdraws
  them as it would a pending launch."
  ([model identity time-ms leases apply-command]
   (advance model identity time-ms leases apply-command nil))
  ([model identity time-ms leases apply-command lookahead]
   (let [model (-> (sync-clock model identity)
                   (remove-withdrawn time-ms apply-command)
                   (report-started time-ms))
         model (advance-due model identity time-ms leases apply-command)]
     (if (and lookahead (seq (get-in model (conj state-path :pending))))
       (let [state (get-in model state-path)]
         (fire-ahead model state (clock model state time-ms) lookahead apply-command))
       model))))

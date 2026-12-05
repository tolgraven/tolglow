(require '[afterglow.output.artnet :as artnet]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[tolglow.bench-scheduled-launch :as fixture]
         '[tolglow.bench-show :as bench]
         '[tolglow.show :as show])

(import '[java.lang.management ManagementFactory]
        '[java.security MessageDigest]
        '[java.time Instant]
        '[java.util HexFormat]
        '[java.util.concurrent.locks LockSupport])

(def fixture-revision "e567ca721c61d83f7e65ec3f26f7a68ea5d20443")
(def rehearsal-revision "195918b347c2a46461fb9b89be09a264e2bfab0b")
(def launch-unit-cost
  {:value 675.615375 :unit :microseconds
   :provenance {:method :mean-of-count-level-median-paired-wall-deltas-per-launch
                :receipt (str "https://github.com/tolgraven/tolglow/blob/" fixture-revision
                              "/dev/tolglow/bench_scheduled_launch/linux-x86_64.edn")}})
(def period-ns 25000000)
(def operator-cue "bench-operator-pixel")
(def operator-source {:adapter :repl :session-id "operator"})
(def owner-thread (ManagementFactory/getThreadMXBean))

(defn check! [condition label details]
  (when-not condition
    (throw (ex-info label details))))

(defn with-operator-cue [model]
  (-> model
      (bench/command :operator-effect
                     {:op :registry/publish :kind :effects
                      :definition {:id operator-cue :version 1 :targets ["pixel-0"]
                                   :outputs {:color [0.9 0.1 0.4] :white 0.6}}})
      (bench/command :operator-cue
                     {:op :cue/put
                      :cue {:id operator-cue :effect-id operator-cue :priority 50}})))

(defn with-host [model limit run]
  (let [configured (assoc-in model [:settings :agent-launch-budget :launches-per-beat] limit)
        host (#'fixture/host configured)]
    (try
      (when-let [read-limit (ns-resolve 'tolglow.show 'agent-launch-limit)]
        (check! (= (when (number? limit) limit) (read-limit (:runtime host)))
                "Runtime reported a different admission limit" {:expected limit}))
      (run host)
      (finally (show/stop! (:runtime host))))))

(defn post! [runtime ms beat tag targets]
  (let [events (#'fixture/events-for targets beat)]
    (#'fixture/tool-at! runtime ms events (str tag "-" beat))))

(def ^:dynamic *post-stages* nil)

(defn split-post! [runtime ms beat tag targets]
  ;; Preserve the fixture's synchronous owner drive. Only this benchmark caller
  ;; installs the temporary submit hook. No transport or hardware sink is active.
  (let [marks (long-array 6)
        submit! show/submit!
        mark! (fn [i] (aset-long marks i (System/nanoTime)))
        enqueue-and-tick! (fn [rt type payload & [authority]]
                            (mark! 2)
                            (let [receipt (submit! rt type payload authority)]
                              (mark! 3)
                              (show/tick! rt ms)
                              (mark! 4)
                              receipt))]
    (mark! 0)
    (let [events (#'fixture/events-for targets beat)
          _ (mark! 1)
          receipt (with-redefs [show/submit! enqueue-and-tick!]
                    (show/dispatch-tool! runtime "schedule_events" {:events events}
                                         (assoc @#'fixture/owner-source :command-id (str tag "-" beat))))]
      (mark! 5)
      (vreset! *post-stages* marks)
      receipt)))

(defn committed-sample! [{:keys [runtime capture]} prior-frame]
  (let [{:keys [model status]} @(:state runtime)
        frame (:frame-number model)
        frame-ms (:frame-ms status)]
    (check! (and (= (inc prior-frame) frame (:frame-number @capture))
                 (= 18 (count (:universes @capture)))
                 (not-any? status [:error :output-error :restored?])
                 (number? frame-ms))
            "Expected this owner cycle to commit and send one fresh frame"
            {:previous prior-frame :committed frame :sink (:frame-number @capture)})
    {:frame frame :frame-ms frame-ms}))

(defn stage-sample! [marks]
  (check! (and marks (every? pos? marks) (apply <= (seq marks)))
          "Missing or unordered agent-post boundary" {})
  (zipmap [:events :before-submit :enqueue :owner-tick :after-tick]
          (mapv - (next marks) marks)))

(defn operator! [runtime ms beat]
  (let [event {:id (str "operator-pixel-" beat) :op :cue/launch :cue-id operator-cue
               :at {:beat beat} :launch {:mode :one-shot :duration {:beats 0.5}}}
        reply (show/post-events! runtime [event]
                                 {:source operator-source :command-id (str "operator-post-" beat)})]
    (show/tick! runtime ms)
    (let [receipt (deref reply 1000 :timeout)]
      (check! (= [:accepted [(:id event)] [(double beat)]]
                 ((juxt :status :event-ids :due-beats) receipt))
              "Operator launch did not commit" {:receipt receipt})
      receipt)))

(defn expected-instances [targets]
  (into {} (map (fn [{:keys [id cue-id]}] [cue-id {:targets [id] :rendered? true}])) targets))

(defn verify-tick! [{:keys [runtime capture]} beat targets operator?]
  (let [{:keys [model status]} @(:state runtime)
        active (#'fixture/instance-targets (:instances model))
        operators (filter #(= operator-cue (:cue-id %)) (vals (:instances model)))]
    (check! (and (== beat (get-in model [:transport :beat]))
                 (= (:frame-number model) (:frame-number @capture))
                 (= 18 (count (:universes @capture)))
                 (not-any? status [:error :output-error])
                 (= (expected-instances targets) active)
                 (if operator?
                   (and (= 1 (count operators))
                        (let [{:keys [targets definition]} (first operators)]
                          (= ["pixel-0"] (or targets (:targets definition))))
                        (some? (get-in (first operators) [:system :last-frame-number])))
                   (empty? operators)))
            "Capture and exact rendered targets must match on the due beat"
            {:beat beat :actual-beat (get-in model [:transport :beat])
             :expected-targets (mapv :id targets) :active active :status status})))

(defn expected-receipt! [receipt beat kept dropped]
  (let [ids (fn [targets] (mapv :id (#'fixture/events-for targets beat)))
        refusals (mapv (fn [id] {:event-id id :due-beat (double beat) :reason :over-budget})
                       (ids dropped))]
    (check! (and (= :accepted (:status receipt))
                 (= (ids kept) (:event-ids receipt))
                 (= (vec (repeat (count kept) (double beat))) (:due-beats receipt))
                 (= refusals (mapv #(select-keys % [:event-id :due-beat :reason]) (:refusals receipt))))
            "Post receipt did not account for each candidate in input order"
            {:beat beat :expected-kept (ids kept) :expected-refusals refusals :receipt receipt})))

(defn measured [call]
  (let [cpu-start (.getCurrentThreadCpuTime owner-thread)
        start (System/nanoTime)
        result (call)
        finish (System/nanoTime)]
    {:value result :wall-ns (- finish start)
     :owner-cpu-ns (- (.getCurrentThreadCpuTime owner-thread) cpu-start)}))

(defn wait-until! [deadline]
  (loop []
    (let [remaining (- deadline (System/nanoTime))]
      (when (pos? remaining)
        (LockSupport/parkNanos remaining)
        (recur)))))

(defn warm! [{:keys [runtime] :as host} targets limit]
  ;; Exercise all 64 target programs under each limit. Then warm repeated
  ;; burst paths and all matching idle frames before collecting timed trials.
  (show/tick! runtime 0.0)
  (let [groups (partition-all (if (number? limit) limit 64) targets)
        beat (reduce (fn [beat group]
                       (expected-receipt! (post! runtime (- (#'fixture/ms-at beat) 450) beat "prime" group)
                                          beat group [])
                       (show/tick! runtime (#'fixture/ms-at beat))
                       (verify-tick! host beat group false)
                       (inc beat))
                     1 groups)
        end-beat (max 25 (+ beat 8))
        expected (if (number? limit) (subvec targets 0 limit) targets)]
    (doseq [frame (range (* beat 20) (* end-beat 20))]
      (let [ms (* 25.0 frame)
            frame-in-beat (mod frame 20)
            due-beat (inc (quot frame 20))]
        (case frame-in-beat
          2 (expected-receipt! (post! runtime ms due-beat "warm" targets)
                               due-beat expected (subvec targets (count expected)))
          3 (operator! runtime ms due-beat)
          (show/tick! runtime ms))))
    end-beat))

(defn machine []
  (merge (#'fixture/machine)
         {:cpu-affinity (some->> (#'fixture/local-text "/proc/self/status")
                               (re-find #"(?m)^Cpus_allowed_list:\s*(\S+)") second)
          :cgroup-effective-cpus (#'fixture/local-text "/sys/fs/cgroup/cpuset.cpus.effective")
          :cgroup-cpu-usage (#'fixture/local-text "/sys/fs/cgroup/cpu.stat")}))

(defn paced-trial! [{:keys [runtime compiles] :as host} targets expected round beat deadline forecast]
  (let [[rows next-deadline rebases]
        (reduce (fn [[rows deadline rebases] offset]
                  (let [ms (+ (#'fixture/ms-at (dec beat)) (* 25.0 offset))
                        phase (case offset 2 :agent-post 3 :operator-post 20 :due :idle)
                        _ (wait-until! deadline)
                        lag (- (System/nanoTime) deadline)
                        prior @compiles
                        split? (and *post-stages* (#{:agent-post :due} phase))
                        prior-frame (when split? (get-in @(:state runtime) [:model :frame-number]))
                        result (measured #(case phase
                                            :agent-post (post! runtime ms beat "paced" targets)
                                            :operator-post (operator! runtime ms beat)
                                            (show/tick! runtime ms)))
                        row (cond-> (-> result (dissoc :value)
                                        (assoc :phase phase :beat beat :wake-ns lag :compiles (- @compiles prior)))
                              split? (assoc :committed (committed-sample! host prior-frame))
                              (and split? (= :agent-post phase))
                              (assoc :stages-ns (stage-sample! @*post-stages*)))]
                    (when (= :agent-post phase)
                      (expected-receipt! (:value result) beat expected (subvec targets (count expected))))
                    (when (and (zero? round) (= :operator-post phase))
                      (vreset! forecast (show/launch-forecast runtime launch-unit-cost)))
                    (when (= :due phase)
                      (verify-tick! host beat expected true))
                    (let [end (System/nanoTime)
                          next-nominal (+ deadline period-ns)
                          overrun? (> end next-nominal)]
                      [(cond-> rows
                         (not= :idle phase) (conj row))
                       ;; Reset the wall clock after an overrun without dropping
                       ;; any logical frames or the measured over-budget tick.
                       (max next-nominal end)
                       (if overrun? (inc rebases) rebases)])))
                [[] deadline 0]
                (range (if (zero? round) 0 1) 21))]
    [rows next-deadline rebases]))

(defn distribution-ms [nanos]
  (bench/distribution (map #(/ % 1e6) nanos)))

(defn summarize-timing [rows]
  (let [wall (map :wall-ns rows)
        elapsed (map #(+ (:wall-ns %) (:wake-ns %)) rows)]
    {:n (count rows)
     :owner-or-call-wall-ms (distribution-ms wall)
     :owner-thread-cpu-ms (distribution-ms (map :owner-cpu-ns rows))
     :wake-lag-ms (distribution-ms (map :wake-ns rows))
     :wake-plus-wall-ms (distribution-ms elapsed)
     :wall-over-25ms (count (filter #(< period-ns %) wall))
     :wake-plus-wall-over-25ms (count (filter #(< period-ns %) elapsed))
     :programs-compiled (reduce + (map :compiles rows))}))

(defn paced! [{:keys [model cues]} limit rounds]
  (check! (and (pos-int? rounds) (.isCurrentThreadCpuTimeSupported owner-thread)
               (or (= :unlimited limit) (and (pos-int? limit) (<= limit (count cues)))))
          "Paced measurement needs a supported launch limit, sample count, and thread CPU timing"
          {:limit limit :rounds rounds})
  (.setThreadCpuTimeEnabled owner-thread true)
  (with-host model limit
    (fn [host]
      (let [warm-end (warm! host cues limit)
            expected (if (number? limit) (subvec cues 0 limit) cues)
            before {:machine (machine) :load-avg (#'fixture/load-average) :gc (bench/gc-snapshot)}
            forecast-example (volatile! nil)
            start (System/nanoTime)
            [rows _ rebases] (reduce (fn [[rows deadline rebases] round]
                                       (let [[new-rows next-deadline new-rebases]
                                             (paced-trial! host cues expected round
                                                           (+ warm-end 1 round) deadline forecast-example)]
                                         [(into rows new-rows) next-deadline (+ rebases new-rebases)]))
                                     [[] (+ start period-ns) 0]
                                     (range rounds))
            elapsed-ms (/ (- (System/nanoTime) start) 1e6)
            after {:machine (machine) :load-avg (#'fixture/load-average) :gc (bench/gc-snapshot)}
            summary (into {} (map (fn [[phase samples]] [phase (summarize-timing samples)]))
                          (group-by :phase rows))]
        (check! (zero? (get-in summary [:due :programs-compiled]))
                "Paced due ticks compiled a program" {:summary summary})
        {:recorded-at (str (Instant/now)) :mode :paced :limit limit
         :method {:clock :real-monotonic-40hz-paced-exact-logical-beat
                  :rounds rounds :warmup-through-logical-beat warm-end
                  :requested-agent-events 64 :expected-fired-agent-events (count expected)
                  :operator-pixel :pixel-0
                  :includes [:full-owner-tick :committed-ingress :schedule-delivery :instance-evaluation
                             :cpu-render :in-memory-dmx-handoff]
                  :excludes [:room-rendering :physical-output :model-inference :gpu :uncached-compilation
                             :independent-physical-output-scheduler]}
         :forecast-before-first-due @forecast-example
         :pace {:elapsed-ms elapsed-ms :wall-deadline-rebases rebases}
         :before before :after after :summary summary
         :raw rows}))))

(defn write-receipt! [receipt path]
  (let [receipt (merge {:revisions {:tolglow (System/getProperty "tolglow.rehearsal.product")
                                   :afterglow (System/getProperty "tolglow.rehearsal.afterglow")
                                   :fixture fixture-revision :reference-rehearsal rehearsal-revision}
                        :rig {:pixels 2048 :moving-heads 64 :base-effects 4 :bpm 120.0
                              :effect-workers 2 :spatial-workers 1}}
                       receipt)]
    (with-open [writer (io/writer path)]
      (pprint/pprint receipt writer))
    (pprint/pprint (:summary receipt))))

(defn corpus []
  (update (#'fixture/register-cues (bench/corpus 2048 64)) :model with-operator-cue))


(defn frame-sample [{:keys [runtime capture]} cues]
  (let [{:keys [universes frame-number]} @capture
        {:keys [model]} @(:state runtime)
        digest (MessageDigest/getInstance "SHA-256")
        schedule (show/schedule runtime)]
    (doseq [[universe buffer] (sort-by key universes)]
      (.update digest ^bytes (artnet/artdmx-packet universe 1 buffer)))
    {:frame-number frame-number
     :beat (get-in model [:transport :beat])
     :artdmx-sha256 (.formatHex (HexFormat/of) (.digest digest))
     :packet-count (count universes)
     :dimmer-bytes (mapv #(#'fixture/dimmer-byte @capture %) cues)
     :pixel-0-rgbw (mapv #(bit-and 255 (aget ^bytes (get universes 1) %)) (range 4))
     :upcoming (mapv #(select-keys % [:event-id :due-beat]) (:upcoming schedule))
     :recent (mapv #(select-keys % [:event-id :status :due-beat :at-beat :reason :code :source])
                   (:recent schedule))}))

(defn move-into-full-line! [runtime target]
  (let [later (measured #(post! runtime 1030.0 6 "later" [target]))
        event-id (first (get-in later [:value :event-ids]))
        moved (measured #(let [reply (show/submit! runtime
                                                   {:op :schedule/move :event-id event-id
                                                    :source operator-source :at {:beat 4}
                                                    :command-id "move-into-full-line"})]
                            (show/tick! runtime 1040.0)
                            (deref reply 1000 :timeout)))
        before (:upcoming (show/schedule runtime))]
    (expected-receipt! (:value later) 6 [target] [])
    (check! (and (= [:rejected :over-budget] ((juxt :status :code) (:value moved)))
                 (= {:event-id event-id :due-beat 4.0 :reason :over-budget}
                    (select-keys (get-in moved [:value :details]) [:event-id :due-beat :reason]))
                 (= 6.0 (:due-beat (some #(when (= event-id (:event-id %)) %) before))))
            "The over-budget move must leave the original event pending on beat 6"
            {:move (:value moved) :event-id event-id :pending before})
    {:original-post later :move moved :original-event-id event-id}))

(defn functional-arm! [{:keys [model cues]} limit groups moved?]
  (with-host model limit
    (fn [{:keys [runtime] :as host}]
      (show/tick! runtime 0.0)
      (let [kept (volatile! [])
            receipts (loop [posts [] i 0 [group & remaining] groups]
                       (if (seq group)
                         (let [slots (if (number? limit) (- limit (count @kept)) (count group))
                               group-kept (subvec group 0 (min slots (count group)))
                               measured-post (measured #(post! runtime (+ 1000.0 (* 10.0 i)) 4 (str "same-line-" i) group))]
                           (expected-receipt! (:value measured-post) 4 group-kept (subvec group (count group-kept)))
                           (vswap! kept into group-kept)
                           (recur (conj posts measured-post) (inc i) remaining))
                         posts))
            _ (when (empty? groups) (show/tick! runtime 1000.0))
            _ (operator! runtime 1025.0 4)
            extra-target (nth cues 8)
            move (when moved? (move-into-full-line! runtime extra-target))
            forecast (show/launch-forecast runtime launch-unit-cost)
            samples (mapv (fn [[ms beat expected operator?]]
                            (show/tick! runtime ms)
                            (verify-tick! host beat expected operator?)
                            (frame-sample host cues))
                          [[1975.0 3.95 [] false]
                           [2000.0 4.0 @kept true]
                           [2025.0 4.05 @kept true]])
            original (when move
                       (show/tick! runtime 3000.0)
                       (verify-tick! host 6.0 [extra-target] false)
                       (let [sample (frame-sample host cues)
                             event-id (:original-event-id move)]
                         (check! (= [event-id :fired 6.0 6.0]
                                    (some (fn [entry]
                                            (when (= event-id (:event-id entry))
                                              ((juxt :event-id :status :due-beat :at-beat) entry))) (:recent sample)))
                                 "Moved event must fire only at its unchanged original beat" {:event-id event-id})
                         sample))
            count-kept (count @kept)
            all-ids (mapv :id (#'fixture/events-for (vec (mapcat identity groups)) 4))
            kept-ids (mapv :id (#'fixture/events-for @kept 4))
            fired (->> (get-in samples [1 :recent])
                       (filter #(and (= :fired (:status %)) (= 4.0 (:due-beat %) (:at-beat %))))
                       (mapv :event-id))
            refused (into [] (mapcat #(get-in % [:value :refusals])) receipts)
            remaining-ids (mapv :event-id (get-in samples [1 :upcoming]))]
        (check! (and (= (drop (max 0 (- (inc count-kept) 64)) (conj kept-ids "operator-pixel-4")) fired)
                     (= (set all-ids) (into (set kept-ids) (map :event-id) refused))
                     (= (if move [(:original-event-id move)] []) remaining-ids)
                     (= (cond-> (conj kept-ids "operator-pixel-4")
                          move (conj (:original-event-id move)))
                        (mapv :event-id (get-in samples [0 :upcoming])))
                     (= (cond-> [] (pos? count-kept)
                                 (conj {:due-beat 4.0 :launch-count count-kept :unestimated-event-count 0
                                        :estimated-cost (* count-kept (:value launch-unit-cost))})
                                 move
                                 (conj {:due-beat 6.0 :launch-count 1 :unestimated-event-count 0
                                        :estimated-cost (:value launch-unit-cost)}))
                        (:beats forecast)))
                "Committed queue, forecast, and on-beat dispositions must match all attempted events"
                {:forecast forecast :fired fired :remaining remaining-ids :refused-count (count refused)})
        {:limit limit :kept-agent-event-ids kept-ids
         :agent-post-receipts receipts :samples samples
         :move move :later-frame original :forecast-before-due forecast}))))

(defn bytes-across [arm key]
  (mapv key (:samples arm)))

(defn verify-arm-output! [full kept operator kept-indices]
  (let [full-bytes (bytes-across full :dimmer-bytes)
        kept-bytes (bytes-across kept :dimmer-bytes)
        operator-bytes (bytes-across operator :dimmer-bytes)
        expected (mapv (fn [full operator]
                         (mapv (fn [idx]
                                 (nth (if (contains? kept-indices idx) full operator) idx))
                               (range (count full))))
                       full-bytes operator-bytes)]
    (check! (and (= expected kept-bytes)
                 (every? true? (map > (nth full-bytes 1) (nth operator-bytes 1)))
                 (= (bytes-across operator :pixel-0-rgbw)
                    (bytes-across full :pixel-0-rgbw)
                    (bytes-across kept :pixel-0-rgbw))
                 (= [87 10 39 58] (get-in kept [:samples 1 :pixel-0-rgbw])))
            "Retained movers must match uncapped output and other movers plus the operator must match control"
            {:expected expected :actual kept-bytes})))

(defn functional! [{:keys [cues] :as corpus} golden]
  (let [full (functional-arm! corpus :unlimited [cues] false)
        capped (functional-arm! corpus 8 [cues] false)
        reference (functional-arm! corpus :unlimited [(subvec cues 0 8)] false)
        operator (functional-arm! corpus :unlimited [] false)
        split-move (functional-arm! corpus 8 [(subvec cues 0 5) (subvec cues 5)] true)
        baseline (edn/read-string (slurp golden))
        hashes #(bytes-across % :artdmx-sha256)]
    (check! (and (= (hashes full) (hashes (:agent-and-operator baseline)))
                 (= (hashes operator) (hashes (:operator-only baseline)))
                 (= (hashes capped) (hashes reference) (hashes split-move)))
            "Captured ArtDMX frames must match the earlier full and operator controls and the kept-subset reference"
            {:full (hashes full) :capped (hashes capped)
             :reference (hashes reference) :operator (hashes operator) :split-move (hashes split-move)})
    (verify-arm-output! full capped operator (set (range 8)))
    (verify-arm-output! full split-move operator (set (range 8)))
    {:mode :functional :method {:clock :manual-exact-beats :output :in-memory-artdmx
                                :sha256 :concatenated-artdmx-in-universe-order}
     :summary {:attempted-agent-launches 64 :capped-fired (count (:kept-agent-event-ids capped))
               :capped-over-budget (count (get-in capped [:agent-post-receipts 0 :value :refusals]))
               :split-kept (mapv #(count (get-in % [:value :event-ids])) (:agent-post-receipts split-move))
               :split-over-budget (mapv #(count (get-in % [:value :refusals])) (:agent-post-receipts split-move))
               :capped-capture-matches-kept-subset? true :operator-rgbw [87 10 39 58]
               :operator-output-matches-control? true :uncapped-and-operator-captures-match-prior? true
               :over-budget-move-remained-at-beat 6.0}
     :arms {:uncapped full :capped capped :kept-subset-reference reference
            :operator-only operator :split-posts-and-move split-move}}))

(let [[mode arg rounds-or-output output] *command-line-args*]
  (case mode
    "split" (binding [*post-stages* (volatile! nil)]
              (with-redefs [post! split-post!]
                (write-receipt! (assoc (paced! (corpus) (edn/read-string arg) (parse-long rounds-or-output))
                                       :mode :split-post)
                                output)))
    "functional" (write-receipt! (functional! (corpus) arg) rounds-or-output)
    "paced" (write-receipt! (paced! (corpus) (edn/read-string arg) (parse-long rounds-or-output)) output)
    "suite" (let [show-corpus (corpus)
                  rounds (parse-long rounds-or-output)
                  path #(io/file output %)]
              (write-receipt! (functional! show-corpus arg) (path "budget-functional.edn"))
              (write-receipt! (paced! show-corpus 8 rounds) (path "budget-paced-capped.edn"))
              (write-receipt! (paced! show-corpus :unlimited rounds) (path "budget-paced-unlimited.edn")))
    (throw (ex-info "Use functional GOLDEN-EDN OUTPUT, paced LIMIT ROUNDS OUTPUT, or suite GOLDEN-EDN ROUNDS OUTPUT-DIR"
                    {:mode mode}))))

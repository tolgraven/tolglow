(require '[clojure.string :as str]
         '[clojure.java.io :as io]
         '[tolglow.cue-timing :as timing]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show])

(import '(com.sun.management ThreadMXBean)
        '(java.lang.management ManagementFactory)
        '(java.nio.charset StandardCharsets)
        '(java.security MessageDigest)
        '(java.util HexFormat))

(def ^ThreadMXBean threads (ManagementFactory/getThreadMXBean))
(def arm (first *command-line-args*))
(def fork (second *command-line-args*))
(def smoke? (= "1" (System/getenv "GRID_SMOKE")))
(def model (assoc (demo/model) :show-id "grid-lease-cost-capture"))
(def scenarios (vec (for [n [4 64] mix [:no-held :mixed :all-held]] [n mix])))
(def dwell-times (range 50 500 25))
(def owner-repeats (if smoke? 1 12))
(def kernel-repeats (if smoke? 1 8))
(def kernel-batch-size (if smoke? 20 1200))

(defn row [& values]
  (println (str/join "\t" values))
  (flush))

(defn check [passed details]
  (when-not passed (throw (ex-info "Capture mismatch" details))))

(defmacro measured [& body]
  `(let [alloc-before# (.getCurrentThreadAllocatedBytes threads)
         cpu-before# (.getCurrentThreadCpuTime threads)
         result# (do ~@body)
         cpu-after# (.getCurrentThreadCpuTime threads)
         alloc-after# (.getCurrentThreadAllocatedBytes threads)]
     [(- cpu-after# cpu-before#) (- alloc-after# alloc-before#) result#]))

(defn write-measurement [kind n mix repeat operations [cpu bytes _]]
  (row "measure" fork arm kind n (name mix) repeat operations cpu bytes))

(defn intent [id cue grid mode source target]
  {:op :cue/launch :command-id id :gesture-id id :cue-id cue :grid grid :source source
   :launch (cond-> {:mode mode}
             target (assoc :targets [target])
             (#{:one-shot :timed} mode) (assoc :duration {:beats 1/2}))})

(defn plan [n mix]
  (mapv (fn [i]
          (let [held? (or (= :all-held mix) (and (= :mixed mix) (even? i)))
                mode (if held? :held (nth [:persistent :timed :one-shot] (mod i 3)))
                source (if (and held? (odd? (quot i (if (= :mixed mix) 2 1))))
                         {:adapter :push-2 :session-id "push" :note (+ 36 (mod i 8))}
                         {:adapter :web :session-id "tablet"})]
            (intent (str "cue-" i) (if (even? i) :ember :ice) {:beats 1} mode source
                    (:id (nth (demo/fixtures) (mod i 8))))))
        (range n)))

(defn ack [reply]
  (deref reply 0 ::unrealized))

(defn committed-model [runtime]
  (:model @(:state runtime)))

(defn pending-ids [runtime]
  (mapv :command-id (:pending-cue-launches (show/snapshot runtime))))

(defn output-bytes [packets]
  (mapv (fn [[universe ^bytes levels]] [universe (vec levels)]) (sort-by key packets)))

(defn digest [data]
  (let [hash (MessageDigest/getInstance "SHA-256")]
    (.formatHex (HexFormat/of) (.digest hash (.getBytes (pr-str data) StandardCharsets/UTF_8)))))

(defn capture-runtime [capture?]
  (let [packets (volatile! [])
        runtime (show/create-runtime
                 {:model model :workspace-options nil :serial-effects? true :workers 1
                  :physical-now-ms (constantly 0)
                  :effect-log! (constantly nil)
                  :sink {:send! (fn [universes _]
                                  (when capture? (vswap! packets conj (output-bytes universes))))}})
        events (volatile! [])]
    (when capture?
      (show/attach-observer!
       runtime ::capture
       (fn [] {:events! (fn [_ batch _ _]
                          (doseq [{:keys [type data]} batch
                                  :when (#{:cue/launch-cancelled :cue/launch-fired :cue/launch-missed} type)]
                            (vswap! events conj [type (select-keys data [:command-id :status :reason :order :instance-id])])))
               :frame! (constantly nil) :tracing? (constantly false) :close! (constantly nil)})))
    [runtime packets events]))

(defn checked-status [runtime]
  (let [status (:status @(:state runtime))]
    (check (nil? (:error status)) {:frame-error (:error status)})))

(defn owner-burst [n mix round capture?]
  (let [commands (plan n mix)
        ids (mapv :command-id commands)
        [runtime packets events] (capture-runtime capture?)]
    (try
      (let [promises (mapv #(show/submit! runtime %) commands)]
        (show/tick! runtime 25)
        (let [admitted (mapv ack promises)]
          (check (= (vec (repeat n :pending)) (mapv :status admitted)) {:intake admitted})
          (check (every? #(= 1 (:due-beat %)) admitted) {:due-beats admitted})
          (let [queued (when capture? (pending-ids runtime))
                dwell (measured (doseq [ms dwell-times] (show/tick! runtime ms)))
                before-due (mapv #(show/quantized-cue-status runtime %) ids)]
            (check (= admitted before-due) {:n n :mix mix :early-dispatch true})
            (let [due (measured (show/tick! runtime 500))
                  fired (mapv #(show/quantized-cue-status runtime %) ids)
                  instances (sort-by :order (vals (:instances (committed-model runtime))))]
              (checked-status runtime)
              (check (every? #(and (= :fired (:status %)) (= 500 (get-in % [:admitted-at :time-ms]))) fired)
                     {:n n :mix mix :receipt fired})
              (check (= (mapv :instance-id fired) (mapv :id instances)) {:n n :mix mix :order false})
              (when (some? round)
                (write-measurement "owner-dwell" n mix round (count dwell-times) dwell)
                (write-measurement "owner-due" n mix round 1 due))
              (when capture?
                (show/tick! runtime 525)
                (checked-status runtime)
                (let [later (pending-ids runtime) payload [admitted queued before-due fired later @events @packets]]
                  (check (= ids queued) {:queue queued :expected ids})
                  (check (empty? later) {:still-pending later})
                  (check (= 21 (count @packets)) {:frames (count @packets)})
                  (check (and (seq (last @packets)) (some (fn [[_ levels]] (some #(not= 0 %) levels)) (last @packets)))
                         {:n n :mix mix :unexpected-blank-output true})
                  (check (= ids (mapv (comp :command-id second) @events)) {:events @events})
                  (row "equal" fork arm "owner-burst" n (name mix) (count @packets) (digest payload))))))))
      (finally (show/stop! runtime)))))

(defn lease-boundary-capture []
  (let [stale-a {:adapter :web :session-id "expired-a"}
        stale-b {:adapter "web" :session-id "expired-b"}
        renewed {:adapter :web :session-id "renewed"}
        push {:adapter :push-2 :session-id "push" :note 36}
        specs [["normal-a" :persistent stale-a] ["stale-a" :held stale-a]
               ["normal-b" :timed stale-b] ["renewed" :held renewed]
               ["normal-c" :one-shot renewed] ["stale-b" :held stale-b]
               ["push-a" :held push] ["push-b" :held push] ["normal-d" :persistent stale-b]]
        ids (mapv first specs)
        survivors (filterv (complement #{"stale-a" "stale-b"}) ids)
        [runtime packets events] (capture-runtime true)]
    (try
      (let [replies (mapv (fn [[id mode source]]
                            (show/submit! runtime (intent id :ember {:beats 22} mode source :head-1))) specs)]
        (show/tick! runtime 100)
        (let [admitted (mapv ack replies)]
          (check (every? #(= :pending (:status %)) admitted) {:intake admitted})
          (show/tick! runtime 10100)
          (let [at-lease-boundary (pending-ids runtime)]
            (check (= ids at-lease-boundary) {:lease-boundary at-lease-boundary})
            (swap! (:leases runtime) assoc "renewed" 10900)
            (show/tick! runtime 11000)
            (let [receipts (mapv #(show/quantized-cue-status runtime %) ids)
                  expected (vec (concat (map (fn [id] [:cue/launch-cancelled id]) ["stale-a" "stale-b"])
                                        (map (fn [id] [:cue/launch-fired id]) survivors)))
                  observed (mapv (fn [[type receipt]] [type (:command-id receipt)]) @events)]
              (check (= expected observed) {:expected expected :observed observed})
              (check (= [[:cancelled :lease-expired] [:cancelled :lease-expired]]
                        (mapv (juxt :status :reason) ((juxt #(nth % 1) #(nth % 5)) receipts)))
                     {:expiry receipts})
              (check (empty? (pending-ids runtime)) {:pending-at-due (pending-ids runtime)})
              (let [release (show/submit! runtime {:op :cue/cancel-launch :command-id "up"
                                                   :source push :launch-command-id "push-a" :reason :held-release})]
                (show/tick! runtime 11025)
                (let [result (ack release)
                      instance (fn [id] (get-in (committed-model runtime)
                                               [:instances (:instance-id (show/quantized-cue-status runtime id))]))
                      phases (mapv (comp :phase instance) ["push-a" "push-b" "renewed"])]
                  (checked-status runtime)
                  (check (= :accepted (:status result)) {:release result})
                  (check (and (not= :running (first phases)) (= [:running :running] (subvec phases 1)))
                         {:phases phases})
                  (check (= 4 (count @packets)) {:frames (count @packets)})
                  (row "equal" fork arm "lease-and-release" 9 "mixed" (count @packets)
                       (digest [admitted at-lease-boundary receipts @events result phases @packets]))))))))
      (finally (show/stop! runtime)))))

(defn unexpected-dispatch [& _]
  (throw (IllegalStateException. "A dwell-only batch crossed the due beat")))

(defn kernel-batch [queued identity n]
  (measured
    (loop [i 0 current queued]
      (if (< i n)
        (recur (inc i) (timing/advance current identity 50 {} unexpected-dispatch))
        current))))

(defn kernel-matrix []
  (let [identity [(:show-id model) (:epoch model) :internal nil nil 0]
        basis (assoc-in model [:transport :beat] 0.05)
        queued (into {} (for [[n mix :as scenario] scenarios]
                          [scenario (reduce (fn [current request]
                                              (let [grid (:grid request)
                                                    result (timing/schedule current identity 25
                                                                            {:grid grid :command (dissoc request :grid)}
                                                                            unexpected-dispatch)]
                                                (check (= :pending (get-in result [:ack :status])) {:request request})
                                                (:model result))) basis (plan n mix))]))]
    (doseq [_ (range (if smoke? 1 8)) scenario scenarios]
      (kernel-batch (queued scenario) identity kernel-batch-size))
    (doseq [repeat (range kernel-repeats) [n mix :as scenario] (if (even? repeat) scenarios (rseq scenarios))]
      (let [m (queued scenario) result (kernel-batch m identity kernel-batch-size)]
        (check (identical? m (nth result 2)) {:n n :mix mix :kernel-batch-mutation true})
        (write-measurement "advance-dwell" n mix repeat kernel-batch-size result)))))

(check (and (.isThreadAllocatedMemorySupported threads) (.isCurrentThreadCpuTimeSupported threads))
       {:thread-counters :unavailable})
(.setThreadAllocatedMemoryEnabled threads true)
(.setThreadCpuTimeEnabled threads true)
(row "meta" fork arm "java" (System/getProperty "java.version"))
(row "meta" fork arm "source" (str (io/resource "tolglow/cue_timing.clj")))
(doseq [[n mix] scenarios] (owner-burst n mix nil true))
(lease-boundary-capture)
(when-not smoke?
  (doseq [_ (range 16) [n mix] scenarios] (owner-burst n mix nil false)))
(doseq [repeat (range owner-repeats) [n mix] (if (even? repeat) scenarios (rseq scenarios))]
  (owner-burst n mix repeat false))
(kernel-matrix)
(shutdown-agents)

(ns clock-micro
  (:require [afterglow.control.model :as control]
            [tolglow.show :as show])
  (:import [com.sun.management ThreadMXBean]
           [java.lang.management ManagementFactory]))

(set! *warn-on-reflection* true)

(def ^:private stable [25])

(def ^:private jittered [21 28 24 30 18 27 22 30])

(def ^:private fractional-jitter-us [21123 28219 24377 30231 18127 27119 22253 28551])

(def ^:private tick-count 4096)

(def ^:private repeats-per-sample 32)

(def ^:private measured-samples 5)

(def ^:private warm-samples 4)

(def ^:private source-clock (var-get (ns-resolve 'tolglow.show 'source-clock-model)))

(def ^:private initial-model
  (control/new-show {:show-id :clock-micro
                     :rig {:fixtures []}
                     :transport {:beat 0.0 :bpm 120.0 :playing? true}}))

(defn- runtime [sink]
  (show/create-runtime {:model initial-model :serial-effects? true
                        :workspace-options nil :physical-now-ms (constantly 0)
                        :sink {:send! sink}}))

(defn- fixtureless-sink [counts]
  (fn [universes _]
    (vswap! counts #(-> % (update :calls inc) (update :universes + (count universes))))))

(defn- workload [deltas scale change-tempo?]
  (let [time-sums (take tick-count (rest (reductions + 0 (cycle deltas))))
        times (if (= 1 scale) (vec time-sums) (mapv #(/ % (double scale)) time-sums))
        tempos (if change-tempo? (cycle [100.0 150.0 120.0]) [])
        edits (into {} (map vector (range 199 tick-count 200) tempos))]
    {:times (object-array times)
     :edits (object-array (map edits (range tick-count)))
     :inputs {:intervals deltas :intervals-per-ms scale :ticks tick-count :initial-bpm 120.0
              :tempo-after-tick (when change-tempo? {:every 200 :bpms [100.0 150.0 120.0]})
              :last-tick-ms (peek times)}}))

(defn- drive [rt model candidate? {:keys [times edits]}]
  (let [^objects times times
        ^objects edits edits]
    (loop [i 0, current model, segment nil]
      (if (< i (alength times))
        (let [now (aget times i)
              result (if candidate?
                       (source-clock rt current now segment)
                       (source-clock rt current now))
              next-model (nth result 0)
              bpm (aget edits i)]
          (recur (inc i)
                 (if bpm (assoc-in next-model [:transport :bpm] bpm) next-model)
                 (nth result 3 nil)))
        (get-in current [:transport :beat])))))

(defn- batch [rt model candidate? load]
  (loop [i 0, checksum 0.0]
    (if (< i repeats-per-sample)
      (recur (inc i) (+ checksum (double (drive rt model candidate? load))))
      checksum)))

(defn- measure [^ThreadMXBean counter tid rt model candidate? load]
  (let [start-cpu (.getCurrentThreadCpuTime counter)
        start-allocated (.getThreadAllocatedBytes counter (long tid))
        start-wall (System/nanoTime)
        checksum (batch rt model candidate? load)
        end-wall (System/nanoTime)
        end-allocated (.getThreadAllocatedBytes counter (long tid))
        end-cpu (.getCurrentThreadCpuTime counter)]
    {:ticks (* tick-count repeats-per-sample) :clock-checksum checksum
     :allocated-bytes (- end-allocated start-allocated)
     :thread-cpu-ns (- end-cpu start-cpu)
     :wall-ns (- end-wall start-wall)}))

(defn- micro [candidate? reversed?]
  (let [^ThreadMXBean counter (ManagementFactory/getThreadMXBean)
        tid (.threadId (Thread/currentThread))
        sends (volatile! {:calls 0 :universes 0})
        rt (runtime (fixtureless-sink sends))
        model (:model @(:state rt))
        workloads [[:stable (workload stable 1 false)]
                   [:jittered (workload jittered 1 false)]
                   [:fractional-jitter (workload fractional-jitter-us 1000 false)]
                   [:tempo-edits (workload jittered 1 true)]]
        workloads (if reversed? (reverse workloads) workloads)]
    (try
      (assert (.isThreadAllocatedMemorySupported counter))
      (.setThreadAllocatedMemoryEnabled counter true)
      (assert (.isCurrentThreadCpuTimeSupported counter))
      (.setThreadCpuTimeEnabled counter true)
      (doseq [[label load] workloads]
        (dotimes [_ warm-samples] (batch rt model candidate? load))
        (let [samples (mapv (fn [_] (measure counter tid rt model candidate? load))
                            (range measured-samples))]
          (prn {:kind :micro :case label :inputs (:inputs load) :warm-samples warm-samples
                :samples samples :captured-sends (:universes @sends)})
          (flush)))
      (finally (show/stop! rt)))
    (assert (zero? (:universes @sends)))))

(def ^:private source {:adapter :repl :session-id "clock-micro"})

(defn- checkpoint [beat time-ms]
  {:at time-ms :beat beat :hex (Double/toHexString (double beat))})

(defn- public-probe [label deltas tempo-edits targets extra-ticks candidate?]
  (let [sends (volatile! {:calls 0 :universes 0})
        rt (runtime (fixtureless-sink sends))
        stop-ms (+ 50 (apply max (vals targets)))
        ticks (into (sorted-set)
                    (concat (take-while #(<= % stop-ms) (reductions + 0 (cycle deltas)))
                            (keys tempo-edits) (vals targets) extra-ticks))
        events (mapv (fn [beat] {:id (str "beat-" beat) :op :master/set
                                 :value (/ beat 20.0) :at {:beat beat}}) (keys targets))
        observed
        (try
          (let [reply (show/submit! rt {:op :schedule/post :command-id "clock-micro-schedule"
                                        :source source :events events})
                samples (reduce (fn [frames now]
                                  (let [bpm (get tempo-edits now)
                                        tempo (when bpm (show/submit! rt {:op :transport/set
                                                                          :command-id (str "clock-micro-tempo-" now)
                                                                          :source source :transport {:bpm bpm}}))]
                                    (show/tick! rt now)
                                    (when tempo (assert (= :accepted (:status (deref tempo 1000 ::missing)))
                                                        (str "Transport command at " now)))
                                    (assoc frames now (get-in @(:state rt) [:model :transport :beat]))))
                                (sorted-map) ticks)
                receipt (deref reply 1000 ::missing)
                recent (into {} (map (juxt :event-id identity) (:recent (show/schedule rt))))]
            (assert (= :accepted (:status receipt)) (pr-str receipt))
            (assert (= (mapv double (keys targets)) (:due-beats receipt)) (pr-str receipt))
            (assert (empty? (get-in @(:state rt) [:model :rig :fixtures])))
            (mapv (fn [[beat at]]
                    (let [[prior before] (first (rsubseq samples < at))
                          [next after] (first (subseq samples > at))
                          outcome (get recent (str "beat-" beat))]
                      (assert (= :fired (:status outcome)) (pr-str outcome))
                      (assert (= (double beat) (:due-beat outcome)) (pr-str outcome))
                      (when candidate?
                        (assert (< before beat after) (str label " " beat " adjacent samples"))
                        (assert (== beat (get samples at)) (str label " " beat " exact sample"))
                        (assert (= at (:time-ms outcome)) (pr-str outcome)))
                      {:target beat :expected-ms at
                       :before (checkpoint before prior) :on (checkpoint (get samples at) at)
                       :after (checkpoint after next)
                       :outcome (select-keys outcome [:status :due-beat :at-beat :time-ms])}))
                  targets))
          (finally (show/stop! rt)))]
    (assert (zero? (:universes @sends)))
    (prn {:kind :fixtureless :case label :tick-count (count ticks) :stop-after-ms stop-ms
          :intervals-ms deltas :tempo-edits tempo-edits :extra-ticks extra-ticks
          :observed observed :captured-sends (:universes @sends)
          :sink-calls (:calls @sends)})
    (flush)))

(let [[arm fork mode] *command-line-args*
      candidate? (= "candidate" arm)
      fixed (sorted-map 5 2500, 8 4000, 9 4500)
      changed (sorted-map 5 2500, 8 4300, 9 4700)
      edits {2500 100.0, 4300 150.0}]
  (assert (#{"baseline" "candidate"} arm))
  (prn {:kind :environment :arm arm :fork fork :java (System/getProperty "java.version")
        :clojure (clojure-version) :processors (.availableProcessors (Runtime/getRuntime))})
  (when-not (= mode "public") (micro candidate? (= "2" fork)))
  (when (and (= "1" fork) (not= mode "micro"))
    (public-probe :stable stable {} fixed [] candidate?)
    (public-probe :jittered jittered {} fixed [] candidate?)
    (public-probe :tempo-stable stable edits changed [] candidate?)
    (public-probe :tempo-jittered jittered edits changed [] candidate?)
    (public-probe :preceding-fractional-time stable {1000 80.0} (sorted-map 5 3250)
                  [(Math/nextDown 3250.0)] candidate?)
    (public-probe :preceding-fractional-time-no-edit stable {} (sorted-map 16 8000)
                  [(Math/nextDown 8000.0)] candidate?)))

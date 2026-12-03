(require '[reference.audio.shape :as reference]
         '[tolglow.audio.capture :as capture]
         '[tolglow.audio.shape :as shape]
         '[tolglow.qa.audio-lfo :as qa])

(def order-at-tempo {70.0 [:reference :candidate :candidate :reference]
                     180.0 [:candidate :reference :reference :candidate]})

(defn variant [arm run]
  (with-redefs-fn (if (= arm :reference) {#'shape/finish-job reference/finish-job} {}) run))

(defn paced-cells [workloads]
  (let [results (doall
                 (for [[bpm bars arms phase] workloads arm arms]
                   (let [result (variant arm #(qa/capture-budget bpm bars))
                         count-by-id (update-vals (:results result) count)
                         out (assoc result :bpm bpm :bars bars :arm arm :phase phase)]
                     (assert (= (* 6 (dec bars)) (get-in result [:shape-delay-ms :count])) out)
                     (assert (= 6 (count count-by-id)) out)
                     (assert (every? #(= (dec bars) %) (vals count-by-id)) out)
                     (prn out)
                     (flush)
                     out)))]
    (doseq [[cell runs] (group-by (juxt :bpm :phase) results)]
      (assert (apply = (map :results runs)) cell))))

(defn capture-cells [workloads]
  (let [api {:create-manager capture/create-manager :start! capture/start! :close! capture/close!}]
    (doseq [[bpm seconds arms phase] workloads arm arms]
      (let [result (variant arm #(qa/capture-cost api bpm seconds))
            out (assoc result :bpm bpm :simulated-seconds seconds :arm arm :phase phase)]
        (assert (= (* 100 seconds) (get-in result [:cpu-us :count])) out)
        (prn out)
        (flush)))))

(let [[mode] *command-line-args*]
  (prn {:mode mode :java (System/getProperty "java.version")
        :processors (.availableProcessors (Runtime/getRuntime))})
  (case mode
    "paced" (paced-cells [[180.0 3 [:reference :candidate] :warmup]
                           [70.0 5 (order-at-tempo 70.0) :measure]
                           [180.0 5 (order-at-tempo 180.0) :measure]])
    "capture" (capture-cells [[120.0 15 [:reference :candidate] :warmup]
                               [70.0 45 (order-at-tempo 70.0) :measure]
                               [180.0 45 (order-at-tempo 180.0) :measure]])
    "smoke" (do (paced-cells [[180.0 2 [:reference :candidate] :smoke]])
                (capture-cells [[180.0 2 [:reference :candidate] :smoke]])))
  (prn {:status :complete :mode mode}))
(shutdown-agents)

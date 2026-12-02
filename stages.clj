(require '[tolglow.qa.audio-lfo :as qa]
         '[tolglow.audio.fixtures :as fixtures]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio.capture :as capture]
         '[baseline.audio.shape :as old-shape]
         '[baseline.audio.capture :as old])

(def revisions
  {:baseline [#'old-shape/advance-bank old/create-manager old/start! old/close!]
   :guard [#'shape/advance-bank capture/create-manager capture/start! capture/close!]})

(defn summary [values]
  (when-let [values (seq (sort values))]
    (let [ordered (vec values)
          size (count ordered)
          us (fn [q] (/ (nth ordered (min (dec size) (long (* q size)))) 1000.0))]
      {:count size :median-us (us 0.5) :p999-us (us 0.999) :max-us (us 1.0)})))

(defn run-arm [bpm revision seconds]
  (let [[advance-var create-manager start! close!] (revisions revision)
        advance @advance-var
        input (qa/simulated-input (fixtures/passage :delay-synth {:bpm bpm :bars 8})
                                  {:bpm bpm :sample-rate 48000.0 :seconds seconds})
        bean (java.lang.management.ManagementFactory/getThreadMXBean)
        sample-count (* seconds 100)
        owner (long-array sample-count)
        synth (long-array sample-count)
        edges (boolean-array sample-count)
        idx (volatile! -1)
        last-return (volatile! 0)
        specs (update-vals qa/budget-lfos #(assoc % :digest (hash %)))
        open-source (fn [config]
                      (let [source ((:open-source! input) config)]
                        (assoc source :read!
                               (fn [out offset length]
                                 (let [begin (.getCurrentThreadCpuTime bean)
                                       i @idx
                                       _ (when (<= 0 i (dec sample-count))
                                           (aset-long owner i (- begin @last-return)))
                                       data ((:read! source) out offset length)
                                       ended (.getCurrentThreadCpuTime bean)
                                       n (vswap! idx inc)]
                                   (when (< n sample-count)
                                     (aset-long synth n (- ended begin)))
                                   (vreset! last-return ended)
                                   data)))))
        observed (fn [bank specs block]
                   (let [result (advance bank specs block)]
                     (when (seq (:jobs result)) (aset-boolean edges @idx true))
                     result))
        manager (create-manager {:now-ms (:now-ms input) :open-source! open-source})]
    (try
      (with-redefs-fn {advance-var observed}
        (fn []
          (let [handle (start! manager {:default? true :sample-rate 48000.0 :channels 1 :block-frames 480}
                               {:events! (constantly true) :clock! (:clock! input)
                                :shape-specs! (constantly specs) :shapes! (fn [_])})
                result (deref (:result handle) 180000 ::timeout)]
            (assert (= :completed (:status result)) (select-keys result [:status :error]))
            (assert (= @idx sample-count) (str @idx " versus " sample-count))
            {:revision revision :bpm bpm :seconds seconds :all (summary owner) :source (summary synth)
             :closing (summary (keep-indexed #(when (aget edges %1) %2) owner))
             :ordinary (summary (keep-indexed #(when-not (aget edges %1) %2) owner))})))
      (finally (close! manager)))))

(doseq [[bpm seconds arms] [[120.0 15 [:baseline :guard]]
                            [70.0 45 [:baseline :guard :guard :baseline]]
                            [180.0 45 [:guard :baseline :baseline :guard]]]
        revision arms]
  (prn (run-arm bpm revision seconds))
  (flush))
(shutdown-agents)

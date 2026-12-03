(require '[afterglow.runtime.executor :as executor]
         '[clojure.edn :as edn]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.show :as show])
(import '(java.util.concurrent CountDownLatch))

(defn compare-deadline [expected timed?]
  (let [show-tick! show/tick!
      map-work executor/map-work
      phase (volatile! :record)
      interrupt-frame? (volatile! false)
      injected? (volatile! false)
      commit (volatile! nil)
      p (passage/concert 670 :b)
      digests #(mapv :dmx-hash (:frames %))
      options (cond-> {} timed? (assoc :worker-timeout-ms 500))]
  (with-redefs [show/tick!
                (fn [runtime t & [slot]]
                  (vreset! interrupt-frame? (and (= :record @phase) (= 46375.0 t)))
                  (let [result (show-tick! runtime t slot)]
                    (when (and @interrupt-frame? @injected?)
                      (vreset! commit (select-keys @(:state runtime) [:model :status])))
                    result))
                executor/map-work
                (fn [pool f jobs]
                  (if (and @interrupt-frame? (not @injected?) (seq jobs))
                    (let [block (CountDownLatch. 1)]
                      (vreset! injected? true)
                      (try (map-work (assoc pool :timeout-ms 500) (fn [job] (.await block) (f job)) jobs)
                           (finally (.countDown block))))
                    (map-work pool f jobs)))]
    (let [capture (rehearsal/run-take p (assoc options :record-signals? true))
          _ (vreset! phase :replay)
          replay (rehearsal/run-take p (assoc options :signal-tracks (:signal-tracks capture)))
          both [(digests capture) (digests replay)]
          different (into [] (keep-indexed (fn [index [source copy]] (when (not= source copy) [index source copy])))
                          (apply map vector both))
          {:keys [model status]} @commit]
      (if timed?
        (assert (and @injected? (= expected both)))
        (assert (and (not @injected?) (= (second expected) (first both) (second both)))))
      (prn {:mode (if timed? :timed :synchronous) :injected? @injected? :same-digests-as-published? (= expected both)
            :both-match-published-replay? (= (second expected) (first both) (second both))
            :difference different
            :capture (:status capture) :replay (:status replay)
            :rows (select-keys (:signal-replay replay) [:undelivered])
            :refused (get-in capture [:signal-tracks :recording :frames-dropped])
            :failed-tick {:transport (select-keys (:transport model) [:beat :time-ms])
                          :render-time-ms (:time-ms model)
                          :error (get-in status [:error :details :type])}})))))

(let [expected (edn/read-string (slurp (first *command-line-args*)))]
  (compare-deadline expected false)
  (compare-deadline expected true)
  (shutdown-agents))

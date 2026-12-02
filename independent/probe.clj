(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.rehearsal.review :as review]
         '[tolglow.show :as show])

(defn capture [song fault-ordinals]
  (let [render-var (ns-resolve 'tolglow.show 'render-frame)
        render @render-var
        attempts (atom [])
        name-by-ordinal {1 :startup 2 :route-setup 3 :agent-tick}
        instrumented (fn [runtime before model t options]
                       (let [time-ms (double t)
                             seen (swap! attempts conj time-ms) n (count seen)]
                         (when (fault-ordinals n)
                           (throw (ex-info "independent-owner-fault" {:phase (name-by-ordinal n) :time-ms time-ms :n n})))
                         (render runtime before model t options)))
        take (with-redefs-fn {render-var instrumented}
               #(rehearsal/run-take song {:max-frames 3}))]
    (assert (= 375.0 (last @attempts)))
    {:take take :attempt-prefix (vec (clojure.core/take 9 @attempts)) :attempt-count (count @attempts)}))

(let [without-agent #(assoc % :agent-lag-beats 8)
      healthy (rehearsal/run-take (without-agent (passage/concert 670 :a)) {:max-frames 3})
      setup (capture (without-agent (passage/concert 670 :b)) #{1 2})
      agent (capture (passage/concert 670 :b) #{3})
      club (capture (without-agent (passage/club 670)) #{1 2})
      concert-review (review/concert healthy (:take setup))
      club-review (review/club (:take club))
      tmp (java.nio.file.Files/createTempDirectory "tol978-independent-" (make-array java.nio.file.attribute.FileAttribute 0))]
  (prn :setup-before-check {:attempts (:attempt-prefix setup) :status (get-in setup [:take :status])})
  (prn :agent-before-check {:attempts (:attempt-prefix agent) :status (get-in agent [:take :status])})
  (assert (= {} (:status healthy)))
  (assert (= [0.0 0.0 125.0 250.0 375.0] (:attempt-prefix setup)))
  (assert (= {:error {:message "independent-owner-fault" :details {:phase :route-setup :time-ms 0.0 :n 2}}
              :error-count 2 :first-error-ms 0.0 :last-error-ms 0.0} (get-in setup [:take :status])))
  (assert (= [0.0 0.0 0.0] (subvec (:attempt-prefix agent) 0 3)))
  (assert (= {:error {:message "independent-owner-fault" :details {:phase :agent-tick :time-ms 0.0 :n 3}}
              :error-count 1 :first-error-ms 0.0 :last-error-ms 0.0} (get-in agent [:take :status])))
  (assert (= :completed (get-in agent [:take :agent 0 :status])))
  (prn :healthy {:status (:status healthy) :frames (count (:frames healthy))})
  (prn :setup {:attempts (:attempt-prefix setup) :status (get-in setup [:take :status])})
  (prn :agent {:attempts (:attempt-prefix agent) :status (get-in agent [:take :status])
              :agent (select-keys (get-in agent [:take :agent 0]) [:status :tools :receipts])})
  (try
    (let [[club-edn club-md concert-edn concert-md] (rehearsal/write! (str tmp) club-review concert-review)
          edn-club (edn/read-string (slurp club-edn))
          edn-concert (edn/read-string (slurp concert-edn))
          keys [:status :error :error-count :first-error-ms :last-error-ms]]
      (assert (= (get-in club [:take :status :error]) (:error edn-club)))
      (assert (= (get-in setup [:take :status :error]) (get-in edn-concert [:takes 1 :error])))
      (assert (= (get-in club [:take :status]) (:status edn-club)))
      (assert (= (get-in setup [:take :status]) (get-in edn-concert [:takes 1 :status])))
      (assert (= {} (get-in edn-concert [:takes 0 :status])))
      (assert (str/includes? (slurp club-md) "Render failed on 2 ticks at 0.0 ms"))
      (assert (str/includes? (slurp concert-md) "Take b. Render failed on 2 ticks at 0.0 ms"))
      (assert (not (str/includes? (slurp concert-md) "Take a. Render failed")))
      (let [legacy (review/club (update (:take club) :status select-keys [:error]))]
        (assert (str/includes? (:report legacy) "Render failed. Latest error: independent-owner-fault")))
      (prn :public-files {:club-edn (select-keys edn-club keys)
                         :concert-edn (mapv #(select-keys % keys) (:takes edn-concert))
                         :club-md-has-fault? (str/includes? (slurp club-md) "independent-owner-fault")
                         :concert-md-has-fault? (str/includes? (slurp concert-md) "independent-owner-fault")}))
    (finally
      (doseq [f (reverse (file-seq (.toFile tmp)))] (io/delete-file f true)))))
(shutdown-agents)

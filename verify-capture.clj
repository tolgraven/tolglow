(require '[clojure.edn :as edn]
         '[clojure.string :as str]
         '[tolglow.perf.weighted-live.report :as report])

(def stages [:producer :render-frame :spatial :engine :resolve-frame :complete])

(defn read-edn [path]
  (edn/read-string (slurp path)))

(defn measured [{:keys [first-slot last-slot]} rows]
  (filter #(<= first-slot (:slot %) last-slot) rows))

(defn within? [outer inner]
  (<= (:start-ns outer) (:start-ns inner) (:end-ns inner) (:end-ns outer)))

(defn project [capture]
  (let [rows (fn [key fields] (mapv #(select-keys % fields) (get capture key)))]
    (cond-> (assoc (select-keys capture [:source-revisions :first-slot :last-slot :period-ms :window-resources])
                   :rig (select-keys (:rig capture) [:pixels :moving-heads :washes :volumes :mixed-chart :frame-rate :workers :transport])
                   :environment (select-keys (:environment capture) [:java :clojure :os :arch :processors :max-heap-bytes])
                   :summary (select-keys (:summary capture) [:nominal-slots :completed-renders :sent :incomplete-packets :show-output-exercised?])
                   :renders (rows :renders [:slot :start-at-ms :started-at-ms :ready-at-ms :deadline-ms :wake-lag-ms])
                   :missed-wakes (rows :missed-wakes [:slot :start-at-ms :started-at-ms :deadline-ms])
                   :outputs (mapv (fn [row]
                                   (assoc (select-keys row [:slot :deadline-ms :frame-id :source :sink-at-ms :source-time-ms
                                                            :started-at-ms :finished-at-ms :sent-at-ms :sent-by-ms
                                                            :expired-before-send? :failed? :safety-output?])
                                          :transport (select-keys (:transport row) [:sequence :driver-at-ms :universes :incomplete-universes])))
                                 (:outputs capture)))
      (contains? capture :frame-stage-receipts) (assoc :frame-stage-receipts (:frame-stage-receipts capture))
      (contains? capture :gc-pauses) (assoc :gc-pauses (:gc-pauses capture)))))

(defn verify [mode data]
  (let [{:keys [first-slot last-slot frame-stage-receipts summary]} data
        ready (filter :ready-at-ms (measured data (:renders data)))
        stage-rows (group-by #(get-in % [:frame :slot]) frame-stage-receipts)
        attempts (measured data (:outputs data))
        sends (filter :sink-at-ms attempts)
        send-slots (set (map :slot sends))
        missed (vec (remove send-slots (range first-slot (inc last-slot))))
        attempted-slots (set (map :slot attempts))
        analysis (report/analyze data 240)
        expected-universes (quot (+ (* 4 (get-in data [:rig :pixels])) (* 64 12) 510) 512)]
    (assert (nil? (:receipt-error data)))
    (assert (:show-output-exercised? summary))
    (assert (= (count sends) (count send-slots) (:sent summary)))
    (assert (= (count attempts) (count attempted-slots)))
    (assert (= 240 (+ (count sends) (count missed))))
    (assert (every? #(= expected-universes (get-in % [:transport :universes])) sends))
    (assert (every? #(nil? (get-in % [:transport :incomplete-universes])) sends))
    (assert (= (count ready) (:completed-renders summary) (:completed-renders analysis) (count (:slowest analysis))))
    (assert (= (= "default" mode) (not (contains? data :frame-stage-receipts))))
    (assert (= (str/starts-with? mode "stages-and-gc") (contains? data :gc-pauses)))
    (when frame-stage-receipts
      (assert (every? #(<= first-slot % last-slot) (keys stage-rows)))
      (assert (every? #(= 1 (count %)) (vals stage-rows)))
      (doseq [{:keys [slot started-at-ms ready-at-ms]} ready]
        (let [spans (:spans (first (stage-rows slot)))
              by-stage (group-by :stage spans)
              [producer] (:producer by-stage)
              [render] (:render-frame by-stage)]
          (assert (= (set stages) (set (keys by-stage))) (pr-str slot by-stage))
          (assert (every? #(= 1 (count %)) (vals by-stage)) (pr-str slot by-stage))
          (assert (= 1 (count (set (map :thread-id spans)))))
          (assert (every? #(= :returned (:outcome %)) spans))
          (assert (every? #(<= 0 (:thread-cpu-ns %) (- (:end-ns %) (:start-ns %))) spans))
          (assert (every? #(within? producer %) spans))
          (assert (every? #(within? render %) (mapcat by-stage [:spatial :engine :resolve-frame])))
          (assert (<= (Math/floor (* started-at-ms 1e6)) (:start-ns producer)
                      (Math/floor (* ready-at-ms 1e6)) (:end-ns producer))))))
    (when (str/starts-with? mode "stages-and-gc")
      (assert (= :aligned (get-in data [:gc-pauses :status])))
      (assert (every? :gc-overlap (:slowest analysis))))
    (prn {:mode mode :nominal-slots (:nominal-slots analysis) :received-slots (count sends)
          :universes-per-send expected-universes :received-datagrams (* expected-universes (count sends))
          :ready-renders (count ready) :stage-slots (count frame-stage-receipts)
          :ready-stage-receipts (reduce + (map #(count (:spans (first (stage-rows (:slot %))))) ready))
          :missed-sink-slots missed :unattempted-slots (vec (remove attempted-slots missed))
          :nearby-publisher-rows (mapv #(select-keys % [:slot :deadline-ms :started-at-ms :finished-at-ms :sink-at-ms
                                                         :expired-before-send? :failed?])
                                      (filter (fn [row] (some #(<= -1 (- (:slot row) %) 1) missed)) attempts))
          :publisher-sources (:source-counts analysis) :gc-status (get-in data [:gc-pauses :status])
          :confirmed-overlaps (count (filter #(pos? (get-in % [:gc-overlap :lower-ms] 0)) (:slowest analysis)))})
    analysis))

(let [[mode captured-path public-path plot-path] *command-line-args*
      data (read-edn captured-path)
      public (project data)
      analysis (verify mode data)]
  (assert (= analysis (report/analyze public 240)))
  (when public-path (spit public-path (str (pr-str public) "\n")))
  (when plot-path
    (spit plot-path
          (with-out-str
            (println "rank\tslot\tstage\twall_ms\tcpu_ms\tstart_to_ready_ms\twake_ms\ttarget_source")
            (doseq [[i row] (map-indexed vector (take 3 (:slowest analysis)))
                    stage stages
                    :let [entry (first (filter #(= stage (:stage %)) (:stages row)))]]
              (println (str/join "\t" [(inc i) (:slot row) (name stage) (:wall-ms entry) (:thread-cpu-ms entry)
                                       (:wall-ms row) (:wake-lag-ms row) (name (get (first (:target-outputs row)) :source :no-publisher-row))])))))))

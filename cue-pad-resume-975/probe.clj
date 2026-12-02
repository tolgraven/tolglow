(require '[afterglow.render.ir :as ir]
         '[tolglow.demo :as demo]
         '[tolglow.effects :as fx]
         '[tolglow.visualization.cue-pads :as pads])

(defn with-expression [model expression]
  (-> model
      (assoc-in [:registry :effects :ember :outputs]
                {:color (fx/constant [1 0 0]) :dimmer expression})
      (update-in [:registry :effects :ember] dissoc :envelope)))

(defn at [model frame t]
  {:model (-> model
              (assoc :time-ms t :last-frame-time-ms t :frame-number frame)
              (update :transport assoc :beat (/ t 500.0) :bpm 120.0 :playing? true))})

(defn edge [period phase times]
  (let [expression (fx/saw {:clock :absolute :period {:ms period} :phase phase})
        oracle (ir/compile-expression expression)
        model (with-expression (assoc-in (demo/model) [:pages :main :cells] {[0 0] :ember}) expression)
        pads (pads/manager)
        query [pads/query-id :main [0 0] 1]]
    (mapv (fn [frame t]
            (let [rgb (:ember (pads/present! pads :reader (at model frame t) query))
                  window (select-keys (get-in @(:cache pads) [:ember :window]) [:at :until :from :to :wrap?])
                  status (pads/status pads)]
              (when (zero? frame) (dotimes [_ 8] (pads/govern! pads 24 25)))
              {:time-ms t :actual (oracle {:time-ms t :elapsed-ms t}) :pad (first rgb)
               :level (:level status) :window window}))
          (range) times)))

(defn pressure [shape & [scenario]]
  (let [oscillator (shape {:clock :absolute :period {:ms 125}})
        sample (with-expression (demo/model) oscillator)
        ids (mapv #(keyword (str "pressure-" %)) (range (if (= scenario :only-twelve) 12 21)))
        cue (get-in sample [:registry :cues :ember])
        model (-> sample
                  (assoc-in [:pages :main :cells]
                            (into {} (map-indexed (fn [i id]
                                                  [(if (< i 12) [(mod i 8) (quot i 8)]
                                                       [(mod (- i 12) 8) (+ 2 (quot (- i 12) 8))]) id])) ids))
                  (assoc-in [:registry :cues] (into {} (map (fn [id] [id (assoc cue :id id)])) ids)))
        pads (pads/manager {:samples-per-frame 6})
        query [pads/query-id :main [0 0] 4]
        rows (mapv (fn [frame]
                     (let [t (* 25 frame)
                           query (if (and (= scenario :reduce-to-twelve) (>= frame 100)) (assoc query 3 2) query)
                           snapshot (at model frame t)
                           colors (pads/present! pads :studio snapshot query)
                           after-studio (pads/diagnostics pads)
                           push (pads/present! pads :push snapshot query)
                           diagnostics (pads/diagnostics pads)
                           _ (assert (= colors push))
                           _ (assert (= (:totals after-studio) (:totals diagnostics)))]
                       {:frame frame :level (:level diagnostics) :colors (count colors)
                        :spent (get-in diagnostics [:frame :spent])
                        :deferred (get-in diagnostics [:frame :deferred])}))
                   (range 250))]
    {:levels (mapv (fn [group] [(:frame (first group)) (:level (first group)) (count group)]) (partition-by :level rows))
     :max-spent (apply max (map :spent rows)) :final-colors (:colors (peek rows))
     :steady-deferred (reduce + (map :deferred (subvec rows 50)))
     :late-deferred (reduce + (map :deferred (subvec rows 200)))
     :final-wraps (count (filter #(get-in % [:window :wrap?]) (vals @(:cache pads))))}))

(when-not (= ["pressure"] (vec *command-line-args*))
  (prn :negative-phase (edge 2000 -0.025 [0 25 50 2000 2025 2050 2075 2100 4000 4050 4075]))
  (prn :large-phase (edge 2000 100000000.25 [0 125 500 1000 1475 1500 1525]))
  (prn :positive-phase (edge 2000 0.25 [0 125 1475 1500 1525 1600]))
  (prn :below-interval (edge 1000 0.25 [0 125 500 1000 1500 2125])))
(prn :pressure-saw (pressure fx/saw))
(prn :pressure-sine (pressure fx/sine))
(prn :only-twelve-saws (pressure fx/saw :only-twelve))
(prn :drop-from-21-to-12-saws (pressure fx/saw :reduce-to-twelve))
(shutdown-agents)

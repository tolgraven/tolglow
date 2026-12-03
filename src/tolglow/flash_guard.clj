(ns tolglow.flash-guard
  "Optional owner mitigation for large luminance rises from agent launches."
  (:require [afterglow.render.emission :as emission]
            [afterglow.runtime.events :as events]
            [clojure.string :as str]
            [tolglow.lighting-activity :as activity]
            [tolglow.lighting-capacity :as capacity]))

(def ^:private limit-hz 3)

(def ^:private area 0.25)

(def ^:private min-rise 0.1)

(def ^:private window-ms 1000)

(def ^:private concurrent-ms 75)

(def ^:private nominal-frame-ms 25)

(defn- agent? [instance]
  (= :agent (get-in instance [:source :adapter])))

(defn active? [model history]
  (or (:limited-until history) (seq (:times history)) (seq (:recent-crossings history))
      (some agent? (vals (:instances model)))))

(defn- visual-units [{:keys [beam-angle channels fixture-type-id flash-area]}]
  (or (when (and (number? flash-area) (Double/isFinite (double flash-area)) (pos? flash-area)) flash-area)
      (if (or (:strobe channels) (some #(= :strobe (:type %)) (get-in channels [:shutter :functions]))
              (some-> beam-angle (<= 15)) (some-> fixture-type-id name (str/includes? "blinder")))
        2.0 1.0)))

(defn- plan [patch meter]
  (let [brightness (:source-capacities meter)
        total (:relative-capacity meter)
        groups (->> (:fixtures patch)
                    (filter #(pos? (get-in brightness [(:id %) :relative-capacity] 0.0)))
                    (group-by #(or (:pixel-layout-id %) (:fixture-id %) (:id %))))
        units (into {} (map (fn [[id heads]] [id (visual-units (first heads))])) groups)
        total-units (reduce + 0.0 (vals units))
        weights (into {} (for [[group heads] groups
                               {:keys [id]} heads]
                           [id (max (/ (get-in brightness [id :relative-capacity]) total)
                                    (/ (units group) total-units (count heads)))]))]
    {:patch patch :meter meter :weights weights
     :ids (into [] (comp (map :id) (filter weights)) (:fixtures patch))}))

(defn- agent-writers [model sources]
  (reduce-kv (fn [writers source targets]
               (let [id (:instance-id source)]
                 (if (agent? (get-in model [:instances id]))
                   (reduce #(update %1 %2 (fnil conj #{}) id) writers targets)
                   writers)))
             {} sources))

(defn- expired-timestamps [times now frame-ms]
  ;; The archived guard leaves one frame of margin when a transition is quantized.
  (into [] (drop-while #(<= % (- now window-ms frame-ms))) times))

(defn- expiry [history now]
  (when (some-> (:limited-until history) (> now)) (:limited-until history)))

(defn idle [history now]
  (when history
    (let [times (expired-timestamps (:times history) now nominal-frame-ms)
          until (expiry history now)]
      (when (or (seq times) until)
        (assoc history :times times :recent-crossings [] :heads {} :step-time now :limited-until until)))))

(defn- step-head [{:keys [trough peak armed?] :as previous} level]
  ;; Port the archived per-head transition test. Changes accumulate from the trough.
  (if armed?
    (if (>= (- level trough) min-rise)
      [(assoc previous :peak level :armed? false) true]
      [(assoc previous :trough (min trough level)) false])
    (let [peak (max peak level)]
      [(if (>= (- peak level) min-rise)
         {:trough level :peak peak :armed? true}
         (assoc previous :peak peak)) false])))

(defn- brightness [indices ^doubles levels id]
  (if levels (aget levels (first (indices id))) 0.0))

(defn advance
  "Limit post-response, post-budget luminance using actual committed writers.
  Previous and returned histories are immutable."
  [history model patch meter previous-frame frame blocks now]
  (let [previous-plan (:plan history)
        same-plan? (and (identical? patch (:patch previous-plan)) (identical? meter (:meter previous-plan)))
        {:keys [ids weights] :as plan} (if same-plan? previous-plan (plan patch meter))
        writers (activity/emission-writer-targets patch blocks (:writers history))
        attributed (agent-writers model (:targets writers))
        guarded (filterv attributed ids)
        indices (:writers-by-head meter)
        levels (when (seq guarded) (capacity/local-brightnesses meter (:universes frame)))
        previous-levels (delay (when (:universes previous-frame)
                                 (capacity/local-brightnesses meter (:universes previous-frame))))
        entries (mapv (fn [id]
                        (let [previous (or (when same-plan? (get-in history [:heads id]))
                                           (let [level (brightness indices @previous-levels id)]
                                             {:trough level :peak level :armed? true}))
                              [next crossed?] (step-head previous (brightness indices levels id))]
                          [id next crossed?]))
                      guarded)
        crossed (into [] (keep (fn [[id _ crossed?]] (when crossed? id))) entries)
        crossing-area (reduce + 0.0 (map weights crossed))
        step-ms (when-let [before (:step-time history)] (- now before))
        times (expired-timestamps (:times history) now (if (and step-ms (< 0 step-ms 50)) step-ms nominal-frame-ms))
        recent (into [] (drop-while #(<= (first %) (- now concurrent-ms))) (:recent-crossings history))
        flash? (and (pos? crossing-area) (>= (+ crossing-area (reduce + 0.0 (map second recent))) area))
        hold? (and flash? (>= (count times) limit-hz))
        next-heads (into {} (map (fn [[id state]] [id state])) entries)
        gains (when hold?
                (into {} (map (fn [id]
                                (let [trough (get-in next-heads [id :trough])]
                                  [id (/ (* 0.98 (+ trough min-rise)) (brightness indices levels id))])))
                      crossed))
        delivered (if hold? (emission/scale-emission patch frame gains) frame)
        next-heads (if hold?
                     (let [held-levels (capacity/local-brightnesses meter (:universes delivered))]
                       (reduce (fn [heads id]
                                 (update heads id #(assoc % :armed? true :trough (min (:trough %) (brightness indices held-levels id)))))
                               next-heads crossed))
                     next-heads)
        times (cond-> times (and flash? (not hold?)) (conj now))
        recent (cond hold? recent flash? [] (pos? crossing-area) (conj recent [now crossing-area]) :else recent)
        until (if hold? (+ now window-ms) (expiry history now))
        report (cond-> {:scope :direct-agent-launch :limit-hz limit-hz :area area
                        :rate-hz (count times) :limiting? (some? until) :guarded-heads (count guarded)}
                 hold? (assoc :held-heads (count crossed) :reason :flash-guard :reasons [:luminance]
                              :instance-ids (vec (sort-by str (into #{} (mapcat attributed) crossed)))))]
    {:frame delivered :report report
     :state {:plan plan :writers writers :heads next-heads :step-time now
             :times times :recent-crossings recent :limited-until until}}))

(defn publish [model report]
  (let [before (get-in model [:variables :lighting/flash-guard])
        limiting? (boolean (:limiting? report))]
    (cond-> (if report
              (assoc-in model [:variables :lighting/flash-guard] report)
              (cond-> model before (update :variables dissoc :lighting/flash-guard)))
      (not= (boolean (:limiting? before)) limiting?)
      (events/collect :lighting {:kind :lighting-rig :id (:show-id model)}
                      [(assoc (select-keys report [:scope :limit-hz :rate-hz :held-heads :reason :reasons :instance-ids])
                              :type :lighting/flash-guard :status (if limiting? :limiting :clear))]))))

(ns tolglow.show.look
  "Measured look layers from the owner's committed packet and meter reports."
  (:require [afterglow.render.frame :as render]
            [tolglow.lighting-activity :as activity]
            [tolglow.lighting-capacity :as capacity]))

(def version 3)

(defn- spatial-groups [heads fixtures]
  (let [locations (into {} (keep (fn [{:keys [id position]}] (when position [id position]))) fixtures)
        positions (keep #(locations (get-in % [:fixture :id])) heads)
        bands 7
        bucket (when (seq positions)
                 (let [[min-x min-y] (reduce #(mapv min %1 %2) positions)
                       [max-x max-y] (reduce #(mapv max %1 %2) positions)
                       mid-x (+ (/ (double min-x) 2.0) (/ (double max-x) 2.0))
                       bottom (/ (double min-y) 2.0)
                       ;; Halve coordinates before subtraction to keep finite
                       ;; bounds finite. Each band spans at least half a metre.
                       half-band (max 0.25 (/ (- (/ (double max-y) 2.0) bottom) bands))]
                   (fn [[x y]]
                     (let [side (if (< x mid-x) "left" "right")
                           band (min (dec bands) (long (/ (- (/ (double y) 2.0) bottom) half-band)))]
                       (str "spatial-" side "-" (inc band))))))]
    (mapv (fn [{:keys [fixture] :as head}]
            (let [group (if-let [position (locations (:id fixture))] (bucket position) "spatial-unpositioned")]
              (assoc head :groups [[group nil]])))
          heads)))

(defn prepare
  "Build the read-side meter and group membership in deterministic patch order.
  Memberships are pairs of [wire group ID, patched group ID]. With nil
  memberships, use the visible patch's lateral midpoint and height bands."
  [fixtures memberships wire-name]
  (let [patch (render/compile-patch (vec fixtures))
        meter (capacity/prepare patch)
        heads (into []
                    (keep (fn [{:keys [id] :as fixture}]
                            (let [{:keys [relative-capacity global-maximum]} (get-in meter [:source-capacities id])]
                              (when (and relative-capacity (pos? relative-capacity))
                                {:fixture fixture :wire (wire-name id) :reference-share global-maximum
                                 :base (* 4 (first (get-in meter [:writers-by-head id])))
                                 :groups (get memberships id)}))))
                    (:fixtures patch))]
    {:meter meter :heads (if memberships heads (spatial-groups heads fixtures))}))

(def ^:private lit-threshold (/ 1.0 255.0))

(defn- lit? [{:keys [level]}] (> level lit-threshold))

(defn- rounded [x] (/ (Math/round (* 1000.0 (double x))) 1000.0))

(defn- mean [values]
  (when-let [items (seq values)]
    (/ (reduce + 0.0 items) (count items))))

(defn- mean-level [key samples]
  (rounded (or (mean (map key samples)) 0.0)))

(defn- lit-share [samples]
  (rounded (/ (count (filter lit? samples)) (double (max 1 (count samples))))))

(defn- colour [rgb]
  (let [peak (reduce max 0.0 rgb)]
    (if (pos? peak) (mapv #(rounded (/ % peak)) rgb) [0.0 0.0 0.0])))

(defn- samples [{:keys [meter heads]} universes {:keys [indices ^doubles values]}]
  (let [^doubles measured (capacity/source-emissions meter universes)]
    (mapv (fn [{:keys [fixture wire base groups reference-share]}]
            (let [i (int base)
                  level (aget measured i)
                  {:keys [zoom strobe]} (:compiled-channels fixture)]
              {:wire wire :groups groups :level level :global-level (* level reference-share) :reference-share reference-share
               :rgb [(aget measured (inc i)) (aget measured (+ 2 i)) (aget measured (+ 3 i))]
               :direction (when (> level lit-threshold) (activity/delivered-direction fixture universes))
               :zoom (:value (activity/delivered-channel universes zoom))
               :strobe (:value (activity/delivered-channel universes strobe))
               :movement (when indices (if-some [slot (indices (:id fixture))] (aget values (int slot)) 0.0))}))
          heads)))

(defn- group-row [members movement]
  (let [lit (filterv lit? members)
        directions (into [] (keep :direction) lit)
        aim (when (seq directions) (mapv #(/ % (count directions)) (reduce #(mapv + %1 %2) directions)))
        spread (when aim (max 0.0 (- 1.0 (Math/sqrt (reduce + (map * aim aim))))))]
    [(count members) (lit-share members) (mean-level :level members)
     (colour (reduce #(mapv + %1 (:rgb %2)) [0.0 0.0 0.0] lit))
     (some->> aim (mapv rounded)) (some-> spread rounded)
     (some-> (mean (keep :zoom members)) rounded)
     (or (some-> (mean (keep :strobe lit)) rounded) 0.0)
     (some-> movement rounded)
     (mean-level :global-level members)]))

(defn- measured-movement [members]
  (when (some? (:movement (first members)))
    (let [capacity (reduce + (map :reference-share members))]
      (if (pos? capacity)
        (/ (reduce + (map #(* (:movement %) (:reference-share %)) members)) capacity)
        0.0))))

(defn- group-rows [samples stage-groups]
  (let [members (reduce (fn [groups sample]
                          (reduce (fn [groups [wire-id]]
                                    (update groups wire-id (fnil conj []) sample))
                                  groups (:groups sample)))
                        {} samples)]
    (into (sorted-map)
          (map (fn [[wire-id rows]]
                 (let [group-id (some (fn [[wire group-id]] (when (= wire wire-id) group-id))
                                      (:groups (first rows)))
                       stage-movement (get-in stage-groups [group-id :movement])
                       membership #{[wire-id group-id]}
                       movement (when (and stage-movement (every? #(some membership (:groups %)) rows))
                                  stage-movement)]
                   [wire-id (group-row rows (or movement (measured-movement rows)))])))
          members)))

(defn- add-meters [meters report fields]
  (reduce (fn [result [key name]]
            (if-let [value (get report key)] (assoc result name (rounded value)) result))
          meters fields))

(defn project
  "L0 and L1 from one frozen owner output. Optional full profile adds L5
  rows. Do this on the reader's thread using a delayed read-only rig plan."
  ([frame-number output plan full?]
   (project frame-number output plan full? nil))
  ([frame-number {:keys [universes lighting-activity lighting-budget]} plan full? movement]
   (let [samples (if (seq universes) (samples @plan universes movement) [])
         capacity (reduce + 0.0 (map :reference-share samples))
         brightness (if (pos? capacity) (/ (reduce + 0.0 (map :global-level samples)) capacity) 0.0)
         meters (-> {"lit" (lit-share samples) "level" (mean-level :level samples) "brightness" (rounded brightness)
                     "global_level" (mean-level :global-level samples)}
                    (add-meters (:scene lighting-activity)
                                [[:brightness "brightness"] [:coverage "coverage"] [:flashing "flashing"]
                                 [:movement "movement"] [:strobe "strobe"] [:score "activity"]])
                    (add-meters (:global lighting-budget)
                                [[:used-watts "budget_use_w"] [:limit-watts "budget_limit_w"]
                                 [:active-count "budget_active"]]))]
     (cond-> {"v" version "frame" frame-number "meters" meters
              "groups" {"legend" ["n" "lit" "level" "rgb" "aim" "spread" "zoom" "strobe" "motion" "global_level"]
                        "rows" (group-rows samples (:groups lighting-activity))}}
       full?
       (assoc "fixtures" {"legend" ["level" "rgb" "strobe"]
                          "rows" (into (sorted-map)
                                       (comp (filter lit?)
                                             (map (fn [{:keys [wire level rgb strobe]}]
                                                    [wire [(rounded level) (colour rgb) (some-> strobe rounded)]])))
                                       samples)})))))

(defn unavailable [frame-number full?]
  (assoc (project frame-number nil nil full?) "status" "unavailable" "meters" {}))

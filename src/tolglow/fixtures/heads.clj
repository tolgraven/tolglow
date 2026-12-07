(ns tolglow.fixtures.heads
  "Convert fixture-builder channel records and their heads into rig targets.
  Positions and channel offsets in a builder's heads are relative to the fixture."
  (:require [tolglow.fixtures.bounds :as bounds]
            [tolglow.fixtures.library :as library]))

(defn- channel-map [channels]
  (if (map? channels) channels
    (reduce (fn [mapped {:keys [type color] :as channel}]
              (let [attribute (if (= type :color) color type)]
                (when (contains? mapped attribute)
                  (throw (ex-info "Fixture target has duplicate channels for one attribute" {:attribute attribute})))
                (assoc mapped attribute
                       (cond-> (select-keys channel [:offset :fine-offset :inverted-from :hz])
                         (and (#{:strobe :shutter} attribute) (seq (:functions channel)))
                         (assoc :functions (mapv #(select-keys % [:start :end :type :hz])
                                                 (:functions channel)))))))
            {} channels)))

(defn- spec [value]
  (cond (integer? value) {:offset value}
        (vector? value) (zipmap [:offset :fine-offset] value)
        :else value))

(defn- extent [channels]
  (mapcat (fn [value] (vals (select-keys (spec value) [:offset :fine-offset]))) (vals channels)))

(defn- rebase [channels delta]
  (update-vals channels (fn [value]
                          (let [entry (spec value)]
                            (cond-> (update entry :offset - delta)
                              (:fine-offset entry) (update :fine-offset - delta))))))

(defn- calibration [template]
  (reduce (fn [result axis]
            (let [center (get template (keyword (str (name axis) "-center")))
                  half (get template (keyword (str (name axis) "-half-circle")))]
              (if (and center half) (assoc result axis [center half]) result)))
          (:calibration template {}) [:pan :tilt]))

(defn- instance [definition options]
  (let [{:keys [fixture diagnostics]} (library/instantiate definition options)]
    (when-not fixture (throw (ex-info "Invalid grouped fixture" {:id (:id options) :diagnostics diagnostics})))
    (merge fixture (select-keys definition [:capabilities :tags])
           (select-keys options [:capabilities :tags :truss-id]))))

(defn targets
  "Instantiate one fixture and return its targets and complete occupied span."
  [template options slot]
  (let [channels (channel-map (:channels template))
        heads (:heads template)
        definition (-> template (dissoc :heads) (assoc :channels channels :calibration (calibration template)))
        placement (merge {:position [0 0 0] :rotation-deg [0 0 0]} (select-keys options [:position :rotation-deg]))
        body (merge (select-keys template [:bounds-m]) (select-keys options [:bounds-m]))]
    (when-let [problem (first (bounds/errors body))]
      (throw (ex-info "Invalid grouped fixture bounds" (assoc problem :id (:id options)))))
    (if-not (seq heads)
      (let [fixture (instance definition options)]
        {:fixtures [fixture] :footprint (:footprint fixture)})
      (let [head-parts (map-indexed
                        (fn [i head]
                          {:id (let [parent (:id options) id (str (name parent) "-head-" (inc i))]
                                 (if (keyword? parent) (keyword (namespace parent) id) id))
                           :optics (select-keys head [:beam-angle :zoom-range-deg :lens-radius-m :pseudo-fixture :fogger])
                           :head-bounds (select-keys head [:bounds-m])
                           :pixel? (true? (:pixel? head))
                           :local (mapv #(get head % 0) [:x :y :z]) :channels (channel-map (:channels head))})
                        heads)
            parts (cond->> head-parts (seq channels) (cons {:id (:id options) :channels channels}))
            parts (mapv (fn [part]
                          (let [offsets (seq (extent (:channels part)))]
                            (when-not (and offsets (every? pos-int? offsets))
                              (throw (ex-info "Fixture head needs positive channel offsets" {:id (:id part)})))
                            (assoc part :first (apply min offsets) :last (apply max offsets)))) parts)
            diagnostics (library/unmapped-diagnostics (:channel-definitions template) (into #{} (mapcat (comp extent :channels)) parts))
            _ (when (seq diagnostics)
                (throw (ex-info "Invalid grouped fixture" {:id (:id options) :diagnostics (vec diagnostics)})))
            sorted (vec (sort-by :first parts))
            ;; OFL perChannel modes and master channels on both sides of a pixel
            ;; block interleave the parts. Contiguous footprints cannot express
            ;; that, so such targets reserve only their own slots.
            interleaved? (boolean (some (fn [[a b]] (>= (:last a) (:first b))) (partition 2 1 sorted)))
            _ (when (and (or (:fogger definition) (:fogger options))
                         (not-any? #(contains? (:channels %) :fog) sorted))
                (throw (ex-info "Grouped fogger needs a target with a fog channel" {:id (:id options)})))
            emits? (fn [{:keys [local channels]}]
                     (or (some #(contains? channels %) [:red :green :blue :white :amber :uv
                                                        :warm-white :cold-white :cool-white :cyan :lime])
                         (and local (contains? channels :dimmer))))
            emitters (count (filter emits? sorted))
            body-on-head? (and (empty? channels) (contains? body :bounds-m))
            occupied (apply max (map :last sorted))
            footprint (:footprint template occupied)
            _ (when-not (and (pos-int? footprint) (>= footprint occupied))
                (throw (ex-info "Fixture footprint excludes a head channel" {:id (:id options)})))]
        {:footprint footprint
         :fixtures
         (mapv (fn [i {:keys [id local channels optics head-bounds pixel? first] :as part}]
                 (let [start (if (and (zero? i) (not interleaved?)) 1 first)
                       delta (dec start)
                       address (+ slot delta)
                       end (if interleaved?
                             (inc (:last part))
                             (get-in sorted [(inc i) :first] (inc footprint)))
                       owns-fog? (contains? channels :fog)
                       authored (-> definition (dissoc :channel-definitions :heads)
                                    (cond-> (not owns-fog?) (dissoc :fogger))
                                    (cond-> local (dissoc :bounds-m))
                                    (assoc :channels (rebase channels delta) :footprint (- end start))
                                    (merge optics head-bounds))
                       where (cond-> (assoc options :id id :address (inc (mod address 512)) :universe (inc (quot address 512)))
                               (not owns-fog?) (dissoc :fogger))
                       where (cond-> where
                               local (dissoc :bounds-m)
                               local (assoc :position (bounds/world-position (:position placement)
                                                                             (:rotation-deg placement) local)))]
                   (cond-> (instance authored where)
                     interleaved? (dissoc :footprint)
                     (pos? emitters) (assoc :emission-share (if (emits? part) (/ 1.0 emitters) 0.0))
                     local (assoc :fixture-id (:id options))
                     pixel? (assoc :pixel? true)
                     (and body-on-head? (zero? i)) (assoc :fixture-bounds-m (:bounds-m body)
                                                        :fixture-bounds-pose placement))))
               (range) sorted)}))))

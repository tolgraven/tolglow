(ns tolglow.rig.capability-rules
  "Portable ordering preferences for capability substitutions by fixture type."
  (:require [clojure.string :as str]))

(def settings-scope :capability-substitution)

(def table
  {:schema "xrig-rules/1"
   :rows {:zoom [:preserve-degrees :preserve-footprint :fixed-beam]
          :aim [:travel-to-level :travel-to-colour :static :drop]
          :density [:blocks :sample-point :extrude :sample-row :unroll]
          :white [:white-to-rgb]}})

(def layout-type-ids
  "Stable fixture-pair IDs for density preferences on untyped pixel layouts."
  {:path :pixel-layout/path :grid :pixel-layout/grid})

(def max-overrides 128)

(def ^:private defaults {:schema (:schema table) :overrides {}})

(defn fixture-type-id? [id]
  (or (keyword? id) (and (string? id) (not (str/blank? id)))))

(defn- fixture-pair? [pair]
  (and (vector? pair) (= 2 (count pair)) (every? fixture-type-id? pair)))

(defn- order? [attribute order]
  (when-let [row (get-in table [:rows attribute])]
    (and (vector? order) (= (count row) (count order)) (= (set row) (set order)))))

(defn- expand-saved-order [attribute order]
  (let [saved (when (vector? order) (set order))
        earlier (when (and (= :density attribute) (vector? order) (= (count order) (count saved)))
                  (some #{saved} [#{:blocks} #{:blocks :sample-point}
                                  #{:blocks :sample-point :extrude :sample-row}]))]
    (if earlier
      (into order (remove earlier) (get-in table [:rows :density]))
      order)))

(defn- refuse! [path message]
  (throw (ex-info message {:code :invalid-capability-rules :path path})))

(defn settings
  "Validate saved settings or return the default for a show without them."
  [value]
  (if (nil? value)
    defaults
    (let [{:keys [schema overrides]} value]
      (when-not (and (map? value) (= #{:schema :overrides} (set (keys value))) (= (:schema table) schema))
        (refuse! [:settings settings-scope] "Expected a version 1 capability substitution table"))
      (when-not (and (map? overrides) (<= (count overrides) max-overrides))
        (refuse! [:settings settings-scope :overrides]
                 (str "Expected up to " max-overrides " fixture-type pairs")))
      (reduce-kv (fn [settings pair rows]
                   (when-not (and (fixture-pair? pair) (map? rows) (seq rows))
                     (refuse! [:settings settings-scope :overrides pair] "Expected a fixture-type pair and at least one capability row"))
                   (let [rows (cond-> rows
                                (contains? rows :density) (update :density #(expand-saved-order :density %)))]
                     (doseq [[attribute order] rows]
                       (when-not (order? attribute order)
                         (refuse! [:settings settings-scope :overrides pair attribute]
                                  "Place each candidate of a supported capability row exactly once")))
                     (assoc-in settings [:overrides pair] rows)))
                 value overrides))))

(defn edit-settings
  "Reorder one fixture-pair row, or clear its preference with :order nil.
  When supplied, :expected-order must match the saved row (nil for no override).
  The legacy density order is expanded for both saved rows and their guards."
  [current {:keys [fixture-pair attribute order expected-order] :as edit}]
  (when-not (and (= #{:fixture-pair :attribute :order} (disj (set (keys edit)) :expected-order))
                 (fixture-pair? fixture-pair))
    (refuse! [:fixture-pair] "Supply a source and target fixture type, attribute and candidate order"))
  (when-not (and (get-in table [:rows attribute]) (or (nil? order) (order? attribute order)))
    (refuse! [:order] "Place each candidate of a supported capability row exactly once or clear the row"))
  (let [expected-order (expand-saved-order attribute expected-order)
        _ (when (and (some? expected-order) (not (order? attribute expected-order)))
            (refuse! [:expected-order] "Expected a complete saved order or nil"))
        current (settings current)
        rows (get-in current [:overrides fixture-pair])]
    (when (and (contains? edit :expected-order) (not= expected-order (get rows attribute)))
      (throw (ex-info "The saved order changed. Review the current order before editing."
                      {:code :stale-capability-rule :path [:overrides fixture-pair attribute]})))
    (let [rows (if order (assoc rows attribute order) (dissoc rows attribute))]
      (settings (if (seq rows)
                  (assoc-in current [:overrides fixture-pair] rows)
                  (update current :overrides dissoc fixture-pair))))))

(defn candidate-order
  "Use type IDs from patched heads; untyped fixtures use the built-in row."
  [model attribute source target]
  (let [saved (settings (get-in model [:settings settings-scope]))
        pair (mapv :fixture-type-id [source target])]
    (get-in saved [:overrides pair attribute] (get-in table [:rows attribute]))))

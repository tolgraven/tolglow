(ns tolglow.cue-variables
  "Cue `:variables` (#1523): a cue sets show variables while it runs.

  A cue may carry `:variables {variable value}`, where a variable is a show
  variable keyword or a path vector into `:variables` (e.g.
  `[:legacy-pointing :aim :a :mirror-x]`). While an instance of that cue is
  running, each frame reads those values instead of the stored ones; once it
  releases or ends, the stored values show again, so nothing has to be
  restored. A variable someone sets after the instance launched keeps their
  value: `:variable/set`, a ramp's start and a callback edit record the launch
  order at their write for each top-level variable, and a cue only covers
  variables written before it launched. Later launches win. Effects (and
  forecasts) and `show/variables` see the values; other readers of stored
  variables (knobs, variable blocks, spatial sources, autopilot) do not. A
  path that runs through a stored non-map value is skipped. Runtime-owned
  variables are refused by the registry.
  The cue's current definition is read each frame (an edited cue's values
  apply at once). tolglow.registry validates the field.")

(def ^:private written-at-path [:extensions ::written-at])

(defn- variable-path [variable] (if (vector? variable) variable [variable]))

(defn written
  "Record that `variable` was written now: instances launched from here on
  cover it again."
  [model variable]
  (assoc-in model (conj written-at-path variable) (get-in model [:control :next-order] 0)))

(defn- settable?
  "Whether assoc-in can write `path`: every stored value along it is nil or a map."
  [variables path]
  (every? #(let [v (get-in variables %)] (or (nil? v) (map? v)))
          (map #(subvec path 0 %) (range 1 (count path)))))

(defn overlay
  "[path value] pairs running cues set this frame, in launch order."
  [model]
  (let [written-at (get-in model written-at-path {})]
    (for [instance (sort-by :order (vals (:instances model)))
          :when (and (= :running (:phase instance))
                     (not (:afterglow.control.model/waiting instance)))
          :let [variables (get-in model [:registry :cues (:cue-id instance) :variables])]
          :when (seq variables)
          [variable value] (sort-by (comp str key) variables)
          :let [path (variable-path variable)
                at (get written-at (first path))]
          :when (or (nil? at) (>= (long (:order instance 0)) (long at)))]
      [path value])))

(defn active?
  "Whether a running instance's cue carries :variables, without sorting."
  [model]
  (let [cues (get-in model [:registry :cues])]
    (some #(and (= :running (:phase %)) (seq (get-in cues [(:cue-id %) :variables]))) (vals (:instances model)))))

(defn resolve-variables
  "`variables` with every running cue's values in place, or `variables`
  itself when no running cue sets any."
  [model variables]
  (let [pairs (overlay model)]
    (if (empty? pairs)
      variables
      (reduce (fn [vars [path value]] (if (settable? vars path) (assoc-in vars path value) vars))
              (or variables {}) pairs))))

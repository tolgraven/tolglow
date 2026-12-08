(ns tolglow.cue-variables
  "Cue `:variables` (#1523): a cue sets show variables while it runs.

  A cue may carry `:variables {variable value}`, where a variable is a show
  variable keyword or a path vector into `:variables` (e.g.
  `[:legacy-pointing :aim :a :mirror-x]`). While an instance of that cue is
  running, each frame reads those values instead of the stored ones; once it
  releases or ends, the stored values show again, so nothing has to be
  restored. A variable someone sets after the instance launched keeps their
  value: `:variable/set` records when it wrote each top-level variable, and a
  cue only covers variables written before it started. Later launches win.
  The cue's current definition is read each frame (an edited cue's values
  apply at once). tolglow.registry validates the field.")

(def ^:private written-at-path [:extensions ::written-at])

(defn- variable-path [variable] (if (vector? variable) variable [variable]))

(defn written
  "Record that `:variable/set` wrote `variable` at `time-ms`."
  [model variable time-ms]
  (cond-> model (number? time-ms) (assoc-in (conj written-at-path variable) time-ms)))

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
          :when (or (nil? at) (> (double (:started-at-ms instance 0)) (double at)))]
      [path value])))

(defn resolve-variables
  "`variables` with every running cue's values in place, or `variables`
  itself when no running cue sets any."
  [model variables]
  (let [pairs (overlay model)]
    (if (empty? pairs)
      variables
      (reduce (fn [vars [path value]] (assoc-in vars path value)) (or variables {}) pairs))))

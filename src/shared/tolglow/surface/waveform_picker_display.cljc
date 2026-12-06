(ns tolglow.surface.waveform-picker-display
  "Labels shared by the native and tethered waveform picker displays.")

(defn- mode-label [mode]
  (case mode
    (:cycles "cycles") "Cycles"
    (:width "width") "Width"
    (:slope "slope") "Slope"
    nil))

(defn panel [{:keys [mode modes next-mode rows cycles shape-name current-shape pending-shape pending-period]}]
  (let [axis (mode-label mode)
        shape-axis? (or (= "Width" axis) (= "Slope" axis))]
    {:heading (str "LFO period" (when axis (str " · " axis)))
     :columns-label (if shape-axis? "Beats per cycle" "Beats")
     :rows-label (or axis "Cycles")
     :rows (or (seq rows) cycles)
     :shape-label (when (or shape-axis? current-shape pending-shape) (or shape-name axis))
     :fixed-shape? (and (seq modes) (every? #(= "Cycles" (mode-label %)) modes))
     :button-label (cond
                     (or pending-period pending-shape) "Apply"
                     (mode-label next-mode) (mode-label next-mode)
                     axis "Close"
                     :else "Apply")}))

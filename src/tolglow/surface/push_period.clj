(ns tolglow.surface.push-period
  "The shared native pad picker for an attached LFO's period and shape."
  (:require [tolglow.modulation.period-grid :as grid]
            [tolglow.surface.period-picker :as period-picker]))

(defn- grid-position [[x y]]
  [x (- (dec (count grid/cycle-rows)) y)])

(defn- choices [mode positions]
  (let [positions (set positions)]
    (into []
          (comp (filter positions)
                (map (fn [position]
                       {:position position
                        :label (str (get-in (grid/cell mode (grid-position position)) [:period :beats]))})))
          (for [y (range (dec (count grid/cycle-rows)) -1 -1)
                x (range (count grid/beat-columns))]
            [x y]))))

(defn- modes [source]
  (into [:cycles] (filter #(contains? (:shape-axes source) %)) [:width :slope]))

(defn- next-mode [mode modes]
  (when (< 1 (count modes))
    (or (second (drop-while #(not= mode %) modes)) (first modes))))

(def ^:private pad-axis-colors
  ;; Distinct palette data makes every axis change require a fresh Push 2 LED receipt.
  {:cycles [45 70 120] :width [55 115 65] :slope [125 70 55]})

(defn- duration-text [period]
  (if (map? period)
    (let [[unit value] (first period)]
      (str value " " (if (and (= :beats unit) (= 1 value)) "beat" (name unit))))
    (str period " beats")))

(defn- target-name [model {:keys [instance-id param]}]
  (let [instance (get-in model [:instances instance-id])
        cue-name (get-in model [:registry :cues (:cue-id instance) :name])
        parameter (or (get-in instance [:definition :params param :name]) (name param))]
    (if cue-name (str cue-name " · " parameter) parameter)))

(defn- live-target [model target]
  (when (#{:number :integer}
         (get-in model [:instances (:instance-id target) :definition :params (:param target) :type]))
    (period-picker/source model target)))

(defn- open-picker [model {:keys [held-targets pad-positions]}]
  (when (= 1 (count held-targets))
    (let [[encoder target] (first held-targets)]
      (when-let [source (live-target model target)]
        (when-let [cells (seq (choices :cycles pad-positions))]
          {:hold-encoder encoder
           :state {:layout :waveform-period :mode :cycles :target target :source source :cells (vec cells)}})))))

(defn- project [{:keys [target source mode pending cells] :as selection} model prior]
  (when (= source (live-target model target))
    (if (= selection (:view prior))
      prior
      (let [available (modes source)
            shape-mode (if (= :cycles mode) (second available) mode)
            {:keys [label value]} (get-in source [:shape-axes shape-mode])
            staged (some-> pending grid-position)]
        {:view selection
         :display {:layout :waveform-period
                   :title (target-name model target)
                   :mode mode :modes available
                   :next-mode (when-not pending (next-mode mode available))
                   :beats (mapv str grid/beat-columns)
                   :cycles (mapv #(grid/axis-text :cycles %) (range (count grid/cycle-rows)))
                   :rows (mapv #(grid/axis-text mode %) (range (count grid/cycle-rows)))
                   :current-period (duration-text (:period source))
                   :pending-period (when staged (duration-text (:period (grid/cell mode staged))))
                   :shape-name label
                   :current-shape (when (some? value) (grid/shape-text value))
                   :pending-shape (when (and staged (not= :cycles mode)) (grid/axis-text mode (second staged)))
                   :cells (mapv #(assoc % :selected? (= pending (:position %))) cells)}
         :colors (into {} (map (fn [{:keys [position]}]
                                 [position (if (= pending position) [255 255 255] (pad-axis-colors mode))])) cells)}))))

(defn- picker-input [{:keys [target source mode pending cells] :as selection} event model
                     {:keys [position presented held-targets]}]
  (cond
    (not= source (live-target model target))
    {:state nil}

    (not= selection presented) nil

    (= :host/overlay-toggle (:action event))
    (if pending
      (when (= target (get held-targets (:encoder target)))
        {:state nil :commands [(period-picker/command target source mode (grid-position pending))]})
      (if-let [next-axis (next-mode mode (modes source))]
        {:state (assoc selection :mode next-axis :cells (choices next-axis (map :position cells)))}
        {:state nil}))

    (some #(= position (:position %)) cells)
    {:state (assoc selection :pending position)}))

(defn overlay
  "Add a dedicated held-encoder Period route beside any existing pad overlay."
  [host button scalar-chooser?]
  (let [{host-input :input host-project :project host-open :open-encoder host-edit :edit-encoder} host]
    (cond->
      {:host-button button
       :input (fn [selection event model context]
                (cond
                  (= :waveform-period (:layout selection))
                  (picker-input selection event model
                                (cond-> context (:position event) (assoc :position (:position event))))

                  (= :host/overlay-toggle (:action event))
                  (when-not selection (open-picker model context))

                  host-input (host-input selection event model context)))
       :project (fn [selection model prior]
                  (if (= :waveform-period (:layout selection))
                    (project selection model prior)
                    (when host-project (host-project selection model prior))))}
      host-open
      (assoc :open-encoder
             (fn [model instance-id param positions]
               ;; An attached numeric LFO gets the dedicated Period gesture
               ;; instead of the automatic scalar-ratio pad takeover.
               (when-not (and scalar-chooser? (live-target model {:instance-id instance-id :param param}))
                 (host-open model instance-id param positions))))
      host-edit
      (assoc :edit-encoder (fn [selection event]
                             (when (and selection (not= :waveform-period (:layout selection)))
                               (host-edit selection event)))))))

(ns tolglow.surface.push-period
  "The shared native pad picker for the period of an attached LFO."
  (:require [tolglow.modulation.period-grid :as grid]
            [tolglow.surface.period-picker :as period-picker]))

(defn- grid-position [[x y]]
  [x (- (dec (count grid/cycle-rows)) y)])

(defn- choices [positions]
  (let [positions (set positions)]
    (into []
          (comp (filter positions)
                (map (fn [position]
                       {:position position :label (grid/period-text (grid-position position))})))
          (for [y (range (dec (count grid/cycle-rows)) -1 -1)
                x (range (count grid/beat-columns))]
            [x y]))))

(defn- duration-text [period]
  (if (map? period)
    (let [[unit value] (first period)]
      (str value " " (name unit)))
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
        (when-let [cells (seq (choices pad-positions))]
          {:hold-encoder encoder
           :state {:layout :waveform-period :target target :source source :cells (vec cells)}})))))

(defn- project [{:keys [target source pending cells] :as selection} model prior]
  (when (= source (live-target model target))
    (if (= selection (:view prior))
      prior
      {:view selection
       :display {:layout :waveform-period
                 :title (target-name model target)
                 :beats (mapv str grid/beat-columns)
                 :cycles (mapv (fn [[n d]] (grid/fraction-text n d)) grid/cycle-rows)
                 :current-period (duration-text (:period source))
                 :pending-period (when pending (str (grid/period-text (grid-position pending)) " beats"))
                 :cells (mapv #(assoc % :selected? (= pending (:position %))) cells)}
       :colors (into {} (map (fn [{:keys [position]}]
                               [position (if (= pending position) [255 255 255] [45 70 120])])) cells)})))

(defn- picker-input [{:keys [target source pending cells] :as selection} event model
                     {:keys [position presented held-targets]}]
  (cond
    (not= source (live-target model target))
    {:state nil}

    (= :host/overlay-toggle (:action event))
    (cond
      (nil? pending) {:state nil}
      (and (= selection presented) (= target (get held-targets (:encoder target))))
      {:state nil :commands [(period-picker/command target source (grid-position pending))]})

    (and (= selection presented) (some #(= position (:position %)) cells))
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

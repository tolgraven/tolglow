(ns tolglow.controllers.push-color
  "Color and gradient drafts for the receipt-gated Push 3 pad overlay."
  (:require [afterglow.control.params :as params]
            [tolglow.authoring.parameter-controls :as controls]
            [tolglow.visualization.parameter-views :as colors]))

(defn- target-basis [model instance-id param]
  (let [{:keys [cue-id effect-version definition params phase]} (get-in model [:instances instance-id])
        cue (get-in model [:registry :cues cue-id])
        schema (get-in definition [:params param])
        value (get params param)]
    (when (and (= :running phase) cue (#{:color :gradient} (:type schema))
               (params/valid-value? schema value))
      {:instance-id instance-id :param param :cue-id cue-id :cue-version (:version cue)
       :effect-version effect-version :schema schema :value value
       :title (str (or (:name cue) (name cue-id)) " · " (controls/title param schema))})))

(defn- pad-hsl [[x y]]
  (if (zero? y) [0 0 (/ x 7.0)] [(/ x 8.0) 1 (+ 0.14 (* 0.12 y))]))

(defn- bounded-color [{:keys [bounds]} hsl]
  (let [[low high] (or bounds [0 1])
        low (max 0 low) high (min 1 high)]
    (mapv #(max low (min high (+ low (* (- high low) %)))) (colors/hsl->rgb hsl))))

(defn open-encoder [model instance-id param positions]
  (when (seq positions)
    (when-let [{:keys [schema] :as basis} (target-basis model instance-id param)]
      {:layout :color-pads :basis basis :draft (:value basis) :picks [] :voices {}
       :cells (mapv (fn [position] {:position position :color (bounded-color schema (pad-hsl position))})
                    (sort positions))})))

(defn project [{:keys [basis cells draft picks layout] :as selection} model prior]
  (when (= basis (target-basis model (:instance-id basis) (:param basis)))
    (if (= selection (:cache-key prior))
      prior
      (let [orders (into {} (map-indexed (fn [i {:keys [position]}] [position (inc i)])) picks)]
        {:cache-key selection :stable-pad-choices? true
         :colors (into {} (map (fn [{:keys [position color]}]
                                 [position (mapv #(Math/round (* 255.0 %)) color)])) cells)
         :view {:layout layout :basis basis :cells cells}
         :display {:layout layout :kind (get-in basis [:schema :type]) :title (:title basis)
                   :draft draft :cells (mapv #(assoc % :order (get orders (:position %))) cells)}}))))

(defn- gradient [picks]
  (let [divisor (double (max 1 (dec (count picks))))]
    (into [] (map-indexed (fn [index {:keys [color]}]
                            {:position (/ index divisor) :color color})) picks)))

(defn- draft [{:keys [basis picks] :as selection}]
  (assoc selection :draft (if (= :gradient (get-in basis [:schema :type]))
                            (gradient picks)
                            (:color (first picks)))))

(defn- select-pad [{:keys [basis picks voices] :as selection} {:keys [position] :as cell} voice-id]
  (let [gradient? (= :gradient (get-in basis [:schema :type]))
        previous (first (keep-indexed (fn [index pick] (when (= position (:position pick)) index)) picks))
        index (if gradient? (or previous (count picks)) 0)
        pick (or (get picks previous) (assoc cell :hsl (pad-hsl position)))]
    (if (and (some? previous) (some #(= previous (:index %)) (vals voices)))
      selection
      (-> selection
          (assoc :picks (if gradient? (assoc picks index pick) [pick])
                 :voices (cond-> (if gradient? voices {})
                           voice-id (assoc voice-id {:index index :base-hue (first (:hsl pick))})))
          draft))))

(defn- move-pad [{:keys [basis] :as selection} {:keys [voice-id axis value]}]
  (let [{:keys [index base-hue]} (get-in selection [:voices voice-id])]
    (when (and (some? index) (params/finite-number? value))
      (let [path [:picks index]
            hsl (get-in selection (conj path :hsl))
            next-hsl (case axis
                       :glide (assoc hsl 0 (mod (+ base-hue (/ (max -1.0 (min 1.0 value)) 16.0)) 1.0))
                       :slide (assoc hsl 2 (max 0.0 (min 1.0 value)))
                       hsl)]
        (-> selection
            (update-in path assoc :hsl next-hsl :color (bounded-color (:schema basis) next-hsl))
            draft)))))

(defn input [{:keys [basis] :as selection} {:keys [type position voice-id] :as event} presented]
  (when (= basis (:basis presented))
    (case type
      :pad (when-let [cell (some #(when (= position (:position %)) %) (:cells presented))]
             {:state (select-pad selection cell voice-id)})
      :pad-axis (when-let [updated (move-pad selection event)] {:state updated})
      :pad-lift {:state (update selection :voices dissoc voice-id)}
      nil)))

(defn edit-encoder [{:keys [basis draft] :as selection} {:keys [type control-id]}]
  (case type
    :encoder {:state selection}
    :encoder-touch (when (not= (:value basis) draft)
                     {:commands [{:op :history/set-vector :control-id control-id :instance-id (:instance-id basis)
                                  :param (:param basis) :value draft :expected-value (:value basis)
                                  :color-pad-basis basis}]})
    nil))

(defn admissible? [model {:keys [instance-id param value expected-value color-pad-basis]}]
  (let [current (target-basis model instance-id param)]
    (and current (= current color-pad-basis) (= expected-value (:value current))
         (params/valid-value? (:schema current) value))))

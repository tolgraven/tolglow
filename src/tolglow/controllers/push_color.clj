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

(defn- pad-color [{:keys [bounds]} [x y]]
  (let [[low high] (or bounds [0 1])
        low (max 0 low) high (min 1 high)
        shade (/ x 7.0)
        rgb (if (zero? y)
              [shade shade shade]
              (colors/hsl->rgb [(/ x 8.0) 1 (+ 0.14 (* 0.12 y))]))]
    (mapv #(max low (min high (+ low (* (- high low) %)))) rgb)))

(defn open-encoder [model instance-id param positions]
  (when (seq positions)
    (when-let [{:keys [schema] :as basis} (target-basis model instance-id param)]
      {:layout :color-pads :basis basis :draft (:value basis) :picks []
       :cells (mapv (fn [position] {:position position :color (pad-color schema position)})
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

(defn input [{:keys [basis picks] :as selection} position presented]
  (when (= basis (:basis presented))
    (when-let [cell (some #(when (= position (:position %)) %) (:cells presented))]
      (let [gradient? (= :gradient (get-in basis [:schema :type]))
            picks (if gradient?
                    (if (some #{cell} picks) picks (conj picks cell))
                    [cell])]
        {:state (assoc selection :picks picks :draft (if gradient? (gradient picks) (:color cell)))}))))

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

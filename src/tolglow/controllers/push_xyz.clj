(ns tolglow.controllers.push-xyz
  "The bounded XYZ editor for the receipt-gated Push 3 pad overlay."
  (:require [afterglow.control.bindings :as bindings]
            [afterglow.control.params :as params]
            [tolglow.authoring.parameter-controls :as controls]
            [tolglow.param-nudge :as nudge]))

(defn- within-ranges? [ranges value]
  (and (vector? value) (= 3 (count value))
       (every? true? (map (fn [[low high] coordinate]
                           (and (params/finite-number? coordinate) (<= low coordinate high)))
                         ranges value))))

(defn- target-basis [model instance-id param]
  (let [{:keys [cue-id effect-version definition params phase]} (get-in model [:instances instance-id])
        cue (get-in model [:registry :cues cue-id])
        schema (get-in definition [:params param])
        value (get params param)]
    (when (and (= :running phase) cue (= :xyz (controls/compound-widget schema)))
      (let [axes (nudge/component-schemas schema)
            ranges (mapv :bounds axes)
            z-step (:step (peek axes))]
        (when (and (= 3 (count ranges)) (every? some? ranges) (within-ranges? ranges value)
                   (params/valid-value? schema value))
          {:instance-id instance-id :param param :cue-id cue-id :cue-version (:version cue)
           :effect-version effect-version :schema schema
           :z-step (when (and (params/finite-number? z-step) (pos? z-step)) z-step)
           :title (str (or (:name cue) (name cue-id)) " · " (controls/title param schema))
           :ranges ranges :value value})))))

(defn- coordinate [[low high :as bounds] index]
  (cond
    (or (zero? index) (== low high)) low
    (= 7 index) high
    :else (let [fraction (/ index 7.0)]
            (bindings/clamp (+ (* (- 1.0 fraction) low) (* fraction high)) bounds))))

(defn open-encoder [model instance-id param positions]
  (when-let [basis (target-basis model instance-id param)]
    (when (seq positions)
      {:layout :xyz-pads :basis basis :draft (:value basis) :positions (vec (sort positions))})))

(defn project [{:keys [basis positions draft selected] :as selection} model prior]
  (when (= basis (target-basis model (:instance-id basis) (:param basis)))
    (if (= selection (:cache-key prior))
      prior
      (let [[x-range y-range] (:ranges basis)
            cells (mapv (fn [[x y :as position]]
                          {:position position :value [(coordinate x-range x) (coordinate y-range y)]})
                        positions)]
        {:cache-key selection
         :view {:layout :xyz-pads :basis basis :cells cells}
         :display {:layout :xyz-pads :title (:title basis) :coordinates draft
                   :cells (mapv (fn [{:keys [position]}]
                                  {:position position :selected? (= selected position)}) cells)}}))))

(defn input [{:keys [basis draft] :as selection} position presented]
  (when (= basis (:basis presented))
    (when-let [[x y] (some #(when (= position (:position %)) (:value %)) (:cells presented))]
      {:state (assoc selection :draft [x y (peek draft)] :selected position)})))

(defn edit-encoder [{:keys [basis draft] :as selection} {:keys [type control-id delta fine? step]}]
  (case type
    :encoder (let [[low high :as bounds] (peek (:ranges basis))
                   step (or step (:z-step basis) (- (/ high 100.0) (/ low 100.0)))
                   step (if fine? (/ (double step) 10.0) (double step))
                   current (peek draft)
                   value (bindings/clamp (+ (double current) (* delta step)) bounds)]
               {:state (if (== current value) selection (assoc-in selection [:draft 2] value))})
    :encoder-touch (when (not= (:value basis) draft)
                     {:commands [{:op :history/set-vector :control-id control-id :instance-id (:instance-id basis)
                                  :param (:param basis) :value draft :expected-value (:value basis)
                                  :xyz-basis basis}]})
    nil))

(defn admissible? [model {:keys [instance-id param value expected-value xyz-basis]}]
  (let [current (target-basis model instance-id param)]
    (and current (= current xyz-basis) (= expected-value (:value current))
         (within-ranges? (:ranges current) value) (params/valid-value? (:schema current) value))))

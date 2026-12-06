(ns tolglow.controllers.push-xyz
  "The bounded XYZ editor for the receipt-gated Push 3 pad overlay."
  (:require [afterglow.control.params :as params]
            [tolglow.authoring.parameter-controls :as controls]
            [tolglow.param-nudge :as nudge]))

(defn- native-integer [value]
  (if (<= Long/MIN_VALUE value Long/MAX_VALUE) (long value) value))

(defn- integer-bound [value upper?]
  (let [whole (bigint value)]
    (native-integer (cond
                      (and upper? (> whole value)) (dec' whole)
                      (and (not upper?) (< whole value)) (inc' whole)
                      :else whole))))

(defn- axis-schema [{:keys [type bounds] :as schema}]
  (when (and (#{:number :integer} type) bounds)
    (let [[low high] bounds
          limits (if (= :integer type) [(integer-bound low false) (integer-bound high true)] bounds)]
      (when (apply <= limits) (assoc schema :bounds limits)))))

(defn- valid-coordinates? [axes value]
  (and (vector? value) (= 3 (count value))
       (every? true? (map params/valid-value? axes value))))

(defn- target-basis [model instance-id param]
  (let [{:keys [cue-id effect-version definition params phase]} (get-in model [:instances instance-id])
        cue (get-in model [:registry :cues cue-id])
        schema (get-in definition [:params param])
        value (get params param)]
    (when (and (= :running phase) cue (= :xyz (controls/compound-widget schema)))
      (let [axes (mapv axis-schema (nudge/component-schemas schema))]
        (when (and (= 3 (count axes)) (every? some? axes) (valid-coordinates? axes value)
                   (params/valid-value? schema value))
          {:instance-id instance-id :param param :cue-id cue-id :cue-version (:version cue)
           :effect-version effect-version :schema schema :axes axes
           :title (str (or (:name cue) (name cue-id)) " · " (controls/title param schema))
           :value value})))))

(defn- coordinate [{:keys [type bounds]} index]
  (let [[low high] bounds]
    (cond
      (or (zero? index) (== low high)) low
      (= 7 index) high
      ;; Seven intervals cannot land halfway between integers. Add three
      ;; before dividing to round exact arithmetic to the nearest integer.
      (= :integer type) (native-integer (+' low (quot (+' (*' index (-' high low)) 3) 7)))
      :else (let [fraction (/ index 7.0)
                  value (+ (* (- 1.0 fraction) low) (* fraction high))]
              (max low (min high value))))))

(defn open-encoder [model instance-id param positions]
  (when-let [basis (target-basis model instance-id param)]
    (when (seq positions)
      {:layout :xyz-pads :basis basis :draft (:value basis) :positions (vec (sort positions))})))

(defn project [{:keys [basis positions draft selected] :as selection} model prior]
  (when (= basis (target-basis model (:instance-id basis) (:param basis)))
    (if (= selection (:cache-key prior))
      prior
      (let [[x-axis y-axis] (:axes basis)
            cells (mapv (fn [[x y :as position]]
                          {:position position :value [(coordinate x-axis x) (coordinate y-axis y)]})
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

(defn- z-value [{:keys [type bounds step]} current delta override fine?]
  (let [[low high] bounds
        integer-axis? (= :integer type)
        valid-step? #(and (params/finite-number? %) (pos? %) (or (not integer-axis?) (integer? %)))
        increment (some #(when (valid-step? %) %) [override step])]
    (cond
      (not (params/finite-number? delta)) current
      integer-axis? (if (integer? delta)
                      (let [value (+' current (*' delta (or increment 1)))]
                        (native-integer (max low (min high value))))
                      current)
      :else (let [increment (double (or increment (- (/ high 100.0) (/ low 100.0))))
                  increment (if fine? (/ increment 10.0) increment)
                  value (+ (double current) (* delta increment))]
              (max low (min high value))))))

(defn edit-encoder [{:keys [basis draft] :as selection} {:keys [type control-id delta fine? step]}]
  (case type
    :encoder (let [current (peek draft)
                   value (z-value (peek (:axes basis)) current delta step fine?)]
               {:state (if (== current value) selection (assoc-in selection [:draft 2] value))})
    :encoder-touch (when (not= (:value basis) draft)
                     {:commands [{:op :history/set-vector :control-id control-id :instance-id (:instance-id basis)
                                  :param (:param basis) :value draft :expected-value (:value basis)
                                  :xyz-basis basis}]})
    nil))

(defn admissible? [model {:keys [instance-id param value expected-value xyz-basis]}]
  (let [current (target-basis model instance-id param)]
    (and current (= current xyz-basis) (= expected-value (:value current))
         (valid-coordinates? (:axes current) value) (params/valid-value? (:schema current) value))))

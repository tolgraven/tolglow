(ns tolglow.signals.pulse
  "Versioned pulse templates shared by the signal compiler and live parameter evaluator."
  (:require [afterglow.render.blocks :as blocks]
            [tolglow.effects :as fx]))

(def ^:private phase (fx/param :signal/phase))

(def ^:private duty (fx/param :duty))

(def hard-expression
  (:expression (blocks/plan {:base 0.0 :stages [{:block :lfo/pulse :inputs {:phase phase :duty duty}}]})))

(def hard
  {:id :pulse :version 1 :name "Pulse" :category :discontinuous :range [0.0 1.0]
   :params {:duty (fx/parameter 0.5 {:bounds [0.0 1.0] :semantic/type :duty-cycle
                                     :semantic/unit :ratio :control/axis :slide})}
   :expression hard-expression
   :discontinuities [{:channel :value :phase 0.0} {:channel :value :phase-param :duty}]})

(defn- ramps [width edge denominator scale-offset]
  (let [p {:op :fract :args [phase]}
        rise (fx/clamp (scale-offset p) 0 edge)
        fall (fx/clamp (scale-offset (fx/subtract p width)) 0 edge)]
    (fx/divide (fx/subtract rise fall) denominator)))

(defn- floor-of [x]
  {:op :floor :args [(fx/expression x)]})

(defn- ceiling-of [x]
  (fx/subtract (floor-of (fx/subtract x))))

(def edge-expression
  ;; Integrate two linear ramps, starting at phase zero and the original duty
  ;; edge. Equal rise and fall durations preserve the mean output.
  (let [width (fx/clamp duty)
        slope (fx/clamp (fx/param :slope))
        shorter {:op :min :args [width (fx/subtract 1 width)]}
        edge (fx/multiply slope shorter)
        ;; Dividing by a subnormal float can overflow its reciprocal on a GPU.
        ;; A power of two preserves the slope and brings every represented
        ;; binary32 edge into the normal range. Flushed edges use the hard limit.
        scale-offset #(fx/multiply % 16777216.0)
        scaled-edge (scale-offset edge)
        instant (fx/subtract 1 (ceiling-of (fx/clamp scaled-edge)))
        ;; At positive slope the two duty endpoints are constant, including
        ;; wrapped phases whose fract rounds to 1. The zero-slope case keeps
        ;; every rounding detail of the original expression.
        limit (fx/clamp hard-expression (floor-of width) (ceiling-of width))
        boundary (fx/mix hard-expression limit (ceiling-of slope))]
    (fx/add (fx/multiply instant boundary)
            (ramps width scaled-edge (fx/add scaled-edge instant) scale-offset))))

(def shaped
  (-> hard
      (assoc :version 2 :expression edge-expression)
      (assoc-in [:params :slope]
                (fx/parameter 0.0 {:bounds [0.0 1.0] :semantic/type :edge-slope
                                   :semantic/unit :ratio :label "Edge slope"}))
      (update :discontinuities
              #(mapv (fn [edge] (assoc edge :when {:slope 0.0})) %))))

(defn hard-at?
  "Recognize only the original expression or its exact zero-slope specialization."
  [waveform slope]
  (let [expression (:expression waveform)]
    (or (.equals ^Object hard-expression expression)
        (and (number? slope) (zero? slope)
             (.equals ^Object edge-expression expression)))))

(defn bound-template
  "Fold fixed shape controls before expanding the expression for a scalar or
  GPU evaluator. Dynamic inputs continue through the declared portable IR."
  [waveform inputs]
  (let [expr (:expression waveform)
        width (:duty inputs)
        slope (:slope inputs)]
    (if (and (= :pulse (:id waveform)) (.equals ^Object edge-expression expr)
             (= :const (:op slope)))
      (cond
        (not (pos? (:value slope))) hard-expression
        (not= :const (:op width)) expr
        :else
        (let [d (max 0.0 (min 1.0 (double (:value width))))
              amount (max 0.0 (min 1.0 (double (:value slope))))
              e (* amount (min d (- 1.0 d)))]
          (cond
            (>= e Float/MIN_NORMAL) (ramps d e e identity)
            ;; A GLSL float may flush subnormals to zero. Its runtime guard
            ;; must survive lowering if a folded divisor could disappear.
            (pos? e) expr
            (== d 1.0) (fx/constant 1)
            (zero? d) (fx/constant 0)
            :else (fx/clamp hard-expression))))
      expr)))

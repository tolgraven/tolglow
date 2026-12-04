(ns tolglow-evidence.pulse-cpu-oracle
  (:require [afterglow.render.ir :as ir]
            [clojure.data.json :as json]
            [tolglow.effects :as fx]
            [tolglow.effects.parameter-sources :as sources]
            [tolglow.signals :as signals]))

(defn clip [x high] (max 0.0 (min (double high) (double x))))

(defn bits [x] (Double/doubleToLongBits (double x)))

(defn approximately? [actual expected]
  (and (Double/isFinite (double actual)) (< (Math/abs (- (double actual) (double expected))) 2.0e-13)))

(def registry (signals/new-registry))
(def phase-input (fx/param :audit/phase))
(def live-inputs {:duty (fx/param :audit/duty) :slope (fx/param :audit/slope)})
(def schema {:type :number :bounds [0.0 1.0] :default 0.0})
(def lfo-binding {:type :lfo :waveform :pulse :period {:beats 1/3} :from 0.0 :to 1.0})

(defn compiled [version fields]
  (ir/compile-expression
   (signals/sample registry :pulse {:version version :phase phase-input :params fields})))

(defn fixture [evaluator duty slope phase]
  (evaluator {:params {:audit/phase phase :audit/duty duty :audit/slope slope}}))

(defn runtime-eval [version inputs]
  (let [wave (get-in registry [:versions [:pulse version]])
        plan (#'sources/prepare registry wave schema (assoc lfo-binding :inputs inputs) false)]
    (assert (nil? (:error plan)) plan)
    (:evaluate plan)))

(defn expected [hard duty slope p]
  (let [duty (double duty)
        x (- (double p) (Math/floor (double p)))
        edge (* (double slope) (min duty (- 1.0 duty)))]
    (cond
      (zero? slope) hard
      (zero? duty) 0.0
      (== duty 1.0) 1.0
      (zero? edge) (clip hard 1.0)
      :else (/ (- (clip x edge) (clip (- x duty) edge)) edge))))

(defn probes [duty slope]
  (let [duty (double duty)
        e (* (double slope) (min duty (- 1.0 duty)))]
    (distinct (concat [Double/MAX_VALUE (- Double/MAX_VALUE) -3.25 -2.0 -0.75 -0.25
                       (- Double/MIN_VALUE) -0.0 0.0 Double/MIN_VALUE 0.01 0.125 0.5 0.75
                       (Math/nextDown 1.0) 1.0 (Math/nextUp 1.0) 1.375]
                      (mapcat (fn [phase] [(Math/nextDown phase) phase (Math/nextUp phase)])
                              [duty e (+ duty e) (- duty 1.0) (+ duty 2.0)])))))

(defn audit! []
  (assert (= 2 (get-in registry [:waveforms :pulse :version])))
  (assert (= #{:duty} (set (keys (get-in registry [:versions [:pulse 1] :params])))))
  (assert (= #{:duty :slope} (set (keys (get-in registry [:versions [:pulse 2] :params])))))
  (let [live (compiled 2 live-inputs)
        comparisons (atom 0)
        endpoint-differences (atom [])]
    (doseq [duty [0.0 Double/MIN_VALUE 1.0e-200 1/32 0.17 1/3 0.5 0.72 (Math/nextDown 1.0) 1.0]
            slope [0.0 Double/MIN_VALUE 1.0e-180 0.1 1/3 0.5 1.0]]
      (let [previous (compiled 1 {:duty duty})
            fixed (compiled 2 {:duty duty :slope slope})
            prepared (runtime-eval 2 {:duty duty :slope slope})
            default (when (zero? slope) (compiled 2 {:duty duty}))]
        (doseq [phase (probes duty slope)]
          (let [hard (fixture previous duty 0.0 phase)
                target (expected hard duty slope phase)
                compiled-values [(fixture fixed duty slope phase) (fixture live duty slope phase)]
                actual (prepared phase)
                witness {:duty duty :slope slope :phase phase :oracle target
                         :v1 hard :v2 compiled-values :prepared actual}]
            (if (zero? slope)
              (do (assert (every? #(= (bits hard) (bits %)) (conj compiled-values (fixture default duty slope phase))) witness)
                  (when (and (or (zero? duty) (== duty 1.0)) (not (== duty hard)))
                    (swap! endpoint-differences conj (select-keys witness [:duty :phase :v1]))))
              (assert (every? #(approximately? % target) compiled-values) witness))
            (assert (approximately? actual (clip target 1.0)) witness)
            (swap! comparisons inc)))))
    (doseq [duty [0.12 1/3 0.51 0.83]
            slope [0.1 0.45 1.0]]
      (let [evaluate (compiled 2 {:duty duty :slope slope})
            resolution 4096
            integral (/ (reduce + (map #(fixture evaluate duty slope (/ (+ 0.5 %) resolution))
                                        (range resolution))) resolution)]
        (assert (< (Math/abs (- (double duty) integral)) (/ 2.0 resolution)) [duty slope integral])))
    (spit (first *command-line-args*)
          (json/write-str {:point-checks @comparisons :integral-cases 12
                           :v1-hard-endpoint-rounding-examples (vec (take 6 @endpoint-differences))}))))

(audit!)
(shutdown-agents)

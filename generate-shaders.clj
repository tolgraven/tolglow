(ns tolglow-evidence.pulse-generate-shaders
  (:require [afterglow.render.ir :as ir]
            [clojure.data.json :as json]
            [tolglow.effects :as fx]
            [tolglow.signals :as signals]))

(def registry (signals/new-registry))

(def ^:private device-precision-cases
  #{"subnormal-edge-arrives" "subnormal-edge-start" "subnormal-edge-during" "subnormal-from-duty"})

(defn shader-case [path [label duty slope phase expected]]
  (let [dynamic (= path :dynamic)
        expression (signals/sample registry :pulse
                                   {:phase (fx/param :audit/phase)
                                    :params {:duty (if dynamic (fx/param :audit/duty) duty)
                                             :slope (if dynamic (fx/param :audit/slope) slope)}})
        shader (ir/emit-glsl expression)]
    {:mode (name path) :label label :phase phase :ideal-red expected :source (:source shader)
     :device-precision-case (contains? device-precision-cases label)
     :duty duty :slope slope
     :phase-uniform (get-in shader [:uniforms :audit/phase :name])
     :duty-uniform (get-in shader [:uniforms :audit/duty :name])
     :slope-uniform (get-in shader [:uniforms :audit/slope :name])}))

(def cases [["ordinary-rise" 0.25 0.5 0.0625 128]
            ["ordinary-fall" 0.25 0.5 0.3125 128]
            ["normal-edge" 0.25 1.0e-34 0.125 255]
            ["smallest-normal-edge" 0.25 (* 4.0 Float/MIN_NORMAL) 0.125 255]
            ["subnormal-edge" 0.25 1.0e-40 0.125 255]
            ["subnormal-edge-arrives" 0.25 1.0e-40 0.25 255]
            ["subnormal-edge-leaves" 0.25 1.0e-40 0.2501 0]
            ["subnormal-edge-start" 0.25 1.0e-40 0.0 0]
            ["subnormal-edge-during" 0.25 1.0e-40 1.25e-41 128]
            ["subnormal-from-duty" 1.0e-40 0.5 2.5e-41 128]
            ["subnormal-high-endpoint" 1.0 1.0e-40 0.0 255]
            ["subnormal-low-endpoint" 0.0 1.0e-40 0.0 0]
            ["underflowed-edge" 0.25 1.0e-45 0.125 255]
            ["unrepresentable-slope" 0.25 1.0e-50 0.125 255]
            ["legacy-start" 0.25 0.0 0.0 255]
            ["legacy-width" 0.25 0.0 0.25 0]])

(spit (first *command-line-args*)
      (json/write-str (vec (for [path [:fixed :dynamic] probe cases] (shader-case path probe)))))

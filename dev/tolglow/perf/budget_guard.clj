(ns tolglow.perf.budget-guard
  "Owner cost of one scheduled budget guard check (#645), against the
  alternative it replaced. bound: what the show's :forecast-lit host does,
  emitting heads of the last frame (capacity meter) plus the heads the
  launches light (policy/lit-bound). render: re-rendering the frame with
  the launches through prediction/frame, as auto's :max-lit does. Rigs of
  64, 512 and 2,048 RGBW heads, 8 running looks, 2 launches; the patch and
  capacity plan are prepared, as the show caches them. Results on #1559."
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as render]
            [tolglow.automation.policy :as policy]
            [tolglow.automation.prediction :as prediction]
            [tolglow.lighting-capacity :as capacity]
            [tolglow.registry :as registry]
            [tolglow.spatial :as spatial]))

(defn- head [i]
  {:id (keyword (str "h" i)) :universe (inc (quot i 128)) :address (inc (* 4 (mod i 128)))
   :position [(mod i 32) 0 (quot i 32)] :channels {:red 1 :green 2 :blue 3 :white 4}})

(def ^:private wash
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.5 :bounds [0.0 1.0]}}
   :outputs {:color [1 0.4 0.2] :dimmer {:op :param :key :level}}})

(defn- model [heads]
  (let [fixtures (mapv head (range heads))
        registry (reduce (fn [r i] (registry/publish r :cues {:id (keyword (str "c" i)) :effect-id :wash}))
                         (registry/publish (registry/new-registry) :effects wash) (range 10))
        show (control/new-show {:show-id :bench :transport {:playing? true :beat 0.0 :bpm 120.0}
                                :registry registry :rig {:fixtures fixtures}})]
    (reduce (fn [m i]
              (let [ids (mapv #(keyword (str "h" %)) (range i heads 8))]
                (:model (spatial/apply-command m {:op :cue/launch :show-id :bench :epoch (:epoch m) :command-id (str "l" i)
                                                  :source :bench :time-ms 0 :cue-id (keyword (str "c" i))
                                                  :launch {:mode :persistent :targets ids :params {:level (if (even? i) 0.8 0.0)}}}))))
            show (range 8))))

(defn- timed [f]
  (dotimes [_ 200] (f))
  (let [samples (vec (sort (for [_ (range 400)] (let [t (System/nanoTime)] (f) (/ (- (System/nanoTime) t) 1e6)))))]
    (format "p50 %7.3f  p99 %7.3f ms" (samples 200) (samples 396))))

(defn- measure [heads]
  (let [m (model heads)
        fixtures (get-in m [:rig :fixtures])
        patch (render/compile-patch fixtures)
        meter (capacity/prepare patch)
        universes (:universes (prediction/frame (assoc m :fixtures fixtures) patch [] 0))
        launches [{:kind :cue :ids [:c8] :launch {:mode :persistent :targets (mapv #(keyword (str "h" %)) (range 0 heads 4)) :params {:level 1.0}}}
                  {:kind :cue :ids [:c9] :launch {:mode :persistent :params {:level 0.6}}}]
        cues (mapv (fn [{[cue-id] :ids launch :launch}] (assoc (get-in m [:registry :cues cue-id]) :id cue-id :prediction-launch launch)) launches)
        bound #(policy/lit-bound m launches (policy/emitting-heads meter universes) (set (keys (:writers-by-head meter))))
        rendered #(prediction/frame (assoc m :fixtures fixtures) patch cues 1000)]
    (println (format "%5d heads  bound (lit %4d)  %s   render  %s" heads (bound) (timed bound) (timed rendered)))))

(defn -main [& _]
  (try
    (doseq [heads [64 512 2048]] (measure heads))
    (finally (shutdown-agents))))

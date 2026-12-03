(require '[clojure.data.json :as json]
         '[clojure.test :as t]
         '[tolglow.integrations.ableton :as ableton]
         '[tolglow.integrations.live-launcher :as launcher]
         '[tolglow.integrations.live-launcher-test :as launcher-test]
         '[tolglow.integrations.live-companion-contract-test])

(let [bindings (for [y (range 8) x (range 8) :let [i (+ x (* 8 y))]]
                 {:cell [x y] :id (keyword (str "cue-" i)) :i i})
      cues (into {} (map (fn [{:keys [cell id i]}]
                          [id {:id id :effect-id :wash :version 1
                               :name (if (= cell [0 7]) "Ember" (format "Cue %02d" i))
                               :swatch (if (= cell [0 7]) "#ff2200"
                                          (nth ["#ffffff" "#10a4ee" "#ff3a85" "#ff2200"] (mod i 4)))}])) bindings)
      registry {:effects {:wash {:id :wash :params {}}} :cues cues}
      page {:id :palette-review :cells (into {} (map (juxt :cell :id)) bindings)}
      mapped (ableton/map-page {:pad-layout :push-64-pads} registry page)
      projected (launcher/pads mapped registry page)
      desired (launcher/desired projected)]
  (assert (= 64 (count (:pads desired))))
  (assert (= launcher-test/push-64-pads-grid
             (mapv (fn [line] (mapv :note line)) (partition 8 (:pads projected)))))
  (assert (empty? (concat (:elsewhere projected) (:unmapped projected) (:off-grid projected))))
  (spit (first *command-line-args*) (json/write-str desired))
  (prn {:cue-cells (count (:cells page)) :notes (mapv :note (:pads desired))
        :corners (into {} (for [pad (:pads projected) :when (#{[0 0] [0 7] [7 0] [7 7]} (:cell pad))]
                             [(:cell pad) (select-keys pad [:note :label :live-color])]))
        :scroll-row (:scroll-row desired)}))

(let [result (t/run-tests 'tolglow.integrations.live-launcher-test 'tolglow.integrations.live-companion-contract-test)]
  (shutdown-agents)
  (when (pos? (+ (:fail result) (:error result))) (System/exit 1)))

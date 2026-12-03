(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as render]
         '[clojure.data.json :as json]
         '[tolglow.rig.pixel-layout :as layout]
         '[tolglow.show :as show]
         '[tolglow.show.preview]
         '[tolglow.transit :as transit])

(def layouts
  [{:id :linear :shape :path :pixels 93 :points [[-4.0 1.4 -1.5] [3.8 1.4 -1.5]]
    :diffuser-radius-m 0.045 :color-layout :rgbw :universe 11 :address 1}
   {:id :folded :shape :grid :rows 8 :columns 10 :origin [-3.6 1.5 -3.4]
    :column-step [0.8 0.0 0.0] :row-step [0.0 0.20 0.0] :serpentine? true
    :diffuser-radius-m 0.035 :color-layout :rgbw :universe 12 :address 1}])

(def fixtures
  (into [] (comp (mapcat layout/fixtures)
                 (map #(update % :channels (fn [channels] (-> channels (dissoc :white) (assoc :shutter 4)))))) layouts))

(defn assignments [n]
  (vec (mapcat (fn [i {:keys [id]}]
                 (let [t (/ (inc i) 174.0)]
                   [{:target-id id :attribute :color :value (if (odd? n) [t 0.25 0.75] [0.75 t 0.25])}
                    {:target-id id :attribute :dimmer :value 1.0}
                    {:target-id id :attribute :shutter :value (if (and (even? n) (zero? (mod i 5))) 0.4 0.2)}]))
               (range) fixtures)))

(defn jsonify [value]
  (json/write-str value :key-fn (fn [key] (if (keyword? key) (subs (str key) 1) (str key)))))

(let [model (control/new-show {:show-id :diffuser-probe
                               :rig {:fixtures fixtures :room {:width 12 :height 5 :depth 10}}})
      runtime (show/create-runtime {:model model :workspace-options nil :recovery false :workers 1
                                    :sink {:send! (fn [_ _])}})
      patch (render/compile-patch fixtures)
      sample! (some-> (ns-resolve 'tolglow.show.preview 'diffuser-sampler) (apply [[:room/pixels]]) :sample!)]
  (try
    (let [frames (mapv (fn [n]
                         (let [rich (render/resolve-frame patch (assignments n))
                               compact (render/resolve-frame patch (assignments n) {:include-values? false :compact-values? true})
                               public (fn [output]
                                        (select-keys (show/project-snapshot runtime (assoc @(:state runtime) :output output
                                                                                      :model (assoc model :frame-number n :time-ms (* 25 n))))
                                                     [:runtime-id :show-id :epoch :revision :frame-number :time-ms :master :blackout? :rig :output]))
                               packets (fn [frame] (into {} (map (fn [[universe buffer]] [universe (vec (.encodeToString (java.util.Base64/getEncoder) buffer))])) (:universes frame)))
                               _ (assert (= (packets rich) (packets compact)))
                               sample-model (assoc model :frame-number n :time-ms (* 25 n))
                               packed (when sample! (sample! {:model sample-model :output compact}))]

                           {:rich (public rich) :compact (public compact) :reference (:values rich)
                            :wire (when packed (transit/encode packed))
                            :packed-count (when packed (quot (count (:rgba packed)) 4))
                            :packet-digests (update-vals (:universes rich) #(-> (java.security.MessageDigest/getInstance "SHA-256") (.digest %) (->> (.formatHex (java.util.HexFormat/of))))) }))
                       [1 2 3])]
      (spit (first *command-line-args*) (jsonify frames))
      (println (pr-str {:targets (count fixtures) :layouts (frequencies (map :pixel-layout-id fixtures))
                        :frames (mapv (fn [entry] {:rich (count (get-in entry [:rich :output :values]))
                                                  :compact (count (get-in entry [:compact :output :values]))
                                                  :packed (:packed-count entry)
                                                  :emitted (count (filter #(some pos? (:emitted-color %)) (vals (:reference entry))))}) frames)})))
    (finally (show/stop! runtime))))
(shutdown-agents)

(require '[afterglow.render.frame :as frame]
         '[tolglow.lighting-activity :as activity]
         '[tolglow.lighting-activity-test :as tests]
         '[tolglow.lighting-capacity :as capacity])

(let [fixture (dissoc (first tests/lamps) :groups)
      id (:id fixture)
      patch (frame/compile-patch [fixture])
      meter (capacity/prepare patch)
      head (get-in patch [:by-id id])]
  (doseq [tilt [nil 0.5]]
    (let [poses (mapv (fn [pan]
                        (let [attributes (cond-> {:color tests/full :dimmer 1 :pan pan}
                                           tilt (assoc :tilt tilt))
                              rows (mapv (fn [[attribute value]]
                                           {:target-id id :attribute attribute :value value})
                                         attributes)
                              universes (:universes (frame/resolve-frame patch rows))
                              read-byte (fn [attribute]
                                          (:byte (activity/delivered-channel universes
                                                   (get-in head [:compiled-channels attribute]))))]
                          {:pan (read-byte :pan)
                           :tilt (read-byte :tilt)
                           :brightness (get-in (capacity/measure-sources meter universes [id])
                                               [id :local-brightness])
                           :direction (activity/delivered-direction head universes)}))
                      [0.2 0.4 0.6])]
      (prn {:commanded-tilt tilt
            :samples poses
            :adjacent-direction-dots (mapv (fn [[a b]]
                                             (reduce + (map * (:direction a) (:direction b))))
                                           (partition 2 1 poses))}))))
(shutdown-agents)

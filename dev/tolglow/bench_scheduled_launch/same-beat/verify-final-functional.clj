(require '[clojure.edn :as edn])
(let [[previous-file final-file] *command-line-args*
      previous (edn/read-string (slurp previous-file))
      final (edn/read-string (slurp final-file))
      frame-evidence (fn [receipt]
                       (into (sorted-map)
                             (map (fn [[arm data]]
                                    [arm {:frames (mapv #(select-keys % [:beat :artdmx-sha256 :packet-count :dimmer-bytes
                                                                          :pixel-0-rgbw :upcoming :recent])
                                                        (:samples data))
                                          :later (get-in data [:later-frame :artdmx-sha256])}]))
                             (:arms receipt)))]
  (assert (= "3a31bffa0e8c7ff93fbcb716c115a8b5a387adba" (get-in final [:revisions :tolglow])))
  (assert (= (:summary previous) (:summary final)))
  (assert (= (frame-evidence previous) (frame-evidence final)))
  (prn {:revision (get-in final [:revisions :tolglow])
        :same-capture-data-across-all-arms true
        :same-functional-summary true
        :arms (vec (keys (:arms final)))
        :sampled-captures (reduce + (for [[_ data] (:arms final)]
                                     (+ (count (:samples data)) (if (:later-frame data) 1 0))))}))

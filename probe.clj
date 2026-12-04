(require '[tolglow.typed-layers-host-test]
         '[tolglow.perf.pixel-modifiers :as pixels]
         '[tolglow.show :as show]
         '[afterglow.render.layers])
(defn fixture [sym] (deref (ns-resolve 'tolglow.typed-layers-host-test sym)))
(def ^:dynamic *patch-context* nil)
(defn pack-probe [block]
  (let [assignments (:assignments block)
        ids (mapv :target-id assignments)]
    (assert (and (= :assignments (:kind block)) (= 192 (count ids) (count (set ids)))))
    (assert (every? #(and (= #{:value :blend :attribute :target-id} (set (keys %)))
                          (= :color (:attribute %))
                          (= 3 (count (:value %)))
                          (every? double? (:value %))) assignments))
    (assert (= 1 (count (set (map :blend assignments)))))
    (let [indices (mapv (:index-of *patch-context*) ids)]
      (assert (every? #(<= 0 % (dec (:fixtures *patch-context*))) indices))
      (-> block
          (dissoc :assignments)
          (assoc :kind :batch
                 :compiled {:target-ids ids :target-indices (int-array indices)
                            :columns [{:attribute :color :components 3 :source-stride 3 :slot 0
                                       :values (double-array (mapcat :value assignments))}]
                            :blend (:blend (first assignments)) :opacity 1.0})))))
(defn sample [spec candidate?]
  (let [rt ((fixture 'runtime) spec false true)
        parent (ns-resolve 'afterglow.render.layers 'typed-stream)
        group (ns-resolve 'afterglow.render.layers 'typed-group)
        p @parent g @group
        shims (if candidate?
                {parent (fn [bs gs pl anchors high? ctx]
                          (binding [*patch-context* ctx] (p bs gs pl anchors high? ctx)))
                 group (fn [high? bs] (g high? (mapv pack-probe bs)))}
                {})]
    (try
      (with-redefs-fn shims
        #(mapv (fn [i]
                 (let [packets ((fixture 'tick-capture) rt i (:cues spec))
                       output (:output @(:state rt))
                       route ((fixture 'composition) rt)]
                   (assert (= (cond-> {} candidate? (assoc :afterglow.render.typed-layers/typed true)
                                          (not candidate?) (assoc :afterglow.render.typed-layers/fallback :member-writes)) route))
                   [(:values output) (:target-order output) packets]))
               (range 12)))
      (finally (show/stop! rt)))))
(doseq [c [:keyhole :keyhole-translucent]]
  (let [spec ((fixture 'cases) c)
        reference (sample spec false)
        candidate (sample spec true)]
    (doseq [[[ra rb rp] [ca cb cp]] (map vector reference candidate)]
      (assert (= ra ca)) (assert (= rb cb)) (assert (pixels/packets-equal? rp cp)))
    (prn {:case c :frames (count reference) :packets (* 3 (count reference)) :values-and-order :equal :packets-equal true})))

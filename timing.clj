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
(defn sample [spec candidate? n]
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
               (range n)))
      (finally (show/stop! rt)))))

(defn timed-run [spec candidate? n]
  (let [tick show/tick!
        times (volatile! [])
        timed (fn [rt t]
                (let [start (System/nanoTime)
                      result (tick rt t nil)
                      elapsed (- (System/nanoTime) start)]
                  (vswap! times conj elapsed)
                  result))
        output (with-redefs [show/tick! timed] (sample spec candidate? n))]
    (assert (= n (count @times)))
    {:output output :ns @times}))

(defn equivalent? [reference frames]
  (and (= (count reference) (count frames))
       (every? (fn [[[av ao ap] [bv bo bp]]]
                 (and (= av bv) (= ao bo) (pixels/packets-equal? ap bp)))
               (map vector reference frames))))

(defn report [times]
  (let [ordered (vec (sort times))
        ms (fn [q] (/ (nth ordered (dec (long (Math/ceil (* q (count times)))))) 1e6))]
    {:p50-ms (ms 0.5) :p95-ms (ms 0.95) :p99-ms (ms 0.99)
     :within-25ms (count (filter #(<= % 25000000) times))
     :samples-ns times}))

(doseq [cue [:keyhole :keyhole-translucent]]
  (let [spec ((fixture 'cases) cue)
        reference (sample spec false 40)]
    (assert (equivalent? reference (sample spec true 40)))
    (doseq [candidate? [false true true false]]
      (let [{:keys [output ns]} (timed-run spec candidate? 40)]
        (assert (equivalent? reference output))
        (prn (assoc (report ns) :cue cue :mode (if candidate? :packed-input :general)
                    :frames 40 :matching-packets 120))))))

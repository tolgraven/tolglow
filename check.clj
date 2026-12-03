(require '[afterglow.render.frame :as frame]
         '[afterglow.spatial.beam :as beam]
         '[clojure.java.io :as io]
         '[clojure.test :as test]
         '[clojure.walk :as walk]
         '[tolglow.bench-show :as bench]
         '[tolglow.perf.weighted-live.scene :as scene]
         '[tolglow.perf.weighted-venue :as venue]
         '[tolglow.show :as show]
         '[tolglow.spatial :as spatial])
(import '[java.io PushbackReader]
        '[java.security MessageDigest]
        '[java.util Arrays HexFormat])

(def radial-var (requiring-resolve 'afterglow.spatial.beam/radial-beam))

(defn check! [condition data]
  (when-not condition (throw (ex-info "Exact lens-rim comparison failed" data))))

(defn candidate-function [path]
  (with-open [reader (PushbackReader. (io/reader path))]
    (binding [*ns* (the-ns 'afterglow.spatial.beam)]
      (loop []
        (let [form (read {:eof ::eof} reader)]
          (cond
            (= ::eof form) (throw (ex-info "Candidate radial-beam form missing" {}))
            (and (seq? form) (= 'defn- (first form)) (= 'radial-beam (second form)))
            (do (eval form) @radial-var)
            :else (recur)))))))

(defn repeated-distance? [{:keys [position axis spread lens-radius-m]} {:keys [center]}]
  ;; Duplicate the original prefix only for the untimed operation count.
  (let [[px py pz] position [cx cy cz] center [vx vy vz] axis
        dx (- (double cx) (double px)) dy (- (double cy) (double py)) dz (- (double cz) (double pz))
        vx (double vx) vy (double vy) vz (double vz)
        z (+ (* dx vx) (* dy vy) (* dz vz))
        rx (- dx (* z vx)) ry (- dy (* z vy)) rz (- dz (* z vz))
        r (Math/sqrt (+ (* rx rx) (* ry ry) (* rz rz)))
        k (double spread) lens (double lens-radius-m)
        inside? (and (>= z 0.0) (<= r (+ lens (* k z))))
        side-z (max 0.0 (/ (+ z (* k (- r lens))) (+ 1.0 (* k k))))
        side-r (+ lens (* side-z k))]
    (and (not inside?) (zero? side-z) (== (min r lens) side-r))))

(defn raw-numbers [value]
  (walk/postwalk (fn [v]
                   (cond
                     (double? v) [::double (Double/doubleToRawLongBits (double v))]
                     (instance? double/1 v) (mapv #(Double/doubleToRawLongBits (double %)) v)
                     :else v)) value))

(defn edge-check! [original replacement]
  (let [tested (volatile! 0), duplicates (volatile! 0), probes (volatile! 0)
        spreads [0.0 (Math/tan (Math/toRadians 6.0)) 0.5 7.0]
        lenses [0.0 -0.0 0.119 1.0 1.0e-100 1.0e100]
        depths [-1.0e140 -160.0 -4.0 -1.0 -0.0 0.0 Double/MIN_VALUE 0.5 10.0 1.0e140]
        check (fn [f mounted radial range blocked?]
                (let [intersections (volatile! [])
                      distances (volatile! [])
                      sampled (assoc radial :by-distance (fn [gap] (vswap! distances conj gap) 0.8))
                      options {:range-m range :occluded? (fn [& ray] (vswap! intersections conj ray) blocked?)}]
                  (raw-numbers [(f mounted sampled options 0.37) @intersections @distances])))]
    (doseq [lens lenses k spreads z depths
            x [0.0 (Math/nextDown (double lens)) lens (Math/nextUp (double lens)) (+ 0.2 lens) 3.0 1.0e140]
            range [0.0 1.0 1.0e145]
            blocked? [false true]]
      (let [mounted {:position [0.0 -0.0 0.0] :axis [0.0 0.0 1.0] :spread k :lens-radius-m lens}
            radial {:center [x 0.0 z] :support 1.0e145}
            reference (check original mounted radial range blocked?)
            candidate (check replacement mounted radial range blocked?)]
        (check! (= reference candidate) {:lens lens :spread k :depth z :x x :range range :blocked? blocked?})
        (vswap! tested inc)
        (when (repeated-distance? mounted radial) (vswap! duplicates inc))
        (when (= :afterglow.spatial.beam/probe (first reference)) (vswap! probes inc))))
    (check! (and (pos? @duplicates) (pos? @probes)) {:edge-cases @tested :duplicates @duplicates :probes @probes})
    {:cases @tested :duplicate-distance-cases @duplicates :probe-cases @probes}))

(defn open-host [model]
  (let [sink (bench/capture-sink), clock (volatile! 0.0), events (volatile! [])
        runtime (show/create-runtime {:model model :workers 2 :workspace-options nil :recovery false
                                     :worker-timeout-ms 10000 :sink sink :independent-output? false
                                     :spatial-sampling {:workers 1} :physical-now-ms #(deref clock)})]
    (show/attach-observer! runtime :lens-rim-replay
      (fn [] {:tracing? (constantly false)
              :events! (fn [_ e _ _] (vreset! events (filterv #(= "spatial" (namespace (:type %))) e)))
              :frame! (fn [_]) :close! (fn [])}))
    {:runtime runtime :sink sink :clock clock :events events}))

(defn host-frame! [{:keys [runtime sink clock events]} ids i]
  (let [positions (map :position (venue/volumes 4 scene/selection (/ i 20.0)))
        moves (mapv (fn [id p]
                      (show/submit! runtime {:op :param/set :param :position :instance-id id
                                             :command-id (str "move-" i "-" id) :value p}))
                    ids positions)
        edit (when (= i 8)
               (show/submit! runtime :rig
                 (update-in (get-in @(:state runtime) [:model :rig]) [:fixtures 0 :position 2] + 0.125)))
        result (bench/projected-host-step! runtime sink clock [] i)]
    (check! (every? #(= :accepted (:status @%)) (cond-> moves edit (conj edit))) {:frame i :part :accepted})
    (check! (empty? (filter :fault (vals (get-in result [:model :instances])))) {:frame i :part :fault})
    (assoc result :events @events :compact (get-in @(:state runtime) [:output :compact]))))

(defn same-compact! [a b i]
  (check! (and a b (= (dissoc a :fields) (dissoc b :fields))
               (= (set (keys (:fields a))) (set (keys (:fields b))))) {:frame i :part :compact-keys})
  (reduce-kv
   (fn [total attribute {:keys [values valid] :as field}]
     (let [other (get-in b [:fields attribute])
           ^doubles a-values values, ^doubles b-values (:values other)
           ^booleans a-valid valid]
       (check! (and (= (dissoc field :values :valid) (dissoc other :values :valid))
                    (= (alength a-values) (alength b-values))
                    (Arrays/equals a-valid ^booleans (:valid other))) {:frame i :part attribute :component :mask})
       (dotimes [index (alength a-values)]
         (check! (= (Double/doubleToRawLongBits (aget a-values index))
                    (Double/doubleToRawLongBits (aget b-values index)))
                 {:frame i :part attribute :component index}))
       (+ total (alength a-valid) (* Long/BYTES (alength a-values)))))
   0 (:fields a)))

(defn host-check! [original replacement]
  (let [{:keys [model volume-ids]} (with-redefs-fn {radial-var original} #(scene/build 2048))
        original-host (open-host model), candidate-host (open-host model)
        advance spatial/advance, resolve! frame/resolve-contributions
        packet-hash (MessageDigest/getInstance "SHA-256")
        counts (volatile! {:radial-pairs 0 :duplicate-distance-pairs 0 :duplicate-hits 0 :duplicate-probes 0})
        counted (fn [mounted radial options level]
                  (let [match? (repeated-distance? mounted radial)
                        result (original mounted radial options level)]
                    (vswap! counts (fn [c] (cond-> (update c :radial-pairs inc)
                                             match? (update :duplicate-distance-pairs inc)
                                             (and match? (map? result)) (update :duplicate-hits inc)
                                             (and match? (= :afterglow.spatial.beam/probe result))
                                             (update :duplicate-probes inc))))
                    result))
        read-frame! (fn [host solver i]
                      (let [material (volatile! []), fields (volatile! nil)
                            result (with-redefs-fn
                                     {radial-var solver
                                      #'spatial/advance (fn [& args]
                                                         (let [r (apply advance args)]
                                                           (vreset! fields (:fields r)) r))
                                      #'frame/resolve-contributions
                                      (fn [patch blocks opts]
                                        (vswap! material into
                                                (filter #(= :projected-white (get-in % [:source :effect-id])) blocks))
                                        (resolve! patch blocks opts))}
                                     #(host-frame! host volume-ids i))]
                        (check! (and (seq @fields) (seq @material))
                                {:frame i :part :probe-required :material-blocks (count @material)})
                        (assoc result :fields (raw-numbers @fields) :material (raw-numbers @material))))]
    (try
      (let [frames (mapv (fn [i]
                           (let [a (read-frame! original-host counted i), b (read-frame! candidate-host replacement i)]
                             (bench/check! a b)
                             (doseq [k [:fields :events :material]]
                               (check! (= (a k) (b k)) {:frame i :part k}))
                             (doseq [^bytes p (:packets a)] (.update packet-hash p))
                             {:frame i :packets (count (:packets a)) :events (count (:events a))
                              :material-blocks (count (:material a))
                              :compact-bytes (same-compact! (:compact a) (:compact b) i)}))
                         (range 16))]
        {:matched frames :counts @counts :packet-sha256 (.formatHex (HexFormat/of) (.digest packet-hash))})
      (finally
        (show/stop! (:runtime original-host))
        (show/stop! (:runtime candidate-host))))))

(let [[source output] *command-line-args*]
  (try
    (let [original @radial-var
          replacement (candidate-function source)
          edge (edge-check! original replacement)
          replay (host-check! original replacement)]
      (prn :edge edge)
      (prn :replay replay)
      (spit output (pr-str {:edge edge :replay replay}))
      (require 'afterglow.spatial-test 'afterglow.spatial-field-test 'afterglow.spatial.beam-test 'afterglow.render.hdr-test)
      (let [{:keys [fail error] :as tests} (test/run-tests 'afterglow.spatial-test 'afterglow.spatial-field-test
                                                       'afterglow.spatial.beam-test 'afterglow.render.hdr-test)]
        (spit output (pr-str {:edge edge :replay replay :focused tests}))
        (check! (zero? (+ fail error)) tests)))
    (finally (shutdown-agents))))

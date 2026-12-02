(ns tolglow.perf.weighted-membership
  "Capture-only comparison of the weighted show's fixture-origin membership.
  This experiment changes Var bindings only inside its own benchmark process."
  (:require [afterglow.spatial.geometry :as geometry]
            [afterglow.spatial.shape :as shape]
            [clojure.java.io :as io]
            [tolglow.bench-show :as bench]
            [tolglow.perf.weighted-live :as live]
            [tolglow.perf.weighted-live.scene :as scene]
            [tolglow.perf.weighted-venue :as venue]
            [tolglow.show :as show])
  (:import [com.sun.management ThreadMXBean]
           [java.lang.management ManagementFactory]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private ^ThreadMXBean metrics (ManagementFactory/getThreadMXBean))

(defn- sphere? [{:keys [shape position radius]}]
  (and (= :sphere shape) (double? radius) (every? double? position)))

(defn- sphere-query [baseline rig {:keys [position radius scale translation] :as volume}]
  (if (sphere? volume)
    (let [{:keys [bounds inside?]} (shape/prepare volume)
          cx (double (nth position 0)) cy (double (nth position 1)) cz (double (nth position 2))
          r (double radius)
          ;; Keep the exact inverse transform, where present. Shape preparation
          ;; still owns the world-space bounds and therefore the X-index window.
          transform (shape/coordinates volume nil)
          [sx sy sz] (:scale transform)
          [ox oy oz] (:offset transform)
          test-point (if (or scale translation)
                       (let [sx (double sx) sy (double sy) sz (double sz)
                             ox (double ox) oy (double oy) oz (double oz)]
                         (fn [point]
                           (let [dx (- (/ (- (double (nth point 0)) ox) sx) cx)
                                 dy (- (/ (- (double (nth point 1)) oy) sy) cy)
                                 dz (- (/ (- (double (nth point 2)) oz) sz) cz)]
                             (<= (- (Math/hypot (Math/hypot dx dy) dz) r) 0.0))))
                       (fn [point]
                         (let [x (nth point 0) y (nth point 1) z (nth point 2)]
                           (if (and (double? x) (double? y) (double? z))
                             (let [dx (- (double x) cx) dy (- (double y) cy) dz (- (double z) cz)]
                               (<= (- (Math/hypot (Math/hypot dx dy) dz) r) 0.0))
                             (inside? point)))))]
      (into #{} (keep (fn [[id point]] (when (test-point point) id))) (geometry/candidates rig bounds)))
    (baseline rig volume)))

(defn- measured-query [query record]
  (fn [rig volume]
    (let [thread-id (.getId (Thread/currentThread))
          bytes (.getThreadAllocatedBytes metrics thread-id)
          cpu (.getCurrentThreadCpuTime metrics)
          start (System/nanoTime)
          result (query rig volume)
          end (System/nanoTime)
          cpu-end (.getCurrentThreadCpuTime metrics)
          bytes-end (.getThreadAllocatedBytes metrics thread-id)]
      (record {:wall-ms (/ (- end start) 1e6) :cpu-ms (/ (- cpu-end cpu) 1e6)
               :allocated-bytes (- bytes-end bytes) :member-count (count result) :sphere? (sphere? volume)})
      result)))

(defn- write-live! [path report]
  (spit path (pr-str report))
  (when-not (get-in report [:summary :show-output-exercised?])
    (throw (ex-info "The weighted show did not exercise complete lit and moving output" {:path path})))
  (select-keys report [:rig :summary :window-resources :environment :source-revisions]))

(defn- live-arm [mode path pixels warmup samples]
  (let [config {:pixels pixels :warmup warmup :slots samples}
        report (case mode
                 "live-baseline" (live/capture config)
                 "live-candidate" (with-redefs [geometry/fixtures-in (partial sphere-query geometry/fixtures-in)]
                                    (live/capture config)))]
    (write-live! path (assoc report :membership-experiment mode))))

(defn- profile-live [path pixels warmup samples]
  (let [readings (atom [])
        clock (volatile! nil)
        start! show/start!
        query (measured-query geometry/fixtures-in
                              (fn [row]
                                (when-let [now @clock]
                                  (swap! readings conj (assoc row :finish-ms (now))))))
        report (with-redefs [geometry/fixtures-in query
                             show/start! (fn [options sink-factory]
                                           (vreset! clock (:physical-now-ms options))
                                           (start! options sink-factory))]
                 (live/capture {:pixels pixels :warmup warmup :slots samples}))
        {:keys [from-ms to-ms]} (:window-resources report)
        rows (filterv #(<= from-ms (:finish-ms %) to-ms) @readings)]
    (when-not (and (seq rows) (get-in report [:summary :show-output-exercised?]))
      (throw (ex-info "The diagnostic did not record valid weighted output and membership calls" {:path path})))
    (write-live! path (assoc report :membership-calls rows))
    {:summary (select-keys (:summary report) [:completed-renders :completed-render-ms :source-counts])
     :window-resources (:window-resources report)
     :calls (count rows) :sphere-calls (count (filter :sphere? rows))
     :calls-per-completed-render (/ (count rows) (double (get-in report [:summary :completed-renders])))
     :membership-cpu-ms (reduce + (map :cpu-ms rows))
     :membership-wall-ms (reduce + (map :wall-ms rows))
     :membership-allocation-bytes (reduce + (map :allocated-bytes rows))}))

(defn- fixed-show [model]
  (let [sink (bench/capture-sink)
        clock (volatile! 0.0)]
    {:sink sink :clock clock
     :runtime (show/create-runtime {:model model :workers 2 :workspace-options nil :recovery false
                                    :sink sink :independent-output? false
                                    :spatial-sampling {:workers 1} :physical-now-ms #(deref clock)})}))

(defn- fixed-step [{:keys [runtime sink clock]} ids preview-indices frame]
  (let [volumes (venue/volumes 4 scene/selection (/ frame 20.0))
        receipts (mapv (fn [id volume]
                         (show/submit! runtime {:op :param/set :param :position :instance-id id
                                                :value (:position volume)
                                                :command-id (str "volume-" id "-" frame)}))
                       ids volumes)
        capture (bench/projected-host-step! runtime sink clock preview-indices frame)]
    (when-not (and (every? #(= :accepted (:status @%)) receipts)
                   (not-any? :fault (vals (get-in capture [:model :instances]))))
      (throw (ex-info "Fixed-step motion or effect failed" {:frame frame})))
    capture))

(defn- query-result [run query rows ids indices frame]
  (vreset! rows [])
  (let [result (with-redefs [geometry/fixtures-in query] (fixed-step run ids indices frame))
        measurements @rows]
    (when-not (and (= 4 (count measurements)) (every? :sphere? measurements))
      (throw (ex-info "Expected four physical sphere membership queries per tick"
                      {:frame frame :calls (count measurements)})))
    [result {:tick-ms (get-in result [:stages-ms :tick])
             :membership-cpu-ms (reduce + (map :cpu-ms measurements))
             :membership-wall-ms (reduce + (map :wall-ms measurements))
             :membership-allocation-bytes (reduce + (map :allocated-bytes measurements))
             :members (mapv :member-count measurements)}]))

(defn- profile-fixed [path pixels warmup samples]
  (let [{:keys [model volume-ids]} (scene/build pixels)
        indices (vec (concat (range (min pixels 16)) (range pixels (+ pixels 64))))
        baseline geometry/fixtures-in
        rows (volatile! [])
        queries [(measured-query baseline #(vswap! rows conj %))
                 (measured-query (partial sphere-query baseline) #(vswap! rows conj %))]
        reference (fixed-show model)
        candidate (fixed-show model)
        digest (MessageDigest/getInstance "SHA-256")
        expected-universes (quot (+ (* 4 pixels) (* 64 12) 511) 512)]
    (try
      (let [results (into []
                          (keep (fn [frame]
                                  (let [arm #(query-result %1 %2 rows volume-ids indices frame)
                                        [[a ma] [b mb]] (if (even? frame)
                                                          [(arm reference (queries 0)) (arm candidate (queries 1))]
                                                          (let [b (arm candidate (queries 1)) a (arm reference (queries 0))] [a b]))]
                                    (bench/check! a b)
                                    (when-not (= expected-universes (count (:packets a)))
                                      (throw (ex-info "Unexpected captured universe count" {:frame frame})))
                                    (when (>= frame warmup)
                                      (doseq [^bytes packet (:packets a)] (.update digest packet))
                                      {:frame frame :baseline ma :candidate mb}))))
                          (range (+ warmup samples)))
            stats (fn [arm]
                    (into {} (for [metric [:tick-ms :membership-cpu-ms :membership-wall-ms :membership-allocation-bytes]]
                               [metric (bench/distribution (map #(get-in % [arm metric]) results))])))
            report {:source-revisions {:tolglow (bench/revision ".")
                                       :afterglow (bench/revision (or (System/getenv "AFTERGLOW_ROOT") "../afterglow"))}
                    :environment {:java (System/getProperty "java.version") :os (System/getProperty "os.name")
                                  :processors (.availableProcessors (Runtime/getRuntime))
                                  :max-heap-bytes (.maxMemory (Runtime/getRuntime))}
                    :rig {:pixels pixels :moving-heads 64 :volumes 4 :selection scene/selection
                          :spatial-workers 1 :workers 2 :output :in-memory-direct-artdmx}
                    :warmup warmup :samples samples :matched-frames (+ warmup samples)
                    :matched-packets (* (+ warmup samples) expected-universes)
                    :measured-packet-sha256 (.formatHex (HexFormat/of) (.digest digest))
                    :baseline (stats :baseline) :candidate (stats :candidate) :rows results}]
        (spit path (pr-str report))
        (dissoc report :rows))
      (finally
        (show/stop! (:runtime reference))
        (show/stop! (:runtime candidate))))))

(defn- check-query!
  "Exercise inclusivity, mixed numeric inputs and shapes outside the probe's narrow candidate path."
  []
  (let [sphere {:shape :sphere :position [1.0 -2.0 3.0] :radius 1.0}
        fixtures (mapv (fn [i position] {:id (str i) :position position}) (range)
                       [[1.0 -2.0 3.0] [1.0 -1.0 3.0] [1.0 (Math/nextUp -1.0) 3.0]
                        [1.0 (Math/nextDown -1.0) 3.0] [1 -1 3] [1M -1M 3M]
                        [0.0 -2.0 3.0] [-0.0 -2.0 3.0] [2.0 -2.0 3.0]
                        [(Math/nextUp 2.0) -2.0 3.0] [1.0E200 1.0E200 1.0E200]])
        rig (geometry/prepare-rig fixtures)
        baseline geometry/fixtures-in
        volumes [sphere (assoc sphere :radius 0.0) (assoc sphere :radius 1)
                 (assoc sphere :radius 1.0E200) (assoc sphere :position [0.0 0.0 0.0])
                 (assoc sphere :scale [2.0 0.5 1.0]) (assoc sphere :translation [1.0 0.0 0.0])
                 {:shape :ball :position [1.0 -2.0 3.0] :radius 1.0}
                 {:shape :difference :parts [sphere (assoc sphere :radius 0.25)]}]]
    (doseq [volume volumes]
      (when-not (= (baseline rig volume) (sphere-query baseline rig volume))
        (throw (ex-info "Origin membership differs at a geometry boundary" {:volume volume}))))
    (count volumes)))

(defn -main [mode path & [pixel-arg warmup-arg sample-arg]]
  (let [pixels (parse-long (or pixel-arg "20000"))
        warmup (parse-long (or warmup-arg (if (= mode "fixed") "30" "160")))
        samples (parse-long (or sample-arg (if (= mode "fixed") "40" "240")))]
    (when-not (and (#{"live" "live-baseline" "live-candidate" "fixed"} mode) path
                   (every? pos-int? [pixels warmup samples]))
      (throw (ex-info "Expected live|live-baseline|live-candidate|fixed output.edn [pixels warmup samples]" {})))
    (io/make-parents path)
    (let [edge-cases (check-query!)
          result (case mode
                   "fixed" (profile-fixed path pixels warmup samples)
                   "live" (profile-live path pixels warmup samples)
                   (live-arm mode path pixels warmup samples))]
      (prn (assoc result :geometry-cases edge-cases)))))

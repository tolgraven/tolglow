(require '[afterglow.render.frame :as frame]
         '[afterglow.render.ir :as ir]
         '[afterglow.output.artnet :as artnet]
         '[clojure.edn :as edn]
         '[tolglow.compiler :as compiler]
         '[tolglow.showcase.looks :as looks])

(defn verify! [truth message context]
  (when-not truth (throw (ex-info message context))))

(defn fixture-position [index]
  [(* index 0.013) (double (mod index 127)) -0.0])

(defn fixtures [n]
  (mapv (fn [index]
          {:id (keyword (str "pixel-" index)) :universe (inc (quot index 100)) :address (inc (* 5 (mod index 100)))
           :channels {:red 1 :green 2 :blue 3 :white 4 :dimmer 5} :position (fixture-position index)})
        (range n)))

(def strobe-color
  (some #(when (= :color (:attribute %)) (:expression %)) (:outputs (compiler/compile-plan looks/strobe))))

(def position-white
  {:op :fract :args [{:op :position :axis :x}]})

(def uv-dimmer
  {:op :clamp :args [{:op :surface-uv :axis :u} {:op :const :value 0.1} {:op :const :value 0.9}]})

(def plans
  {:constant-single (ir/compile-batch {:color strobe-color})
   :constant-multi (ir/compile-batch {:color strobe-color :white {:op :const :value 0.3}
                                     :dimmer {:op :const :value 0.7}})
   :mixed (ir/compile-batch {:color strobe-color :white position-white :dimmer uv-dimmer})})

(def envs
  (mapv (fn [i] {:beat (/ i 31.0) :params {:rate 4.0 :duty 0.35 :level (if (odd? i) 0.6 0.9)
                                         :tint [0.42 0.27 0.79] :lightness 0.6}}) (range 32)))

(defn flat-positions [fixtures]
  (double-array (mapcat :position fixtures)))

(defn flat-uvs [n]
  (double-array (mapcat (fn [i] [(/ (mod i 127) 126.0) 0.4]) (range n))))

(defn append-double! [^java.security.MessageDigest digest value]
  (let [bits (Double/doubleToRawLongBits (double value))]
    (dotimes [i 8] (.update digest (unchecked-byte (unsigned-bit-shift-right bits (* 8 i)))))))

(defn digest-fields [results]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (doseq [result results
            [_ field] (sort-by key (:outputs result))
            value (:values field)]
      (append-double! digest value))
    (.formatHex (java.util.HexFormat/of) (.digest digest))))

(defn digest-packets [packets]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (doseq [^bytes packet packets] (.update digest packet))
    (.formatHex (java.util.HexFormat/of) (.digest digest))))

(defn check-lane [plan-id fixture-set points uvs]
  (let [plan (get plans plan-id)
        results (mapv #(ir/evaluate-batch plan % points uvs) envs)
        patch (frame/compile-patch fixture-set)
        target-ids (mapv :id fixture-set)
        packets (vec (mapcat
                      (fn [result]
                        (let [output (frame/resolve-contributions patch [{:kind :batch :batch (assoc result :target-ids target-ids :blend :replace)}]
                                                                  {:include-values? false :master 0.72})]
                          (map (fn [[universe bytes]] (artnet/artdmx-packet universe 1 bytes))
                               (sort-by key (:universes output))))) results))]
    {:plan plan-id :fields (count (:outputs (first results))) :frames (count results) :targets (count fixture-set)
     :packets (count packets) :field-sha256 (digest-fields results) :packet-sha256 (digest-packets packets)}))

(defn failure [f]
  (try (f) :unexpected-success
       (catch clojure.lang.ExceptionInfo ex (ex-data ex))))

(defn verify-parity []
  (let [patch (fixtures 126)
        points (flat-positions patch)
        uvs (flat-uvs (count patch))
        repatched (-> patch (assoc-in [0 :universe] 200) (assoc-in [0 :position] [0.9 4.6 -0.5]))
        point-error (double-array [0.0 0.0 0.0 1.0 Double/NaN 2.0])
        vec-error [[0.0 0.0 0.0] [1.0 Double/NaN 2.0]]
        plan (:constant-multi plans)
        broken-uv (double-array [0.4 0.2 Double/NaN 0.6])
        mixed-faults (mapv (fn [[p uv]] (failure #(ir/evaluate-batch (:mixed plans) (first envs) p uv)))
                           [[point-error broken-uv] [(flat-positions (take 2 patch)) broken-uv]])
        bad-faults (mapv #(failure (fn [] (ir/evaluate-batch plan (first envs) %)))
                         [point-error vec-error (double-array [0.0])])
        lanes {:constant (check-lane :constant-single patch points nil)
               :multi (check-lane :constant-multi patch points nil)
               :mixed (check-lane :mixed patch points uvs)
               :vector (check-lane :constant-multi patch (mapv :position patch) nil)
               :empty (check-lane :constant-multi [] (double-array 0) nil)
               :repatch-constant (check-lane :constant-multi repatched (flat-positions repatched) nil)
               :repatch-mixed (check-lane :mixed repatched (flat-positions repatched) uvs)}]
    (verify! (= [:positions 1] (:path (first bad-faults)) (:path (second bad-faults)))
             "Position faults lost their expected target index" {:faults bad-faults})
    (verify! (= [[:positions 1] [:surface-uvs 1]] (mapv :path mixed-faults))
             "Mixed plans changed position and UV fault order" {:faults mixed-faults})
    (verify! (every? map? bad-faults) "A malformed position escaped validation" {:faults bad-faults})
    (verify! (= (get-in lanes [:multi :field-sha256]) (get-in lanes [:repatch-constant :field-sha256]))
             "Constant fields changed after repatch" {:lanes lanes})
    (verify! (not= (get-in lanes [:mixed :field-sha256]) (get-in lanes [:repatch-mixed :field-sha256]))
             "Mixed fields did not see the moved fixture" {:lanes lanes})
    (verify! (not= (get-in lanes [:multi :packet-sha256]) (get-in lanes [:repatch-constant :packet-sha256]))
             "Constant fields did not move to the new ArtDMX universe" {:lanes lanes})
    {:faults {:constant bad-faults :mixed mixed-faults} :lanes lanes}))

(def ^com.sun.management.ThreadMXBean threads (java.lang.management.ManagementFactory/getThreadMXBean))

(defn run-iterations [plan points uvs iterations]
  (loop [i 0 checksum 0.0]
    (if (= i iterations)
      checksum
      (let [result (ir/evaluate-batch plan (nth envs (mod i (count envs))) points uvs)
            ^doubles colors (get-in result [:outputs :color :values])]
        (recur (inc i) (+ checksum (aget colors 0)))))))

(defn measure [plan points uvs repeats]
  (let [allocated (.getCurrentThreadAllocatedBytes threads)
        cpu (.getCurrentThreadCpuTime threads)
        start (System/nanoTime)
        checksum (run-iterations plan points uvs repeats)
        wall (- (System/nanoTime) start)
        cpu (- (.getCurrentThreadCpuTime threads) cpu)
        bytes (- (.getCurrentThreadAllocatedBytes threads) allocated)]
    {:wall-us (/ wall (* repeats 1e3)) :cpu-us (/ cpu (* repeats 1e3))
     :bytes-per-field (/ (double bytes) repeats) :checksum checksum}))

(defn measure-lane [plan-id pixels repeats]
  (let [points (flat-positions (fixtures pixels))
        uvs (when (= :mixed plan-id) (flat-uvs pixels))
        plan (get plans plan-id)]
    (run-iterations plan points uvs (* 10 repeats))
    {:plan plan-id :targets pixels :iterations-per-sample repeats
     :samples (mapv (fn [_] (measure plan points uvs repeats)) (range 11))}))

(defn middle [k samples]
  (nth (sort (map k samples)) (quot (count samples) 2)))

(defn run-lane [arm outfile]
  (let [result {:arm arm :java (System/getProperty "java.version") :vm (System/getProperty "java.vm.name")
                :processors (.availableProcessors (Runtime/getRuntime)) :max-heap-bytes (.maxMemory (Runtime/getRuntime))
                :parity (verify-parity)
                :timings (mapv (fn [[plan targets iters]] (measure-lane plan targets iters))
                               [[:constant-single 126 350] [:constant-multi 126 300] [:constant-multi 2048 100]
                                [:constant-multi 20000 20] [:mixed 126 250] [:mixed 2048 60]])}]
    (spit outfile (str (pr-str result) "\n"))
    (prn (assoc result :timings (mapv (fn [{:keys [samples] :as lane}]
                                       (assoc (dissoc lane :samples) :medians (into {} (map (fn [k] [k (middle k samples)]))
                                                                                   [:wall-us :cpu-us :bytes-per-field])))
                                     (:timings result))))))

(defn compare-lanes [paths]
  (let [rows (mapv (comp edn/read-string slurp) paths)
        workloads (mapv (fn [x] (mapv #(select-keys % [:plan :targets :iterations-per-sample]) (:timings x))) rows)
        shapes (mapv (fn [x] (mapv #(mapv :checksum (:samples %)) (:timings x))) rows)]
    (verify! (apply = (map :parity rows)) "Candidate field, fault or packet witnesses differ" {:arms (mapv :arm rows)})
    (verify! (apply = workloads) "Benchmark workloads differed" {:workloads workloads})
    (verify! (apply = shapes) "Timed outputs differed" {:arms (mapv :arm rows)})
    (prn {:arms (mapv :arm rows) :matched-parity (:parity (first rows))
          :timings (mapv (fn [index]
                           (assoc (get-in workloads [0 index])
                                  :median-cpu-us (mapv #(middle :cpu-us (get-in % [:timings index :samples])) rows)
                                  :median-wall-us (mapv #(middle :wall-us (get-in % [:timings index :samples])) rows)
                                  :median-allocation-bytes (mapv #(middle :bytes-per-field (get-in % [:timings index :samples])) rows)))
                         (range (count (first workloads))))})))

(try
  (if (= "compare" (first *command-line-args*))
    (compare-lanes (rest *command-line-args*))
    (apply run-lane *command-line-args*))
  (finally (shutdown-agents)))

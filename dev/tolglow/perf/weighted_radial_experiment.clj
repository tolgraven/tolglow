(ns tolglow.perf.weighted-radial-experiment
  "Compare the baseline radial kernel with the opt-in, separately patched one."
  (:require [afterglow.spatial.beam]
            [clojure.string :as str]
            [tolglow.bench-show :as bench]
            [tolglow.perf.weighted-live.scene :as scene]
            [tolglow.perf.weighted-membership]
            [tolglow.show :as show])
  (:import [java.security MessageDigest]
           [java.util HexFormat Random]))

(defn- check-radial! [baseline candidate]
  (let [rng (Random. 12937)
        lens-beam (fn [spread radius]
                    {:position [0.0 0.0 0.0] :axis [0.0 0.0 1.0] :spread spread :lens-radius-m radius})
        check! (fn [beam center support range-m occluded?]
                 (let [radial {:center center :support support :by-distance (constantly 0.5)}
                       options {:range-m range-m :occluded? occluded?}
                       reference (baseline beam radial options 0.8)
                       measured (candidate beam radial options 0.8)]
                   (when-not (= reference measured)
                     (throw (ex-info "Radial field contribution differs"
                                     {:beam beam :center center :support support
                                      :range range-m :expected reference :actual measured})))))]
    (doseq [i (range 50000)]
      (let [at #(- (* 30.0 (.nextDouble rng)) 15.0)
            center [(at) (at) (at)]
            support (* 8.0 (.nextDouble rng))
            beam (lens-beam (* 4.0 (.nextDouble rng)) (.nextDouble rng))]
        (check! beam center support (if (even? i) 6.0 100.0)
                (when (zero? (mod i 3)) (fn [_ _ _] (zero? (mod i 2)))))))
    (let [edge-cases (for [power [-1074 -1022 -1021 -511 -510 -2 -1 0 1 2 510 511 512 1020]
                           spread [0.0 0.25 3.0]
                           side [0.0 0.25 1.0 2.0]
                           depth [-1.0 0.0 1.0]
                           shift [#(Math/nextDown (double %)) identity #(Math/nextUp (double %))]]
                       [power spread side depth shift])]
      (doseq [[power spread side depth shift] edge-cases]
        (let [support (Math/scalb 1.0 (int power))
              edge (shift support)]
          (check! (lens-beam spread (* 0.25 support)) [(* side edge) 0.0 (* depth edge)]
                  support ##Inf nil)))
      (+ 50000 (count edge-cases)))))

(defn- check-show! [baseline candidate radial-var pixels frames]
  (let [{:keys [model volume-ids]} (scene/build pixels)
        fixed-show (requiring-resolve 'tolglow.perf.weighted-membership/fixed-show)
        fixed-step (requiring-resolve 'tolglow.perf.weighted-membership/fixed-step)
        reference (fixed-show model)
        experiment (fixed-show model)
        indices (vec (concat (range (min pixels 16)) (range pixels (+ pixels 64))))
        digest (MessageDigest/getInstance "SHA-256")
        packet-count (volatile! 0)]
    (try
      (dotimes [frame frames]
        (letfn [(run! [show candidate]
                  (with-redefs-fn {radial-var candidate}
                    #(fixed-step show volume-ids indices frame)))]
          (let [[expected actual] (if (even? frame)
                                    [(run! reference baseline) (run! experiment candidate)]
                                    (let [actual (run! experiment candidate)] [(run! reference baseline) actual]))]
            (bench/check! expected actual)
            (vswap! packet-count + (count (:packets expected)))
            (doseq [^bytes packet (:packets expected)] (.update digest packet)))))
      {:match-frames frames :match-packets @packet-count
       :artdmx-sha256 (.formatHex (HexFormat/of) (.digest digest))}
      (finally (show/stop! (:runtime experiment)) (show/stop! (:runtime reference))))))

(defn -main [patched-beam & [pixels frames]]
  (let [source (slurp patched-beam)
        start (str/index-of source "(defn- component-outside?")
        end (str/index-of source "(defrecord Emission")
        beam (the-ns 'afterglow.spatial.beam)
        radial-var (ns-resolve beam 'radial-beam)
        reference @radial-var
        create-runtime show/create-runtime]
    (when-not (and start end (< start end))
      (throw (ex-info "Expected beam.clj with the radial-miss experiment applied" {:path patched-beam})))
    (let [candidate (try (binding [*ns* beam] (load-string (subs source start end)))
                         @radial-var
                         (finally (alter-var-root radial-var (constantly reference))))]
      (try
        (with-redefs [show/create-runtime #(create-runtime (assoc % :worker-timeout-ms 10000))]
          (prn (assoc (check-show! reference candidate radial-var
                                  (parse-long (or pixels "20000")) (parse-long (or frames "16")))
                      :radial-cases (check-radial! reference candidate) :effect-worker-timeout-ms 10000)))
        (finally (shutdown-agents))))))

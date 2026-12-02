(require '[clojure.java.io :as io]
         '[tolglow.bench-show :as bench]
         '[tolglow.perf.pixel-modifiers :as pixels]
         '[tolglow.show :as show])
(import '[java.security MessageDigest]
        '[java.util HexFormat])

(def directory (io/file "/tmp/tol929-media"))
(def width 64)
(def height 32)
(def frame-count 24)
(def stride 4)
(def tick-ms 25)
(def total-ticks (inc (* (dec frame-count) stride)))
(def variants [[:wash :wash true] [:keyhole :multiply true] [:general :multiply false]])
(def typed-marker :afterglow.render.typed-layers/typed)

(defn check! [condition message context]
  (when-not condition
    (throw (ex-info message context))))

(defn packet-digest [packets]
  (let [digest (MessageDigest/getInstance "SHA-256")]
    (doseq [[_ packet] (sort-by key packets)]
      (.update digest ^bytes packet))
    (.formatHex (HexFormat/of) (.digest digest))))

(defn rgb-payload [fixtures packets]
  (let [payload (byte-array (* 3 (count fixtures)))]
    (doseq [[i {:keys [universe address]}] (map-indexed vector fixtures)
            channel (range 3)]
      (aset-byte payload (+ (* i 3) channel)
                 (unchecked-byte (pixels/dmx-byte packets universe (+ address channel)))))
    payload))

(defn capture-tick! [runtime frame-number universes expected-typed?]
  (let [sink (:sink runtime)]
    (vreset! (:latest sink) nil)
    (show/tick! runtime (* tick-ms frame-number))
    (let [{:keys [model output status]} @(:state runtime)]
      (check! (and (= frame-number (:frame-number model))
                   (not (:error status))
                   (not (:output-error status))
                   (not-any? :fault (vals (:instances model))))
              "A capture tick failed" {:frame frame-number :status status})
      (check! (= expected-typed? (boolean (typed-marker (meta output))))
              "Unexpected composition path" {:frame frame-number :expected-typed expected-typed?})
      (pixels/captured-packets! sink frame-number universes))))

(try
  (let [tolglow (bench/revision ".")
        afterglow (bench/revision (System/getenv "AFTERGLOW_ROOT"))
        rgb (pixels/pixels (* width height))
        white-universe (inc (:universe (peek rgb)))
        fixtures (conj rgb {:id "white" :universe white-universe :address 1
                            :position [0.0 1.0 0.0] :channels {:white 1}})
        universes (into #{} (map :universe) fixtures)
        rgb-slots (update-vals (frequencies (map :universe rgb)) #(* 3 %))
        effects (#'pixels/definitions (mapv :id fixtures))
        runtimes (volatile! {})
        frames (volatile! [])]
    (check! (= ["fc31d2801f37a1a316a5db8f6d91b86059514a34" "b80b3452fd36fa34712bffc4abcf3521f6c6c5ee"]
               [tolglow afterglow])
            "Capture sources differ from the expected commits" {:tolglow tolglow :afterglow afterglow})
    (try
      (doseq [[id lane typed?] variants]
        (let [spec (pixels/cases lane)
              runtime (show/create-runtime {:model (#'pixels/make-show fixtures effects spec)
                                            :workers 2 :batch? true :sink (pixels/capture-sink)
                                            :typed-layers? typed?})]
          (vswap! runtimes assoc id runtime)
          (run! (:compile runtime) (map #(dissoc (effects %) :priority) (:cues spec)))))
      (with-open [output (io/output-stream (io/file directory "packet-rgb.bin"))]
        (doseq [i (range total-ticks)]
          (let [frame-number (inc i)
                [wash keyhole general]
                (mapv (fn [[id]] (capture-tick! (@runtimes id) frame-number universes (= id :keyhole)))
                      variants)]
            (check! (every? #(= 102 (pixels/dmx-byte % white-universe 1)) [wash keyhole general])
                    "The white fixture lost its wash" {:frame frame-number})
            (check! (pixels/rgb-changed? rgb-slots wash keyhole)
                    "The keyhole did not change RGB" {:frame frame-number})
            (check! (pixels/packets-equal? keyhole general)
                    "Typed and general ArtDMX differed" {:frame frame-number})
            (when (zero? (mod i stride))
              (.write output ^bytes (rgb-payload rgb wash))
              (.write output ^bytes (rgb-payload rgb keyhole))
              (vswap! frames conj {:frame frame-number :show-time-ms (* tick-ms frame-number)
                                   :wash-artdmx-sha256 (packet-digest wash)
                                   :keyhole-artdmx-sha256 (packet-digest keyhole)
                                   :general-artdmx-sha256 (packet-digest general)})))))
      (check! (= frame-count (count @frames)) "Incorrect capture count" {:actual (count @frames)})
      (spit (io/file directory "packet-capture.edn")
            (pr-str {:tolglow tolglow :afterglow afterglow :java (System/getProperty "java.version")
                     :source "tolglow.perf.pixel-modifiers" :width width :height height :universes universes
                     :white-universe white-universe :white-dmx 102 :verified-ticks-per-lane total-ticks
                     :frames @frames}))
      (finally (run! show/stop! (vals @runtimes)))))
  (finally (shutdown-agents)))

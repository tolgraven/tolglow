(require '[afterglow.control.model :as control]
         '[afterglow.runtime.replay :as replay]
         '[clojure.string :as str]
         '[clojure.test :as test :refer [deftest is testing]]
         '[tolglow.effects :as fx]
         '[tolglow.rig.capability-rules :as rules]
         '[tolglow.rig.capability-substitution :as fallback]
         '[tolglow.rig.pixel-layout :as layout]
         '[tolglow.show :as show])

(def strip {:id :strip :shape :path :color-layout :rgb :points [[20 0 5] [23 0 5]]
            :pixels 4 :universe 20 :address 31})
(def matrix {:id :matrix :shape :grid :color-layout :grb :origin [1 0 0] :columns 4 :rows 3
             :column-step [1 0 0] :row-step [0 0 1] :serpentine? false
             :universe 21 :address 511})
(def adjacent {:id :unrelated :position [9 0 9] :universe 22 :address 100
               :channels {:red 1 :green 2 :blue 3}})
(def straight-rows [[0 1 2 3] [4 5 6 7] [8 9 10 11] [12 13 14 15]])
(def snake-rows [[0 1 2 3] [7 6 5 4] [8 9 10 11] [15 14 13 12]])
(def rgb [0.78 0.25 0.09])
(def asymmetric [[0.78 0.25 0.09] [0.16 0.82 0.36] [0.37 0.28 0.92] [0.58 0.15 0.63]])
(def dark [0 0 0])
(def launch-ms 3003)
(def axis-id :project-dominant-axis)
(def capture-file (System/getenv "TOLGLOW_AXIS_CAPTURE_FILE"))

(defn fitted-model [spec]
  (assoc (control/new-show {:show-id :independent-axis-check})
         :rig (layout/materialize {:fixtures [adjacent] :pixel-layouts [spec]})))

(defn pixel-ids [model layout-id]
  (into [] (comp (filter #(= layout-id (:pixel-layout-id %))) (map :id)) (get-in model [:rig :fixtures])))

(defn cue-effect [id targets & outputs]
  {:effect (apply fx/effect id {:targets targets} outputs)
   :cue {:id id :version 1 :effect-id id :effect-version 1 :selector {:fixture-ids targets}}})

(defn delayed-step
  ([step count] (delayed-step step count 0.6))
  ([step count high]
   (let [period (inc count)]
     (fx/pulse {:period {:beats period} :duty (/ 1.0 period)
                :phase (- (/ (inc step) (double period))) :high high}))))

(defn chase [groups colors]
  (let [n (count groups)]
    (apply cue-effect :axis-chase (into [] cat groups)
           (mapcat (fn [step targets]
                     [(fx/color (colors step) {:targets targets})
                      (fx/intensity (delayed-step step n) {:targets targets})])
                   (range) groups))))

(defn logical-rows [model wired-snake? row-count]
  (let [ids (pixel-ids model :matrix)]
    (mapv (fn [indices] (mapv ids indices)) (take row-count (if wired-snake? snake-rows straight-rows)))))

(defn axes [rows axis]
  (case axis
    :row rows
    :column (apply mapv vector rows)))

(defn request [source pattern]
  (merge pattern {:attribute :density :source-rig (:rig source) :source-layout :matrix :target-layout :strip}))

(def ambient (cue-effect :ambient [:unrelated]
                         (fx/color [0 0 1] {:targets [:unrelated]})
                         (fx/intensity 0.4 {:targets [:unrelated]})))
(defn process! [runtime tick type payload]
  (let [reply (show/submit! runtime type payload)]
    (show/tick! runtime tick)
    (let [ack (deref reply 1000 {:status :capture-timeout})]
      (when-not (= :accepted (:status ack))
        (throw (ex-info "Show rejected capture or settings command" {:payload payload :ack ack}))))))

(defn publish-and-launch! [runtime tick {:keys [effect cue]}]
  (process! runtime (- tick 2) :definition {:kind :effects :definition effect})
  (process! runtime (dec tick) :command {:op :cue/put :cue cue})
  (process! runtime tick :command {:op :cue/launch :cue-id (:id cue)}))

(defn capture [model bpm pattern beats]
  (let [sink (atom nil)
        rt (show/create-runtime {:model model :sink {:send! (fn [universes _]
                                                              (reset! sink (update-vals universes vec)))}
                                 :worker-timeout-ms 10000 :recovery false})]
    (try
      (process! rt 0 :command {:op :transport/set :transport {:bpm bpm :playing? true}})
      (publish-and-launch! rt 50 ambient)
      (publish-and-launch! rt launch-ms pattern)
      (mapv (fn [beat]
              (show/tick! rt (+ launch-ms (* beat (/ 60000.0 bpm))))
              (when-not (seq @sink) (throw (ex-info "No packets" {:beat beat})))
              @sink)
            beats)
      (finally (show/stop! rt)))))

(defn colors-in [model ids packets]
  (let [heads (into {} (map (juxt :id identity)) (get-in model [:rig :fixtures]))]
    (mapv (fn [packet]
            (mapv (fn [id]
                    (let [{:keys [universe address channels]} (heads id)]
                      (mapv (fn [channel]
                              (let [offset (- (+ address (channels channel)) 2)
                                    byte (get-in packet [(+ universe (quot offset 512)) (mod offset 512)])]
                                (bit-and 255 byte)))
                            [:red :green :blue])))
                  ids))
          packets)))

(defn probes [n]
  (into [] (concat (mapcat (fn [beat] [(+ beat 0.02) (+ beat 0.98)]) (range (+ n 2))) [(+ n 2.02)])))

(defn candidate [result candidate-id]
  (some #(when (= candidate-id (:id %)) %) (:candidates result)))

(defn verify-authored-axis! [source group-ids measurements]
  (let [n (count group-ids)
        grouped-rgb (mapv #(colors-in source % measurements) group-ids)
        centers (mapv first group-ids)
        representative-rgb (colors-in source centers measurements)]
    (is (every? #{dark} (first representative-rgb)) "Nothing emits when the cue launches")
    (is (= (vec (range n))
           (mapv (fn [frame] (first (keep-indexed (fn [index rgb] (when (not= dark rgb) index)) frame)))
                 (take n (take-nth 2 (drop 2 representative-rgb))))))
    (is (every? (fn [frames] (every? #(apply = %) frames)) grouped-rgb)
        "The authored source emits the same RGB from every cell along a discarded line")
    representative-rgb))

(defn record-capture! [source bpm axis beats source-rgb target-rgb reference-payloads actual-payloads]
  (when capture-file
    (let [wired-snake? (get-in source [:rig :pixel-layouts 0 :serpentine?])
          rgb-cells (fn [cells] (str/join "|" (map #(str/join "/" %) cells)))
          rows (map (fn [beat authored translated direct actual]
                      (str/join "," [(name axis) wired-snake? bpm beat (rgb-cells authored) (rgb-cells translated)
                                     (replay/digest direct) (replay/digest actual)]))
                    beats source-rgb target-rgb reference-payloads actual-payloads)]
      (spit capture-file (str (str/join "\n" rows) "\n") :append true))))

(defn compare-axis! [source target bpm rows axis colors projection]
  (let [groups (axes rows axis)
        pattern (chase groups colors)
        target-ids (pixel-ids target :strip)
        direct (chase (mapv vector target-ids) colors)
        beats (probes (count groups))
        authored (capture source bpm pattern beats)
        expected (verify-authored-axis! source groups authored)
        direct-packets (capture target bpm direct beats)]
    (is (= expected (colors-in target target-ids direct-packets)))
    (when projection
      (let [actual (capture target bpm projection beats)
            target-rgb (colors-in target target-ids actual)]
        (is (= direct-packets actual) "Full DMX payloads match independently authored strip outputs")
        (is (= expected target-rgb))
        (record-capture! source bpm axis beats expected target-rgb direct-packets actual)
        (is (= (vec (repeat (count beats) [[0 0 102]])) (colors-in target [:unrelated] actual)))))))

(deftest direct-authoring-oracle
  (let [source (fitted-model (assoc matrix :serpentine? true))
        rows (logical-rows source true 3)]
    (compare-axis! source (fitted-model strip) 60 rows :column (constantly rgb) nil)
    (compare-axis! source (fitted-model (assoc strip :pixels 3)) 120 rows :row asymmetric nil)))

(deftest directed-axis-chases-preserve-output-and-beat
  (doseq [[axis pixels colors] [[:column 4 (constantly rgb)] [:row 3 asymmetric]]
          wired-snake? [false true]]
    (testing (str axis " / serpentine wiring " wired-snake?)
      (let [source (fitted-model (assoc matrix :serpentine? wired-snake?))
            target (fitted-model (assoc strip :pixels pixels))
            rows (logical-rows source wired-snake? 3)
            authored (chase (axes rows axis) colors)
            result (fallback/candidates target (request source authored))
            projection (candidate result axis-id)
            target-ids (pixel-ids target :strip)]
        (is projection (pr-str (dissoc result :candidates)))
        (is (= (if (= axis :column) :sample-row axis-id) (:default result)))
        (is (= (set target-ids) (set (get-in projection [:cue :selector :fixture-ids]))))
        (is (= (set target-ids) (set (keys (:predicted-look projection)))))
        (when projection
          (is (= #{axis} (set (map :axis (:report projection)))))
          (is (= (mapv first (axes rows axis)) (mapv :source-id (:report projection))))
          (doseq [bpm [60 120]] (compare-axis! source target bpm rows axis colors projection)))))))

(defn two-axis-look [rows]
  (let [cells (into [] cat rows)
        pulses (for [[r row] (map-indexed vector rows) [c id] (map-indexed vector row)]
                 (fx/intensity (delayed-step (mod (+ r c) 4) 4) {:targets [id]}))]
    (apply cue-effect :diagonal cells (fx/color rgb {:targets cells}) pulses)))

(defn dark-with-different-colors [rows]
  (let [ids (into [] cat rows)]
    (apply cue-effect :dark ids (fx/intensity 0 {:targets ids})
           (map-indexed (fn [i column] (fx/color (asymmetric i) {:targets column})) (axes rows :column)))))

(defn flat-with-different-brightness-syntax [rows]
  (let [ids (into [] cat rows)
        levels [0.6 (fx/add 0.5 0.1) (fx/multiply 0.3 2) (fx/add 0.6 (fx/multiply 0 (fx/sine {:period {:beats 3}})))]]
    (apply cue-effect :flat ids (fx/color rgb {:targets ids})
           (map-indexed (fn [i column] (fx/intensity (levels i) {:targets column})) (axes rows :column)))))

(deftest two-axis-and-flat-looks-retain-only-row-sampling
  (let [source (fitted-model (assoc matrix :serpentine? true))
        target (fitted-model strip)
        rows (logical-rows source true 3)
        ids (into [] cat rows)
        horizontal-neighbor [(get-in rows [0 0]) (get-in rows [0 1])]
        vertical-neighbor [(get-in rows [0 0]) (get-in rows [1 0])]
        distorted (two-axis-look rows)
        darkened (dark-with-different-colors rows)
        flat (flat-with-different-brightness-syntax rows)
        beats [0.04 0.99 1.04 2.04 3.04 4.04 5.04 6.04]
        displaced (capture source 120 distorted beats)
        dark-packets (capture source 120 darkened beats)
        flat-packets (capture source 120 flat beats)]
    (is (every? #{dark} (first (colors-in source ids displaced))))
    (doseq [neighbors [horizontal-neighbor vertical-neighbor]]
      (let [onsets (colors-in source neighbors displaced)]
        (is (apply = (first onsets)))
        (is (not (apply = (nth onsets 2))) "The same neighbors actually differ one beat later")))
    (is (every? #{dark} (mapcat identity (colors-in source ids dark-packets))))
    (is (= 1 (count (set (mapcat identity (colors-in source ids flat-packets)))))
        "Different expressions produce the same emitted bytes everywhere" )
    (is (not= dark (ffirst (colors-in source ids flat-packets))))
    (doseq [pattern [distorted darkened flat]]
      (let [result (fallback/candidates target (request source pattern))]
        (is (= :sample-row (:default result)))
        (is (nil? (candidate result axis-id)) (pr-str (dissoc result :candidates)))))
    (let [vertical (chase rows asymmetric)
          result (fallback/candidates target (request source vertical))]
      (is (= :sample-row (:default result)))
      (is (nil? (candidate result axis-id)) "There are three retained rows and four strip pixels"))))

(deftest square-preference-and-audition-purity
  (let [source (fitted-model (assoc matrix :rows 4 :serpentine? true))
        target (fitted-model strip)
        rows (logical-rows source true 4)
        payload (assoc (request source (chase rows asymmetric)) :sample-row 1)
        defaults (fallback/candidates target payload)
        pair (mapv rules/layout-type-ids [:grid :path])
        preferred (into [axis-id] (remove #{axis-id}) (get-in rules/table [:rows :density]))
        live (cue-effect :ambient [:unrelated]
                         (fx/color [0 0 1] {:targets [:unrelated]})
                         (fx/intensity (fx/sine {:period {:beats 1}}) {:targets [:unrelated]}))
        play (fn [audition?]
               (let [sink (atom nil)
                     rt (show/create-runtime {:model target :sink {:send! (fn [universes _]
                                                                           (reset! sink (update-vals universes vec)))}
                                              :worker-timeout-ms 10000 :recovery false})]
                 (try
                   (process! rt 0 :command {:op :transport/set :transport {:bpm 60 :playing? true}})
                   (process! rt 1 :settings {:scope rules/settings-scope
                                           :values {:fixture-pair pair :attribute :density :order preferred}})
                   (publish-and-launch! rt 50 live)
                   (show/tick! rt 175)
                   (let [before @sink]
                     (when audition?
                       (let [snapshot (:model (show/export-show rt))
                             result (fallback/candidates snapshot payload)
                             without-row (fallback/candidates snapshot (dissoc payload :sample-row))]
                         (is (= [axis-id :sample-row] (mapv :id (:candidates result))))
                         (is (= axis-id (:default result)))
                         (is (= axis-id (:default without-row)))
                         (is (= result (fallback/candidates snapshot payload)))
                         (is (= (replay/digest snapshot) (replay/digest (:model (show/export-show rt)))))
                         (is (= before @sink))))
                     (show/tick! rt 300)
                     [before @sink])
                   (finally (show/stop! rt)))))
        baseline (when (some #{axis-id} (get-in rules/table [:rows :density])) (play false))]
    (is (= [:sample-row axis-id] (mapv :id (:candidates defaults))))
    (when baseline
      (is (not= (first baseline) (second baseline)))
      (is (= baseline (play true))))))

(deftest older-studio-edits-keep-the-saved-projection-position
  (let [source (fitted-model (assoc matrix :rows 4 :serpentine? true))
        target (fitted-model strip)
        authored (assoc (request source (chase (logical-rows source true 4) asymmetric)) :sample-row 1)
        pair (mapv rules/layout-type-ids [:grid :path])
        old [:blocks :sample-point :extrude :sample-row :unroll]
        preferred [:blocks :sample-point axis-id :extrude :sample-row :unroll]
        old-reordered [:sample-row :unroll :sample-point :blocks :extrude]
        row-first [:sample-row axis-id :unroll :sample-point :blocks :extrude]
        row-last [:unroll :sample-point :blocks :extrude :sample-row]
        runtime (show/create-runtime {:model target :recovery false})
        settings-message (fn [order] {:scope rules/settings-scope
                                       :values {:fixture-pair pair :attribute :density :order order}})
        current #(:model (show/export-show runtime))
        row #(get-in (current) [:settings rules/settings-scope :overrides pair :density])]
    (try
      (process! runtime 1 :settings (assoc-in (settings-message old) [:values :expected-order] nil))
      (is (= (conj old axis-id) (row)))
      (process! runtime 2 :settings (assoc-in (settings-message preferred) [:values :expected-order] old))
      (is (= preferred (row)))
      (let [reply (show/submit! runtime :settings (assoc-in (settings-message old-reordered) [:values :expected-order] old))]
        (show/tick! runtime 3)
        (let [ack (deref reply 1000 {:status :capture-timeout})]
          (is (= :rejected (:status ack)))
          (is (= :stale-capability-rule (or (get-in ack [:details :code]) (:code ack))) (pr-str ack))))
      (is (= preferred (row)))
      (process! runtime 4 :settings (settings-message old-reordered))
      (is (= (into [axis-id] old-reordered) (row)))
      (is (= axis-id (:default (fallback/candidates (current) authored))))
      (process! runtime 5 :settings (settings-message row-first))
      (process! runtime 6 :settings (settings-message row-last))
      (is (= (conj row-last axis-id) (row)))
      (is (= :sample-row (:default (fallback/candidates (current) authored))))
      (finally (show/stop! runtime)))))

(deftest capture-reports-when-a-nominal-pulse-is-below-8-bit-resolution
  (let [source (fitted-model (assoc matrix :serpentine? true))
        target (fitted-model strip)
        rows (logical-rows source true 3)
        ids (into [] cat rows)
        pattern (apply cue-effect :very-faint ids (fx/color rgb {:targets ids})
                       (map-indexed (fn [step group]
                                      (fx/intensity (delayed-step step 4 0.0001) {:targets group}))
                                    (axes rows :column)))
        captured (capture source 120 pattern (probes 4))
        decision (fallback/candidates target (request source pattern))]
    (is (every? #{dark} (mapcat identity (colors-in source ids captured))))
    (prn :below-eight-bit-resolution {:emitted-rgb-bytes :all-zero
                                      :offered? (boolean (candidate decision axis-id))})))

(when capture-file
  (spit capture-file "axis,serpentine_wiring,bpm,elapsed_beat,source_rgb,translated_rgb,direct_dmx_digest,translated_dmx_digest\n"))

(let [tests (case (first *command-line-args*)
              "base" [#'direct-authoring-oracle]
              [#'direct-authoring-oracle #'directed-axis-chases-preserve-output-and-beat
               #'two-axis-and-flat-looks-retain-only-row-sampling #'square-preference-and-audition-purity
               #'older-studio-edits-keep-the-saved-projection-position
               #'capture-reports-when-a-nominal-pulse-is-below-8-bit-resolution])
      results (binding [test/*report-counters* (ref test/*initial-report-counters*)]
                (test/test-vars tests)
                @test/*report-counters*)]
  (prn :review-counts results)
  (shutdown-agents)
  (System/exit (if (test/successful? results) 0 1)))

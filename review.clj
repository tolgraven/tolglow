(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as render]
         '[afterglow.runtime.replay :as replay]
         '[clojure.test :as test :refer [deftest is testing]]
         '[tolglow.effects :as fx]
         '[tolglow.rig.capability-rules :as rules]
         '[tolglow.rig.capability-substitution :as fallback]
         '[tolglow.show :as show])

(def target {:id :target :fixture-type-id :qa/narrow-beam :position [0.0 0.0 0.0]
             :address 509 :universe 9
             :channels {:pan [1 2] :tilt [3 4] :zoom 5 :red 6 :green 7 :blue 8}
             :calibration {:pan {:min-deg -15 :max-deg 15} :tilt {:min-deg -25 :max-deg 25}}
             :zoom-range-deg [35 15]})
(def source (assoc target :id :source :fixture-type-id :qa/wide-beam :zoom-range-deg [10 50]))
(def adjacent {:id :adjacent :position [8 0 8] :universe 10 :address 20
               :channels {:red 1 :green 2 :blue 3}})
(def fixture-pair (mapv :fixture-type-id [source target]))
(def zoom-order [:preserve-footprint :preserve-degrees :fixed-beam])
(def base-model (assoc (control/new-show {:show-id :independent-aim-report}) :rig {:fixtures [target adjacent]}))
(def configured-model (assoc-in base-model [:settings rules/settings-scope]
                               (rules/edit-settings nil {:fixture-pair fixture-pair :attribute :zoom :order zoom-order})))
(def phases [[:center [0.0 0.0 4.0] true [128 0] [128 0]]
             [:outside-upper [4.0 6.0 1.0] false [255 255] [255 255]]
             [:outside-lower [-4.0 -6.0 1.0] false [0 0] [0 0]]])
(def capture-file (System/getenv "TOLGLOW_AIM_CAPTURE_FILE"))
(def capture-csv (System/getenv "TOLGLOW_AIM_CAPTURE_CSV"))
(def resulting-frames (atom []))

(defn cue-effect [id targets & outputs]
  {:effect (apply fx/effect id {:targets targets} outputs)
   :cue {:id id :version 1 :effect-id id :effect-version 1 :selector {:fixture-ids targets}}})

(defn aim-test-cue [point zoom]
  (apply cue-effect :aim-and-zoom [:target]
         (cond-> [(fx/color [0.8 0.2 0.1]) (fx/intensity 0.6) (fx/zoom zoom)]
           point (conj (fx/aim point)))))

(def ambient (cue-effect :ambient [:adjacent] (fx/color [0 0 1]) (fx/intensity 0.4)))

(defn accept! [runtime tick type payload]
  (let [reply (show/submit! runtime type payload)]
    (show/tick! runtime tick)
    (let [ack (deref reply 1000 {:status :capture-timeout})]
      (when-not (= :accepted (:status ack))
        (throw (ex-info "Show rejected capture command" {:payload payload :ack ack})))
      (select-keys ack [:status :code :instance-id :revision]))))

(defn publish-and-launch! [runtime tick {:keys [effect cue]}]
  [(accept! runtime (- tick 2) :definition {:kind :effects :definition effect})
   (accept! runtime (dec tick) :command {:op :cue/put :cue cue})
   (accept! runtime tick :command {:op :cue/launch :cue-id (:id cue)})])

(defn packed-channel [packets {:keys [universe address channels]} field]
  (mapv (fn [offset]
          (let [slot (- (+ address offset) 2)]
            (get-in packets [(+ universe (quot slot 512)) (mod slot 512)])))
        (let [v (channels field)] (if (vector? v) v [v]))))

(defn angles-for-aim [point]
  (let [[x y z] (mapv - point (:position target))]
    [(Math/toDegrees (Math/atan2 x z))
     (Math/toDegrees (Math/atan2 y (Math/hypot x z)))]))

(defn packed-angle [axis [coarse fine]]
  (let [{:keys [min-deg max-deg]} (get-in target [:calibration axis])
        normalized (/ (+ (* 256 coarse) fine) 65535.0)]
    (+ min-deg (* normalized (- max-deg min-deg)))))

(defn capture [pattern]
  (let [sink (atom nil)
        rt (show/create-runtime {:model configured-model :sink {:send! (fn [universes _]
                                                                        (reset! sink (update-vals universes
                                                                                                  #(mapv (fn [byte] (bit-and 255 byte)) %))))}
                                 :worker-timeout-ms 10000 :recovery false})]
    (try
      (show/tick! rt 0)
      (publish-and-launch! rt 50 ambient)
      (let [commands (publish-and-launch! rt 3003 pattern)]
        (show/tick! rt 3053)
        (let [packets @sink
              emitted (get-in (show/snapshot rt) [:output :values (:id target)])
              point (:aim emitted)
              pan (packed-channel packets target :pan)
              tilt (packed-channel packets target :tilt)]
          {:commands commands, :packets packets, :aim point, :reachable? (render/aim-reachable? target point)
           :requested-degrees (angles-for-aim point)
           :commanded-degrees [(packed-angle :pan pan) (packed-angle :tilt tilt)]
           :pan pan, :tilt tilt, :zoom (first (packed-channel packets target :zoom))
           :adjacent (vec (mapcat #(packed-channel packets adjacent %) [:red :green :blue]))}))
      (finally (show/stop! rt)))))

(defn candidate [result candidate-id]
  (some #(when (= candidate-id (:id %)) %) (:candidates result)))

(defn report-aim [candidate]
  (some :aim-report (:report candidate)))

(defn original-aim-output [effect]
  (first (filter #(= :aim (:attribute %)) (:outputs effect))))

(deftest aim-report-preserves-real-owner-output
  (doseq [[case-name point reachable? expected-pan expected-tilt] phases]
    (testing (name case-name)
      (let [authored (aim-test-cue point 1.0)
            query (assoc authored :source-head source :target-id :target :normalized-throws [1.0 2.0])
            result (fallback/zoom-candidates configured-model query)
            chosen (candidate result :preserve-degrees)
            aim-report (report-aim chosen)
            footprint-refusal (some #(when (= :preserve-footprint (:id %)) %) (:rejected result))
            direct (capture (aim-test-cue point 0.0))
            original (capture authored)
            translated (when chosen (capture chosen))]
        (is chosen (pr-str (dissoc result :candidates)))
        (is (= (if reachable? :preserve-footprint :preserve-degrees) (:default result)))
        (is (= (original-aim-output (:effect authored)) (original-aim-output (:effect chosen))))
        (is (= point (get-in chosen [:predicted-look :aim])))
        (is (= reachable? (get-in chosen [:predicted-look :aim-reachable?])))
        (is (= {:output-index 2 :requested-deg 50.0 :target-deg 35.0 :saturated? true}
               (dissoc (peek (:report chosen)) :aim-report)))
        (when-not (= "base" (first *command-line-args*))
          (is (= (when-not reachable? {:fixture-id :target :aim-point point :aim-reachable? false}) aim-report))
          (when-not reachable?
            (is (= :footprint-aim-unreachable (:reason footprint-refusal)))
            (is (= aim-report (report-aim footprint-refusal)))))
        (when translated
          (is (= (vec (repeat 3 :accepted)) (mapv :status (:commands translated))))
          (is (string? (:instance-id (peek (:commands translated)))))
          (is (= point (:aim direct) (:aim original) (:aim translated)))
          (is (= reachable? (:reachable? direct) (:reachable? translated)))
          (is (= expected-pan (:pan direct) (:pan original) (:pan translated)))
          (is (= expected-tilt (:tilt direct) (:tilt original) (:tilt translated)))
          (is (= 0 (:zoom direct) (:zoom translated)))
          (is (= 255 (:zoom original)))
          (is (= [0 0 102] (:adjacent direct) (:adjacent original) (:adjacent translated)))
          (is (= (:packets direct) (:packets translated)))
          (is (= (assoc-in (:packets original) [10 0] 0) (:packets translated))
              "Only the zoom byte differs from directly publishing the unchanged source-authored effect")
          (swap! resulting-frames conj
                 (merge (dissoc translated :packets) {:case case-name :aim-report aim-report
                                                     :footprint-reason (:reason footprint-refusal)
                                                     :default (:default result)
                                                     :zoom-report (dissoc (peek (:report chosen)) :aim-report)
                                                     :direct-digest (replay/digest (:packets direct))
                                                     :translated-digest (replay/digest (:packets translated))})))))))

(deftest a-conversion-with-no-aim-keeps-its-zoom-report
  (let [query (assoc (aim-test-cue nil 1.0) :source-head source :target-id :target :normalized-throws [1.0 2.0])
        result (fallback/zoom-candidates configured-model query)
        chosen (candidate result :preserve-degrees)]
    (is (= :preserve-degrees (:default result)))
    (is (= :footprint-needs-constant-aim (get-in result [:rejected 0 :reason])))
    (is (= [{:output-index 2 :requested-deg 50.0 :target-deg 35.0 :saturated? true}] (:report chosen)))))

(let [tests [#'aim-report-preserves-real-owner-output #'a-conversion-with-no-aim-keeps-its-zoom-report]
      results (binding [test/*report-counters* (ref test/*initial-report-counters*)]
                (test/test-vars tests)
                @test/*report-counters*)]
  (doseq [frame @resulting-frames] (prn :capture frame))
  (when (and (test/successful? results) capture-file) (spit capture-file (pr-str @resulting-frames)))
  (when (and (test/successful? results) capture-csv)
    (let [header "case,x,y,z,reachable,requested_pan,requested_tilt,commanded_pan,commanded_tilt,pan_coarse,pan_fine,tilt_coarse,tilt_fine,zoom,other_r,other_g,other_b,command,default,footprint_reason,direct_dmx_digest,translated_dmx_digest"
          rows (map (fn [{:keys [case aim reachable? requested-degrees commanded-degrees pan tilt zoom adjacent commands default footprint-reason direct-digest translated-digest]}]
                      (clojure.string/join "," (concat [(name case)] aim [reachable?] requested-degrees commanded-degrees pan tilt [zoom]
                                                       adjacent [(name (:status (peek commands))) (name default)
                                                                 (some-> footprint-reason name) direct-digest translated-digest])))
                    @resulting-frames)]
      (spit capture-csv (str header "\n" (clojure.string/join "\n" rows) "\n"))))
  (prn :review-counts results)
  (shutdown-agents)
  (System/exit (if (test/successful? results) 0 1)))

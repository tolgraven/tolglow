(ns tolglow.visualization.cue-pads-test
  (:require [clojure.test :refer [deftest is testing]]
            [afterglow.control.pages :as pages]
            [afterglow.control.views :as views]
            [afterglow.control.devices.push-2 :as push-2]
            [afterglow.control.codecs.push-2 :as codec]
            [tolglow.demo :as demo]
            [tolglow.bench-show :as bench]
            [tolglow.bench-cue-pads :as paged]
            [tolglow.compiler :as compiler]
            [tolglow.composition.response :as response]
            [tolglow.effects.parameter-sources :as sources]
            [tolglow.modulation :as modulation]
            [tolglow.waveforms :as waveforms]
            [tolglow.effects :as fx]
            [tolglow.lighting-match :as matching]
            [tolglow.show :as show]
            [tolglow.test-support.manual-show :as manual-show]
            [afterglow.control.devices.session :as session]
            [tolglow.visualization.cue-pads :as pads]
            [tolglow.studio.query-stream :as queries]))

(def main [pads/query-id :main [0 0] 1])

(def other [pads/query-id "other" [0 0] 1])

(defn- rig []
  (-> (demo/model)
      (assoc-in [:pages :main :cells] {[0 0] :ember [0 3] :merlot})
      (assoc-in [:pages :other] {:id :other :cells {[0 0] :orchid [1 0] :sweep}})
      (assoc-in [:registry :effects :ember :outputs]
                {:color (demo/constant [1 0 0]) :dimmer {:op :beat}})
      (update-in [:registry :effects :ember] dissoc :envelope)))

(defn- at [model t]
  {:model (-> model (assoc :time-ms t :last-frame-time-ms t)
              (assoc-in [:transport :beat] (/ t 500.0)))})

(deftest mounted-regions-share-immutable-effect-keyframes
  (let [service (pads/manager) model (rig) input (at model 0) a :ipad b :push]
    (is (empty? @(:cache service)))
    (is (nil? (pads/govern! service 50 25)))
    (is (= {:ember [0.0 0.0 0.0]} (pads/present! service a input main)))
    (let [entry (:ember @(:cache service))]
      (is (= {:ember [0.125 0.0 0.0]} (pads/present! service b (at model 62.5) main)))
      (is (identical? entry (:ember @(:cache service))))
      (is (= #{:orchid} (set (keys (pads/present! service a (at model 75) other)))))
      (is (identical? entry (:ember @(:cache service))))
      (pads/release! service b)
      (is (nil? (:ember @(:cache service))))
      (is (empty? (pads/present! service a (at model 80) [pads/query-id :other [8 0] 8])))
      (is (empty? @(:cache service)))
      (is (= 0 (:clients (pads/status service))))
      (is (empty? (:instances (:model input))))
      (is (nil? (:output input))))))

(deftest sample-errors-and-opt-outs-keep-the-authored-color
  (let [service (pads/manager) model (rig)]
    (is (empty? (pads/present! service :a (at (assoc-in model [:registry :cues :ember :pad-preview] false) 0) main)))
    (is (nil? (pads/govern! service 55 25)) "A static swatch never holds back live throttling")
    (is (empty? (pads/present! service :a (at (assoc-in model [:registry :effects :ember :outputs :dimmer]
                                                         {:op :bad}) 0) main)))
    (is (= [0.125 0.0 0.0] (:ember (pads/present! service :a (at model 62.5) main))))))

(deftest preview-pressure-escalates-before-live-effects
  (let [service (pads/manager)]
    (pads/present! service :surface (at (rig) 0) main)
    (is (every? true? (repeatedly 8 #(pads/govern! service 24 25))))
    (is (= 1600 (pads/sample-period-ms service)))
    (is (false? (pads/govern! service 24 25)))
    (dotimes [_ 32] (pads/govern! service 8 25))
    (is (= 800 (pads/sample-period-ms service)))
    (pads/release! service :surface)
    (is (= {:level 0 :clients 0} (pads/status service)))))

(deftest web-and-physical-pad-readers-release-independently
  (let [service (pads/manager) source (at (rig) 75) model (:model source)
        push (pads/push-feedback service (constantly source)) handle ((:open! push))
        render! #((:project! push) handle % model)
        local {:page-id :main :origin [0 0] :ready? true}
        store (queries/create (constantly nil) (fn []) {pads/query-id
                   (fn [q] (let [lease (Object.)] {:sample! #(pads/present! service lease % q)
                                                   :close! #(pads/release! service lease)}))})
        web (get (queries/reconcile! store source #{main}) main)]
    (let [view (render! local) web-colors (:value (queries/read-result store web source))
          profile (push-2/profile {:page-id :main :led-batch-size 16})
          state (merge (:initial-state profile) local {:palettes (zipmap (range 128) (repeat [0 0 0 0]))})
          messages (:midi ((:feedback profile) state view {:time-ms 75}))]
      (is (= (:ember web-colors) (get-in view [::views/pad-colors :ember])))
      (is (contains? (::views/pad-colors view) :merlot) "Hardware still shows the full page")
      (is (some #{(codec/palette-write 0 36 [10 0 0 0])} messages))
      (is (some #{[0x90 36 36]} messages)))
    (is (nil? (::views/pad-colors (render! (assoc local :target-picker {:rows []})))))
    (is (pos? (:clients (pads/status service))))
    (queries/reconcile! store source #{})
    (is (zero? (:clients (pads/status service))))
    (is (nil? (::views/pad-colors (render! (assoc local :ready? false)))))
    ((:close! push) handle)))

(deftest push-grid-is-projected-once-per-snapshot-and-viewport
  (let [service (pads/manager) source (atom (at (rig) 75))
        feedback (pads/push-feedback service #(deref source))
        lease ((:open! feedback)) local {:ready? true :page-id :main :origin [0 0]}
        render! #((:project! feedback) lease % (:model @source))
        sampled (atom 0) present! pads/present!]
    (with-redefs [pads/present! (fn [& args] (swap! sampled inc) (apply present! args))]
      (let [first-pass (render! local)]
        (is (identical? first-pass (render! local)))
        (is (= 1 @sampled))
        (is (empty? (::views/pad-colors (render! (assoc local :origin [8 0])))))
        (is (contains? (::views/pad-colors (render! (assoc local :page-id :other))) :orchid))
        (reset! source (at (rig) 100))
        (is (= [0.2 0.0 0.0] (:ember (::views/pad-colors (render! local)))))
        (is (= 4 @sampled))
        (is (nil? (::views/pad-colors (render! (assoc local :target-picker {:rows []})))))
        (is (= 0 (:clients (pads/status service))))
        (is (map? (::views/pad-colors (render! local))))
        (is (= 5 @sampled)))
      ((:close! feedback) lease)
      (is (zero? (:clients (pads/status service)))))))

(deftest push-entry-point-previews-without-starting-a-cue-or-lighting-a-fixture
  ;; All 128 palette responses belong to the same captured show frame.
  (with-redefs [show/now-ms (constantly 75)]
    (let [runtime (show/create-runtime {:model (rig) :workspace-options nil})
          input (atom nil) sent (atom [])
          capture {:open! (fn [receive!] (reset! input receive!) :capture)
                   :send! (fn [_ messages] (swap! sent into messages)) :close! (fn [_])}]
      (try
        (show/tick! runtime 0)
        (show/tick! runtime 75)
        (let [snapshot @(:state runtime)
              device (show/connect-device! runtime :push-2 {:session-id "captured-push" :midi capture
                                                           :led-batch-size 16 :schedule! nil})
              service (:cue-pad-previews runtime)]
          (doseq [index (range 128)]
            (@input (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
          (is (some #{(codec/palette-write 0 36 [10 0 0 0])} @sent))
          (is (identical? (:model snapshot) (:model @(:state runtime))))
          (is (identical? (:output snapshot) (:output @(:state runtime))))
          (is (pos? (:clients (pads/status service))))
          (is (empty? (get-in snapshot [:model :instances])))
          (let [calls (atom 0) project! pads/present!]
            (with-redefs [pads/present! (fn [& args] (swap! calls inc) (apply project! args))]
              (@input (codec/sysex 0 [0x09]))
              (is (zero? @calls) "Draining the palette ACK reuses this committed grid")))
          (session/suspend! device)
          (is (zero? (:clients (pads/status service)))))
        (finally (show/stop! runtime))))))

(deftest push-entry-point-selects-the-recent-page-without-sampling-it
  (let [model (-> (rig)
                  (assoc-in [:registry :cues :ember :swatch] "#ff0000")
                  (bench/command :recent-cue {:op :cue/launch :cue-id :ember})
                  (bench/command :end-cue {:op :instance/end :instance-id "0:1" :force? true}))]
    (manual-show/with-runtime! {:model model :workspace-options nil}
      (fn [runtime]
        (let [input (atom nil)
              sent (atom [])
              capture {:open! (fn [receive!] (reset! input receive!) :capture)
                       :send! (fn [_ messages] (swap! sent into messages)) :close! (fn [_])}
              click! (fn [cc] (@input [0xb0 cc 127]) (@input [0xb0 cc 0]))
              ack-leds! (fn [] (dotimes [_ 5] (@input (codec/sysex 0 [0x09]))))
              service (:cue-pad-previews runtime)
              note (codec/pad-note 0 7)
              device (show/connect-device! runtime :push-2 {:session-id "recent-push" :midi capture
                                                             :led-batch-size 16 :schedule! nil})
              session #(session/snapshot device)]
          (doseq [index (range 128)]
            (@input (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
          (ack-leds!)
          (is (true? (get-in (session) [:local :ready?])) (pr-str (select-keys (session) [:status :failure :errors])))
          (is (pos? (:clients (pads/status service))))
          (reset! sent [])
          (click! 51)
          (click! 22)
          (ack-leds!)
          (is (= pages/recent-page-id (get-in (session) [:local :page-id])))
          (is (empty? (:errors (session))))
          (is (zero? (:clients (pads/status service))))
          (is (some #{(codec/palette-write 0 note [64 0 0 0])} @sent))
          (@input [0x90 note 127])
          (let [id (get-in (session) [:local :selected-instance])]
            (is (= :ember (get-in @(:state runtime) [:model :instances id :cue-id]))))
          (is (empty? (:errors (session))))
          (click! 20)
          (is (= :main (get-in (session) [:local :page-id])))
          (is (pos? (:clients (pads/status service)))))))))

(deftest idle-previews-follow-the-current-meter-and-hdr-mode
  (let [service (pads/manager)
        model (-> (rig)
                  (assoc-in [:transport :meter] {:beats-per-bar 3 :bars-per-phrase 2})
                  (assoc-in [:registry :effects :ember :outputs :dimmer] {:op :bar}))
        frame (at model 750)]
    (is (= [0.5 0.0 0.0] (:ember (pads/present! service :grid frame main))))
    (let [hdr-model (assoc-in model [:registry :effects :ember :outputs :dimmer] (demo/constant 1.4))
          sample (at hdr-model 750)]
      (is (empty? (pads/present! service :grid sample main)))
      (is (= [1.0 0.0 0.0] (:ember (pads/present! service :grid (assoc sample :preview-hdr {:white-mix 0}) main)))))))

(deftest live-pad-previews-share-the-rendered-phase-reference-during-instance-pause
  (doseq [[reference result] [[:launch [0.0 0.0 0.0]] [:transport [0.5 0.0 0.0]]]]
    (let [model (-> (rig)
                    (assoc-in [:registry :effects :ember :outputs :dimmer]
                              (fx/saw {:period {:beats 2} :phase-reference reference}))
                    (bench/command :launch {:op :cue/launch :cue-id :ember}))
          id (first (keys (:instances model)))
          runtime (show/create-runtime {:model model :workspace-options nil :batch? false})]
      (try
        (show/tick! runtime 0)
        (let [receipt (show/submit! runtime {:op :instance/pause :instance-id id})]
          (show/tick! runtime 250)
          (is (= :accepted (:status @receipt))))
        (show/tick! runtime 500)
        (let [snapshot @(:state runtime)
              preview (pads/present! (:cue-pad-previews runtime) :grid snapshot main)
              emitted (get-in snapshot [:output :values :head-1 :emitted-color])]
          (is (= result emitted (:ember preview))))
        (finally (show/stop! runtime))))))

(deftest cue-targets-constrain-the-representative-head
  (let [service (pads/manager)
        model (-> (rig) (assoc-in [:registry :cues :ember :selector] {:fixture-ids [:head-4]}))
        see! (fn [m] (pads/present! service :grid (at m 75) main))]
    (is (contains? (see! model) :ember))
    (is (= :head-4 (get-in @(:cache service) [:ember :plan :rig 0 :id])))
    (is (empty? (see! (assoc-in model [:registry :cues :ember :pad-preview :fixture-id] :head-1))))))

(deftest representative-fixture-retains-the-venue-brightness-reference
  (let [dimmer {:id :weak :universe 1 :address 1 :channels {:dimmer 1} :measured-relative-brightness 0.1}
        effect {:id :ember :version 1 :scene-owner :scene :brightness-reference :global
                :params {matching/target-param {:type :number :default 0.1 :bounds [0 1]}}
                :outputs {:dimmer 1.0}}
        model (-> (rig) (assoc-in [:registry :effects :ember] effect)
                  (assoc-in [:registry :cues :ember :swatch] "#ffffff")
                  (assoc-in [:rig :fixtures] [dimmer (assoc dimmer :id :bright :address 2 :measured-relative-brightness 1.0)]))
        colors (pads/present! (pads/manager) :page (at model 50) main)]
    (is (= [1.0 1.0 1.0] (:ember colors)))))

(deftest running-previews-use-the-same-resolved-hdr-options-as-emission
  (let [hdr {:enabled? true :gain 0.5 :source-gains {:head-1 0.25}}
        model (-> (rig)
                  (assoc-in [:registry :effects :ember :outputs :dimmer] 1.0)
                  (assoc-in [:settings :hdr] hdr)
                  (bench/command :launch {:op :cue/launch :cue-id :ember}))
        runtime (show/create-runtime {:model model :workspace-options nil :batch? false})]
    (try
      (show/tick! runtime 0)
      (let [snapshot @(:state runtime)
            service (:cue-pad-previews runtime)
            color (:ember (pads/present! service :grid snapshot main))
            emitted (get-in snapshot [:output :values :head-1 :emitted-color])
            initial-window (get-in @(:cache service) [:ember :window])]
        (is (= [0.125 0.0 0.0] emitted color))
        (pads/present! service :grid (assoc-in snapshot [:preview-hdr :gain] 0.75) main)
        (is (identical? initial-window (get-in @(:cache service) [:ember :window]))
            "Continuous modulation keeps the current visualization keyframe window"))
      (finally (show/stop! runtime)))))

;; Bounded sampling on a paged show (#533). Every count below is of real
;; compiled effect steps run by the pad sampler; frame times are data.

(defn- counting-steps
  "Wrap compile-effect so each prediction a plan runs counts against its cue."
  [counts]
  (let [compile-effect compiler/compile-effect]
    (fn [& args]
      (let [step (apply compile-effect args)]
        (fn [context]
          (swap! counts update (get-in context [:instance :cue-id]) (fnil inc 0))
          (step context))))))

(defn- frame-time
  "25 ms frames with a deterministic -3..+3 ms jitter, as a scheduled show commits them."
  [i]
  (+ (* 25 i) (- (mod (* 13 i) 7) 3)))

(defn- paged-at [model i]
  (let [t (frame-time i)]
    {:model (-> model (assoc :time-ms t :last-frame-time-ms t :frame-number i)
                (assoc-in [:transport :beat] (/ t 500.0)))}))

(defn- page-cues [page] (set (map #(paged/cue-id page %) (range 64))))

(deftest a-paged-show-samples-only-shown-pages-within-a-frame-budget
  (let [model (paged/paged-model {:terms 2})
        service (pads/manager)
        counts (atom {})
        frame! (fn [i studio-page]
                 (reset! counts {})
                 (let [snapshot (paged-at model i)
                       studio (pads/observe! service :studio snapshot (paged/studio-query studio-page))
                       push (pads/present! service :push snapshot (paged/studio-query 1))]
                   {:evaluated @counts :colors (merge (:colors studio) push)
                    :spending (:frame (pads/diagnostics service))}))
        budget pads/default-samples-per-frame]
    (with-redefs [compiler/compile-effect (counting-steps counts)]
      (let [frames (mapv #(frame! % 0) (range 60))
            shown (into (page-cues 0) (page-cues 1))
            total #(reduce + 0 (vals (:evaluated %)))]
        (is (= 128 (count shown)))
        (is (every? #(<= (total %) (inc budget)) frames)
            "both readers of a frame share one prediction budget (a fresh cue costs two)")
        (is (<= budget (apply max (map total frames))) "opening two pages fills the budget")
        (is (= shown (into #{} (mapcat (comp keys :evaluated)) frames)) "only the two shown pages are sampled")
        (is (= shown (set (keys @(:cache service)))) "hidden pages have no plan and no keyframes")
        (is (= shown (set (keys (:colors (peek frames))))) "every shown cue has a colour once the budget catches up")
        (testing "in steady state each cue predicts once per keyframe window and interpolates between"
          (let [steady (subvec frames 20)
                per-cue (apply merge-with + (map :evaluated steady))]
            ;; 40 frames span 1,000 ms: eight 125 ms windows. Before #533 a
            ;; window that expired between frames cost two predictions.
            (is (= shown (set (keys per-cue))))
            (is (every? #(<= 8 % 9) (vals per-cue)) (pr-str (frequencies (vals per-cue))))
            (is (every? #(<= (total %) budget) steady))
            (is (every? #(zero? (get-in % [:spending :dropped])) steady))
            (is (some (fn [[a b]]
                        (some #(and (not (contains? (:evaluated b) %))
                                    (not= (get-in a [:colors %]) (get-in b [:colors %])))
                              shown))
                      (partition 2 1 steady))
                "a colour moves on a frame that runs no prediction for it")))
        (testing "moving the Studio grid to another page stops sampling the old one at once"
          (let [moved (mapv #(frame! % 2) (range 60 80))
                sampled (into #{} (mapcat (comp keys :evaluated)) moved)]
            (is (empty? (filter (page-cues 0) sampled)))
            (is (= (into (page-cues 1) (page-cues 2)) sampled))
            (is (empty? (filter (page-cues 0) (keys @(:cache service)))))))
        (pads/release! service :studio)
        (pads/release! service :push)
        (is (empty? @(:cache service)))
        (is (= #{} (:demand (pads/diagnostics service))))))))

(deftest chained-keyframes-cost-one-prediction-and-start-where-the-last-ended
  (let [service (pads/manager) model (paged/paged-model {:terms 2}) counts (atom {})
        cue (paged/cue-id 0 0) one [pads/query-id (paged/page-id 0) [0 0] 1]]
    (with-redefs [compiler/compile-effect (counting-steps counts)]
      (let [windows (vec (for [i (range 40)]
                           (do (pads/present! service :grid (paged-at model i) one)
                               (get-in @(:cache service) [cue :window]))))
            distinct-windows (vec (dedupe windows))]
        (is (= 8 (count distinct-windows)) "forty 25 ms frames span eight 125 ms windows")
        (is (every? #(and (:from %) (:to %)) distinct-windows))
        (is (= (+ 2 (dec (count distinct-windows))) (get @counts cue))
            "two predictions open the first window, then one per window")
        (doseq [[a b] (partition 2 1 distinct-windows)]
          (is (= (:until a) (:at b)))
          (is (identical? (:to a) (:from b))))
        (testing "a chained keyframe is the colour a fresh prediction gives at that time"
          (let [w (peek distinct-windows)
                t (:at w)
                fresh (pads/present! (pads/manager) :x {:model (-> model (assoc :time-ms t :last-frame-time-ms t)
                                                                   (assoc-in [:transport :beat] (/ t 500.0)))} one)]
            (is (< (apply max (map #(abs (- %1 %2)) (:from w) (get fresh cue))) 1e-9))))))))

(deftest an-identity-change-drops-colours-while-timing-changes-hold-them
  (let [service (pads/manager {:samples-per-frame 4})
        model (paged/paged-model {:terms 1})
        row [pads/query-id (paged/page-id 0) [0 0] 1]
        see! (fn ([m t] (pads/present! service :grid {:model (-> m (assoc :time-ms t :last-frame-time-ms t)
                                                                    (assoc-in [:transport :beat] (/ t 500.0)))} row))
                 ([m t extra] (pads/present! service :grid (merge {:model (-> m (assoc :time-ms t :last-frame-time-ms t)
                                                                               (assoc-in [:transport :beat] (/ t 500.0)))}
                                                                 extra) row)))]
    (is (= 2 (count (see! model 0))) "eight fresh cues need sixteen predictions; four fit")
    (is (= {:spent 4 :deferred 0 :dropped 6} (:frame (pads/diagnostics service))))
    (doseq [t [25 50 75]] (see! model t))
    (is (= 8 (count (see! model 100))))
    (testing "keyframes that ran out wait their turn, oldest first, holding their colour"
      (let [before @(:cache service)
            colors (see! model 210)
            refreshed (filter #(not (identical? (get before %) (get @(:cache service) %))) (keys before))]
        (is (= {:spent 4 :deferred 4 :dropped 0} (:frame (pads/diagnostics service))))
        (is (= 4 (count refreshed)))
        (is (= 8 (count colors)))
        (doseq [id (remove (set refreshed) (keys before))]
          (is (= (get-in before [id :window :to]) (get colors id))))))
    (testing "a tempo change is timing: every pad keeps a colour"
      (let [colors (see! (assoc-in model [:transport :bpm] 90) 235)]
        (is (= 8 (count colors)))
        (is (zero? (get-in (pads/diagnostics service) [:frame :dropped])))))
    (testing "an identity change (here the HDR mode) leaves pads over budget with no colour, not an old one"
      (let [colors (see! model 260 {:preview-hdr {:white-mix 0}})]
        (is (= 2 (count colors)))
        (is (= 6 (get-in (pads/diagnostics service) [:frame :dropped])))))))

(defn- run-readers
  "Drive readers [[lease page] ...] over frames of 25 ms with bpm-fn and
  playing-fn per frame; the beat advances only while playing. Returns, per
  frame, how many of each reader's 64 pads had no colour, the colours, and the
  frame's spending, the pad level and :held, the cues whose keyframes had run
  out and that held their colour on that frame. After the reviewer's
  simulation on #891."
  [service model {:keys [frames bpm-fn playing-fn readers]}]
  (loop [i 0 beat 0.0 out []]
    (if (= i frames)
      out
      (let [t (* 25 i) bpm (bpm-fn i) playing? (playing-fn i)
            snapshot {:model (-> model (assoc :time-ms t :last-frame-time-ms t :frame-number i)
                                 (update :transport assoc :beat beat :bpm bpm :playing? playing?))}
            colors (mapv (fn [[lease page]] (pads/present! service lease snapshot (paged/studio-query page))) readers)]
        (recur (inc i) (if playing? (+ beat (* 25 (/ bpm 60000.0))) beat)
               (conj out {:i i :missing (mapv #(- 64 (count %)) colors) :colors colors
                          :frame (:frame (pads/diagnostics service)) :level (:level (pads/status service))
                          :held (into #{} (keep (fn [[id e]] (when-let [w (:window e)] (when (<= (:until w) t) id))))
                                      @(:cache service))}))))))

(defn- misses [rows] (reduce + (mapcat :missing rows)))

(defn- drops [rows] (reduce + (map (comp :dropped :frame) rows)))

(defn- longest-hold
  "The most frames in a row any cue held its colour past its keyframes."
  [rows]
  (first (reduce (fn [[longest runs] {:keys [held]}]
                   (let [runs (into {} (map (fn [id] [id (inc (get runs id 0))])) held)]
                     [(apply max longest (vals runs)) runs]))
                 [0 {}] rows)))

(deftest tempo-jitter-and-ramps-never-drop-a-pad-to-its-swatch
  (let [model (paged/paged-model {:terms 1})]
    (doseq [[label bpm-fn] [["±0.01 BPM jitter" #(+ 120.0 (* 0.01 (Math/sin %)))]
                            ["a ramp of 0.002 BPM per frame" #(+ 120.0 (* 0.002 %))]
                            ["a ramp from 70 to 180 BPM" #(+ 70.0 (* 110.0 (/ % 400.0)))]]]
      (testing label
        (let [rows (run-readers (pads/manager) model {:frames 400 :bpm-fn bpm-fn :playing-fn (constantly true)
                                                      :readers [[:studio 0]]})
              steady (subvec rows 20)]
          (is (zero? (misses steady)) (pr-str (take 5 (filter #(pos? (first (:missing %))) steady))))
          (is (zero? (reduce + (map (comp :dropped :frame) steady)))))))))

(deftest stopping-pauses-pads-at-their-colour-and-playing-resumes-without-catch-up
  (let [model (paged/paged-model {:terms 1})]
    (let [service (pads/manager)
          rows (run-readers service model {:frames 320 :bpm-fn (constantly 120.0)
                                           :playing-fn #(not (<= 200 % 259)) :readers [[:studio 0]]})
          stopped (subvec rows 200 260)]
      (do
        (is (zero? (misses (subvec rows 20))) "no pad drops to its swatch on stop or start")
        (is (apply = (map :colors stopped)) "pads hold one colour while stopped")
        (is (zero? (reduce + (map (comp :spent :frame) stopped))) "a stopped transport costs no predictions")
        (testing "the stopped colour is the colour shown when the transport stopped"
          (let [fresh (pads/present! (pads/manager {:samples-per-frame 64}) :x {:model (-> model (assoc :time-ms 5000 :last-frame-time-ms 5000)
                                                                     (update :transport assoc :beat (* 199 25 (/ 120.0 60000.0))
                                                                             :playing? false))}
                                     (paged/studio-query 0))]
            ;; The frozen colour is the interpolated one; a fresh prediction at
            ;; that beat lies within the keyframe interpolation error.
            (is (= 64 (count fresh)) "a stopped page costs one prediction per cue")
            (is (every? (fn [[id c]] (< (apply max (map #(abs (- %1 %2)) c (get fresh id))) 0.05))
                        (first (:colors (first stopped)))))))
        (testing "playing again resumes from the stopped beat and refreshes within the budget"
          (is (every? #(<= (:spent (:frame %)) pads/default-samples-per-frame) (subvec rows 260))))))))

(deftest two-readers-at-180-bpm-both-keep-every-pad
  (let [service (pads/manager)
        rows (run-readers service (paged/paged-model {:terms 1})
                          {:frames 400 :bpm-fn (constantly 180.0) :playing-fn (constantly true)
                           :readers [[:studio 0] [:push 1]]})
        steady (subvec rows 200)]
    (is (= [0 0] (apply mapv + (map :missing steady))) "neither the first nor the second reader misses pads")
    (is (zero? (drops steady)) "no cue is left without a colour")
    ;; Cues admitted together expire together; when two such groups meet in
    ;; one frame, one holds its colour for that frame and chains on the next.
    (is (<= (longest-hold steady) 1) "no cue holds its colour for more than one frame")
    (is (= 1 (:level (pads/status service))) "sustained deferrals slowed keyframes one level")
    (testing "at 120 BPM the same pages fit the budget, so keyframes stay at the base rate"
      (let [service (pads/manager)
            rows (run-readers service (paged/paged-model {:terms 1})
                              {:frames 400 :bpm-fn (constantly 120.0) :playing-fn (constantly true)
                               :readers [[:studio 0] [:push 1]]})]
        (is (zero? (misses (subvec rows 20))))
        (is (zero? (:level (pads/status service))))))))

(defn- playing-snapshot [model i beat bpm]
  (let [t (* 25 i)]
    {:model (-> model (assoc :time-ms t :last-frame-time-ms t :frame-number i)
                (update :transport assoc :beat beat :bpm bpm :playing? true))}))

(deftest a-reader-on-the-previous-frame-shares-its-budget-and-never-moves-keyframes-back
  ;; Studio reads frame i while the Push still reads frame i-1, as when the
  ;; Push takes (snapshot!) on its own schedule. After the delta review of #891.
  (let [model (paged/paged-model {:terms 1})]
    (doseq [bpm [120.0 180.0]]
      (testing (str bpm " BPM")
        (let [service (pads/manager) frames 400
              beats (vec (reductions + 0.0 (repeat frames (* 25 (/ bpm 60000.0)))))
              predictions #(:predictions (:totals (pads/diagnostics service)))
              starts #(into {} (keep (fn [[id e]] (some->> (:window e) :at (vector id)))) @(:cache service))
              backwards (fn [before after] (count (filter (fn [[id a]] (< a (get before id a))) after)))
              rows (loop [i 1 out []]
                     (if (= i frames)
                       out
                       (let [before (predictions) start (starts)
                             studio (pads/present! service :studio (playing-snapshot model i (beats i) bpm) (paged/studio-query 0))
                             after-studio (starts)
                             push (pads/present! service :push (playing-snapshot model (dec i) (beats (dec i)) bpm)
                                                 (paged/studio-query 1))]
                         (recur (inc i)
                                (conj out {:spent (- (predictions) before)
                                           :missing (- 128 (count studio) (count push))
                                           :backwards (+ (backwards start after-studio) (backwards after-studio (starts)))})))))
              steady (subvec rows 200)]
          (is (every? #(<= (:spent %) pads/default-samples-per-frame) rows)
              "both readers spend at most one budget per committed frame")
          (is (zero? (reduce + (map :backwards rows))) "no keyframe window moves back to the older frame")
          (is (zero? (reduce + (map :missing steady))) "the lagging reader keeps every pad")
          (is (= (if (= bpm 180.0) 1 0) (:level (pads/status service)))
              "the governor sees the same pressure as readers in step"))))))

(deftest the-pad-level-relaxes-when-the-demand-fits-again
  ;; Two full pages need 29.9 predictions per frame at 140 BPM (fits 32) and
  ;; 38.4 at 180 BPM (does not). Before, relief needed 0.9 x 32 = 28.8, so the
  ;; level stayed raised from 140 to 155 BPM.
  (let [bpm-at #(cond (< % 600) 140.0 (< % 1200) 180.0 :else 140.0)
        rows (run-readers (pads/manager) (paged/paged-model {:terms 1})
                          {:frames 1800 :bpm-fn bpm-at :playing-fn (constantly true)
                           :readers [[:studio 0] [:push 1]]})
        levels (mapv :level rows)]
    (is (zero? (misses (subvec rows 20))) "no pad drops to its swatch through either tempo change")
    (is (every? zero? (subvec levels 200 600)) "140 BPM settles at the base rate")
    (is (every? #(= 1 %) (subvec levels 800 1200)) "180 BPM settles one level slower")
    (is (every? zero? (subvec levels 1300)) "back at 140 BPM the level relaxes and stays relaxed")
    (testing "after the return, groups of cues meet in some frames, but each holds for one frame at most"
      (is (zero? (drops (subvec rows 1200))))
      (is (<= (longest-hold (subvec rows 1300)) 1)))
    ;; The calm frames at 180 BPM count, so it can relax on the first 140 BPM frame.
    (is (= 1 (count (filter (fn [[a b]] (not= a b)) (partition 2 1 (subvec levels 1199)))))
        "it relaxes once, without oscillating")))

(deftest pausing-or-releasing-many-cues-at-once-holds-their-colours
  ;; Pause and release are timing, like tempo: the paused colour is frozen
  ;; where it was and a release fades from the colour shown. 32 changed cues
  ;; need 64 predictions, twice the budget, so half must hold for a frame.
  (let [cues (map #(paged/cue-id 0 %) (range 32))
        base (reduce #(assoc-in %1 [:registry :effects %2 :envelope] {:release {:ms 4000}})
                     (paged/paged-model {:terms 1}) cues)
        running (reduce (fn [m cue] (bench/command m cue {:op :cue/launch :cue-id cue})) base cues)
        ids (keys (:instances running))
        at (fn [model i] (playing-snapshot model i (* i 25 (/ 120.0 60000.0)) 120.0))
        timing #(select-keys % [:phase :release-at-ms :system])]
    (is (= 32 (count ids)))
    (doseq [[label op] [["paused" #(hash-map :op :instance/pause :instance-id %)]
                        ["released" #(hash-map :op :instance/end :instance-id %)]]]
      (testing (str "32 visible cues " label " in one frame")
        (let [service (pads/manager)
              changed (reduce (fn [m id] (bench/command m (str label id) (assoc (op id) :time-ms 2000))) running ids)
              before (mapv #(pads/present! service :grid (at running %) (paged/studio-query 0)) (range 80))
              first-changed (pads/present! service :grid (at changed 80) (paged/studio-query 0))
              spending (:frame (pads/diagnostics service))
              after (mapv #(pads/present! service :grid (at changed %) (paged/studio-query 0)) (range 81 100))]
          (is (every? #(not= (timing (get-in running [:instances %])) (timing (get-in changed [:instances %]))) ids)
              "every instance's pause or release state changed")
          (is (= 64 (count (peek before))))
          (is (= 64 (count first-changed)) "no pad falls back to its swatch on the frame they change")
          (is (every? #(= 64 (count %)) after) "or after it")
          (is (zero? (:dropped spending)))
          (is (pos? (:deferred spending)) "the cues over budget held their colour")
          (is (every? (fn [id] (some? (get-in @(:cache service) [id :window :from]))) cues)
              "and every changed cue has been refreshed since"))))))

(deftest launching-or-ending-many-cues-at-once-holds-their-colours
  ;; An idle cue's preview is the nearest colour to its fresh launch, and a
  ;; running cue's the nearest to its idle preview once it ends. A relaunch
  ;; over a running instance is a new identity and still drops.
  (let [cues (map #(paged/cue-id 0 %) (range 32))
        idle (paged/paged-model {:terms 1})
        launch (fn [m time-ms] (reduce (fn [m cue] (bench/command m (str "launch" cue time-ms)
                                                                   {:op :cue/launch :cue-id cue :time-ms time-ms})) m cues))
        running (launch idle 2000)
        ended (reduce (fn [m id] (bench/command m (str "end" id) {:op :instance/end :instance-id id :force? true :time-ms 3000}))
                      running (keys (:instances running)))
        relaunched (launch ended 3500)
        at (fn [model i] (playing-snapshot model i (* i 25 (/ 120.0 60000.0)) 120.0))
        burst! (fn [service model from]
                 (let [first-frame (pads/present! service :grid (at model from) (paged/studio-query 0))
                       spending (:frame (pads/diagnostics service))
                       after (mapv #(pads/present! service :grid (at model %) (paged/studio-query 0)) (range (inc from) (+ from 20)))]
                   {:first first-frame :spending spending :after after}))]
    (is (= 32 (count (:instances running))))
    (is (empty? (:instances ended)) "a forced end removes every instance")
    (let [service (pads/manager)]
      (doseq [i (range 80)] (pads/present! service :grid (at idle i) (paged/studio-query 0)))
      (doseq [[label model from] [["launched" running 80] ["ended" ended 120]]]
        (testing (str "32 visible cues " label " in one frame")
          (let [{:keys [first spending after]} (burst! service model from)]
            (is (= 64 (count first)) "no pad falls back to its swatch on that frame")
            (is (every? #(= 64 (count %)) after) "or after it")
            (is (zero? (:dropped spending)))
            (is (pos? (:deferred spending)) "the cues over budget held their colour")))))
    (testing "a relaunch over running instances is an identity change"
      (let [service (pads/manager)
            replaced (reduce (fn [m id] (bench/command m (str "re-end" id) {:op :instance/end :instance-id id :force? true :time-ms 4000}))
                             relaunched (keys (:instances relaunched)))
            replaced (launch replaced 4000)]
        (doseq [i (range 80)] (pads/present! service :grid (at relaunched i) (paged/studio-query 0)))
        (is (not= (set (keys (:instances relaunched))) (set (keys (:instances replaced)))))
        (pads/present! service :grid (at replaced 80) (paged/studio-query 0))
        (is (pos? (get-in (pads/diagnostics service) [:frame :dropped])))))))

(deftest a-reader-still-on-the-previous-epoch-does-not-pull-the-cache-back
  ;; An epoch change is an identity change, so pads over budget have no colour
  ;; until their turn. A reader still on the old epoch must not add to that:
  ;; before, it reopened the frame and both readers lost 48 of 64 pads on
  ;; every frame they overlapped.
  (let [model (paged/paged-model {:terms 1})
        restarted (update model :epoch inc)
        beat #(* % 25 (/ 120.0 60000.0))
        run (fn [lag?]
              (let [service (pads/manager)]
                (doseq [i (range 100)]
                  (let [s (playing-snapshot model i (beat i) 120.0)]
                    (pads/present! service :studio s (paged/studio-query 0))
                    (pads/present! service :push s (paged/studio-query 1))))
                (vec (for [i (range 100 130)]
                       (let [before (:predictions (:totals (pads/diagnostics service)))
                             studio (pads/present! service :studio (playing-snapshot restarted i (beat i) 120.0)
                                                   (paged/studio-query 0))
                             push (pads/present! service :push (if lag?
                                                                 (playing-snapshot model (dec i) (beat (dec i)) 120.0)
                                                                 (playing-snapshot restarted i (beat i) 120.0))
                                                 (paged/studio-query 1))]
                         {:missing [(- 64 (count studio)) (- 64 (count push))]
                          :spent (- (:predictions (:totals (pads/diagnostics service))) before)})))))
        lagging (run true) in-step (run false)]
    (is (= (map :missing in-step) (map :missing lagging))
        "a reader on the old epoch blanks no more pads, on either reader, than readers in step")
    (is (every? #(<= (:spent %) pads/default-samples-per-frame) lagging))
    (is (apply >= (map #(reduce + (:missing %)) lagging)) "pads fill in as their turn comes and never blank again")
    (is (= [0 0] (:missing (peek lagging))))))

(deftest stop-and-resume-hold-millisecond-timed-pads-without-catch-up
  ;; A millisecond saw: the instance clock offset grows under clock/hold
  ;; while the transport is stopped, so no millisecond progress is lost.
  (let [model (-> (rig)
                  (assoc-in [:transport :bpm] 120.0)
                  (assoc-in [:registry :effects :ember :outputs :dimmer] (fx/saw {:period {:ms 2000}}))
                  (bench/command :launch {:op :cue/launch :cue-id :ember}))
        runtime (show/create-runtime {:model model :workspace-options nil :batch? false})
        service (:cue-pad-previews runtime)
        frame! (fn [t & [command]]
                 (let [reply (when command (show/submit! runtime :command command))]
                   (show/tick! runtime t)
                   (when reply (is (= :accepted (:status (deref reply 1000 nil)))))
                   ;; Drive the real governor after each tick so host timing
                   ;; cannot change the 2,000 ms keyframe interval at resume.
                   (if (< t 2000)
                     (dotimes [_ 128] (pads/govern! service 1 25))
                     (dotimes [_ 8] (pads/govern! service 24 25)))
                   (let [snapshot @(:state runtime)
                         pad (:ember (pads/present! service :grid snapshot main))
                         diagnostics (pads/diagnostics service)]
                     {:t t :pad pad :level (:level diagnostics) :spent (get-in diagnostics [:frame :spent])
                      :emitted (get-in snapshot [:output :values :head-1 :emitted-color])
                      :offset (get-in (val (first (get-in snapshot [:model :instances]))) [:system :clock-offset-ms])})))
        close? (fn [a b tolerance] (and a b (every? #(< (abs %) tolerance) (map - a b))))]
    (try
      (let [running (mapv frame! (range 0 1000 25))
            stop (frame! 1000 {:op :transport/set :transport {:playing? false}})
            stopped (mapv frame! (range 1025 2000 25))
            play (frame! 2000 {:op :transport/set :transport {:playing? true}})
            resumed (mapv frame! (range 2025 4075 25))
            resumed-at (into {} (map (juxt :t identity) resumed))
            at-stop (:pad (peek running))]
        (is (close? at-stop (:emitted (peek running)) 1e-9) "a linear saw interpolates exactly")
        (is (pos? (first at-stop)) "the saw is lit when the transport stops")
        (testing "while stopped the pad shows the colour it had at the stop"
          (is (every? #(= (:pad stop) (:pad %)) stopped))
          (is (close? (:pad stop) at-stop 0.02) "within one frame of the saw")
          (is (every? #(zero? (:spent %)) (cons stop stopped)))
          (is (every? #(close? (:emitted %) (:emitted stop) 1e-9) stopped) "the light holds too")
          (is (< 900 (:offset (peek stopped))) "the instance clock offset grew under clock/hold"))
        (testing "under level-four pressure the pad follows the light when play resumes"
          (is (every? #(= 4 (:level %)) (cons play resumed)))
          (is (close? (:pad play) (:pad stop) 0.03))
          (is (close? (:pad (first resumed)) (:pad stop) 0.04))
          (is (every? (fn [{:keys [pad emitted]}] (close? pad emitted 0.03)) resumed)))
        (testing "the pad reaches the edge and starts a fresh window on the far side"
          (is (< 0.98 (first (:pad (resumed-at 2975)))))
          (is (= [0.0 0.0 0.0] (:pad (resumed-at 3000))))
          (is (= [[2000 2] [3000 2]]
                 (into [] (comp (filter (comp pos? :spent)) (map (juxt :t :spent))) (cons play resumed))))))
      (finally (show/stop! runtime)))))

(deftest shorter-saw-previews-track-the-fixture-across-harmonic-windows
  (doseq [period [1000 500]]
    (testing (str period " ms saw, 2000 ms keyframes")
      (let [saw #(fx/saw {:period {:ms %} :phase 0.25})
            mixed-color (fx/mix [1 0 0] [0 1 0] (fx/clamp (fx/divide {:op :time :clock :absolute} 4000)))
            model (-> (rig)
                      (assoc-in [:pages :main :cells] {[0 0] :ember [1 0] :merlot})
                      (assoc-in [:registry :effects :ember :targets] [:head-1])
                      (assoc-in [:registry :effects :merlot :targets] [:head-2])
                      (assoc-in [:registry :effects :ember :outputs :dimmer] (saw period))
                      (assoc-in [:registry :effects :merlot :outputs] {:color mixed-color :dimmer (saw 1000)})
                      (update-in [:registry :effects :merlot] dissoc :envelope)
                      (bench/command :ember {:op :cue/launch :cue-id :ember})
                      (bench/command :merlot {:op :cue/launch :cue-id :merlot}))
            instance-id (:id (some #(when (= :ember (:cue-id %)) %) (vals (:instances model))))
            runtime (show/create-runtime {:model model :workspace-options nil :batch? false})
            service (:cue-pad-previews runtime)
            studio ((pads/studio-surface service) [pads/query-id :main [0 0] 8])
            push (pads/push-feedback service #(deref (:state runtime)))
            handle ((:open! push))
            local {:ready? true :page-id :main :origin [0 0]}
            predictions #(:predictions (:totals (pads/diagnostics service)))
            frame! (fn [t]
                     (let [command (case t
                                     1000 {:op :transport/set :transport {:playing? false}}
                                     2000 {:op :transport/set :transport {:playing? true}}
                                     4050 {:op :instance/opacity-set :instance-id instance-id :value 0.5}
                                     nil)
                           reply (when command (show/submit! runtime :command command))]
                       (show/tick! runtime t)
                       (when reply (is (= :accepted (:status (deref reply 1000 nil)))))
                       (if (< t 2000)
                         (dotimes [_ 128] (pads/govern! service 1 25))
                         (dotimes [_ 8] (pads/govern! service 24 25)))
                       (let [snapshot @(:state runtime)
                             sample! #(:colors ((:sample! studio) snapshot))
                             project! #(::views/pad-colors ((:project! push) handle local (:model snapshot)))
                             [first-read second-read] (if (zero? (mod t 50)) [sample! project!] [project! sample!])
                             colors (first-read)
                             before (predictions)
                             shared? (= colors (second-read))]
                         {:t t :pad (first (:ember colors)) :mixed (first (:merlot colors))
                          :fixture (get-in snapshot [:output :values :head-1 :emitted-color 0])
                          :mixed-fixture (get-in snapshot [:output :values :head-2 :emitted-color 0])
                          :shared? shared? :second-spent (- (predictions) before)
                          :spent (get-in (pads/diagnostics service) [:frame :spent])})))
            close? (fn [a b] (and (number? a) (number? b) (< (abs (- a b)) 1e-8)))]
        (try
          (let [rows (mapv frame! (range 0 4075 25))
                stopped (subvec rows 40 80)
                resumed (subvec rows 80 162)
                mixed (nth rows 99)
                changed (peek rows)]
            (is (every? :shared? rows))
            (is (every? (comp zero? :second-spent) rows) "the second reader spends nothing")
            (is (every? #(= (:pad (first stopped)) (:pad %)) stopped))
            (is (every? (comp zero? :spent) stopped))
            (is (every? #(close? (:pad %) (:fixture %)) resumed) "the ramp and repeated resets match the fixture")
            (is (= [[2000 4] [4000 3]] (into [] (comp (filter (comp pos? :spent)) (map (juxt :t :spent))) resumed))
                "the two cues forecast at the governed cadence, independently of the shorter wraps")
            (is (close? 0.1578125 (:mixed mixed)) "the time-dependent color uses ordinary keyframes")
            (is (< 0.4 (:mixed-fixture mixed)) "the actual mixed cue is neither affine in saw phase nor periodic")
            (is (= 2 (:spent changed)) "an opacity command invalidates the replay inside its original window")
            (is (close? (:fixture changed) (:pad changed))))
          (finally ((:close! studio)) ((:close! push) handle) (show/stop! runtime)))))))

(deftest changing-the-private-clock-refreshes-a-replayed-saw
  (let [service (pads/manager)
        running (-> (rig)
                    (assoc-in [:registry :effects :ember :outputs :dimmer] (fx/saw {:period {:ms 1000} :phase 0.25}))
                    (bench/command :ember {:op :cue/launch :cue-id :ember}))
        instance-id (first (keys (:instances running)))
        sample #(first (:ember (pads/present! service :grid (at %1 %2) main)))]
    (is (= 0.25 (sample running 0)))
    (dotimes [_ 8] (pads/govern! service 24 25))
    (is (= 0.25 (sample running 2000)))
    (is (< (abs (- 0.35 (sample running 2100))) 1.0e-9))
    (let [rebased (assoc-in running [:instances instance-id :system :clock-offset-ms] 375)]
      (is (= 0.0 (sample rebased 2125)))
      (is (= 2 (get-in (pads/diagnostics service) [:frame :spent]))))))

(deftest clipped-emission-stays-on-ordinary-keyframes
  (let [running (-> (rig)
                    (assoc-in [:registry :effects :ember :outputs :dimmer] (fx/saw {:period {:ms 1000} :phase 0.25}))
                    (bench/command :ember {:op :cue/launch :cue-id :ember}))
        instance-id (first (keys (:instances running)))
        sample #(first (:ember (pads/present! %1 :grid %2 main)))]
    (doseq [[label clip] [["HDR settings" #(assoc % :preview-hdr {:gain 2.0 :white-mix 0.0})]
                          ["instance overdrive" #(assoc-in % [:model :instances instance-id :system :gain] 2.0)]]]
      (testing label
        (let [service (pads/manager)
              close? (fn [a b] (< (abs (- a b)) 1.0e-9))]
          (sample service (at running 0))
          (dotimes [_ 8] (pads/govern! service 24 25))
          (is (= 0.25 (sample service (at running 2000))))
          (is (close? 0.7 (sample service (clip (at running 2100)))) "gain doubles the 0.35 input")
          (is (= 1.0 (sample (pads/manager) (clip (at running 2600)))) "the 0.85 input hits the emission ceiling")
          (is (close? 0.7 (sample service (clip (at running 2600)))) "the ordinary harmonic window interpolates its two actual keyframes"))))))

(deftest stopping-on-a-rounded-replay-wrap-holds-the-pre-wrap-color
  ;; At the 2,200 ms frame both the timestamp and its preceding double
  ;; produce a cycle position of 3.0. The last visible frame was pre-wrap.
  (doseq [[stop-time already-presented? expected] [[2200 false 1.0] [2200 true 0.0] [2205 false 0.005]]]
    (let [service (pads/manager)
          model (assoc-in (rig) [:registry :effects :ember :outputs :dimmer]
                          (fx/saw {:period {:ms 1000} :phase 0.8 :clock :absolute}))
          red #(first (:ember (pads/present! service :grid % main)))]
      (red (at model 0))
      (dotimes [_ 8] (pads/govern! service 24 25))
      (red (at model 2000))
      (is (< (abs (- 0.999 (red (at model 2199)))) 1.0e-9))
      (when already-presented? (is (= 0.0 (red (at model stop-time)))))
      (let [stopped (assoc-in model [:transport :playing?] false)]
        (is (< (abs (- expected (red (at stopped stop-time)))) 1.0e-9))
        (is (zero? (get-in (pads/diagnostics service) [:frame :spent])))))))

(deftest an-off-target-saw-does-not-open-a-replay
  (let [service (pads/manager)
        outputs [{:attribute :color :value (fx/constant [1 0 0]) :targets [:head-1]}
                 {:attribute :dimmer :value (fx/saw {:period {:ms 1000}}) :targets [:head-2]}]
        model (assoc-in (rig) [:registry :effects :ember :outputs] outputs)]
    (is (= [1.0 0.0 0.0] (:ember (pads/present! service :grid (at model 0) main))))
    (dotimes [_ 8] (pads/govern! service 24 25))
    (is (= [1.0 0.0 0.0] (:ember (pads/present! service :grid (at model 2000) main))))
    (is (= 1 (get-in (pads/diagnostics service) [:frame :spent])) "the representative head chains ordinary keyframes")))

(deftest a-pad-reader-that-misses-a-wrap-refreshes-at-the-current-frame
  (let [service (pads/manager)
        model (assoc-in (rig) [:registry :effects :ember :outputs :dimmer]
                        (fx/saw {:period {:ms 2000} :phase 0.25 :clock :absolute}))
        before (at model 0)
        after (at model 1600)]
    (is (= [0.25 0.0 0.0] (:ember (pads/present! service :grid before main))))
    (dotimes [_ 8] (pads/govern! service 24 25))
    ;; A chained window would start at 125 ms, although the saw reset at 1500 ms.
    (let [pad (:ember (pads/present! service :grid after main))
          diagnostic (pads/diagnostics service)]
      (is (< (abs (- 0.05 (first pad))) 1.0e-9))
      (is (= 2 (get-in diagnostic [:frame :spent])))
      (is (= pad (:ember (pads/present! service :push after main))))
      (is (= (:totals diagnostic) (:totals (pads/diagnostics service)))))))

(deftest pad-wraps-follow-the-scalar-oscillator-at-floating-point-boundaries
  ;; At 2050 ms the negative phase is still just left of the second wrap.
  ;; A large phase may round onto the right side before the nominal edge.
  (doseq [[phase times] [[-0.025 [25 50 2025 2050 2075]]
                         [100000000.25 [125 1475 1500 1525]]]]
    (let [service (pads/manager)
          model (assoc-in (rig) [:registry :effects :ember :outputs :dimmer]
                          (fx/saw {:period {:ms 2000} :phase phase :clock :absolute}))]
      (pads/present! service :grid (at model 0) main)
      (doseq [t times]
        (dotimes [_ 8] (pads/govern! service 24 25))
        (let [cycles (+ (/ t 2000.0) phase)
              expected (- cycles (Math/floor cycles))
              red (first (:ember (pads/present! service :grid (at model t) main)))]
          (is (< (abs (- expected red)) 5.0e-8) (str "phase " phase ", time " t)))))))

(deftest pressure-relief-accounts-for-the-predictions-needed-at-wraps
  (let [service (pads/manager {:samples-per-frame 6})
        ids (mapv #(keyword (str "saw-" %)) (range 21))
        cue (get-in (rig) [:registry :cues :ember])
        model (-> (rig)
                  (assoc-in [:registry :effects :ember :outputs :dimmer] (fx/saw {:period {:ms 125}}))
                  (assoc-in [:registry :cues] (into {} (map (fn [id] [id (assoc cue :id id)])) ids))
                  (assoc-in [:pages :main :cells]
                            (into {} (map-indexed (fn [i id] [[(mod i 6) (quot i 6)] id])) ids)))
        rows (mapv (fn [i]
                     (let [query [pads/query-id :main [0 0] (if (< i 100) 4 2)]
                           snapshot (at model (* 25 i))
                           studio (pads/present! service :studio snapshot query)
                           push (pads/present! service :push snapshot query)
                           diagnostics (pads/diagnostics service)]
                       {:level (:level diagnostics) :count (count studio) :shared? (= studio push)
                        :spent (get-in diagnostics [:frame :spent])
                        :deferred (get-in diagnostics [:frame :deferred])}))
                   (range 250))
        steady (subvec rows 50 100)
        reduced (subvec rows 200)]
    (is (every? :shared? rows))
    (is (every? #(<= (:spent %) 7) rows) "the final two-prediction refresh may use the existing one-sample overrun")
    (is (every? #(= (count ids) (:count %)) steady))
    (is (every? #(= 1 (:level %)) steady) "the faster level would keep postponing wrap refreshes")
    (is (every? #(zero? (:deferred %)) steady))
    (is (every? #(= 12 (:count %)) reduced))
    (is (every? #(zero? (:level %)) reduced) "12 enabled previews fit the faster level again")))

(deftest pad-readers-leave-show-state-and-lighting-output-unchanged
  ;; A guard against readers feeding back into the show, not deadline
  ;; evidence: tick! is synchronous here and govern! never reads the pad level.
  (let [model (bench/command (paged/paged-model {:terms 1}) :launch {:op :cue/launch :cue-id (paged/cue-id 0 0)})
        model (assoc-in model [:transport :bpm] 180.0)
        start #(show/create-runtime {:model model :workspace-options nil :batch? false})
        observed (start) alone (start)
        service (:cue-pad-previews observed)
        leases [:a :b :c :d]]
    (try
      (let [frames (vec (for [i (range 120)]
                          (let [t (* 25 i)]
                            (show/tick! observed t)
                            (show/tick! alone t)
                            (let [snapshot @(:state observed)]
                              (doseq [[lease page] (map vector leases (range))]
                                (pads/present! service lease snapshot (paged/studio-query page)))
                              {:observed (:output snapshot) :alone (:output @(:state alone))
                               :frame (get-in snapshot [:model :frame-number])
                               :alone-frame (get-in @(:state alone) [:model :frame-number])}))))]
        (is (<= 2 (:level (pads/status service))) "four full pages at 180 BPM raise the pad level")
        (is (every? #(= (:frame %) (:alone-frame %)) frames))
        (is (every? #(= (get-in % [:observed :values]) (get-in % [:alone :values])) frames)
            "lighting output is identical with or without pad readers"))
      (testing "the pad level is kept apart from the owner's frame-cost level and defer gate"
        ;; A manager no show ticks, so wall-clock frame cost plays no part.
        (let [pads-only (pads/manager)]
          (run-readers pads-only model {:frames 120 :bpm-fn (constantly 180.0) :playing-fn (constantly true)
                                        :readers (map vector leases (range))})
          (is (<= 2 (:level (pads/status pads-only))))
          (is (zero? (:level @(:governor pads-only))) "the owner's frame-cost level stays where frame cost put it")
          (is (false? (pads/govern! pads-only 5 25)) "a cheap frame is never deferred, whatever the pad level")
          (doseq [lease leases] (pads/release! pads-only lease))))
      (finally
        (doseq [lease leases] (pads/release! service lease))
        (show/stop! observed) (show/stop! alone)))))

(deftest pad-prediction-reads-the-frame-sample-and-never-samples-stateful-sources
  (let [model (paged/paged-model {:terms 2})
        runtime (show/create-runtime {:model model :workspace-options nil :worker-timeout-ms 10000})
        service (:cue-pad-previews runtime)
        calls (atom {})
        count! (fn [k f] (fn [& args] (swap! calls update k (fnil inc 0)) (apply f args)))
        compile-response response/compile-response]
    (try
      (show/tick! runtime 0)
      (let [launched (show/submit! runtime {:op :cue/launch :cue-id (paged/cue-id 0 0)})]
        (show/tick! runtime 25)
        (is (= :accepted (:status (deref launched 1000 nil)))))
      (with-redefs [response/compile-response (fn [spec]
                                               (swap! calls update :response-compiles (fnil inc 0))
                                               (compile-response spec))
                    sources/sample (count! :source-samples sources/sample)
                    modulation/advance (count! :controller-advances modulation/advance)]
        (doseq [i (range 2 14)]
          (show/tick! runtime (* 25 i))
          (reset! calls {})
          (let [snapshot @(:state runtime)
                instance (val (first (get-in snapshot [:model :instances])))]
            ;; The Studio stream reads the instance first, then both pad readers.
            (waveforms/effective-params snapshot instance)
            (pads/observe! service :studio snapshot (paged/studio-query 0))
            (pads/present! service :push snapshot (paged/studio-query 1))
            (is (<= (get @calls :response-compiles 0) 1) "the response chain resolves at most once for the frame")
            (is (nil? (:source-samples @calls)) "no waveform source is sampled again")
            (is (nil? (:controller-advances @calls)) "no controller advances"))))
      (finally
        (pads/release! service :studio) (pads/release! service :push)
        (show/stop! runtime)))))

(deftest pad-faults-say-what-failed-instead-of-showing-a-colour
  (let [service (pads/manager) model (rig) broken? (atom true) counts (atom {})
        compile-effect compiler/compile-effect
        observe (fn [m t] (pads/observe! service :grid (at m t) main))]
    (testing "a plan that does not compile"
      (let [result (observe (assoc-in model [:registry :effects :ember :outputs :dimmer] {:op :bad}) 0)]
        (is (nil? (get-in result [:colors :ember])))
        (is (= {:stage :plan :message "Invalid effect expression"} (get-in result [:faults :ember])))))
    (testing "a prediction that throws retries once per keyframe interval, then recovers"
      (with-redefs [compiler/compile-effect
                    (fn [& args]
                      (let [step (apply compile-effect args)]
                        (fn [context]
                          (swap! counts update :ember (fnil inc 0))
                          (if @broken? (throw (ex-info "sampler exploded" {})) (step context)))))]
        (let [m (assoc-in model [:registry :effects :ember :outputs :color] (demo/constant [0 1 0]))
              results (mapv #(observe m %) [0 25 50 75 100])]
          (is (every? #(= {:stage :sample :message "sampler exploded"} (get-in % [:faults :ember])) results))
          (is (every? #(nil? (get-in % [:colors :ember])) results))
          (is (= 1 (:ember @counts)) "a faulted cue does not retry every frame")
          (is (= {:stage :sample :message "sampler exploded"} (get-in (pads/diagnostics service) [:faults :ember])))
          (reset! broken? false)
          (let [recovered (observe m 130)]
            (is (some? (get-in recovered [:colors :ember])))
            (is (nil? (:faults recovered)))))))
    (testing "a retry that misses the budget keeps its fault and waits behind healthy cues"
      (let [tight (pads/manager {:samples-per-frame 1})
            ember-only [pads/query-id :main [0 0] 1]
            both [pads/query-id :main [0 0] 4]]
        (reset! broken? true)
        (with-redefs [compiler/compile-effect
                      (fn [& args]
                        (let [step (apply compile-effect args)]
                          (fn [context]
                            (if (and @broken? (= :ember (get-in context [:instance :cue-id])))
                              (throw (ex-info "sampler exploded" {}))
                              (step context)))))]
          (is (= :sample (get-in (pads/observe! tight :grid (at model 0) ember-only) [:faults :ember :stage])))
          (let [result (pads/observe! tight :grid (at model 130) both)]
            (is (= {:spent 2 :deferred 1 :dropped 0} (:frame (pads/diagnostics tight)))
                "the newly shown cue goes first; the due retry waits")
            (is (some? (get-in result [:colors :merlot])))
            (is (= :sample (get-in result [:faults :ember :stage])) "the notice does not flicker off"))
          (testing "repeated failures back off"
            (let [counted (atom 0) service (pads/manager)]
              (with-redefs [compiler/compile-effect
                            (fn [& args]
                              (let [step (apply compile-effect args)]
                                (fn [context] (swap! counted inc) (throw (ex-info "always" {})) (step context))))]
                (doseq [t (range 0 1000 25)] (pads/observe! service :grid (at model t) ember-only))
                ;; Retries at 0, 125, 375 and 875 ms: 125, 250 and 500 ms apart.
                (is (= 4 @counted))))))))
    (testing "an instance whose parameters cannot resolve"
      (let [running (bench/command model :launch {:op :cue/launch :cue-id :ember})]
        (with-redefs [waveforms/effective-params (fn [_ _] (throw (IllegalStateException. "response chain failed")))]
          (is (= {:stage :parameters :message "response chain failed"}
                 (get-in (pads/observe! (pads/manager) :grid (at running 0) main) [:faults :ember]))))))
    (testing "a refused lease"
      (let [crowded (pads/manager)]
        (doseq [lease (range 64)] (pads/present! crowded lease (at model 0) main))
        (is (= {:colors {} :fault {:stage :lease :message "Visible cue preview limit reached"}}
               (pads/observe! crowded :one-too-many (at model 0) main)))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"limit reached"
                              (pads/present! crowded :one-too-many (at model 0) main)))))))

(deftest studio-reads-colours-and-faults-through-its-query-surface
  (let [service (pads/manager)
        model (assoc-in (rig) [:registry :effects :merlot :outputs :dimmer] {:op :bad})
        source (at model 0)
        store (queries/create (constantly nil) (fn []) {pads/query-id (pads/studio-surface service)})
        query [pads/query-id :main [0 0] 4]
        lease (get (queries/reconcile! store source #{query}) query)
        {:keys [value]} (queries/read-result store lease source)]
    (is (identical? (:lock service) (:sample-group ((pads/studio-surface service) query)))
        "Every pad lease of a service samples in one group, one at a time and in frame order (#906)")
    (is (= [0.0 0.0 0.0] (get-in value [:colors :ember])))
    (is (= {:merlot {:stage :plan :message "Invalid effect expression"}} (:faults value)))
    (queries/reconcile! store source #{})
    (is (zero? (:clients (pads/status service))))
    (is (empty? @(:cache service)))))

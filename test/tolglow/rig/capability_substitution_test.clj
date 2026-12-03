(ns tolglow.rig.capability-substitution-test
  (:require [afterglow.control.model :as control]
            [afterglow.render.frame :as render]
            [afterglow.runtime.replay :as replay]
            [clojure.test :refer [deftest is testing]]
            [tolglow.compiler :as compiler]
            [tolglow.demo :as demo]
            [tolglow.effects :as fx]
            [tolglow.effects.authoring :as authoring]
            [tolglow.lighting-budget :as budget]
            [tolglow.persistence :as persistence]
            [tolglow.rig.capability-rules :as rules]
            [tolglow.rig.capability-substitution :as substitution]
            [tolglow.rig.pixel-layout :as layouts]
            [tolglow.show :as show]
            [tolglow.showcase :as showcase-show]
            [tolglow.showcase.rig :as showcase]
            [tolglow.studio.web :as web]
            [tolglow.transit :as transit]
            [tolglow.venues.gig-2023 :as gig])
  (:import [java.io ByteArrayInputStream]))

(def source-head (assoc (first (demo/fixtures)) :zoom-range-deg [10 50]))

(def target-mover
  (assoc (first (demo/fixtures)) :id :target :zoom-range-deg [52 20]
         :calibration {:pan {:min-deg -15 :max-deg 15} :tilt {:min-deg -25 :max-deg 25}}))

(def fixed-par (first (filter #(= :wash-1 (:id %)) (showcase/fixtures))))

(def cue {:id :zoom-cue :effect-id :zoom-effect :effect-version 1 :version 1})

(defn- effect [zoom & layers]
  (apply fx/effect :zoom-effect {} (fx/color [0.8 0.1 0.0]) (fx/zoom zoom) layers))

(defn- target-model [head]
  (assoc (control/new-show {:show-id :zoom-show}) :rig {:fixtures [head]}))

(defn- propose [model definition]
  (substitution/zoom-candidates model {:source-head source-head
                                      :target-id (get-in model [:rig :fixtures 0 :id])
                                      :effect definition :cue cue}))

(defn- accepted! [runtime tick type payload]
  (let [receipt (show/submit! runtime type payload)]
    (show/tick! runtime tick)
    (let [ack (deref receipt 1000 {:status :timeout})]
      (is (= :accepted (:status ack)) (pr-str ack)))))

(defn- capture-cue-output [model effects-and-cues]
  (let [commands (mapcat (fn [[definition cue]]
                           [[:definition {:kind :effects :definition definition}]
                            [:command {:op :cue/put :cue cue}]
                            [:command {:op :cue/launch :cue-id (:id cue)}]])
                         effects-and-cues)
        packets (atom nil)
        rt (show/create-runtime {:model model :recovery false :worker-timeout-ms 10000
                                 :sink {:send! (fn [universes _] (reset! packets universes))}})]
    (try
      (doseq [[tick [type payload]] (map-indexed vector commands)]
        (accepted! rt tick type payload))
      (show/tick! rt (count commands))
      (let [{:keys [id universe address channels]} (get-in model [:rig :fixtures 0])
            ^bytes packet (get @packets universe)
            native-values (get-in (show/snapshot rt) [:output :values id])]
        {:channels (into {} (keep (fn [[attribute offset]]
                                    (when (integer? offset)
                                      [attribute (bit-and 255 (aget packet (- (+ address offset) 2)))])))
                         channels)
         :aim (:aim native-values)
         :packet (vec packet)})
      (finally (show/stop! rt)))))

(defn- capture-cues [model effects-and-cues]
  (:channels (capture-cue-output model effects-and-cues)))

(defn- capture [model definition cue]
  (capture-cues model [[definition cue]]))

(deftest regular-strobe-endpoints-translate-through-the-capability-table
  (let [source (some #(when (= :wash-5 (:id %)) %) (get-in (gig/model) [:rig :fixtures]))
        target {:id :rgb-par :fixture-type-id :rgb-par-type :universe 1 :address 1
                :channels {:dimmer 1 :red 2 :green 3 :blue 4}}
        model (target-model target)
        cue {:id :translated-strobe :effect-id :translated-strobe :version 1
             :selector {:fixture-ids [:wash-5]}}
        build (fn [strobe]
                (fx/effect :translated-strobe {:targets [:wash-5]}
                           (fx/color [1.0 0.25 0.0]) (fx/intensity 0.6)
                           (fx/output :strobe strobe)))
        request {:attribute :strobe :source-head source :target-id :rgb-par :cue cue}
        propose (fn [strobe] (substitution/candidates model (assoc request :effect (build strobe))))]
    (doseq [[byte rate] [[11 1.0] [250 30.0]]]
      (let [{:keys [default candidates] :as result} (propose (/ byte 255.0))
            {:keys [effect cue report predicted-look]} (first candidates)]
        (is (= :dimmer-pulse default) (pr-str (dissoc result :candidates)))
        (is (= [{:source-byte byte :source-attribute :strobe :requested-rate-hz rate
                 :target-ids [:rgb-par] :pulse-rate-hz rate :pulse-duty 0.5 :duty-approximated? true
                 :delivery {:status :unknown-frame-rate}}]
               report))
        (is (= #{:dimmer :color} (set (map :attribute (:outputs effect)))))
        (is (= {:fixture-ids [:rgb-par]} (:selector cue)))
        (is (= [1.0 0.25 0.0] (get-in predicted-look [:rgb-par :color])))
        (is (= {:dimmer 153 :red 255 :green 64 :blue 0} (capture model effect cue)))))
    (doseq [byte [0 6 153 255]]
      (is (= :source-strobe-rate-unavailable (:reason (propose (/ byte 255.0))))))
    (let [fast (substitution/candidates model (assoc request :target-frame-rate 40
                                                    :effect (build (/ 250.0 255.0))))
          rejected (first (:rejected fast))]
      (is (nil? (:default fast)))
      (is (= :insufficient-frame-rate (:reason rejected)))
      (is (= {:status :insufficient-frame-rate :frame-rate 40 :max-distinct-pulses-hz 20.0}
             (get-in rejected [:report 0 :delivery]))))
    (is (= :unsupported-strobe-write
           (:reason (propose (fx/pulse {:period {:beats 1}})))))
    (let [hypothetical-cameo (assoc-in target [:channels :strobe] 5)]
      (is (= :incompatible-strobe-targets
             (:reason (substitution/candidates (target-model hypothetical-cameo)
                                               (assoc request :effect (build (/ 250.0 255.0))))))))))

(defn- predicted-bytes [look attributes]
  (into {} (map (fn [attribute]
                  [attribute (Math/round (* 255.0 (double (get-in look [:channels attribute]))))]))
        attributes))

(def ^:private wash-ids [:wash-5 :wash-6 :wash-7])

(def ^:private moving-id :moving-mini-4)

(def ^:private motion-cue
  {:id :travel :version 1 :effect-id :travel-motion :effect-version 1
   :selector {:fixture-ids [moving-id]}})

(defn- motion-effect [start-x end-x]
  (fx/effect :travel-motion {:targets [moving-id]}
             (fx/color [1.0 0.25 0.0]) (fx/intensity 0.6)
             (substitution/linear-aim-sweep start-x end-x 0.42 -2.0 2)))

(defn- motion-request [source definition]
  {:source-head source :target-ids wash-ids :receiver-id :stage
   :attribute :aim :effect definition :cue motion-cue})

(defn- accepted-from-studio! [runtime tick type payload]
  (let [app (web/app {:snapshot! (fn [_] (show/snapshot runtime))
                      :heartbeat! (constantly nil)
                      :submit! (fn [operation data]
                                 (let [reply (show/submit! runtime operation data)]
                                   (show/tick! runtime tick)
                                   reply))})
        uri (if (= :definition type) "/api/definition" "/api/command")
        data (if (= :definition type)
               {:kind (:kind payload) :source (pr-str (:definition payload))}
               payload)
        encoding "application/transit+json"
        body (ByteArrayInputStream. (.getBytes ^String (transit/encode data) "UTF-8"))
        result (app {:request-method :post :uri uri :body body
                     :headers {"host" "localhost" "accept" encoding "content-type" encoding}})]
    (is (= 200 (:status result)) (pr-str (transit/decode (:body result))))
    (is (= :accepted (:status (transit/decode (:body result)))))))

(defn- varied-tempo-capture
  ([model bpm launches] (varied-tempo-capture model bpm launches [0 1 2]))
  ([model bpm launches elapsed-beats]
   (let [packets (atom nil)
         runtime (show/create-runtime {:model model :sink {:send! (fn [universes _] (reset! packets universes))}
                                       :worker-timeout-ms 10000 :recovery false})
         launch-times (mapv (fn [i launch] (:launch-ms launch (+ 3 (* 10 i)))) (range) launches)]
     (try
       (accepted! runtime 0 :command {:op :transport/set :transport {:bpm bpm :playing? true}})
       (doseq [[launch-ms {:keys [effect cue studio?]}] (map vector launch-times launches)
               [delta type payload] [[-2 :definition {:kind :effects :definition effect}]
                                     (if studio?
                                       [-1 :definition {:kind :cues :definition cue}]
                                       [-1 :command {:op :cue/put :cue cue}])
                                     [0 :command {:op :cue/launch :cue-id (:id cue)}]]]
         ((if studio? accepted-from-studio! accepted!) runtime (+ launch-ms delta) type payload))
       (mapv (fn [beat]
               (show/tick! runtime (+ (peek launch-times) (* beat (/ 60000.0 bpm))))
               (let [snapshot (show/snapshot runtime)
                     raw @packets
                     ^bytes universe (get raw 1)
                     bytes-by-universe (update-vals raw #(mapv (fn [value] (bit-and 255 value)) %))
                     output (get-in snapshot [:output :values])]
                 {:packet (get bytes-by-universe 1)
                  :packets bytes-by-universe
                  :beat (get-in snapshot [:transport :beat])
                  :instance-cues (into #{} (map :cue-id) (:instances snapshot))
                  :aim (get-in output [moving-id :aim])
                  :movement (mapv #(bit-and 255 (aget universe (dec %))) [142 143 144 145])
                  :dimmers (mapv #(bit-and 255 (aget universe (dec %))) [329 336 343])
                  :red (mapv #(bit-and 255 (aget universe (dec %))) [332 339 346])}))
             elapsed-beats)
       (finally (show/stop! runtime))))))

(deftest strobe-substitution-preserves-authored-envelope-targets
  (let [source-model (gig/model)
        source (some #(when (= :wash-5 (:id %)) %) (get-in source-model [:rig :fixtures]))
        target {:id :rgb-par :fixture-type-id :rgb-par-type :universe 1 :address 1
                :channels {:dimmer 1 :red 2 :green 3 :blue 4}}
        model (target-model target)
        cue {:id :strobe :effect-id :strobe :version 1 :selector {:fixture-ids [:wash-5]}}
        effect (fx/effect :strobe {:targets [:wash-5]}
                          (fx/color [1 0 0]) (fx/intensity 0.6) (fx/output :strobe (/ 11.0 255)))
        request {:attribute :strobe :source-head source :target-id :rgb-par :target-frame-rate 40
                 :effect effect :cue cue}
        propose #(substitution/candidates model %)
        packet-rows (fn [capture-model launch indices]
                      (mapv (fn [{:keys [packet]}] (mapv packet indices))
                            (varied-tempo-capture capture-model 120 [launch] [0 0.1 0.2 0.3 0.4 1 2])))
        attack {:ms 200}
        modulated (assoc-in request [:effect :envelope] {:attack attack :attributes [:strobe]})]
    (testing "a constant expression can still be a varying physical shutter write"
      (is (= [[0] [3] [6] [8] [11] [11] [11]] (packet-rows source-model modulated [329])))
      (is (= {:reason :unsupported-strobe-write :default nil :candidates []}
             (select-keys (propose modulated) [:reason :default :candidates]))))
    (testing "an incomplete source band returns a refusal"
      (let [malformed (assoc-in request [:source-head :channels :strobe :functions]
                                [{:start nil :end 11 :type :strobe :hz [1 1]}])]
        (is (= :source-strobe-profile-unavailable (:reason (propose malformed))))))
    (testing "the source's dimmer and color still follow their attack"
      (let [authored (assoc-in request [:effect :envelope] {:attack attack :attributes [:dimmer :color]})
            translated (first (:candidates (propose authored)))]
        (is (= [[0 0 11] [38 64 11] [77 128 11] [115 191 11] [153 255 11] [153 255 11] [153 255 11]]
               (packet-rows source-model authored [328 331 329])))
        (is (= [[0 0] [38 64] [77 128] [115 191] [153 255] [0 255] [153 255]]
               (packet-rows model translated [0 1])))))
    (testing "an envelope targeting an absent source dimmer does not scale the new gate"
      (let [authored (-> request
                         (update-in [:effect :outputs] #(filterv (fn [entry] (not= :dimmer (:attribute entry))) %))
                         (assoc-in [:effect :envelope] {:attack attack}))
            translated (first (:candidates (propose authored)))]
        (is (= (vec (repeat 7 [255 11])) (packet-rows source-model authored [328 329])))
        (is (= [[255] [255] [255] [255] [255] [0] [255]] (packet-rows model translated [0])))))))

(deftest strobe-substitution-preserves-hdr-dimmer-drive
  (let [target {:id :rgb-par :fixture-type-id :rgb-par-type :universe 1 :address 1
                :channels {:dimmer 1 :red 2 :green 3 :blue 4}}
        source (-> target (assoc :id :rgb-strobe :fixture-type-id :rgb-strobe-type)
                   (assoc-in [:channels :strobe]
                             {:offset 5 :functions [{:start 11 :end 11 :type :strobe :hz [1 1]}]}))
        hdr {:enabled? true :gain 1.0 :white-mix 1.0}
        source-model (assoc-in (target-model source) [:settings :hdr] hdr)
        model (assoc-in (target-model target) [:settings :hdr] hdr)
        cue {:id :strobe :effect-id :strobe :version 1 :selector {:fixture-ids [:rgb-strobe]}}
        effect (fx/effect :strobe {:targets [:rgb-strobe]}
                          (fx/color [1 0 0]) (fx/output :dimmer 1.25) (fx/output :strobe (/ 11.0 255)))
        request {:attribute :strobe :source-head source :target-id :rgb-par :target-frame-rate 40
                 :effect effect :cue cue}
        result (substitution/candidates model request)
        translated (first (:candidates result))]
    (is (= :dimmer-pulse (:default result)) (pr-str (dissoc result :candidates)))
    (when translated
      (let [source-packets (mapv :packet (varied-tempo-capture source-model 120 [request] [0 1 2]))
            target-packets (mapv :packet (varied-tempo-capture model 120 [translated] [0 1 2]))
            source-rgbd (subvec (first source-packets) 0 4)
            target-rgbd (mapv #(subvec % 0 4) target-packets)
            channels [:dimmer :red :green :blue]]
        (is (every? #(= 11 (nth % 4)) source-packets))
        (is (pos? (nth source-rgbd 2)) (pr-str source-rgbd))
        (is (= [source-rgbd [0 255 0 0] source-rgbd] target-rgbd))
        (is (= (zipmap channels source-rgbd)
               (predicted-bytes (get-in translated [:predicted-look :rgb-par]) channels)))))
    (testing "the destination budget still limits the HDR high phase"
      (let [capped (assoc-in model [:settings :lighting-budget]
                            (budget/settings {:enabled? true :global {:limit 0.0}}))
            {:keys [effect cue predicted-look]} (first (:candidates (substitution/candidates capped request)))]
        (is (= [0.0 0.0 0.0] (get-in predicted-look [:rgb-par :emitted-color])))
        (is (= 0 (:dimmer (capture capped effect cue))))))))

(deftest travel-to-level-preserves-the-gig-sweep-on-the-beat
  (let [model (gig/model)
        source (some #(when (= moving-id (:id %)) %) (get-in model [:rig :fixtures]))
        definition (motion-effect 0.6 3.0)
        request (motion-request source definition)
        result (substitution/candidates model request)
        [travel static drop] (:candidates result)
        preceding {:effect (fx/effect :blue-look {:targets wash-ids} (fx/color [0 0 1]) (fx/intensity 0.1))
                   :cue {:id :look :version 1 :effect-id :blue-look :effect-version 1
                         :selector {:fixture-ids wash-ids}}}
        expected [[153 143 113] [143 153 143] [113 143 153]]]
    (is (= :travel-to-level (:default result)) (pr-str (dissoc result :candidates)))
    (is (= [:travel-to-level :static :drop] (mapv :id (:candidates result))))
    (is (= [{:reason :motion-needs-travel-gradient :id :travel-to-colour}] (:rejected result)))
    (doseq [candidate [travel static drop]]
      (is (= (set wash-ids) (set (keys (:predicted-look candidate))))))
    (is (= [0.0 0.0 0.0] (get-in drop [:predicted-look :wash-5 :emitted-color])))
    (is (= {:id :drop :operation :omit-cue} (dissoc drop :predicted-look)))
    (when travel
      (doseq [bpm [60 120]]
        (testing (str bpm " BPM")
          (let [source-samples (varied-tempo-capture model bpm [{:effect definition :cue motion-cue}])
                travel-samples (varied-tempo-capture model bpm [travel])
                static-samples (varied-tempo-capture model bpm [static])
                untouched (varied-tempo-capture model bpm [preceding])
                dropped (varied-tempo-capture model bpm (cond-> [preceding] (:cue drop) (conj drop)))]
            (is (every? #(render/aim-reachable? source (:aim %)) source-samples))
            (is (= 3 (count (distinct (map :movement source-samples)))))
            (is (every? #(< (abs %) 1.0e-8)
                        (map - [0.6 1.8 3.0] (map (comp first :aim) source-samples))))
            (is (every? #{[0 0 0]} (map :red source-samples)))
            (is (= expected (mapv :dimmers travel-samples)))
            (is (every? #{[255 255 255]} (map :red travel-samples)))
            (is (every? #{[153 153 153]} (map :dimmers static-samples)))
            (is (= [26 26 26] (:dimmers (first untouched))))
            (is (= (mapv :packet untouched) (mapv :packet dropped)))))))
    (testing "A committed REPL preference is used by the same candidate entry point"
      (let [runtime (show/create-runtime {:model model :recovery false})
            pair [(:fixture-type-id source) :cameo-thunder-wash-600-rgbw]
            row {:fixture-pair pair :attribute :aim :order [:static :travel-to-level :drop :travel-to-colour]}]
        (try
          (accepted! runtime 1 :settings {:scope rules/settings-scope :values row})
          (let [committed (:model (show/export-show runtime))]
            (is (= (:order row) (get-in committed [:settings rules/settings-scope :overrides pair :aim])))
            (is (= :static (:default (substitution/candidates committed request))))
            (is (= committed (:model (show/export-show runtime))))
            (is (= :travel-to-level (:default (substitution/candidates model request)))))
          (finally (show/stop! runtime)))))))

(deftest unsupported-or-unreachable-motion-preserves-the-authored-aim
  (let [model (gig/model)
        source (some #(when (= moving-id (:id %)) %) (get-in model [:rig :fixtures]))
        definition (motion-effect 0.6 3.0)
        request (motion-request source definition)
        narrow-tilt (assoc-in source [:calibration :tilt] {:min-deg 0 :max-deg 10})
        extreme-tilt (-> source (assoc :position [1.8 0 -4])
                         (assoc-in [:calibration :tilt] {:min-deg 0 :max-deg 11}))
        rejected (substitution/candidates model (assoc request :source-head narrow-tilt))]
    (is (= :static (:default rejected)))
    (is (= {:id :travel-to-level :reason :source-aim-unreachable :aim-point [0.6 0.42 -2.0]}
           (first (:rejected rejected))))
    (is (= (substitution/linear-aim-sweep 0.6 3.0 0.42 -2.0 2) (last (:outputs definition))))
    (is (every? #(render/aim-reachable? extreme-tilt %) [[0.6 0.42 -2.0] [3.0 0.42 -2.0]]))
    (is (= {:id :travel-to-level :reason :source-aim-unreachable :aim-point [1.8 0.42 -2.0]}
           (first (:rejected (substitution/candidates model (assoc request :source-head extreme-tilt))))))
    (is (= :motion-needs-receiver-spots
           (get-in (substitution/candidates model (assoc request :receiver-id :floor)) [:rejected 0 :reason])))
    (is (= :incompatible-motion-targets
           (:reason (substitution/candidates model (assoc request :target-ids [:wash-5 :moving-1])))))
    (is (= :unsupported-motion-selector
           (:reason (substitution/candidates model (assoc-in request [:cue :selector :fixture-ids] [:moving-mini-2])))))
    (is (= :unsupported-aim-path
           (:reason (substitution/candidates model (assoc-in request [:effect :outputs 2 :value]
                                                             (:value (fx/aim [0.6 0.42 -2.0])))))))))

(deftest implicit-role-scope-and-occluded-receivers-are-refused
  (let [model (gig/model)
        source (some #(when (= moving-id (:id %)) %) (get-in model [:rig :fixtures]))
        definition (motion-effect 0.6 3.0)
        broad-effect (dissoc definition :targets)
        broad-cue (dissoc motion-cue :selector)
        request (motion-request source definition)
        broad-request (assoc request :effect broad-effect :cue broad-cue)
        baffle {:id :first-surface :point [0 1.0 -2.0] :normal [0.0 1.0 0.0]
                :u-axis [1.0 0.0 0.0] :size [12.0 2.0]}
        occluded (update-in model [:rig :surfaces] (fnil conj []) baffle)
        result (substitution/candidates occluded request)]
    (is (every? #(= 255 (nth (:packet %) (dec 325)))
                (varied-tempo-capture model 60 [{:effect broad-effect :cue broad-cue}])))
    (is (= :motion-needs-single-source (:reason (substitution/candidates model broad-request))))
    (is (= :travel-to-level
           (:default (substitution/candidates model (assoc broad-request :cue motion-cue)))))
    (is (= :static (:default result)))
    (is (= [:static :drop] (mapv :id (:candidates result))))
    (is (= {:id :travel-to-level :reason :motion-needs-receiver-spots}
           (first (:rejected result))))))

(def ^:private travel-palette
  [{:position 0.0 :color [0.8 0.0 0.0]} {:position 1.0 :color [0.0 0.0 0.8]}])

(defn- colour-motion-request [model]
  (let [source (some #(when (= moving-id (:id %)) %) (get-in model [:rig :fixtures]))
        definition (assoc-in (motion-effect 0.6 3.0) [:params :palette] (fx/parameter travel-palette))]
    (assoc (motion-request source definition) :travel-gradient :palette)))

(defn- captured-rgb [model ids samples]
  (let [fixtures (into {} (map (juxt :id identity)) (get-in model [:rig :fixtures]))]
    (mapv (fn [{:keys [packets]}]
            (mapv (fn [{:keys [address universe channels]}]
                    (mapv #(get-in packets [universe (- (+ address (get channels %)) 2)])
                          [:red :green :blue]))
                  (mapv fixtures ids)))
          samples)))

(deftest travel-to-colour-translates-the-authored-ramp-at-the-original-beats
  (let [model (gig/model)
        request (colour-motion-request model)
        result (substitution/candidates model request)
        [_ colour static] (:candidates result)
        expected [[[102 0 102] [0 0 204] [0 0 204]]
                  [[204 0 0] [102 0 102] [0 0 204]]
                  [[204 0 0] [204 0 0] [102 0 102]]]
        pair [:rgbw-7-12-moving :cameo-thunder-wash-600-rgbw]
        reorder [:travel-to-colour :travel-to-level :static :drop]
        preferred (assoc-in model [:settings rules/settings-scope]
                            (rules/edit-settings nil {:fixture-pair pair :attribute :aim :order reorder}))]
    (is (= [:travel-to-level :travel-to-colour :static :drop] (mapv :id (:candidates result))))
    (is (= :travel-to-level (:default result)))
    (is (= :travel-to-colour (:default (substitution/candidates preferred request))))
    (is (= (set wash-ids) (set (keys (:predicted-look colour)))))
    (is (= 0.6 (get-in colour [:predicted-look :wash-5 :intensity])))
    (doseq [bpm [60 120]]
      (testing (str bpm " BPM")
        (let [samples (varied-tempo-capture model bpm [colour])
              baseline (varied-tempo-capture model bpm [static])]
          (is (= expected (captured-rgb model wash-ids samples)))
          (is (every? #{[153 153 153]} (map :dimmers samples)))
          (is (every? #{[[255 64 0] [255 64 0] [255 64 0]]}
                      (captured-rgb model wash-ids baseline))))))
    (testing "The cue can override the authored palette"
      (let [palette [{:position 0.0 :color [0.0 0.8 0.0]}
                     {:position 1.0 :color [0.0 0.0 0.8]}]
            updated (assoc-in request [:cue :params :palette] palette)
            colour (second (:candidates (substitution/candidates model updated)))]
        (is (= palette (get-in colour [:cue :params :palette])))
        (is (pos? (get-in colour [:predicted-look :wash-5 :color 1] 0.0)))
        (is (= [[0 204 0] [0 204 0] [0 102 102]]
               (peek (captured-rgb model wash-ids (varied-tempo-capture model 120 [colour])))))))))

(deftest colour-only-fixtures-use-the-existing-virtual-dimmer
  (let [model (control/new-show {:show-id :colour-only-room :rig (showcase/rig)})
        ids [:tube-5-head-1 :tube-6-head-1 :tube-7-head-1]
        fixtures (into {} (map (juxt :id identity)) (get-in model [:rig :fixtures]))
        request (-> (colour-motion-request (gig/model))
                    (assoc :target-ids ids)
                    (dissoc :receiver-id))
        result (substitution/candidates model request)
        [colour static] (:candidates result)
        close-ids [:tube-5-head-1 :tube-5-head-2]
        invalid-span (substitution/candidates model (assoc request :target-ids close-ids))
        expected [[[61 0 61] [0 0 122] [0 0 122]]
                  [[122 0 0] [61 0 61] [0 0 122]]
                  [[122 0 0] [122 0 0] [61 0 61]]]]
    (is (every? #(not (contains? (:channels (fixtures %)) :dimmer)) ids))
    (is (= :travel-to-colour (:default result)))
    (is (= [:travel-to-colour :static :drop] (mapv :id (:candidates result))))
    (is (= [{:reason :motion-needs-physical-dimmers :id :travel-to-level}] (:rejected result)))
    (is (= :static (:default invalid-span)))
    (is (= :motion-needs-colour-span (get-in invalid-span [:rejected 1 :reason])))
    (is (= :incompatible-motion-targets
           (:reason (substitution/candidates model (assoc request :target-ids [:blinder-1])))))
    (let [samples (varied-tempo-capture model 120 [colour])
          baseline (varied-tempo-capture model 120 [static])]
      (is (= expected (captured-rgb model ids samples)))
      (is (every? #{[[153 38 0] [153 38 0] [153 38 0]]}
                  (captured-rgb model ids baseline))))))

(def ^:private step-cue {:id :wash-steps :version 1 :effect-id :wash-step-effect :effect-version 1
                         :selector {:fixture-ids wash-ids}})

(def ^:private tube-layout-ids [:tube-5 :tube-6 :tube-7])

(defn- step-levels [ids]
  (map-indexed (fn [i id]
                 (fx/intensity (fx/pulse {:period {:beats 4} :duty 0.25
                                          :phase (- (/ i 4.0)) :high 0.6})
                               {:targets [id]}))
               ids))

(defn- head-step-effect []
  (apply fx/effect :wash-step-effect {:targets wash-ids}
         (fx/color [1.0 0.0 0.0] {:targets wash-ids})
         (step-levels wash-ids)))

(defn- blocks-case []
  (let [source (gig/model)
        destination (showcase-show/model)
        heads (into {} (map (juxt :id identity)) (get-in source [:rig :fixtures]))]
    {:source source
     :destination destination
     :request {:attribute :density :source-heads (mapv heads wash-ids)
               :target-layouts (zipmap wash-ids tube-layout-ids)
               :effect (head-step-effect) :cue step-cue}}))

(defn- layout-heads [model layout-id]
  (into [] (comp (filter #(= layout-id (:pixel-layout-id %))) (map :id)) (get-in model [:rig :fixtures])))

(deftest head-steps-expand-to-complete-pixel-blocks
  (let [{:keys [source destination request]} (blocks-case)
        beats [0.25 0.75 1.25 1.75 2.25 2.75 3.25]
        blocks (mapv (partial layout-heads destination) tube-layout-ids)
        target-ids (into [] cat blocks)
        adjacent (layout-heads destination :tube-4)
        ambient {:effect (fx/effect :adjacent-look {:targets adjacent}
                                    (fx/color [0 0 1]) (fx/intensity 0.5))
                 :cue {:id :adjacent-cue :version 1 :effect-id :adjacent-look :effect-version 1}}
        source-levels [[153 0 0] [153 0 0] [0 153 0] [0 153 0] [0 0 153] [0 0 153] [0 0 0]]
        output (substitution/candidates destination request)]
    (is (= :blocks (:default output)) (pr-str (dissoc output :candidates)))
    (is (= source-levels (mapv :dimmers (varied-tempo-capture source 120 [request] beats))))
    (when-let [{:keys [effect cue report predicted-look] :as proposal} (first (:candidates output))]
      (is (= target-ids (:targets effect)))
      (is (= {:fixture-ids target-ids} (:selector cue)))
      (is (= (cons target-ids blocks) (map :targets (:outputs effect))))
      (is (= (map :value (get-in request [:effect :outputs])) (map :value (:outputs effect))))
      (is (= (set target-ids) (set (keys predicted-look))))
      (is (= (mapv (fn [head layout ids] {:source-id head :target-layout-id layout :target-ids ids})
                   wash-ids tube-layout-ids blocks)
             report))
      (doseq [bpm [60 120]]
        (testing (str bpm " BPM")
          (let [source-samples (varied-tempo-capture source bpm [request] beats)
                target-samples (varied-tempo-capture destination bpm
                                                   [ambient (assoc proposal :launch-ms 3003)]
                                                   beats)]
            (is (= source-levels (mapv :dimmers source-samples)))
            (is (> (:beat (first target-samples)) 3.0))
            (is (every? #{#{:adjacent-cue :wash-steps}} (map :instance-cues target-samples)))
            (is (= (mapv (fn [levels] (into [] (mapcat #(repeat 10 [% 0 0])) levels)) source-levels)
                   (captured-rgb destination target-ids target-samples)))
            (is (every? #{(vec (repeat 10 [0 0 128]))}
                        (captured-rgb destination adjacent target-samples)))))))))

(deftest pixel-blocks-refuse-ambiguous-mappings-and-fixture-dependent-outputs
  (let [{:keys [destination request]} (blocks-case)
        incomplete (update-in destination [:rig :fixtures]
                              (fn [fixtures] (filterv #(not= :tube-5-head-1 (:id %)) fixtures)))]
    (is (= :invalid-block-mapping
           (:reason (substitution/candidates destination
                                                (assoc-in request [:target-layouts :wash-5] :tube-6)))))
    (is (= :incompatible-pixel-layout
           (:reason (substitution/candidates incomplete request))))
    (is (= :unsupported-block-scope
           (:reason (substitution/candidates destination
                                                (assoc-in request [:cue :selector :fixture-ids] [:wash-5])))))
    (is (= :blocks-need-explicit-rgb-outputs
           (:reason (substitution/candidates destination
                                                (update-in request [:effect :outputs 0] dissoc :targets)))))
    (is (= :blocks-need-explicit-rgb-outputs
           (:reason (substitution/candidates destination
                                                (assoc-in request [:effect :outputs 0 :targets] [:wash-4])))))
    (is (= :blocks-need-explicit-rgb-outputs
           (:reason (substitution/candidates destination
                                                (assoc-in request [:effect :outputs 0]
                                                          (fx/output :red 1 {:targets wash-ids}))))))
    (is (= :blocks-need-fixture-independent-outputs
           (:reason (substitution/candidates destination
                                                (assoc-in request [:effect :outputs 1 :value] (fx/position :x))))))))

(deftest pixel-blocks-check-the-compiled-inputs-of-gradient-outputs
  (let [{:keys [destination request]} (blocks-case)
        with-palette (assoc-in request [:effect :params :palette] (fx/parameter travel-palette))
        pick-gradient (fn [position]
                        (substitution/candidates destination
                          (assoc-in with-palette [:effect :outputs 0 :value]
                                    (:value (fx/color (fx/gradient :palette position))))))]
    (is (= :blocks (:default (pick-gradient (fx/saw {:period {:beats 4}})))))
    (is (= :blocks-need-fixture-independent-outputs
           (:reason (pick-gradient (fx/position :x)))))))

(defn- point-sample-case []
  (let [source (showcase-show/model)
        destination (gig/model)
        points (mapv #(nth (layout-heads source %) 4) tube-layout-ids)
        neighbors (mapv #(nth (layout-heads source %) 5) tube-layout-ids)
        scope (into points neighbors)]
    {:source source :destination destination :points points :neighbors neighbors
     :request {:attribute :density :source-rig (:rig source)
               :source-samples (zipmap wash-ids (mapv #(hash-map :layout-id % :pixel-index 4) tube-layout-ids))
               :effect (apply fx/effect :tube-step-effect {:targets scope}
                              (fx/color [1.0 0.0 0.0] {:targets scope})
                              (fx/intensity 0.8 {:targets neighbors}) (step-levels points))
               :cue {:id :sampled-tube-steps :version 1 :effect-id :tube-step-effect :effect-version 1
                     :selector {:fixture-ids scope}}}}))

(deftest explicit-pixel-samples-carry-beat-steps-onto-single-heads
  (let [{:keys [source destination points neighbors request]} (point-sample-case)
        beats [0.25 1.25 2.25 3.25]
        levels [[153 0 0] [0 153 0] [0 0 153] [0 0 0]]
        ambient {:effect (fx/effect :bystander-look {:targets [:wash-4]}
                                    (fx/color [0 0 1]) (fx/intensity 0.5))
                 :cue {:id :bystander :version 1 :effect-id :bystander-look :effect-version 1}}
        result (substitution/candidates destination request)]
    (is (= :sample-point (:default result)) (pr-str (dissoc result :candidates)))
    (when-let [{:keys [effect cue report predicted-look] :as proposal} (first (:candidates result))]
      (is (= wash-ids (:targets effect) (get-in cue [:selector :fixture-ids])))
      (is (= (set wash-ids) (set (keys predicted-look))))
      (is (= (mapv (fn [head layout pixel] {:target-id head :source-layout-id layout
                                            :pixel-index 4 :source-id pixel})
                   wash-ids tube-layout-ids points) report))
      (is (= (:outputs (head-step-effect)) (:outputs effect)))
      (doseq [bpm [60 120]]
        (testing (str bpm " BPM")
          (let [source-samples (varied-tempo-capture source bpm [request] beats)
                oracle (varied-tempo-capture destination bpm
                                              [ambient {:effect (head-step-effect) :cue step-cue :launch-ms 3003}] beats)
                actual (varied-tempo-capture destination bpm [ambient (assoc proposal :launch-ms 3003)] beats)]
            (is (= levels (mapv #(mapv first %) (captured-rgb source points source-samples))))
            (is (= (vec (repeat 4 (vec (repeat 3 [204 0 0]))))
                   (captured-rgb source neighbors source-samples)))
            (is (= levels (mapv :dimmers oracle) (mapv :dimmers actual)))
            (is (= (mapv :packets oracle) (mapv :packets actual)))
            (is (every? #{#{:bystander :sampled-tube-steps}} (map :instance-cues actual)))
            (is (= (vec (repeat 4 [[0 0 255]])) (captured-rgb destination [:wash-4] actual)))))))))

(deftest point-sampling-refuses-missing-points-and-outputs-outside-its-scope
  (let [{:keys [destination points request]} (point-sample-case)
        reason #(:reason (substitution/candidates destination %))]
    (doseq [mapping ["tube-5" {}
                     (assoc-in (:source-samples request) [:wash-5 :pixel-index] -1)
                     (assoc (:source-samples request) :absent {:layout-id :tube-5 :pixel-index 4})]]
      (is (= :invalid-point-sampling (reason (assoc request :source-samples mapping)))))
    (is (= :invalid-point-sampling (reason (assoc request :target-ids [:wash-5 :wash-6 :wash-8]))))
    (doseq [point [{:layout-id :tube-5 :pixel-index 10} {:layout-id :missing :pixel-index 4}]]
      (is (= :incompatible-source-point (reason (assoc-in request [:source-samples :wash-5] point)))))
    (is (= :incompatible-source-point
           (reason (update-in request [:source-rig :fixtures] #(filterv (fn [fixture] (not= (first points) (:id fixture))) %)))))
    (is (= :incompatible-source-point
           (reason (update-in request [:source-rig :fixtures]
                             #(mapv (fn [head] (cond-> head (= (first points) (:id head)) (assoc :pixel-index 3))) %)))))
    (is (= :invalid-effect (reason (assoc-in request [:effect :targets] :all))))
    (is (= :unsupported-point-sample-scope
           (reason (assoc-in request [:cue :selector :fixture-ids] (subvec points 0 2)))))
    (is (= :point-samples-need-explicit-rgb-outputs
           (reason (assoc-in request [:effect :outputs 0 :targets] [:tube-4-head-5]))))
    (is (= :point-samples-need-fixture-independent-outputs
           (reason (assoc-in request [:effect :outputs 2 :value] (fx/position :x)))))))

(def ^:private strip-spec
  {:id :strip :group :strip-pixels :shape :path :color-layout :rgb
   :points [[0 0 0] [3 0 0]] :pixels 4 :universe 9 :address 1})

(def ^:private matrix-spec
  {:id :matrix :group :matrix-pixels :shape :grid :color-layout :grb
   :origin [10 1 4] :row-step [0 0 1] :column-step [1 0 0]
   :columns 4 :rows 3 :serpentine? true :universe 10 :address 31})

(defn- pixel-layout-model [spec]
  (update (gig/model) :rig #(layouts/materialize (assoc % :pixel-layouts [spec]))))

(defn- layout-request [source from to effect selector]
  {:attribute :density :source-rig (:rig source) :source-layout from :target-layout to
   :effect effect :cue {:id :layout-chase-cue :version 1 :effect-id (:id effect)
                        :effect-version (:version effect) :selector selector}})

(deftest strip-steps-fill-matrix-columns-and-return-from-the-middle-row
  (let [strip (pixel-layout-model strip-spec)
        matrix (pixel-layout-model matrix-spec)
        strip-ids (layout-heads strip :strip)
        matrix-ids (layout-heads matrix :matrix)
        ;; Columns in physical wire order, including the reversed middle row.
        wire-columns [0 1 2 3 3 2 1 0 0 1 2 3]
        chases (apply fx/effect :strip-steps {}
                      (fx/color [1 0 0])
                      (map-indexed (fn [col id]
                                     (fx/intensity (fx/pulse {:period {:beats 4} :duty 0.25
                                                              :phase (* -0.25 col) :high 0.6})
                                                   {:targets [id]})) strip-ids))
        authored (assoc (layout-request strip :strip :matrix chases {:group-id :strip-pixels}) :launch-ms 3003)
        extrusion (substitution/candidates matrix authored)
        extruded (first (:candidates extrusion))
        sampling (substitution/candidates strip
                   (merge (select-keys extruded [:effect :cue])
                          {:attribute :density :source-rig (:rig matrix)
                           :source-layout :matrix :target-layout :strip}))
        sampled (first (:candidates sampling))
        ambient {:effect (fx/effect :layout-bystander {:targets [:wash-4]}
                                    (fx/color [0 0 1]) (fx/intensity 0.4))
                 :cue {:id :bystander-cue :version 1 :effect-id :layout-bystander :effect-version 1}}
        beats [0.25 1.25 2.25 3.25 4.25]]
    (is (= :extrude (:default extrusion)) (pr-str (dissoc extrusion :candidates)))
    (is (= :sample-row (:default sampling)) (pr-str (dissoc sampling :candidates)))
    (is (= [7 6 5 4] (mapv (fn [{:keys [source-id]}] (.indexOf matrix-ids source-id)) (:report sampled))))
    (is (= (set matrix-ids) (set (keys (:predicted-look extruded)))))
    (is (= (set strip-ids) (set (keys (:predicted-look sampled)))))
    (when (and extruded sampled)
      (doseq [bpm [60 120]]
        (testing (str bpm " BPM")
          (let [capture (fn [model instance]
                          (varied-tempo-capture model bpm [ambient (assoc instance :launch-ms 3003)] beats))
                source (capture strip authored)
                expanded (capture matrix (assoc extruded :studio? true))
                round-trip (capture strip (assoc sampled :studio? true))
                source-colors (captured-rgb strip strip-ids source)]
            (is (= (mapv (fn [active]
                           (mapv #(if (= active %) [153 0 0] [0 0 0]) (range 4))) [0 1 2 3 0])
                   source-colors))
            (is (= (mapv #(mapv % wire-columns) source-colors)
                   (captured-rgb matrix matrix-ids expanded)))
            (is (true? (= (mapv :packets source) (mapv :packets round-trip)))
                "Round-trip universes carry identical DMX bytes")
            (is (every? #{#{:bystander-cue :layout-chase-cue}} (map :instance-cues expanded)))
            (is (= (vec (repeat 5 [[0 0 255]])) (captured-rgb matrix [:wash-4] expanded)))))))))

(deftest layout-exchange-retains-authored-source-coordinates
  (let [strip (pixel-layout-model strip-spec)
        matrix (pixel-layout-model matrix-spec)
        strip-ids (layout-heads strip :strip)
        matrix-ids (layout-heads matrix :matrix)
        authored (layout-request strip :strip :matrix
                   (fx/effect :stripe {}
                     (fx/color (fx/rgb (fx/divide (fx/position :x) 3)
                                       (fx/saw {:period {:beats 4}}) 0.25)))
                   {:fixture-ids strip-ids})
        decision (substitution/candidates matrix authored)
        proposal (first (:candidates decision))
        changed-pixel (fn [f]
                        (update-in authored [:source-rig :fixtures]
                                   (fn [heads] (mapv #(if (= (strip-ids 2) (:id %)) (f %) %) heads))))
        nil-position (substitution/candidates matrix (changed-pixel #(assoc % :position nil)))
        no-position (substitution/candidates matrix (changed-pixel #(dissoc % :position)))
        invalid-chart (substitution/candidates matrix (changed-pixel #(assoc % :surface-uv [])))
        beats [0.25 1.25 2.25 3.25]]
    (is (= :extrude (:default decision)) (pr-str (dissoc decision :candidates)))
    (is (= :extrude (:default nil-position)))
    (is (= nil-position no-position))
    (is (= {:reason :invalid-source-coordinates :fixture-id (strip-ids 2)}
           (select-keys invalid-chart [:reason :fixture-id])))
    (when proposal
      (let [before (captured-rgb strip strip-ids (varied-tempo-capture strip 120 [authored] beats))
            after (captured-rgb matrix matrix-ids (varied-tempo-capture matrix 120 [proposal] beats))]
        (is (= [0 85 170 255] (mapv first (first before))))
        (is (= (mapv #(mapv % [0 1 2 3 3 2 1 0 0 1 2 3]) before) after))))))

(deftest layout-exchange-refuses-ambiguous-geometry-and-output-scope
  (let [strip (pixel-layout-model strip-spec)
        matrix (pixel-layout-model matrix-spec)
        even (pixel-layout-model (assoc matrix-spec :rows 2))
        width-mismatch (pixel-layout-model (assoc matrix-spec :columns 3))
        red (fx/effect :red {} (fx/color [1 0 0]))
        forward (layout-request strip :strip :matrix red {:group-id :strip-pixels})
        reverse-request (layout-request even :matrix :strip red {:group-id :matrix-pixels})
        decide (fn [model request] (substitution/candidates model request))]
    (is (= :ambiguous-sample-row (:reason (decide strip reverse-request))))
    (is (= :sample-row (:default (decide strip (assoc reverse-request :sample-row 1)))))
    (doseq [row [-1 2 1.5 nil]]
      (is (= :invalid-sample-row (:reason (decide strip (assoc reverse-request :sample-row row))))))
    (is (= [:unroll] (mapv :id (:candidates (decide width-mismatch forward)))))
    (is (= :incompatible-pixel-layout
           (:reason (decide width-mismatch
                            (layout-request (pixel-layout-model (assoc strip-spec :pixels 10))
                                            :strip :matrix red {:group-id :strip-pixels})))))
    (is (= :incompatible-pixel-layout
           (:reason (decide (update-in matrix [:rig :fixtures] pop) forward))))
    (is (= :incompatible-pixel-layout
           (:reason (decide (assoc-in matrix [:rig :pixel-layouts 0 :serpentine?] "false") forward))))
    (is (= :unsupported-layout-scope
           (:reason (decide matrix (assoc-in forward [:cue :selector] {:group-id :missing})))))
    (is (= :unsupported-layout-scope
           (:reason (decide matrix (update forward :cue dissoc :selector)))))
    (is (= :unsupported-layout-scope
           (:reason (decide matrix (assoc-in forward [:effect :outputs 0 :targets] [:wash-4])))))
    (is (= :invalid-layout-mapping
           (:reason (decide matrix (assoc forward :source-samples {})))))
    (is (= :unexpected-sample-row (:reason (decide matrix (assoc forward :sample-row 0)))))
    (is (= (decide matrix forward)
           (decide matrix (update-in forward [:source-rig :fixtures] #(vec (rseq %))))))))

(deftest unroll-samples-the-source-snake-with-live-beats-and-source-position
  (let [strip (pixel-layout-model strip-spec)
        strip-ids (layout-heads strip :strip)
        definition (fx/effect :position-chase {}
                     (fx/color (fx/rgb (fx/divide (fx/position :x) 3)
                                       (fx/saw {:period {:beats 4}}) 0.25)))
        request (layout-request strip :strip :matrix definition {:group-id :strip-pixels})
        ambient {:effect (fx/effect :unroll-bystander {:targets [:wash-4]}
                                    (fx/color [0 0 1]) (fx/intensity 0.4))
                 :cue {:id :unroll-bystander-cue :version 1 :effect-id :unroll-bystander :effect-version 1}}
        beats [0.25 1.25 2.25 3.25 4.25]]
    (doseq [[serpentine? wire-source-indices] [[true [0 0 1 1 1 1 2 2 2 2 3 3]]
                                              [false [0 0 1 1 2 2 1 1 2 2 3 3]]]]
      (let [matrix (pixel-layout-model (assoc matrix-spec :serpentine? serpentine?))
            matrix-ids (layout-heads matrix :matrix)
            result (substitution/candidates matrix request)
            [extruded unrolled] (:candidates result)]
        (is (= [:extrude :unroll] (mapv :id (:candidates result))))
        (is (= :extrude (:default result)))
        (is (= strip-ids (mapv :source-id (:report unrolled))))
        (is (= (set matrix-ids) (set (keys (:predicted-look unrolled)))))
        (when unrolled
          (doseq [bpm [60 120]]
            (let [source (varied-tempo-capture strip bpm [(assoc request :launch-ms 3003)] beats)
                  output (varied-tempo-capture matrix bpm [ambient (assoc unrolled :launch-ms 3003)] beats)
                  reference (captured-rgb strip strip-ids source)]
              (is (= (mapv #(mapv % wire-source-indices) reference) (captured-rgb matrix matrix-ids output)))
              (is (= (vec (repeat 5 [[0 0 255]])) (captured-rgb matrix [:wash-4] output)))
              (is (not= (get-in extruded [:effect :outputs]) (get-in unrolled [:effect :outputs]))))))))))

(defn- axis-chase [groups period]
  (apply fx/effect :axis-chase {}
         (mapcat (fn [[step targets]]
                   (when (seq targets)
                     [(fx/color [1 0 0] {:targets targets})
                      (fx/intensity (fx/pulse {:period {:beats period} :duty (/ 1.0 period)
                                               :phase (- (/ step (double period))) :high 0.6})
                                    {:targets targets})]))
                 (map-indexed vector groups))))


(defn- matrix-slices [spec ids axis]
  (let [rows (mapv (fn [row]
                     (mapv #(ids (layouts/grid-wire-index spec row %)) (range (:columns spec))))
                   (range (:rows spec)))]
    (case axis
      :row rows
      :column (apply mapv vector rows))))


(defn- with-projection-first [model]
  (let [pair [[:pixel-layout :grid] [:pixel-layout :path]]
        builtin (get-in rules/table [:rows :density])
        order (into [:project-dominant-axis] (remove #{:project-dominant-axis}) builtin)]
    (update-in model [:settings rules/settings-scope]
               rules/edit-settings {:fixture-pair pair :attribute :density :order order})))


(deftest a-matrix-chase-projects-its-one-varying-axis-at-the-authored-beats
  (let [beats [0.25 0.999 1.001 1.25 2.25 3.25 4.25]
        bystander {:effect (fx/effect :projection-bystander {:targets [:wash-4]}
                                       (fx/color [0 0 1]) (fx/intensity 0.4))
                   :cue {:id :bystander-cue :version 1 :effect-id :projection-bystander :effect-version 1}}]
    (doseq [serpentine? [false true]
            [axis count expected] [[:column 4 [0 0 1 1 2 3 0]] [:row 3 [0 0 1 1 2 nil 0]]]]
      (testing (str axis " with serpentine wiring " serpentine?)
        (let [spec (assoc matrix-spec :serpentine? serpentine?)
              matrix (pixel-layout-model spec)
              strip (pixel-layout-model (assoc strip-spec :pixels count))
              matrix-ids (layout-heads matrix :matrix)
              strip-ids (layout-heads strip :strip)
              definition (axis-chase (matrix-slices spec matrix-ids axis) 4)
              direct (axis-chase (mapv vector strip-ids) 4)
              request (layout-request matrix :matrix :strip definition {:group-id :matrix-pixels})
              original (substitution/candidates strip request)
              preferred (substitution/candidates (with-projection-first strip) request)
              projection (first (:candidates preferred))
              refs (if (= axis :column) [0 1 2 3] (if serpentine? [0 7 8] [0 4 8]))
              expected-rgb (mapv (fn [active]
                                   (mapv #(if (= % active) [153 0 0] [0 0 0]) (range count)))
                                 expected)]
          (is (= (if (= axis :column) [:sample-row :project-dominant-axis] [:project-dominant-axis])
                 (mapv :id (:candidates original))) (pr-str (dissoc original :candidates)))
          (is (= :project-dominant-axis (:default preferred)))
          (is (= (mapv matrix-ids refs) (mapv :source-id (:report projection))))
          (is (= (repeat count axis) (map :axis (:report projection))))
          (is (= strip-ids (:target-ids preferred)))
          (is (= (set strip-ids) (set (keys (:predicted-look projection)))))
          (is (= strip-ids (get-in projection [:cue :selector :fixture-ids])))
          (when projection
            (doseq [bpm [60 120]]
              (let [capture (fn [model launch]
                              (varied-tempo-capture model bpm
                                                    [bystander (assoc launch :launch-ms 3003)]
                                                    beats))
                    source (capture matrix request)
                    oracle (capture strip (assoc projection :effect direct))
                    projected (capture strip (assoc projection :studio? true))]
                (is (= expected-rgb (captured-rgb matrix (mapv matrix-ids refs) source)))
                (is (= expected-rgb (captured-rgb strip strip-ids projected)))
                (is (= (mapv :packets oracle) (mapv :packets projected)))
                (is (every? #{[[0 0 255]]} (captured-rgb strip [:wash-4] projected)))))))))))


(deftest axis-projection-and-row-sampling-have-independent-eligibility-and-coverage
  (let [spec (assoc matrix-spec :rows 4)
        matrix (pixel-layout-model spec)
        strip (pixel-layout-model strip-spec)
        rows (matrix-slices spec (layout-heads matrix :matrix) :row)
        strip-ids (layout-heads strip :strip)
        definition (axis-chase [[] (rows 1) (rows 2) []] 4)
        request (layout-request matrix :matrix :strip definition {:group-id :matrix-pixels})
        expect (fn [model options accepted rejected targets]
                 (let [result (substitution/candidates model (merge request options))]
                   (is (= accepted (:default result)) (pr-str (dissoc result :candidates)))
                   (is (= targets (:target-ids result)))
                   (is (= rejected (mapv (juxt :id :reason) (:rejected result))))
                   result))
        sparse (subvec strip-ids 1 3)]
    (let [result (expect strip {} :project-dominant-axis [[:sample-row :ambiguous-sample-row]] sparse)]
      (is (= [1 2] (mapv :row (get-in result [:candidates 0 :report]))))
      (is (= (set sparse) (set (keys (get-in result [:candidates 0 :predicted-look]))))))
    (expect strip {:sample-row 0} :project-dominant-axis [[:sample-row :no-layout-sample-output]] sparse)
    (expect strip {:sample-row 1} :sample-row [] strip-ids)
    (expect (with-projection-first strip) {:sample-row 1} :project-dominant-axis [] sparse)
    (doseq [row [-1 4 nil 0.5]]
      (is (= :invalid-sample-row (:reason (substitution/candidates strip (assoc request :sample-row row))))))))


(deftest axis-projection-declines-flat-mixed-and-unrepresentable-patterns
  (let [matrix (pixel-layout-model matrix-spec)
        strip (pixel-layout-model strip-spec)
        matrix-ids (layout-heads matrix :matrix)
        rows (matrix-slices matrix-spec matrix-ids :row)
        columns (matrix-slices matrix-spec matrix-ids :column)
        diagonal (reduce (fn [groups [r c]]
                           (update groups (mod (+ r c) 4) conj (get-in rows [r c])))
                         [[] [] [] []] (for [r (range 3) c (range 4)] [r c]))
        decide (fn [target definition]
                 (substitution/candidates (with-projection-first target)
                                          (layout-request matrix :matrix :strip definition
                                                          {:group-id :matrix-pixels})))
        flat (axis-chase [matrix-ids] 4)
        dark (assoc-in (axis-chase columns 4) [:outputs 1 :value] (:value (fx/intensity 0)))
        black (update (axis-chase columns 4) :outputs
                      #(mapv (fn [entry] (if (= :color (:attribute entry))
                                          (assoc entry :value (:value (fx/color [0 0 0]))) entry)) %))]
    (doseq [definition [flat black
                        (update dark :outputs conj (fx/intensity 0 {:targets matrix-ids}))
                        (axis-chase diagonal 4)]]
      (let [result (decide strip definition)]
        (is (= [:sample-row] (mapv :id (:candidates result))))
        (is (= [{:reason :no-provable-dominant-axis :id :project-dominant-axis}] (:rejected result)))))
    (let [result (decide (pixel-layout-model (assoc strip-spec :pixels 3)) (axis-chase columns 4))]
      (is (= :projection-axis-length-mismatch (:reason result)))
      (is (= [{:reason :projection-axis-length-mismatch :axis :column :id :project-dominant-axis}]
             (:rejected result))))
    (let [definition (axis-chase columns 4)
          stateful (assoc-in definition [:outputs 1 :value]
                             (:value (fx/intensity (fx/pulse {:period {:beats 4}
                                                             :phase-reference :launch}))))]
      (is (= :unsupported-layout-effect (:reason (decide strip stateful)))))))


(deftest saved-density-orders-expand-to-include-layout-options
  (let [builtin (get-in rules/table [:rows :density])]
    (doseq [saved [[:blocks]
                   [:blocks :sample-point]
                   [:sample-point :blocks]
                   [:sample-row :extrude :sample-point :blocks]
                   [:unroll :extrude :blocks :sample-point :sample-row]]]
      (let [pair [:wash :tube]
            value {:schema "xrig-rules/1" :overrides {pair {:density saved}}}
            expanded (into saved (remove (set saved)) builtin)]
        (is (= expanded (get-in (rules/settings value) [:overrides pair :density])))
        (is (empty? (:overrides (rules/edit-settings value {:fixture-pair pair :attribute :density
                                                            :expected-order saved :order nil}))))))))


(deftest the-previous-complete-density-order-can-still-be-submitted
  (let [pair [[:pixel-layout :path] [:pixel-layout :grid]]
        old [:unroll :extrude :blocks :sample-point :sample-row]
        old-saved (conj old :project-dominant-axis)
        changed (into [:project-dominant-axis] old)
        edit {:fixture-pair pair :attribute :density :expected-order nil :order old}
        initial (rules/edit-settings nil edit)
        revised (rules/edit-settings initial (assoc edit :expected-order old :order changed))
        old-reordered [:extrude :unroll :blocks :sample-point :sample-row]
        unconditional (assoc (dissoc edit :expected-order) :order old-reordered)
        middle [:unroll :project-dominant-axis :extrude :blocks :sample-point :sample-row]
        row-first [:sample-row :unroll :extrude :blocks :sample-point]
        current (fn [settings] (get-in settings [:overrides pair :density]))]
    (is (= old-saved (current initial)))
    (is (= changed (current revised)))
    (is (= (conj old-reordered :project-dominant-axis) (current (rules/edit-settings nil unconditional))))
    (is (= (into [:project-dominant-axis] old-reordered)
           (current (rules/edit-settings revised unconditional))))
    (is (= (into [:project-dominant-axis] row-first)
           (current (rules/edit-settings (rules/edit-settings revised (assoc unconditional :order middle))
                                         (assoc unconditional :order row-first)))))
    (is (= (conj row-first :project-dominant-axis)
           (current (rules/edit-settings initial (assoc unconditional :order row-first)))))
    (let [row-then-project [:sample-row :project-dominant-axis :unroll :extrude :blocks :sample-point]
          customized (rules/edit-settings initial (assoc unconditional :order row-then-project))]
      (is (= (conj old-reordered :project-dominant-axis)
             (current (rules/edit-settings customized unconditional)))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"saved order changed"
                          (rules/edit-settings revised (assoc edit :expected-order old))))
    (doseq [partial [(pop old) (assoc old 4 :blocks)]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"exactly once"
                            (rules/edit-settings nil (assoc edit :order partial)))))))


(deftest calibrated-zoom-translates-degrees-in-dmx-order
  (let [definition (effect 0.75)
        model (target-model target-mover)
        proposal (propose model definition)
        {:keys [effect cue report predicted-look]} (first (:candidates proposal))
        authored (capture model definition cue)
        translated (capture model effect cue)]
    (is (= "xrig-rules/1" (:schema proposal)))
    (is (= [:preserve-degrees] (mapv :id (:candidates proposal))))
    (is (= :preserve-degrees (:default proposal)))
    (is (= [{:output-index 1 :requested-deg 40.0 :target-deg 40.0 :saturated? false}] report))
    (is (= 191 (:zoom authored)))
    (is (= 96 (:zoom translated)))
    (is (= 40.0 (:beam-angle-deg predicted-look)))
    (is (= translated (predicted-bytes predicted-look (keys translated))))
    (is (= (dissoc authored :zoom) (dissoc translated :zoom)))))

(deftest saturation-leaves-authored-aim-for-the-renderer-to-report
  (let [aim (fx/aim [100 3.5 -1.5])
        definition (effect 1.0 aim)
        target (assoc target-mover :zoom-range-deg [35 15])
        model (update-in (target-model target) [:rig :fixtures] conj (second (demo/fixtures)))
        {:keys [effect cue report predicted-look]} (first (:candidates (propose model definition)))
        direct (capture-cue-output model [[definition cue]])
        translated (capture-cue-output model [[effect cue]])
        {:keys [pan tilt]} (:channels target)
        movement-offsets (mapv #(- (+ (:address target) %) 2) (into pan tilt))
        movement-bytes (fn [{:keys [packet]}] (mapv #(bit-and 255 (nth packet %)) movement-offsets))
        requested-aim [100.0 3.5 -1.5]]
    (is (= [{:output-index 1 :requested-deg 50.0 :target-deg 35.0 :saturated? true
             :aim-report {:fixture-id (:id target) :aim-point requested-aim :aim-reachable? false}}]
           report))
    (is (= aim (last (:outputs effect))))
    (is (= requested-aim (:aim direct) (:aim translated) (:aim predicted-look)))
    (is (false? (:aim-reachable? predicted-look)))
    (is (= [255 255 128 0] (movement-bytes direct) (movement-bytes translated)))
    (is (= 255 (get-in direct [:channels :zoom])))
    (is (= 0 (get-in translated [:channels :zoom])))
    (is (= 35.0 (:beam-angle-deg predicted-look)))))

(deftest missing-zoom-drops-that-write-and-reports-declared-fixed-angle
  (let [model (target-model fixed-par)
        proposal (propose model (effect 0.75))
        {:keys [effect cue report predicted-look]} (first (:candidates proposal))
        channels [:red :green :blue :white]]
    (is (= :fixed-beam (:default proposal)))
    (is (= [{:output-index 1 :requested-deg 40.0 :target-deg 44 :dropped? true}] report))
    (is (= [:color] (mapv :attribute (:outputs effect))))
    (is (= 44 (:beam-angle-deg predicted-look)))
    (is (= (predicted-bytes predicted-look channels)
           (select-keys (capture model effect cue) channels)))))

(deftest candidates-must-compile-and-be-admitted
  (let [model (target-model fixed-par)]
    (testing "A second effect attribute is still subject to normal capability admission"
      (let [result (propose model (effect 0.75 (fx/aim [1 2 3])))]
        (is (empty? (:candidates result)))
        (is (= :launch-rejected (get-in result [:rejected 0 :reason])))
        (is (= :incapable-target (get-in result [:rejected 0 :ack :code])))))
    (testing "Results without remaining outputs cannot be launched"
      (let [result (propose model (fx/effect :zoom-effect {} (fx/zoom 0.75)))]
        (is (empty? (:candidates result)))
        (is (= :invalid-candidate (get-in result [:rejected 0 :reason])))))
    (testing "This row does not invent an optical calibration or freeze a signal as a constant"
      (is (= :target-zoom-range-unavailable
             (:reason (propose (target-model (dissoc target-mover :zoom-range-deg)) (effect 0.75)))))
      (is (= :unsupported-zoom-write (:reason (propose model (effect (fx/sine {:period {:beats 1}})))))))))

(deftest output-bindings-require-a-block-aware-substitution
  (let [override (assoc (effect 0.25) :blocks {[:outputs :zoom] {:base 0.75 :stages []}})
        shifted (assoc (effect 0.75 (fx/intensity 0.2) (fx/output :white 0.7))
                       :blocks {[:outputs 2] {:base 0.3 :stages []}})]
    (doseq [[head definition] [[target-mover override] [fixed-par shifted]]]
      (is (empty? (compiler/definition-errors :effects definition)))
      (let [result (propose (target-model head) definition)]
        (is (= :output-block-bindings (:reason result)))
        (is (empty? (:candidates result)))))))

(deftest native-layers-that-use-zoom-require-a-layer-aware-substitution
  (let [write {:transforms [{:attribute :zoom :value 0.75}]}
        read-zoom {:transforms [{:attribute :dimmer :value {:op :field :attribute :zoom :default 0.0}}]}
        layer-only (assoc (fx/effect :zoom-effect {} (fx/color [0.8 0.1 0])) :layer write)]
    (doseq [[head definition] [[target-mover (assoc (effect 0.25) :layer write)]
                               [fixed-par (assoc (effect 0.75) :layer read-zoom)]
                               [fixed-par layer-only]]]
      (is (empty? (compiler/definition-errors :effects definition)))
      (let [result (propose (target-model head) definition)]
        (is (= :layer-uses-zoom (:reason result)))
        (is (empty? (:candidates result)))))))

(deftest reactive-zoom-cannot-be-auditioned-without-live-dependencies
  (let [definition (assoc (effect 0.75) :targets [:target]
                          :reactive {:inputs {:signal [:source :live-signal]}})
        result (propose (target-model target-mover) definition)]
    (is (empty? (compiler/definition-errors :effects definition)))
    (is (= :reactive-effect (:reason result)))
    (is (empty? (:candidates result)))))

(deftest audition-leaves-the-live-model-and-following-output-alone
  (let [head target-mover
        values (atom [])
        live (fx/effect :live {} (fx/color [1.0 0.0 0.0])
                        (fx/intensity (fx/sine {:period {:beats 1}})))
        live-cue {:id :live :effect-id :live :version 1}
        model (-> (target-model head)
                  (assoc-in [:registry :effects :live] live)
                  (assoc-in [:registry :cues :live] live-cue))
        run (fn [predict?]
              (let [rt (show/create-runtime {:model model :recovery false :worker-timeout-ms 10000
                                             :sink {:send! (fn [universes _]
                                                             (swap! values conj (vec (get universes 1))))}})]
                (try
                  (let [receipt (show/submit! rt :command {:op :cue/launch :cue-id :live})]
                    (show/tick! rt 0)
                    (is (= :accepted (:status (deref receipt 1000 {})))))
                  (show/tick! rt 125)
                  (when predict?
                    (let [before (:model (show/export-show rt))
                          a (propose before (effect 0.75))
                          b (propose before (effect 0.75))]
                      (is (= :preserve-degrees (:default a)))
                      (is (= a b))
                      (is (= (replay/digest before) (replay/digest (:model (show/export-show rt)))))))
                  (let [at-125 (peek @values)]
                    (show/tick! rt 250)
                    {:at-125 at-125 :at-250 (peek @values)})
                  (finally (show/stop! rt)))))
        baseline (run false)
        auditioned (run true)]
    (is (not= (:at-125 baseline) (:at-250 baseline)) "The live oscillator changes the captured frame")
    (is (= baseline auditioned))))

(deftest standalone-look-uses-the-existing-lighting-budget
  (let [model (assoc-in (target-model target-mover) [:settings :lighting-budget]
                        (budget/settings {:enabled? true :global {:limit 0.0}}))
        {:keys [effect cue predicted-look]} (first (:candidates (propose model (effect 0.75))))
        captured (capture model effect cue)]
    (is (= 0 (:dimmer captured)))
    (is (= 96 (:zoom captured)))
    (is (= [0.0 0.0 0.0] (:emitted-color predicted-look)))
    (is (= captured (predicted-bytes predicted-look (keys captured))))))

(def footprint-order [:preserve-footprint :preserve-degrees :fixed-beam])

(def typed-source (assoc source-head :fixture-type-id :profile-a))

(def typed-target (assoc target-mover :fixture-type-id :profile-b))

(def pair-edit {:fixture-pair [:profile-a :profile-b] :attribute :zoom :order footprint-order})

(defn- footprint-input [definition]
  {:source-head typed-source :target-id (:id typed-target) :effect definition :cue cue
   :normalized-throws [0.6 0.8]})

(defn- footprint-effect []
  (effect 0.75 (fx/aim (update (:position typed-target) 2 + 5.0))))

(defn- settings-message [edit]
  {:scope rules/settings-scope :values edit})

(deftest a-repl-fixture-pair-edit-changes-the-default-and-survives-a-show-save
  (let [model (target-model typed-target)
        rt (show/create-runtime {:model model :recovery false})
        request (footprint-input (footprint-effect))
        propose! #(substitution/zoom-candidates (:model (show/export-show rt)) request)
        other-pair (assoc pair-edit :fixture-pair [:profile-c :profile-b])]
    (try
      (let [before (propose!)]
        (is (= :preserve-degrees (:default before)))
        (is (= [:preserve-degrees :preserve-footprint] (mapv :id (:candidates before))))
        (let [{:keys [effect cue]} (first (:candidates before))]
          (is (= 96 (:zoom (capture model effect cue))))))
      (accepted! rt 1 :settings (settings-message other-pair))
      (accepted! rt 2 :settings (settings-message pair-edit))
      (let [saved (persistence/read-string (show/export-show-source rt))
            restored (persistence/thaw model saved)
            result (propose!)
            {:keys [effect cue report predicted-look]} (first (:candidates result))
            actual (capture restored effect cue)]
        (is (= "xrig-rules/1" (get-in restored [:settings rules/settings-scope :schema])))
        (is (= (:fixtures (:rig model)) (get-in restored [:rig :fixtures])))
        (is (= result (substitution/zoom-candidates restored request)))
        (is (= :preserve-footprint (:default result)))
        (is (= [:preserve-footprint :preserve-degrees] (mapv :id (:candidates result))))
        (is (= 40.0 (:source-deg (first report))))
        (is (not (contains? (peek report) :aim-report)))
        (is (< (abs (- 30.536943262765096 (:beam-angle-deg predicted-look))) 1.0e-9))
        (is (= 171 (:zoom actual)))
        (is (= (last (get-in request [:effect :outputs])) (last (:outputs effect))))
        (is (= actual (predicted-bytes predicted-look (keys actual))))
        (is (= :preserve-degrees
               (:default (substitution/zoom-candidates restored (assoc-in request [:source-head :fixture-type-id] :else)))))
        (is (= :preserve-degrees
               (:default (substitution/zoom-candidates restored (update request :source-head dissoc :fixture-type-id))))))
      (accepted! rt 3 :settings (settings-message (assoc pair-edit :order nil)))
      (is (= :preserve-degrees (:default (propose!))))
      (is (= :preserve-footprint
             (:default (substitution/zoom-candidates (:model (show/export-show rt))
                                                     (assoc-in request [:source-head :fixture-type-id] :profile-c)))))
      (finally (show/stop! rt)))))

(deftest an-ineligible-footprint-preference-falls-through-to-degrees
  (let [model (assoc-in (target-model typed-target) [:settings rules/settings-scope]
                        (rules/edit-settings nil pair-edit))
        request (footprint-input (footprint-effect))
        aim (update (:position typed-target) 2 + 5.0)
        layered (assoc (effect 0.75 (fx/aim aim) (fx/intensity (fx/sine {:period {:beats 1}})))
                       :layer {:transforms [{:attribute :aim
                                             :value {:op :add
                                                     :args [{:op :incoming :attribute :aim}
                                                            {:op :multiply
                                                             :args [{:op :incoming :attribute :dimmer} [1.0 0.0 1.0]]}]}}]})]
    (is (empty? (compiler/definition-errors :effects layered)))
    (doseq [[variant reason]
            [[(dissoc request :normalized-throws) nil]
             [(assoc request :normalized-throws [0.6 0.0]) :invalid-footprint-geometry]
             [(assoc request :effect (effect 0.75)) :footprint-needs-constant-aim]
             [(assoc request :effect layered) :footprint-layered-aim]
             [(assoc request :effect (effect 0.75 (fx/aim [100 3.5 -1.5]))) :footprint-aim-unreachable]]]
      (let [result (substitution/zoom-candidates model variant)]
        (is (= :preserve-degrees (:default result)))
        (is (= reason (get-in result [:rejected 0 :reason])))
        (when (= :footprint-aim-unreachable reason)
          (is (= {:fixture-id (:id typed-target) :aim-point [100.0 3.5 -1.5] :aim-reachable? false}
                 (-> result :rejected first :report peek :aim-report)
                 (-> result :candidates first :report peek :aim-report))))))
    ;; An explicit aim takes precedence over a direct pan write in the renderer.
    (let [with-pan-layer (assoc-in request [:effect :layer :transforms] [{:attribute :pan :value 0.25}])]
      (is (= :preserve-footprint (:default (substitution/zoom-candidates model with-pan-layer)))))))

(deftest a-footprint-request-saturates-to-the-target-optics
  (let [request (assoc (footprint-input (footprint-effect)) :normalized-throws [1.0 0.5])
        proposal (substitution/zoom-candidates (target-model typed-target) request)
        footprint (some #(when (= :preserve-footprint (:id %)) %) (:candidates proposal))
        {:keys [requested-deg target-deg saturated?]} (first (:report footprint))]
    (is (> requested-deg 52.0))
    (is (= 52.0 target-deg (get-in footprint [:predicted-look :beam-angle-deg])))
    (is (true? saturated?))))

(deftest table-edits-reject-invalid-and-agent-writes-before-changing-the-model
  (let [model (target-model typed-target)
        rt (show/create-runtime {:model model :recovery false})
        invalid (settings-message (assoc pair-edit :order [:preserve-footprint :preserve-degrees]))]
    (try
      (accepted! rt 1 :settings (settings-message pair-edit))
      (let [before (get-in (show/export-show rt) [:model :settings rules/settings-scope])
            invalid-order (show/submit! rt :settings invalid)
            agent (show/submit! rt :settings (assoc (settings-message (assoc pair-edit :order nil))
                                                   :source {:adapter :agent :id :actor}))]
        (show/tick! rt 2)
        (is (= :rejected (:status (deref invalid-order 1000 {}))))
        (is (= :rejected (:status (deref agent 1000 {}))))
        (is (= before (get-in (show/export-show rt) [:model :settings rules/settings-scope]))))
      (finally (show/stop! rt))))
  (let [saved (rules/edit-settings nil pair-edit)
        complete (reduce (fn [settings i]
                           (rules/edit-settings settings (assoc pair-edit :fixture-pair [(str i) :profile-b])))
                         nil (range rules/max-overrides))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"version 1"
                          (persistence/freeze (assoc-in (target-model typed-target)
                                                       [:settings rules/settings-scope] (assoc saved :schema "xrig-rules/2")))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"up to"
                          (rules/edit-settings complete pair-edit)))
    (is (= rules/max-overrides (count (:overrides complete))))))

(deftest a-conditional-pair-edit-rejects-a-newer-order-on-the-show-owner
  (let [runtime (show/create-runtime {:model (target-model typed-target) :recovery false})
        pair (:fixture-pair pair-edit)
        other-pair [:profile-c :profile-b]
        studio-edit (assoc pair-edit :expected-order nil)
        committed #(get-in (show/snapshot runtime) [:settings rules/settings-scope :overrides])]
    (try
      (accepted! runtime 1 :settings (settings-message (assoc pair-edit :fixture-pair other-pair)))
      (accepted! runtime 2 :settings (settings-message studio-edit))
      (let [newer [:fixed-beam :preserve-degrees :preserve-footprint]
            repl (show/submit! runtime :settings (settings-message (assoc pair-edit :order newer)))
            stale (show/submit! runtime :settings (settings-message (assoc studio-edit :expected-order footprint-order :order nil)))]
        (show/tick! runtime 3)
        (is (= :accepted (:status (deref repl 1000 {}))))
        (let [ack (deref stale 1000 {})]
          (is (= :rejected (:status ack)))
          (is (= :stale-capability-rule (get-in ack [:details :code]))))
        (is (= {pair {:zoom newer} other-pair {:zoom footprint-order}} (committed)))
        (accepted! runtime 4 :settings (settings-message (assoc studio-edit :expected-order newer :order nil)))
        (is (= {other-pair {:zoom footprint-order}} (committed))))
      (finally (show/stop! runtime)))))

(deftest studio-settings-uses-the-same-fixture-pair-edit
  (let [rt (show/create-runtime {:model (target-model typed-target) :recovery false})
        app (web/app {:snapshot! (fn [_] (show/snapshot rt))
                      :heartbeat! (constantly nil)
                      :submit! (fn [type payload]
                                 (let [reply (show/submit! rt type payload)]
                                   (show/tick! rt 1)
                                   reply))})
        uri "/api/settings"
        headers {"host" "localhost" "accept" "application/transit+json"}
        payload (transit/encode (settings-message pair-edit))]
    (try
      (let [response (app {:request-method :post :uri uri
                           :headers (assoc headers "content-type" "application/transit+json")
                           :body (ByteArrayInputStream. (.getBytes ^String payload "UTF-8"))})
            snapshot (:model (show/export-show rt))]
        (is (= 200 (:status response)))
        (is (= :preserve-footprint
               (:default (substitution/zoom-candidates snapshot (footprint-input (footprint-effect))))))
        (accepted! rt 2 :settings (settings-message (assoc pair-edit :order nil)))
        (let [state (app {:request-method :get :uri uri :headers headers})]
          (is (= 200 (:status state)))
          (is (= {} (get-in (transit/decode (:body state)) [rules/settings-scope :overrides])))))
      (finally (show/stop! rt)))))

(deftest a-restored-legacy-density-row-can-be-cleared-with-its-projected-order
  (let [pair [:tube :wash]
        other-pair [:profile-a :profile-b]
        density-row [:settings rules/settings-scope :overrides pair :density]
        legacy [:blocks]
        expanded [:blocks :sample-point]
        reordered [:sample-point :blocks :extrude :sample-row :unroll :project-dominant-axis]
        model (assoc-in (target-model typed-target) [:settings rules/settings-scope]
                        {:schema "xrig-rules/1" :overrides {pair {:density legacy}
                                                          other-pair {:zoom footprint-order}}})]
    (doseq [surface [:repl :studio]]
      (testing (name surface)
        (let [runtime (show/create-runtime {:model model :recovery false})
              tick (atom 0)
              submit! (fn [type payload]
                        (let [reply (show/submit! runtime type payload)]
                          (show/tick! runtime (swap! tick inc))
                          reply))
              app (web/app {:snapshot! (fn [_] (show/snapshot runtime))
                            :heartbeat! (constantly nil) :submit! submit!})
              uri "/api/settings"
              headers {"host" "localhost" "accept" "application/transit+json"
                       "content-type" "application/transit+json"}
              current #(get-in (show/snapshot runtime) density-row)
              edit! (fn [expected order]
                      (let [payload (settings-message {:fixture-pair pair :attribute :density
                                                       :expected-order expected :order order})]
                        (if (= surface :studio)
                          (let [body (transit/encode payload)
                                response (app {:request-method :post :uri uri :headers headers
                                               :body (ByteArrayInputStream. (.getBytes ^String body "UTF-8"))})]
                            (transit/decode (:body response)))
                          (deref (submit! :settings payload) 1000 {}))))]
          (try
            (let [checkpoint (show/export-show-source runtime)
                  restored (deref (submit! :import {:source checkpoint}) 1000 {})
                  projected (if (= surface :studio)
                              (get-in (transit/decode (:body (app {:request-method :get :uri uri :headers headers})))
                                      (rest density-row))
                              (current))]
              (is (= :accepted (:status restored)))
              (is (= legacy projected))
              (is (= :accepted (:status (edit! projected nil))))
              (is (nil? (current))))
            (let [ack (edit! nil legacy)]
              (is (= :rejected (:status ack)))
              (is (= [:order] (get-in ack [:details :path]))))
            (is (= :accepted (:status (edit! nil reordered))))
            (doseq [stale [expanded legacy]]
              (let [ack (edit! stale nil)]
                (is (= :rejected (:status ack)))
                (is (= :stale-capability-rule (get-in ack [:details :code])))
                (is (= reordered (current)))))
            (is (= :accepted (:status (edit! reordered nil))))
            (is (= {other-pair {:zoom footprint-order}}
                   (get-in (show/snapshot runtime) [:settings rules/settings-scope :overrides])))
            (finally (show/stop! runtime))))))))

(deftest generic-layout-preferences-and-real-fixture-preferences-have-independent-ownership
  (let [source (pixel-layout-model strip-spec)
        matrix (pixel-layout-model matrix-spec)
        layout-pair [[:pixel-layout :path] [:pixel-layout :grid]]
        typed-pair [:pixel-layout/path :pixel-layout/grid]
        preferred [:unroll :extrude :blocks :sample-point :sample-row :project-dominant-axis]
        typed-order [:blocks :extrude :sample-point :unroll :sample-row :project-dominant-axis]
        definition (fx/effect :preferred-layout-look {} (fx/color [1 0 0]))
        request (layout-request source :strip :matrix definition {:group-id :strip-pixels})
        typed (fn [model id type]
                (update-in model [:rig :fixtures]
                           (fn [fixtures] (mapv #(cond-> % (= id (:pixel-layout-id %))
                                                 (assoc :fixture-type-id type)) fixtures))))
        typed-request (assoc request :source-rig (:rig (typed source :strip (first typed-pair))))
        runtime (show/create-runtime {:model matrix :recovery false})
        preference (fn [pair expected order]
                     (settings-message {:fixture-pair pair :attribute :density
                                        :expected-order expected :order order}))
        current #(:model (show/export-show runtime))
        saved #(get-in (current) [:settings rules/settings-scope :overrides])
        default-pair (fn []
                       (let [target (current)]
                         [(:default (substitution/candidates target request))
                          (:default (substitution/candidates (typed target :matrix (second typed-pair))
                                                             typed-request))]))]
    (try
      (is (= [:extrude :extrude] (default-pair)))
      (accepted! runtime 1 :settings (preference layout-pair nil preferred))
      (is (= [:unroll :extrude]
             (mapv :id (:candidates (substitution/candidates (current) request)))))
      (is (= [:unroll :extrude] (default-pair)))
      (accepted! runtime 2 :settings (preference typed-pair nil typed-order))
      (let [checkpoint (show/export-show-source runtime)]
        (accepted! runtime 3 :import {:source checkpoint})
        (is (= {typed-pair {:density typed-order} layout-pair {:density preferred}} (saved)))
        (is (= [:unroll :extrude] (default-pair))))
      (accepted! runtime 4 :settings (preference layout-pair preferred nil))
      (is (= {typed-pair {:density typed-order}} (saved)))
      (is (= [:extrude :extrude] (default-pair)))
      (accepted! runtime 5 :settings (preference typed-pair typed-order preferred))
      (is (= [:extrude :unroll] (default-pair)))
      (accepted! runtime 6 :settings (preference layout-pair nil preferred))
      (accepted! runtime 7 :settings (preference typed-pair preferred nil))
      (is (= {layout-pair {:density preferred}} (saved)))
      (is (= [:unroll :extrude] (default-pair)))
      (finally (show/stop! runtime)))))

(deftest only-directed-strip-matrix-pairs-support-generic-density-preferences
  (let [path [:pixel-layout :path]
        grid [:pixel-layout :grid]
        order (get-in rules/table [:rows :density])
        edit (fn [pair attr candidate-order]
               {:fixture-pair pair :attribute attr :order candidate-order})
        refused (fn [f]
                  (try (f) nil
                       (catch clojure.lang.ExceptionInfo error (ex-data error))))]
    (doseq [pair [[path grid] [grid path] ["pixel-layout/path" "pixel-layout/grid"]]]
      (is (= order (get-in (rules/edit-settings nil (edit pair :density order))
                          [:overrides pair :density]))))
    (doseq [pair [[path path] [grid grid] [path :pixel-layout/grid]
                  [[:pixel-layout :helix] grid] [(seq path) grid]]]
      (is (= {:code :invalid-capability-rules :path [:fixture-pair]}
             (refused #(rules/edit-settings nil (edit pair :density order))))))
    (let [pair [path grid]]
      (is (= [:attribute] (:path (refused #(rules/edit-settings nil (edit pair :zoom footprint-order))))))
      (is (= [:settings rules/settings-scope :overrides pair :zoom]
             (:path (refused #(rules/settings {:schema "xrig-rules/1"
                                               :overrides {pair {:zoom footprint-order}}}))))))))

(defn- cameo-head [fixture-type]
  (first (filter #(= fixture-type (:fixture-type-id %)) (gig/fixtures))))

(def ^:private venue-rgbw (cameo-head :cameo-thunder-wash-600-rgbw))

(def ^:private venue-rgb (cameo-head :cameo-thunder-wash-600-rgb))

(def ^:private emitter-cue {:id :venue-emitter :version 1 :effect-id :venue-emitter :effect-version 1})

(defn- venue-candidates [attribute definition]
  (substitution/candidates (target-model venue-rgb)
                           {:attribute attribute :source-head venue-rgbw :target-id (:id venue-rgb)
                            :effect definition :cue (assoc emitter-cue :effect-id (:id definition))}))

(deftest direct-white-adds-the-documented-neutral-rgb-on-the-venue-pair
  (let [definition (fx/effect :venue-emitter {} (fx/color [0.2 0.1 0.0]) (fx/output :white 0.5))
        authored (capture (target-model venue-rgbw) definition emitter-cue)
        result (venue-candidates :white definition)
        {:keys [effect cue report predicted-look]} (first (:candidates result))
        channels [:red :green :blue]
        translated (select-keys (capture (target-model venue-rgb) effect cue) channels)
        {:keys [white-level rgb-drive-per-white base-rgb target-rgb clipped-channels]} (first report)]
    (is (= {:schema "xrig-rules/1" :attribute :white :default :white-to-rgb}
           (select-keys result [:schema :attribute :default])))
    (is (= 128 (:white authored)))
    (is (= 0.5 white-level))
    (is (< (abs (- 0.3697295058934883 rgb-drive-per-white)) 1.0e-12))
    (is (= [0.2 0.1 0.0] base-rgb))
    (is (= (mapv #(+ % (* 0.5 rgb-drive-per-white)) base-rgb) target-rgb))
    (is (empty? clipped-channels))
    (is (= {:red 98 :green 73 :blue 47} translated))
    (is (= translated (predicted-bytes predicted-look channels)))))

(deftest a-color-effect-retains-its-authored-output-and-captured-rgb
  (let [definition (first (filter #(= :ice (:id %)) (demo/definitions)))
        authored-cue (assoc emitter-cue :effect-id (:id definition))
        result (venue-candidates :color definition)
        {:keys [effect cue predicted-look]} (first (:candidates result))
        channels [:red :green :blue]
        direct (capture (target-model venue-rgb) definition authored-cue)
        translated (capture (target-model venue-rgb) effect cue)]
    (is (= :unchanged-color (:default result)))
    (is (= (:outputs definition) (:outputs effect)))
    (is (= {:red 51 :green 166 :blue 184} (select-keys direct channels)))
    (is (= direct translated))
    (is (= (select-keys translated channels) (predicted-bytes predicted-look channels)))))

(deftest an-existing-procedural-white-effect-keeps-dimmer-and-clips-its-rgb
  (let [definition (assoc (authoring/procedural {:domain :brightness :serial 0 :amount 0.6}
                                               [(assoc venue-rgbw :id (:id venue-rgb))])
                          :id :venue-emitter :version 1)
        result (venue-candidates :white definition)
        {:keys [effect cue report]} (first (:candidates result))
        captured (capture (target-model venue-rgb) effect cue)]
    (is (= :white-to-rgb (:default result)))
    (is (= [:red :green :blue] (:clipped-channels (first report))))
    (is (= {:red 255 :green 255 :blue 255 :dimmer 153}
           (select-keys captured [:red :green :blue :dimmer])))))

(deftest white-substitution-refuses-write-forms-it-cannot-preserve
  (let [white (fx/output :white 0.5)
        effect (fx/effect :venue-emitter {} white)]
    (doseq [[definition reason]
            [[(fx/effect :venue-emitter {} (fx/output :white (fx/sine {:period {:beats 1}}))) :unsupported-color-write]
             [(fx/effect :venue-emitter {} (assoc white :blend :max)) :unsupported-color-write]
             [(assoc effect :envelope {:attributes [:white] :attack {:ms 20}}) :color-envelope]
             [(assoc effect :layer {:transforms [{:attribute :color :value [0.2 0.3 0.4]}]}) :layer-uses-color]
             [(fx/effect :venue-emitter {} white (fx/color [0.5 0.5 0.5]) (fx/output :red 0.1)) :mixed-color-writes]]]
      (let [result (venue-candidates :white definition)]
        (is (= reason (:reason result)))
        (is (empty? (:candidates result)))))))

(defn- capture-stacked-rgb [base white-effect]
  (let [result (venue-candidates :white white-effect)
        {:keys [effect cue]} (first (:candidates result))
        captured (capture-cues (target-model venue-rgb)
                               [[base {:id :venue-base-cue :effect-id (:id base) :version 1}]
                                [effect (assoc cue :priority 10)]])]
    (is (= :white-to-rgb (:default result)))
    (mapv captured [:red :green :blue])))

(deftest white-only-preserves-a-lower-look-and-saturates-the-sum
  (let [red (fx/effect :venue-base {} (fx/color [1.0 0.0 0.0]))]
    (doseq [[white expected] [[0.0 [255 0 0]] [0.5 [255 47 47]]]]
      (let [white-only (fx/effect :venue-emitter {} (fx/output :white white))]
        (is (= expected (capture-stacked-rgb red white-only)))))))

(deftest partial-direct-rgb-preserves-other-fields-of-a-lower-look
  (let [base (fx/effect :venue-base {} (fx/color [0.2 0.1 0.3]) (fx/output :green 0.5))
        white-with-red (fx/effect :venue-emitter {} (fx/output :red 0.4) (fx/output :white 0.5))]
    (is (= [149 175 124] (capture-stacked-rgb base white-with-red)))))

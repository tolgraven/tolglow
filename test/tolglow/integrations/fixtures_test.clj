(ns tolglow.integrations.fixtures-test
  (:require [clojure.test :refer :all]
            [afterglow.render.frame :as render]
            [clojure.data.json :as json]
            [tolglow.fixtures.library :as library]
            [tolglow.fixtures.patch :as patch]
            [tolglow.rig.placement :as placement]
            [tolglow.show :as show]
            [afterglow.control.model :as control]
            [tolglow.integrations.fixtures :as fixtures]
            [tolglow.registry :as registry]))

(def ofl
  {:name "RGBW head"
   :availableChannels {"Pan" {:fineChannelAliases ["Pan fine"] :capability {:type "Pan"}}
                       "Red" {:capability {:type "ColorIntensity" :color "Red"}}
                       "Green" {:capability {:type "ColorIntensity" :color "Green"}}
                       "Blue" {:capability {:type "ColorIntensity" :color "Blue"}}
                       "White" {:capability {:type "ColorIntensity" :color "White"}}
                       "Reset" {:capabilities [{:dmxRange [0 199] :type "NoFunction"}
                                                {:dmxRange [200 255] :type "Maintenance"}]}}
   :modes [{:name "7ch" :channels ["Pan" "Pan fine" "Red" "Green" "Blue" "White" "Reset"]}]
   :unrecognized-extension {:retained true}})

(deftest ofl-preserves-mode-fine-channels-and-provenance
  (let [result (fixtures/import-ofl ofl {:id :head :manufacturer "Example" :source "local:fixture.json"})
        definition (:definition result)]
    (is (:valid? result))
    (is (= {:pan [1 2] :red 3 :green 4 :blue 5 :white 6} (:channels definition)))
    (is (= 7 (:footprint definition)))
    (is (= :unverified (:geometry-status definition)))
    (is (= ofl (:source-data definition)))
    (is (= :unmapped-channel (-> result :diagnostics first :code)))
    (is (= [200 255] ((juxt :start :end) (second (:capabilities (last (:channel-definitions definition)))))))
    (is (= 64 (count (get-in result [:provenance :sha256]))))
    (is (empty? (registry/validate-definition :fixtures definition)))))

(deftest json-and-map-imports-use-the-same-channel-semantics
  (is (= (get-in (fixtures/import-ofl ofl) [:definition :channels])
         (get-in (fixtures/import-ofl (json/write-str ofl)) [:definition :channels])))
  (is (= :source-text (get-in (fixtures/import-ofl (json/write-str ofl)) [:provenance :checksum-kind])))
  (is (= (get-in (fixtures/import-ofl ofl) [:provenance :sha256])
         (get-in (fixtures/import-ofl (into (sorted-map) ofl)) [:provenance :sha256]))))

(deftest unsupported-matrices-and-ambiguous-attributes-are-not-patchable
  (let [matrix (assoc-in ofl [:modes 0 :channels] [{:insert "matrixChannels"}])
        duplicate (assoc-in ofl [:modes 0 :channels] ["Red" "Red"])]
    (doseq [input [matrix duplicate]]
      (let [result (fixtures/import-ofl input)]
        (is (false? (:valid? result)))
        (is (nil? (:definition result)))
        (is (:candidate result)))))
  (is (thrown? clojure.lang.ExceptionInfo
               (fixtures/import-ofl (update ofl :modes conj {:name "other" :channels ["Red"]}))))
  (is (thrown? clojure.lang.ExceptionInfo (fixtures/import-ofl ofl {:mode "absent"}))))

(deftest invalid-registry-metadata-cannot-produce-a-publishable-import
  (let [result (fixtures/import-ofl ofl {:id "" :version -1})]
    (is (false? (:valid? result)))
    (is (nil? (:definition result)))
    (is (some #(= :invalid-definition (:code %)) (:diagnostics result)))))

(def qxf
  "<FixtureDefinition xmlns='http://www.qlcplus.org/FixtureDefinition'>
     <Manufacturer>Example</Manufacturer><Model>Head</Model>
     <Channel Name='Pan'><Group Byte='0'>Pan</Group><Capability Min='0' Max='255'>Pan</Capability></Channel>
     <Channel Name='Pan fine'><Group Byte='1'>Pan</Group></Channel>
     <Channel Name='Red'><Group Byte='0'>Colour</Group><Colour>Red</Colour></Channel>
     <Channel Name='Reset'><Group Byte='0'>Maintenance</Group><Capability Min='200' Max='255'>Reset</Capability></Channel>
     <Mode Name='four'><Channel Number='0'>Pan</Channel><Channel Number='1'>Pan fine</Channel>
       <Channel Number='2'>Red</Channel><Channel Number='3'>Reset</Channel></Mode>
   </FixtureDefinition>")

(deftest qxf-import-converts-zero-based-mode-addresses
  (let [result (fixtures/import-qxf qxf {:source "local:head.qxf"})]
    (is (:valid? result))
    (is (= {:pan [1 2] :red 3} (get-in result [:definition :channels])))
    (is (= 4 (get-in result [:definition :footprint])))
    (is (= "Example" (get-in result [:definition :manufacturer])))
    (is (= qxf (get-in result [:definition :source-data])))
    (is (= :qxf (get-in result [:provenance :format])))
    (is (empty? (registry/validate-definition :fixtures (:definition result))))))

(deftest qxf-rejects-entity-expansion-and-invalid-offsets
  (is (thrown? Exception (fixtures/import-qxf "<!DOCTYPE x [<!ENTITY x SYSTEM 'file:///etc/passwd'>]><FixtureDefinition>&x;</FixtureDefinition>")))
  (is (false? (:valid? (fixtures/import-qxf (clojure.string/replace qxf "Number='1'" "Number='0'")))))
  (is (false? (:valid? (fixtures/import-qxf (clojure.string/replace qxf "Number='3'>Reset" "Number='3'>Absent"))))))

(deftest ofl-imports-declared-power-and-mode-specific-beam-optics
  (let [raw (assoc ofl :physical {:power 150 :lens {:degreesMinMax [8 36]}})
        read-fixture #(get (fixtures/import-ofl %) :definition)]
    (is (= {:max-watts 150 :zoom-range-deg [8 36]}
           (select-keys (read-fixture raw) [:max-watts :zoom-range-deg])))
    (is (= {:max-watts 150 :beam-angle 12}
           (select-keys (read-fixture (assoc-in raw [:modes 0 :physical] {:lens {:degreesMinMax [12 12]}}))
                        [:max-watts :beam-angle :zoom-range-deg])))))

(def ofl-bar
  "A 4-pixel RGB bar with a master dimmer and strobe, inserted per pixel."
  {:name "Pixel bar"
   :physical {:dimensions [1000 100 100] :matrixPixels {:dimensions [200 50 50] :spacing [50 0 0]}}
   :matrix {:pixelCount [4 1 1]}
   :availableChannels {"Dimmer" {:capability {:type "Intensity"}}}
   :templateChannels {"Red $pixelKey" {:capability {:type "ColorIntensity" :color "Red"}}
                      "Green $pixelKey" {:capability {:type "ColorIntensity" :color "Green"}}
                      "Blue $pixelKey" {:capability {:type "ColorIntensity" :color "Blue"}}}
   :modes [{:name "13ch" :channels ["Dimmer"
                                     {:insert "matrixChannels" :repeatFor "eachPixelXYZ" :channelOrder "perPixel"
                                      :templateChannels ["Red $pixelKey" "Green $pixelKey" "Blue $pixelKey"]}]}
           {:name "per-channel" :channels [{:insert "matrixChannels" :repeatFor ["4" "3" "2" "1"] :channelOrder "perChannel"
                                            :templateChannels ["Red $pixelKey" "Green $pixelKey" "Blue $pixelKey"]}]}]})

(deftest ofl-pixel-bar-imports-one-positioned-head-per-pixel
  (let [result (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar})
        {:keys [channels heads footprint] :as definition} (:definition result)]
    (is (:valid? result) (pr-str (:diagnostics result)))
    (is (= {:dimmer 1} channels) "master channels stay on the fixture")
    (is (= 13 footprint))
    (is (= [["1" {:red 2 :green 3 :blue 4}] ["2" {:red 5 :green 6 :blue 7}]
            ["3" {:red 8 :green 9 :blue 10}] ["4" {:red 11 :green 12 :blue 13}]]
           (mapv (juxt :pixel-key :channels) heads)))
    (is (every? :pixel? heads))
    (is (= [[-0.375 0.0 0.0] [-0.125 0.0 0.0] [0.125 0.0 0.0] [0.375 0.0 0.0]]
           (mapv (juxt :x :y :z) heads)) "250 mm pitch from matrixPixels dimensions plus spacing, centred")
    (is (empty? (registry/validate-definition :fixtures definition))))
  (testing "perChannel order with an explicit reversed pixel list"
    (let [{:keys [heads channels]} (:definition (fixtures/import-ofl ofl-bar {:mode "per-channel"}))]
      (is (= {} channels))
      (is (= [["4" {:red 1 :green 5 :blue 9}] ["3" {:red 2 :green 6 :blue 10}]
              ["2" {:red 3 :green 7 :blue 11}] ["1" {:red 4 :green 8 :blue 12}]]
             (mapv (juxt :pixel-key :channels) heads))))))

(deftest ofl-matrix-with-holes-orders-pixels-by-axis-and-name
  (let [plus {:name "Plus" :physical {:dimensions [300 300 50]}
              :matrix {:pixelKeys [[[nil "Top" nil] ["Left" "Center" "Right"] [nil "Bottom" nil]]]}
              :availableChannels {}
              :templateChannels {"W $pixelKey" {:capability {:type "ColorIntensity" :color "White"}}}
              :modes [{:name "yx" :channels [{:insert "matrixChannels" :repeatFor "eachPixelYXZ" :channelOrder "perPixel"
                                              :templateChannels ["W $pixelKey"]}]}
                      {:name "abc" :channels [{:insert "matrixChannels" :repeatFor "eachPixelABC" :channelOrder "perPixel"
                                               :templateChannels ["W $pixelKey"]}]}]}
        heads (fn [mode] (get-in (fixtures/import-ofl plus {:mode mode}) [:definition :heads]))]
    (is (= ["Left" "Top" "Center" "Bottom" "Right"] (mapv :pixel-key (heads "yx"))) "column by column, top to bottom")
    (is (= ["Bottom" "Center" "Left" "Right" "Top"] (mapv :pixel-key (heads "abc"))))
    (is (= {"Top" [0.0 0.1 0.0] "Left" [-0.1 0.0 0.0] "Center" [0.0 0.0 0.0] "Right" [0.1 0.0 0.0] "Bottom" [0.0 -0.1 0.0]}
           (into {} (map (juxt :pixel-key (juxt :x :y :z))) (heads "yx")))
          "pitch from fixture dimensions; OFL's top row is up")))

(deftest ofl-default-pixel-keys-fine-template-aliases-and-overrides
  (let [grid {:name "Grid" :matrix {:pixelCount [2 2 1]}
              :availableChannels {"Red (2, 2)" {:capability {:type "ColorIntensity" :color "Red"} :comment "override"}}
              :templateChannels {"Red $pixelKey" {:fineChannelAliases ["Red $pixelKey fine"]
                                                  :capability {:type "ColorIntensity" :color "Red"}}}
              :modes [{:name "16bit" :channels [{:insert "matrixChannels" :repeatFor "eachPixelXYZ" :channelOrder "perPixel"
                                                 :templateChannels ["Red $pixelKey" "Red $pixelKey fine"]}]}
                      {:name "direct" :channels ["Red (2, 1)" "Red (1, 1)"]}]}
        result (fixtures/import-ofl grid {:mode "16bit"})]
    (is (:valid? result) (pr-str (:diagnostics result)))
    (is (= [["(1, 1)" {:red [1 2]}] ["(2, 1)" {:red [3 4]}] ["(1, 2)" {:red [5 6]}] ["(2, 2)" {:red [7 8]}]]
           (mapv (juxt :pixel-key :channels) (get-in result [:definition :heads]))))
    (is (= :pixel-spacing-unknown (:code (first (:diagnostics result)))) "no dimensions: heads at the origin, with a warning")
    (is (= "override" (get-in result [:definition :channel-definitions 6 :source-data :comment]))
        "an available channel overrides the resolved template but stays that pixel's channel")
    (is (= [["(2, 1)" {:red 1}] ["(1, 1)" {:red 2}]]
           (mapv (juxt :pixel-key :channels) (get-in (fixtures/import-ofl grid {:mode "direct"}) [:definition :heads])))
        "resolved template names used directly in a mode")))

(deftest ofl-pixel-groups-and-broken-inserts-stay-unpatchable
  (doseq [[insert code] [[{:insert "matrixChannels" :repeatFor "eachPixelGroup" :channelOrder "perPixel" :templateChannels ["Red $pixelKey"]} :pixel-groups]
                         [{:insert "matrixChannels" :repeatFor ["Master"] :channelOrder "perPixel" :templateChannels ["Red $pixelKey"]} :pixel-groups]
                         [{:insert "matrixChannels" :repeatFor "eachPixelXXY" :channelOrder "perPixel" :templateChannels ["Red $pixelKey"]} :pixel-groups]
                         [{:insert "matrixChannels" :repeatFor "eachPixelABC" :channelOrder "sideways" :templateChannels ["Red $pixelKey"]} :matrix-mode]
                         [{:insert "matrixChannels" :repeatFor "eachPixelABC" :channelOrder "perPixel" :templateChannels ["Red"]} :matrix-mode]
                         [{:insert "somethingElse"} :matrix-mode]]]
    (let [result (fixtures/import-ofl (assoc-in ofl-bar [:modes 0 :channels] [insert]) {:mode "13ch"})]
      (is (false? (:valid? result)))
      (is (some #(= code (:code %)) (:diagnostics result)) (pr-str insert))))
  (let [result (fixtures/import-ofl (assoc ofl-bar :templateChannels {"Strobe $pixelKey" {:capability {:type "StrobeSpeed"}}}
                                           :modes [{:name "m" :channels [{:insert "matrixChannels" :repeatFor "eachPixelABC"
                                                                          :channelOrder "perPixel" :templateChannels ["Strobe $pixelKey"]}]}]))]
    (is (false? (:valid? result)))
    (is (some #(= :empty-head (:code %)) (:diagnostics result)) "a pixel without any renderer attribute is refused")))

(deftest imported-pixel-bar-patches-into-one-target-per-pixel
  (let [bar (:definition (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar}))
        fixtures (patch/expand {:bar bar} {} {:bars {:universe 2 :offset 505 :list [[:bar 1.0 2.0 0.0]]}} [:bars])
        by-id (into {} (map (juxt :id identity)) fixtures)]
    (is (= [:bars-1 :bars-1-head-1 :bars-1-head-2 :bars-1-head-3 :bars-1-head-4]
           (mapv :id fixtures)))
    (is (= {:dimmer {:offset 1}} (:channels (by-id :bars-1))))
    (is (= [[2 506] [2 509] [2 512] [3 3]]
           (mapv (comp (juxt :universe :address) by-id) [:bars-1-head-1 :bars-1-head-2 :bars-1-head-3 :bars-1-head-4]))
        "pixel heads follow the master channel and cross into the next universe")
    (is (= [0.625 2.0 0.0] (:position (by-id :bars-1-head-1))) "head position is the fixture position plus its local offset")
    (is (every? :pixel? (rest fixtures))))
  (testing "a single compact instance refuses headed types with a reason"
    (let [result (library/instantiate (:definition (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar}))
                                      {:id :b :universe 1 :address 1})]
      (is (false? (:valid? result)))
      (is (some #(= :headed-fixture (:code %)) (:diagnostics result))))))

(deftest a-cue-on-one-imported-pixel-writes-only-that-pixels-bytes
  (let [bar (:definition (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar}))
        fixtures (patch/expand {:bar bar} {} {:bars {:universe 1 :list [:bar]}} [:bars])
        effect {:id :red :version 1 :params {} :outputs {:red 1.0}}
        cue {:id :wash :version 1 :effect-id :red}
        model (assoc (control/new-show {:registry {:effects {:red effect} :cues {:wash cue}}})
                     :rig {:fixtures fixtures})
        captured (atom nil)
        runtime (show/create-runtime {:model model :workspace-options nil :workers 1
                                      :sink {:send! (fn [universes _] (reset! captured universes))}})]
    (try
      (let [receipt (show/submit! runtime :command {:op :cue/launch :cue-id :wash
                                                    :launch {:selector {:fixture-ids [:bars-1-head-3]}}})]
        (show/tick! runtime 0)
        (is (= :accepted (:status (deref receipt 1000 {:status :timeout})))))
      (is (= [[1 8 255]]
             (vec (for [[universe payload] (sort-by key @captured)
                        [index value] (map-indexed vector payload)
                        :when (not (zero? value))]
                    [universe (inc index) (bit-and 255 value)])))
          "only pixel 3's red byte (DMX 8, after the master and two pixels) is lit")
      (finally (show/stop! runtime)))))

(deftest studio-placement-expands-an-imported-pixel-bar-into-its-targets
  (let [bar (:definition (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar}))
        placed (library/admit-placements {:bar bar}
                                         [{:id :kept :universe 9 :address 1 :channels {:dimmer 1}}
                                          {:placement? true :fixture-type-id :bar :id :bar-a :universe 1 :address 510
                                           :position [2.0 3.0 0.0] :rotation-deg [0 0 90] :groups [:front]}])
        by-id (into {} (map (juxt :id identity)) placed)]
    (is (= [:kept :bar-a :bar-a-head-1 :bar-a-head-2 :bar-a-head-3 :bar-a-head-4] (mapv :id placed)))
    (is (= [[1 510] [1 511] [2 2] [2 5] [2 8]]
           (mapv (comp (juxt :universe :address) by-id) [:bar-a :bar-a-head-1 :bar-a-head-2 :bar-a-head-3 :bar-a-head-4]))
        "the bar's heads follow its master channel across the universe boundary")
    (is (every? #(= [:front] (:groups %)) (rest placed)) "per-instance keys reach every target")
    (is (every? #(nil? (:placement? %)) placed))
    (is (= [2.0 2.625 0.0] (mapv #(/ (Math/round (* % 1e6)) 1e6) (:position (by-id :bar-a-head-1))))
        "a 90 degree roll turns the bar's X run into world Y")
    (is (= :bar-a (:fixture-id (by-id :bar-a-head-4))))
    (is (= "Pixel bar · head 4" (:name (by-id :bar-a-head-4)))))
  (testing "Studio's draft, built by the shared placement code, carries the type's master channels"
    (let [bar (:definition (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar}))
          draft (assoc (placement/instance bar {:id :bar-d :universe 3 :address 1}) :placement? true)
          placed (library/admit-placements {:bar bar} [draft])]
      (is (contains? draft :channels))
      (is (= 5 (count placed)))
      (is (= {:dimmer {:offset 1}} (:channels (first placed))))))
  (let [bar (:definition (fixtures/import-ofl ofl-bar {:mode "13ch" :id :bar}))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"address 1..512"
                          (library/admit-placements {:bar bar} [{:placement? true :fixture-type-id :bar :id :bar-b
                                                                 :universe 1 :address 0}])))
    (is (thrown? clojure.lang.ExceptionInfo
                 (library/admit-placements {:bar bar} [{:placement? true :fixture-type-id :bar :id :bar-c
                                                        :universe 1 :address 1 :channels {:dimmer 2}}])))))

(deftest interleaved-ofl-layouts-patch-without-overlapping-footprints
  (let [per-channel (:definition (fixtures/import-ofl ofl-bar {:mode "per-channel" :id :pc}))
        split (-> ofl-bar
                  (assoc-in [:availableChannels "Zoom"] {:capability {:type "Zoom"}})
                  (assoc-in [:modes 0 :channels] ["Dimmer"
                                                   {:insert "matrixChannels" :repeatFor "eachPixelXYZ" :channelOrder "perPixel"
                                                    :templateChannels ["Red $pixelKey" "Green $pixelKey" "Blue $pixelKey"]}
                                                   "Zoom"])
                  (fixtures/import-ofl {:mode "13ch" :id :split})
                  :definition)]
    (doseq [[label definition first-head-channels] [["perChannel" per-channel {:red {:offset 1} :green {:offset 5} :blue {:offset 9}}]
                                                    ["master on both sides" split {:red {:offset 1} :green {:offset 2} :blue {:offset 3}}]]]
      (testing label
        (let [targets (patch/expand {:t definition} {} {:g {:universe 1 :list [:t [:t {:id :second}]]}} [:g])]
          (is (empty? (render/validate-patch targets)) "the compiled patch has no overlapping channels")
          (is (every? #(not (contains? % :footprint)) targets) "interleaved targets reserve only their own slots")
          (is (= first-head-channels (:channels (first (filter :pixel? targets))))))))
    (testing "master channels on both sides keep their own offsets"
      (let [master (first (patch/expand {:t split} {} {:g {:universe 1 :list [:t]}} [:g]))]
        (is (= [[1 1] {:dimmer {:offset 1} :zoom {:offset 14}}] [[(:universe master) (:address master)] (:channels master)]))))))

(deftest ofl-mode-physical-merges-over-the-fixture-and-broken-matrices-are-named
  (let [with-lens (assoc-in ofl-bar [:modes 0 :physical] {:lens {:degreesMinMax [12 12]}})
        heads (get-in (fixtures/import-ofl with-lens {:mode "13ch"}) [:definition :heads])]
    (is (= [-0.375 -0.125 0.125 0.375] (mapv :x heads)) "the fixture's matrixPixels survive a mode lens override"))
  (let [result (fixtures/import-ofl (assoc ofl-bar :matrix {:pixelKeys [[["A" "A"]]]}) {:mode "13ch"})]
    (is (some #(= :invalid-matrix (:code %)) (:diagnostics result))))
  (let [result (fixtures/import-ofl (assoc ofl-bar :templateChannels
                                           (assoc (:templateChannels ofl-bar) "Master" {:fineChannelAliases ["Master fine"]
                                                                                        :capability {:type "Intensity"}}))
                                    {:mode "13ch"})]
    (is (:valid? result) "a template without $pixelKey adds no per-pixel fine aliases")))

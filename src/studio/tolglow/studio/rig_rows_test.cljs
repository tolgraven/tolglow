(ns tolglow.studio.rig-rows-test
  "Rig & space below the editor: what a fixture, truss and room row say
  while closed."
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [reagent.core :as r]
            [tolglow.studio.views :as views]))

(defn- html
  "Static markup of `component`, with the rows named in `pinned` open."
  [component & pinned]
  (reset! rf-db/app-db {:ui {:rows (zipmap pinned (repeat true))}})
  (renderToStaticMarkup (r/as-element component)))

(def ^:private head
  {:id "head-1" :name "Beam 1" :position [-3.85 3.5 -1.5] :universe 1 :address 13
   :channels {:dimmer 1 :red 2 :green 3 :blue 4 :white 5 :pan [6 7] :tilt [8 9] :focus 10 :zoom 11 :strobe 12}})

(deftest an-address-span-covers-the-channel-map
  (is (= "013–024" (@#'views/address-range head)))
  (is (= "001–002" (@#'views/address-range {:address 1 :channels {:fog 1 :fan 2}})))
  (is (= "512" (@#'views/address-range {:address 512 :channels {:dimmer 1}})) "one channel is one address")
  (is (= "007" (@#'views/address-range {:address 7})) "a fixture without a channel map still shows its start")
  (is (= "101–116" (@#'views/address-range {:address 101 :footprint 16 :channels {:dimmer 1}}))
      "a declared footprint wins over the channel map")
  (is (= "001–004" (@#'views/address-range {:address 1 :channels {:pan {:offset 1 :fine-offset 2} :tilt {:offset 3 :fine-offset 4}}}))
      "a fine channel counts")
  (is (= "010–012" (@#'views/address-range {:address 10 :channels {:color [1 2 3]}})))
  (is (nil? (@#'views/address-range {:channels {:dimmer 1}})) "an unpatched fixture shows no made-up address"))

(deftest a-fixture-row-shows-patch-and-position-closed
  (let [closed (html [@#'views/fixture-row 0 head])
        markup (html [@#'views/fixture-row 0 head] "rig/fixture/head-1")]
    (is (str/includes? closed "-3.85, 3.5, -1.5 m"))
    (is (str/includes? (html [@#'views/fixture-row 0 (assoc head :fixture-type-id "qa/venue-spot")]) "<span class=\"row__value\">venue spot</span>")
        "a library fixture names its type")
    (is (not (str/includes? closed "aria-label=\"Beam 1 Address\"")) "a closed fixture keeps no fields in the page")
    (is (str/includes? markup "data-row=\"rig/fixture/head-1\""))
    (is (str/includes? markup "<span class=\"row__title\">Beam 1</span>"))
    (is (str/includes? markup "<span class=\"row__value-label\">U1</span>013–024"))
    (is (str/includes? markup "-3.85, 3.5, -1.5 m"))
    (testing "its body keeps the fields under their old labels"
      (is (str/includes? markup "aria-label=\"Fixture 1 name\""))
      (is (str/includes? markup "aria-label=\"Beam 1 Address\""))
      (is (str/includes? markup "aria-label=\"Remove fixture Beam 1\"")))))

(deftest a-truss-row-shows-length-and-height
  (let [markup (html [@#'views/truss-row 0 {:id "back-truss" :position [0 4.15 -1.5] :length 9}] "rig/truss/back-truss")]
    (is (str/includes? markup "<span class=\"row__title\">back truss</span>"))
    (is (str/includes? markup "9 m at 4.15 m"))
    (is (str/includes? markup "aria-label=\"Remove truss back truss\""))))

(deftest room-rows-read-the-rig
  (is (str/includes? (html [@#'views/room-size-row {:room {:width 12 :height 5 :depth 10}}]) "12 × 5 × 10 m"))
  (let [configured (html [@#'views/atmosphere-row {:room {:air-changes-per-hour 6 :fog-half-life-s 120}}])
        measured (html [@#'views/atmosphere-row {:room {:measured-fog {:clearance-half-life-s 42.25}}}])]
    (is (str/includes? configured "6 air changes/h"))
    (is (str/includes? configured "120 s"))
    (is (str/includes? measured "42.3 s"))
    (is (str/includes? measured "measured"))
    (is (str/includes? measured "disabled") "the configured fallback is locked while a measurement is in use")))

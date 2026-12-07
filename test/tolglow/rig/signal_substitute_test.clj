(ns tolglow.rig.signal-substitute-test
  "Recalibrating a substitute signal (#886): a kick stem's route moved to the
  mix's kick band keeps its destination distribution."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.integrations.patch :as patch]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.rig.signal-substitute :as substitute])
  (:import (java.util Random)))

(def ^:private step
  "Sample spacing in beats: a sixteenth note."
  1/4)

(defn- decay
  "A drum envelope at beat t from the onsets of stem: 1 on the hit, falling
  by e every tau beats."
  [onsets stem tau t]
  (reduce max 0.0 (for [{:keys [beat] s :stem} onsets
                        :when (and (= stem s) (<= beat t (+ beat 2.0)))]
                    (Math/exp (- (/ (- t beat) tau))))))

(defn- signals
  "The club passage's kick stem level and a mix kick band made from the same
  drums: smaller, with a noise floor, snare bleed and seeded noise. The #670
  passages carry stems but no mix audio, so the mix band is built here; a
  recorded passage with both (#885 signal tracks) replaces it."
  []
  (let [p (passage/club 670)
        onsets (:onsets p)
        random (Random. 670)
        beats (range 0 (passage/length-beats p) step)]
    {:stem (mapv #(decay onsets :kick 0.35 %) beats)
     :mix (mapv #(+ 0.04 (* 0.28 (decay onsets :kick 0.45 %)) (* 0.07 (decay onsets :snare 0.3 %))
                    (* 0.03 (.nextDouble random)))
                beats)}))

(def route
  (first (:routes (patch/validate-patch
                   {:version 1 :id :substitute :revision 1
                    :sources {"stem/kick/level" {:kind :audio :range [0.0 1.0]}
                              "audio/kick-rms" {:kind :audio :range [0.0 1.0]}}
                    :destinations {:dimmer {:knob-id :level :range [0.0 1.0] :combine :max}}
                    :routes [{:id :kick :source "stem/kick/level" :destination :dimmer}]}))))

(deftest a-kick-stem-route-moved-to-the-mix-kick-band-keeps-its-distribution
  (let [{:keys [stem mix]} (signals)
        moved (assoc route :source "audio/kick-rms")
        recalibrated (substitute/recalibrate moved stem mix)]
    (testing "an inverted route recalibrates the same way"
      (is (< (substitute/distance (assoc route :invert? true) stem (assoc recalibrated :invert? true) mix) 0.1)))
    (let [before (substitute/distance route stem moved mix)
          after (substitute/distance route stem recalibrated mix)]
      (testing "recalibrated, the destination's distribution is within 0.1 of the stem's"
        (is (< after 0.1)))
      (testing "and much closer than with the stem's range left on the quieter mix band"
        (is (< (* 2 after) before) (str "EMD unchanged " before ", recalibrated " after))))
    (testing "the recalibrated route is a valid patch route"
      (is (= (:source-range recalibrated)
             (:source-range (first (:routes (patch/validate-patch
                                             {:version 1 :id :substitute :revision 1
                                              :sources {"audio/kick-rms" {:kind :audio :range [0.0 1.0]}}
                                              :destinations {:dimmer {:knob-id :level :range [0.0 1.0] :combine :max}}
                                              :routes [(dissoc recalibrated :curve :invert? :priority :range)]}))))))))
  (testing "a sparse original, at rest most of the time, matches on wider percentiles"
    (let [sparse (concat (repeat 97 0.0) [1.0 0.8 0.6])
          [c d] (substitute/source-range [0.0 1.0] sparse (map #(* 0.3 %) sparse))]
      (is (< (Math/abs c) 1.0e-9))
      (is (< (Math/abs (- d 0.3)) 1.0e-9))))
  (testing "a signal with no spread has nothing to match"
    (is (nil? (substitute/source-range [0.0 1.0] [0.2 0.8 0.5] (repeat 10 0.3))))
    (is (= route (substitute/recalibrate route [0.2 0.8 0.5] (repeat 10 0.3))))))

(deftest the-matched-percentiles-land-where-they-did
  (let [original (mapv #(/ % 100.0) (range 101))
        substitute (mapv #(+ 0.1 (* 0.2 %)) original)
        [c d] (substitute/source-range [0.0 1.0] original substitute)]
    (is (< (Math/abs (- c 0.1)) 1.0e-9))
    (is (< (Math/abs (- d 0.3)) 1.0e-9) "a scaled and shifted signal gets the inverse range")
    (is (< (substitute/distance route original (assoc route :source-range [c d]) substitute) 1.0e-9))))

(deftest a-confidence-floor-refuses-the-same-share
  (let [original (mapv #(/ % 100.0) (range 101))
        substitute (mapv #(+ 0.5 (* 0.5 %)) original)]
    (is (< (Math/abs (- 0.65 (substitute/confidence-floor 0.3 original substitute))) 0.01))
    (is (= 0.0 (substitute/confidence-floor 0.0 original substitute)))
    (testing "an original that refused everything gives a floor above every substitute confidence"
      (let [floor (substitute/confidence-floor 0.9 [0.1 0.2 0.3] [0.4 0.5 0.6])]
        (is (every? #(< % floor) [0.4 0.5 0.6]))))
    (is (= [0.5] (substitute/destination-values route [0.5 ##NaN ##Inf])) "only finite values")))

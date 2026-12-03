(ns tolglow.studio.audio-lfo-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            [re-frame.db :as db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.transit :as wire]
            [tolglow.studio.audio-lfo :as audio-lfo]))

(deftest the-form-reads-the-projected-configuration
  (let [config {:band "low-mid" :extract "cycle" :window {:bars 2} :morph {:bars 0.5}
                :smoothing 0.25 :on-silence "release" :name "Guitar"}]
    (is (= {:band "low-mid" :extract "cycle" :window "bars-2" :morph "bars-1/2" :smoothing "0.25" :on-silence "release"}
           (audio-lfo/form-of config)))
    (testing "custom periods display their actual duration"
      (is (= "current" (:window (audio-lfo/form-of {:window {:bars 3}}))))
      (is (= ["current" "1.0001 beats"] (first (audio-lfo/duration-choices audio-lfo/morphs {:beats 1.0001}))))
      (is (= ["current" "2.0001 bars"] (first (audio-lfo/duration-choices audio-lfo/morphs {:bars 2.0001}))))
      (is (= ["current" "3 bars"] (first (audio-lfo/duration-choices audio-lfo/windows {"bars" 3}))))
      (is (= audio-lfo/morphs (audio-lfo/duration-choices audio-lfo/morphs {"bars" 2}))))))

(deftest a-form-becomes-the-same-command-the-repl-sends
  (is (= {:fields {:lfo-id :guitar
                   :config {:band :low-mid :extract :cycle :window {:bars 2} :morph {:bars 0.5}
                            :smoothing 0.25 :on-silence :release}}}
         (audio-lfo/configure-payload "guitar" {:band "low-mid" :extract "cycle" :window "bars-2" :morph "bars-1/2"
                                                :smoothing "0.25" :on-silence "release"})))
  (is (re-find #"Smoothing" (:error (audio-lfo/configure-payload "guitar" {:smoothing "2"})))))

(deftest apply-preserves-unedited-owner-fields
  (is (= {:fields {:lfo-id :guitar :config {:smoothing 0}}}
         (audio-lfo/configure-payload "guitar" {:smoothing "0"})))
  (is (= {:fields {:lfo-id :guitar :config {:on-silence :release}}}
         (audio-lfo/configure-payload "guitar" {:window "current" :morph "current" :on-silence "release"})))
  (is (= {:fields {:lfo-id :guitar :config {:morph {:bars 2}}}}
         (audio-lfo/configure-payload "guitar" {:morph "bars-2"})))
  (is (= {} (get-in (audio-lfo/configure-payload "guitar" {}) [:fields :config]))))

(deftest apply-event-sends-only-the-draft
  (let [previous @db/app-db
        lfo {:id "guitar" :config {:window {:bars 3} :morph {:beats (/ 4 3)} :on-silence "release"}}
        chain (remove #(= :do-fx (:id %)) (registrar/get-handler :event ::audio-lfo/apply))]
    (try
      (reset! db/app-db {:session "operator" :show {:runtime-id "test" :epoch 1}
                         :ui {:audio-lfo {:forms {"guitar" {:smoothing "0.4"}}}}})
      (let [effects (:effects (interceptor/execute [::audio-lfo/apply lfo] chain))]
        (is (= :audio-lfo/configure (get-in effects [:fx 0 1 :op])))
        (is (= {:lfo-id :guitar :config {:smoothing 0.4}} (get-in effects [:fx 0 1 :fields]))))
      (finally (reset! db/app-db previous)))))

(deftest returning-to-the-custom-period-follows-the-next-owner-update
  (is (= {:band "sub"} (audio-lfo/edit-form {:band "sub" :morph "bars-2"} :morph "current")))
  (let [ratio (wire/->BeatFraction "9007199254740993" "9007199254740992")]
    (is (nil? (audio-lfo/duration-key audio-lfo/morphs {:beats ratio})))
    (is (= "9007199254740993/9007199254740992 beats" (audio-lfo/window-label {:beats ratio}))))
  (is (= "bars-1/2" (audio-lfo/duration-key audio-lfo/morphs {:bars (wire/->BeatFraction "1" "2")}))))

(deftest window-labels-read-as-music
  (is (= "1 bar" (audio-lfo/window-label {:bars 1})))
  (is (= "4/3 beats" (audio-lfo/window-label {:beats (wire/->BeatFraction "4" "3")})))
  (is (= "2 beats" (audio-lfo/window-label {"beats" 2})))
  (is (= "—" (audio-lfo/window-label nil))))

(deftest new-ids-come-from-the-name-and-stay-unique
  (is (= "bass-shape" (audio-lfo/new-lfo-id "Bass Shape" [])))
  (is (= "bass-shape-2" (audio-lfo/new-lfo-id "Bass shape" [{:id "bass-shape"}])))
  (is (= "kick-band" (audio-lfo/new-lfo-id "kick/band" []))))

(deftest traces-scale-into-the-chart-box
  (is (nil? (audio-lfo/trace-points [0.5] false)) "one point is no trace")
  (is (= "0.00,38.00 50.00,20.00 100.00,2.00" (audio-lfo/trace-points [0.0 0.5 1.0] false)))
  (testing "signed source samples centre on zero and fill the height at their peak"
    (let [points (audio-lfo/trace-points [0.0 0.25 -0.25] true)]
      (is (= ["0.00,20.00" "50.00,2.00" "100.00,38.00"] (str/split points #" ")))))
  (is (= "0.00,38.00 100.00,2.00" (audio-lfo/trace-points [0.0 js/NaN 1.0] false)) "non-finite samples are dropped"))

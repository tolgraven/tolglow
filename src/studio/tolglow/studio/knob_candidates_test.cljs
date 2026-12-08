(ns tolglow.studio.knob-candidates-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.knob-candidates :as candidates]
            [tolglow.studio.ui.link-row :as link-row]))

(def show
  {:runtime-id "r" :show-id :show :epoch 3 :revision 9
   :instances [{:id "3:1" :cue-id :strobe :order 1 :phase :running}
               {:id "3:0" :cue-id :wash-tide :order 0 :phase :running}
               {:id "3:2" :cue-id :strobe :order 2 :phase :running}
               {:id "3:3" :cue-id :haze :order 3 :phase :releasing}]
   :knob-candidates
   {:status :ready :characters [{:id :energy :name "Energy"}]
    :candidate {:id "candidate-1" :name "Generated Energy" :seed 7 :character :energy :character-name "Energy"
                :score {:total 0.911} :value 0.5
                :links [{:id "strobe-level" :label "strobe · level" :status :ok :role :intensity
                         :range [0.4 1.0] :direction :up :curve :ease-in :input [0.5 1.0]
                         :resolved {:text "0.400"}}
                        {:id "strobe-duty" :label "strobe · duty" :status :ok :role :duty
                         :range [0.1 0.6] :direction :down :curve :linear :input [0.5 1.0]
                         :resolved {:text "0.600"}}
                        {:id "wash-period" :label "wash-tide · level LFO period" :status :ok :role :period
                         :range [0.25 4] :direction :down :curve :linear :input [0 1] :quantize {:ratios :preferred}
                         :resolved {:text "1 beats"}}]
                :explain [{:link-id "strobe-level" :why "Intensity 0.4 → 1.0" :correlation "brighter but shorter pulses"}]}}})

(deftest generate-fields-send-only-a-chosen-character
  (is (= {} (candidates/generate-fields nil)))
  (is (= {} (candidates/generate-fields "")))
  (is (= {:character "energy"} (candidates/generate-fields "energy"))))

(deftest the-shape-glyph-follows-window-curve-direction-and-steps
  (let [[level duty period] (get-in show [:knob-candidates :candidate :links])]
    (testing "a link waits for its input window, then eases in"
      (is (= 0 (link-row/link-position level 0.25)))
      (is (= 0.25 (link-row/link-position level 0.75)))
      (is (= 1 (link-row/link-position level 1))))
    (testing "a falling link starts high"
      (is (= 1 (link-row/link-position duty 0)))
      (is (= 0 (link-row/link-position duty 1))))
    (testing "beat ratios step through the server's own step count"
      (is (= #{0 0.25 0.5 0.75 1} (set (map #(js/Number (.toFixed (link-row/link-position (assoc period :steps 5) %) 3))
                                            (map #(/ % 100) (range 101))))))
      (is (= 0.5 (link-row/link-position period 0.5)) "without :steps a ratio link draws smooth")))
  (testing "an integer schema steps even without :quantize"
    (let [link {:range [0 2] :direction :up :curve :linear :schema {:type :integer :bounds [0 4]}}]
      (is (= [0 0 0.5 1] (mapv #(link-row/link-position link %) [0 0.3 0.5 1])))))
  (testing "a map curve is sampled, not drawn linear"
    (is (= 0.25 (link-row/link-position {:range [0 1] :curve {:type "power" :exponent 2}} 0.5))))
  (testing "periods sit on a log scale in their bounds"
    (let [link {:range [0.25 4] :direction :up :curve :linear :input [0 1]
                :schema {:type :number :bounds [0.125 8] :unit :beats}}]
      (is (= [0.5 0.5 0.5] (mapv #(js/Number (.toFixed % 3)) (map second (link-row/glyph-points (assoc link :range [1 1]) 3)))))
      (is (< 0.16 (second (first (link-row/glyph-points link 2))) 0.17))))
  (testing "points sit inside the destination's bounds"
    (let [link {:range [0.25 0.75] :direction :up :curve :linear :input [0 1] :schema {:type :number :bounds [0 1]}}]
      (is (= [[0 0.25] [0.5 0.5] [1 0.75]] (link-row/glyph-points link 3)))))
  (testing "an enum steps through its values in the range"
    (let [link {:range [:dot :wave] :direction :up :curve :linear :schema {:type :enum :values [:dot :bar :wave :star]}}]
      (is (= [0 0 0.5 1 1] (mapv #(link-row/link-position link %) [0 0.3 0.5 0.7 1]))))))

(deftest typed-ranges-read-as-values
  (is (= "bar → star" (candidates/range-text {:range [:bar :star] :direction :up})))
  (is (= "on → off" (candidates/range-text {:range [false true] :direction :down})))
  (is (= "0 0.5 1 → 2 2 2" (candidates/range-text {:range [[0 0.5 1] [2 2 2]] :direction :up})))
  (is (= "0.25 → 1.5" (candidates/range-text {:range [0.25 1.5] :quantize {:step 0.25}}))))

(deftest the-candidate-picker-names-a-fresh-link
  (is (= "picked-2" (:link-id (candidates/candidate-link-target {:links [{:id "picked-1"} {:id "a"}]}))))
  (is (= :knob-candidate/link (:op (candidates/candidate-link-target {:links []})))))

(deftest ranges-read-in-sweep-order-with-musical-fractions
  (let [[level duty period] (get-in show [:knob-candidates :candidate :links])]
    (is (= "0.4 → 1" (candidates/range-text level)))
    (is (= "0.6 → 0.1" (candidates/range-text duty)) "a falling link reads from the knob's low end")
    (is (= "4 → 1/4" (candidates/range-text period)))))

(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(deftest buttons-send-the-shared-candidate-commands
  (let [db {:show show :session "s" :connection {:connected? true}}
        sent (fn [effects] (select-keys (get-in effects [:fx 0 1]) [:op :fields]))]
    (is (= {:op :knob-candidate/generate :fields {:character "energy"}}
           (sent (transition db [::candidates/generate "energy"]))))
    (is (= {:op :knob-candidate/generate :fields {}} (sent (transition db [::candidates/generate nil]))))
    (is (= {:op :knob-candidate/reroll :fields {}} (sent (transition db [::candidates/reroll]))))
    (is (= {:op :knob-candidate/unlink :fields {:link-id "strobe-duty"}}
           (sent (transition db [::candidates/unlink "strobe-duty"]))))
    (is (= {:op :knob-candidate/keep :fields {:value 0.8 :name "Lift"}}
           (sent (transition (assoc-in db [:ui :knob-candidates :name] " Lift ")
                             [::candidates/keep (get-in show [:knob-candidates :candidate]) 0.8]))))
    (is (= {:op :knob-candidate/generate :fields {:from-knob "generated-1"}}
           (sent (transition db [::candidates/repeat "generated-1"]))))))

(deftest sweeping-keeps-one-audition-in-flight-and-ends-on-the-last-position
  (let [db0 {:show show :session "s" :connection {:connected? true}}
        projection (:knob-candidates show)
        sent-value #(get-in % [:fx 0 1 :fields :value])
        first-move (transition db0 [::candidates/audition 0.3])
        waiting (transition (:db first-move) [::candidates/audition 0.6])
        latest (transition (:db waiting) [::candidates/audition 0.9])]
    (is (= :knob-candidate/audition (get-in first-move [:fx 0 1 :op])))
    (is (= 0.3 (sent-value first-move)))
    (is (nil? (:fx waiting)))
    (is (nil? (:fx latest)))
    (is (= 0.9 (candidates/sweep-value (:db latest) projection)))
    (let [acked (transition (:db latest) [::candidates/audition-acked 0.3 {:status :accepted :draft-revision 4}])]
      (is (= 0.9 (sent-value acked)) "the receipt sends only the newest position")
      (let [done (transition (:db acked) [::candidates/audition-acked 0.9 {:status :accepted :draft-revision 5}])]
        (is (nil? (:fx done)))
        (is (= 0.9 (candidates/sweep-value (:db done) (assoc projection :audition {:value 0.3 :draft-revision 4}))))
        (is (= 0.2 (candidates/sweep-value (:db done) (assoc projection :audition {:value 0.2 :draft-revision 6})))
            "a later REPL or agent audition moves the slider")))
    (is (nil? (:fx (transition db0 [::candidates/audition 2]))) "out-of-range positions are not sent")))

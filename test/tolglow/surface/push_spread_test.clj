(ns tolglow.surface.push-spread-test
  (:require [afterglow.control.model :as control]
            [clojure.test :refer [deftest is testing]]
            [tolglow.instance-duration :as instance-duration]
            [tolglow.show :as show]
            [tolglow.surface.push-spread :as spread]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(def ^:private pads
  "Every pad, notes 36-99 as Push 3 User Mode sends them, row 0 at the bottom."
  (into {} (for [x (range 8) y (range 8)] [[x y] {:channel 0 :note (+ 36 x (* 8 y))}])))

(def ^:private layout
  (-> @#'capture/push-3-layout
      (assoc :pads pads)
      (update :buttons merge {:spread {:channel 0 :controller 90} :page-left {:channel 0 :controller 62}
                              :page-right {:channel 0 :controller 63}})))

(def ^:private params
  {:level {:type :number :default 0.5 :bounds [0 1] :name "Level"}
   :count {:type :integer :default 2 :bounds [0 14]}
   :mode {:type :enum :default :b :values [:a :b :c :d]}
   :on {:type :boolean :default false}
   :tint {:type :color :default [1.0 0.0 0.0]}
   :size {:type :number :default 1.0 :bounds [0 2]}
   :speed {:type :number :default 1.0 :bounds [0 4]}
   :free {:type :number :default 1.0}})

(defn- model []
  (control/new-show
   {:show-id :push-spread :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:fx {:id :fx :version 1 :param-order [:level :count :mode :on :tint :size :speed :free]
                              :params params :outputs {:dimmer {:op :param :key :level}}}}
               :cues {:c0 {:id :c0 :version 1 :effect-id :fx :name "Wash"}}}
    :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 1] :c0}}}
    :rig {:fixtures [{:id :head :universe 1 :address 1 :channels {:dimmer 1}}]}}))

(defn- press [cc] [[0xb0 cc 127] [0xb0 cc 0]])

(defn- note [xy] (get-in pads [xy :note]))

(defn- tap [xy] [[0x90 (note xy) 127] [0x80 (note xy) 0]])

(defn- current [runtime] (:model @(:state runtime)))

(defn- instance [runtime] (first (vals (:instances (current runtime)))))

(deftest pads-map-across-each-schema
  (is (= 0.0 (spread/pad-value (:level params) 0)))
  (is (= 1.0 (spread/pad-value (:level params) 7)))
  (is (= 6 (spread/pad-value (:count params) 3)) "Integers round to the nearest step")
  (is (= [:a :a :b :b :c :c :d :d] (mapv #(spread/pad-value (:mode params) %) (range 8))) "Enums take bins")
  (is (= [false false false false true true true true] (mapv #(spread/pad-value (:on params) %) (range 8))))
  (is (= [1.0 0.0 0.0] (spread/pad-value (:tint params) 0)) "Colours run round the hue circle")
  (doseq [x (range 8)]
    (is (= x (spread/value-pad (:level params) (spread/pad-value (:level params) x))))
    (is (= x (spread/value-pad (:tint params) (spread/pad-value (:tint params) x)))))
  (is (= 2 (spread/value-pad (:mode params) :b)))
  (is (= [:level :count :mode :on :tint :size :speed] (spread/spread-params {:params params :param-order (keys params)}))
      "An unbounded number has no pad spread"))

(deftest set-duration-runs-a-launch-for-its-length-from-now
  (let [m (:model (control/apply-command (model) {:command-id "l" :show-id :push-spread :epoch (:epoch (model))
                                                   :op :cue/launch :cue-id :c0 :launch {:mode :persistent}
                                                   :source {:adapter :test} :time-ms 0}))
        id (key (first (:instances m)))
        put! #(instance-duration/apply-operation %1 {:instance-id id :duration %2 :time-ms 1000})
        timed (:model (put! m {:bars 6}))]
    (is (= {:bars 6} (get-in timed [:instances id :duration])))
    (is (= {:unit :beats :value 24 :source {:bars 6}} (select-keys (get-in timed [:instances id :duration-timer :duration])
                                                                   [:unit :value :source])))
    (is (= :persistent (get-in timed [:instances id :launch-mode])) "The launch mode stays")
    (is (nil? (get-in (:model (put! timed nil)) [:instances id :duration-timer])) "nil clears it")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"positive" (put! m {:ms 500})) "Musical units only")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"positive" (put! m {:bars 0})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"running" (instance-duration/apply-operation m {:instance-id "nope" :duration {:bars 1} :time-ms 0})))))

(deftest spread-mode-opens-the-launch-on-the-pads
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))
        overlay #(:pad-overlay (last (get @(:views h) "p3")))]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                                  :spread-mode {:button :spread :page-buttons [:page-left :page-right]}})
            refresh! #(#'capture/refresh-3! h device)
            local #(:local @(:state device))]
        (refresh!)
        (testing "closed, a pad launches as usual"
          (apply input! "p3" (tap [0 1])) (refresh!)
          (is (= :c0 (:cue-id (instance runtime))))
          (is (not (spread/open? (local))))
          (apply input! "p3" (tap [0 1])) (refresh!)
          (is (nil? (instance runtime))))
        (testing "a tap turns spread mode on, and the next launch opens the overlay"
          (apply input! "p3" (press 90)) (refresh!)
          (is (spread/on? (local)))
          (apply input! "p3" (tap [0 1])) (refresh!)
          (is (= :c0 (:cue-id (instance runtime))) "The cue runs")
          (is (spread/open? (local)))
          (is (= {:layout :param-spread :title "Wash" :page 1 :pages 2 :duration "Runs until ended" :unit "bars"}
                 (select-keys (overlay) [:layout :title :page :pages :duration :unit])))
          (is (= [[7 "Level" "0.50"] [6 "count" "2"] [5 "mode" "b"] [4 "on" "false"] [3 "tint" "Colour"] [0 "size" "1"]]
                 (mapv (juxt :row :name :value) (:rows (overlay))))))
        (testing "a parameter pad sets that value, and the overlay pads launch nothing"
          (apply input! "p3" (concat (tap [7 7]) (tap [3 6]) (tap [0 1]))) (refresh!)
          (is (= 1 (count (:instances (current runtime)))))
          (is (= 1.0 (get-in (instance runtime) [:params :level])))
          (is (= 6 (get-in (instance runtime) [:params :count]))))
        (testing "the duration row sets how long it runs; the lit pad again clears it"
          (apply input! "p3" (tap [3 2])) (refresh!)
          (is (= {:bars 6} (:duration (instance runtime))) "Pad 4 is six bars")
          (is (= "6 bars" (:duration (overlay))))
          (apply input! "p3" (tap [3 2])) (refresh!)
          (is (nil? (:duration (instance runtime)))))
        (testing "with Shift held the lengths are beats"
          (input! "p3" [0xb0 49 127])
          (apply input! "p3" (tap [1 2]))
          (input! "p3" [0xb0 49 0]) (refresh!)
          (is (= {:beats 2} (:duration (instance runtime))))
          (apply input! "p3" (tap [7 2])) (refresh!)
          (is (= {:bars 32} (:duration (instance runtime))) "Released, bars again"))
        (testing "the page buttons move through the parameters"
          (apply input! "p3" (press 63)) (refresh!)
          (is (= [[7 "speed" "1"]] (mapv (juxt :row :name :value) (:rows (overlay)))))
          (apply input! "p3" (tap [7 7])) (refresh!)
          (is (= 4.0 (get-in (instance runtime) [:params :speed]))))
        (testing "a second tap ends spread mode and the cue keeps running"
          (apply input! "p3" (press 90)) (refresh!)
          (is (not (spread/on? (local))))
          (is (not (spread/open? (local))))
          (is (some? (instance runtime)))
          (is (not= :param-spread (:layout (overlay))))
          (apply input! "p3" (tap [0 1])) (refresh!)
          (is (nil? (instance runtime)) "Closed, the pad toggles the cue off again"))
        (testing "held past the tap window, the button is momentary"
          (input! "p3" [0xb0 90 127])
          (apply input! "p3" (tap [0 1])) (refresh!)
          (is (spread/open? (local)))
          (swap! (:time h) + 1000)
          (input! "p3" [0xb0 90 0]) (refresh!)
          (is (not (spread/on? (local))))
          (is (not (spread/open? (local))))))
      (finally (show/stop! runtime)))))

(deftest the-overlay-closes-when-the-launch-ends
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                                  :spread-mode {:button :spread}})
            refresh! #(#'capture/refresh-3! h device)
            local #(:local @(:state device))]
        (refresh!)
        (apply input! "p3" (concat (press 90) (tap [0 1]))) (refresh!)
        (is (spread/open? (local)))
        (#'capture/submit! h {:op :instance/remove :instance-id (:id (instance runtime))})
        (refresh!)
        (is (not (spread/open? (local))))
        (is (spread/on? (local)) "Spread mode stays on for the next launch")
        (testing "a length runs out on the transport: one bar at 120 BPM"
          (apply input! "p3" (tap [0 1])) (refresh!)
          (apply input! "p3" (tap [0 2])) (refresh!)
          (is (= {:bars 1} (:duration (instance runtime))))
          (swap! (:time h) + 1500) ((:tick! h)) (refresh!)
          (is (= :running (:phase (instance runtime))) "Not yet: three of four beats")
          (swap! (:time h) + 1000) ((:tick! h)) ((:tick! h)) (refresh!)
          (is (not= :running (:phase (instance runtime))) "Past the bar the launch releases")
          (is (not (spread/open? (local))) "and the overlay closes")))
      (finally (show/stop! runtime)))))

(deftest fixed-length-is-spread-mode-by-default
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout (assoc @#'capture/push-3-layout :pads pads)
                                                  :vector-encoders nil :encoder-bindings {}})
            refresh! #(#'capture/refresh-3! h device)
            local #(:local @(:state device))]
        (refresh!)
        (apply input! "p3" (concat (press 90) (tap [0 1]))) (refresh!)
        (is (spread/open? (local)) "Fixed Length (CC 90) turns spread mode on")
        (apply input! "p3" (press 63)) (refresh!)
        (is (= 1 (get-in (local) [::spread/spread :page])) "Page Right (CC 63) pages its rows"))
      (finally (show/stop! runtime)))))

(deftest a-launch-on-the-grid-opens-when-it-fires
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout layout :vector-encoders nil :encoder-bindings {}
                                                  :launch-grid {:bars 1} :spread-mode {:button :spread}})
            refresh! #(#'capture/refresh-3! h device)
            local #(:local @(:state device))]
        (swap! (:time h) + 250) ((:tick! h)) (refresh!)
        (apply input! "p3" (concat (press 90) (tap [0 1]))) (refresh!)
        (is (nil? (instance runtime)) "The launch waits for the bar")
        (is (not (spread/open? (local))))
        (swap! (:time h) + 2000) ((:tick! h)) ((:tick! h)) (refresh!)
        (is (= :c0 (:cue-id (instance runtime))) "It fired on the bar")
        (is (spread/open? (local)) "and the overlay opened on it")
        (is (= (:id (instance runtime)) (get-in (local) [::spread/spread :instance-id]))))
      (finally (show/stop! runtime)))))

(deftest the-step-row-gates-the-launch-on-its-steps
  (let [{:keys [input! runtime] :as h} (#'capture/harness (model))
        overlay #(:pad-overlay (last (get @(:views h) "p3")))]
    (try
      (let [device (#'capture/connect-3! h "p3" {:layout (update layout :buttons assoc :scene-1 {:channel 0 :controller 43}
                                                                 :scene-2 {:channel 0 :controller 42})
                                                  :vector-encoders nil :encoder-bindings {}
                                                  :period-buttons {:scene-1 1 :scene-2 1/2}
                                                  :spread-mode {:button :spread}})
            refresh! #(#'capture/refresh-3! h device)
            steps #(get-in (instance runtime) [:system :steps])]
        (refresh!)
        (apply input! "p3" (concat (press 90) (tap [0 1]))) (refresh!)
        (is (nil? (steps)) "Every step plays until one is pressed")
        (is (= {:pattern (vec (repeat 8 true)) :gated? false :length "1/8"} (:steps (overlay))))
        (testing "1-0-1-1 at an eighth: pressing step 2 mutes it"
          (apply input! "p3" (tap [1 1])) (refresh!)
          (is (= {:pattern [true false true true true true true true] :step {:beats 1/2}} (steps)))
          (is (= "1/8" (get-in (overlay) [:steps :length]))))
        (testing "a period button changes the step length, the gate's too"
          (apply input! "p3" (press 43)) (refresh!)
          (is (= {:beats 1} (:step (steps))))
          (is (= "1/4" (get-in (overlay) [:steps :length]))))
        (testing "every step lit again clears the gate"
          (apply input! "p3" (tap [1 1])) (refresh!)
          (is (nil? (steps)))))
      (finally (show/stop! runtime)))))

(deftest a-short-gate-repeats-across-the-row
  (let [gate {:pattern [true false true true] :step {:beats 1/2}}]
    (is (= [true false true true true false true true] (spread/step-pattern gate)) "The gate repeats a short pattern")
    (is (= {:pattern [true false true true false false true true] :step {:beats 1/2}} (spread/toggle-step gate 4 {:beats 1}))
        "Editing it writes all eight steps, which sound as before but the one pressed")
    (is (= [true false true true true false true false] (:pattern (spread/toggle-step gate 7 {:beats 1}))))
    (is (= 12 (count (:pattern (spread/toggle-step {:pattern (vec (repeat 12 false)) :step {:beats 1}} 0 nil))))
        "A longer gate keeps its length")
    (is (nil? (spread/toggle-step {:pattern [true true false true true true true true] :step {:beats 1}} 2 nil)) "All open clears it")))

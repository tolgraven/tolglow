(ns tolglow.surface.css-animation-test
  "CSS animations parsed and sampled as Chromium does (#1441). The browser's
  side is css_animation_browser.edn, written by
  dev/studio/css-animation-fixture.mjs."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.surface.css-animation :as css]))

(def ^:private browser
  (edn/read-string (slurp (io/resource "tolglow/surface/css_animation_browser.edn"))))

(defn- close? [[r1 g1 b1 a1] [r2 g2 b2 a2]]
  (and (every? #(<= (Math/abs (double %)) 1.0) [(- r1 r2) (- g1 g2) (- b1 b2)])
       (<= (Math/abs (- (double a1) (double a2))) 0.006)))

(deftest samples-match-chromium
  (doseq [{:keys [id base keyframes animation samples]} browser
          :let [animation (css/parse-animation animation)
                frames (get (css/parse-keyframes keyframes) (:name animation))
                base {:color (css/parse-color base) :background-color [0.0 0.0 0.0 0.0] :opacity 1.0}]
          [t color background opacity] samples
          :let [shown (merge base (css/sample animation frames {:time-ms t} base))]]
    (testing (str id " at " t " ms")
      (is (close? (css/parse-color color) (:color shown)) (pr-str (:color shown)))
      (is (close? (css/parse-color background) (:background-color shown)) (pr-str (:background-color shown)))
      (is (<= (Math/abs (- (Double/parseDouble opacity) (:opacity shown))) 0.002) (pr-str (:opacity shown))))))

(deftest parses-colours-timing-and-the-shorthand
  (is (= [255.0 0.0 0.0 1.0] (css/parse-color "#f00")))
  (is (= [17.0 34.0 51.0 (/ 68 255.0)] (css/parse-color "#11223344")))
  (is (= [255.0 127.5 0.0 0.25] (css/parse-color "rgba(100%, 50%, 0, 25%)")))
  (is (= [0.0 0.0 0.0 0.0] (css/parse-color "transparent")))
  (is (nil? (css/parse-color "nope")))
  (is (= {:type :steps :count 3 :position :jump-none} (css/parse-timing "steps(3, jump-none)")))
  (is (nil? (css/parse-timing "steps(1, jump-none)")) "One step without jumps is invalid CSS")
  (is (nil? (css/parse-timing "cubic-bezier(2, 0, 1, 1)")) "x outside 0-1")
  (is (= {:name "pulse" :duration {:bars 1.0} :delay {:beats 0.5} :timing :linear :iterations ##Inf
          :direction :alternate :fill :both :play-state :running}
         (css/parse-animation "pulse 1bar linear .5beat infinite alternate both"))
      "Musical durations and delays")
  (is (= "pulse" (:name (css/parse-animation "animation: pulse 2s; color: red"))) "From a declaration block")
  (is (= "paused" (:name (css/parse-animation "1s linear running paused"))) "The second play state is the name")
  (is (= ["a" "b"] (sort (keys (css/parse-keyframes "/* x */ @keyframes a { to { color: red } } @keyframes b { 50% { opacity: .5 } }"))))))

(deftest musical-time-follows-the-beat
  (let [a (css/parse-animation "blink 1bar steps(2, end) infinite")
        frames (get (css/parse-keyframes "@keyframes blink { from { color: red } to { color: black } }") "blink")
        at #(:color (css/sample a frames {:beat % :beats-per-bar 4}))]
    (is (= [255.0 0.0 0.0 1.0] (at 0.0)))
    (is (= [255.0 0.0 0.0 1.0] (at 1.9)))
    (is (close? [127.5 0.0 0.0 1.0] (at 2.0)) "Half way: the second step")
    (is (= [255.0 0.0 0.0 1.0] (at 4.0)) "The next bar starts again")
    (is (close? [127.5 0.0 0.0 1.0] (:color (css/sample a frames {:beat 2.0 :beats-per-bar 3}))) "A 3/4 bar is 3 beats")
    (is (thrown? clojure.lang.ExceptionInfo (css/progress (css/parse-animation "x 1bar 200ms") {:beat 1.0}))
        "A delay in seconds needs the tempo")
    (is (= 0.5 (:progress (css/progress (css/parse-animation "x 1bar 500ms") {:beat 3.0 :bpm 120.0}))))))

(deftest writes-css-back
  (let [frames (get (css/parse-keyframes "@keyframes a { 0% { color: #ff0000; animation-timing-function: ease-in } 100% { opacity: .5; color: rgba(0,0,255,.5) } }") "a")]
    (is (= "@keyframes a {\n  0.0% { color: rgb(255, 0, 0); animation-timing-function: ease-in; }\n  100.0% { color: rgba(0, 0, 255, 0.5); opacity: 0.5; }\n}"
           (css/keyframes-css "a" frames)))
    (is (= frames (get (css/parse-keyframes (css/keyframes-css "a" frames)) "a")) "Round trip")
    (is (= "2s linear 0.25s infinite alternate none running a"
           (css/animation-css (css/parse-animation "a 1bar linear .5beat infinite alternate") {:bpm 120.0})))
    (is (= "reverse" (:name (css/parse-animation (css/animation-css (assoc (css/parse-animation "x 1s") :name "reverse")))))
        "A name like a keyword survives the round trip")
    (is (= "1bar ease 0s infinite normal none running a" (css/animation-css (css/parse-animation "a 1bar infinite") {:musical-units? true}))
        "Musical units kept on request")
    (is (= "2beats ease 1s 3 alternate b" (css/animation-css (css/parse-animation "b 2beats 1s 3 alternate") {:musical-units? true :short? true}))
        "Short form leaves out CSS defaults")
    (is (= "1s ease 0s 1 normal none running reverse" (css/animation-css (assoc (css/parse-animation "x 1s") :name "reverse") {:short? true}))
        "A name that reads as a keyword keeps the full form")
    (is (= "cubic-bezier(0.1, 0.2, 0.3, 0.4)" (css/timing-css (css/parse-timing "cubic-bezier(.1,.2,.3,.4)"))))))

(deftest edge-cases
  (is (= {:progress 1.0 :iteration ##Inf :before? false} (css/progress (css/parse-animation "z 0s infinite both") {:time-ms 10}))
      "Zero duration, infinite count: the end, not a crash")
  (is (= ["a"] (keys (css/parse-keyframes "/* two\n lines */ @keyframes a { to { /* x\n y */ color: red } }"))))
  (is (= [{:offset 1.0 :props {:color [255.0 0.0 0.0 1.0]}}]
         (get (css/parse-keyframes "@keyframes a { to { color: red; color: notacolor } }") "a"))
      "An invalid later declaration leaves the valid one")
  (is (nil? (css/parse-timing "steps(2.5)")))
  (is (= 1.0 (:iterations (css/parse-animation "a 1s -2"))) "A negative count is not a count")
  (is (= [102.0 51.0 153.0 1.0] (css/parse-color "rebeccapurple")))
  (is (some? (:color (css/sample (css/parse-animation "x 1bar") (get (css/parse-keyframes "@keyframes x { to { color: red } }") "x")
                                 {:beat 1.0 :beats-per-bar nil} {:color [0.0 0.0 0.0 1.0]})))
      "A nil meter counts 4/4"))

(ns tolglow.studio.css-animation-test
  "The shared CSS animation parser and sampler (#1441) in the browser build:
  Studio's Push mirror and editor run the same code as the Push."
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.surface.css-animation :as css]))

(deftest samples-in-the-browser-build-as-on-the-jvm
  (let [a (css/parse-animation "blink 1bar steps(2, end) infinite")
        frames (get (css/parse-keyframes "@keyframes blink { from { color: #f00 } to { color: hsl(0 0% 0%) } }") "blink")]
    (is (= [255 0 0 1] (:color (css/sample a frames {:beat 1.0 :beats-per-bar 4}))))
    (is (= [127.5 0 0 1] (mapv #(/ (js/Math.round (* 10 %)) 10) (:color (css/sample a frames {:beat 2.0 :beats-per-bar 4})))))
    (is (= "2s steps(2, jump-end) 0s infinite normal none running blink" (css/animation-css a {:bpm 120})))
    (is (= frames (get (css/parse-keyframes (css/keyframes-css "blink" frames)) "blink")))))

(deftest comments-and-infinity-behave-as-on-the-jvm
  (is (= ["a"] (keys (css/parse-keyframes "/* two\n lines */ @keyframes a { to { /* x\n y */ color: red } }"))))
  (is (= 1 (:progress (css/progress (css/parse-animation "z 0s infinite both") {:time-ms 10})))))

(ns tolglow.studio.timeline-pinch-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [tolglow.studio.timeline-pinch :as pinch]))

(deftest magnification-accumulates-symmetric-steps-and-rejects-jitter
  (letfn [(steps [deltas]
            (second (reduce (fn [[residual emitted] delta]
                              (let [[next-residual n] (pinch/quantize residual delta)]
                                [next-residual (conj emitted n)]))
                            [0 []] deltas)))]
    (is (= [0 1 0 0 -1] (steps [0.5 0.26 -0.02 0.02 -0.76])))
    (is (= [0 -1 0 0 1] (steps [-0.5 -0.26 0.02 -0.02 0.76])))
    (is (= [2 -3 1] (steps [2 -3 1])))))

(deftest native-listeners-own-only-the-lane-gesture-and-detach-together
  (let [handlers (atom {})
        steps (atom [])
        node #js {:contains #(= % :inside)
                  :addEventListener #(swap! handlers assoc %1 %2)
                  :removeEventListener #(swap! handlers dissoc %1)}
        ref! (pinch/listener-ref (atom true) #(swap! steps conj %))
        fire! (fn [kind fields]
                (let [prevented? (volatile! false)
                      event (js/Object.assign #js {:cancelable true :touches #js [] :preventDefault #(vreset! prevented? true)} fields)]
                  ((get @handlers kind) event)
                  @prevented?))
        fingers (fn [distance second-target]
                  #js {:touches #js [#js {:target :inside :clientX 0 :clientY 0}
                                     #js {:target second-target :clientX distance :clientY 0}]})]
    (ref! node)
    (is (false? (fire! "wheel" #js {:ctrlKey false :cancelable true :deltaY -70})))
    (is (false? (fire! "touchstart" (fingers 60 :outside))))
    (is (false? (fire! "gesturestart" #js {:scale 1})))
    (is (false? (fire! "gesturechange" #js {:scale 2})))
    (fire! "touchend" #js {})
    (is (true? (fire! "touchstart" (fingers 60 :inside))))
    (fire! "gesturestart" #js {:scale 1})
    (fire! "gesturechange" #js {:scale 2})
    (is (empty? @steps) "Safari can report the same physical pinch twice")
    (fire! "touchmove" (fingers 120 :inside))
    (fire! "touchcancel" #js {})
    (is (false? (fire! "touchmove" (fingers 240 :inside))))
    (fire! "gesturestart" #js {:scale 1})
    (fire! "gesturechange" #js {:scale 0.5})
    (fire! "gestureend" #js {})
    (fire! "wheel" #js {:ctrlKey true :cancelable true :deltaMode 0 :deltaY -70 :timeStamp 1234})
    (fire! "touchstart" (fingers 60 :inside))
    (fire! "touchmove" (js/Object.assign (fingers 120 :inside) #js {:cancelable false}))
    (fire! "touchend" #js {:touches #js [#js {:target :inside}]})
    (is (false? (fire! "touchstart" (fingers 120 :inside))))
    (fire! "touchend" #js {})
    (is (= [1 -1 1] @steps))
    (ref! nil)
    (is (empty? @handlers))))

(deftest unavailable-zoom-leaves-native-input-and-discards-the-current-gesture
  (let [node (js/EventTarget.)
        ready? (atom false)
        steps (atom [])
        ref! (pinch/listener-ref ready? #(swap! steps conj %))
        fire! (fn [type properties]
                (let [event (js/Event. type #js {:cancelable (get properties :cancelable true)})]
                  (doseq [[key value] (dissoc properties :cancelable)]
                    (js/Object.defineProperty event (name key) #js {:value value}))
                  (.dispatchEvent node event)
                  (.-defaultPrevented event)))
        wheel! (fn [at dy] (fire! "wheel" {:ctrlKey true :deltaMode 0 :deltaY dy :timeStamp at}))
        touch (fn [x] #js {:target node :clientX x :clientY 0})
        touches (fn [distance] {:touches #js [(touch 0) (touch distance)]})
        lift! #(fire! "touchend" {:touches #js []})
        reconnect! #(do (reset! ready? false) (reset! ready? true))]
    (aset node "contains" #(identical? node %))
    (ref! node)
    (testing "A pending wheel sequence remains native after a reconnect"
      (is (false? (wheel! 1000 -70)))
      (reset! ready? true)
      (is (false? (wheel! 1100 -70)))
      (is (false? (fire! "wheel" {:ctrlKey true :deltaY -70 :timeStamp 1300 :cancelable false})))
      (is (false? (fire! "gesturestart" {:scale 1 :timeStamp 1355})))
      (is (false? (fire! "gesturechange" {:scale 2})))
      (is (false? (fire! "gestureend" {})))
      (is (false? (wheel! 1400 -70)) "Native wheel pulses keep this gesture active")
      (is (true? (wheel! 1700 -70)))
      (is (false? (fire! "wheel" {:ctrlKey false :deltaY -70})))
      (reconnect!)
      (is (false? (wheel! 1770 -70)))
      (is (true? (wheel! 2030 70)))
      (is (= [1 -1] @steps)))
    (testing "WebKit changes and duplicate wheel events stay native until a new gesture starts"
      (reset! steps [])
      (reset! ready? false)
      (is (false? (fire! "gesturestart" {:scale 1 :timeStamp 2400})))
      (is (false? (fire! "gesturechange" {:scale 2})))
      (reset! ready? true)
      (is (false? (fire! "gestureend" {})))
      (is (true? (fire! "gesturestart" {:scale 1 :timeStamp 2460})))
      (reconnect!)
      (is (false? (fire! "gesturechange" {:scale 2})))
      (is (false? (wheel! 2500 -70)))
      (is (true? (fire! "gesturestart" {:scale 1 :timeStamp 2550})) "A new start can replace a gesture with no end event")
      (is (true? (fire! "gesturechange" {:scale 0.5})))
      (is (true? (fire! "gestureend" {})))
      (is (= [-1] @steps)))
    (testing "The current touch contacts stay native even if availability returns before they lift"
      (reset! steps [])
      (reset! ready? false)
      (is (false? (fire! "touchstart" (touches 60))))
      (is (false? (fire! "touchmove" (touches 120))))
      (reset! ready? true)
      (is (false? (lift!)))
      (is (true? (fire! "touchstart" (touches 60))))
      (reconnect!)
      (is (false? (fire! "touchmove" (touches 120))))
      (is (false? (fire! "touchend" {:touches #js [(touch 0)]})))
      (is (false? (fire! "touchstart" (touches 60))))
      (is (false? (lift!)))
      (is (true? (fire! "touchstart" (touches 60))))
      (is (true? (fire! "touchmove" (touches 120))))
      (is (true? (lift!)))
      (is (= [1] @steps)))
    (ref! nil)
    (is (false? (wheel! 2300 -70)))
    (is (= [1] @steps))))

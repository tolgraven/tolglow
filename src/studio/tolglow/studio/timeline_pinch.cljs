(ns tolglow.studio.timeline-pinch
  "Magnification over the timeline. Doubling finger separation moves one
  musical zoom level. Hysteresis keeps resting fingers from alternating levels.")

(defn quantize [residual delta]
  (let [total (+ residual delta)
        steps (if (neg? total)
                (js/Math.ceil (- total 0.25))
                (js/Math.floor (+ total 0.25)))]
    [(- total steps) steps]))

(defn- separation [touches]
  (let [a (aget touches 0)
        b (aget touches 1)]
    (js/Math.hypot (- (.-clientX a) (.-clientX b))
                   (- (.-clientY a) (.-clientY b)))))

(defn- touch-listeners [node available? source begin! scale!]
  (letfn [(inside? [touch] (.contains node (.-target touch)))
          (start [e]
            (let [touches (.-touches e)]
              (cond
                (not @available?) (vreset! source :scrolling)
                (= :scrolling @source) nil
                (and (.-cancelable e) (= 2 (.-length touches)) (every? inside? (array-seq touches)))
                (do (.preventDefault e) (begin! :touch (separation touches)))
                :else (vreset! source :contacts))))
          (move [e]
            (cond
              (not (.-cancelable e)) (vreset! source :scrolling)
              (and @available? (= :touch @source))
              (if (= 2 (.-length (.-touches e)))
                (do (.preventDefault e)
                    (scale! (separation (.-touches e))))
                (vreset! source :contacts))))
          (end [e]
            (when (and @available? (= :touch @source) (.-cancelable e)) (.preventDefault e))
            (vreset! source (when (some inside? (array-seq (.-touches e)))
                              (if (= :scrolling @source) :scrolling :contacts))))]
    [["touchstart" start] ["touchmove" move] ["touchend" end] ["touchcancel" end]]))

(defn- trackpad-listeners [node available? source begin! advance! scale!]
  (let [last-wheel (volatile! nil)]
    (letfn [(wheel-gap? [now] (or (nil? @last-wheel) (> (- now @last-wheel) 240)))
            (wheel [e]
              ;; Chromium and Firefox encode trackpad pinch as Ctrl+wheel.
              (when (.-ctrlKey e)
                (cond
                  (contains? #{nil :wheel :native-wheel} @source)
                  (let [now (.-timeStamp e)
                        fresh? (wheel-gap? now)]
                    (vreset! last-wheel now)
                    (if-not (and @available? (.-cancelable e))
                      (vreset! source :native-wheel)
                      (when (or fresh? (not= :native-wheel @source))
                        (.preventDefault e)
                        (when (or fresh? (not= :wheel @source)) (begin! :wheel 0))
                        (let [unit (case (.-deltaMode e) 1 16 2 (.-clientHeight node) 1)]
                          (advance! (/ (* -1 unit (.-deltaY e)) 70))))))

                  ;; Safari can also deliver wheel events during its pinch.
                  (and @available? (.-cancelable e) (#{:gesture :touch} @source)) (.preventDefault e))))
            (start [e]
              ;; Safari sends gesture events for trackpad magnification. Direct
              ;; touch has precedence on devices which emit both event families.
              (when-not (or (#{:contacts :touch :scrolling} @source)
                            (and (= :native-wheel @source) (not (wheel-gap? (.-timeStamp e)))))
                (if (and @available? (.-cancelable e))
                  (do (.preventDefault e) (begin! :gesture (aget e "scale")))
                  (vreset! source :native-gesture))))
            (change [e]
              (when (and @available? (.-cancelable e) (= :gesture @source))
                (.preventDefault e)
                (scale! (aget e "scale"))))
            (end [e]
              (when (#{:gesture :native-gesture} @source)
                (when (and @available? (= :gesture @source) (.-cancelable e)) (.preventDefault e))
                (vreset! source nil)))]
      [["wheel" wheel] ["gesturestart" start] ["gesturechange" change] ["gestureend" end]])))

(def ^:private native-source
  {:contacts :scrolling :touch :scrolling :gesture :native-gesture :wheel :native-wheel})

(defn- bind! [node available? zoom!]
  (let [source (volatile! nil)
        previous (volatile! 0)
        residual (volatile! 0)
        watch-key (js-obj)
        begin! (fn [kind value]
                 (vreset! source kind)
                 (vreset! previous value)
                 (vreset! residual 0))
        advance! (fn [delta]
                   (let [[remaining steps] (quantize @residual delta)]
                     (vreset! residual remaining)
                     (when-not (zero? steps) (zoom! steps))))
        scale! (fn [value]
                 (when (and (pos? value) (pos? @previous))
                   (advance! (js/Math.log2 (/ value @previous))))
                 (vreset! previous value))
        listeners (into (touch-listeners node available? source begin! scale!)
                        (trackpad-listeners node available? source begin! advance! scale!))]
    ;; Losing the lease abandons in-progress gestures even if the browser sends
    ;; no event until after reconnect. A new sequence establishes a new baseline.
    (add-watch available? watch-key (fn [_ _ _ ready?]
                                     (when-not ready? (vswap! source #(get native-source % %)))))
    (doseq [[event handler] listeners]
      (.addEventListener node event handler #js {:passive false}))
    (fn []
      (remove-watch available? watch-key)
      (doseq [[event handler] listeners]
        (.removeEventListener node event handler)))))

(defn listener-ref [available? zoom!]
  (let [unbind (volatile! nil)]
    (fn [node]
      (when-let [cleanup @unbind] (cleanup))
      (vreset! unbind (when node (bind! node available? zoom!))))))

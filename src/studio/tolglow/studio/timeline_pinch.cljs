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

(defn- touch-listeners [node source begin! scale!]
  (letfn [(inside? [touch] (.contains node (.-target touch)))
          (start [e]
            (let [touches (.-touches e)]
              (if (and (.-cancelable e) (not= :scrolling @source)
                       (= 2 (.-length touches)) (every? inside? (array-seq touches)))
                (do (.preventDefault e)
                    (begin! :touch (separation touches)))
                (when-not (= :scrolling @source) (vreset! source :contacts)))))
          (move [e]
            (cond
              (not (.-cancelable e)) (vreset! source :scrolling)
              (= :touch @source)
              (if (= 2 (.-length (.-touches e)))
                (do (.preventDefault e)
                    (scale! (separation (.-touches e))))
                (vreset! source :contacts))))
          (end [e]
            (when (and (= :touch @source) (.-cancelable e)) (.preventDefault e))
            (vreset! source (when (some inside? (array-seq (.-touches e)))
                              (if (= :scrolling @source) :scrolling :contacts))))]
    [["touchstart" start] ["touchmove" move] ["touchend" end] ["touchcancel" end]]))

(defn- trackpad-listeners [node source begin! advance! scale!]
  (let [last-wheel (volatile! nil)]
    (letfn [(wheel [e]
              ;; Chromium and Firefox encode trackpad pinch as Ctrl+wheel.
              (when (and (.-ctrlKey e) (.-cancelable e))
                (.preventDefault e)
                (when (or (nil? @source) (= :wheel @source))
                  (let [now (.-timeStamp e)
                        unit (case (.-deltaMode e) 1 16 2 (.-clientHeight node) 1)]
                    (when (or (not= :wheel @source) (> (- now @last-wheel) 240))
                      (begin! :wheel 0))
                    (vreset! last-wheel now)
                    (advance! (/ (* -1 unit (.-deltaY e)) 70))))))
            (start [e]
              ;; Safari sends gesture events for trackpad magnification. Direct
              ;; touch has precedence on devices which emit both event families.
              (when (and (.-cancelable e) (not (#{:contacts :touch :scrolling} @source)))
                (.preventDefault e)
                (begin! :gesture (aget e "scale"))))
            (change [e]
              (when (and (.-cancelable e) (= :gesture @source))
                (.preventDefault e)
                (scale! (aget e "scale"))))
            (end [e]
              (when (= :gesture @source)
                (when (.-cancelable e) (.preventDefault e))
                (vreset! source nil)))]
      [["wheel" wheel] ["gesturestart" start] ["gesturechange" change] ["gestureend" end]])))

(defn- bind! [node zoom!]
  (let [source (volatile! nil)
        previous (volatile! 0)
        residual (volatile! 0)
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
        listeners (into (touch-listeners node source begin! scale!)
                        (trackpad-listeners node source begin! advance! scale!))]
    (doseq [[event handler] listeners]
      (.addEventListener node event handler #js {:passive false}))
    (fn []
      (doseq [[event handler] listeners]
        (.removeEventListener node event handler)))))

(defn listener-ref [zoom!]
  (let [unbind (volatile! nil)]
    (fn [node]
      (when-let [cleanup @unbind] (cleanup))
      (vreset! unbind (when node (bind! node zoom!))))))

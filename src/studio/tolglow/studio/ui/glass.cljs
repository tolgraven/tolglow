(ns tolglow.studio.ui.glass
  "Liquid glass surfaces (docs/style-guide.md section 11, `glass.css`).

  Every browser gets the `.glass` surface: a translucent tint over a blurred,
  saturated backdrop with a hairline rim and a light shadow. On Chromium,
  `attach!` adds refraction through the bezel, after
  https://kube.io/blog/liquid-glass-css-svg/: a convex squircle bezel profile,
  one refraction at the glass surface by Snell's law, and the resulting
  displacement field encoded as an image (red = x, green = y, 128 = none) that
  an SVG `feDisplacementMap` applies to the backdrop through
  `backdrop-filter: url(#…)`. Only Chromium accepts an SVG filter as a
  backdrop filter, so Safari, iPad and Firefox keep the blur surface.

  The map is drawn at the element's size, so a ResizeObserver redraws it when
  the size changes; a same-size reopen reuses it. Lengths come from the
  `--glass-*` tokens (rem in CSS); converting them to the map's pixels here is
  device maths the style guide allows."
  (:require [clojure.string :as str]
            [reagent.core :as r]))

;; ---------------------------------------------------------------------------
;; Optics (pure, tested in Node)

(defn squircle
  "Convex squircle bezel height at `x`, 0 at the outer edge and 1 where the
  flat top starts: y = (1 - (1 - x)^4)^(1/4). Softer than a circle where it
  meets the flat top, so a stretched rectangle shows no seam (kube.io)."
  [x]
  (js/Math.pow (- 1 (js/Math.pow (- 1 x) 4)) 0.25))

(def ^:private profile-samples 128)

(def ^:private little-endian?
  (= 1 (aget (js/Uint8Array. (.-buffer (js/Uint32Array. #js [1]))) 0)))

(defn displacement-profile
  "Lateral shift of a vertical ray at `profile-samples` points across the
  bezel, outer edge first, in px. `bezel` is the bezel width and `depth` the
  glass height in px, `ior` the refractive index (air is 1). The ray meets
  the surface at angle θ1 to its normal, leaves at θ2 = asin(sin θ1 / ior),
  and travels the glass height down to the backdrop, so it lands
  h · tan(θ1 − θ2) inward."
  [{:keys [bezel depth ior]}]
  (let [dx 1.0e-3]
    (mapv (fn [i]
            (let [x (/ (+ i 0.5) profile-samples)
                  h (* depth (squircle x))
                  slope (/ (* depth (- (squircle (min 1 (+ x dx))) (squircle (max 0 (- x dx)))))
                           (* bezel (- (min 1 (+ x dx)) (max 0 (- x dx)))))
                  theta1 (js/Math.atan slope)
                  theta2 (js/Math.asin (/ (js/Math.sin theta1) ior))]
              (* h (js/Math.tan (- theta1 theta2)))))
          (range profile-samples))))

(defn- profile-at
  "Linear lookup of `profile` at bezel fraction `t` (0..1)."
  [^js profile t]
  (let [n (alength profile)
        p (- (* t n) 0.5)
        i (js/Math.floor p)
        f (- p i)
        a (aget profile (max 0 (min (dec n) i)))
        b (aget profile (max 0 (min (dec n) (inc i))))]
    (+ a (* f (- b a)))))

(defn fill-map!
  "Write the displacement map of a `w` × `h` rounded rectangle with corner
  radius `radius` into the RGBA array `data` (length w·h·4). `bezel` and
  `profile` are in the same pixels; returns the largest shift, which becomes
  the filter's scale. Each pixel's shift points inward along the normal of the
  nearest edge, the gradient of the rectangle's signed distance."
  [^js data w h {:keys [radius bezel profile]}]
  (let [profile (into-array profile)
        peak (max 1.0e-6 (reduce max 0 (map js/Math.abs profile)))
        cx (/ w 2)
        cy (/ h 2)
        r (min radius cx cy)
        hx (- cx r)
        hy (- cy r)]
    ;; Everything further than the bezel from every edge is neutral, so
    ;; fill neutral in one pass and compute only the band along the edges:
    ;; full rows top and bottom, the two side strips in between.
    (.fill (js/Uint32Array. (.-buffer data) (.-byteOffset data) (* w h))
           (if little-endian? 0xFF808080 0x808080FF))
    ;; A corner curve bulges past the straight-edge band when r > bezel.
    (let [band (js/Math.ceil (+ bezel r))
          px! (fn [x y]
                (let [i (* 4 (+ x (* y w)))
                      px (- (+ x 0.5) cx)
                      py (- (+ y 0.5) cy)
                      qx (- (js/Math.abs px) hx)
                      qy (- (js/Math.abs py) hy)
                      corner? (and (pos? qx) (pos? qy))
                      out (when corner? (js/Math.hypot qx qy))
                      ;; Distance in from the edge, which lies r past the
                      ;; inner rectangle.
                      d (if corner? (- r out) (- r (max qx qy)))
                      [gx gy] (cond corner? [(/ qx out) (/ qy out)]
                                    (> qx qy) [1 0]
                                    :else [0 1])
                      shift (if (and (>= d 0) (< d bezel)) (/ (profile-at profile (/ d bezel)) peak) 0)
                      ;; Inward: against the outward normal, signed by the
                      ;; quadrant.
                      nx (* -1 gx (if (neg? px) -1 1) shift)
                      ny (* -1 gy (if (neg? py) -1 1) shift)]
                  (aset data i (js/Math.round (+ 128 (* 127 nx))))
                  (aset data (+ i 1) (js/Math.round (+ 128 (* 127 ny))))))]
      (dotimes [y h]
        (if (or (< y band) (>= y (- h band)))
          (dotimes [x w] (px! x y))
          (do (dotimes [x (min band w)] (px! x y))
              (loop [x (max band (- w band))]
                (when (< x w) (px! x y) (recur (inc x))))))))
    peak))

;; ---------------------------------------------------------------------------
;; Browser support

(defn refraction-supported?
  "True on Chromium, the one engine that takes an SVG filter as a
  backdrop-filter, unless the user asked for reduced transparency or the page
  set `data-glass=\"blur\"` on the root (a review and profiling switch).
  `userAgentData` exists only in secure contexts, so plain-http LAN hosts fall
  back to the user-agent string (iOS Chrome is WebKit and says CriOS, not
  Chrome/)."
  []
  (let [nav js/navigator
        brands (some-> (unchecked-get nav "userAgentData") (unchecked-get "brands"))
        chromium? (if brands
                    (boolean (some #(= "Chromium" (unchecked-get % "brand")) brands))
                    (let [ua (.-userAgent nav)]
                      (and (re-find #"\bChrome/\d" ua) (not (re-find #"Firefox" ua)))))]
    (and chromium?
         (not (.-matches (js/matchMedia "(prefers-reduced-transparency: reduce)")))
         (not= "blur" (.. js/document -documentElement (getAttribute "data-glass"))))))

;; ---------------------------------------------------------------------------
;; DOM

(def ^:private svg-ns "http://www.w3.org/2000/svg")

(defonce ^:private next-id (atom 0))

(defn- svg-el [tag attrs]
  (let [el (.createElementNS js/document svg-ns tag)]
    (doseq [[k v] attrs] (.setAttribute el (name k) (str v)))
    el))

(defn- defs!
  "The one hidden `<svg>` holding every glass filter of `doc`. A pop-out
  window has its own document, and `url(#id)` only resolves inside it."
  [^js doc]
  (or (.querySelector doc "svg.glass-defs > defs")
      (let [svg (svg-el "svg" {:class "glass-defs" :aria-hidden "true" :focusable "false"})
            defs (svg-el "defs" {})]
        (.appendChild svg defs)
        (.appendChild (.-body doc) svg)
        defs)))

(defn length->px
  "CSS length `s` (rem, em, px or unitless px) in px, `root-px` and `own-px`
  being the root and element font sizes."
  [s root-px own-px]
  (let [s (str/trim (str s))
        n (js/parseFloat s)]
    (cond (js/isNaN n) 0
          (str/ends-with? s "rem") (* n root-px)
          (str/ends-with? s "em") (* n own-px)
          :else n)))

(defn- params [el]
  (let [cs (js/getComputedStyle el)
        root-px (js/parseFloat (.-fontSize (js/getComputedStyle (.. el -ownerDocument -documentElement))))
        own-px (js/parseFloat (.-fontSize cs))
        prop #(.getPropertyValue cs %)
        len #(length->px (prop %) root-px own-px)]
    {:bezel (max 1 (len "--glass-bezel"))
     :depth (len "--glass-depth")
     :ior (max 1.01 (js/parseFloat (prop "--glass-ior")))
     :blur (len "--glass-blur")
     :saturate (js/parseFloat (prop "--glass-saturate"))
     ;; Computed radii are px unless given in % (or elliptical); treat
     ;; those as square rather than misread them.
     :radius (let [v (.-borderTopLeftRadius cs)]
               (if (re-find #"%| " v) 0 (js/parseFloat v)))}))

(def ^:private max-map-side
  "Longest map side in px. Larger surfaces get a scaled map; the bezel is the
  only part that isn't flat, and feImage interpolates it."
  640)

(defn- draw-map
  "A data URL of the displacement map for a `w` × `h` element, and the
  filter scale in element px."
  [w h {:keys [bezel radius] :as p}]
  (let [k (min 1 (/ max-map-side (max w h)))
        mw (max 1 (js/Math.round (* k w)))
        mh (max 1 (js/Math.round (* k h)))
        canvas (doto (.createElement js/document "canvas") (set! -width mw) (set! -height mh))
        ctx (.getContext canvas "2d")
        image (.createImageData ctx mw mh)
        profile (displacement-profile p)
        peak (fill-map! (.-data image) mw mh {:radius (* k radius) :bezel (* k bezel)
                                              :profile (mapv #(* k %) profile)})]
    (.putImageData ctx image 0 0)
    ;; feDisplacementMap shifts by scale · (C − 0.5), C in 0..1: a full
    ;; channel (±127/255) is ±scale/2, so scale is twice the peak shift.
    {:url (.toDataURL canvas) :scale (* 2 (/ peak k))}))

(defn- build-filter! [^js filter w h p]
  (let [{:keys [url scale]} (draw-map w h p)
        box {:x 0 :y 0 :width w :height h}]
    (doseq [[k v] (merge box {:filterUnits "userSpaceOnUse" :color-interpolation-filters "sRGB"})]
      (.setAttribute filter (name k) (str v)))
    (set! (.-innerHTML filter) "")
    ;; Refract first, then frost. Displacing the blurred result instead
    ;; silently does nothing in Chromium when the filter works in sRGB, and
    ;; sRGB is required: in linearRGB the map's neutral 128 reads as ~0.22
    ;; and shifts the whole surface.
    (doseq [node [(svg-el "feImage" (merge box {:href url :preserveAspectRatio "none" :result "map"}))
                  (svg-el "feDisplacementMap" {:in "SourceGraphic" :in2 "map" :scale scale
                                               :xChannelSelector "R" :yChannelSelector "G"
                                               :result "refracted"})
                  (svg-el "feGaussianBlur" {:in "refracted" :stdDeviation (:blur p) :edgeMode "duplicate"
                                            :result "frosted"})
                  (svg-el "feColorMatrix" {:in "frosted" :type "saturate" :values (:saturate p)})]]
      (.appendChild filter node))))

(defn ^:export attach!
  "Make `el` a glass surface: adds the `glass` class and, where refraction is
  supported, a per-element SVG filter kept at the element's size. Returns a
  function that removes the filter again (the class stays). Popovers can call
  this on mount; a closed popover has no size and is drawn when it opens."
  [^js el]
  (.add (.-classList el) "glass")
  (if-not (refraction-supported?)
    (fn [])
    ;; Observer, frames and filter defs come from the element's own window,
    ;; so a surface inside a pop-out is driven by the pop-out.
    (let [doc (.-ownerDocument el)
          ^js win (.-defaultView doc)
          id (str "glass-filter-" (swap! next-id inc))
          filter (svg-el "filter" {:id id})
          drawn (atom nil)
          frame (atom nil)
          redraw (fn []
                   (reset! frame nil)
                   (let [w (.-offsetWidth el) h (.-offsetHeight el)]
                     (when (and (pos? w) (pos? h))
                       (let [p (assoc (params el) :w w :h h)]
                         (when (not= p @drawn)
                           (let [t0 (js/performance.now)]
                             (build-filter! filter w h p)
                             (reset! drawn p)
                             (.setProperty (.-style el) "--glass-filter" (str "url(#" id ")"))
                             (set! (.. el -dataset -glassMapMs) (.toFixed (- (js/performance.now) t0) 1))))))))
          observer (new (.-ResizeObserver win)
                        (fn [_] (when-not @frame (reset! frame (.requestAnimationFrame win redraw)))))]
      (.appendChild (defs! doc) filter)
      (.observe observer el)
      (fn []
        (.disconnect observer)
        (some->> @frame (.cancelAnimationFrame win))
        (.remove filter)
        (.removeProperty (.-style el) "--glass-filter")))))

(defn <glass>
  "A glass surface. Optional leading options map, then children:
  `[<glass> \"…\"]`, `[<glass> {:as :section :variant :clear} …]`.
  Options: `:as` (tag, default `:div`), `:variant` (`:clear` or `:solid`,
  default between the two), `:refract?` (default true; false keeps the blur
  surface everywhere), `:class` and `:props` (attributes, merged last)."
  [& _]
  (let [node (atom nil)
        detach (atom nil)
        attached (atom nil)
        release! #(when-let [d @detach] (d) (reset! detach nil) (reset! attached nil))
        sync! (fn [refract?]
                ;; A changed :as gives a new element; move the filter to it.
                (when (not= @attached @node) (release!))
                (if (and refract? @node)
                  (when-not @detach (reset! detach (attach! @node)) (reset! attached @node))
                  (release!)))
        opts #(let [a (r/argv %)] (when (map? (second a)) (second a)))]
    (r/create-class
     {:display-name "glass"
      :component-did-mount #(sync! (:refract? (opts %) true))
      :component-did-update #(sync! (:refract? (opts %) true))
      :component-will-unmount release!
      :reagent-render
      (fn [& args]
        (let [[{:keys [as variant class props]} children]
              (if (map? (first args)) [(first args) (rest args)] [nil args])]
          (into [(or as :div)
                 (merge {:class (str/join " " (remove nil? ["glass" (some->> variant name (str "glass--")) class]))
                         :ref #(reset! node %)}
                        props)]
                children)))})))

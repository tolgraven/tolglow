(ns tolglow.legacy-show.colors
  "The named X11 colours the legacy cue pages used, as linear-ish RGB in
  [0,1], plus the HSL nudges (`tolglow.color/h`, `/s`, `/l`) the pages applied
  to them. The legacy `color/like` added a random spread around a named colour;
  the import takes the named colour itself so the show replays the same.")

(def ^:private x11
  {:antiquewhite2 [238 223 204] :aquamarine [127 255 212] :black [0 0 0] :blue [0 0 255] :cadetblue [95 158 160]
   :cyan [0 255 255] :darkblue [0 0 139] :darkseagreen4 [105 139 105] :dodgerblue [30 144 255]
   :forestgreen [34 139 34] :green [0 255 0] :indianred [205 92 92] :khaki [240 230 140]
   :lightgoldenrodyellow [250 250 210] :lightgreen [144 238 144] :lightpink1 [255 174 185]
   :lightsalmon1 [255 160 122] :lightskyblue3 [141 182 205] :magenta [255 0 255]
   :mediumpurple [147 112 219] :mediumpurple2 [159 121 238] :mediumpurple4 [93 71 139]
   :navajowhite2 [238 207 161] :navajowhite3 [205 179 139] :orange [255 165 0]
   :orangered [255 69 0] :orangered1 [255 69 0] :orangered4 [139 37 0] :orchid2 [238 122 233]
   :pink [255 192 203] :purple [160 32 240] :red [255 0 0] :royalblue [65 105 225]
   :royalblue4 [39 64 139] :salmon3 [205 112 84] :seagreen [46 139 87] :white [255 255 255]
   :yellow [255 255 0]})

(defn- x11-rgb
  "The X11 table's RGB in [0,1] for a colour name (keyword or string)."
  [name]
  (let [k (keyword name)]
    (if-let [c (x11 k)]
      (mapv #(/ (double %) 255.0) c)
      (throw (ex-info "Unknown legacy colour name" {:name name})))))

(defn- ->hsl [[r g b]]
  (let [hi (max r g b) lo (min r g b) l (/ (+ hi lo) 2.0) d (- hi lo)]
    (if (zero? d)
      [0.0 0.0 l]
      (let [s (if (> l 0.5) (/ d (- 2.0 hi lo)) (/ d (+ hi lo)))
            h (cond (= hi r) (+ (/ (- g b) d) (if (< g b) 6.0 0.0))
                    (= hi g) (+ (/ (- b r) d) 2.0)
                    :else (+ (/ (- r g) d) 4.0))]
        [(/ h 6.0) s l]))))

(defn- hue->channel [p q t]
  (let [t (cond (neg? t) (inc t) (> t 1.0) (dec t) :else t)]
    (cond (< t (/ 1.0 6)) (+ p (* (- q p) 6.0 t))
          (< t 0.5) q
          (< t (/ 2.0 3)) (+ p (* (- q p) (- (/ 2.0 3) t) 6.0))
          :else p)))

(defn- <-hsl [[h s l]]
  (if (zero? s)
    [l l l]
    (let [q (if (< l 0.5) (* l (+ 1.0 s)) (- (+ l s) (* l s))) p (- (* 2.0 l) q)]
      [(hue->channel p q (+ h (/ 1.0 3))) (hue->channel p q h) (hue->channel p q (- h (/ 1.0 3)))])))

(defn- clamp01 [v] (max 0.0 (min 1.0 v)))

(def saturation-cap
  "`tolglow.color/create` capped every colour's HSL saturation at 0.75
  (`tolglow.color/cap`), so no legacy colour was fully saturated."
  0.75)

(defn rgb
  "RGB in [0,1] for a legacy colour name (keyword or string), with its
  saturation capped as `tolglow.color/create` did."
  [name]
  (let [[h s l] (->hsl (x11-rgb name))]
    (mapv clamp01 (<-hsl [h (min s saturation-cap) l]))))

(defn adjust
  "Nudge a colour: `:h` in radians (wraps), `:s` and `:l` as absolute changes.
  The legacy `tolglow.color/h` called thi.ng's `rotate-hue`, which takes
  radians, and `/s`, `/l` took fractions; the pages also passed whole
  percents (`(color/l 10 ...)`), which are /100 here."
  [color {:keys [h s l] :or {h 0.0 s 0.0 l 0.0}}]
  (let [[hh ss ll] (->hsl (if (vector? color) color (rgb color)))]
    (mapv clamp01 (<-hsl [(mod (+ hh (/ h (* 2.0 Math/PI))) 1.0) (clamp01 (+ ss s)) (clamp01 (+ ll l))]))))

(defn hex
  "A `#rrggbb` pad swatch for a colour name or RGB vector. A name gives its
  X11 colour as the legacy pads showed it, without the light's saturation cap."
  [color]
  (let [c (if (vector? color) color (x11-rgb color))]
    (apply format "#%02x%02x%02x" (map #(Math/round (* 255.0 (double %))) c))))

(defn hsl
  "Hue in turns, saturation and lightness of a colour name or RGB vector."
  [color]
  (->hsl (if (vector? color) color (rgb color))))

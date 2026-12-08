(ns tolglow.surface.css-animation
  "CSS animations as tolglow data (#1441): parse @keyframes and the
  animation shorthand, sample a colour at a moment as a browser would, and
  write it back as CSS.

  Keyframes carry color, background-color and opacity, each with an
  optional per-keyframe animation-timing-function. Timing functions are
  the CSS keywords, cubic-bezier() (Afterglow's easing Bezier, the curve
  Studio's easing picker edits) and steps(). Colours interpolate in sRGB
  with premultiplied alpha, as browsers do for legacy colours. Durations
  and delays also take musical units, beats and bars (`2beats`, `1bar`),
  sampled against the transport beat; to-css turns them into seconds at a
  tempo.

      (sample (parse-animation \"blink 1bar steps(2) infinite\")
              (parse-keyframes \"@keyframes blink { from { color: red } to { color: black } }\")
              {:beat 1.5 :beats-per-bar 4})
      ;; => {:color [255 0 0 1.0]}"
  (:require [afterglow.render.easing :as easing]
            [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; Values

(defn- parse-number [s]
  (let [s (str/trim (str s))]
    (when (re-matches #"[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?" s)
      #?(:clj (Double/parseDouble s) :cljs (js/parseFloat s)))))

(defn- clamp [lo hi x] (max lo (min hi x)))

(def named-colors
  "The CSS Color 4 colour keywords, as hex."
  {"aliceblue" "f0f8ff" "antiquewhite" "faebd7" "aqua" "00ffff" "aquamarine" "7fffd4" "azure" "f0ffff"
   "beige" "f5f5dc" "bisque" "ffe4c4" "black" "000000" "blanchedalmond" "ffebcd" "blue" "0000ff"
   "blueviolet" "8a2be2" "brown" "a52a2a" "burlywood" "deb887" "cadetblue" "5f9ea0" "chartreuse" "7fff00"
   "chocolate" "d2691e" "coral" "ff7f50" "cornflowerblue" "6495ed" "cornsilk" "fff8dc" "crimson" "dc143c"
   "cyan" "00ffff" "darkblue" "00008b" "darkcyan" "008b8b" "darkgoldenrod" "b8860b" "darkgray" "a9a9a9"
   "darkgreen" "006400" "darkgrey" "a9a9a9" "darkkhaki" "bdb76b" "darkmagenta" "8b008b"
   "darkolivegreen" "556b2f" "darkorange" "ff8c00" "darkorchid" "9932cc" "darkred" "8b0000"
   "darksalmon" "e9967a" "darkseagreen" "8fbc8f" "darkslateblue" "483d8b" "darkslategray" "2f4f4f"
   "darkslategrey" "2f4f4f" "darkturquoise" "00ced1" "darkviolet" "9400d3" "deeppink" "ff1493"
   "deepskyblue" "00bfff" "dimgray" "696969" "dimgrey" "696969" "dodgerblue" "1e90ff" "firebrick" "b22222"
   "floralwhite" "fffaf0" "forestgreen" "228b22" "fuchsia" "ff00ff" "gainsboro" "dcdcdc"
   "ghostwhite" "f8f8ff" "gold" "ffd700" "goldenrod" "daa520" "gray" "808080" "green" "008000"
   "greenyellow" "adff2f" "grey" "808080" "honeydew" "f0fff0" "hotpink" "ff69b4" "indianred" "cd5c5c"
   "indigo" "4b0082" "ivory" "fffff0" "khaki" "f0e68c" "lavender" "e6e6fa" "lavenderblush" "fff0f5"
   "lawngreen" "7cfc00" "lemonchiffon" "fffacd" "lightblue" "add8e6" "lightcoral" "f08080"
   "lightcyan" "e0ffff" "lightgoldenrodyellow" "fafad2" "lightgray" "d3d3d3" "lightgreen" "90ee90"
   "lightgrey" "d3d3d3" "lightpink" "ffb6c1" "lightsalmon" "ffa07a" "lightseagreen" "20b2aa"
   "lightskyblue" "87cefa" "lightslategray" "778899" "lightslategrey" "778899" "lightsteelblue" "b0c4de"
   "lightyellow" "ffffe0" "lime" "00ff00" "limegreen" "32cd32" "linen" "faf0e6" "magenta" "ff00ff"
   "maroon" "800000" "mediumaquamarine" "66cdaa" "mediumblue" "0000cd" "mediumorchid" "ba55d3"
   "mediumpurple" "9370db" "mediumseagreen" "3cb371" "mediumslateblue" "7b68ee" "mediumspringgreen" "00fa9a"
   "mediumturquoise" "48d1cc" "mediumvioletred" "c71585" "midnightblue" "191970" "mintcream" "f5fffa"
   "mistyrose" "ffe4e1" "moccasin" "ffe4b5" "navajowhite" "ffdead" "navy" "000080" "oldlace" "fdf5e6"
   "olive" "808000" "olivedrab" "6b8e23" "orange" "ffa500" "orangered" "ff4500" "orchid" "da70d6"
   "palegoldenrod" "eee8aa" "palegreen" "98fb98" "paleturquoise" "afeeee" "palevioletred" "db7093"
   "papayawhip" "ffefd5" "peachpuff" "ffdab9" "peru" "cd853f" "pink" "ffc0cb" "plum" "dda0dd"
   "powderblue" "b0e0e6" "purple" "800080" "rebeccapurple" "663399" "red" "ff0000" "rosybrown" "bc8f8f"
   "royalblue" "4169e1" "saddlebrown" "8b4513" "salmon" "fa8072" "sandybrown" "f4a460" "seagreen" "2e8b57"
   "seashell" "fff5ee" "sienna" "a0522d" "silver" "c0c0c0" "skyblue" "87ceeb" "slateblue" "6a5acd"
   "slategray" "708090" "slategrey" "708090" "snow" "fffafa" "springgreen" "00ff7f" "steelblue" "4682b4"
   "tan" "d2b48c" "teal" "008080" "thistle" "d8bfd8" "tomato" "ff6347" "turquoise" "40e0d0" "violet" "ee82ee"
   "wheat" "f5deb3" "white" "ffffff" "whitesmoke" "f5f5f5" "yellow" "ffff00" "yellowgreen" "9acd32"})

(defn- channel [s]
  (if (str/ends-with? s "%")
    (some-> (parse-number (subs s 0 (dec (count s)))) (* 255.0) (/ 100.0))
    (parse-number s)))

(defn- alpha [s]
  (if (str/ends-with? s "%")
    (some-> (parse-number (subs s 0 (dec (count s)))) (/ 100.0))
    (parse-number s)))

(defn- hue->rgb [h s l]
  (let [h (mod h 360.0) s (clamp 0.0 1.0 s) l (clamp 0.0 1.0 l)
        f (fn [n] (let [k (mod (+ n (/ h 30.0)) 12.0)
                        a (* s (min l (- 1.0 l)))]
                    (* 255.0 (- l (* a (max -1.0 (min (- k 3.0) (- 9.0 k) 1.0)))))))]
    [(f 0) (f 8) (f 4)]))

(defn- hue
  "Degrees of a CSS <hue>: a number, deg, turn, rad or grad."
  [s]
  (when-let [[_ n unit] (re-matches #"([+-]?(?:\d+\.?\d*|\.\d+))(deg|turn|rad|grad)?" (str s))]
    (let [n (parse-number n)]
      (case unit
        "turn" (* 360.0 n) "rad" (/ (* 180.0 n) Math/PI) "grad" (* 0.9 n)
        n))))

(defn- function-args [s]
  ;; "1 2 3 / 0.5", "1, 2, 3, 0.5" -> ["1" "2" "3" "0.5"]
  (vec (remove str/blank? (str/split (str/trim s) #"[\s,/]+"))))

(defn parse-color
  "[r g b a] (0-255, alpha 0-1) of a CSS colour, or nil: hex (3, 4, 6, 8
  digits), rgb()/rgba(), hsl()/hsla(), transparent and named-colors."
  [s]
  (let [s (str/lower-case (str/trim (str s)))]
    (cond
      (= "transparent" s) [0.0 0.0 0.0 0.0]
      (str/starts-with? s "#")
      (let [h (subs s 1)
            h (if (#{3 4} (count h)) (apply str (mapcat #(vector % %) h)) h)]
        (when (and (#{6 8} (count h)) (re-matches #"[0-9a-f]+" h))
          (let [byte #(double #?(:clj (Integer/parseInt (subs h % (+ % 2)) 16) :cljs (js/parseInt (subs h % (+ % 2)) 16)))]
            [(byte 0) (byte 2) (byte 4) (if (= 8 (count h)) (/ (byte 6) 255.0) 1.0)])))
      :else
      (if-let [[_ f args] (re-matches #"(rgba?|hsla?)\((.*)\)" s)]
        (let [[a b c d] (function-args args)]
          (if (str/starts-with? f "rgb")
            (let [rgb (mapv #(some->> % channel (clamp 0.0 255.0)) [a b c])
                  a (if d (some->> (alpha d) (clamp 0.0 1.0)) 1.0)]
              (when (and (every? some? rgb) a) (conj rgb a)))
            (let [h (hue a)
                  sat (some-> b (str/replace #"%$" "") parse-number)
                  light (some-> c (str/replace #"%$" "") parse-number)
                  a (if d (some->> (alpha d) (clamp 0.0 1.0)) 1.0)]
              (when (and h sat light a)
                (conj (hue->rgb h (/ sat 100.0) (/ light 100.0)) a)))))
        (some-> (named-colors s) (->> (str "#")) parse-color)))))

(defn- rgb-css [[r g b a]]
  (let [byte #(long (Math/round (double (clamp 0.0 255.0 %))))]
    (if (< a 1.0)
      (str "rgba(" (byte r) ", " (byte g) ", " (byte b) ", " (/ (Math/round (* 1000.0 a)) 1000.0) ")")
      (str "rgb(" (byte r) ", " (byte g) ", " (byte b) ")"))))

;; ---------------------------------------------------------------------------
;; Timing functions

(def ^:private keyword-curves
  {"linear" :linear
   "ease" {:type :cubic-bezier :points [0.25 0.1 0.25 1.0]}
   "ease-in" {:type :cubic-bezier :points [0.42 0.0 1.0 1.0]}
   "ease-out" {:type :cubic-bezier :points [0.0 0.0 0.58 1.0]}
   "ease-in-out" {:type :cubic-bezier :points [0.42 0.0 0.58 1.0]}
   "step-start" {:type :steps :count 1 :position :jump-start}
   "step-end" {:type :steps :count 1 :position :jump-end}})

(defn parse-timing
  "A CSS timing function as a curve: :linear, {:type :cubic-bezier :points}
  (afterglow.render.easing) or {:type :steps :count :position}, or nil."
  [s]
  (let [s (str/lower-case (str/trim (str s)))]
    (or (keyword-curves s)
        (when-let [[_ args] (re-matches #"cubic-bezier\((.*)\)" s)]
          (let [points (mapv parse-number (function-args args))]
            (when (and (= 4 (count points)) (every? some? points) (<= 0 (points 0) 1) (<= 0 (points 2) 1))
              {:type :cubic-bezier :points points})))
        (when-let [[_ args] (re-matches #"steps\((.*)\)" s)]
          (let [[n position] (function-args args)
                n (when-let [x (some-> n parse-number)] (when (== x (Math/floor x)) (long x)))
                position (case (or position "end")
                           ("end" "jump-end") :jump-end ("start" "jump-start") :jump-start
                           "jump-none" :jump-none "jump-both" :jump-both nil)]
            (when (and n position (pos? n) (or (> n 1) (not= :jump-none position)))
              {:type :steps :count n :position position}))))))

(defn- steps [{:keys [count position]} x before?]
  ;; CSS Easing 1, "step easing function".
  (let [jumps (case position :jump-none (dec count) :jump-both (inc count) count)
        step (cond-> (Math/floor (* x count))
               (#{:jump-start :jump-both} position) inc)
        ;; Exactly on a step, a value sampled from before the start keeps the lower step.
        step (if (and before? (zero? (mod (* x count) 1.0))) (dec step) step)
        step (cond (and (>= x 0) (neg? step)) 0.0
                   (and (<= x 1) (> step jumps)) (double jumps)
                   :else step)]
    (/ step (double jumps))))

(defn ease
  "curve at progress x (0-1)."
  [curve x]
  (if (= :steps (:type curve))
    (steps curve (clamp 0.0 1.0 x) false)
    (easing/sample curve x)))

;; ---------------------------------------------------------------------------
;; Time

(defn parse-time
  "{:ms n}, {:beats n} or {:bars n} of a CSS time (s, ms) or a musical one
  (beat(s), bar(s)), or nil."
  [s]
  (when-let [[_ n unit] (re-matches #"([+-]?(?:\d+\.?\d*|\.\d+))(ms|s|beats?|bars?)" (str/lower-case (str/trim (str s))))]
    (let [n (parse-number n)]
      (case unit
        "ms" {:ms n} "s" {:ms (* 1000.0 n)}
        ("beat" "beats") {:beats n}
        ("bar" "bars") {:bars n}))))

(defn- musical? [t] (boolean (or (:beats t) (:bars t))))

(defn- in-beats
  "A time in beats, given the transport's beats per bar and tempo."
  [t {:keys [beats-per-bar bpm]}]
  (cond (:beats t) (double (:beats t))
        (:bars t) (* (double (:bars t)) (or beats-per-bar 4))
        (and (:ms t) bpm (pos? bpm)) (/ (* (double (:ms t)) bpm) 60000.0)
        (zero? (double (:ms t 0))) 0.0))

(defn- in-ms [t {:keys [bpm] :as context}]
  (if (:ms t)
    (double (:ms t))
    (when (and bpm (pos? bpm))
      (when-let [beats (in-beats t context)] (/ (* beats 60000.0) bpm)))))

(defn- number-css [n]
  (let [r (/ (Math/round (* 1000.0 (double n))) 1000.0)]
    (if (== r (Math/floor r)) (str (long r)) (str r))))

(defn- time-css [t context]
  (if-let [unit (and (:musical-units? context) (some #(when (get t %) %) [:beats :bars]))]
    (let [n (number-css (get t unit))] (str n (cond-> (name unit) (= "1" n) (subs 0 (dec (count (name unit)))))))
  (if-let [ms (in-ms t context)]
    (str (number-css (/ ms 1000.0)) "s")
    (throw (ex-info "A musical time needs a tempo (:bpm) to become CSS" {:time t})))))

;; ---------------------------------------------------------------------------
;; Parsing

(defn- strip-comments [css] (str/replace (str css) #"/\*[\s\S]*?\*/" ""))

(defn- declaration-list
  "\"color: red; opacity: .5\" -> [[\"color\" \"red\" false] [\"opacity\" \".5\" false]]
  in order, the last element whether it was !important."
  [body]
  (keep (fn [decl]
          (let [[k v] (str/split decl #":" 2)]
            (when (and k v (not (str/blank? k)))
              [(str/lower-case (str/trim k)) (str/trim (str/replace v #"(?i)!\s*important" ""))
               (boolean (re-find #"(?i)!\s*important" v))])))
        (str/split (str body) #";")))

(defn- declarations
  "{property value} of a declaration block, the last one winning."
  [body]
  (into {} (map (fn [[k v]] [k v])) (declaration-list body)))

(defn- blocks
  "[[prelude body]] for each top-level {...} in css, nested braces kept in body."
  [css]
  (loop [i 0 depth 0 start 0 open 0 out []]
    (if (>= i (count css))
      out
      (case (nth css i)
        \{ (if (zero? depth) (recur (inc i) 1 start i out) (recur (inc i) (inc depth) start open out))
        \} (case depth
             0 (recur (inc i) 0 (inc i) open out)
             1 (recur (inc i) 0 (inc i) open (conj out [(str/trim (subs css start open)) (subs css (inc open) i)]))
             (recur (inc i) (dec depth) start open out))
        (recur (inc i) depth start open out)))))

(def properties
  "Animatable properties this parser keeps, by CSS name."
  {"color" :color "background-color" :background-color "background" :background-color "opacity" :opacity})

(defn- keyframe-props
  "Valid declarations of a keyframe, the last valid one winning; !important
  ones are ignored there (CSS Animations 1)."
  [decls]
  (into {} (keep (fn [[k v important?]]
                   (when-let [prop (and (not important?) (properties k))]
                     (if (= :opacity prop)
                       (some->> (alpha v) (clamp 0.0 1.0) (vector prop))
                       (some->> (parse-color v) (vector prop))))))
        decls))

(defn- unquote-name [s] (str/replace (str s) #"^['\"]|['\"]$" ""))

(defn- offset [selector]
  (case (str/lower-case (str/trim selector))
    "from" 0.0 "to" 1.0
    (when-let [[_ n] (re-matches #"([+-]?(?:\d+\.?\d*|\.\d+))%" (str/trim selector))]
      (let [p (/ (parse-number n) 100.0)] (when (<= 0.0 p 1.0) p)))))

(defn parse-keyframes
  "{name [{:offset 0-1 :props {:color [r g b a] ...} :timing curve-or-nil} ...]}
  for each @keyframes in css, keyframes sorted by offset; a selector list
  repeats its block (or drops it when any selector is invalid), and blocks
  at the same offset and timing function merge, later winning."
  [css]
  (into {}
        (keep (fn [[prelude body]]
                (when-let [[_ name] (re-matches #"(?is)@(?:-webkit-)?keyframes\s+(\S+)" prelude)]
                  [(unquote-name name)
                   (->> (blocks body)
                        (mapcat (fn [[selectors body]]
                                  (let [decls (declaration-list body)
                                        timing (some (fn [[k v important?]]
                                                       (when (and (= "animation-timing-function" k) (not important?)) (parse-timing v)))
                                                     (reverse decls))
                                        frame (cond-> {:props (keyframe-props decls)} timing (assoc :timing timing))
                                        offsets (map offset (str/split selectors #","))]
                                    (when (every? some? offsets) (map #(assoc frame :offset %) offsets)))))
                        ;; A keyframe is its offset and timing function (CSS Animations 1).
                        (reduce (fn [m {:keys [offset props timing] :as frame}]
                                  (update m [offset (pr-str timing)]
                                          (fn [f] (if f (update f :props merge props) (assoc frame :order (count m))))))
                                {})
                        vals (sort-by (juxt :offset :order)) (mapv #(dissoc % :order)))])))
        (blocks (strip-comments css))))

(def built-in-css
  "Tolglow's built-in keyframes, usable by name wherever animations are
  stored (Push 3 buttons, Studio's Push panel)."
  "@keyframes tolglow-blink { 0%, 49.9% { color: #ff2a1a } 50%, 100% { color: #000 } }
@keyframes tolglow-pulse { from { color: #7692ab } 50% { color: #eef8f4 } to { color: #7692ab } }
@keyframes tolglow-breathe { from { color: #000 } 50% { color: #bad2b1 } to { color: #000 } }")

(def built-in "parse-keyframes of built-in-css." (parse-keyframes built-in-css))

(defn- split-top-level
  "Split s on commas outside parentheses."
  [s]
  (loop [[c & more] (seq s) depth 0 current "" out []]
    (cond (nil? c) (conj out current)
          (and (= \, c) (zero? depth)) (recur more depth "" (conj out current))
          :else (recur more (case c \( (inc depth) \) (dec depth) depth) (str current c) out))))

(defn- tokens
  "Whitespace-separated tokens, keeping function calls whole."
  [s]
  (re-seq #"[\w.+%-]+\([^)]*\)|[^\s]+" (str/trim s)))

(def ^:private directions #{"normal" "reverse" "alternate" "alternate-reverse"})

(def ^:private fill-modes #{"none" "forwards" "backwards" "both"})

(defn- parse-one [s]
  (reduce (fn [a token]
            (let [lower (str/lower-case token)]
              (cond
                (and (nil? (:duration a)) (parse-time token)) (assoc a :duration (parse-time token))
                (and (:duration a) (= ::unset (:delay a ::unset)) (parse-time token)) (assoc a :delay (parse-time token))
                (and (nil? (:timing a)) (parse-timing token)) (assoc a :timing (parse-timing token))
                (and (nil? (:direction a)) (directions lower)) (assoc a :direction (keyword lower))
                (and (nil? (:fill a)) (fill-modes lower)) (assoc a :fill (keyword lower))
                (and (nil? (:iterations a)) (= "infinite" lower)) (assoc a :iterations ##Inf)
                (and (nil? (:iterations a)) (some-> (parse-number token) (>= 0))) (assoc a :iterations (parse-number token))
                (and (nil? (:play-state a)) (#{"running" "paused"} lower)) (assoc a :play-state (keyword lower))
                (nil? (:name a)) (assoc a :name (unquote-name token))
                :else (update a :unknown (fnil conj []) token))))
          {} (tokens s)))

(def defaults
  {:duration {:ms 0.0} :delay {:ms 0.0} :timing {:type :cubic-bezier :points [0.25 0.1 0.25 1.0]}
   :iterations 1.0 :direction :normal :fill :none :play-state :running})

(defn parse-animation
  "The first animation of a CSS animation shorthand value (or of the
  `animation` declaration in a declaration block), with CSS defaults
  filled in: {:name :duration :delay :timing :iterations :direction :fill}."
  [s]
  (let [s (strip-comments s)
        s (if-let [v (get (declarations s) "animation")] v s)]
    (merge defaults (parse-one (first (split-top-level s))))))

;; ---------------------------------------------------------------------------
;; Sampling

(defn- lerp [a b t] (+ a (* (- b a) t)))

(defn- mix-color
  "Premultiplied sRGB mix; an overshooting curve clamps alpha, then the
  channels (CSS Color 4, \"Interpolating with alpha\")."
  [[r1 g1 b1 a1] [r2 g2 b2 a2] t]
  (let [raw (lerp a1 a2 t)
        a (clamp 0.0 1.0 raw)
        channel #(clamp 0.0 255.0 (/ (lerp (* %1 a1) (* %2 a2) t) raw))]
    (if (<= raw 0.0)
      [0.0 0.0 0.0 0.0]
      [(channel r1 r2) (channel g1 g2) (channel b1 b2) a])))

(defn- mix [prop a b t] (if (= :opacity prop) (clamp 0.0 1.0 (lerp a b t)) (mix-color a b t)))

(defn- property-value
  "The value of prop at keyframe progress p: between the keyframes that set
  it (the element's base value, base, standing in at 0% and 100% when they
  don't), eased by the timing function of the interval's first keyframe or
  the animation's own."
  [frames prop p timing base before?]
  (let [set (filterv #(contains? (:props %) prop) frames)
        set (cond-> set
              (and (some? (get base prop)) (not= 0.0 (:offset (first set))))
              (->> (into [{:offset 0.0 :props {prop (get base prop)}}]))
              (and (some? (get base prop)) (not= 1.0 (:offset (peek set))))
              (conj {:offset 1.0 :props {prop (get base prop)}}))]
    (when (seq set)
      ;; The interval starts at the last keyframe at or before p, short of 100%
      ;; (Web Animations 1, "the effect value of a keyframe effect").
      (let [i (last (keep-indexed (fn [i f] (when (and (<= (:offset f) p) (< (:offset f) 1.0)) i)) set))
            from (if i (nth set i) (first set))
            to (if i (get set (inc i) from) from)
            span (- (:offset to) (:offset from))
            local (if (pos? span) (clamp 0.0 1.0 (/ (- p (:offset from)) span)) 0.0)
            curve (or (:timing from) timing)
            eased (if (= :steps (:type curve)) (steps curve local before?) (ease curve local))]
        (mix prop (get-in from [:props prop]) (get-in to [:props prop]) eased)))))

(defn- props-of [frames] (into #{} (mapcat (comp keys :props)) frames))

(defn progress
  "Where the animation is at a moment: {:progress 0-1 :iteration n} through
  its keyframes, :before or :after when outside its active interval and its
  fill mode holds no value there (nil then). context: {:time-ms} for a
  clock animation, {:beat :beats-per-bar :bpm} for a musical one (a musical
  duration counts beats; a delay in seconds needs :bpm)."
  [{:keys [duration delay iterations direction fill]} context]
  (let [beats? (musical? duration)
        now (if beats? (double (:beat context 0.0)) (double (:time-ms context 0.0)))
        d (if beats? (in-beats duration context) (in-ms duration context))
        start (if beats? (in-beats delay context) (in-ms delay context))
        _ (when-not (and d start)
            (throw (ex-info "Mixing seconds and beats needs the tempo (:bpm)" {:duration duration :delay delay})))
        t (- now start)
        n (double iterations)
        ;; Zero either way is zero, not 0 x infinity (Web Animations 1).
        active (if (or (zero? d) (zero? n)) 0.0 (* d n))
        phase (cond (neg? t) :before (and (>= t active) (not (infinite? active))) :after :else :active)
        overall (cond (zero? d) (if (= :before phase) 0.0 n)
                      (= :before phase) 0.0
                      (= :after phase) n
                      :else (/ t d))
        end? (and (= :after phase) (pos? n) (not (infinite? n)) (zero? (mod n 1.0)))
        iteration (cond (infinite? overall) ##Inf end? (dec n) :else (Math/floor overall))
        simple (cond (infinite? overall) 1.0 end? 1.0 :else (- overall (Math/floor overall)))
        forward? (if (infinite? iteration)
                   true
                   (case direction
                     :normal true :reverse false
                     :alternate (even? (long iteration)) :alternate-reverse (odd? (long iteration))))]
    (when (or (= :active phase)
              (and (= :before phase) (#{:backwards :both} fill))
              (and (= :after phase) (#{:forwards :both} fill)))
      ;; The before flag of CSS step easing (Web Animations, "transformed progress").
      {:progress (if forward? simple (- 1.0 simple)) :iteration (if (infinite? iteration) iteration (long iteration))
       :before? (boolean (or (and (= :before phase) forward?) (and (= :after phase) (not forward?))))})))

(defn sample
  "{prop value} of animation (parse-animation) over its keyframes (one
  entry of parse-keyframes) at a moment (see progress), or nil when it
  shows nothing there. base: the element's own {prop value}, used where a
  property has no 0% or 100% keyframe."
  ([animation frames context] (sample animation frames context {}))
  ([animation frames context base]
   (when-let [{p :progress before? :before?} (progress animation context)]
     (into {} (keep (fn [prop] (some->> (property-value frames prop p (:timing animation) base before?) (vector prop))))
           (props-of frames)))))

;; ---------------------------------------------------------------------------
;; Writing CSS

(defn timing-css
  "CSS for a curve, by keyword where one names it."
  [curve]
  (cond (some (fn [[k c]] (when (= c curve) k)) keyword-curves) (some (fn [[k c]] (when (= c curve) k)) keyword-curves)
        (= :cubic-bezier (:type curve)) (str "cubic-bezier(" (str/join ", " (:points curve)) ")")
        (= :steps (:type curve)) (str "steps(" (:count curve) ", " (name (:position curve)) ")")
        :else (throw (ex-info "This curve has no CSS form" {:curve curve}))))

(defn- value-css [prop v]
  (if (= :opacity prop) (str v) (rgb-css v)))

(defn keyframes-css
  "@keyframes name { ... } for parsed keyframes."
  [name frames]
  (str "@keyframes " name " {\n"
       (apply str (for [{:keys [offset props timing]} frames]
                    (str "  " (/ (Math/round (* 100000.0 offset)) 1000.0) "% { "
                         (str/join " " (concat (for [[prop v] (sort-by key props)]
                                                 (str (some (fn [[css p]] (when (and (= p prop) (not= "background" css)) css)) properties)
                                                      ": " (value-css prop v) ";"))
                                               (when timing [(str "animation-timing-function: " (timing-css timing) ";")])))
                         " }\n")))
       "}"))

(defn animation-css
  "The animation shorthand for a parsed animation; musical times become
  seconds at context's :bpm (and :beats-per-bar), or stay beats and bars
  with :musical-units? true. :short? true leaves out values that are the
  CSS defaults."
  ([animation] (animation-css animation {}))
  ([{:keys [name duration delay timing iterations direction fill play-state]} context]
   (let [lower (str/lower-case (str name))
         ;; A name that reads as a keyword needs every value before it to stay a name.
         short? (and (:short? context)
                     (not (or (directions lower) (fill-modes lower) (#{"infinite" "running" "paused"} lower)
                              (parse-timing lower) (parse-time lower))))
         default? (fn [k v] (and short? (= v (get defaults k))))
         delay? (not (and short? (zero? (double (or (:ms delay) (:beats delay) (:bars delay) 0)))))]
     ;; The name last, so one like \"reverse\" stays a name (CSS Animations 1).
     (str/join " " (remove nil? [(time-css duration context) (timing-css timing) (when delay? (time-css delay context))
                                 (when-not (and short? (== 1 (double iterations)))
                                   (if (infinite? (double iterations)) "infinite" (number-css iterations)))
                                 (when-not (default? :direction direction) (clojure.core/name direction))
                                 (when-not (default? :fill fill) (clojure.core/name fill))
                                 (when-not (default? :play-state (or play-state :running)) (clojure.core/name (or play-state :running)))
                                 name])))))

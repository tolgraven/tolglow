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
              {:beat 2.5 :beats-per-bar 4})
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
  "The CSS colour keywords this parser knows (sRGB 0-255)."
  {"black" [0 0 0] "white" [255 255 255] "red" [255 0 0] "lime" [0 255 0] "green" [0 128 0]
   "blue" [0 0 255] "yellow" [255 255 0] "cyan" [0 255 255] "aqua" [0 255 255] "magenta" [255 0 255]
   "fuchsia" [255 0 255] "orange" [255 165 0] "purple" [128 0 128] "pink" [255 192 203]
   "gray" [128 128 128] "grey" [128 128 128] "silver" [192 192 192] "maroon" [128 0 0] "navy" [0 0 128]
   "teal" [0 128 128] "olive" [128 128 0] "gold" [255 215 0] "indigo" [75 0 130] "violet" [238 130 238]
   "crimson" [220 20 60] "coral" [255 127 80] "salmon" [250 128 114] "tomato" [255 99 71]
   "turquoise" [64 224 208] "skyblue" [135 206 235] "royalblue" [65 105 225]})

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
            (let [rgb (mapv #(some->> % channel (clamp 0.0 255.0)) [a b c])]
              (when (every? some? rgb) (conj rgb (if d (some->> (alpha d) (clamp 0.0 1.0)) 1.0))))
            (let [h (some-> a (str/replace #"deg$" "") parse-number)
                  sat (some-> b (str/replace #"%$" "") parse-number)
                  light (some-> c (str/replace #"%$" "") parse-number)]
              (when (and h sat light)
                (conj (hue->rgb h (/ sat 100.0) (/ light 100.0)) (if d (some->> (alpha d) (clamp 0.0 1.0)) 1.0))))))
        (some-> (named-colors s) (->> (mapv double)) (conj 1.0))))))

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
                n (some-> n parse-number long)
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
  [t {:keys [beats-per-bar bpm] :or {beats-per-bar 4}}]
  (cond (:beats t) (double (:beats t))
        (:bars t) (* (double (:bars t)) beats-per-bar)
        (and (:ms t) bpm (pos? bpm)) (/ (* (double (:ms t)) bpm) 60000.0)
        (zero? (double (:ms t 0))) 0.0))

(defn- in-ms [t {:keys [bpm] :as context}]
  (if (:ms t)
    (double (:ms t))
    (when (and bpm (pos? bpm))
      (when-let [beats (in-beats t context)] (/ (* beats 60000.0) bpm)))))

(defn- time-css [t context]
  (if-let [ms (in-ms t context)]
    (str (/ (Math/round (* 1000.0 ms)) 1000000.0) "s")
    (throw (ex-info "A musical time needs a tempo (:bpm) to become CSS" {:time t}))))

;; ---------------------------------------------------------------------------
;; Parsing

(defn- strip-comments [css] (str/replace (str css) #"(?s)/\*.*?\*/" ""))

(defn- declarations
  "\"color: red; opacity: .5\" -> {\"color\" \"red\" \"opacity\" \".5\"}, keeping
  commas and parentheses inside values."
  [body]
  (into {} (keep (fn [decl]
                   (let [[k v] (str/split decl #":" 2)]
                     (when (and k v (not (str/blank? k)))
                       [(str/lower-case (str/trim k)) (str/trim (str/replace v #"(?i)!important" ""))]))))
        (str/split (str body) #";")))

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

(defn- keyframe-props [decls]
  (into {} (keep (fn [[k v]]
                   (when-let [prop (properties k)]
                     (if (= :opacity prop)
                       (some->> (alpha v) (clamp 0.0 1.0) (vector prop))
                       (some->> (parse-color v) (vector prop))))))
        decls))

(defn- offset [selector]
  (case (str/lower-case (str/trim selector))
    "from" 0.0 "to" 1.0
    (when-let [[_ n] (re-matches #"([+-]?(?:\d+\.?\d*|\.\d+))%" (str/trim selector))]
      (let [p (/ (parse-number n) 100.0)] (when (<= 0.0 p 1.0) p)))))

(defn parse-keyframes
  "{name [{:offset 0-1 :props {:color [r g b a] ...} :timing curve-or-nil} ...]}
  for each @keyframes in css, keyframes sorted by offset; a selector list
  repeats its block, and blocks at the same offset merge, later winning."
  [css]
  (into {}
        (keep (fn [[prelude body]]
                (when-let [[_ name] (re-matches #"(?is)@(?:-webkit-)?keyframes\s+(\S+)" prelude)]
                  [(str/replace name #"^['\"]|['\"]$" "")
                   (->> (blocks body)
                        (mapcat (fn [[selectors decls]]
                                  (let [decls (declarations decls)
                                        frame {:props (keyframe-props decls)
                                               :timing (some-> (get decls "animation-timing-function") parse-timing)}]
                                    (keep #(some->> (offset %) (assoc frame :offset)) (str/split selectors #",")))))
                        (reduce (fn [m {:keys [offset props timing]}]
                                  (update m offset (fn [f] (cond-> (update (or f {:offset offset :props {}}) :props merge props)
                                                             timing (assoc :timing timing)))))
                                (sorted-map))
                        vals vec)])))
        (blocks (strip-comments css))))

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
                (and (nil? (:iterations a)) (parse-number token)) (assoc a :iterations (parse-number token))
                (#{"running" "paused"} lower) (assoc a :play-state (keyword lower))
                (nil? (:name a)) (assoc a :name token)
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

(defn- mix-color [[r1 g1 b1 a1] [r2 g2 b2 a2] t]
  (let [a (lerp a1 a2 t)]
    (if (zero? a)
      [0.0 0.0 0.0 0.0]
      [(/ (lerp (* r1 a1) (* r2 a2) t) a) (/ (lerp (* g1 a1) (* g2 a2) t) a) (/ (lerp (* b1 a1) (* b2 a2) t) a) a])))

(defn- mix [prop a b t] (if (= :opacity prop) (lerp a b t) (mix-color a b t)))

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
      (let [[from to] (or (first (keep (fn [[a b]] (when (<= (:offset a) p (:offset b)) [a b])) (partition 2 1 set)))
                          (if (< p (:offset (first set))) [(first set) (first set)] [(peek set) (peek set)]))
            span (- (:offset to) (:offset from))
            local (if (pos? span) (/ (- p (:offset from)) span) 0.0)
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
        active (* d n)
        phase (cond (neg? t) :before (and (>= t active) (not (infinite? active))) :after :else :active)
        overall (cond (zero? d) (if (= :before phase) 0.0 n)
                      (= :before phase) 0.0
                      (= :after phase) n
                      :else (/ t d))
        iteration (if (and (= :after phase) (pos? n) (zero? (mod n 1.0))) (dec n) (Math/floor overall))
        simple (if (and (= :after phase) (pos? n) (zero? (mod n 1.0))) 1.0 (- overall (Math/floor overall)))
        forward? (case direction
                   :normal true :reverse false
                   :alternate (even? (long iteration)) :alternate-reverse (odd? (long iteration)))]
    (when (or (= :active phase)
              (and (= :before phase) (#{:backwards :both} fill))
              (and (= :after phase) (#{:forwards :both} fill)))
      ;; The before flag of CSS step easing (Web Animations, "transformed progress").
      {:progress (if forward? simple (- 1.0 simple)) :iteration (long iteration)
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

(defn timing-css [curve]
  (cond (= :linear curve) "linear"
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
  seconds at context's :bpm (and :beats-per-bar)."
  ([animation] (animation-css animation {}))
  ([{:keys [name duration delay timing iterations direction fill]} context]
   (str/join " " [name (time-css duration context) (timing-css timing) (time-css delay context)
                  (if (infinite? (double iterations)) "infinite" (str iterations))
                  (clojure.core/name direction) (clojure.core/name fill)])))

(ns tolglow.studio.dmx-map
  "Which rig fixture owns each DMX slot of a universe, and how the Debug DMX
  view draws each channel's function. Pure data; addresses follow Afterglow's
  patch compiler: offsets are 1-based from :address, a span crossing slot 512
  carries into the next universe, and :footprint reserves its whole span."
  (:require [clojure.string :as str]))

(def columns 8)

(def bank-size 64)

;; Additive emitters: drawn as a fader fill in a faded version of their light.
;; [short label, CSS tint]. Tints are mid-lightness, low-chroma oklch so a
;; full channel reads as its colour without glowing like 0 0 255.
(def emitters
  {:red ["R" "oklch(.66 .13 25)"] :green ["G" "oklch(.72 .12 148)"] :blue ["B" "oklch(.62 .12 262)"]
   :white ["W" "oklch(.9 .012 95)"] :warm-white ["WW" "oklch(.86 .045 75)"]
   :cold-white ["CW" "oklch(.88 .025 235)"] :cool-white ["CW" "oklch(.88 .025 235)"]
   :amber ["A" "oklch(.77 .12 68)"] :yellow ["Y" "oklch(.86 .11 100)"] :lime ["L" "oklch(.83 .13 128)"]
   :cyan ["C" "oklch(.78 .09 198)"] :magenta ["M" "oklch(.67 .13 345)"] :orange ["O" "oklch(.73 .12 50)"]
   :indigo ["I" "oklch(.55 .12 280)"] :uv ["UV" "oklch(.6 .14 300)"]})

;; Functional channels: an icon and a drawing kind instead of a colour.
;; kind :intensity = fill, :position = marker line, :strobe = hatched fill,
;; :hue = tint follows the value, everything else = bottom level bar.
(def ^:private functions
  [[#"^(dimmer|master|intensity)" {:kind :intensity :label "Dim" :icon "sun-dim"}]
   [#"^(strobe|shutter)" {:kind :strobe :icon "zap"}]
   [#"^pan-?tilt-?speed|^movement-speed|speed$" {:kind :control :label "Spd" :icon "gauge"}]
   [#"^pan" {:kind :position :axis :x :label "Pan" :icon "move-horizontal"}]
   [#"^tilt" {:kind :position :axis :y :label "Tilt" :icon "move-vertical"}]
   [#"^hue" {:kind :hue :label "Hue" :icon "palette"}]
   [#"^(saturation|color|colour|cto|ctb|ctc)" {:kind :color :icon "palette"}]
   [#"^(focus|zoom|iris|frost|prism|gobo|beam|edge)" {:kind :beam :icon "aperture"}]
   [#"^(fog|haze|pump)" {:kind :atmosphere :label "Fog" :icon "cloud-fog"}]
   [#"^fan" {:kind :atmosphere :label "Fan" :icon "wind"}]])

(defn label
  "Readable attribute name: :warm-white -> \"Warm white\"."
  [attribute]
  (if (= :uv attribute) "UV" (str/capitalize (str/replace (name attribute) "-" " "))))

(def ^:private labels
  {:saturation "Sat" :shutter "Shutter" :strobe "Strobe" :color-wheel "Wheel" :color-temperature "CCT"})

(defn- short-label [attribute]
  (let [words (str/split (name attribute) #"-")]
    (or (get labels attribute)
        (if (= 1 (count words))
          (let [w (first words)] (str/capitalize (if (< 5 (count w)) (subs w 0 4) w)))
          (str/upper-case (apply str (map first (take 3 words))))))))

(defn channel-style
  "How to draw one attribute: {:kind :label :tint|:icon [:axis]}."
  [attribute]
  (let [n (name attribute)]
    (if-let [[label tint] (get emitters attribute)]
      {:kind :emitter :label label :tint tint}
      (or (some (fn [[re style]]
                  (when (re-find re n)
                    (cond-> style (nil? (:label style)) (assoc :label (short-label attribute)))))
                functions)
          {:kind :control :label (short-label attribute) :icon "settings-2"}))))

(defn- channel-spec [spec]
  (cond (integer? spec) {:offset spec}
        (and (vector? spec) (= 2 (count spec))) {:offset (first spec) :fine-offset (second spec)}
        (map? spec) spec))

(defn- linear-slot
  "Absolute slot index (universe * 512 + 0-based channel) of a 1-based offset."
  [{:keys [universe address]} offset]
  (+ (* 512 universe) (dec address) (dec offset)))

(defn display-name
  "A fixture's name, else its ID without a keyword colon."
  [{:keys [id name]}]
  (or name (if (keyword? id) (subs (str id) 1) (str id))))

(defn universe-slots
  "Vector of 512 entries for `universe`: nil, or {:fixture n :order n :id
  :name :attribute :part :style} where :part is :coarse, :fine or :reserved
  (a footprint channel with no mapped attribute), :order numbers fixtures by
  first slot in this universe, and :before?/:after? mark a fixture whose span
  starts in an earlier universe or runs on into the next. The first claim
  wins on collisions, which a valid rig never has."
  [fixtures universe]
  (let [base (* 512 universe)
        slots
        (reduce
         (fn [slots [index {:keys [channels footprint] :as fixture}]]
           (if-not (and (integer? (:universe fixture)) (integer? (:address fixture)) (map? channels))
             slots
             (let [claims (concat
                           (for [[attribute spec] (sort-by (comp str key) channels)
                                 :let [{:keys [offset fine-offset]} (channel-spec spec)]
                                 [part o] [[:coarse offset] [:fine fine-offset]]
                                 :when (and (integer? o) (pos? o))]
                             [(linear-slot fixture o) {:attribute attribute :part part
                                                       :style (channel-style attribute)}])
                           (when (and (integer? footprint) (pos? footprint))
                             (for [o (range 1 (inc footprint))]
                               [(linear-slot fixture o) {:part :reserved}])))
                   linear (map first claims)
                   owner {:fixture index :id (:id fixture) :name (display-name fixture)
                          :before? (boolean (some #(< % base) linear))
                          :after? (boolean (some #(> % (+ base 511)) linear))}]
               (reduce (fn [slots [slot claim]]
                         (let [i (- slot base)]
                           (if (and (<= 0 i 511) (nil? (nth slots i))) (assoc slots i (merge owner claim)) slots)))
                       slots claims))))
         (vec (repeat 512 nil))
         (map-indexed vector fixtures))
        order (zipmap (distinct (keep :fixture slots)) (range))]
    (mapv #(some-> % (assoc :order (order (:fixture %)))) slots)))

(defn bank-runs
  "Contiguous runs of one fixture's channels inside a bank, cut at row ends:
  [{:fixture :order :id :name :row :column :span :continued? :continues?}].
  A run is continued? when the same fixture owns the slot just before it
  (previous row, bank or universe) and continues? when it owns the one after."
  [slots start]
  (let [owner #(when (<= 0 % 511) (:fixture (nth slots %)))]
    (->> (range start (min 512 (+ start bank-size)))
         (partition-by (fn [i] [(quot (- i start) columns) (owner i)]))
         (keep (fn [run]
                 (let [first-i (first run) last-i (last run) fixture (owner first-i)]
                   (when fixture
                     (merge (select-keys (nth slots first-i) [:fixture :order :id :name])
                            {:row (quot (- first-i start) columns) :column (mod (- first-i start) columns)
                             :span (count run)
                             :continued? (or (= fixture (owner (dec first-i)))
                                             (and (zero? first-i) (:before? (nth slots first-i))))
                             :continues? (or (= fixture (owner (inc last-i)))
                                             (and (= 511 last-i) (:after? (nth slots last-i))))})))))
         vec)))

(defn bank-label
  "Bank picker text: the channel range and the fixtures starting in it."
  [slots bank]
  (let [start (* bank bank-size)
        names (->> (bank-runs slots start) (remove :continued?)
                   (map :name) distinct)]
    (str (inc start) "–" (+ start bank-size)
         (when (seq names)
           (str ": " (str/join ", " (take 3 names)) (when (< 3 (count names)) (str " +" (- (count names) 3))))))))

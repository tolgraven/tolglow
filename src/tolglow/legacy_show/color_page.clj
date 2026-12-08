(ns tolglow.legacy-show.color-page
  "The legacy colour pages (`tolglow.page/color`, pages [0 1] and [1 1]) and
  the modulator page (`tolglow.page/modulator`, page [2 2]) as native effects
  on the 2023 gig rig (#1483), in the cell format of
  `tolglow.legacy-show.movement`.

  The colour page put a `tolglow.cue/color` per group (column) and colour
  (row). The modulator page held four cues that transformed every colour
  beneath them."
  (:require [clojure.string :as str]
            [tolglow.effects :as fx]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.dimmer :as dimmer]
            [tolglow.legacy-show.ir :as ir :refer [p]]
            [tolglow.legacy-show.rig :as rig]))

(defn- look [id options & layers]
  (apply fx/effect id (merge {:duration {:bars 4}} options) layers))

(defn- cell
  ([at effect cue legacy] (cell at effect cue legacy {}))
  ([at effect {:keys [color] :as cue} legacy extra]
   (merge {:at at :effect effect :legacy legacy
           :cue (-> cue (dissoc :color) (assoc :swatch (colors/hex color)))}
          extra)))

(defn- skip [at legacy reason] {:at at :legacy legacy :skip reason})

(def page-colors
  "The default `colors` of `tolglow.page/color`, one per row from the bottom.
  The legacy page spread each with `color/like`; the import takes the named
  colour so the show replays the same."
  [:royalblue :purple :orange :red :forestgreen :pink :white :black])

(defn- group-key [group] (if group (name group) "all"))

(defn- group-label [group] (if group (str/capitalize (name group)) "All"))

(defn color-effect
  "`tolglow.cue/color`: the group's colour set to `:color` (the legacy cue's
  colour variable), faded by `:alpha`. Colour replaces what is beneath, as
  Afterglow's colour effect did."
  [group color suffix]
  (look (keyword (str "color-" (group-key group) "-" (name color) suffix))
        {:name (str (group-label group) " " (name color)) :targets (rig/resolve-name group)
         :params {:color (fx/parameter (colors/rgb color)) :alpha [1.0 0.0 1.0]}}
        (fx/color (fx/multiply (p :color) (p :alpha)))))

(defn- unpatched [group] (str (name group) " was not patched at the 2023 gig."))

(defn color-page
  "Cells of `tolglow.page/color` for `groups` (nil is all fixtures), effect IDs
  ending in `suffix`. Column i is group i, row j colour j, at priority i * j."
  [groups suffix]
  (vec
   (for [[i group] (map-indexed vector groups)
         [j color] (map-indexed vector page-colors)
         :let [at [i j]
               legacy (str "tolglow.cue/color " (if group (str group) "nil") " " color
                           " :priority " (* i j))]]
     (if (seq (rig/resolve-name group))
       (cell at (color-effect group color suffix)
             {:name (str (group-label group) " " (name color)) :color color :tags [:color]
              :priority (* i j) :effect-key (dimmer/effect-key group "color")}
             legacy)
       (skip at legacy (unpatched group))))))

(def main-page
  "Page [0 1]: all fixtures, then each legacy group."
  (color-page (into [nil] dimmer/legacy-groups) ""))

(def units-page
  "Page [1 1]: a column per main fixture unit."
  (color-page dimmer/main-fixture-units "-units"))

;; ------------------------------------------------------------------ modulator
;;
;; The legacy transformers (`tolglow.fx/sat-transformer`, `color-transformer`)
;; added to the HSL saturation, lightness and hue (radians, thi.ng's
;; `rotate-hue`) of every colour beneath. A layer can only grade a colour
;; (`:color-grade`: dim, desaturate, turn hue) or raise its saturation toward a
;; floor (`:color-guard`), so each cue's colour output carries the settings
;; and its layer program applies them.

(def ^:private previous {:op :previous :attribute :color :default [0.0 0.0 0.0]})

(def ^:private incoming {:op :incoming :attribute :color})

(defn- op [operator a b] {:op operator :args [a b]})

(def ^:private raise-layer
  "Raise the colour beneath toward the saturation floor in the output's red
  component."
  {:transforms [{:attribute :color
                 :value (op :color-guard previous (op :multiply incoming [1.0 0.0 0.0]))}]})

(def ^:private grade-layer
  "Grade the colour beneath by the output's `[dim desaturate hue-turns]`."
  {:transforms [{:attribute :color :value (op :color-grade previous incoming)}]})

(def ^:private signed-saturation-layer
  "Add a signed saturation: the output's red raises the colour toward that
  saturation floor, its green desaturates it."
  {:transforms [{:attribute :color
                 :value (op :color-guard previous (op :multiply incoming [1.0 0.0 0.0]))}
                {:attribute :color
                 :value (op :color-grade {:op :field :attribute :color} (op :multiply incoming [0.0 1.0 0.0]))}]})

(defn- modulator [id name params layer color]
  (look id {:name name :targets rig/all-fixtures :params params :layer layer :post-effect? true}
        (fx/color color)))

(defn- lfo
  "`param/auto-vm` of `type` between `:min` and `:max` on the transport,
  offset by `phase`."
  [type phase]
  (let [cycles (fx/add (ir/accumulator :lfo (ir/ratio)) phase)
        wave (case type
               "sawtooth" (ir/unit-saw cycles)
               "square" (ir/unit-square cycles (ir/maximum (p :width) 1.0e-3))
               "sine" (ir/unit-sine cycles))]
    (ir/lerp (p :min) (p :max) wave)))

(def ^:private beats-cycles {:beats [4.0 1.0 32.0] :cycles [1.0 1.0 8.0]})

(defn- radians->turns [x] (fx/divide x (* 2.0 Math/PI)))

(def saturation-saw
  "`:transform-saturation-saw`: saturation added by a rising sawtooth between
  `:min` and `:max` (0-1, the legacy `:min-num`/`:max-num`): grey colours
  stay, coloured ones saturate toward the saw's value."
  (modulator :modulator-saturation-saw "Saturation saw"
             (merge beats-cycles {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0]})
             raise-layer
             (fx/rgb (fx/clamp (lfo "sawtooth" 0.0)) 0.0 0.0)))

(def saturation-square
  "`:transform-saturation-square`: saturation added by a square wave between
  `:min` and `:max` (−30 and 10), clamped to −1..1 as `sat-transformer` did,
  so with the defaults colours are fully saturated for the first `:width` of
  each cycle and grey for the rest."
  (modulator :modulator-saturation-square "Saturation square"
             (merge beats-cycles {:min [-30.0 -100.0 100.0] :max [10.0 -100.0 100.0]
                                  :width [0.25 0.0 1.0] :phase [0.0 0.0 1.0]})
             signed-saturation-layer
             (let [signed (fx/clamp (lfo "square" (p :phase)) -1.0 1.0)]
               (fx/rgb (fx/clamp signed) (fx/clamp (fx/subtract 0.0 signed)) 0.0))))

(def hsl
  "`:transform-hsl`: turn every colour's hue by `:hue` radians, and take away
  `:saturation` and `:lightness` where they are negative. The grade scales
  and desaturates rather than shifting HSL, and cannot add either."
  (modulator :modulator-hsl "HSL"
             {:hue [0.0 -1.0 1.0] :saturation [0.0 -0.5 0.5] :lightness [0.0 -0.5 0.5]}
             grade-layer
             (fx/rgb (fx/clamp (fx/subtract 0.0 (p :lightness)))
                     (fx/clamp (fx/subtract 0.0 (p :saturation)))
                     (ir/fract (radians->turns (p :hue))))))

(def hue-sine
  "`:transform-hue`: every colour's hue swings by a sine between `:min` and
  `:max` (−30 and 30), in radians as thi.ng's `rotate-hue` read them, so the
  defaults spin the hue round several times a cycle."
  (modulator :modulator-hue-sine "Hue sine"
             (merge beats-cycles {:min [-30.0 -720.0 720.0] :max [30.0 -720.0 720.0] :phase [0.0 0.0 1.0]})
             grade-layer
             (fx/rgb 0.0 0.0 (ir/fract (radians->turns (lfo "sine" (p :phase)))))))

(def modulator-page
  "Cells of `tolglow.page/modulator` (page [2 2] of the legacy grid)."
  [(cell [3 4] saturation-saw {:name "Saturation saw" :color :white :tags [:color] :priority 10000 :effect-key :transform-saturation-saw}
         "tolglow.page/modulator :transform-saturation-saw (sat-transformer, sawtooth)")
   (cell [3 2] saturation-square {:name "Saturation square" :color :white :tags [:color] :priority 10000 :effect-key :transform-saturation-square}
         "tolglow.page/modulator :transform-saturation-square (sat-transformer, square)")
   (cell [3 1] hsl {:name "HSL" :color :white :tags [:color] :priority 30000 :effect-key :transform-hsl}
         "tolglow.page/modulator :transform-hsl (color-transformer :h :s :l)")
   (cell [3 0] hue-sine {:name "Hue sine" :color :mediumpurple4 :tags [:color] :priority 30000 :effect-key :transform-hue}
         "tolglow.page/modulator :transform-hue (color-transformer :h sine)")])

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
              :priority (* i j)}
             legacy)
       (skip at legacy (unpatched group))))))

(def main-page
  "Page [0 1]: all fixtures, then each legacy group."
  (color-page (into [nil] dimmer/legacy-groups) ""))

(def units-page
  "Page [1 1]: a column per main fixture unit."
  (color-page dimmer/main-fixture-units "-units"))

;; ------------------------------------------------------------------ modulator

(def ^:private grade-layer
  "Replaces the colour beneath with `:color-grade` of it: this effect's
  colour output carries `[dim desaturate hue-turns]`."
  {:transforms [{:attribute :color
                 :value {:op :color-grade
                         :args [{:op :previous :attribute :color :default [0.0 0.0 0.0]}
                                {:op :incoming :attribute :color}]}}]})

(defn- grade
  "A modulator cue: every head's colour beneath graded by `dim`, `desaturate`
  and `hue` (turns)."
  [id name params dim desaturate hue]
  (look id {:name name :targets rig/all-fixtures :params params :layer grade-layer :post-effect? true}
        (fx/color (fx/rgb (fx/clamp dim) (fx/clamp desaturate) (ir/fract hue)))))

(defn- lfo
  "`param/auto-vm` of `type` between `:min` and `:max` on the transport."
  [type]
  (let [cycles (fx/add (ir/accumulator :lfo (ir/ratio)) (p :phase))
        wave (case type
               "sawtooth" (ir/unit-saw cycles)
               "square" (ir/unit-square cycles (fx/divide 1.0 (ir/maximum (p :width) 1.0)))
               "sine" (ir/unit-sine cycles))]
    (ir/lerp (p :min) (p :max) wave)))

(def ^:private lfo-params {:beats [4.0 1.0 32.0] :cycles [1.0 1.0 8.0] :phase [0.0 0.0 1.0]})

(def saturation-saw
  "`:transform-saturation-saw`: a sawtooth between `:min` and `:max` (0-1)
  desaturating every colour, as `sat-transformer`'s docstring describes
  (saturated at the start of the cycle, washed out by its end)."
  (grade :modulator-saturation-saw "Saturation saw"
         (merge lfo-params {:min [0.0 0.0 1.0] :max [1.0 0.0 1.0]})
         0.0 (lfo "sawtooth") 0.0))

(def saturation-square
  "`:transform-saturation-square`: a square wave between `:min` and `:max`
  percent of saturation (−30 and 10). Negative values desaturate; the colour
  grade cannot add saturation, so positive ones leave the colour."
  (grade :modulator-saturation-square "Saturation square"
         (merge lfo-params {:min [-30.0 -100.0 100.0] :max [10.0 -100.0 100.0] :width [4.0 1.0 16.0]})
         0.0 (fx/divide (ir/maximum (fx/subtract 0.0 (lfo "square")) 0.0) 100.0) 0.0))

(def hsl
  "`:transform-hsl`: turn every colour's hue by `:hue` turns, and take away
  `:saturation` and `:lightness` where they are negative (the colour grade
  cannot add either)."
  (grade :modulator-hsl "HSL"
         {:hue [0.0 -1.0 1.0] :saturation [0.0 -0.5 0.5] :lightness [0.0 -0.5 0.5]}
         (ir/maximum (fx/subtract 0.0 (p :lightness)) 0.0)
         (ir/maximum (fx/subtract 0.0 (p :saturation)) 0.0)
         (p :hue)))

(def hue-sine
  "`:transform-hue`: every colour's hue swings by a sine between `:min` and
  `:max` degrees (−30 and 30)."
  (grade :modulator-hue-sine "Hue sine"
         (merge lfo-params {:min [-30.0 -720.0 720.0] :max [30.0 -720.0 720.0]})
         0.0 0.0 (fx/divide (lfo "sine") 360.0)))

(def modulator-page
  "Cells of `tolglow.page/modulator` (page [2 2] of the legacy grid)."
  [(cell [3 4] saturation-saw {:name "Saturation saw" :color :white :tags [:color] :priority 10000}
         "tolglow.page/modulator :transform-saturation-saw (sat-transformer, sawtooth)")
   (cell [3 2] saturation-square {:name "Saturation square" :color :white :tags [:color] :priority 10000}
         "tolglow.page/modulator :transform-saturation-square (sat-transformer, square)")
   (cell [3 1] hsl {:name "HSL" :color :white :tags [:color] :priority 30000}
         "tolglow.page/modulator :transform-hsl (color-transformer :h :s :l)")
   (cell [3 0] hue-sine {:name "Hue sine" :color :mediumpurple4 :tags [:color] :priority 30000}
         "tolglow.page/modulator :transform-hue (color-transformer :h sine)")])

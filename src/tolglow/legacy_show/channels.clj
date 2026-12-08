(ns tolglow.legacy-show.channels
  "The legacy channel-control pages (`tolglow.page/channel-control`) as native
  effects on the 2023 gig rig (#1483), in the cell format of
  `tolglow.legacy-show.movement`.

  Each page put a column per channel type and a row per `tolglow.param/types`
  entry: `tolglow.cue/auto` with `tolglow.fx/channel`, which set that raw
  channel on every fixture that had it. Here each cue writes the channel's
  native attribute, untargeted, so it reaches exactly the heads that have the
  channel. Levels are the main dimmer page's oscillators (`dimmer/level`):
  the same variables, DMX bounds as unit levels."
  (:require [clojure.string :as str]
            [tolglow.compiler.capability :as capability]
            [tolglow.effects :as fx]
            [tolglow.legacy-show.colors :as colors]
            [tolglow.legacy-show.dimmer :as dimmer]
            [tolglow.legacy-show.ir :refer [p]]
            [tolglow.registry :as registry]
            [tolglow.venues.gig-2023 :as gig]))

(defn- cell [at effect {:keys [color] :as cue} legacy]
  {:at at :effect effect :legacy legacy
   :cue (-> cue (dissoc :color) (assoc :swatch (colors/hex color)))})

(defn- skip [at legacy reason] {:at at :legacy legacy :skip reason})

(def channel-pages
  "`tolglow.config/channel-pages`: the channel types of each page, one column each."
  {:pixtol [:attack :release :dimmer-attack :dimmer-release :bleed :noise :rotate-back :rotate-fwd]
   :global [:fog :movement-speed :pan :tilt :white :strobe :focus]
   :color [:red :green :blue :white :amber :uv]})

(def ^:private gig-fixtures (delay (gig/fixtures)))

(defn- heads-with [channel]
  (filterv #(capability/capable? % channel) @gig-fixtures))

(defn- unavailable
  "Why `channel` gets no cue on the gig rig, or nil when it does."
  [channel]
  (cond
    (#{:attack :release :dimmer-attack :dimmer-release :bleed :noise :rotate-back :rotate-fwd} channel)
    "A pixTol LED strip control channel; the strips were not patched at the 2023 gig."
    (not (registry/attributes channel))
    (str (name channel) " has no native output attribute, so a cue cannot write it "
         "(the moving heads' :movement-speed channel is not one).")
    (empty? (heads-with channel))
    (str "No fixture at the 2023 gig had a " (name channel) " channel.")))

(defn channel-effect
  "`tolglow.cue/auto` with `tolglow.fx/channel :ch-type channel`: the param
  type's level on `channel`, times `:alpha`. Like `fx/channel` it replaces
  what is beneath."
  [page channel type]
  (fx/effect (keyword (str "channel-" (name page) "-" (name channel) "-" type))
             {:name (str (str/capitalize (name channel)) " " (str/capitalize type))
              :duration {:bars 4}
              :params (assoc (dimmer/type-params type) :alpha [1.0 0.0 1.0])}
             (fx/output channel (fx/multiply (p :alpha) (dimmer/level type)))))

(defn page
  "Cells of `tolglow.page/channel-control` for the channels of `page`."
  [page]
  (vec
   (for [[x channel] (map-indexed vector (channel-pages page))
         [y [type color]] (map-indexed vector dimmer/param-types)
         :let [at [x y]
               legacy (str "tolglow.cue/auto nil \"" type "\" tolglow.fx/channel :ch-type " channel)]]
     (if-let [reason (unavailable channel)]
       (skip at legacy reason)
       (cell at (channel-effect page channel type)
             (cond-> {:name (str (str/capitalize (name channel)) " " (str/capitalize type)) :color color
                      :tags [:channel] :priority 10
                      ;; cue/auto keyed by channel and the printed tolglow.fx/channel
                      ;; function, so a channel's rows (and both :white columns) shared it.
                      :effect-key (dimmer/effect-key channel "channel")}
               (= "held" type) (assoc :launch-mode :held))
             legacy)))))

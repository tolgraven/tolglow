(ns tolglow.demo
  "Small declarative rig and cue library. Loading this namespace does no I/O."
  (:require [afterglow.control.model :as control]
            [tolglow.atmosphere.control :as fog-control]
            [tolglow.venue-fog :as venue-fog]))

(defn fixtures []
  (mapv (fn [i]
          {:id (keyword (str "head-" (inc i))) :name (str "Beam " (inc i))
           :position [(- (* i 1.1) 3.85) 3.5 -1.5]
           :universe 1 :address (inc (* i 12))
           :channels {:dimmer 1 :red 2 :green 3 :blue 4 :white 5
                      :pan [6 7] :tilt [8 9] :focus 10 :zoom 11 :strobe 12}
           :rgbw-policy :extract-min
           :capabilities #{:color :dimmer :movement :focus :strobe}})
        (range 8)))

;; A floor fog machine upstage left, blowing across the stage (#1531). One
;; DMX channel after the eight heads. 2100 m3/min is a large touring machine,
;; five times a mid-size club one, so that a press of Fog is plain to see: six
;; seconds at full adds 0.35 to the 600 m3 room. The duty limit is what venue
;; fog control may do by itself: half a second at full (0.03), then six
;; seconds off, far more than the standing haze's clearance takes.
(def fog-machine-id :fog-1)

(defn fog-machine []
  {:id fog-machine-id :name "Fog machine" :position [-4.9 0.35 -3.4]
   :universe 1 :address 97 :channels {:fog 1}
   :fogger {:flow-m3-min 2100 :mixing-seconds 8 :direction [1 0.2 0.45]
            :duty {:max-on-s 0.5 :min-off-s 6.0 :max-level 1.0}}})

;; Fog volume per m3 of room air the demo room stands at, and the attenuation
;; that is over the venue model's one-metre reference sightline at its default
;; extinction of 1.25 per metre: 1 - exp(-1.25 * 0.17). A thick haze: beams are
;; solid from every side and the far wall is nearly gone. Thicker than this the
;; fog between the audience and the stage dims the beams faster than it lights
;; them.
(def standing-haze 0.17)

(def standing-fog-level 0.19)

;; Half the band the hold keeps the level in. One burst raises the level by
;; about 0.03, so a narrower band would pump on every dip.
(def standing-fog-band 0.03)

(defn constant [value] {:op :const :value value})

(defn param [key] {:op :param :key key})

(def level {:type :number :default 0.7 :bounds [0.0 1.0]
            :recommended [0.15 0.85] :random {:enabled? true}})

(def colors
  [[:ember "Ember" [1.0 0.025 0.008] "#f45232"]
   [:merlot "Merlot" [0.65 0.015 0.07] "#ca365b"]
   [:orchid "Orchid" [0.45 0.08 0.58] "#b677d2"]
   [:indigo "Indigo" [0.06 0.08 0.6] "#6c77db"]
   [:ice "Ice" [0.2 0.65 0.72] "#69bac7"]
   [:sage "Sage" [0.18 0.55 0.32] "#82b58d"]
   [:amber "Amber" [1.0 0.3 0.025] "#dda647"]
   [:moon "Moon" [0.7 0.65 0.55] "#c9c1ae"]])

(defn definitions []
  (into
   (mapv (fn [[id title color swatch]]
           {:id id :version 1 :name title :swatch swatch :tags [:color :emission] :ui/layout :wash
            :duration {:bars 2} :release-duration {:beats 3/2}
            :params {:level level}
            :outputs {:color (constant color) :dimmer (param :level)}}) colors)
   [{:id :breathe :version 1 :name "Breathe" :swatch "#98d4bc"
     :tags [:intensity] :ui/layout :pulse :duration {:bars 2} :release-duration {:beats 3/2}
     :params {:level level :period {:type :number :default 8 :bounds [1/2 32] :unit :beats}}
     :outputs {:dimmer {:op :multiply :args [(param :level)
                                      {:op :add :args [(constant 0.5)
                                                       {:op :multiply :args [(constant 0.5)
                                                                        {:op :sin :args [{:op :multiply :args [(constant (* 2 Math/PI))
                                                                                                                   {:op :divide :args [{:op :beat} (param :period)]}]}]}]}]}]}}}
    {:id :sweep :version 1 :name "Slow sweep" :swatch "#85b6e0"
     :tags [:movement] :ui/layout {:template :movement :monitor :width} :duration {:bars 4} :release-duration {:beats 1/2}
     :params {:width {:type :number :ui/widget :fader :default 0.3 :bounds [0.0 0.45]}}
     :outputs {:pan {:op :add :args [(constant 0.5)
                                   {:op :multiply :args [(param :width)
                                                    {:op :sin :args [{:op :multiply :args [{:op :bar} (constant (/ Math/PI 2))]}]}]}]}
               :tilt (constant 0.55)}}
    {:id :spot :version 1 :name "Solitary" :ui/layout :wash :swatch "#e5d5b5" :tags [:color :emission]
     :targets [:head-4] :duration {:beats 5} :release-duration {:beats 2}
     :params {:level (assoc level :default 0.9)}
     :outputs {:color (constant [0.9 0.76 0.55]) :dimmer (param :level)}}
    {:id :flash :version 1 :name "Flash" :ui/layout :flash :swatch "#e9e5d9" :tags [:emission :transient]
     :duration {:beats 1/4} :release-duration {:beats 1/2}
     :params {:level (assoc level :default 1.0)}
     :outputs {:color (constant [1.0 0.95 0.9]) :dimmer (param :level)}}]))

(defn- effect-entry [definition]
  (assoc definition :envelope {:attack {:beats (if (= :flash (:id definition)) 0 1/8)}
                               :release (:release-duration definition)}))

(defn- cue-entry [effect]
  {:id (:id effect) :version 1 :name (:name effect)
   :effect-id (:id effect) :swatch (:swatch effect)
   :tags (:tags effect) :params {} :duration (:duration effect)
   :priority (case (:id effect) :breathe 10 :sweep 10 :flash 100 :spot 20 :fog 5 0)
   :reload-policy :preserve-state})

(defn model
  "The eight beams and their cue page, in clear air. Tests and tools build on
  this; `built-in` is the show a runtime opens when it is given none."
  []
  (let [effects (mapv effect-entry (definitions))
        cues (mapv cue-entry effects)]
    (assoc (control/new-show
            {:registry {:effects (into {} (map (juxt :id identity)) effects)
                        :cues (into {} (map (juxt :id identity)) cues)}
             :pages {:main {:id :main :name "Night studies"
                            :cells (into {} (map-indexed (fn [i cue] [[(mod i 8) (quot i 8)] (:id cue)]) cues))}}})
           :rig {:fixtures (fixtures) :room {:width 12 :height 5 :depth 10}
                 :trusses [{:id :back-truss :position [0 4.15 -1.5] :length 9}]}
           :macros {} :sequences {})))

;; Twelve beats is six seconds at 120 BPM: one press fills the room, and it
;; takes minutes to clear back to the standing haze.
;; The level is not offered to Vary: a random fog level is no look.
(def fog-definition
  {:id :fog :version 1 :name "Fog" :swatch "#aab6bf" :tags [:atmosphere]
   :targets [fog-machine-id] :duration {:beats 12} :release-duration {:beats 1/2}
   :params {:level (-> level (dissoc :random) (assoc :default 1.0 :recommended [0.3 1.0]))}
   :outputs {:fog (param :level)}})

(defn with-fog-machine
  "Patch the fog machine and put its Fog cue in the first free cell of the page."
  [model]
  (let [effect (effect-entry fog-definition)
        taken (set (keys (get-in model [:pages :main :cells])))
        cell (first (remove taken (for [row (range) column (range 8)] [column row])))]
    (-> model
        (update-in [:rig :fixtures] conj (fog-machine))
        (assoc-in [:registry :effects (:id effect)] effect)
        ;; Fog stays with the operator: Auto and other pickers never launch it.
        (assoc-in [:registry :cues (:id effect)] (assoc (cue-entry effect) :auto? false))
        (assoc-in [:pages :main :cells cell] (:id effect)))))

(defn hazed
  "The room already stands in haze: the venue model starts from `standing-haze`
  mixed into the room's air."
  [model]
  (let [{:keys [width height depth]} (get-in model [:rig :room])]
    (assoc-in model venue-fog/saved-path {:mixed-m3 (* standing-haze width height depth) :sources []})))

(defn held
  "Venue fog control set to hold the standing haze through the fog machine's
  DMX channel, armed or not."
  [model armed?]
  (fog-control/configure model {:enabled? (boolean armed?) :target standing-fog-level :hysteresis standing-fog-band
                                :fog-fixture-ids [fog-machine-id]}))

(defn built-in
  "The show a runtime opens when it is given none (#1531). A preview opens
  hazed with the hold armed. On a physical output the rig and the hold's
  settings are the same, but nothing claims a haze the real room may not have
  and nothing pulses a real fog channel until the operator arms it."
  ([] (built-in nil))
  ([{:keys [physical?]}]
   (cond-> (held (with-fog-machine (model)) (not physical?))
     (not physical?) hazed)))

(def clear-room-config
  "Application config for Room measurements (dev/preview/measure-room.mjs):
  the eight beams with no fog machine, so the preview keeps its own fog field,
  which a measurement can hold still. Studio listens on a loopback port of the
  system's choosing."
  {:init {:components [:show] :modules [:web-server]}
   :show {:model (model) :workspace-options nil}
   :web-server {:host "127.0.0.1" :port 0}})

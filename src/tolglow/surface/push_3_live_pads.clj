(ns tolglow.surface.push-3-live-pads
  "Push 3 pads in Live mode show the cues they launch (#1439).

  Afterglow's Push 3 profile launches the cue on the show's page at its
  origin when a pad is pressed, but lights nothing, so a plain session gave
  no hint which pad holds what. This add-on lights each such pad in its
  cue's colour: dim while idle, full while one of its launches runs, dark
  where the page is empty.

  Colours are exact, not the nearest default palette entry: each pad owns a
  Push 3 palette slot (first-slot onward, in pad order), rewritten by SysEx
  only when that pad's colour changes, then applied once per frame. The
  slots keep the last cue colours after the session ends, as the backlight
  slot does (#1439); a session whose own LED palette names one of them gets
  no live pads (slots-free?). Only
  while the session is in Live mode with no Afterglow pad overlay: every
  overlay paints the pads itself, and when it closes this add-on repaints."
  (:require [afterglow.control.pages :as pages]
            [afterglow.control.views :as views]
            [tolglow.surface.mixer :as mixer]
            [tolglow.surface.push :as push]
            [tolglow.surface.push-3-roles :as roles]))

(def first-slot
  "The first palette slot pads use; pad n (in pad order) owns first-slot + n.
  Tolglow's other Push 3 LEDs use slots 0 and 121-127, and animated buttons
  100-120 (push-3-animations)."
  1)

(defn slots-free?
  "True when no configured LED palette (velocity -> colour maps) names a
  slot live pads rewrite."
  [& palettes]
  (not-any? #(<= first-slot % (+ first-slot 63)) (mapcat keys (remove nil? palettes))))

(def idle-level
  "How bright an idle cue's pad is, against 1 for a running one."
  0.3)

(defn- rgbw
  "8-bit [r g b w] for an [r g b] colour (0-1) at level."
  [color level]
  (conj (mapv #(-> % double (* level 255.0) Math/round long (max 0) (min 255)) color) 0))

(defn pad-colors
  "{[x y] rgbw-or-nil} for the captured pads: the colour of the cue each
  launches from controls' page and origin, dim unless it runs."
  [pads controls model]
  (let [[left bottom] (or (:origin controls) [0 0])
        running (into #{} (map :cue-id) (views/active-instances model))]
    (into {} (map (fn [[x y]]
                    (let [cue-id (pages/cue-id-at model (:page-id controls) [(+ left x) (+ bottom y)])
                          cue (when cue-id (get-in model [:registry :cues cue-id]))]
                      [[x y] (when cue (rgbw (mixer/cue-color model cue-id)
                                             (if (contains? running cue-id) 1 idle-level)))])))
          (keys pads))))

(def ^:private apply-palette
  "The SysEx that applies written palette slots."
  (second (roles/palette-write 0 [0 0 0 0])))

(defn- slots [pads]
  (zipmap (sort (keys pads)) (map #(+ first-slot %) (range))))

(defn- pads-feedback [{:keys [layout live? painted? view]} underlying state model envelope]
  (let [base (or (underlying state model envelope) {:state state})
        current (:state base state)
        ;; An overlay may show its own page in place of the Push's (push-auto-page).
        [viewed model] (if view (view current model) [current model])
        controls (:controls viewed viewed)
        pads (:pads layout)
        slot-of (slots pads)
        sent (::sent current {})
        written (::written current {})
        live (live? current)
        ready? (and (:ready? current true) (nil? (:fault current)))]
    (cond
      ;; Nothing reaches a device that isn't ready, so nothing is recorded as shown.
      (not ready?) base

      live
      (let [desired (pad-colors pads controls model)
            ;; Pads start dark, and an overlay turns off what it lit: an unknown pad counts as dark.
            changed (sort-by key (filter (fn [[xy color]] (not= color (get sent xy))) desired))
            writes (keep (fn [[xy color]]
                           (let [slot (slot-of xy)]
                             (when (and color (not= color (get written slot)))
                               [slot color (first (roles/palette-write slot color))])))
                         changed)
            notes (mapv (fn [[xy color]]
                          (let [note (get-in pads [xy :note])]
                            (if color [0x90 note (slot-of xy)] [0x80 note 0])))
                        changed)]
        (-> base
            (assoc :state (assoc current ::sent (merge sent desired)
                                 ::written (into written (map (fn [[slot color]] [slot color])) writes)))
            ;; Slots first, applied once, then the notes that show them.
            (update :midi (fnil into []) (concat (map peek writes) (when (seq writes) [apply-palette]) notes))))

      ;; An overlay paints every pad; repaint all once it closes.
      (painted? current) (assoc base :state (assoc current ::sent {}))

      ;; Nothing else lights the pads (Afterglow's target picker): turn ours off.
      :else
      (let [lit (sort-by key (filter (comp some? val) sent))]
        (-> base
            (assoc :state (assoc current ::sent {}))
            (update :midi (fnil into []) (map (fn [[xy _]] [0x80 (get-in pads [xy :note]) 0]) lit)))))))

(defn- pads-stop [{:keys [layout]} state result disconnected?]
  (let [lit (keep (fn [[xy color]] (when color [0x80 (get-in layout [:pads xy :note]) 0])) (sort-by key (::sent state)))]
    (cond-> (update result :state dissoc ::sent ::written)
      (not disconnected?) (update :midi (fnil into []) lit))))

(def own-keys
  "State keys this add-on owns: the pad colours shown and the palette slots
  written."
  [::sent ::written])

(defn with-live-pads
  "Wrap a Push 3 profile so Live mode pads show their cues. options:
  :layout (captured), :live? (state -> true while pads launch cues and
  nothing else lights them), :painted? (state -> true while an overlay
  lights every pad) and optionally :view (state model -> [state model]
  with the page and origin pads read)."
  [profile options]
  (let [{:keys [feedback stop initial-state]} profile]
    (assoc profile
           :initial-state (assoc (or initial-state {}) ::sent {} ::written {})
           :feedback (partial pads-feedback options feedback)
           :stop (push/guarded-stop stop (partial pads-stop options) #(dissoc % ::sent ::written)))))

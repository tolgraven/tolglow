(ns tolglow.surface.push-3-animations
  "Push 3 buttons that run CSS animations (#1441).

  :button-animations maps a button to a CSS animation shorthand
  (\"blink 1bar steps(2) infinite\"), its keyframes coming from
  :animation-css (@keyframes text) or the built-in library below. Musical
  durations follow the show's transport beat and meter; clock ones start
  when the session connects. Each animated button owns a palette slot
  (slots, in sorted button order) and is sent that slot once; its sampled
  colour is then written into the slot (SysEx 0x03, one 0x05 apply for the
  frame's writes) whenever it changes, at most every min-write-ms, so the
  button shows the exact colour. What lower layers send an animated button
  is held back. Studio's Push mirror shows each animation's brightest
  keyframe colour, steady, rather than redrawing at the animation's rate."
  (:require [afterglow.time :as musical-time]
            [clojure.string :as str]
            [taoensso.timbre :as timbre]
            [tolglow.surface.css-animation :as css]
            [tolglow.surface.push-3-roles :as roles]))

(def slots
  "Palette slots for animated buttons: free of live pads (1-64), the
  backlight (121) and the default palette (122-127)."
  (vec (range 100 121)))

(def min-write-ms
  "Shortest gap between palette writes for animations."
  40)

(def library
  "Built-in keyframes, usable by name from :button-animations."
  (css/parse-keyframes
   "@keyframes tolglow-blink { 0%, 49.9% { color: #ff2a1a } 50%, 100% { color: #000 } }
    @keyframes tolglow-pulse { from { color: #7692ab } 50% { color: #eef8f4 } to { color: #7692ab } }
    @keyframes tolglow-breathe { from { color: #000 } 50% { color: #bad2b1 } to { color: #000 } }"))

(defn compile-animations
  "{button {:slot :animation :frames}} for :button-animations and
  :animation-css, or throws ex-info naming what is wrong."
  [{:keys [button-animations animation-css layout pad-leds cue-grid]}]
  (when (> (count button-animations) (count slots))
    (throw (ex-info (str "At most " (count slots) " animated buttons") {:count (count button-animations)})))
  ;; Another part would point LEDs at a slot whose colour keeps changing.
  (let [taken (set (take (count button-animations) slots))
        named (filter taken (concat (keys (:palette pad-leds)) (keys (get-in cue-grid [:leds :palette]))))]
    (when (seq named)
      (throw (ex-info (str "A session palette names palette slots " (str/join ", " (sort (distinct named)))
                           ", which animated buttons rewrite")
                      {:slots (sort (distinct named))}))))
  (let [keyframes (merge library (css/parse-keyframes (or animation-css "")))]
    (into {}
          (map (fn [slot [button shorthand]]
                 (let [animation (css/parse-animation shorthand)
                       frames (get keyframes (:name animation))]
                   (when-not (get-in layout [:buttons button])
                     (throw (ex-info (str "No button " button " in the layout") {:button button})))
                   (when-not (seq frames)
                     (throw (ex-info (str "No @keyframes " (pr-str (:name animation)) " for " button)
                                     {:button button :animation shorthand :known (sort (keys keyframes))})))
                   [button {:slot slot :animation animation :frames frames}]))
               slots (sort-by (comp str key) button-animations)))))

(defn- byte-of [x] (int (Math/round (double (max 0.0 (min 255.0 x))))))

(defn rgbw
  "Palette [r g b w] bytes for a sample: the colour (background-color if
  set, else color) over black at its alpha and opacity; white is the
  brightest channel, so a white-only button follows the brightness."
  [{:keys [color background-color opacity]}]
  (if-let [[r g b a] (or background-color color)]
    (let [k (* (double a) (double (or opacity 1.0)))
          rgb (mapv #(byte-of (* k %)) [r g b])]
      (conj rgb (apply max rgb)))
    [0 0 0 0]))

(defn steady-palette
  "{slot [r g b]} (0-1) of each animated button's brightest keyframe
  colour, for Studio's mirror (push-3/button-colors)."
  [options]
  (into {}
        (map (fn [[_ {:keys [slot frames]}]]
               (let [colors (keep (fn [f] (some-> (or (get-in f [:props :background-color]) (get-in f [:props :color]))
                                                  (#(rgbw {:color %}))))
                                  frames)
                     [r g b] (if (seq colors) (apply max-key #(reduce + (take 3 %)) colors) [0 0 0])]
                 [slot (mapv #(/ % 255.0) [r g b])])))
        (compile-animations options)))

(def ^:private apply-palette
  "Reapply the palette (Push 2/3 MIDI interface, command 0x05)."
  [0xf0 0x00 0x21 0x1d 0x01 0x01 0x05 0xf7])

(defn- context
  "The sampling moment: time since connect, and the transport beat projected
  from the model's last frame to time-ms at the tempo while it plays (as
  afterglow.control.model's start clock does), so a beat animation moves
  between engine frames."
  [model time-ms start]
  (let [{:keys [beat bpm meter playing?]} (:transport model)
        ahead (- (double time-ms) (double (or (:time-ms model) time-ms)))
        beat (double (or beat 0.0))]
    {:time-ms (- time-ms start)
     :beat (if (and playing? (number? bpm) (pos? bpm) (pos? ahead)) (+ beat (* ahead (/ (double bpm) 60000.0))) beat)
     :bpm bpm
     :beats-per-bar (:beats-per-bar (try (musical-time/normalize-meter meter) (catch Exception _ nil)) 4)}))

(defn- sample-rgbw
  "rgbw of an animation now, or nil when it can't be sampled (a musical and
  clock time mixed without a tempo): the button then keeps its last colour."
  [button {:keys [animation frames]} ctx]
  (try (rgbw (css/sample animation frames ctx))
       (catch Exception error
         (timbre/debug "Push button animation not sampled" button (.getMessage error))
         nil)))

(defn- address [layout button]
  (let [a (get-in layout [:buttons button])
        {:keys [channel controller]} (if (int? a) {:controller a} a)]
    [(bit-or 0xb0 (or channel 0)) controller]))

(defn wrap
  "Wrap a Push 3 profile so the animated buttons run their animations
  (compiled by compile-animations from options)."
  [profile {:keys [layout] :as options}]
  (let [animated (compile-animations options)
        addresses (into {} (map (fn [[button _]] [(address layout button) button])) animated)
        {:keys [feedback stop]} profile]
    (if (empty? animated)
      profile
      (cond-> profile
        feedback
        (assoc :feedback
               (fn [state model envelope]
                 (let [base (feedback state model envelope)
                       current (:state base state)
                       time (long (or (:time-ms envelope) 0))
                       start (or (::start current) time)
                       ctx (context model time start)
                       written (::written current {})
                       due? (or (nil? (::written-at current)) (>= (- time (::written-at current)) min-write-ms))
                       desired (when due?
                                 (into {} (keep (fn [[button {:keys [slot] :as a}]]
                                                  (some->> (sample-rgbw button a ctx) (vector slot))))
                                       animated))
                       changed (into (sorted-map) (remove (fn [[slot v]] (= v (get written slot)))) desired)
                       writes (vec (concat (map (fn [[slot v]] (first (roles/palette-write slot v))) changed)
                                           (when (seq changed) [apply-palette])))
                       assigned (::assigned current #{})
                       assign (vec (for [[addr button] (sort-by (comp str val) addresses) :when (not (assigned button))]
                                     (conj addr (get-in animated [button :slot]))))
                       held (remove #(and (vector? %) (= 3 (count %)) (contains? addresses [(first %) (second %)])) (:midi base))]
                   (assoc base
                          ;; Slots are written before a button is first pointed at them.
                          :midi (-> [] (into held) (into writes) (into assign))
                          :state (cond-> (assoc current ::start start ::assigned (into assigned (keys animated)))
                                   (seq changed) (assoc ::written (merge written changed) ::written-at time))))))
        stop
        (assoc :stop (fn [state model envelope disconnected?]
                       (let [result (or (stop state model envelope disconnected?) {:state state})]
                         (cond-> (update result :state #(dissoc (or % state) ::start ::written ::written-at ::assigned))
                           (not disconnected?)
                           (update :midi (fnil into []) (map #(conj % 0) (sort (keys addresses))))))))))))

(def state-keys
  "This wrap's state keys, for push-3's own-keys."
  [::start ::written ::written-at ::assigned])


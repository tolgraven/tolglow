(ns tolglow.surface.push-3-animations
  "Push 3 buttons that run CSS animations (#1441).

  :button-animations maps a button to a CSS animation shorthand
  (\"blink 1bar steps(2) infinite\"), its keyframes coming from
  :animation-css (@keyframes text) or the built-in library below. Musical
  durations follow the show's transport beat and meter; clock ones start
  when the button starts animating. Each animated button owns a palette slot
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
  :animation-css, or throws ex-info naming what is wrong. Buttons in
  stored-buttons take their keyframes from stored-css instead (the show's
  animations, so a session's own @keyframes can't change them)."
  [{:keys [button-animations animation-css layout pad-leds cue-grid stored-buttons stored-css]}]
  (when (> (count button-animations) (count slots))
    (throw (ex-info (str "At most " (count slots) " animated buttons") {:count (count button-animations)})))
  ;; Another part would point LEDs at a slot whose colour keeps changing.
  (let [taken (set (take (count button-animations) slots))
        named (filter taken (concat (keys (:palette pad-leds)) (keys (get-in cue-grid [:leds :palette]))))]
    (when (seq named)
      (throw (ex-info (str "A session palette names palette slots " (str/join ", " (sort (distinct named)))
                           ", which animated buttons rewrite")
                      {:slots (sort (distinct named))}))))
  (let [own (merge library (css/parse-keyframes (or animation-css "")))
        stored (merge library (css/parse-keyframes (or stored-css "")))]
    (into {}
          (map (fn [slot [button shorthand]]
                 (let [keyframes (if (contains? stored-buttons button) stored own)
                       animation (css/parse-animation shorthand)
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
  "{slot [r g b]} (0-1) of each compiled animation's brightest keyframe
  colour, for Studio's mirror (push-3/button-colors)."
  [compiled]
  (into {}
        (map (fn [[_ {:keys [slot frames]}]]
               (let [colors (keep (fn [f] (some-> (or (get-in f [:props :background-color]) (get-in f [:props :color]))
                                                  (#(rgbw {:color %}))))
                                  frames)
                     [r g b] (if (seq colors) (apply max-key #(reduce + (take 3 %)) colors) [0 0 0])]
                 [slot (mapv #(/ % 255.0) [r g b])])))
        compiled))

(def settings-path
  "Where a show stores button animations: {:push-3 {button \"css animation\"}}
  beside :animation-css (@keyframes text), in the :controllers settings
  scope. Every Push 3 session reads them live; its own :button-animations
  win per button."
  [:settings :controllers :button-animations])

(defn- keywordish [x] (if (and (string? x) (seq x)) (keyword x) x))

(defn normalize-settings
  "The :controllers settings with stored animations keyed by keywords, as
  JSON writes them as text."
  [controllers]
  (cond-> controllers
    (map? (:button-animations controllers))
    (update :button-animations
            (fn [kinds] (into {} (for [[k v] kinds]
                                   [(keywordish k) (if (map? v) (into {} (for [[b css] v] [(keywordish b) css])) v)]))))))

(defn validate-settings!
  "Throws ex-info (:code :invalid-button-animations) unless the stored
  animations are {:push-3 {button css}} whose keyframes exist (built in or
  in :animation-css), at most one per slot."
  [{:keys [button-animations animation-css] :as controllers}]
  (when (or (contains? controllers :button-animations) (contains? controllers :animation-css))
    (let [problems
          (cond
            (and (some? animation-css) (not (string? animation-css))) [":animation-css must be text"]
            (and (some? button-animations) (not (map? button-animations))) ["Stored button animations must be a map of device kinds"]
            :else
            (for [[kind by-button] button-animations
                  problem (cond
                            (not= :push-3 kind) [(str kind " is not :push-3")]
                            (not (map? by-button)) [(str kind " animations must be a map")]
                            (> (count by-button) (count slots)) [(str "At most " (count slots) " animated buttons")]
                            :else (let [keyframes (merge library (css/parse-keyframes (or animation-css "")))]
                                    (keep (fn [[button shorthand]]
                                            (cond
                                              (not (keyword? button)) (str button " is not a Push 3 button ID")
                                              (not (string? shorthand)) (str button ": the animation must be CSS text")
                                              (not (seq (get keyframes (:name (css/parse-animation shorthand)))))
                                              (str button ": no @keyframes " (pr-str (:name (css/parse-animation shorthand))))))
                                          by-button)))]
              problem))]
      (when (seq problems)
        (throw (ex-info (str "Button animations: " (first problems))
                        {:code :invalid-button-animations :problems (vec problems)})))))
  controllers)

(defn- live-animations
  "The session's own animations and the show's stored ones for buttons its
  layout has and it doesn't animate itself, compiled together; the session's
  alone when the stored ones can't be used (logged once per change)."
  [options cache model]
  (let [stored (get-in model (conj settings-path :push-3))
        stored-css (get-in model [:settings :controllers :animation-css])
        k [stored stored-css]]
    (if (= k (:key @cache))
      (:compiled @cache)
      (let [session (:button-animations options)
            compiled (try (let [usable (into {} (filter (fn [[b _]] (and (get-in options [:layout :buttons b]) (not (contains? session b)))))
                                             (when (map? stored) stored))]
                            (compile-animations (assoc options :button-animations (merge usable session)
                                                       :stored-buttons (set (keys usable)) :stored-css stored-css)))
                          (catch Exception error
                            (timbre/warn "Stored Push button animations not used:" (.getMessage error))
                            (compile-animations options)))]
        (reset! cache {:key k :compiled compiled})
        compiled))))

(def ^:private apply-palette
  "Reapply the palette (Push 2/3 MIDI interface, command 0x05)."
  [0xf0 0x00 0x21 0x1d 0x01 0x01 0x05 0xf7])

(defn- context
  "The sampling moment: time since the button started animating, and the transport beat projected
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

(def state-keys
  "This wrap's state keys, for push-3's own-keys."
  [::starts ::written ::written-at ::assigned ::below ::steady])

(defn wrap
  "Wrap a Push 3 profile so its animated buttons (the session's
  :button-animations, refused at connect when invalid, and the show's
  stored ones, read live) run their animations. A button that stops being
  animated gets back what lower layers last sent it."
  [profile {:keys [layout] :as options}]
  (compile-animations options)
  (let [cache (atom nil)
        {:keys [feedback stop]} profile]
    (cond-> profile
      feedback
      (assoc :feedback
             (fn [state model envelope]
               (let [base (feedback state model envelope)
                     current (:state base state)
                     animated (live-animations options cache model)
                     addresses (into {} (map (fn [[button _]] [(address layout button) button])) animated)
                     below (reduce (fn [m message] (if (and (vector? message) (= 3 (count message)))
                                                     (assoc m [(first message) (second message)] message) m))
                                   (::below current {}) (:midi base))
                     assigned (::assigned current {})]
                 (if (and (empty? animated) (empty? assigned))
                   ;; Still note what lower layers send, for a button animated later and released.
                   (assoc base :state (assoc current ::below below))
                   (let [time (long (or (:time-ms envelope) 0))
                         ;; A clock animation runs from when its button started animating.
                         starts (into {} (map (fn [[b _]] [b (get (::starts current) b time)])) animated)
                         written (::written current {})
                         assign (vec (for [[addr button] (sort-by (comp str val) addresses)
                                           :let [slot (get-in animated [button :slot])]
                                           :when (not= slot (get assigned button))]
                                       (conj addr slot)))
                         ;; A newly pointed button's slot is written in the same frame.
                         due? (or (seq assign) (nil? (::written-at current)) (>= (- time (::written-at current)) min-write-ms))
                         desired (when due?
                                   (into {} (keep (fn [[button {:keys [slot] :as a}]]
                                                    (some->> (sample-rgbw button a (context model time (starts button))) (vector slot))))
                                         animated))
                         changed (into (sorted-map) (remove (fn [[slot v]] (= v (get written slot)))) desired)
                         writes (vec (concat (map (fn [[slot v]] (first (roles/palette-write slot v))) changed)
                                             (when (seq changed) [apply-palette])))
                         released (vec (for [[button _] (sort-by (comp str key) assigned)
                                             :when (not (contains? animated button))
                                             :let [addr (address layout button)]]
                                         (or (get below addr) (conj addr 0))))
                         held (remove #(and (vector? %) (= 3 (count %)) (contains? addresses [(first %) (second %)])) (:midi base))]
                     (assoc base
                            ;; Slots are written before a button is pointed at them.
                            :midi (-> [] (into held) (into writes) (into assign) (into released))
                            :state (cond-> (assoc current ::starts starts ::below below
                                                  ::assigned (into {} (map (fn [[b {:keys [slot]}]] [b slot])) animated)
                                                  ::steady (steady-palette animated))
                                     (seq changed) (assoc ::written (merge written changed) ::written-at time))))))))
      stop
      (assoc :stop (fn [state model envelope disconnected?]
                     (let [result (or (stop state model envelope disconnected?) {:state state})]
                       (cond-> (update result :state #(apply dissoc (or % state) state-keys))
                         (not disconnected?)
                         (update :midi (fnil into []) (map #(conj (address layout %) 0) (sort-by str (keys (::assigned state))))))))))))



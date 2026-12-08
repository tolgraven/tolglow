(ns tolglow.surface.push-2-display
  "The native Push 2 display (Wayang) for linked knobs (#666). Afterglow's
  Wayang transport takes an injected :renderer! (transports/wayang-display);
  this one draws the touched knob or the knob page from the same view data
  Studio's Push display route reads (tolglow.controllers.push-knobs
  project-display: :knob and :knob-page :knobs), a vector spread over the
  encoders (#813, :vector-encoders from tolglow.surface.vector-encoders),
  or the LFO period and shape pad matrix (#473). It leaves every other view to
  Afterglow's transports/render-view!. It only draws into an owned
  BufferedImage; the transport sends the frame."
  (:require [afterglow.control.devices.transports :as transports]
            [clojure.string :as str]
            [tolglow.surface.waveform-picker-display :as waveform-picker])
  (:import [java.awt Color Font Graphics2D RenderingHints]
           [java.awt.image BufferedImage]))

(defn- label [id] (if (keyword? id) (name id) (str id)))

(defn knob-panel
  "What the display shows for knobs, or nil: the touched knob with up to
  eight resolved links, or the knob page with one column per knob, in the
  order of tolglow.studio.push-display/knob-model."
  [view]
  (let [{:keys [target]} (:touched-control view)
        {:keys [knob]} view
        page (get-in view [:knob-page :knobs])]
    (cond
      (and (= :knob target) knob)
      {:title (str "Knob " (or (:name knob) (label (:knob-id knob)))
                   "  " (if (:missing? knob) "Removed" (:text knob)))
       :columns (mapv (fn [{:keys [label text status diverged?]}]
                        {:label (str label) :text (or text (some-> status name))
                         :dangling? (not= :ok status) :diverged? (boolean diverged?)})
                      (take 8 (:columns knob)))}

      (seq page)
      {:title "Knobs"
       :columns (mapv (fn [{:keys [knob-id name text value missing?]}]
                        (cond-> {:label (or name (label knob-id)) :text (if missing? "Removed" text)
                                 :dangling? (boolean missing?)}
                          (and (not missing?) (number? value)) (assoc :value (double value))))
                      (take 8 page))})))

(defn- clip [^String s n] (subs s 0 (min n (count s))))

(defn- hex-rgb
  "[r g b] 0-255 of a #rrggbb colour, else the knob blue."
  [color]
  (if (and (string? color) (re-matches #"#[0-9a-fA-F]{6}" color))
    (mapv #(Integer/parseInt (subs color % (+ % 2)) 16) [1 3 5])
    [105 192 236]))

(defn vector-panel
  "What the display shows while a vector is spread over the encoders, or
  nil: the vector's name, and one column per encoder. A taken column has
  its component's label, readout and a bar in its ring colour (none if the
  component is unbounded), marked while touched; the other columns keep
  their bank parameter's name, dimmed."
  [view]
  (when-let [{:keys [name components]} (:vector-encoders view)]
    (let [taken (into {} (map (juxt :encoder identity)) components)]
      {:title (str name "  " (str/join "  " (map #(str (:label %) " " (:text %)) components)))
       :columns (mapv (fn [slot]
                        (if-let [{:keys [label text amount color touched?]} (get taken slot)]
                          ;; The column label is clipped to 12 characters: clip the
                          ;; name, never the component letter.
                          (cond-> {:label (str (clip (str name) (max 0 (- 11 (count label)))) " " label)
                                   :text text :rgb (hex-rgb color) :touched? (boolean touched?)}
                            (number? amount) (assoc :value (double amount)))
                          {:label (or (some-> (get (:parameters view) slot) :name str) "") :dim? true}))
                      (range 8))})))

(defn recent-states-panel
  "The recent cue states overlay (#1436), or nil: one column per cue above
  its pad column, named in the cue's colour with a full colour bar, dimmed
  while the cue is stopped."
  [view]
  (let [{:keys [layout page pages columns]} (:pad-overlay view)]
    (when (= :recent-states layout)
      {:title (cond-> "Recent states" (< 1 (or pages 1)) (str "  " (inc (or page 0)) "/" pages)
                (empty? columns) (str "  · edit a running cue to save its state"))
       :columns (mapv (fn [{:keys [name count swatch running?]}]
                        (let [rgb (hex-rgb swatch)]
                          {:label (str name) :text (if (pos? (or count 0)) (str count " saved") "—")
                           :rgb (if running? rgb (mapv #(quot % 3) rgb)) :dim? (not running?) :value 1.0}))
                      (take 8 columns))})))

(defn- draw-panel! [^BufferedImage image {:keys [title columns]}]
  (let [graphics (.createGraphics image)
        width (.getWidth image) height (.getHeight image)
        cell (quot width 8)]
    (try
      (.setRenderingHint graphics RenderingHints/KEY_TEXT_ANTIALIASING RenderingHints/VALUE_TEXT_ANTIALIAS_ON)
      (.setColor graphics (Color. 9 12 18)) (.fillRect graphics 0 0 width height)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 18)) (.setColor graphics (Color. 235 240 246))
      (.drawString graphics (str title) 16 28)
      (.setFont graphics (Font. "SansSerif" Font/PLAIN 14))
      (doseq [[index {:keys [label text value dangling? diverged? rgb touched? dim?]}] (map-indexed vector columns)]
        (let [x (+ 8 (* cell index))
              bar (max 0 (- cell 16))
              ^Color accent (if rgb (let [[r g b] rgb] (Color. (int r) (int g) (int b))) (Color. 105 192 236))]
          (.setColor graphics (cond dangling? (Color. 200 90 90) dim? (Color. 90 98 110) :else accent))
          (.drawString graphics (clip (str label) 12) x 88)
          (.setColor graphics Color/WHITE)
          (.drawString graphics (clip (str text (when diverged? " *")) 12) x 112)
          (when touched?
            (.setColor graphics Color/WHITE) (.fillRect graphics x 66 bar 2))
          (when value
            (.setColor graphics (Color. 45 55 70)) (.fillRect graphics x 124 bar 6)
            (.setColor graphics accent)
            (.fillRect graphics x 124 (int (Math/round (* bar (max 0.0 (min 1.0 value))))) 6))))
      image
      (finally (.dispose graphics)))))

(defn- draw-centered! [^Graphics2D graphics ^String text x y]
  (.drawString graphics text (int (- x (quot (.stringWidth (.getFontMetrics graphics) text) 2))) (int y)))

(defn- draw-period-picker!
  [^BufferedImage image {:keys [title beats current-period pending-period current-shape pending-shape cells] :as overlay}]
  (let [graphics (.createGraphics image)
        {:keys [heading columns-label rows-label rows shape-label fixed-shape? button-label]} (waveform-picker/panel overlay)
        by-position (into {} (map (juxt :position identity)) cells)
        foreground (Color. 235 240 246)
        muted (Color. 161 180 191)
        accent (Color. 196 246 176)
        current-y (if shape-label 91 78)
        pending-y (if shape-label 114 107)]
    (try
      (.scale graphics (/ (.getWidth image) 960.0) (/ (.getHeight image) 160.0))
      (.setRenderingHint graphics RenderingHints/KEY_TEXT_ANTIALIASING RenderingHints/VALUE_TEXT_ANTIALIAS_ON)
      (.setColor graphics (Color. 9 12 18))
      (.fillRect graphics 0 0 960 160)
      (.setColor graphics (Color. 44 59 69))
      (.drawLine graphics 322 12 322 147)
      (.setColor graphics foreground)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 23))
      (.drawString graphics heading 18 30)
      (.setColor graphics muted)
      (.setFont graphics (Font. "SansSerif" Font/PLAIN 13))
      (when fixed-shape? (.drawString graphics "Shape fixed" 235 78))
      (.drawString graphics (clip (str title) 38) 18 49)
      (when shape-label
        (.drawString graphics "Period" 81 70)
        (.drawString graphics (clip shape-label 17) 210 70))
      (.drawString graphics "Current" 18 current-y)
      (.drawString graphics "Staged" 18 pending-y)
      (.drawString graphics (str "Period · " button-label "     Lift encoder · Cancel") 18 142)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 16))
      (.setColor graphics foreground)
      (.drawString graphics (str current-period) 81 current-y)
      (when shape-label (.drawString graphics (or current-shape "—") 210 current-y))
      (.setColor graphics accent)
      (.drawString graphics (or pending-period "Choose a pad") 81 pending-y)
      (when shape-label (.drawString graphics (or pending-shape "—") 210 pending-y))
      (.setColor graphics muted)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 11))
      (draw-centered! graphics columns-label 666 15)
      (.drawString graphics rows-label 338 33)
      (doseq [[column beat] (map-indexed vector beats)]
        (draw-centered! graphics beat (+ 426 (* 68 column)) 33))
      (doseq [[row label] (map-indexed vector rows)
              :let [top (+ 39 (* 14 row))]]
        (.setColor graphics muted)
        (draw-centered! graphics label 357 (+ top 10))
        (doseq [column (range (count beats))
                :let [x (+ 394 (* 68 column))
                      {:keys [label selected?]} (get by-position [column (- 7 row)])]]
          (.setColor graphics (cond selected? accent label (Color. 37 56 64) :else (Color. 23 31 39)))
          (.fillRect graphics x top 64 12)
          (.setColor graphics (cond selected? (Color. 18 34 22) label foreground :else muted))
          (draw-centered! graphics (or label "—") (+ x 32) (+ top 10))))
      image
      (finally (.dispose graphics)))))

;; RGB data, not Color objects: a top-level java.awt.Color lands in the
;; Native Image heap, which the embedded host build refuses.
(def ^:private notice-colors
  {:liked [159 212 154] :disliked [239 138 128] :neutral [201 214 209]})

(defn draw-notice!
  "A controller's confirmation strip (#838) along the bottom edge, over
  whatever was drawn: {:text :tone} (:liked, :disliked or :neutral)."
  [^BufferedImage image {:keys [text tone]}]
  (let [graphics (.createGraphics image)
        width (.getWidth image) height (.getHeight image)
        strip 30]
    (try
      (.setRenderingHint graphics RenderingHints/KEY_TEXT_ANTIALIASING RenderingHints/VALUE_TEXT_ANTIALIAS_ON)
      (.setColor graphics (let [[r g b] (notice-colors (some-> tone keyword) (:neutral notice-colors))]
                             (Color. (int r) (int g) (int b))))
      (.fillRect graphics 0 (- height strip) width strip)
      (.setColor graphics (Color. 15 23 24))
      (.setFont graphics (Font. "SansSerif" Font/BOLD 16))
      (.drawString graphics (clip (str text) 100) 14 (- height 10))
      image
      (finally (.dispose graphics)))))

(defn renderer
  "A Wayang :renderer! for the waveform matrix, knobs and vector panels.
  Other views use fallback (Afterglow's transports/render-view! by default).
  A view's :notice (#838) is drawn over any of them."
  ([] (renderer transports/render-view!))
  ([fallback]
   (fn [^BufferedImage image view]
     (let [drawn (if (= :waveform-period (get-in view [:pad-overlay :layout]))
                   (draw-period-picker! image (:pad-overlay view))
                   (if-let [panel (or (recent-states-panel view) (knob-panel view) (vector-panel view))]
                     (transports/draw-effect-selection! (draw-panel! image panel) view)
                     (fallback image view)))]
       (if (string? (get-in view [:notice :text]))
         (draw-notice! image (:notice view))
         drawn)))))

(defn render-view!
  "Draw a view into image with renderer's choice."
  [^BufferedImage image view]
  ((renderer) image view))

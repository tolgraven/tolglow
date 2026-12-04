(ns tolglow.surface.push-2-display
  "The native Push 2 display (Wayang) for linked knobs (#666). Afterglow's
  Wayang transport takes an injected :renderer! (transports/wayang-display);
  this one draws the touched knob or the knob page from the same view data
  Studio's Push display route reads (tolglow.controllers.push-knobs
  project-display: :knob and :knob-page :knobs), a vector spread over the
  encoders (#813, :vector-encoders from tolglow.surface.vector-encoders),
  or the LFO period pad matrix (#473). It leaves every other view to
  Afterglow's transports/render-view!. It only draws into an owned
  BufferedImage; the transport sends the frame."
  (:require [afterglow.control.devices.transports :as transports]
            [clojure.string :as str])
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

(defn- draw-period-picker! [^BufferedImage image {:keys [title beats cycles current-period pending-period cells]}]
  (let [graphics (.createGraphics image)
        by-position (into {} (map (juxt :position identity)) cells)
        foreground (Color. 235 240 246)
        muted (Color. 161 180 191)
        accent (Color. 196 246 176)]
    (try
      (.scale graphics (/ (.getWidth image) 960.0) (/ (.getHeight image) 160.0))
      (.setRenderingHint graphics RenderingHints/KEY_TEXT_ANTIALIASING RenderingHints/VALUE_TEXT_ANTIALIAS_ON)
      (.setColor graphics (Color. 9 12 18))
      (.fillRect graphics 0 0 960 160)
      (.setColor graphics (Color. 44 59 69))
      (.drawLine graphics 322 12 322 147)
      (.setColor graphics foreground)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 23))
      (.drawString graphics "LFO period" 18 30)
      (.setColor graphics muted)
      (.setFont graphics (Font. "SansSerif" Font/PLAIN 13))
      (.drawString graphics (clip (str title) 38) 18 49)
      (.drawString graphics "Current" 18 78)
      (.drawString graphics "Staged" 18 107)
      (.drawString graphics "Period · Apply     Lift encoder · Cancel" 18 142)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 16))
      (.setColor graphics foreground)
      (.drawString graphics (str current-period) 81 78)
      (.setColor graphics accent)
      (.drawString graphics (or pending-period "Choose a pad") 81 107)
      (.setColor graphics muted)
      (.setFont graphics (Font. "SansSerif" Font/BOLD 11))
      (draw-centered! graphics "Beats" 666 15)
      (.drawString graphics "Cycles" 338 33)
      (doseq [[column beat] (map-indexed vector beats)]
        (draw-centered! graphics beat (+ 426 (* 68 column)) 33))
      (doseq [[row cycle] (map-indexed vector cycles)
              :let [top (+ 39 (* 14 row))]]
        (.setColor graphics muted)
        (draw-centered! graphics cycle 357 (+ top 10))
        (doseq [column (range (count beats))
                :let [x (+ 394 (* 68 column))
                      {:keys [label selected?]} (get by-position [column (- 7 row)])]]
          (.setColor graphics (cond selected? accent label (Color. 37 56 64) :else (Color. 23 31 39)))
          (.fillRect graphics x top 64 12)
          (.setColor graphics (cond selected? (Color. 18 34 22) label foreground :else muted))
          (draw-centered! graphics (or label "—") (+ x 32) (+ top 10))))
      image
      (finally (.dispose graphics)))))

(defn renderer
  "A Wayang :renderer! for the period matrix, knobs and vector panels.
  Other views use fallback (Afterglow's transports/render-view! by default)."
  ([] (renderer transports/render-view!))
  ([fallback]
   (fn [^BufferedImage image view]
     (if (= :waveform-period (get-in view [:pad-overlay :layout]))
       (draw-period-picker! image (:pad-overlay view))
       (if-let [panel (or (knob-panel view) (vector-panel view))]
         (transports/draw-effect-selection! (draw-panel! image panel) view)
         (fallback image view))))))

(defn render-view!
  "Draw a view into image with renderer's choice."
  [^BufferedImage image view]
  ((renderer) image view))

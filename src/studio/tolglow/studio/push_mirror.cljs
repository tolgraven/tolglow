(ns tolglow.studio.push-mirror
  "Push panel for the Perform layout (#1439): the buttons of each connected
  Push 3 in the colours their LEDs show now, from the show's
  [:status :push-buttons] {session-id {button-id \"#rrggbb\"}}. A blinking
  role button is reported steady. Clicking a button opens the palette to
  pick the action it runs, as the Push's Learn button does (#1447)."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]))

(def function-buttons
  "Push 3 function buttons the panel shows, grouped roughly as on the
  hardware: top left, left side, transport, modes, navigation."
  [[:lock :sets :learn :save :capture :new :add :swap]
   [:tap-tempo :metronome :setup :user :delete :undo :convert :double-loop :quantize :duplicate :fixed-length :automate]
   [:mute :solo :stop-clip :record :play]
   [:device :mix :clip :session :browse :layout :note :scale :repeat :accent]
   [:octave-up :octave-down :page-left :page-right :up :down :left :right :select :shift :master :volume :pan-send]])

(def ^:private names
  {:pan-send "Pan & send" :tap-tempo "Tap tempo" :stop-clip "Stop clip" :double-loop "Double loop"
   :fixed-length "Fixed length" :octave-up "Octave up" :octave-down "Octave down" :page-left "Page left"
   :page-right "Page right"})

(defn label
  "A button ID as the operator reads it."
  [id]
  (or (names id)
      (let [[_ row n] (re-matches #"(upper|lower|scene)-(\d)" (name id))]
        (when row (str (str/capitalize row) " " n)))
      (str/capitalize (str/replace (name id) "-" " "))))

(def ^:private mode-labels
  {"live" "Live" "cue-grid" "Cue grid" "step-editor" "Step editor" "macro-draft" "Macro draft" "studio" "Studio mode"})

(defn mode-label
  "The Push mode a session reports (tolglow.studio.actions/modes), as text."
  [mode]
  (when mode (get mode-labels (name mode) (name mode))))

(defn- wire-key [k] (if (keyword? k) k (keyword (str k))))

(defn sessions
  "[[session-id {button-id color} mode-text]] for the connected Push 3s,
  sorted, with button IDs as keywords whichever way the projection carried
  them."
  [db]
  (let [kinds (get-in db [:server-projection :view :status :controller-sessions])
        colors (get-in db [:server-projection :view :status :push-buttons])
        modes (get-in db [:server-projection :view :status :push-modes])
        at (fn [m id] (or (get m id) (get m (keyword (str id))) (get m (str id))))]
    (vec (for [[id kind] (sort-by (comp str key) kinds)
               :when (= "push-3" (if (keyword? kind) (name kind) (str kind)))]
           [(str (if (keyword? id) (name id) id))
            (into {} (map (fn [[k v]] [(wire-key k) v])) (at colors id))
            (mode-label (at modes id))]))))

(rf/reg-sub ::sessions (fn [db _] (sessions db)))

(defn- keycap [colors id]
  (let [color (get colors id)
        text (label id)
        ;; Display and scene buttons read by position: their number is enough.
        shown (or (second (re-matches #"(?:upper|lower|scene)-(\d)" (name id))) text)]
    [:button.push-mirror__key
     {:type "button" :data-button (name id)
      :class (when color "push-mirror__key--lit")
      :style (when color {"--key-color" color})
      :title (str text (if color (str ", lit " color) ", dark") ". Click to pick its action.")
      :aria-label (str text (if color ", lit" ", dark") ": pick its action")
      :on-click #(rf/dispatch [:palette/open-bind {:device-kind :push-3 :control id :at (.now js/Date)}])}
     [:span.push-mirror__label shown]]))

(defn- row [colors ids class]
  (into [:div {:class class}] (map (fn [id] ^{:key id} [keycap colors id])) ids))

(defn panel
  "The Push panel's content for a layout tile of tier (:compact shows the
  function buttons only)."
  [_db tier]
  (let [shown @(rf/subscribe [::sessions])]
    (if (empty? shown)
      [:p.small.muted.tile-empty "Connect a Push 3 to see its buttons here."]
      (into [:div.push-mirror]
            (for [[session colors mode] shown]
              ^{:key session}
              [:section.push-mirror__device {:aria-label (str "Push 3 " session)}
               (when (> (count shown) 1) [:h3.push-mirror__session session])
               [:div.push-mirror__main
                (when-not (= :compact tier)
                  [:div.push-mirror__display
                   [row colors (mapv #(keyword (str "upper-" %)) (range 1 9)) "push-mirror__display-row"]
                   ;; The display strip names the mode the Push is in.
                   [:p.push-mirror__screen (or mode "Live")]
                   [row colors (mapv #(keyword (str "lower-" %)) (range 1 9)) "push-mirror__display-row"]])
                (into [:div.push-mirror__functions]
                      (map-indexed (fn [i ids] ^{:key i} [row colors ids "push-mirror__group"]))
                      function-buttons)]
               ;; The scene column sits right of everything, as on the hardware.
               (when-not (= :compact tier)
                 [row colors (mapv #(keyword (str "scene-" %)) (range 1 9)) "push-mirror__scenes"])])))))

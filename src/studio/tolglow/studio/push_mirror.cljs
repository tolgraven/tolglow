(ns tolglow.studio.push-mirror
  "Push panel for the Perform layout (#1439): the buttons of each connected
  Push 3 in the colours their LEDs show now, from the show's
  [:status :push-buttons] {session-id {button-id \"#rrggbb\"}}. A blinking
  role button is reported steady. Clicking a button opens the palette to
  pick the action it runs, as the Push's Learn button does (#1447). In
  Light mode a click opens the button's light editor instead
  (tolglow.studio.push-light, #1441), and animated keys run their
  animation."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [tolglow.studio.push-light :as push-light]))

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
  {"live" "Live" "cue-grid" "Cue grid" "step-editor" "Step editor" "macro-draft" "Macro draft" "studio" "Studio mode" "user" "User pads" "auto-page" "Auto page"})

(defn mode-label
  "The Push mode a session reports (tolglow.studio.actions/modes), as text."
  [mode]
  (when mode (let [k (name (keyword (str/replace (str (if (keyword? mode) (subs (str mode) 1) mode)) #"^:" "")))]
               (get mode-labels k k))))

(defn- wire-key [k] (if (keyword? k) k (keyword (str k))))

(defn sessions
  "[[session-id {button-id color} mode-text #{bindable-button}]] for the
  connected Push 3s,
  sorted, with button IDs as keywords whichever way the projection carried
  them."
  [db]
  (let [kinds (get-in db [:server-projection :view :status :controller-sessions])
        colors (get-in db [:server-projection :view :status :push-buttons])
        bindable (get-in db [:server-projection :view :status :push-bindable])
        modes (get-in db [:server-projection :view :status :push-modes])
        at (fn [m id] (or (get m id) (get m (keyword (str id))) (get m (str id))))]
    (vec (for [[id kind] (sort-by (comp str key) kinds)
               :when (= "push-3" (if (keyword? kind) (name kind) (str kind)))]
           [(str (if (keyword? id) (name id) id))
            (into {} (map (fn [[k v]] [(wire-key k) v])) (at colors id))
            (mode-label (at modes id))
            (into #{} (map wire-key) (at bindable id))]))))

(rf/reg-sub ::sessions (fn [db _] (sessions db)))

(defn- keycap [{:keys [light? selected animated]} colors bindable id]
  (let [color (get colors id)
        animated? (contains? animated id)
        free? (or light? (contains? bindable id))
        text (label id)
        ;; Display and scene buttons read by position: their number is enough.
        shown (or (second (re-matches #"(?:upper|lower|scene)-(\d)" (name id))) text)]
    [:button.push-mirror__key
     {:type "button" :data-button (name id)
      :class [(when (or color animated?) "push-mirror__key--lit")
              (when (and light? (= id selected)) "push-mirror__key--selected")]
      :style (when color {"--key-color" color})
      ;; Only a button no other part owns can take a binding, as on the Push;
      ;; any button can take a light.
      :disabled (not free?)
      :aria-pressed (when light? (= id selected))
      :title (str text (cond animated? ", animated" color (str ", lit " color) :else ", dark")
                  (cond light? ". Click to edit its light." free? ". Click to pick its action." :else ". Its role is fixed."))
      :aria-label (str text (cond animated? ", animated" color ", lit" :else ", dark")
                       (cond light? ": edit its light" free? ": pick its action"))
      :on-click (fn []
                  (if light?
                    (rf/dispatch [::push-light/select id])
                    (do
                      ;; The palette opens in Studio's main window, also from a detached panel.
                      (.focus js/window)
                      (rf/dispatch [:palette/open-bind {:device-kind :push-3 :control id :at (.now js/Date)}]))))}
     [:span.push-mirror__label shown]]))

(defn- row [opts colors bindable ids class]
  (into [:div {:class class}] (map (fn [id] ^{:key id} [keycap opts colors bindable id])) ids))

(defn panel
  "The Push panel's content for a layout tile of tier (:compact and
  :single show the function buttons only)."
  [_db tier]
  (let [shown @(rf/subscribe [::sessions])
        small? (contains? #{:compact :single} tier)
        {light-mode :mode selected :selected m :model} @(rf/subscribe [::push-light/state])
        opts {:light? (and (not small?) (= :light light-mode)) :selected selected
              :animated (set (keys (:animations m)))}]
    (if (empty? shown)
      [:p.small.muted.tile-empty "Connect a Push 3 to see its buttons here."]
      (-> (into [:div.push-mirror
             [push-light/preview-style]
             (when-not small? [push-light/mode-switch])]
            (for [[session colors mode bindable] shown]
              ^{:key session}
              [:section.push-mirror__device {:aria-label (str "Push 3 " session)}
               (when (> (count shown) 1) [:h3.push-mirror__session session])
               [:div.push-mirror__main
                (when-not small?
                  [:div.push-mirror__display
                   [row opts colors bindable (mapv #(keyword (str "upper-" %)) (range 1 9)) "push-mirror__display-row"]
                   ;; The display strip names the mode the Push is in.
                   [:p.push-mirror__screen (or mode "")]
                   [row opts colors bindable (mapv #(keyword (str "lower-" %)) (range 1 9)) "push-mirror__display-row"]])
                (into [:div.push-mirror__functions]
                      (map-indexed (fn [i ids] ^{:key i} [row opts colors bindable ids "push-mirror__group"]))
                      function-buttons)]
               ;; The scene column sits right of everything, as on the hardware.
               (when-not small?
                 [row opts colors bindable (mapv #(keyword (str "scene-" %)) (range 1 9)) "push-mirror__scenes"])]))
          ;; One editor for every connected Push 3: stored lights apply to all of them.
          (conj (when (:light? opts) [push-light/editor label]))))))

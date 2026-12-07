(ns tolglow.studio.glass-lab
  "The `/lab/glass` page: glass surfaces over a busy, moving backdrop, with
  the `--glass-*` tokens on sliders, a blur-only switch and timings (map draw
  per surface, frame interval) for comparing refraction against the blur
  fallback on the same machine. No show socket; nothing here is live."
  (:require [reagent.core :as r]
            [tolglow.studio.ui.glass :as glass]))

(def ^:private sliders
  [{:token "--glass-opacity" :label "Opacity" :min 0 :max 100 :step 1 :unit "%"}
   {:token "--glass-blur" :label "Blur" :min 0 :max 2 :step 0.05 :unit "rem"}
   {:token "--glass-bezel" :label "Bezel" :min 0.2 :max 4 :step 0.1 :unit "rem"}
   {:token "--glass-depth" :label "Depth" :min 0 :max 6 :step 0.1 :unit "rem"}
   {:token "--glass-ior" :label "Index" :min 1.05 :max 2.4 :step 0.05 :unit ""}
   {:token "--glass-saturate" :label "Saturate" :min 0 :max 3 :step 0.1 :unit ""}])

(def ^:private defaults
  {"--glass-opacity" 82 "--glass-blur" 0.3 "--glass-bezel" 1.1
   "--glass-depth" 2 "--glass-ior" 1.5 "--glass-saturate" 1.5})

(defn- backdrop []
  [:div.glass-lab__backdrop {:aria-hidden true}
   [:div.glass-lab__sweep]
   (into [:div.glass-lab__pads]
         (for [i (range 48)
               :let [s (nth [:active :running :success :info :warning :error :closed :faint] (mod i 8))]]
           [:div.glass-lab__pad {:class (str "status--" (name s))} (str "Cue " (inc i))]))
   [:p.glass-lab__text
    (apply str (repeat 12 "Lights follow the bar; the bezel bends what sits behind it. "))]])

(defn- frame-meter
  "Mean and worst animation-frame interval over the last second."
  []
  (r/with-let [stats (r/atom nil)
               samples (atom [])
               last-t (atom nil)
               raf (atom nil)
               tick (fn tick [t]
                      (when-let [p @last-t] (swap! samples conj (- t p)))
                      (reset! last-t t)
                      (when (>= (reduce + @samples) 1000)
                        (let [xs @samples]
                          (reset! stats {:mean (/ (reduce + xs) (count xs)) :worst (reduce max xs)})
                          (reset! samples [])))
                      (reset! raf (js/requestAnimationFrame tick)))
               _ (reset! raf (js/requestAnimationFrame tick))]
    (let [{:keys [mean worst]} @stats]
      [:output.glass-lab__meter {:data-testid "frame-meter"}
       (if mean (str "frame " (.toFixed mean 1) " ms, worst " (.toFixed worst 1) " ms") "frame …")])
    (finally (js/cancelAnimationFrame @raf))))

(defn view []
  (r/with-let [values (r/atom defaults)
               blur-only? (r/atom false)]
    (let [vs @values
          style (into {} (for [{:keys [token unit]} sliders] [token (str (get vs token) unit)]))
          refract? (not @blur-only?)
          ;; Token changes don't resize anything, so remount to redraw maps.
          k (str refract? (hash vs))]
      [:main.glass-lab {:style style :data-refraction (str (and refract? (glass/refraction-supported?)))}
       [backdrop]
       ^{:key (str "menu" k)}
       [glass/<glass> {:refract? refract? :class "glass-lab__panel glass-lab__panel--menu"}
        [:h2 "Default"]
        (for [item ["Open show" "Duplicate cue" "Export" "End shell"]]
          ^{:key item} [:button.glass-lab__item {:type "button"} item])]
       ^{:key (str "clear" k)}
       [glass/<glass> {:refract? refract? :variant :clear :class "glass-lab__panel glass-lab__panel--clear"}
        [:h2 "Clear"] [:p "Lower opacity, for a surface over content you keep watching."]]
       ^{:key (str "solid" k)}
       [glass/<glass> {:refract? refract? :variant :solid :class "glass-lab__panel glass-lab__panel--solid"}
        [:h2 "Solid"] [:p "Nearly opaque, for dense menus and forms."]]
       ^{:key (str "popover" k)}
       [glass/<glass> {:refract? refract? :props {:id "glass-lab-popover" :popover "auto"}
                       :class "glass-lab__panel glass-lab__popover"}
        [:h2 "Popover"] [:p "Top layer, Popover API."]]
       [:section.glass-lab__controls.glass.glass--solid {:aria-label "Glass tokens"}
        [:h1 "Liquid glass"]
        [:label.glass-lab__switch
         [:input {:type "checkbox" :checked @blur-only? :on-change #(swap! blur-only? not)}]
         " Blur only"]
        [:button {:data-icon "toggle-left" :type "button" :popovertarget "glass-lab-popover"} "Toggle popover"]
        (for [{:keys [token label min max step unit]} sliders]
          ^{:key token}
          [:label.glass-lab__slider
           [:span label] [:output (str (get vs token) unit)]
           [:input {:type "range" :min min :max max :step step :value (get vs token)
                    :on-change #(swap! values assoc token (js/parseFloat (.. % -target -value)))}]])
        [:p.glass-lab__support
         (if (glass/refraction-supported?)
           "Refraction: on (Chromium)"
           "Refraction: off here, blur surface")]
        [frame-meter]]])))

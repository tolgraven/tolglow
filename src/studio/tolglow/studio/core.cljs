(ns tolglow.studio.core
  (:require [re-frame.core :as rf]
            [reagent.dom.client :as rdom]
            [tolglow.studio.events]
            [tolglow.studio.ui.row]
            [tolglow.studio.navigation :as nav]
            [tolglow.studio.panel-layout :as panel-layout]
            [tolglow.studio.command-palette :as palette]
            [tolglow.studio.ui.dropdown :as dropdown]
            [tolglow.studio.studio-intent :as studio-intent]
            [tolglow.studio.subs]
            [tolglow.studio.interop]
            [tolglow.studio.views :as views]
            [tolglow.studio.push-display :as push-display]
            [tolglow.studio.repl :as repl]
            [tolglow.studio.walkthrough :as walkthrough]
            [tolglow.studio.glass-lab :as glass-lab]))

(defonce root (atom nil))

(defonce listeners (atom []))

(defn mount! []
  (when-not @root (reset! root (rdom/create-root (.getElementById js/document "app"))))
  (rdom/render @root
               (case (get-in (nav/current-match) [:data :surface])
                 :push-display [push-display/component]
                 :repl [repl/console-view]
                 :walkthrough [walkthrough/view]
                 :glass-lab [glass-lab/view]
                 :studio [views/studio]
                 [:main [:h1 "Page not found"] [:a {:href (nav/href :home)} "Open Studio"]])))

(defn- listen! [target event handler]
  (.addEventListener target event handler)
  (swap! listeners conj [target event handler]))

(defn- install-listeners! []
  (doseq [[target event handler] @listeners] (.removeEventListener target event handler))
  (reset! listeners [])
  (listen! js/window "blur" #(rf/dispatch [:studio/release-pointers]))
  (when (fn? (aget js/window "matchMedia"))
    (doseq [query (vals panel-layout/media-queries)]
      (listen! (js/matchMedia query) "change" #(rf/dispatch [:panel-layout/class (panel-layout/media-class)]))))
  (listen! js/window "pagehide" #(do (rf/dispatch-sync [:studio/release-pointers true]) (rf/dispatch-sync [:chat/cancel]) (rf/dispatch-sync [:repl/close])))
  (listen! js/document "visibilitychange" #(when (.-hidden js/document) (rf/dispatch [:studio/release-pointers true])))
  (listen! js/window "keyup" (fn [event]
                               (when (contains? #{" " "Enter"} (.-key event))
                                 (rf/dispatch [:studio/gesture-cancel "keyboard"]))))
  (listen! js/document "keydown" palette/handle-keydown!)
  (listen! js/document "pointerdown" palette/reset-sequence!)
  ;; The tab touched last runs a Push's Studio-mode intents (#1415).
  (listen! js/document "pointerdown" studio-intent/claim!)
  (listen! js/document "keydown" studio-intent/claim!)
  (studio-intent/install!)
  (palette/install!))

(defn ^:export init! []
  ;; Every surface of this page: selects open our list, not the browser's
  ;; menu. Pop-out windows install it on their own document.
  (dropdown/install!)
  (let [match (nav/current-match)]
    (case (get-in match [:data :surface])
      :push-display (do (.add (.-classList (.-body js/document)) "push-display-page")
                        (push-display/install-api!)
                        (rf/dispatch-sync [:push-display/update {}]))
      :repl (let [session (get-in match [:query-params :session-id])]
              (rf/dispatch-sync [:repl/open true (if (string? session) session "main")]))
      :studio (do (rf/dispatch-sync [:studio/initialize (str (random-uuid))])
                  (rf/dispatch-sync [:panel-layout/initialize])
                  (rf/dispatch-sync [:row/restore])
                  (nav/start!)
                  (install-listeners!))
      :walkthrough (do (.add (.-classList (.-body js/document)) "walkthrough-body")
                       (rf/dispatch-sync [:studio/initialize (str (random-uuid))]))
      nil))
  (mount!))

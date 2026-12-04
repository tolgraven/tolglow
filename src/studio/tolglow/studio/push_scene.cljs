(ns tolglow.studio.push-scene
  "The passive Push venue panel. A capture receives one immutable show frame."
  (:require [reagent.core :as r]
            [tolglow.studio.volume-optics :as optics]))

(defonce ^:private active (volatile! nil))

(defn rendered! []
  (some-> @active (aget "pendingFrame")))

(defn- mounted? [component] (identical? @active component))

(defn- geometry [shape]
  (cond-> (update shape :shape keyword)
    (:geometry shape) (update :geometry geometry)
    (:parts shape) (update :parts #(mapv geometry %))))

(defn- prepare-frame [owner scene]
  (let [signals (update-vals (:optical-signals scene) #(update % :volume geometry))
        surface (optics/prepare (aget owner "surfaceCache") signals)]
    (aset owner "surfaceCache" surface)
    (clj->js (cond-> (dissoc scene :optical-signals)
               (seq (:objects surface))
               (assoc :glass-volumes (:objects surface) :glass-meshes (:meshes surface)))
             :keyword-fn #(subs (str %) 1))))

(defn- dispose! [component]
  (let [engine (aget component "engine")
        canvas (aget component "canvas")]
    (aset component "engine" nil)
    (aset component "canvas" nil)
    (aset component "surfaceCache" nil)
    (when canvas
      (.removeEventListener canvas "webglcontextlost" (aget component "contextLost"))
      (.remove canvas))
    (when engine (js-invoke engine "dispose"))))

(defn- invalidate! [component]
  (aset component "ticket" (inc (or (aget component "ticket") 0)))
  (aset component "pendingFrame" nil))

(defn- retire! [component]
  (invalidate! component)
  (dispose! component))

(defn- park! [component]
  (when (aget component "pendingFrame") (invalidate! component))
  (when-let [canvas (aget component "canvas")]
    (when (.-isConnected canvas)
      (let [engine (aget component "engine")]
        (if (and engine (js-invoke engine "suspend" #(dispose! component)))
          (do (.remove canvas) (aset component "surfaceCache" nil))
          (dispose! component))))))

(defn- acquire! [component module]
  (let [canvas (.createElement js/document "canvas")]
    (.setAttribute canvas "aria-label" "Rendered show rig")
    (set! (.-width canvas) 960)
    (set! (.-height canvas) 160)
    (aset component "canvas" canvas)
    (.replaceChildren (aget component "canvasMount") canvas)
    (let [engine (js/Reflect.construct (aget module "PushScene") #js [canvas])]
      (.addEventListener canvas "webglcontextlost" (aget component "contextLost"))
      (aset component "engine" engine)
      engine)))

(defn- current-frame? [component ticket]
  (and (mounted? component) (= ticket (aget component "ticket"))
       (not (or (.-hidden js/document) (aget component "pageInactive")))))

(defn- draw! [component ticket scene module]
  (when (current-frame? component ticket)
    (let [canvas (aget component "canvas")
          parked-engine (aget component "engine")
          parked? (and canvas (not (.-isConnected canvas)))
          resumed? (and parked? parked-engine (js-invoke parked-engine "resume"))]
      (when parked?
        (if resumed?
          (.replaceChildren (aget component "canvasMount") canvas)
          (dispose! component)))
      (let [engine (or (aget component "engine") (acquire! component module))
            frame (prepare-frame component scene)
            drew? (or (js-invoke engine "update" frame)
                      (when resumed?
                        (dispose! component)
                        (js-invoke (acquire! component module) "update" frame)))]
        (if drew?
          (set! (.-textContent (aget component "status")) "")
          (when resumed?
            (dispose! component)
            (set! (.-textContent (aget component "status")) "Venue unavailable")))))))

(defn- request-frame! [component]
  (let [{:keys [scene parked?]} (second (r/argv component))]
    (cond
      (or (.-hidden js/document) (aget component "pageInactive")) (retire! component)
      parked? (park! component)
      scene (let [ticket (inc (or (aget component "ticket") 0))
                  load (or (aget component "module") (js-invoke js/globalThis "tolglowLoadEngine" "preview"))]
              (aset component "ticket" ticket)
              (aset component "module" load)
              (aset component "pendingFrame"
                    (-> load
                        (.then #(draw! component ticket scene %))
                        (.catch (fn [error]
                                  (when (current-frame? component ticket)
                                    (dispose! component)
                                    (set! (.-textContent (aget component "status"))
                                          (str "Venue unavailable · " (.-message error)))))))))
      :else (retire! component))))

(def view
  (r/create-class
   {:display-name "PushVenuePreview"
    :component-did-mount
    (fn [component]
      (let [element (aget component "root")
            on-visibility #(request-frame! component)
            on-exit #(do (aset component "pageInactive" true) (retire! component))
            on-return #(do (aset component "pageInactive" false) (request-frame! component))
            on-context-loss #(when-let [canvas (aget component "canvas")]
                               (when-not (.-isConnected canvas)
                                 ;; If a Room return is already queued, it can acquire a fresh renderer.
                                 (dispose! component)))]
        (vreset! active component)
        (aset component "status" (.querySelector element ".push-scene-status"))
        (aset component "canvasMount" (.querySelector element ".push-scene-canvas"))
        (aset component "visibility" on-visibility)
        (aset component "pageExit" on-exit)
        (aset component "pageReturn" on-return)
        (aset component "contextLost" on-context-loss)
        (.addEventListener js/document "visibilitychange" on-visibility)
        (.addEventListener js/window "pagehide" on-exit)
        (.addEventListener js/window "pageshow" on-return)
        (request-frame! component)))
    :component-did-update (fn [component _] (request-frame! component))
    :component-will-unmount (fn [component]
                              (.removeEventListener js/document "visibilitychange" (aget component "visibility"))
                              (.removeEventListener js/window "pagehide" (aget component "pageExit"))
                              (.removeEventListener js/window "pageshow" (aget component "pageReturn"))
                              (when (mounted? component) (vreset! active nil))
                              (retire! component))
    :reagent-render
    (fn [{:keys [scene display-mode parked?]} & [controls]]
      (let [component (r/current-component)
            rig? (#{:rig "rig"} display-mode)
            camera (some-> (:camera scene) name)]
        [:section (cond-> {:ref #(aset component "root" %)}
                    parked? (assoc :hidden true)
                    (not parked?) (assoc :class "push-scene" :aria-label (if rig? "Rig configuration space" "Live venue simulator")))
         [:div.push-scene-canvas]
         (when-not parked? controls)
         (when-not parked?
           [:div.push-scene-caption [:strong (if rig? "RIG" "LIVE")]
            [:span (case camera "panorama" "Panorama" "audience" "Audience" "Fit rig")]
            (when-let [fixture (get-in scene [:editor :fixture-name])] [:span.push-rig-fixture fixture])
            [:span (str (count (get-in scene [:rig :fixtures])) " / " (:fixture-count scene 0) " fixtures")]])
         [:span.push-scene-status {:role "status"}]]))}))

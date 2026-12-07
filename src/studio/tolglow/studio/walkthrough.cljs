(ns tolglow.studio.walkthrough
  "Glasses walkthrough (#1256): the Perform Room alone, filling its display,
  with the camera following an external head pose.

  The iPhone app loads `/walkthrough` in the window it puts on XR glasses and
  dispatches `tolglow:head-pose` CustomEvents on `window` from ARKit. The
  detail is `{position [x y z], orientation [x y z w], diagonal-fov degrees,
  view "venue"|"field"}` in rig metres (Y up, room floor centre at the
  origin), or null to end tracking. Venue view draws the room as depth-only
  occluders on black, for the real venue seen through the glasses; field view
  draws the room closed, for rehearsing anywhere else. Poses go straight to the preview engine, not through app-db, so
  60 Hz head motion re-renders nothing in Reagent."
  (:require [reagent.core :as r]
            [tolglow.studio.interop :as interop]
            [tolglow.studio.views :as views]))

(def pose-event "tolglow:head-pose")

(defn- pose! [event]
  (when-let [engine (interop/preview-engine @interop/engines :perform)]
    (when (fn? (aget engine "setTrackedPose"))
      (try (let [detail (.-detail event)
                 view (when detail (#{"venue" "field"} (aget detail "view")))]
             (when (not= view (aget engine "walkthroughView"))
               (js-invoke engine "setWalkthroughView" view))
             (js-invoke engine "setTrackedPose" detail))
           (catch :default error (js/console.warn "Ignored head pose:" (.-message error)))))))

(defn view []
  (r/with-let [_ (.addEventListener js/window pose-event pose!)]
    [:main.walkthrough-page {:aria-label "Glasses walkthrough"} [views/room-scene]]
    (finally (.removeEventListener js/window pose-event pose!))))

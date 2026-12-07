(ns tolglow.studio.test-reactive
  "Read subscriptions and render views from tests the way a mounted view does:
  inside a reaction. Outside one, re-frame warns that subscribe was called
  outside a reactive context and caches a subscription nobody disposes."
  (:require [re-frame.core :as rf]
            [reagent.ratom :as ratom]))

(defn reactive
  "Call f inside a short-lived reaction and return its value."
  [f]
  (let [reaction (ratom/make-reaction f :auto-run true)]
    (try @reaction (finally (ratom/dispose! reaction)))))

(defn sub
  "The current value of query, read as a view reads it."
  [query]
  (reactive #(deref (rf/subscribe query))))

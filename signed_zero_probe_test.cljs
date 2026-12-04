(ns tolglow.studio.signed-zero-probe-test
  (:require ["node:fs" :as fs]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [cljs.test :refer-macros [deftest is]]
            [reagent.core :as reagent]
            [tolglow.authoring.parameter-controls :as controls]
            [tolglow.studio.numeric-display :as numeric]
            [tolglow.studio.push-display :as push-display]
            [tolglow.transit :as transit]))

(deftest replay-real-push-projections-with-the-studio-formatter
  (let [file (str (.. js/process -env -SIGNED_ZERO_CAPTURE) "/semantic-views.transit.json")
        views (transit/decode (.readFileSync fs file "utf8"))]
    (is (= 10 (count views)))
    (doseq [{:keys [case sample stored width push3-slot push3-view] :as receipt} views]
      (let [schema (get-in push3-view [:parameters push3-slot :schema])
            axis-schema (first (controls/component-schemas schema))
            markup (renderToStaticMarkup (reagent/as-element
                                            [push-display/display (push-display/observe-view nil push3-view)]))
            browser-label (second (re-find #"<output class=\"push-axis-reading\">([^<]+)</output>" markup))
            studio-label (numeric/number-label axis-schema stored)
            observation (assoc (dissoc receipt :push3-view) :studio studio-label :push3-browser browser-label)]
        (is (string? browser-label))
        (when (= :tiny-negative sample)
          (is (= (if width "0" "-1.23e-7") studio-label browser-label)))
        (js/console.log "SIGNED ZERO" (pr-str observation))))))

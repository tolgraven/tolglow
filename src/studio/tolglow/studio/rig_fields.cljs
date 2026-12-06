(ns tolglow.studio.rig-fields
  (:require [reagent.core :as r]
            [re-frame.core :as rf]))

(defn number-field
  "Optional fields commit nil for a cleared input and pass invalid input to their event for feedback."
  [label number event & [{:keys [optional?] :as options}]]
  (r/with-let [draft (r/atom nil)]
    (let [commit! (fn [e]
                    (let [text (.. e -target -value)
                          value (js/Number text)]
                      (if optional?
                        (let [bad-input? (.. e -target -validity -badInput)]
                          (when (or (some? @draft) bad-input?)
                            (rf/dispatch-sync (conj event (cond bad-input? js/NaN (empty? text) nil :else value)))))
                        (when (and (seq text) (js/Number.isFinite value))
                          (rf/dispatch-sync (conj event value)))))
                    (reset! draft nil))]
      [:label label
       [:input (merge {:type "number" :step 0.1 :aria-label label :value (or @draft number (if optional? "" 0))
                       :on-change #(reset! draft (.. % -target -value))
                       :on-blur commit!
                       :on-key-down #(when (= "Enter" (.-key %)) (.blur (.-target %)))}
                      (dissoc options :optional?))]])))

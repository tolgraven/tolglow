(ns tolglow.studio.candidate-look
  (:require [clojure.string :as str]
            [reagent.core :as r]
            [tolglow.studio.numeric-display :as display]))

(def ^:private page-size 10)

(def ^:private measurements
  {"n" ["Head count"]
   "lit" ["Lit fraction" :percent]
   "level" ["Mean local level" :percent]
   "global_level" ["Mean global level" :percent]
   "brightness" ["Weighted brightness" :percent]
   "rgb" ["Visible color (RGB)" :rgb]
   "aim" ["Beam direction (XYZ)" :vector]
   "spread" ["Aim dispersion" :percent]
   "zoom" ["Zoom control" :percent]
   "strobe" ["Strobe activity" :percent]
   "motion" ["Movement" :percent]
   "movement" ["Movement" :percent]
   "coverage" ["Coverage" :percent]
   "flashing" ["Flashing" :percent]
   "activity" ["Activity score" :percent]
   "budget_use_w" ["Estimated power" :watts]
   "budget_limit_w" ["Power limit" :watts]
   "budget_active" ["Budgeted sources"]})

(defn- sorted-keys [a b]
  (sort (into (set (keys a)) (keys b))))

(defn- row-columns [legend row]
  (mapv #(or (get legend %) %) (range (count row))))

(defn- changed-cells [group fields baseline candidate [baseline-default candidate-default]]
  (for [field fields
        :let [before (get baseline field baseline-default)
              after (get candidate field candidate-default)]
        :when (not= before after)]
    {:group group :field field :before before :after after}))

(defn measurement-changes
  "Compare compact look measurements by name. Wire paths can replace a row or
  the entire look, and column indices belong to the legend on each side."
  [{baseline "baseline" candidate "candidate"}]
  (let [default #(when-not (= "unavailable" (get % "status")) ::absent)
        defaults [(default baseline) (default candidate)]
        before-meters (get baseline "meters")
        after-meters (get candidate "meters")
        {before-legend "legend" before-rows "rows"} (get baseline "groups")
        {after-legend "legend" after-rows "rows"} (get candidate "groups")]
    (into (vec (changed-cells nil (sorted-keys before-meters after-meters)
                              before-meters after-meters defaults))
          (mapcat (fn [group]
                    (let [before (get before-rows group)
                          after (get after-rows group)
                          before-columns (row-columns before-legend before)
                          after-columns (row-columns after-legend after)]
                      (changed-cells group (distinct (concat before-columns after-columns))
                                     (zipmap before-columns before) (zipmap after-columns after) defaults))))
          (sorted-keys before-rows after-rows))))

(defn- measurement [group field]
  (cond
    (and group (= "strobe" field)) ["Strobe control" :percent]
    (contains? measurements field) (get measurements field)
    (number? field) [(str "Column " (inc field))]
    :else [(str/replace-first (str/replace field #"[_-]+" " ") #"^\S" str/upper-case)]))

(defn measurement-value
  "Format the decoded value, preserving the wire distinction between missing,
  unavailable and zero. RGB text retains more precision than an 8-bit swatch."
  [unit value]
  (cond
    (= ::absent value) {:text "Absent" :muted? true}
    (nil? value) {:text "Unavailable" :muted? true}
    (display/finite? value)
    {:text (case unit
             :percent (str (display/number-label (* 100 value)) "%")
             :watts (str (display/number-label value) " W")
             (display/number-label value))}
    (and (#{:rgb :vector} unit) (vector? value) (= 3 (count value)) (every? display/finite? value))
    (cond-> {:text (str "(" (str/join ", " (map display/number-label value)) ")")}
      (and (= :rgb unit) (every? #(<= 0 % 1) value))
      (assoc :swatch (str "rgb(" (str/join ", " (map #(str (* 100 %) "%") value)) ")")))
    :else (let [text (if (string? value) value (js/JSON.stringify (clj->js value)))]
            {:text (if (<= (count text) 80) text (str (subs text 0 79) "…"))})))

(defn- value-cell [class unit value]
  (let [{:keys [text muted? swatch]} (measurement-value unit value)]
    [:td {:class class}
     [:span.debug-look-value {:class (when muted? "muted")}
      (when swatch [:span.debug-look-swatch {:aria-hidden true :style {:background-color swatch}}])
      [:span text]]]))

(defn- change-table [rows]
  [:div.debug-look-table
   [:table
    [:caption.sr-only "Changed lighting measurements"]
    [:colgroup [:col.debug-look-measurement] [:col] [:col]]
    [:thead
     [:tr
      [:th {:scope "col"} "Measurement"]
      [:th {:scope "col"} "Baseline"]
      [:th.debug-look-after {:scope "col"} "Candidate"]]]
    (for [group-rows (partition-by :group rows)
          :let [group (:group (first group-rows))]]
      ^{:key (if group (str "group-" group) "rig")}
      [:tbody
       [:tr.debug-look-group
        [:th {:scope "rowgroup" :col-span 3}
         (when group [:span.sr-only "Fixture group "])
         (or group "Rig-wide meters")]]
       (for [{:keys [field before after]} group-rows
             :let [[label unit] (measurement group field)]]
         ^{:key (pr-str field)}
         [:tr.debug-look-row
          [:th {:scope "row"} label
           (when-let [change (cond (= ::absent before) "Added" (= ::absent after) "Removed")]
             [:span.debug-look-change " " change])]
          [value-cell "debug-look-before" unit before]
          [value-cell "debug-look-after" unit after]])])]])

(defn- json-details [label description data]
  (r/with-let [open? (r/atom false)]
    [:details {:on-toggle #(reset! open? (.. % -currentTarget -open))}
     [:summary label]
     (when @open?
       [:pre {:aria-label description :tab-index 0} (js/JSON.stringify (clj->js data) nil 2)])]))

(defn- comparison-content [preview rows]
  (r/with-let [selection (r/atom nil)]
    (let [total (count rows)
          [previous-preview previous-page] @selection
          page (if (identical? previous-preview preview) previous-page 0)
          start (* page-size page)
          end (min total (+ start page-size))]
      [:<>
       (when (> total page-size)
         [:div.debug-look-pages
          [:span {:role "status"} (inc start) "–" end " of " total]
          [:button.button {:data-icon "chevron-left" :type "button" :aria-disabled (zero? start) :aria-label "Previous changes"
                           :on-click #(when (pos? start) (reset! selection [preview (dec page)]))}
           "Previous"]
          [:button.button {:data-icon "chevron-right" :type "button" :aria-disabled (= end total) :aria-label "Next changes"
                           :on-click #(when (< end total) (reset! selection [preview (inc page)]))}
           "Next"]])
       (when (pos? total) [change-table (subvec rows start end)])
       [:div.debug-look-details
        [json-details "Raw changes" "Candidate look changes" (get preview "changes")]
        [json-details "Measured looks" "Measured looks JSON" (select-keys preview ["baseline" "candidate"])]]])))

(defn comparison [preview notice]
  (let [rows (when preview @(r/track measurement-changes preview))
        total (count rows)
        baseline-unavailable? (= "unavailable" (get-in preview ["baseline" "status"]))
        candidate-unavailable? (= "unavailable" (get-in preview ["candidate" "status"]))]
    [:<>
     [:div.debug-look-meta {:role "status"}
      (when (or notice preview)
        [:strong (cond
                   notice notice
                   (and baseline-unavailable? candidate-unavailable?) "Measurements unavailable"
                   baseline-unavailable? "Baseline measurements unavailable"
                   candidate-unavailable? "Candidate measurements unavailable"
                   (zero? total) "No changed measurements"
                   :else (str total (if (= total 1) " changed measurement" " changed measurements")))])
      (when preview [:span "Baseline frame " (get-in preview ["id" "frame"]) " · Look v" (get preview "v")])]
     (when preview [comparison-content preview rows])]))

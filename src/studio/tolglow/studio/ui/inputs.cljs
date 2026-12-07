(ns tolglow.studio.ui.inputs
  "Shared input primitives (docs/style-guide.md section 11). `<field>` owns
  the title of every labelled control, so views never place titles
  themselves; `controls.css` styles it.")

(def label-placements
  "Title placements under review: `inset` (the default), `right`, `inside`."
  #{"inset" "right" "inside"})

(defn <field>
  "A `label.field` with a title and one control. Options: `:title`, `:for`,
  `:class` (added classes) and `:props` (label attributes, merged last)."
  [{:keys [title class props] :as options} control]
  [:label.field (merge (cond-> (select-keys options [:for])
                         class (assoc :class class))
                       props)
   [:span.field__title title]
   control])

(defn install-label-placement!
  "Apply a `?field-label=` review choice to `document`. Unknown values keep the
  default."
  [^js document search]
  (let [choice (.get (js/URLSearchParams. search) "field-label")]
    (when (contains? label-placements choice)
      (.setAttribute (.-documentElement document) "data-field-label" choice))))

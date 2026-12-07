(ns tolglow.studio.field
  "The labelled form field shared by Studio views: a title and one control in a
  `label.field`. Its look comes from `controls.css`; the title placement is a
  document-wide choice (`data-field-label` on the root element) so views never
  restyle titles one by one.")

(def label-placements
  "Title placements under review. `inset` is the default."
  #{"inset" "right" "inside"})

(defn field
  "A `<label class=field>` with `title` above (or inside) `control`. Other
  `attrs` go on the label, such as `:for` or `:class`."
  [{:keys [title] :as attrs} control]
  [:label.field (dissoc attrs :title)
   [:span.field-title title]
   control])

(defn install-label-placement!
  "Apply a `?field-label=` review choice to `document`. Unknown values leave
  the default."
  [^js document search]
  (let [choice (.get (js/URLSearchParams. search) "field-label")]
    (when (contains? label-placements choice)
      (.setAttribute (.-documentElement document) "data-field-label" choice))))

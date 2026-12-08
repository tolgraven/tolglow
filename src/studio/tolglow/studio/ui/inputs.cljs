(ns tolglow.studio.ui.inputs
  "Shared input primitives (docs/style-guide.md section 11). `<field>` owns
  the title of every labelled control, so views never place titles
  themselves; `controls.css` styles it.")

(defn <field>
  "A `label.field` with a title and one control. The title sits small in the
  control's top-right corner (Joen's pick, 2026-12-08); its length is handed
  to CSS so the value never runs under it. Options: `:title`, `:for`,
  `:class` (added classes) and `:props` (label attributes, merged last)."
  [{:keys [title class props] :as options} control]
  [:label.field (-> (cond-> (select-keys options [:for]) class (assoc :class class))
                    (merge (dissoc props :style))
                    ;; A caller's :style adds to the title length, never replaces it.
                    (assoc :style (merge (:style props) {"--field-title-ch" (if (string? title) (count title) 0)})))
   [:span.field__title title]
   control])

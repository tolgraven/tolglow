(ns tolglow.studio.ui.help
  "Panel help text (#1449): one line up front, the rest behind a small
  \"More\" fold, so a panel's controls aren't pushed below three or four
  lines of prose.")

(defn <help>
  "`lead` is the one sentence a first-time reader needs; `more` (optional)
  is the detail, shown when the fold is opened. `topic` names the panel for
  screen readers, so several folds on one page aren't all just \"More\"."
  ([lead] (<help> nil lead nil))
  ([topic lead more]
   [:div.panel-help
    [:p.small.muted.panel-help__lead lead]
    (when more
      [:details.panel-help__more
       [:summary "More" (when topic [:span.sr-only (str " about " topic)])]
       [:p.small.muted more]])]))

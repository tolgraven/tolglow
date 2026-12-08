(ns tolglow.studio.ui.status
  "The shared status prop (docs/style-guide.md sections 5 and 11). A status
  keyword becomes the class `status--<s>`, and `status.css` maps that class to
  local `--s`, `--s-bg`, `--s-bg-hover`, `--s-bg-pressed` and `--s-line`
  variables, so a component tints its text, background and outline from one
  prop. Domain states stay on their own attributes (`data-status`,
  `data-state`); a view maps them to a status.")

(def statuses
  "The eight statuses of the style guide, in its order."
  #{:active :running :success :info :warning :error :closed :faint})

(defn status-class
  "The class for status `s`, or nil for no status. An unknown status warns in
  dev builds and renders as no status."
  [s]
  (cond
    (nil? s) nil
    (contains? statuses s) (str "status--" (name s))
    :else (do (when ^boolean goog.DEBUG
                (js/console.warn "ui.status: unknown status" (pr-str s)))
              nil)))

(defn- join-classes [& classes]
  (let [cs (remove empty? classes)]
    (when (seq cs) (apply str (interpose " " cs)))))

(defn with-status
  "Add the class for status `s` to the attribute map `props`."
  [props s]
  (if-let [c (join-classes (:class props) (status-class s))]
    (assoc props :class c)
    props))

(defn <status-badge>
  "A small pill tinted by `:status`. Takes an optional leading options map,
  then children: `[<status-badge> \"Idle\"]` or
  `[<status-badge> {:status :error} \"Failed\"]`. Options: `:status`,
  `:class` (added classes) and `:props` (attributes, merged last)."
  [& args]
  (let [[{:keys [status class props]} children]
        (if (map? (first args)) [(first args) (rest args)] [nil args])]
    (into [:span (merge (with-status {:class (join-classes "status-badge" class)} status)
                        props)]
          children)))

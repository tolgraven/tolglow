(ns tolglow.studio.ui.file-tree
  "A folding file tree: a Name header over one hairline-divided row per folder
  and file, folders first, each level indented 1.5rem (polytope's file tree)."
  (:require [clojure.string :as str]
            [reagent.core :as r]))

(defn build
  "Nests entries (maps with a slash-separated :path) into
  {:dirs {name subtree} :files {name entry}}."
  [entries]
  (reduce (fn [tree {:keys [path] :as entry}]
            (let [parts (str/split path #"/")]
              (assoc-in tree (concat (mapcat (fn [dir] [:dirs dir]) (butlast parts)) [:files (last parts)]) entry)))
          {} entries))

(defn- depth-style [depth] {"--file-tree-depth" depth})

(defn- rows
  "Hiccup rows for `tree` at `depth`; `prefix` is the folder path so far."
  [{:keys [dirs files]} depth prefix collapsed file-row]
  (concat
   (for [[dir subtree] (sort-by key dirs)
         :let [path (str prefix dir "/") open? (not (contains? @collapsed path))]]
     ^{:key path}
     [:<>
      [:button.file-tree__row.file-tree__dir
       {:type "button" :style (depth-style depth) :aria-expanded open? :title path
        :on-click #(swap! collapsed (if open? conj disj) path)}
       [:span.icon.file-tree__chevron {:data-icon (if open? "chevron-down" "chevron-right") :aria-hidden true}]
       [:span.icon {:data-icon (if open? "folder-open" "folder") :aria-hidden true}]
       [:span.file-tree__name dir]]
      (when open? (doall (rows subtree (inc depth) path collapsed file-row)))])
   (for [[name entry] (sort-by key files)]
     ^{:key (:path entry)}
     [file-row entry name (depth-style depth)])))

(defn <file-tree>
  "Options:
  :entries   maps with :path
  :file-row  (fn [entry name style]) -> the file's row; give it the
             `file-tree__row` class, `style` (its indent) and a leading
             `[:span.icon {:data-icon \"file\"}]`
  :label     accessible name of the tree
  :empty     shown when there are no entries"
  [_opts]
  (let [collapsed (r/atom #{})]
    (fn [{:keys [entries file-row label empty]}]
      [:div.file-tree {:role "group" :aria-label label}
       [:div.file-tree__header "Name"]
       (if (seq entries)
         (doall (rows (build entries) 0 "" collapsed file-row))
         [:p.file-tree__empty empty])])))

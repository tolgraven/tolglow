(ns tolglow.studio.ui.diff
  "Unified `git diff` text as one card per file: a header with the path and
  +/− counts that folds the file, over a table with old and new line numbers
  (polytope's diff cards)."
  (:require [clojure.string :as str]
            [reagent.core :as r]))

(defn- hunk-start
  "Old and new start lines of a `@@ -a,b +c,d @@` header."
  [line]
  (when-let [[_ old new] (re-find #"^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@" line)]
    [(js/parseInt old 10) (js/parseInt new 10)]))

(def ^:private escapes {"n" 10 "t" 9 "\"" 34 "\\" 92 "a" 7 "b" 8 "f" 12 "r" 13 "v" 11})

(defn unquote-path
  "Git C-quotes paths with unusual bytes (core.quotePath): `\"caf\\303\\251\"`
  is café. Unquoted paths come back unchanged."
  [path]
  (if-let [[_ body] (re-find #"^\"(.*)\"$" (or path ""))]
    (let [bytes (loop [i 0 out []]
                  (if (>= i (count body))
                    out
                    (let [c (nth body i)]
                      (if (and (= c "\\") (< (inc i) (count body)))
                        (if-let [octal (re-find #"^[0-7]{3}" (subs body (inc i)))]
                          (recur (+ i 4) (conj out (js/parseInt octal 8)))
                          (recur (+ i 2) (conj out (get escapes (nth body (inc i)) (.charCodeAt (nth body (inc i)) 0)))))
                        (let [encoded (.encode (js/TextEncoder.) c)]
                          (recur (inc i) (into out (array-seq encoded))))))))]
      (.decode (js/TextDecoder.) (js/Uint8Array.from (clj->js bytes))))
    path))

(defn- side-path
  "A `---`/`+++` path without its a/ or b/ prefix; nil for /dev/null."
  [path]
  (let [path (unquote-path (first (str/split path #"\t")))]
    (cond (= path "/dev/null") nil
          (re-find #"^[ab]/" path) (subs path 2)
          :else path)))

(def ^:private quoted #"\"(?:[^\"\\]|\\.)*\"")

(defn- git-paths
  "Old and new paths from a `diff --git a/x b/y` line (used until ---/+++),
  either side possibly C-quoted."
  [line]
  (when-let [[_ old new] (re-find (re-pattern (str "^diff --git (" (.-source quoted) "|a/.+?) (" (.-source quoted) "|b/.+)$")) line)]
    [(side-path old) (side-path new)]))

(defn- start-file [line]
  (let [[old new] (git-paths line)]
    {:old old :new new :status :modified :hunks [] :added 0 :removed 0}))

(defn- add-line [state kind entry]
  (let [{:keys [file]} state
        index (dec (count (:hunks file)))]
    (assoc state :file (update-in file [:hunks index :lines] conj (assoc entry :kind kind)))))

(defn- step [state line]
  (let [{:keys [file]} state
        in-hunk? (seq (:hunks file))]
    (cond
      (str/starts-with? line "diff --git ")
      (-> state (update :files #(cond-> % file (conj file))) (assoc :file (start-file line)))

      (nil? file) state

      (str/starts-with? line "@@")
      (let [[old new] (hunk-start line)]
        (-> state
            (update-in [:file :hunks] conj {:header line :lines []})
            (assoc :old (or old 0) :new (or new 0))))

      (and in-hunk? (str/starts-with? line "+"))
      (-> (add-line state :add {:new (:new state) :text (subs line 1)})
          (update :new inc) (update-in [:file :added] inc))

      (and in-hunk? (str/starts-with? line "-"))
      (-> (add-line state :del {:old (:old state) :text (subs line 1)})
          (update :old inc) (update-in [:file :removed] inc))

      (and in-hunk? (str/starts-with? line "\\"))
      (add-line state :meta {:text line})

      in-hunk?
      (-> (add-line state :context {:old (:old state) :new (:new state) :text (subs line (min 1 (count line)))})
          (update :old inc) (update :new inc))

      (str/starts-with? line "--- ") (assoc-in state [:file :old] (side-path (subs line 4)))
      (str/starts-with? line "+++ ") (assoc-in state [:file :new] (side-path (subs line 4)))
      (str/starts-with? line "new file mode") (assoc-in state [:file :status] :added)
      (str/starts-with? line "deleted file mode") (assoc-in state [:file :status] :deleted)
      (str/starts-with? line "rename from ") (-> state (assoc-in [:file :old] (unquote-path (subs line 12))) (assoc-in [:file :status] :renamed))
      (str/starts-with? line "rename to ") (assoc-in state [:file :new] (unquote-path (subs line 10)))
      (str/starts-with? line "Binary files ") (assoc-in state [:file :binary?] true)
      :else state)))

(defn parse
  "Splits `git diff` output into files:
  {:old :new :status (:modified :added :deleted :renamed) :binary? :added :removed
   :hunks [{:header :lines [{:kind (:add :del :context :meta) :old :new :text}]}]}.
  :old is nil for an added file and :new for a deleted one."
  [text]
  (let [{:keys [files file]} (reduce step {:files [] :file nil :old 0 :new 0} (str/split-lines (or text "")))]
    (cond-> files file (conj file))))

(defn- path-label [{:keys [old new status]}]
  (if (and (= :renamed status) old new (not= old new))
    (str old " → " new)
    (or new old)))

(defn- pill [modifier text]
  [:span {:class (str "diff-pill diff-pill--" modifier)} text])

(defn- line-row [{:keys [kind old new text]}]
  [:tr {:class (str "diff-table__line diff-table__line--" (name kind))}
   [:td.diff-table__number (when (#{:del :context} kind) old)]
   [:td.diff-table__number (when (#{:add :context} kind) new)]
   [:td.diff-table__sign {:aria-hidden true} (case kind :add "+" :del "-" "")]
   [:td.diff-table__code text]])

(defn- row-count [{:keys [hunks]}]
  (reduce + 0 (map #(inc (count (:lines %))) hunks)))

(defn- table [{:keys [hunks] :as file} limit class]
  (let [rows (mapcat (fn [{:keys [header lines]}]
                       (cons {:kind :hunk :text header} lines))
                     hunks)
        total (row-count file)]
    [:<>
    [:table {:class (str/join " " (remove nil? ["diff-table" class]))}
     [:colgroup [:col.diff-table__number-col] [:col.diff-table__number-col] [:col.diff-table__sign-col] [:col]]
     [:tbody
      (for [[index row] (map-indexed vector (take limit rows))]
        (if (= :hunk (:kind row))
          ^{:key index} [:tr.diff-table__hunk [:td {:col-span 4} (:text row)]]
          ^{:key index} [line-row row]))]]
     (when (> total limit)
       [:p.diff-card__truncated (str "Showing the first " limit " of " total " rows. The full change is in the worktree.")])]))

(defn <diff-card>
  "One file of a parsed diff. Options: :limit (most rows drawn, default 2000)
  and :table-class (added to the table)."
  [_file & [_opts]]
  (let [open? (r/atom true)]
    (fn [{:keys [status binary? added removed hunks] :as file} & [{:keys [limit table-class] :or {limit 2000}}]]
      (let [path (path-label file)]
        [:article.diff-card
         [:header.diff-card__header
          [:button.diff-card__toggle {:type "button" :aria-expanded @open?
                                      :data-icon (if @open? "chevron-down" "chevron-right")
                                      :on-click #(swap! open? not)}
           [:span.icon {:data-icon "file" :aria-hidden true}]
           [:span.diff-card__path path]]
          [:span.diff-card__pills
           (case status
             :added [pill "add" "New"]
             :deleted [pill "del" "Deleted"]
             :renamed [pill "info" "Renamed"]
             nil)
           (when binary? [pill "info" "Binary"])
           (when (pos? added) [pill "add" (str "+" added)])
           (when (pos? removed) [pill "del" (str "−" removed)])]]
         (when (and @open? (seq hunks))
           [table file limit table-class])]))))

(defn <diff>
  "Every file of `text` (git diff output) as a card. Options as for
  `<diff-card>`, plus :budget: most rows drawn across all cards (default
  6000); later cards get what is left."
  [text & [{:keys [limit budget] :or {limit 2000 budget 6000} :as opts}]]
  [:div.diff-cards
   (let [files (parse text)
         budgets (reductions (fn [left file] (max 0 (- left (min limit (row-count file))))) budget files)]
     (for [[index file left] (map vector (range) files budgets)]
       ;; Paths are unique in one diff; keying by them keeps fold state when
       ;; files above appear or disappear.
       ^{:key (or (path-label file) index)} [<diff-card> file (assoc opts :limit (min limit left))]))])

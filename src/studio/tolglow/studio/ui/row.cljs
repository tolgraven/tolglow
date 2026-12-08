(ns tolglow.studio.ui.row
  "Compact rows: the unit every Studio panel below Perform's fold is built
  from (ground-up redesign, Dec 2026). A row is one line: a status square,
  a title, the one to three live values that matter and at most one inline
  control. Its body (the details, and for now the setup form) shows as a
  peek under the row while the pointer rests on it, without moving the
  layout, and stays open in place once the row is clicked (pinned). Touch
  has no hover, so a tap pins.

  Which rows are pinned is app state ([:ui :rows]) kept in this browser, so
  a row stays open across views and reloads.

  `view-filter` is the box at the top of a view. It hides rows whose text,
  body included, doesn't contain the query, and groups left with none."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]))

(def statuses
  "Status names a row's square can show, each a --status-* token."
  #{:active :running :success :info :warning :error :closed :faint})

;; ---------------------------------------------------------------------------
;; Pinned rows

(def ^:private storage-key "tolglow.rows-open")

(defn- storage [] (try (.-localStorage js/window) (catch :default _ nil)))

(defn parse-stored
  "The stored {row id -> open?} map from its JSON text; {} for anything else."
  [text]
  (try (let [value (js->clj (js/JSON.parse (or text "{}")))]
         (if (map? value) (into {} (filter (fn [[k v]] (and (string? k) (boolean? v)))) value) {}))
       (catch :default _ {})))

(defn- read-stored [] (parse-stored (try (some-> (storage) (.getItem storage-key)) (catch :default _ nil))))

(rf/reg-cofx :row/stored (fn [cofx _] (assoc cofx :row/stored (read-stored))))

;; What this browser stored, read once when Studio starts (core/init!).
(rf/reg-event-fx :row/restore [(rf/inject-cofx :row/stored)]
  (fn [{:keys [db] stored :row/stored} _]
    (when-not (get-in db [:ui :rows-stored]) {:db (assoc-in db [:ui :rows-stored] stored)})))

(rf/reg-sub :row/session (fn [db [_ id]] (get-in db [:ui :rows id])))

(rf/reg-sub :row/stored (fn [db _] (get-in db [:ui :rows-stored])))

(rf/reg-fx :row/store
  (fn [[id open?]]
    (try (some-> (storage) (.setItem storage-key (js/JSON.stringify (clj->js (assoc (read-stored) id open?)))))
         (catch :default _ nil))))

(rf/reg-event-fx :row/pin
  (fn [{:keys [db]} [_ id open?]]
    {:db (assoc-in db [:ui :rows id] (boolean open?))
     :row/store [id (boolean open?)]}))

(defn open-state
  "Whether a row shows pinned: this session's choice, else the one stored in
  this browser, else the stored default for every row (key \"*\", which
  the browser QA scripts set to reach controls inside rows), else the row's
  own default."
  [session stored-map id default]
  (cond (some? session) session
        (contains? stored-map id) (get stored-map id)
        (contains? stored-map "*") (get stored-map "*")
        :else (boolean default)))

(defn pinned?
  "Whether row `id` shows pinned in `db`, for an event that only does its
  work while the row is open."
  [db id default]
  (open-state (get-in db [:ui :rows id]) (get-in db [:ui :rows-stored]) id default))

;; ---------------------------------------------------------------------------
;; Row

(defn- value-cell [[label value]]
  ;; A vector value is a component: a reading that updates at frame rate
  ;; subscribes there, so the rest of the row doesn't re-render with it.
  [:span.row__value (when (seq (str label)) [:span.row__value-label label]) (if (vector? value) value (str value))])

(defn values
  "The live values of a row: pairs of [label value]. A nil value drops its
  pair, so callers can pass optional readings without filtering."
  [pairs]
  (into [:span.row__values] (map-indexed (fn [i pair] ^{:key i} [value-cell pair]))
        (filter (comp some? second) pairs)))

(defn dom-id [id] (str "row-" (str/replace (str id) #"[^A-Za-z0-9_-]+" "-")))

(defn id-part
  "A part of a row id that comes from data (a composition's identifier, a
  variable's name), spelled so that different values never share a DOM id:
  `dom-id` folds every other character to `-`, which would make `a.b`,
  `a/b` and `a-b` one element id. Letters, digits and `-` stay; anything
  else becomes `_` and its code in hex."
  [value]
  (str/replace (str value) #"[^A-Za-z0-9-]" #(str "_" (.toString (.charCodeAt % 0) 16))))

(defn- bar-over
  "The fixed or sticky ancestor of `el` (a top bar, a phone's tab bar), or
  `el` itself."
  [el]
  (or (loop [node el]
        (when (and node (not= node (.-body js/document)))
          (if (#{"fixed" "sticky"} (.-position (js/getComputedStyle node))) node (recur (.-parentElement node)))))
      el))

(defn- uncover!
  "Scrolling a row into view puts it at the window's edge, where the shell
  keeps a bar. Whatever lies over the row's head is measured, not assumed:
  the page scrolls by as much as that bar covers."
  [row]
  (let [head (or (.querySelector row ".row__head") row)
        box (.getBoundingClientRect head)
        window-height (.-innerHeight js/window)
        x (+ (.-left box) (/ (.-width box) 2))
        ;; Just inside each edge: `row` may be a tall detail pane, whose
        ;; middle says nothing about its top.
        inset (min (/ (.-height box) 2) (/ window-height 50))
        cover (fn [y]
                (when-let [over (.elementFromPoint js/document x y)]
                  (when-not (.contains row over) (.getBoundingClientRect (bar-over over)))))
        above (cover (+ (.-top box) inset))
        ;; Only a head short enough to be wholly in view can be asked to
        ;; clear a bar at the bottom.
        below (when (< (.-height box) (/ window-height 2)) (cover (- (.-bottom box) inset)))]
    ;; A bar in the window's upper half hangs from its top; the head goes
    ;; under it. One in the lower half (a phone's tab bar) stands on the
    ;; bottom; the head goes above it.
    (cond (and above (< (.-top above) (/ window-height 2))) (.scrollBy js/window 0 (- (.-top box) (.-bottom above)))
          (and below (>= (.-top below) (/ window-height 2))) (.scrollBy js/window 0 (- (.-bottom box) (.-top below))))))

(defn reveal!
  "Bring row `id` into view after the next render, clear of the shell's
  bars, and, when focus is not already inside it, focus what `focus`
  selects there (the row's head without one). For a row that something
  just opened from elsewhere: its editor may have appeared below the fold,
  and the button that asked for it may be gone, which leaves focus on the
  page."
  [id focus]
  (r/after-render
    (fn []
      (when-let [el (.getElementById js/document (dom-id id))]
        (.scrollIntoView el #js {:block "nearest"})
        (uncover! el)
        (when-not (.contains el (.-activeElement js/document))
          (some-> (or (when focus (.querySelector el focus)) (.querySelector el ".row__head"))
                  (.focus #js {:preventScroll true})))))))

(rf/reg-fx :row/reveal (fn [[id focus]] (reveal! id focus)))

(defn reveal-detail!
  "For the detail of selecting rows (`:on-select`): the element with DOM id
  `detail`, which shows what the chosen row of the list `master` holds.
  Beside its list nothing moves. Below it (a narrow window), the detail
  comes into view under the shell's bars, since choosing a row there would
  otherwise change something off screen. A list that scrolls by itself
  there brings its current row into its own box first, for a choice made
  elsewhere (Edit definition on a cue). Nothing happens while the view is
  not showing. Focus stays where it is."
  [detail master]
  (r/after-render
    (fn []
      (let [el (.getElementById js/document detail) list (.getElementById js/document master)]
        ;; A view that is not in front has no boxes; measuring them would
        ;; scroll the view that is.
        (when (and el list (some? (.-offsetParent el)) (some? (.-offsetParent list)))
          (when-let [current (when (> (.-scrollHeight list) (.-clientHeight list)) (.querySelector list ".row[data-current]"))]
            (let [row (.getBoundingClientRect current) box (.getBoundingClientRect list)]
              (when (or (< (.-top row) (.-top box)) (> (.-bottom row) (.-bottom box)))
                (set! (.-scrollTop list) (+ (.-scrollTop list) (- (.-top row) (.-top box)))))))
          (when (>= (.-top (.getBoundingClientRect el)) (.-bottom (.getBoundingClientRect list)))
            (.scrollIntoView el #js {:block "start"})
            (uncover! el)))))))

(rf/reg-fx :row/reveal-detail (fn [[detail master]] (reveal-detail! detail master)))

(defn peek-up?
  "Whether a row of a list that ends at the page's end opens its peek
  upward (`:peek-up?`): one of the last rows, where a peek below would
  hang off the window, with enough rows above it to open over. `before`
  and `after` count the list's rows on each side."
  [before after]
  (let [rows 7] ; a peek of facts is about seven rows tall
    (and (>= before rows) (< after rows))))

(defn hold
  "Renders nothing. Each time `held?` turns true it pins row `id` open and
  reveals it (`reveal!` with `focus`). For a row that holds a shared editor
  only some of the time: the editor can arrive because of this session
  (Edit, a first save) or another (a chain saved elsewhere), and it must
  never arrive in a closed row. The operator can still close the row."
  [_ _ _]
  (let [open! (fn [id focus] (rf/dispatch [:row/pin id true]) (reveal! id focus))]
    (r/create-class
      {:display-name "row-hold"
       :component-did-mount (fn [this] (let [[_ id held? focus] (r/argv this)] (when held? (open! id focus))))
       :component-did-update (fn [this [_ _ was?]]
                               (let [[_ id held? focus] (r/argv this)]
                                 (when (and held? (not was?)) (open! id focus))))
       :reagent-render (fn [_ _ _] nil)})))

(defn agent-note
  "What an agent-configured row means for the operator (#901, #1517)."
  [agent]
  (str "Set up by " agent ". What it launches can't raise your lighting limits."))

(defn row
  "One row. `opts`:
    :id       stable id, unique in Studio (\"connections/midi\"); names the
              pinned state and, with / as -, the DOM id
    :title    the row's name
    :status   one of `statuses`, drawn as a filled square
    :swatch   a CSS colour: the item's own colour, drawn hollow
    :values   [[label value] ...], see `values`; a value may be a component
    :control  hiccup for the one inline control (a toggle, a fader)
    :agent?   true when the agent owns this row's settings (blue tag)
    :agent    the label of the agent session that set this row up, e.g.
              agent s-12: the tag names it and the body says what it means
    :body-class  extra class on the body, for a feature's form styles
    :open?    pinned open until the operator says otherwise
    :on-peek  called when the pointer enters the row, for a body that reads
              something only while it is looked at
    :lazy?    mount the body only while the row is pinned or the pointer is
              on it, for a body that is costly to keep rendered. The view
              filter then matches such a row by its line alone
    :on-select  makes this a row that selects: one item of a list whose
              detail shows elsewhere (a definition and its editor). A click
              or tap calls it instead of pinning; the body is a peek only
    :current? this selecting row is the one whose detail is showing
    :peek-up? the peek opens above the row, for the last rows of a list
              that ends at the page's end, where a peek below would hang
              off the window
    :keywords words the view filter reads beside the row's text: what a
              lazy body would have said (a definition's tags and kind)
  `body` is what the peek and the pinned row show. A row without a body has
  no chevron and nothing to pin."
  [_ & _]
  ;; Form-2: `peeked` is this row's own, and only a lazy row reads it.
  (let [peeked (r/atom false)]
    (fn [{:keys [id title status swatch control agent? agent open? body-class on-peek lazy? on-select current?
                 peek-up? keywords]
          :as opts} & body]
      (let [body? (boolean (some some? body))
            open (and body? (not on-select)
                      (open-state @(rf/subscribe [:row/session id]) @(rf/subscribe [:row/stored]) id open?))
            pin! (when-not on-select #(when-not open (rf/dispatch [:row/pin id true])))
            element (dom-id id)
            body-id (str element "-body")]
        [:div.row {:id element :data-row id :data-open (when open "") :data-current (when current? "")
                   :data-row-keywords (not-empty keywords)
                   :class [(when body? "row--has-body") (when on-select "row--selects") (when peek-up? "row--peek-up")]
                   :on-mouse-enter (when (or on-peek lazy?)
                                     (fn [_] (when lazy? (reset! peeked true)) (when on-peek (on-peek))))
                   ;; Closing a row under the pointer must not peek it straight
                   ;; back: it stays shut until the pointer has left.
                   :on-mouse-leave (fn [e]
                                     (when lazy? (reset! peeked false))
                                     (.removeAttribute (.-currentTarget e) "data-shut"))}
         [:div.row__line
          [:button.row__head {:type "button" :aria-expanded (when (and body? (not on-select)) open)
                              :aria-controls (when (and body? (not on-select)) body-id)
                              :aria-current (when current? "true")
                              :disabled (not (or body? on-select))
                              :on-click (fn [e]
                                          (when (or open on-select)
                                            ;; Closing ends a lazy body too, though the pointer is still
                                            ;; here; so does selecting, whose detail shows elsewhere.
                                            (reset! peeked false)
                                            ;; Held shut only under a pointer: a row chosen from the
                                            ;; keyboard has no pointer to leave it, and would not peek
                                            ;; at the next hover.
                                            (when-let [row (.closest (.-currentTarget e) ".row")]
                                              (when (.matches row ":hover") (.setAttribute row "data-shut" ""))))
                                          (if on-select (on-select) (rf/dispatch [:row/pin id (not open)])))}
           [:span.row__square {:class (when status (str "row__square--" (name status)))
                               :style (when swatch {"--row-swatch" swatch}) :aria-hidden true}]
           [:span.row__title title]
           ;; A phone row keeps its values; the session name drops to the
           ;; title and the body's note there (#1517).
           (cond agent (let [[kind who] (str/split agent #" " 2)]
                         [:span.row__agent {:title (agent-note agent)} kind
                          (when who [:span.row__agent-who " " who])])
                 agent? [:span.row__agent {:title "The agent sets this"} "agent"])
           [values (:values opts)]]
          (when control [:div.row__control control])]
         (when body?
           ;; Working inside a peek pins it, so a select's popup or a focused
           ;; field doesn't vanish when the pointer leaves the row.
           (into [:div.row__body {:id body-id :class body-class :role "region" :aria-label title
                                  :on-focus pin! :on-pointer-down pin!}
                                (when agent [:p.row__agent-note (agent-note agent)])]
                 (when (or (not lazy?) open @peeked) body)))]))))

(defn columns
  "Row groups in explicit columns: each argument is one column's groups. The
  columns sit side by side where they fit and stack where they don't."
  [& cols]
  (into [:div.row-columns] (map-indexed (fn [i groups] ^{:key i} (into [:div.row-column] groups))) cols))

(defn group
  "A titled run of rows. `meta` is a short line beside the title; `action`
  is hiccup for the one thing the group can add (\"Add truss\"), at the
  end of its heading."
  [{:keys [id title meta action]} & rows]
  (into [:section.row-group {:data-row-group id :aria-label title}
         [:header.row-group__head [:h2.row-group__title title] (when meta [:span.row-group__meta meta])
          (when action [:span.row-group__action action])]]
        rows))

;; ---------------------------------------------------------------------------
;; Filter

(defn matches?
  "True when every word of `query` occurs in `text`, any case. A blank query
  matches everything."
  [query text]
  (let [text (str/lower-case (str text))]
    (every? #(str/includes? text %) (remove str/blank? (str/split (str/lower-case (str query)) #"\s+")))))

(defn row-text
  "What the filter reads of a row: its text, without the choices of its
  pickers that are not chosen. A picker lists every cue or every device;
  a row should match by what it is set to, not by what it could be."
  [row]
  (let [skipped (.querySelectorAll row "option:not(:checked)")
        text (if (zero? (.-length skipped))
               (.-textContent row)
               (let [walker (.createTreeWalker js/document row 4)] ; NodeFilter.SHOW_TEXT
                 (loop [out (array)]
                   (if-let [node (.nextNode walker)]
                     (let [parent (.-parentElement node)]
                       (when-not (and (= "OPTION" (.-tagName parent)) (not (.-selected parent)))
                         (.push out (.-data node)))
                       (recur out))
                     (.join out "")))))]
    ;; A row's own keywords (:keywords), for what its lazy body would say.
    (str text " " (.getAttribute row "data-row-keywords"))))

(defn- root-of
  "The view a filter box sits in; other views stay mounted beside it."
  [node]
  (or (.closest node ".view, main") js/document.body))

(defn apply-filter!
  "Hide rows under `root` whose text doesn't match `query`, and groups with
  no row left. Returns [shown total]."
  [root query]
  (let [blank? (str/blank? query)
        rows (array-seq (.querySelectorAll root ".row"))
        shown (volatile! 0)]
    (doseq [row rows]
      (let [hit? (or blank? (matches? query (row-text row)))]
        (when hit? (vswap! shown inc))
        (if hit? (.removeAttribute row "data-filtered") (.setAttribute row "data-filtered" ""))))
    (doseq [g (array-seq (.querySelectorAll root ".row-group"))]
      (if (or blank? (.querySelector g ".row:not([data-filtered])"))
        (.removeAttribute g "data-filtered")
        (.setAttribute g "data-filtered" "")))
    (if blank? (.removeAttribute root "data-filtering") (.setAttribute root "data-filtering" ""))
    [@shown (count rows)]))

;; `/` is the :studio/filter action (actions.cljc): it focuses the filter of
;; the view in front. A view without one ignores it.
(rf/reg-fx :row/focus-filter
  (fn [_]
    (when-let [el (some #(when (some? (.-offsetParent %)) %)
                        (array-seq (.querySelectorAll js/document ".view-filter__input")))]
      (.focus el)
      (.select el))))

(rf/reg-event-fx :row/focus-filter (fn [_ _] {:row/focus-filter nil}))

(defn view-filter
  "The filter box for the view it sits in. `/` focuses it (:studio/filter),
  Escape clears it. Rows that render later (a row's data arriving, a panel
  mounting) are filtered too while a query is set."
  [_opts]
  (let [query (r/atom "") counts (r/atom nil) input (atom nil) observer (atom nil)
        run! (fn [] (when-let [el @input]
                      (let [result (apply-filter! (root-of el) @query)]
                        (when (not= result @counts) (reset! counts result)))))
        watch! (fn []
                 (when-let [o @observer] (.disconnect o) (reset! observer nil))
                 (when (and @input (not (str/blank? @query)))
                   (let [pending (atom false)
                         o (js/MutationObserver.
                             (fn [_]
                               (when-not @pending
                                 (reset! pending true)
                                 (js/requestAnimationFrame #(do (reset! pending false) (run!))))))]
                     ;; Rows and bodies coming and going only. Not text: readings
                     ;; change every frame. Not attributes: the filter's own
                     ;; writes would wake it.
                     (.observe o (root-of @input) #js {:childList true :subtree true})
                     (reset! observer o))))
        set-query! (fn [text] (reset! query text) (run!) (watch!))]
    (r/create-class
      {:display-name "view-filter"
       :component-will-unmount (fn [_]
                                 (when-let [o @observer] (.disconnect o))
                                 (when-let [el @input] (apply-filter! (root-of el) "")))
       :reagent-render
       (fn [{:keys [placeholder]}]
         (let [[shown total] @counts]
           [:div.view-filter {:role "search"}
            [:label.view-filter__box {:data-icon "search"}
             [:input.view-filter__input {:ref #(reset! input %) :type "search" :value @query
                                         :aria-label "Filter this view" :placeholder (or placeholder "Filter")
                                         :on-change #(set-query! (.. % -target -value))
                                         :on-key-down (fn [e] (when (= "Escape" (.-key e))
                                                                (set-query! "") (.blur (.-target e))))}]
             [:kbd.view-filter__key {:aria-hidden true} "/"]]
            (when (and total (not (str/blank? @query)))
              [:span.view-filter__count {:role "status"} (str shown " of " total " rows")])]))})))

(ns tolglow.studio.variable-blocks
  "Compose and inspect global show-variable bindings."
  (:require [cljs.tools.reader.edn :as edn]
            [cljs.tools.reader.reader-types :as readers]
            [clojure.string :as str]
            [re-frame.core :as rf]
            [tolglow.studio.block-builder :as builder]
            [tolglow.studio.block-inspector :as inspector]
            [tolglow.studio.block-trace :as trace]
            [tolglow.studio.ui.row :as row]
            [tolglow.studio.visibility :refer [watch-visibility]]))

(defn- view [db] (get-in db [:server-projection :view]))

(defn- owner [db] (select-keys (view db) [:runtime-id :show-id :epoch]))

(defn- settings [db] (get-in (view db) [:settings :variable-blocks]))

(defn- form [db]
  (let [ui (::ui db) identity (owner db)]
    (if (= identity (:owner ui)) ui {:owner identity})))

(defn- update-form [db f & args] (assoc db ::ui (apply f (form db) args)))

(defn- text-of [e] (.. e -target -value))

(defn- label [path] (trace/path-label (rest path)))

(defn parse-path [s]
  (let [parts (str/split (str/trim s) #"\s+")
        ids (mapv #(str/replace % #"^:" "") parts)]
    (when (and (seq ids) (every? #(re-matches #"[^\s:\[\]{},/]+(?:/[^\s:\[\]{},/]+)?" %) ids))
      (into [:variables] (map keyword) ids))))

(rf/reg-sub ::ui (fn [db _] (form db)))
(rf/reg-sub ::settings (fn [db _] (settings db)))
(rf/reg-sub ::online (fn [db _] (get-in db [:connection :connected?])))
(rf/reg-sub ::revision (fn [db _] (:revision (view db))))

(rf/reg-event-db ::edit
  (fn [db [_ k v]] (update-form db #(-> % (assoc k v) (dissoc :error :notice)))))

(rf/reg-event-db ::edit-stages
  ;; The stage editor sends a function of the current stages; see block-builder/stage-list.
  (fn [db [_ f]] (update-form db #(-> % (update :stages (comp f vec)) (dissoc :error :notice)))))

(defn row-id
  "The Compose row of the chain bound to `path` (ui/row id)."
  [path]
  ;; Each part spelled apart, so `a b / c` and `a / b c` are two rows.
  (str "compose/variable/"
       (str/join "__" (map #(row/id-part (if (keyword? %) (subs (str %) 1) (str %))) (rest path)))))

(def new-row
  "The Compose row that finds a variable for a new chain."
  "compose/variable-new")

;; Opens or closes the row that finds a variable for a new chain.
(rf/reg-event-fx ::toggle
  (fn [{:keys [db]} _]
    (let [open? (not (:open? (form db)))]
      (cond-> {:db (update-form db assoc :open? open?)}
        open? (assoc :fx [[:dispatch [::search]] [:dispatch [:row/pin new-row true]]
                          [:row/reveal [new-row "input[type=search], input"]]])))))

(rf/reg-event-fx ::search
  (fn [{:keys [db]} _]
    (let [query (:search (form db) "") token (random-uuid)]
      {:db (update-form db assoc :search-token token)
       :studio/http {:path "/api/variable-block/sources" :body {:query query} :typed? true :raw-response? true
                     :on-success [::sources (owner db) token]
                     :on-failure [::failed-search (owner db) token]}})))

(defn- matches? [db identity token token-key]
  (and (= identity (owner db)) (= token (get (form db) token-key))))
(rf/reg-event-db ::sources
  (fn [db [_ identity token {:keys [sources]}]]
    (if (matches? db identity token :search-token) (update-form db assoc :sources sources :search-error nil) db)))
(rf/reg-event-db ::failed-search
  (fn [db [_ identity token message]]
    (if (matches? db identity token :search-token) (update-form db assoc :search-error message) db)))

(defn- choose [db path type]
  (let [saved (get-in (settings db) [:bindings path])
        spec (or saved {:stages []})
        base (:base spec)]
    (update-form db #(-> % (dissoc :error :notice :confirmed :pending)
                         (assoc :path path :expected saved :stages (:stages spec) :type (or (:type spec) type :number)
                                :fixed? (contains? spec :base) :base-str (if (some? base) (pr-str base) "0.0"))))))

;; Loads the chain of `path` into the editor. A saved chain's editor sits
;; in its row, which opens for it (the row's row/hold); a new one stays in
;; the finder's row.
(rf/reg-event-fx ::choose
  (fn [{:keys [db]} [_ path type]]
    (when (and path (nil? (:pending (form db))))
      {:db (choose db path type)})))

(defn- read-base [source]
  (let [input (readers/string-push-back-reader source)
        eof (gensym "end")
        read! #(edn/read {:eof eof} input)
        value (read!)]
    (when (or (identical? eof value) (not (identical? eof (read!))))
      (throw (ex-info "Enter one dry value or expression." {})))
    value))

(defn- desired [{:keys [fixed? base-str expected stages type]}]
  (cond-> (assoc (or expected {}) :stages (vec stages))
    (or (not= type :number) (contains? expected :type)) (assoc :type type)
    fixed? (assoc :base (read-base base-str))
    (not fixed?) (dissoc :base)))

(rf/reg-event-fx ::submit
  (fn [{:keys [db]} [_ operation]]
    (let [{:keys [owner path expected pending] :as ui} (form db)
          token (random-uuid)]
      (when (and path (:runtime-id owner) (get-in db [:connection :connected?]) (not pending))
        (try
          (let [value (when (= :put operation) (desired ui))]
            {:db (update-form db #(-> % (assoc :pending token) (dissoc :error :notice)))
             :studio/http {:path "/api/variable-block" :typed? true :raw-response? true
                           :body (cond-> {:op operation :path path :expected expected :runtime-id (:runtime-id owner)
                                          :expected-epoch (:epoch owner)}
                                   (= :put operation) (assoc :binding value))
                           :on-success [::submitted owner token value]
                           :on-failure [::failed owner token]}})
          (catch js/Error e {:db (update-form db assoc :error (.-message e))}))))))

(rf/reg-event-fx ::submitted
  (fn [{:keys [db]} [_ identity token value receipt]]
    (when (matches? db identity token :pending)
      (if (= :accepted (:status receipt))
        ;; A first save ends the search for a variable and gives the chain a
        ;; row of its own; the editor moves there once the show holds it.
        {:db (update-form db #(cond-> (assoc % :pending nil :expected value :confirmed (:revision receipt)
                                              :notice (if value "Variable chain saved." "Variable chain removed."))
                                (nil? value) (assoc :path nil :stages [])
                                (and value (nil? (:expected %))) (assoc :open? false)))}
        {:db (update-form db assoc :pending nil :error (or (:message receipt) "The change has not been confirmed."))}))))

(rf/reg-event-db ::failed
  (fn [db [_ identity token message]]
    (if (matches? db identity token :pending) (update-form db assoc :pending nil :error message) db)))

(defn- picker [title choices on-select]
  [:label title
   [:select {:value "" :on-change #(when-some [i (parse-long (text-of %))]
                                     (let [{:keys [path type]} (get choices i)] (on-select path type)))}
    [:option {:value ""} "Choose a variable…"]
    (for [[i {:keys [path]}] (map-indexed vector choices)]
      ^{:key (pr-str path)} [:option {:value i} (label path)])]])

(defn- find-variable [ui]
  (let [choose! #(rf/dispatch-sync [::choose %1 %2])]
    [:div.form-body
     [:form.form-row {:on-submit (fn [e] (.preventDefault e) (rf/dispatch [::search]))}
      [:label "Find live variables" [:input {:type "search" :max-length 256 :value (:search ui "")
                                             :on-change #(rf/dispatch-sync [::edit :search (text-of %)])}]]
      [:button.button {:data-icon "search" :type "submit"} "Search sources"]]
     (when-let [error (:search-error ui)] [:p {:role "alert"} error])
     (when (contains? ui :sources)
       (if (seq (:sources ui))
         [picker "Live sources" (:sources ui) choose!]
         [:p.muted {:role "status"} "No matching numeric sources. You can still enter a path."]))
     [:details [:summary "Enter a variable path"]
      [:form.form-row {:on-submit (fn [e] (.preventDefault e)
                                    (when-let [p (parse-path (:manual ui ""))] (choose! p nil)))}
       [:label "Nested keys, separated by spaces" [:input {:value (:manual ui "") :placeholder "weather density"
                                                          :on-change #(rf/dispatch-sync [::edit :manual (text-of %)])}]]
       [:button.button {:data-icon "check" :type "submit" :disabled (nil? (parse-path (:manual ui "")))} "Use path"]]]]))

(defn- live-trace [path]
  (let [query [:runtime/block-trace nil path]
        value @(rf/subscribe [:studio/remote query])]
    (if-let [issue (:error value)]
      [:p {:role "status"} issue]
      [inspector/history-plot query])))

(defn- chain-editor [ui settings visible?]
  (let [library (when visible? @(rf/subscribe [:studio/remote [:runtime/block-library]]))
        revision @(rf/subscribe [::revision])
        online? @(rf/subscribe [::online])
        {:keys [path expected confirmed]} ui
        current (get-in settings [:bindings path])
        changed? (and (or (nil? confirmed) (>= revision confirmed)) (not= expected current))
        edit! #(rf/dispatch-sync [::edit %1 %2])]
    [:div.form-body.variable-block-editor
     (when changed? [:div {:role "alert"} "Another session changed this binding. "
                     [:button.button {:data-icon "refresh-cw" :type "button" :on-click #(rf/dispatch [::choose path (:type ui)])} "Reload binding"]])
     [:div.form-row
      [:label "Dry input"
       [:select {:value (if (:fixed? ui) "fixed" "live") :on-change #(edit! :fixed? (= "fixed" (text-of %)))}
        [:option {:value "live"} "Live source"] [:option {:value "fixed"} "Fixed value"]]]
      [:label "Signal type"
       [:select {:value (name (:type ui)) :on-change #(edit! :type (keyword (text-of %)))}
        (for [[type title] [[:number "Number"] [:vec2 "2 components"] [:vec3 "3 components"] [:vec4 "4 components"]]]
          ^{:key type} [:option {:value (name type)} title])]]]
     (when (:fixed? ui)
       [:label "Dry value or expression" [:input {:value (:base-str ui) :on-change #(edit! :base-str (text-of %))}]])
     [builder/stage-editor {:stages (:stages ui) :library (merge library (:prefabs settings))
                            :parameters {} :transport-only? true :on-change #(rf/dispatch-sync [::edit-stages %])}]
     [:div.button-row
      [:button.button.primary {:data-icon "save" :type "button" :disabled (or (not online?) changed? (:pending ui))
                               :on-click #(rf/dispatch [::submit :put])} "Save variable chain"]
      (when expected [:button.button {:data-icon "trash-2" :type "button" :disabled (or (not online?) changed? (:pending ui))
                                      :on-click #(rf/dispatch [::submit :remove])} "Remove chain"])]
     (when expected
       [:div.block-trace-viewport [watch-visibility
                                   (fn [visible?] (when visible? [live-trace path]))]])]))

(defn stage-names
  "The stages of a saved chain in order, by the name the block library
  gives each block; the block's own id until the library has arrived."
  [library stages]
  (mapv (fn [{:keys [block]}] (or (get-in library [block :name]) (some-> block name) "stage")) stages))

(defn- chain-summary
  "What a saved chain does, read only: the peek of its row."
  [path spec visible?]
  (let [library (when visible? @(rf/subscribe [:studio/remote [:runtime/block-library]]))
        names (stage-names library (:stages spec))]
    [:div.variable-chain-summary
     [:p.variable-chain-stages
      (if (contains? spec :base) "A fixed value" "The live value")
      (if (seq names) (str " through " (str/join ", then " names) ".") " with no stages.")]
     [:div.block-trace-viewport (when visible? [live-trace path])]
     [:div.button-row
      [:button.button {:data-icon "pencil" :type "button" :on-click #(rf/dispatch [::choose path (:type spec)])} "Edit"]]]))

(defn- chain-row [path spec ui saved]
  (let [editing? (= path (:path ui)) n (count (:stages spec))]
    [row/row {:id (row-id path) :title (label path) :status :active :body-class "variable-chain"
              :values [["" (str n " stage" (when (not= 1 n) "s"))]
                       ["" (when (contains? spec :base) "fixed input")]
                       ["" (when (and (:type spec) (not= :number (:type spec))) (name (:type spec)))]
                       ["" (when editing? "editing")]]}
     ;; The editor can arrive from Edit, a first save or another session's
     ;; save; never in a closed row.
     [row/hold (row-id path) editing?]
     [watch-visibility
      (fn [visible?]
        (if editing?
          [:fieldset {:disabled (boolean (:pending ui))} [chain-editor ui saved visible?]]
          [chain-summary path spec visible?]))]]))

(defn panel
  "Show variable chains as a group of rows: one per saved chain, and one
  that finds a variable for a new chain while that is asked for."
  []
  (let [ui @(rf/subscribe [::ui]) saved @(rf/subscribe [::settings])
        bindings (:bindings saved)
        new? (and (:path ui) (not (contains? bindings (:path ui))))
        ;; The editor of a chain the show does not hold has no row of its
        ;; own: a new chain's, or one another session removed meanwhile.
        finder? (or (:open? ui) new?)]
    (into [row/group {:id "compose/variables" :title "Variable chains"
                      :meta "stages a show variable passes through"
                      :action [:button.text-button {:data-icon (if (:open? ui) "x" "plus") :type "button"
                                                    :aria-expanded (boolean (:open? ui))
                                                    :on-click #(rf/dispatch [::toggle])}
                               (if (:open? ui) "Close finder" "Add chain")]}]
          (concat
            (for [path (sort-by pr-str (keys bindings))]
              ^{:key (pr-str path)} [chain-row path (get bindings path) ui saved])
            [(when finder?
               ^{:key "new"}
               [row/row {:id new-row :title "New chain" :status :info :open? true :body-class "variable-chain"
                         :values [["" (if new? (label (:path ui)) "choose a variable")]]}
                [:div.variable-block-workspace
                 (when (:open? ui) [:fieldset {:disabled (boolean (:pending ui))} [find-variable ui]])
                 (when new?
                   [watch-visibility (fn [visible?] [chain-editor ui saved visible?])])]])
             (when (and (empty? bindings) (not finder?))
               ^{:key "empty"}
               [:p.row-group__empty "No chains yet. Add chain binds a show variable to stages such as smoothing or delay."])
             (when-let [error (:error ui)] ^{:key "error"} [:p.row-group__note {:role "alert"} error])
             (when-let [message (:notice ui)] ^{:key "notice"} [:p.row-group__note {:role "status"} message])]))))

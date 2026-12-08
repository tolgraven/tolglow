(ns tolglow.studio.material-designer
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.signal-picker :as signal]
            [tolglow.studio.ui.row :as row]))

(def ^:private path [:ui ::designer])

(def ^:private initial-preset :optics/through-water)

(def ^:private custom-material
  {:name "Travelling ripple" :mode :multiply :inputs {:depth 0.35 :phase {:op :bar}}
   :glsl "1.0 - depth * (0.5 + 0.5 * cos(6.2831853 * (position.x + position.y - phase)))"})

(defn material-id [s]
  (when (and (string? s) (<= (count s) 96)
             (re-matches #"[A-Za-z][A-Za-z0-9._-]*(/[A-Za-z][A-Za-z0-9._-]*)?" s))
    (keyword s)))

(defn- slug [id] (subs (str id) 1))

(defn- owner [db] (select-keys (:show db) [:runtime-id :show-id :epoch]))

(defn- current? [db token field]
  (let [form (get-in db path)]
    (and (= (:owner form) (owner db)) (= token (get form field)))))

(defn- editing [form id material]
  (assoc form :id (if id (slug id) "") :expected (when id material) :draft material :origin material :new? false
         :beat 0.0 :dry 1.0 :error nil :notice nil :confirm-delete? false :preview nil :sample-token nil :preview-note nil :preview-error nil))

(rf/reg-sub ::state (fn [db _] (get-in db path)))

(defn- unsaved?
  "True while the designer holds a material that differs from what it
  started as: the saved one, or the template of a new one."
  [{:keys [draft origin expected id]}]
  (boolean (and draft (or (not= draft origin) (and (nil? expected) (not= "" id))))))

(rf/reg-sub ::count (fn [db _] (count (get-in db (conj path :materials)))))

(rf/reg-sub ::designing?
  ;; The designer has something to show: a material, or a new one on its way.
  (fn [db _] (let [form (get-in db path)] (boolean (or (:draft form) (:new? form))))))

;; Read the library. The list of Definitions asks whenever it comes to the
;; front (`fresh?` false): what the designer holds stays as it is, edits
;; included, and only another show empties it. Reload library asks for the
;; show's copy (`fresh?` true): a saved material in the designer is read
;; again, which is the way out of a write another operator won.
(rf/reg-event-fx ::open
  (fn [{:keys [db]} [_ fresh?]]
    (let [token (random-uuid)
          form (get-in db path)
          ;; Another show's materials go; a New asked before the show had
          ;; arrived is still wanted.
          kept (if (= (:owner form) (owner db))
                 (cond-> (dissoc form :error) fresh? (dissoc :write-token))
                 (select-keys form [:new?]))]
      {:db (assoc-in db path (assoc kept :owner (owner db) :load-token token :fresh? (boolean fresh?)))
       :studio/http {:path "/api/materials" :typed? true :raw-response? true
                     :on-success [::loaded token] :on-failure [::failed token :load-token]}})))

(rf/reg-event-fx ::loaded
  (fn [{:keys [db]} [_ token {:keys [materials presets]}]]
    (when (current? db token :load-token)
      (let [form (assoc (get-in db path) :materials materials :presets (assoc presets :shader/custom custom-material)
                        :load-token nil :loaded? true :load-failed? false)
            id (some-> (:id form) material-id)
            expected (:expected form)
            saved (when expected (get materials id))]
        (cond
          ;; New was asked before the library had arrived.
          (:new? form) {:db (assoc-in db path (editing form nil (get presets initial-preset))) :dispatch [::schedule]}
          ;; The designer holds a saved material the show no longer has
          ;; (removed elsewhere): it is a new material again, so its row
          ;; and its ID are back and Save has nothing stale to be refused for.
          (and expected (nil? saved))
          {:db (assoc-in db path (assoc form :expected nil :origin nil
                                        :notice "This material was removed from the show. Save puts it back."))}
          ;; The show's copy when it is asked for (Reload library), or
          ;; when it changed and nothing was changed here.
          (and saved (not= saved (:draft form))
               (or (:fresh? form) (and (not= saved expected) (not (unsaved? form)))))
          {:db (assoc-in db path (editing form id saved)) :dispatch [::schedule]}
          ;; The show already has what the designer holds (a save whose
          ;; reply was lost): the next save builds on that.
          (and saved (not= saved expected) (= saved (:draft form)))
          {:db (assoc-in db path (assoc form :expected saved :origin saved))}
          :else {:db (assoc-in db path form)})))))

(rf/reg-event-fx ::choose
  (fn [{:keys [db]} [_ kind id]]
    (let [form (get-in db path)]
      {:db (assoc-in db path (editing form (when (= kind :materials) id) (get-in form [kind id])))
       :dispatch [::schedule]})))

(rf/reg-event-db ::duplicate
  (fn [db _]
    (update-in db path (fn [form]
                         (-> form
                             (assoc :id (str (:id form) "-copy") :expected nil :confirm-delete? false :notice nil :error nil)
                             (update-in [:draft :name] str " copy"))))))

(rf/reg-event-fx ::set
  (fn [{:keys [db]} [_ field value]]
    (let [edit-path (into path field)]
      (cond-> {:db (-> db (assoc-in edit-path value) (assoc-in (conj path :notice) nil))}
        (#{:draft :beat :dry} (first field)) (assoc :dispatch [::schedule])))))

(rf/reg-event-fx ::schedule
  (fn [{:keys [db]} _]
    (let [token (random-uuid)]
      {:db (update-in db path assoc :sample-token token :sampling? true)
       :dispatch-later [{:ms 220 :dispatch [::sample token]}]})))

(rf/reg-event-fx ::sample
  (fn [{:keys [db]} [_ token]]
    (when (current? db token :sample-token)
      (let [{:keys [draft beat dry]} (get-in db path)]
        {:studio/http {:path "/api/materials/preview" :typed? true :raw-response? true
                       :body {:beat beat :dry dry :material draft}
                       :on-success [::sampled token] :on-failure [::failed token :sample-token]}}))))

(defn rgba [pixels]
  (into [] (mapcat #(conj % 255)) pixels))

(defn- paint-plane! [canvas preview]
  (when (and canvas preview)
    (let [{:keys [columns rows rgb]} preview
          context (.getContext canvas "2d")
          pixels (.createImageData context columns rows)]
      (.set (.-data pixels) (to-array (rgba rgb)))
      (.putImageData context pixels 0 0))))

(defn- sample-plane [preview]
  [:canvas.material-field {:role "img" :width (:columns preview 40) :height (:rows preview 18)
                           :aria-label "Spatial sample of material output over a four by two metre plane"
                           :ref #(paint-plane! % preview)}])

(rf/reg-event-db ::sampled
  (fn [db [_ token result]]
    (if (current? db token :sample-token)
      (update-in db path #(cond-> (assoc % :sampling? false :preview-error nil :preview-note (:message result))
                            (not (:unavailable? result)) (assoc :preview result)))
      db)))

(rf/reg-event-db ::failed
  (fn [db [_ token field message]]
    (if (current? db token field)
      (update-in db path #(if (= field :sample-token)
                            (assoc % :sampling? false :preview-error message)
                            (cond-> (assoc % :error message field nil) (= field :load-token) (assoc :load-failed? true))))
      db)))

(rf/reg-event-fx ::write
  (fn [{:keys [db]} [_ delete?]]
    (let [{:keys [expected draft id write-token] :as form} (get-in db path)
          key (material-id id) replacement (when-not delete? draft) token (random-uuid)]
      (when (and (= (:owner form) (owner db)) key (nil? write-token))
        {:db (update-in db path assoc :write-token token :error nil)
         :studio/http {:path "/api/materials" :typed? true :raw-response? true
                       :body {:id key :expected expected :material replacement}
                       :on-success [::written token key replacement] :on-failure [::failed token :write-token]}}))))

(rf/reg-event-fx ::written
  (fn [{:keys [db]} [_ token id material receipt]]
    (when (current? db token :write-token)
      (let [form (get-in db path)
            entries (:materials form)
            updated (assoc form :write-token nil :materials (if material (assoc entries id material) (dissoc entries id)))]
        (cond
          (not= :accepted (:status receipt))
          {:db (update-in db path assoc :write-token nil :error "The show has not confirmed this change. Reload the library to check.")}
          ;; Another material was chosen while this one was on its way:
          ;; the list has the change, the designer stays where it is.
          (not= id (material-id (:id form))) {:db (assoc-in db path updated)}
          :else
          {:db (assoc-in db path (assoc (editing updated (when material id) (or material (get-in form [:presets initial-preset])))
                                        :notice (if material "Material saved." "Material removed.")))
           :dispatch [::schedule]})))))

(defn- field-value [event] (.. event -target -value))

(defn- set-field! [path v] (rf/dispatch-sync [::set path v]))

(defn- title [k] (str/capitalize (str/replace (name k) #"-" " ")))

(defn- number-field [label value change!]
  [:label label [:input {:type "number" :step "any" :default-value value :aria-label label
                         :on-blur #(let [n (parse-double (field-value %))]
                                     (when (and n (js/Number.isFinite n)) (change! n)))}]])

(defn- default-control [field label value]
  (cond
    (number? value) [number-field label value #(set-field! field %)]
    (and (vector? value) (every? number? value))
    [:fieldset.material-vector [:legend label]
     (for [[i v] (map-indexed vector value)]
       ^{:key i} [number-field (str label " " (inc i)) v #(set-field! (conj field i) %)])]
    (contains? #{:beat :bar :phrase} (:op value))
    [:label label [:select {:aria-label label :value (name (:op value))
                            :on-change #(set-field! field (assoc value :op (keyword (field-value %))))}
                   [:option {:value "beat"} "Beat"] [:option {:value "bar"} "Bar"]
                   [:option {:value "phrase"} "Phrase"]]]
    (= :variable (:op value))
    [:div.signal-fixed [:span label]
     [:button.text-button {:data-icon "check" :type "button" :on-click #(set-field! field (signal/fixed-value (:type value)))}
      "Use fixed value"]]
    :else [:div [:span label] [:code (pr-str value)]]))

(defn- input-controls [id value]
  (let [field [:draft :inputs id] label (title id)]
    [:div.material-input-source
     [default-control field label value]
     [signal/picker label value (signal/value-type value) #(set-field! field %)]]))

(defn- add-input [inputs]
  (r/with-let [id (r/atom "") kind (r/atom "number")]
    (let [valid? (and (re-matches #"[a-zA-Z][a-zA-Z0-9_]*" @id)
                      (not (contains? inputs (keyword @id))))
          initial {"number" 0.5 "rgb" [1.0 1.0 1.0] "beat" {:op :beat} "bar" {:op :bar}}]
      [:details.material-new-input
       [:summary "Add an input"]
       [:div.material-metadata
        [:label "Input name" [:input {:value @id :on-change #(reset! id (field-value %))}]]
        [:label "Input type" [:select {:value @kind :on-change #(reset! kind (field-value %))}
                              [:option {:value "number"} "Number"] [:option {:value "rgb"} "RGB"]
                              [:option {:value "beat"} "Beat"] [:option {:value "bar"} "Bar"]]]]
       [:button.button {:data-icon "plus" :disabled (not valid?)
                        :on-click #(do (set-field! [:draft :inputs (keyword @id)] (get initial @kind))
                                       (reset! id ""))}
        "Add input"]])))

(defn- start-from-template [{:keys [presets]}]
  [:div.material-library-select
   [:label "Start from a template"
    [:select {:aria-label "Start from a template" :value ""
              :on-change #(rf/dispatch-sync [::choose :presets (keyword (field-value %))])}
     [:option {:value ""} "Choose template…"]
     (for [[k m] (sort-by (comp :name val) presets)]
       ^{:key k} [:option {:value (slug k)} (:name m)])]]])

(defn- preview-card [{:keys [preview beat dry sampling? preview-error preview-note]}]
  [:section.material-preview {:aria-label "Material preview"}
   [sample-plane preview]
   [:div.material-preview-controls
    [:div.material-readout [:strong "XY plane"] [:span "4 × 2 m"]]
    [:label (str "Sample beat " (.toFixed beat 2))
     [:input {:type "range" :min 0 :max 4 :step 0.05 :value beat :aria-label "Sample beat"
              :on-change #(set-field! [:beat] (parse-double (field-value %)))}]]
    [:label (str "Dry level " (.toFixed dry 2))
     [:input {:type "range" :min 0 :max 1 :step 0.01 :value dry :aria-label "Dry level"
              :on-change #(set-field! [:dry] (parse-double (field-value %)))}]]
    [:output.material-readout {:aria-live "polite"}
     (cond preview-error [:span.danger preview-error]
           sampling? "Sampling…"
           preview-note preview-note
           preview (str "Output " (.toFixed (:min preview) 2) " – " (.toFixed (:max preview) 2)))]]])

(defn- editor [form]
  (let [{:keys [id draft expected write-token notice error confirm-delete? sampling? preview-error]} form]
    [:<>
     [:fieldset.material-edit {:disabled (some? write-token)}
     [:h2.definition-title (if expected (:name expected) "New material")
      [:small (if expected (str "Material · " id) "not saved")]]
     ;; A saved material is chosen from its row in the list.
     (when-not expected [start-from-template form])
     [:div.material-designer-grid
      [preview-card form]
      [:div.material-definition
       [:div.material-metadata
        [:label "Material name" [:input {:value (:name draft) :on-change #(set-field! [:draft :name] (field-value %))}]]
        [:label "Material ID" [:input {:value id :placeholder "venue/ripple" :disabled (some? expected)
                                      :on-change #(set-field! [:id] (field-value %))}]]
        [:label "Blend mode" [:select {:value (name (:mode draft)) :on-change #(set-field! [:draft :mode] (keyword (field-value %)))}
                              [:option {:value "multiply"} "Multiply"] [:option {:value "add"} "Add"]
                              [:option {:value "replace"} "Replace"]]]]
       [:div.material-defaults
        (for [[k v] (sort-by (comp str key) (:inputs draft))]
          ^{:key [k (pr-str v)]} [input-controls k v])]
       (when (:glsl draft) [add-input (:inputs draft)])
       (when (contains? draft :glsl)
         [:label "GLSL expression" [:textarea {:rows 2 :spell-check false :value (:glsl draft)
                                              :on-change #(set-field! [:draft :glsl] (field-value %))}]])]]]
     ;; Outside the fieldset a write disables: Reload library is the way
     ;; out of a write that never answers.
     (let [busy? (some? write-token)]
       [:footer.material-actions
        [:button.button.primary {:data-icon "save"
                                 :disabled (or busy? (nil? (material-id id)) (str/blank? (:name draft)) sampling? preview-error)
                                 :on-click #(rf/dispatch [::write false])} "Save material"]
        (when expected
          [:button.text-button {:data-icon "copy" :disabled busy? :on-click #(rf/dispatch [::duplicate])} "Duplicate material"])
        (when expected
          (if confirm-delete?
            [:<> [:button.button.danger {:data-icon "check" :disabled busy? :on-click #(rf/dispatch [::write true])} "Confirm removal"]
             [:button.text-button {:data-icon "check" :disabled busy? :on-click #(set-field! [:confirm-delete?] false)} "Keep material"]]
            [:button.text-button {:data-icon "trash-2" :disabled busy? :on-click #(set-field! [:confirm-delete?] true)} "Remove material"]))
        [:button.text-button {:data-icon "refresh-cw" :on-click #(rf/dispatch [::open true])} "Reload library"]
        (when (or error notice) [:output {:role "status" :class (when error "danger")} (or error notice)])])]))

(defn library
  "Reads the material library each time it mounts (Definitions coming to
  the front, another show): the list needs the saved materials. What the
  designer holds outlives it. Renders nothing."
  []
  (r/create-class
    {:display-name "material-library"
     :component-did-mount (fn [_] (rf/dispatch [::open false]))
     :reagent-render (fn [] nil)}))

(defn row-id
  "The Definitions row of the saved material `id` (ui/row id)."
  [id]
  (str "library/material/" (row/id-part (slug id))))

(defn- input-summary [value]
  (cond (number? value) (str value)
        (vector? value) (str/join " " value)
        (:op value) (name (:op value))
        :else (pr-str value)))

(defn- material-summary
  "What a saved material holds, read only: the peek of its row."
  [id material]
  [:dl.definition-facts
   [:dt "Identifier"] [:dd [:code (slug id)]]
   [:dt "Blend"] [:dd (name (:mode material :multiply))]
   (when (seq (:inputs material))
     [:<> [:dt "Inputs"]
      [:dd (str/join ", " (for [[k v] (sort-by (comp str key) (:inputs material))] (str (name k) " " (input-summary v))))]])
   (when (:glsl material) [:<> [:dt "GLSL"] [:dd [:code (:glsl material)]]])])

(defn rows
  "One selecting row per saved material, under one for a new material that
  is not saved yet. `showing?` says the designer is the pane in view, so
  the material in it is the current row; `on-select` shows the designer.
  The row of the material already in the designer only shows it: what was
  changed there stays. `before` is how many rows the list has above these
  (ui/row `peek-up?`)."
  [showing? on-select before]
  (let [{:keys [materials id expected draft error loaded? load-failed?] :as form} @(rf/subscribe [::state])
        held? (fn [k] (boolean (and expected (= (slug k) id))))
        sorted (sort-by (comp str/lower-case str :name val) materials)
        total (count sorted)]
    (into [:<>
           ;; In the list while it shows or holds changes, so there is a way
           ;; back to it from a definition.
           (when (and draft (nil? expected) (or showing? (unsaved? form)))
             ^{:key "new"}
             [row/row {:id "library/material-new" :title "New material" :status :faint
                       :values [["" "not saved"]] :current? showing? :keywords "material new" :on-select on-select}])]
          (cond
            (seq sorted)
            (for [[index [k material]] (map-indexed vector sorted)]
              (let [n (count (:inputs material))]
                ^{:key (str k)}
                [row/row {:id (row-id k) :title (:name material) :status :faint :lazy? true
                          :keywords (str "material " (slug k) " " (name (:mode material :multiply)))
                          :values [["" (name (:mode material :multiply))]
                                   ["" (str n " input" (when (not= 1 n) "s"))]]
                          :current? (and showing? (held? k))
                          :peek-up? (row/peek-up? (+ before index) (- total index 1))
                          :on-select #(do (when-not (held? k) (rf/dispatch-sync [::choose :materials k])) (on-select))}
                 [material-summary k material]]))
            (and error load-failed?) [[:p.row-group__note {:role "alert"} error]]
            (not loaded?) [[:p.row-group__empty "Reading the material library…"]]
            draft nil
            :else [[:p.row-group__empty "No materials yet. New starts one from a template."]]))))

;; A new material, from the starting template, in the designer. Asked
;; before the library has arrived, it is made when it does.
(rf/reg-event-fx ::new
  (fn [{:keys [db]} _]
    (let [form (get-in db path)
          template (get-in form [:presets initial-preset])]
      (cond
        ;; The designer already holds a new material with changes: New
        ;; shows that one. A template starts it over.
        (and (:draft form) (nil? (:expected form)) (unsaved? form)) nil
        template {:db (update-in db path editing nil template) :dispatch [::schedule]}
        :else {:db (assoc-in db (conj path :new?) true)}))))

(defn designer
  "The designer of the material chosen from the list, or of a new one."
  []
  (let [form @(rf/subscribe [::state])]
    [:section.material-designer {:aria-label "Material designer"}
     (cond (:draft form) [editor form]
           (:error form) [:div.material-actions [:output.danger (:error form)]
                          [:button.text-button {:data-icon "refresh-cw" :on-click #(rf/dispatch [::open true])} "Retry"]]
           :else [:p.muted "Opening material library…"])]))

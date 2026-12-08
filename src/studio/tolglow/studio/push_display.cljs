(ns tolglow.studio.push-display
  "Passive device display: the transport supplies snapshots; this route performs
  no show requests or device acquisition. The selected scene renders capture frames."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.block-trace :as trace]
            [tolglow.studio.push-scene :as scene]
            [tolglow.studio.page-overview :as pages]
            [tolglow.studio.parameter-widgets :as widgets]
            [tolglow.studio.param-visualization :as visualization]
            [tolglow.surface.waveform-picker-display :as waveform-picker]
            [tolglow.visualization.parameter-views :as views]))

(defn- saved-show-catalog [catalog]
  (when (map? catalog)
    (cond-> (assoc (select-keys catalog [:kind :page :page-count :total :next-kind?])
                   :rows (mapv #(select-keys % [:name :selected? :sources :version]) (take 8 (:rows catalog))))
      (map? (:checkpoint catalog))
      (assoc :checkpoint (select-keys (:checkpoint catalog) [:name :label :modified-at-ms :status]))
      (map? (:preview catalog))
      (assoc :preview (let [preview (:preview catalog)]
                        (cond-> (assoc (select-keys preview [:name :unavailable? :version :effect-version])
                                       :sources (mapv #(select-keys % [:label :modified-at-ms])
                                                      (take 2 (:sources preview))))
                          (sequential? (:categories preview))
                          (assoc :categories (into [] (comp (filter #(or (keyword? %) (string? %))) (take 6))
                                                   (:categories preview)))
                          (map? (:usage preview))
                          (assoc :usage (select-keys (:usage preview) [:cue-count :page-count :running-count]))
                          (seq (:load-options preview)) (assoc :load-options (vec (take 2 (:load-options preview))))))))))

(defn personality
  "The active track feel's name and picture, when the show supplied an SVG data URI."
  [{:keys [name icon]}]
  (when (and (string? icon) (str/starts-with? icon "data:image/svg+xml;base64,") (<= (count icon) 16384))
    {:name (when (string? name) (subs name 0 (min 80 (count name)))) :icon icon}))

(defn- knob-entry
  "A linked knob (#666) as the show projected it for a Push display, bounded."
  [knob]
  (when (map? knob)
    (cond-> (select-keys knob [:knob-id :name :value :text :missing? :links])
      (sequential? (:columns knob))
      (assoc :columns (mapv #(select-keys % [:label :text :ratio :status :diverged?])
                            (take 8 (filter map? (:columns knob))))))))

(defn normalize-view [view]
  (let [view (if (map? view) view {})]
    (-> (select-keys view [:title :page :origin :status :master :blackout? :bpm :selected
                          :cue :effect :swatch :category-colors :page-overview :display-mode :scene :room-parameter-overlay?
                          :audio-waveform :instance-id
                          :parameter-bank :active-effect-navigation :category-filter :touched-parameter :fine? :musical-timing])
        (assoc :effect-selection (select-keys (:effect-selection view) [:soloed? :muted? :suppressed-by])
               :touched-parameters (vec (take 8 (:touched-parameters view)))
               :personality (personality (:personality view))
               :saved-show-catalog (saved-show-catalog (:saved-show-catalog view))
               ;; A controller's own confirmation (#838), e.g. what a like counted for.
               :notice (when (string? (get-in view [:notice :text])) (select-keys (:notice view) [:text :tone]))
               :pad-overlay (when-let [overlay (:pad-overlay view)]
                              (cond
                                ;; A Push 2 cue grid (#706) names its mode and page; the encoders
                                ;; keep showing the selected launch's parameters.
                                (#{:cue-grid "cue-grid"} (:layout overlay))
                                (select-keys overlay [:layout :mode :page :count :title])
                                (#{:beat-ratios "beat-ratios"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :ratio-mode :param :title :current-ratio])
                                       :cells (mapv #(select-keys % [:position :label :selected?])
                                                    (take 16 (:cells overlay))))
                                (#{:waveform-period "waveform-period"} (:layout overlay))
                                (cond-> (assoc (select-keys overlay [:layout :title :mode :next-mode :current-period
                                                                    :pending-period :shape-name :current-shape :pending-shape])
                                               :beats (vec (take 8 (:beats overlay)))
                                               :cycles (vec (take 8 (:cycles overlay)))
                                               :cells (mapv #(select-keys % [:position :label :selected?])
                                                            (take 64 (:cells overlay))))
                                  (contains? overlay :rows) (assoc :rows (vec (take 8 (:rows overlay))))
                                  (contains? overlay :modes) (assoc :modes (vec (take 3 (:modes overlay)))))
                                (#{:xyz-pads "xyz-pads"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :title])
                                       :coordinates (vec (take 3 (:coordinates overlay)))
                                       :cells (mapv #(select-keys % [:position :selected?])
                                                    (take 64 (:cells overlay))))
                                (#{:color-pads "color-pads"} (:layout overlay))
                                (let [{:keys [kind draft cells]} overlay]
                                  (assoc (select-keys overlay [:layout :kind :title])
                                         :draft (if (#{:gradient "gradient"} kind)
                                                  (mapv #(select-keys % [:position :color]) draft)
                                                  (vec (take 3 draft)))
                                         :cells (mapv #(select-keys % [:position :color :order]) (take 64 cells))))
                                ;; The step editor (#554): the sequence page and the picked step.
                                (#{:step-editor "step-editor"} (:layout overlay))
                                (cond-> (select-keys overlay [:layout :title :page :pages :count :copy? :delete? :duration?])
                                  (map? (:selected overlay))
                                  (assoc :selected (assoc (select-keys (:selected overlay) [:index :name :duration :muted? :playing?])
                                                          :params (mapv #(select-keys % [:name :value :set? :editing?])
                                                                        (take 16 (:params (:selected overlay)))))))
                                ;; A macro draft (#546): its slots and the touched slot's values.
                                (#{:macro-draft "macro-draft"} (:layout overlay))
                                (cond-> (assoc (select-keys overlay [:layout :title :count :more :preview?])
                                               :slots (mapv #(select-keys % [:index :name :color :param-count :touched?])
                                                            (take 8 (:slots overlay))))
                                  (map? (:inspect overlay))
                                  (assoc :inspect (assoc (select-keys (:inspect overlay) [:index :name])
                                                         :params (mapv #(select-keys % [:name :value])
                                                                       (take 16 (:params (:inspect overlay)))))))
                                ;; The Push Studio mode (#1415): views over the view buttons, the top pad row's actions.
                                (#{:studio "studio"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :title :claimed? :count :refused :page])
                                       :views (mapv #(select-keys % [:id :label :current?]) (take 8 (:views overlay)))
                                       :actions (mapv #(select-keys % [:id :title :color :available?]) (take 8 (:actions overlay))))
                                ;; Recent cue states (#1436): one cue per column above its pad column.
                                (#{:recent-states "recent-states"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :title :page :pages])
                                       :columns (mapv #(select-keys % [:cue-id :name :swatch :running? :count])
                                                      (take 8 (:columns overlay))))
                                ;; Spread mode (#1433): the launched cue's parameter rows and run length.
                                (#{:param-spread "param-spread"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :title :color :page :pages :duration :duration-pad :unit])
                                       :steps (when-let [steps (:steps overlay)]
                                                (assoc (select-keys steps [:gated? :length]) :pattern (vec (take 8 (:pattern steps)))))
                                       :rows (mapv #(select-keys % [:row :name :value :color :pad :bar?]) (take 6 (:rows overlay))))
                                ;; The auto page (#1437): filter, type, page and the visible cues by pad.
                                (#{:auto-page "auto-page"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :title :type :page :pages :count :empty :type-buttons?])
                                       :filters (mapv #(select-keys % [:label :current?]) (take 6 (:filters overlay)))
                                       :cells (mapv #(select-keys % [:name :color :running?]) (take 64 (:cells overlay))))
                                ;; Knob looks (#547): the top pad row's eight saved knob positions.
                                (#{:knob-presets "knob-presets"} (:layout overlay))
                                (assoc (select-keys overlay [:layout :title])
                                       :cells (mapv (fn [cell]
                                                      (-> (select-keys cell [:position :slot :state :matches? :label])
                                                          (assoc :knobs (mapv #(select-keys % [:name :knob-id :text :missing?])
                                                                              (take 4 (:knobs cell))))))
                                                    (take 8 (:cells overlay))))
                                :else
                                (assoc (select-keys overlay [:layout :ratio-mode])
                                       :rows (vec (take 7 (:rows overlay)))
                                       :cells (vec (take 64 (:cells overlay))))))
               :target-picker (when-let [picker (:target-picker view)]
                                 (assoc (select-keys picker [:open? :page :pages :armed])
                                        :rows (mapv #(select-keys % [:kind :label]) (take 8 (:rows picker)))))
               :preset (when (map? (:preset view))
                         (select-keys (:preset view) [:saved? :changed? :record? :action]))
               :touched-control (when (map? (:touched-control view))
                                  (select-keys (:touched-control view) [:target :editable? :knob-id]))
               :knob (knob-entry (:knob view))
               :knob-page (when-let [page (:knob-page view)]
                            (when (sequential? (:knobs page))
                              {:knobs (into [] (comp (take 8) (keep knob-entry)) (:knobs page))})))
        (cond-> (seq (:waveform-glyphs view))
          ;; Registered waveform glyphs for shape choices, bounded like the rest.
          (assoc :waveform-glyphs (into [] (comp (take 32) (filter map?)
                                                 (map #(-> (select-keys % [:id :name :glyph])
                                                           (update :glyph (fn [g] (vec (take 129 g)))))))
                                        (:waveform-glyphs view))))
        (assoc :parameters (vec (take 8 (:parameters view)))
               :active-effects (vec (take 8 (:active-effects view)))
               :cells (vec (take 8 (:cells view))) :labels (vec (take 8 (:labels view)))))))

(defn observe-view [previous view]
  (let [next (visualization/update-push previous (normalize-view view) view)
        {:keys [binding-path target-id sample]} (:block-trace view)
        identity [(:runtime-id view) (:epoch view) (:instance-id view) (:definition-version view) binding-path target-id]]
    (if (and (contains? #{:block-trace "block-trace"} (:display-mode next)) (seq binding-path))
      (let [history (when (= identity (:trace-identity previous)) (:trace-samples previous))]
        (assoc next :trace-identity identity
               :trace-options (select-keys (:block-trace view) [:binding-path :stage-index :component-index :write-index])
               :trace-samples (trace/append-sample (or history []) sample)))
      next)))

(rf/reg-event-db :push-display/update
  (fn [db [_ view]] (update db :push-display observe-view view)))
(rf/reg-sub :push-display/view (fn [db _] (:push-display db)))

(defn install-api! []
  (let [api (js-obj)]
    (aset api "ready" false)
    (aset api "frameReady" scene/rendered!)
    (aset api "update" (fn [view]
                         (rf/dispatch-sync [:push-display/update (js->clj view :keywordize-keys true)])
                         ;; Flush Reagent's pending render; the capture worker waits
                         ;; two animation frames before reading the composited image.
                         (r/flush)))
    (aset js/globalThis "tolglowPushDisplay" api)))

(defn- envelope [definition]
  (when-let [env (:envelope definition)]
    [:span.push-envelope {:title "Effect envelope definition"}
     (for [[key short] [[:attack "A"] [:decay "D"] [:sustain "S"] [:release "R"]]
           :let [value (get env key)] :when (some? value)]
       ^{:key key} [:span [:b short] " " (if (= key :sustain) (widgets/number-label value) (widgets/duration-label value))])]))

(defn bank-label [{:keys [offset total count]}]
  (when (and (number? count) (> count 1) (number? offset) (number? total) (pos? total))
    (str "Params " (inc offset) "–" (min (+ offset 8) total) " / " total)))

(defn preset-model [view]
  (when (and (:cue view) (map? (:preset view)))
    (let [{:keys [saved? changed? record? action]} (:preset view)
          clear? (contains? #{:clear "clear"} action)]
      {:state (cond changed? :changed saved? :saved :else :default)
       :label (cond changed? "Edited" saved? "Saved" :else "Default")
       :hint (when (and record? (:instance-id view))
               (if clear? "Clear preset · top button" "Save preset · top button"))
       :action (when (and record? (:instance-id view)) (if clear? :clear :save))})))

(defn global-control-model [view]
  (let [{:keys [target editable?]} (:touched-control view)
        master? (contains? #{:master "master"} target)
        tempo? (contains? #{:tempo "tempo"} target)]
    (when (or master? tempo?)
      {:target (if master? :master :tempo)
       :label (if master? "Master" "Tempo")
       :value (if master? (when (widgets/finite? (:master view)) (* 100 (:master view))) (:bpm view))
       :schema {:type :number :bounds (if master? [0 100] [20 200]) :unit (if master? "%" "BPM")}
       :locked? (false? editable?)})))

(defn knob-model
  "The touched knob, or the knob page, for the encoder area. Push sends the
  knob's resolved link values from the same projection Studio's Knobs panel reads."
  [view]
  (let [{:keys [target]} (:touched-control view)]
    (cond
      (and (contains? #{:knob "knob"} target) (:knob view))
      {:kind :knob :knob (:knob view)}
      (seq (get-in view [:knob-page :knobs]))
      {:kind :page :knobs (get-in view [:knob-page :knobs])})))

(defn- knob-value-label [{:keys [value text]}]
  (or text (when (widgets/finite? value) (widgets/number-label value)) "—"))

(defn- knob-display [{:keys [kind knob knobs]}]
  (if (= :knob kind)
    (let [{:keys [name missing? columns]} knob]
      [:section.push-knob {:aria-label (str "Knob " (or name (widgets/label (:knob-id knob)))
                                            ", " (knob-value-label knob))}
       [:div.push-knob-heading
        [:span.push-knob-kind "Knob"]
        [:strong (or name (widgets/label (:knob-id knob)))]
        [:span.push-knob-value (if missing? "Removed" (knob-value-label knob))]]
       [:div.push-target-columns
        (for [i (range 8) :let [{:keys [label text ratio status diverged?] :as column} (get columns i)]]
          ^{:key i}
          [:article {:class (cond (nil? column) "empty"
                                  (not (contains? #{:ok "ok"} status)) "dangling"
                                  :else "available")
                     :title (when diverged? "Edited since the knob last moved")}
           (when column
             [:<> [:small label]
              [:strong (or text (widgets/label status))]
              (when diverged? [:span.push-knob-diverged "Edited"])])])]])
    [:section.push-knob {:aria-label "Knob page"}
     [:div.push-knob-heading [:span.push-knob-kind "Knobs"] [:strong "Track encoders"]]
     [:div.push-target-columns
      (for [i (range 8) :let [{:keys [knob-id name missing? links] :as entry} (get knobs i)]]
        ^{:key i}
        [:article {:class (cond (nil? entry) "empty" missing? "dangling" :else "available")}
         (when entry
           [:<> [:small (if missing? "Missing knob" (str links " links"))]
            [:strong (or name (widgets/label knob-id))]
            (when-not missing? [:span.push-knob-value (knob-value-label entry)])])])]]))

(defn- preset-feedback [view]
  (when-let [{:keys [state label hint action]} (preset-model view)]
    [:div.push-preset {:data-state (name state) :data-action (some-> action name)
                      :aria-label (str "Cue parameters: " label (when hint (str ". " hint)))
                      :title (or hint (case state :changed "Current parameters differ from cue defaults"
                                                :saved "Saved cue parameters" "Authored cue defaults"))}
     [:span.push-preset-dot] [:span label]
     (when hint [:span.push-preset-action hint])]))

(defn- global-control [model]
  (let [{:keys [target label schema value locked?]} model
        [low high] (:bounds schema)
        amount (widgets/proportion schema value)]
    [:section.push-global-control {:data-target (name target) :class (when locked? "locked")
                                   :aria-label (str label ", " (widgets/number-label value) " " (:unit schema)
                                                    ", range " low " to " high
                                                    (when locked? ", controlled by external sync"))}
     [:div.push-global-dial [widgets/rotary schema value {}]]
     [:div.push-global-readout
      [:span.push-global-name label]
      [:strong (widgets/number-label value) [:small (:unit schema)]]]
     [:div.push-global-scale
      [:div.push-global-endpoints [:span (widgets/number-label low)] [:span (widgets/number-label high)]]
      [:div.push-global-track [:i {:style {:width (str (* 100 (or amount 0)) "%")}}]]
      [:span.push-global-hint (if locked? "External sync · locked" "Encoder + touch strip")]]]))

(defn- navigation [view]
  (let [{:keys [index count offset]} (:active-effect-navigation view)]
    [:div.push-navigation
     (when (and (number? count) (pos? count) (number? index))
       [:span.push-effect-navigation {:aria-label (str "Active effect " (inc index) " of " count)}
        [:span (str "Effect " (inc index) " / " count)]
        [:span.push-effect-dots
         (for [[local effect] (map-indexed vector (:active-effects view))]
           ^{:key (:id effect)} [:i {:class (str (when (= (+ (or offset 0) local) index) "selected ") (widgets/label (:phase effect)))
                                     :title (str (widgets/label (:cue-id effect)) " · " (widgets/label (:phase effect)))}])]])
     ;; Shift + an upper display button shows one category's launches (#471).
     (when-let [category (:category-filter view)]
       (let [color (get (:category-colors view) (keyword category))]
         [:span.push-category-filter {:style (when (string? color) {"--category" color})
                                      :aria-label (str "Showing " (widgets/label category) " effects only")}
          (if (pos? (or count 0))
            (str "Only " (widgets/label category))
            (str "No " (widgets/label category) " running"))]))
     (when-let [label (bank-label (:parameter-bank view))] [:span.push-bank label])
     (when (:fine? view) [:span.push-fine "Fine"])]))

(defn- effect-selection-status [{:keys [soloed? muted? suppressed-by]}]
  (when (or soloed? muted? (#{:solo "solo"} suppressed-by))
    [:div.push-effect-selection {:aria-label "Effect Solo and Mute"}
     (when soloed? [:span {:data-effect-selection "solo"} "Solo"])
     (when muted? [:span {:data-effect-selection "mute"} "Mute"])
     (when (#{:solo "solo"} suppressed-by)
       [:span {:data-effect-selection "excluded"} "Excluded by Solo"])]))

(defn- parameter-id [parameter] (or (:param parameter) (:id parameter)))

(defn encoder-slots
  ([view] (encoder-slots view false))
  ([{:keys [parameters touched-parameter touched-parameters instance-id]} per-encoder?]
   (let [slots (mapv #(get parameters %) (range 8))
         touched (into #{}
                       (mapcat (fn [{:keys [encoder param component] target :instance-id}]
                                 (when (or (nil? target) (= target instance-id))
                                   (let [matches (keep-indexed
                                                  (fn [index parameter]
                                                    (when (and parameter (or (nil? param) (= param (parameter-id parameter)))
                                                               (if (some? encoder)
                                                                 (= index encoder)
                                                                 (and param (or (not per-encoder?) (nil? component)
                                                                                (= component (:component parameter))))))
                                                      index))
                                                  slots)]
                                     (if per-encoder? (take 1 matches) matches)))))
                       (cons touched-parameter touched-parameters))]
     (mapv (fn [index parameter] {:index index :parameter parameter :touched? (contains? touched index)})
           (range 8) slots))))

(defn- compound-key [parameter]
  (when (#{:color :range :vector} (widgets/parameter-kind (:schema parameter)))
    (parameter-id parameter)))

(defn compound-areas [slots]
  (keep (fn [group]
          (let [first-slot (first group)
                ;; The takeover keeps its slots through the pause between encoder touches.
                takeover? (true? (get-in first-slot [:parameter :vector-component?]))
                selected (if takeover? first-slot (first (filter :touched? group)))]
            (when selected
              (let [end (inc (:index (last group)))
                    free (when-not takeover? (take-while #(nil? (:parameter %)) (subvec slots end)))
                    width (+ (count group) (count free))]
                (when (and (> width 1) (compound-key (:parameter selected)))
                  {:start (:index first-slot) :width width :parameter (:parameter selected)})))))
        (partition-by (fn [{:keys [index parameter]}]
                        (if-let [id (compound-key parameter)] [:compound id] [:encoder index]))
                      slots)))

(defn- axis-reading [{:keys [schema component component-label effective-value value]}]
  (let [values (visualization/components schema (if (some? effective-value) effective-value value))
        color? (= :color (views/color-kind schema))]
    (when-let [shown (if color?
                       (widgets/component-amount values component-label component (views/color-space schema))
                       (get values component))]
      [:output.push-axis-reading
       (widgets/number-label (get (:component-schemas schema) component (if color? {:bounds [0 1]} schema)) shown)])))

(defn- parameter-readout [{:keys [schema component component-label ratio-label effective-value value]}]
  (let [value (if (some? effective-value) effective-value value)
        kind (widgets/parameter-kind schema)
        color? (= :color (views/color-kind schema))
        layout (when color? (views/color-space schema))
        colors (when color? (visualization/components schema value))
        colors (if (and (= kind :color) (widgets/numeric-range schema))
                 (mapv #(widgets/proportion schema %) colors)
                 colors)
        axis? (and (int? component) (<= 0 component) (#{:color :vector :range} kind))
        axis-label (when axis?
                     (or (get (:component-labels schema) component)
                         (case kind
                           :range (get ["Lower" "Upper"] component)
                           :vector (when-not color? (get (views/component-labels schema) component))
                           nil)
                         component-label
                         (get (views/component-labels schema) component)))
        display-schema (cond-> (merge schema (when axis? (get (:component-schemas schema) component)))
                         color? (assoc :bounds [0 1]))
        shown (if axis?
                (if color?
                  (widgets/component-amount colors component-label component layout)
                  (when (sequential? value) (get value component)))
                value)
        ramp (when (= :gradient kind) (widgets/gradient-stops-css value))]
    {:text (cond
             (string? ratio-label) ratio-label
             ramp (str (count value) (if (= 1 (count value)) " stop" " stops"))
             :else (widgets/value-label display-schema shown))
     :numeric? (or (number? shown) (string? ratio-label))
     :component (some-> axis-label widgets/label)
     :unit (widgets/unit-label display-schema)
     :amount (when (or axis? (#{:number :integer} kind)) (widgets/proportion display-schema shown))
     :swatch (or ramp (when (<= 3 (count colors)) (widgets/color-css (views/color-rgba layout colors))))}))

(defn- room-parameters [view]
  (when (some some? (:parameters view))
    [:section.push-room-parameters {:aria-label "Cue parameter overlay"}
     (for [{:keys [index parameter touched?]} (encoder-slots view true)]
       ^{:key index}
       [:div.push-room-parameter {:data-encoder index
                                  :class (cond (nil? parameter) "empty" touched? "touched")}
        (when parameter
          (let [{:keys [text numeric? component unit amount swatch]} (parameter-readout parameter)
                label (or (:name parameter) (widgets/label (parameter-id parameter)))]
            [:<>
             [:div.push-room-parameter-name
              [:span.push-room-parameter-label {:title label} label]
              (when component [:span.push-room-parameter-component {:title component} component])]
             [:div.push-room-parameter-reading
              (when swatch [:i.push-room-parameter-swatch {:style {:background swatch} :aria-hidden true}])
              [:span.push-room-parameter-value
               {:class (str (when numeric? "numeric ") (when (> (count text) 8) "long"))
                :title (str text (when unit (str " " unit)))} text]
              (when (and unit (not touched?)) [:span.push-room-parameter-unit unit])]
             (when touched?
               [:div.push-room-parameter-detail
                (when (some? amount)
                  [:span.push-room-parameter-track {:aria-hidden true} [:i {:style {:width (str (* amount 100) "%")}}]])
                (when unit [:span.push-room-parameter-unit unit])])]))])]))

(defn- parameters [view compact?]
  (let [slots (encoder-slots view)
        areas (when-not compact? (compound-areas slots))
        expanded (into #{} (mapcat (fn [{:keys [start width]}] (range start (+ start width)))) areas)]
    [:section.push-parameters {:aria-label "Eight encoder parameters" :class (when compact? "compact")}
     (for [{:keys [index parameter touched?]} slots
           :let [expanded? (contains? expanded index)
                 {:keys [text unit] :as readout} (when (and compact? parameter) (parameter-readout parameter))
                 component (if compact? (:component readout) (visualization/component-label parameter))]]
       ^{:key index}
       [:article.push-parameter {:data-encoder index
                                 :style {:grid-column (inc index)}
                                 :class (cond (nil? parameter) "empty" touched? "touched")}
        (when (or parameter (not expanded?))
          [:div.push-parameter-name [:span.push-encoder (inc index)]
           [:span.push-parameter-label (or (:name parameter) (some-> (:id parameter) widgets/label) "—")]
           (when-let [state (:source-state parameter)]
             (let [stand-in (:source-stand-in parameter)
                   text (case (keyword state)
                          :active (cond (:source-resting? parameter) "Resting"
                                        stand-in "Stand-in"
                                        :else (if-let [fixture (:sample-fixture parameter)]
                                                (widgets/label (or (:name fixture) (:id fixture)))
                                                (widgets/label (first (:source-types parameter)))))
                          :held "Held" :pending "Waiting" :error "Error" nil)
                   title (cond (:source-error parameter) (:source-error parameter)
                               stand-in (str "Stand-in for " (:track-id stand-in)
                                             (when (:source-resting? parameter) " · resting: live signal is low"))
                               :else text)]
               [:span.push-source-state {:data-state (name state) :data-stand-in (when stand-in "true")
                                         :title title} text]))
           (when (and component (not (contains? #{:value "value"} component)))
             [:span.push-component {:title "Encoder component"} (widgets/label component)])])
        (cond
          (nil? parameter) nil
          compact? [:div.push-compact-value {:title (str text (when unit (str " " unit)))}
                    text
                    (when unit [:small unit])]
          expanded? (when touched? [axis-reading parameter])
          :else [:div.push-slot-content
                 [visualization/push view parameter touched?]
                 (when (and touched? (compound-key parameter)) [axis-reading parameter])])])
     (for [{:keys [start width parameter]} areas]
       ^{:key start} [:div.push-compound-area {:style {:grid-column (str (inc start) " / span " width)}}
                      ;; Touching a ring knob opens one knob per sub-parameter (#655).
                      (if-let [axes (widgets/vector-ring-axes (:schema parameter))]
                        [widgets/ring-components (or (:name parameter) (widgets/label (parameter-id parameter))) axes
                         (vec (visualization/components (:schema parameter)
                                                        (if (some? (:effective-value parameter)) (:effective-value parameter) (:value parameter))))]
                        [visualization/push view parameter true])])]))

(defn- target-choices [{:keys [rows page pages]}]
  [:section.push-targets {:aria-label "Cue launch targets"}
   [:div.push-targets-heading [:strong "Launch targets"] [:span (str "Page " page " / " pages)]
    [:small "Choose with a pad in the bottom row"]]
   [:div.push-target-columns
    (for [i (range 8) :let [row (get rows i)]]
      ^{:key i} [:article {:class (if row "available" "empty")}
                 (when row [:<> [:small (widgets/label (:kind row))] [:strong (:label row)]])])]])

(defn- variation-overlay [{:keys [layout ratio-mode rows cells]}]
  (let [layout (name layout)
        row-labels (if (= "rows" layout) (map :param rows) ["Full states"])
        slots (into #{} (keep (fn [{:keys [position kind stale?]}]
                               (when (and (contains? #{:saved "saved"} kind) (not stale?)) (first position)))) cells)]
    [:section.push-targets {:aria-label "Cue variations"}
     [:div.push-targets-heading
      [:strong (if (= "rows" layout) "Parameter variations" "Full cue variations")]
      [:span (if (contains? #{:free "free"} ratio-mode) "Free ratios" "Preferred ratios")]
      [:small "Amber · Generated / Blue · Saved"]]
     [:div.push-target-columns
      (for [i (range 8)]
        ^{:key i} [:article {:class (if (contains? slots i) "available" "empty")}
                   [:small (str "Saved " (inc i))]
                   (when-let [row (nth row-labels i nil)] [:strong (widgets/label row)])])]]))

(defn- ratio-overlay [{:keys [param title current-ratio ratio-mode cells]}]
  (let [by-position (into {} (map (juxt :position identity)) cells)]
    [:section.push-targets {:aria-label "Beat ratio pad choices"}
     [:div.push-targets-heading
      [:strong "Beat ratios"]
      [:span (or title (widgets/label param)) " · " current-ratio]
      [:span (if (#{:free "free"} ratio-mode) "Free" "Preferred")]
      [:small "Top two pad rows · Lift encoder to return"]]
     [:div.push-ratio-pads
      (for [y [7 6] x (range 8)
            :let [{:keys [label selected?]} (get by-position [x y])]]
        ^{:key (str x "-" y)}
        [:div {:class (cond selected? "selected" (nil? label) "unavailable")
               :aria-label (when selected? (str label ", current"))}
         (or label "—")])]]))

(defn- waveform-period-overlay
  [{:keys [title beats current-period pending-period current-shape pending-shape cells] :as overlay}]
  (let [{:keys [heading columns-label rows-label rows shape-label fixed-shape? button-label]} (waveform-picker/panel overlay)
        by-position (into {} (map (juxt :position identity)) cells)]
    [:section.push-waveform-period {:aria-label (str heading " pad picker")}
     [:div.push-period-state
      [:h2 heading]
      [:div.push-period-context
       [:span.push-period-target {:title title} title]
       (when fixed-shape? [:small "Shape fixed"])]
      (if shape-label
        [:table.push-period-readout {:aria-label "Current and staged period and shape"}
         [:thead [:tr [:td] [:th {:scope "col"} "Period"] [:th {:scope "col"} shape-label]]]
         [:tbody
          [:tr [:th {:scope "row"} "Current"] [:td current-period] [:td (or current-shape "—")]]
          [:tr.push-period-staged [:th {:scope "row"} "Staged"]
           [:td (or pending-period "Choose a pad")] [:td (or pending-shape "—")]]]]
        [:dl
         [:dt "Current"] [:dd current-period]
         [:dt "Staged"] [:dd.push-period-staged (or pending-period "Choose a pad")]])
      [:small (str "Period · " button-label "   /   Lift encoder · Cancel")]]
     [:table.push-period-matrix {:aria-label "Beats per cycle"}
      [:caption columns-label]
      [:thead [:tr [:th {:scope "col"} rows-label]
               (for [[column beat] (map-indexed vector beats)]
                 ^{:key column} [:th {:scope "col"} beat])]]
      [:tbody
       (for [[row axis-value] (map-indexed vector rows)]
         ^{:key row} [:tr [:th {:scope "row"} axis-value]
                      (for [column (range (count beats))
                            :let [{:keys [label selected?]} (get by-position [column (- 7 row)])]]
                        ^{:key column}
                        [:td {:class (cond selected? "selected" (nil? label) "unavailable")
                              :aria-label (cond selected? (str label (if (= "1" label) " beat" " beats") " per cycle, "
                                                               (when (= "Beats per cycle" columns-label)
                                                                 (str rows-label " " axis-value ", "))
                                                               "staged")
                                                (nil? label) "Unavailable pad")}
                         (or label "—")])])]]]))

(defn- xyz-overlay [{:keys [title coordinates cells]}]
  (let [by-position (into {} (map (juxt :position identity)) cells)]
    [:section.push-targets.push-xyz {:aria-label "XYZ pad chooser"}
     [:div.push-xyz-pads {:aria-label "X columns and Y rows"}
      (for [y (range 7 -1 -1), x (range 8)
            :let [{:keys [selected?] :as cell} (get by-position [x y])]]
        ^{:key (str x "-" y)}
        [:div {:class (cond selected? "selected" (nil? cell) "unavailable")}])]
     [:div.push-xyz-readout
      [:strong title]
      [:div.push-xyz-values
       (for [[axis value] (map vector ["X" "Y" "Z"] coordinates)]
         ^{:key axis} [:span [:small axis] (widgets/number-label value)])]
      [:small "Pads X/Y · Turn for Z · Lift to apply"]]]))

(defn- color-pad-overlay [{:keys [kind title draft cells]}]
  (let [gradient? (#{:gradient "gradient"} kind)
        by-position (into {} (map (juxt :position identity)) cells)]
    [:section.push-targets.push-color-pads {:aria-label (if gradient? "Gradient pad chooser" "Color pad chooser")}
     [:div.push-color-palette {:aria-label "Pad swatches"}
      (for [y (range 7 -1 -1), x (range 8)
            :let [{:keys [color order] :as cell} (get by-position [x y])
                  swatch (when cell (widgets/color-css color))]]
        ^{:key (str x "-" y)}
        [:div {:class (cond order "selected" (nil? cell) "unavailable")
               :style (when swatch {:background-color swatch})
               :aria-label (when swatch (str "Pad " (inc x) ", " (- 8 y) ", " swatch
                                            (when order (if gradient? (str ", stop " order) ", selected"))))}
         (when (and gradient? order) [:span order])])]
     [:div.push-color-draft
      [:strong title]
      [:div.push-color-ramp {:role "img"
                             :aria-label (if gradient? (str "Gradient with " (count draft) " stops") "Color preview")
                             :style {:background (if gradient? (widgets/gradient-stops-css draft)
                                                     (widgets/color-css draft))}}]
      [:small (if gradient? "Tap pads in stop order · Lift to apply" "Tap a pad · Lift to apply")]]]))

(defn- knob-preset-overlay
  "Knob looks (#547): one column per top-row pad. Push 3 lists only the pads
  its captured layout has; the others read as not captured."
  [{:keys [cells]}]
  (let [by-slot (into {} (map (juxt :slot identity)) cells)]
    [:section.push-targets {:aria-label "Knob looks"}
     [:div.push-targets-heading
      [:strong "Knob looks"]
      [:span "Empty pad saves · Pad recalls · Record + pad overwrites"]
      [:small "Dim · Empty / Green · Saved / White · Selected / Blue · Moved"]]
     [:div.push-target-columns.push-knob-looks
      (for [i (range 8) :let [{:keys [state matches? knobs] :as cell} (get by-slot i)
                              state (some-> state name)
                              moved? (and (= "selected" state) (false? matches?))]]
        ^{:key i}
        [:article {:class (cond (nil? cell) "empty" moved? "moved" (= "selected" state) "selected"
                                (= "stored" state) "available" :else "empty")}
         [:small (str "Look " (inc i))]
         (cond
           (nil? cell) [:strong "—"]
           (= "empty" state) [:strong "Empty"]
           :else [:<> (for [{:keys [name knob-id text missing?]} knobs]
                        ^{:key (str knob-id)}
                        [:span.push-knob-look-value (str (or name (widgets/label knob-id)) " " text
                                                         (when missing? " ✕"))])])])]]))

(defn- draft-value [value]
  (if (sequential? value)
    (str/join " " (map widgets/number-label value))
    (if (number? value) (widgets/number-label value) (widgets/label value))))

(defn- recent-states-overlay
  "Recent cue states (#1436): one column per cue, above the pad column that
  holds its auto-saved states, newest at the bottom. Stopped cues are dim; a
  press launches them with that state."
  [{:keys [page pages columns]}]
  [:section.push-targets.push-recent-states {:aria-label "Recent states"}
   [:div.push-targets-heading
    [:strong "Recent states"]
    [:span (if (seq columns)
             (str "Pad restores · Record + pad saves to the bank"
                  (when (< 1 (or pages 1)) (str " · Page " (inc (or page 0)) "/" pages)))
             "Edit a running cue to save its state")]
    [:small "Newest at the bottom · Dim · Stopped cue"]]
   [:div.push-target-columns
    (for [i (range 8) :let [{:keys [name swatch running? count] :as column} (get columns i)]]
      ^{:key i}
      [:article {:class (cond (nil? column) "empty" running? "available" :else "stopped")
                 :style (when swatch {"--cell-color" swatch})}
       [:small (str "Cue " (inc (+ i (* 8 (or page 0)))))]
       [:strong (or name "—")]
       (when column [:span (if (pos? count) (str count " saved") "No states")])])]])

(defn- macro-draft-overlay
  "A Push macro draft (#546): one column per slot, under its encoder; a
  touched encoder lists that slot's captured parameter values."
  [{:keys [title count more preview? slots inspect]}]
  [:section.push-targets.push-macro-draft {:aria-label "Macro draft"}
   [:div.push-targets-heading
    [:strong title]
    [:span (cond (zero? count) "Tap cue pads to add them"
                 :else (str count (if (= 1 count) " cue" " cues") (when (pos? more) (str " · " more " more"))))]
    [:small (str "Tap adds or removes · Touch an encoder to inspect · Save / Cancel"
                 (when preview? " · Previewing in the Room"))]]
   (if inspect
     [:div.push-macro-draft-inspect
      [:strong (str (inc (:index inspect)) " · " (:name inspect))]
      (if (seq (:params inspect))
        [:dl (for [[i {:keys [name value]}] (map-indexed vector (:params inspect))]
               ^{:key i} [:<> [:dt name] [:dd (draft-value value)]])]
        [:span "Cue defaults"])]
     [:div.push-target-columns
      (for [i (range 8) :let [{:keys [name color param-count touched?] :as slot} (get slots i)]]
        ^{:key i}
        [:article {:class (cond (nil? slot) "empty" touched? "selected" :else "available")
                   :style (when color {"--cell-color" (widgets/color-css color)})}
         [:small (str "Slot " (inc i))]
         [:strong (or name "—")]
         (when (and slot (pos? param-count)) [:span (str param-count (if (= 1 param-count) " value" " values"))])])])])

(defn- studio-overlay
  "The Push Studio mode (#1415): Studio's views over the view buttons, the
  current one marked, and the top pad row's actions under them."
  [{:keys [title claimed? count views actions refused page]}]
  (let [user? (contains? #{:user "user"} page)]
    [:section.push-targets.push-studio {:aria-label title :class (when-not (or claimed? user?) "unclaimed")}
     [:div.push-targets-heading
      [:strong title]
      [:span (str count (if (= 1 count) " action" " actions"))]
      (cond refused [:small.push-studio-refused (str "Refused: " refused)]
            ;; The User page (#1447): pads bound with Learn.
            user? [:small "Pads you bound with Learn · Learn, then a pad, to bind one"]
            claimed? [:small "Pads follow the Studio tab you used last"]
            :else [:small "No Studio tab: show actions only"])]
     ;; The User page shows its knobs' actions over the encoders instead of views.
     (when (or (not user?) (some :label views))
       [:div.push-target-columns.push-studio-views
        (for [i (range 8) :let [{:keys [label current?] :as v} (get views i)]]
          ^{:key (str "v" i)}
          [:article {:class (cond (or (nil? v) (and user? (nil? label))) "empty" current? "selected" :else "available")}
           [:strong (or label "—")]])])
     [:div.push-target-columns.push-studio-actions
      (for [i (range 8) :let [{:keys [title color available?] :as a} (get actions i)]]
        ^{:key (str "a" i)}
        [:article {:class (cond (nil? a) "empty" (false? available?) "empty" :else "available")
                   :style (when color {"--cell-color" (widgets/color-css color)})}
         [:span (or title "—")]])]]))

(defn- auto-page-overlay
  "The Push auto page (#1437): the filter and type buttons' labels under
  the buttons above the screen, then the cues by pad, top row first, each
  marked in its colour and filled while it runs, and a pager on the right."
  [{:keys [title type page pages count filters cells type-buttons?] empty-text :empty}]
  [:section.push-auto-page {:aria-label (str "Auto page: " title ", " type)}
   [:div.push-auto-buttons
    (for [i (range 6) :let [{:keys [label current?]} (get filters i)]]
      ^{:key i} [:span {:class (cond current? "current" (nil? label) "empty")} label])
    (when type-buttons?
      [:span.push-auto-type [:b "◀"] [:span type] [:b "▶"]])]
   (if (zero? count)
     [:p.push-auto-empty (or empty-text "No cues.")]
     [:ol.push-auto-cells
      (for [[i {:keys [name color running?]}] (map-indexed vector cells)]
        ^{:key i} [:li {:class (when running? "running") :aria-current (when running? "true")
                        :style {"--cell-color" (widgets/color-css color)}}
                   [:span name]])])
   (when (> pages 1)
     [:div.push-auto-pager {:role "img" :aria-label (str "Page " page " of " pages)}
      (for [p (range 1 (inc pages))] ^{:key p} [:i {:class (when (= p page) "current")}])])])

(defn- spread-pads
  "Eight ticks, one per pad across the row: the lit pad, and for numbers
  the bar up to it, as the pads show it."
  [pad bar?]
  [:span.push-spread-pads {:aria-hidden "true"}
   (for [x (range 8)]
     ^{:key x} [:i {:class (cond (= x pad) "lit" (and bar? pad (< x pad)) "on")}])])

(defn- step-ticks
  "Eight ticks for the step row: lit where the cue plays."
  [pattern]
  [:span.push-spread-pads {:aria-hidden "true"}
   (for [[x on?] (map-indexed vector pattern)]
     ^{:key x} [:i {:class (when on? "on")}])])

(defn- param-spread-overlay
  "Spread mode (#1433): the cue just launched and what each pad row sets,
  laid out as the pads are (top row first, down the left column, then the
  right): its parameters, the run length on row 3 and the step row kept
  for later. Each row's ticks mirror its lit pads."
  [{:keys [title color page pages rows duration duration-pad unit steps]}]
  (let [by-row (into {} (map (juxt :row identity)) rows)]
    [:section.push-targets.push-param-spread
     {:aria-label (str "Spread: " title) :style (when color {"--push-accent" (widgets/color-css color)})}
     [:div.push-targets-heading
      [:strong (str "Spread · " title)]
      [:small (str "Press across a row to set it · lit length again clears"
                   (when (< 1 (or pages 1)) (str " · page " page "/" pages)))]]
     [:ol.push-spread-rows
      (for [y (range 7 -1 -1) :let [{:keys [name value pad bar?] swatch :color} (get by-row y)]]
        (with-meta
         (cond
          (= 2 y) [:li.push-spread-length [:span (if (= "beats" unit) "Length · beats" "Length")]
                   [spread-pads duration-pad false] [:strong duration]]
          (= 1 y) [:li {:class (when-not (:gated? steps) "push-spread-ungated")}
                   [:span (str "Steps · " (:length steps))] [step-ticks (:pattern steps)]
                   [:strong (if (:gated? steps) (str (count (filter true? (:pattern steps))) "/8") "All")]]
          name [:li [:span name] [spread-pads pad bar?]
                [:strong (when swatch [:i.push-spread-swatch {:style {"--cell-color" (widgets/color-css swatch)}}]) value]]
          :else [:li.empty [:span "—"]])
         {:key y}))]]))

(defn- step-editor-overlay
  "The Push step editor (#554): which sequence and page the pads show, and
  the step a plain tap picked."
  [{:keys [title page pages count selected copy? delete? duration?]}]
  [:section.push-targets.push-macro-draft.push-step-editor {:aria-label "Step editor"}
   [:div.push-targets-heading
    [:strong title]
    [:span (str count (if (= 1 count) " step" " steps") (when (> pages 1) (str " · page " page "/" pages)))]
    [:small (str "Tap a step to inspect · Mute + tap mutes" (when copy? " · Copy + tap copies")
                 (when delete? " · Delete + tap deletes"))]]
   (if selected
     [:div.push-macro-draft-inspect
      [:strong (str (inc (:index selected)) " · " (:name selected)
                    (when (:duration selected) (str " · " (:duration selected)))
                    (when (:muted? selected) " · muted") (when (:playing? selected) " · playing"))]
      (when duration? [:small "Turn the length encoder to change its length"])
      (if (seq (:params selected))
        [:dl (for [[i {:keys [name value set? editing?]}] (map-indexed vector (:params selected))]
               ;; Values the step does not set itself are the cue's: dimmer.
               ^{:key i} [:<> [:dt name] [:dd {:class [(when (false? set?) "unset") (when editing? "editing")]}
                                         (draft-value value)]])]
        [:span "Cue defaults"])]
     [:div.push-macro-draft-inspect [:span "No step picked"]])])

(defn- live-display [view]
  (let [cue (:cue view) effect (:effect view) accent (widgets/color-css (or (:swatch view) (:color cue)))
        active? (:active? cue) audio? (contains? #{:audio "audio"} (:display-mode view))
        room? (#{:simulator "simulator"} (:display-mode view))
        global (global-control-model view)]
    [:main#push-display {:style {"--push-accent" accent} :aria-label "Push lighting display"
                        :class (str (when audio? "audio-mode ") (when global "global-control-active"))}
     [:header.push-heading
      [:span.push-brand (or (:title view) "Tolglow")]
      (when-let [{:keys [name icon]} (:personality view)]
        [:span.push-personality {:title name} [:img {:src icon :alt (or name "Track feel")}]])
      [:span.push-page (widgets/label (:page view))]
      [:strong.push-selection (or (:name cue) (:name effect) (some-> (:selected view) widgets/label) "Choose a cue")]
      [effect-selection-status (:effect-selection view)]
      (if-let [armed (get-in view [:target-picker :armed])]
        [:span.push-armed-target (str "Next cue → " (:label armed))]
        [navigation view])
      [preset-feedback view]
      (if global
        [global-control global]
        [:<> [widgets/category-tags (:categories effect) (:category-colors view)]
         [envelope effect]
         [:span.push-tempo (widgets/number-label (:bpm view)) [:small " BPM"]]
         [:span.push-master (str (widgets/number-label (when (widgets/finite? (:master view)) (* 100 (:master view)))) "%")]])
      [:span.push-status {:class (cond (:blackout? view) "blackout" (:releasing? cue) "releasing" active? "active")}
       (cond (:blackout? view) "BLACKOUT" (:releasing? cue) "RELEASE" active? "PLAYING" :else (widgets/label (:status view)))]]
     (cond
       (#{:waveform-period "waveform-period"} (get-in view [:pad-overlay :layout]))
       [waveform-period-overlay (:pad-overlay view)]
       (#{:beat-ratios "beat-ratios"} (get-in view [:pad-overlay :layout])) [ratio-overlay (:pad-overlay view)]
       (#{:xyz-pads "xyz-pads"} (get-in view [:pad-overlay :layout])) [xyz-overlay (:pad-overlay view)]
       (#{:color-pads "color-pads"} (get-in view [:pad-overlay :layout])) [color-pad-overlay (:pad-overlay view)]
       ;; A touched knob encoder shows its value even while knob looks are open.
       (= :knob (:kind (knob-model view))) [knob-display (knob-model view)]
       (#{:knob-presets "knob-presets"} (get-in view [:pad-overlay :layout])) [knob-preset-overlay (:pad-overlay view)]
       (#{:recent-states "recent-states"} (get-in view [:pad-overlay :layout])) [recent-states-overlay (:pad-overlay view)]
       (#{:macro-draft "macro-draft"} (get-in view [:pad-overlay :layout])) [macro-draft-overlay (:pad-overlay view)]
       (#{:studio "studio"} (get-in view [:pad-overlay :layout])) [studio-overlay (:pad-overlay view)]
       (#{:step-editor "step-editor"} (get-in view [:pad-overlay :layout])) [step-editor-overlay (:pad-overlay view)]
       (#{:auto-page "auto-page"} (get-in view [:pad-overlay :layout])) [auto-page-overlay (:pad-overlay view)]
       (#{:param-spread "param-spread"} (get-in view [:pad-overlay :layout])) [param-spread-overlay (:pad-overlay view)]
       (and (:pad-overlay view) (not (#{:cue-grid "cue-grid"} (get-in view [:pad-overlay :layout]))))
       [variation-overlay (:pad-overlay view)]
       (get-in view [:target-picker :open?]) [target-choices (:target-picker view)]
       (knob-model view) [knob-display (knob-model view)]
       room? [scene/view view (when (true? (:room-parameter-overlay? view)) [room-parameters view])]
       (#{:rig "rig"} (:display-mode view)) [scene/view view]
       (contains? #{:pages "pages"} (:display-mode view)) [pages/view view]
       (contains? #{:block-trace "block-trace"} (:display-mode view)) [trace/plot (:trace-samples view) true (:trace-options view)]
       audio? [:<> [:section.push-audio {:aria-label "Captured audio display"} [widgets/audio-waveform (:audio-waveform view)]]
        [parameters view true]]
       :else [:<> [parameters view false]
        [:footer.push-cells
         (for [index (range 8) :let [cell (get (:cells view) index)
                                    color (widgets/color-css (:color cell))
                                    text (or (:name cell) (get (:labels view) index) "—")]]
           ^{:key index} [:div.push-cell {:style {"--cell-color" color} :class (when (:active? cell) "active")}
                         [:i] [:span text]])]])
     (when-let [{:keys [text tone]} (:notice view)]
       [:output.push-notice {:class (name (or tone :neutral)) :role "status"} [:span text]])]))

(defn- checkpoint-time [milliseconds]
  (when (and (widgets/finite? milliseconds) (<= 0 milliseconds 8640000000000000))
    (let [utc (.toISOString (js/Date. milliseconds))]
      (str (subs utc 0 10) " " (subs utc 11 16) " UTC"))))

(defn- checkpoint-heading [status]
  (case status
    (:ready "ready") "Confirm checkpoint restore"
    (:pending "pending") "Restoring checkpoint"
    (:restored "restored") "Checkpoint restored"
    (:changed "changed") "Checkpoint changed"
    (:unavailable "unavailable") "Checkpoint unavailable"
    (:session-changed "session-changed") "Show session changed"
    "Checkpoint restore refused"))

(defn- registered-preview [type {:keys [version effect-version categories usage] label :name}]
  [:section.push-catalog-detail {:aria-label (str type " metadata")}
   [:h2 label]
   [:div.push-catalog-sources
    [:article
     [:strong (str type " version " version)]
     (when effect-version [:span (str "Effect version " effect-version)])
     (when (seq categories) [:span (str/join " · " (map name categories))])]
    [:article
     [:strong "Usage"]
     (if (= type "Effect")
       [:span "Registered cues · " (:cue-count usage)]
       [:span "Cue pages · " (:page-count usage)])
     [:span (str (:running-count usage) " running")]]]])

(defn- catalog-display [{:keys [kind page page-count rows preview total checkpoint next-kind?]}]
  (let [[library type unavailable empty-label]
        (case kind
          (:effect "effect") ["Registered effects" "Effect" "This effect version is no longer available." "No registered effects."]
          (:cue "cue") ["Registered cues" "Cue" "This cue version is no longer available." "No registered cues."]
          ["Saved shows" nil "This show is no longer available." "No saved shows available."])]
    [:main#push-display.push-catalog {:aria-label library}
     [:header.push-catalog-header
      [:span.push-brand "Tolglow"]
      [:h1 (cond checkpoint (checkpoint-heading (:status checkpoint))
                 preview (if type (str type " preview") "Saved show preview")
                 :else library)]
      (when (pos? (or page-count 0))
        [:span.push-catalog-page (str (inc page) " / " page-count " pages")])]
     (cond
       checkpoint
       [:section.push-catalog-detail {:aria-label "Checkpoint restore"}
        [:h2 (:name checkpoint)]
        [:div.push-catalog-sources
         [:article [:strong (:label checkpoint)]
          (when-let [time (checkpoint-time (:modified-at-ms checkpoint))] [:span time])]]]

       (:unavailable? preview)
       [:p.push-catalog-empty unavailable]

       (and preview type)
       [registered-preview type preview]

       preview
       [:section.push-catalog-detail {:aria-label "Saved show checkpoints"}
        [:h2 (:name preview)]
        [:div.push-catalog-sources
         (for [{:keys [label modified-at-ms]} (:sources preview)]
           ^{:key label} [:article
                          [:strong (if (some #{label} (:load-options preview)) (str "Choose " label) label)]
                          (when-let [time (checkpoint-time modified-at-ms)] [:span time])])]]

       (empty? rows)
       [:p.push-catalog-empty empty-label]

       :else
       [:section.push-catalog-rows {:aria-label (if type library "Shows on this page")}
        (for [[index {:keys [name selected? sources version]}] (map-indexed vector rows)]
          ^{:key index} [:article {:class (when selected? "selected")}
                         [:strong {:title name} name]
                         (when version [:span (str "Version " version)])
                         (for [source sources] ^{:key source} [:span source])])])
     [:footer.push-catalog-footer
      (if checkpoint
        (case (:status checkpoint)
          (:pending "pending") [:span "Waiting for the show owner"]
          (:restored "restored") [:span "Back · Live display"]
          (:ready "ready") [:<> [:span "Back · Choose checkpoint"] [:span "Confirm · Replace running show"]]
          [:span "Back · Choose checkpoint"])
        [:<> [:span (if preview (str "Back · " library) "Back · Live display")]
         (when (and next-kind? (not preview)) [:span "Next library"])
         (when (and (not preview) (pos? (or total 0)))
           [:span (if (> page-count 1) "Page buttons · Browse   ·   Row buttons · Preview" "Row buttons · Preview")])])]]))

(defn display [view]
  (if-let [catalog (:saved-show-catalog view)]
    [catalog-display catalog]
    [live-display view]))

(def component
  (r/create-class
   {:display-name "PushDeviceDisplay"
    :component-did-mount #(aset (aget js/globalThis "tolglowPushDisplay") "ready" true)
    :component-will-unmount #(aset (aget js/globalThis "tolglowPushDisplay") "ready" false)
    :reagent-render (fn [] [display @(rf/subscribe [:push-display/view])])}))

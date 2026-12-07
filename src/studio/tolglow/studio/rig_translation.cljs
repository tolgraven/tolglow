(ns tolglow.studio.rig-translation
  "Inspect source-head assignments against the target rig from a saved show export."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.events :as events]
            [tolglow.studio.projection :as projection]))

(def ^:private query-path "/api/translation/blocks/query")

(def ^:private layouts-path [:server-projection :view :rig :pixel-layouts])

(def ^:private fixtures-path [:server-projection :view :rig :fixtures])

(def ^:private panel-paths
  [[::editor] [:connection :connected?] layouts-path fixtures-path
   [:server-projection :view :runtime-id] [:server-projection :view :show-id]
   [:server-projection :view :epoch]])

(def ^:private page-size 6)

(def ^:private layout-limit 32)

(def ^:private cue-page-size 32)

(def ^:private max-file-bytes (* 16 1024 1024))

(defn- owner [db]
  (projection/identity-of (get-in db [:server-projection :view])))

(defn- online? [db]
  (and (:runtime-id (owner db)) (true? (get-in db [:connection :connected?]))))

(defn editor [db]
  (let [state (::editor db)]
    (when (= (:owner state) (owner db)) state)))

(defn- target-layouts [db]
  (or (get-in db layouts-path) (get-in (editor db) [:target :layouts])))

(defn- patch-basis [db]
  [(get-in db layouts-path) (get-in db fixtures-path)])

(defn- catalog-option [entries key]
  (some #(when (= (pr-str (:id %)) key) %) entries))

(defn- label [{:keys [id name]}]
  (if (and (string? name) (not (str/blank? name)))
    (str name " · " (pr-str id))
    (pr-str id)))

(defn- pixels [{:keys [pixels rows columns]}]
  (or pixels (when (and (number? rows) (number? columns)) (* rows columns))))

(defn- layout-label [layout]
  (str (label layout) (when-let [count (pixels layout)] (str " · " count " pixels"))))

(defn- cue-label [{:keys [version] :as cue}]
  (str (label cue) " · v" version))

(defn- matches? [query value]
  (str/includes? (str/lower-case value) (str/lower-case (str/trim (or query "")))))

(defn choices [layouts query assignments source-id]
  (let [chosen (get assignments source-id)
        assigned (set (vals assignments))
        available (remove #(and (contains? assigned (:id %)) (not= chosen (:id %))) layouts)
        matches (filter #(matches? query (layout-label %)) available)
        match-page (vec (take layout-limit matches))]
    {:items (if (and chosen (not-any? #(= chosen (:id %)) match-page))
              (into (filterv #(= chosen (:id %)) available) match-page)
              match-page)
     :more? (boolean (seq (drop layout-limit matches)))}))

(defn ready? [db]
  (let [{:keys [cue head-total assignments phase]} (editor db)
        layouts (into #{} (map :id) (target-layouts db))]
    (and (online? db) cue (nil? phase) (pos? (or head-total 0))
         (= head-total (count assignments))
         (every? layouts (vals assignments))
         (= (count assignments) (count (set (vals assignments)))))))

(defn begin-file [db filename token]
  (assoc db ::editor {:owner (owner db) :filename filename :token token :phase :file}))

(defn- current? [db token]
  (and (some? token) (= token (:token (editor db)))))

(defn- query [db state token phase params]
  (let [{:keys [runtime-id epoch]} (:owner state)
        patch (patch-basis db)
        basis (or (:expected-patch-basis params)
                  (when (= (:target-patch state) patch) (get-in state [:target :patch-basis])))
        body (merge {:source (:source state) :runtime-id runtime-id :expected-epoch epoch} params)]
    {:db (assoc db ::editor
                (cond-> (assoc (dissoc state :error) :token token :phase phase
                               :patch-at-request patch :expected-basis basis)
                  (not= phase :spans) (dissoc :result)))
     :studio/http {:path query-path :typed? true :raw-response? true :timeout-ms 12000
                   :body (cond-> body basis (assoc :expected-patch-basis basis))
                   :on-success [::received token] :on-failure [::failed token]}}))

(defn file-ready [db token source]
  (when (and (current? db token) (= :file (:phase (editor db))))
    (query db (assoc (editor db) :source source :cue-term "") token :catalog {:limit cue-page-size})))

(defn search-cues [db term offset token]
  (let [state (editor db)]
    (when (and (online? db) (:source state) (nil? (:phase state)))
      (query db (assoc (dissoc state :cue :heads :assignments :cue-key :head-offset) :cue-term term)
             token :catalog (cond-> {:offset offset :limit cue-page-size}
                              (not (str/blank? term)) (assoc :cue-query term))))))

(defn select-cue [db key token]
  (let [state (editor db)
        cue (catalog-option (:cues state) key)
        reset (dissoc state :cue :heads :assignments :head-offset :result :error)]
    (when (and (online? db) (:source state) (nil? (:phase state)))
      (if cue
        (query db (assoc reset :cue-key key) token :cue {:cue-id (:id cue) :limit page-size})
        {:db (assoc db ::editor (dissoc reset :cue-key))}))))

(defn assign [db source-id key]
  (let [{:keys [heads assignments phase] :as state} (editor db)
        target (:id (catalog-option (target-layouts db) key))
        other-targets (set (vals (dissoc assignments source-id)))]
    (if (and (nil? phase) (some #(= source-id (:id %)) heads)
             (or (= "" key) (and target (not (contains? other-targets target)))))
      (assoc db ::editor (-> state
                            (assoc :assignments (if target (assoc assignments source-id target)
                                                   (dissoc assignments source-id)))
                            (dissoc :result :error)))
      db)))

(defn inspect
  ([db offset span-offset token] (inspect db offset span-offset token nil))
  ([db offset span-offset token expected-basis]
   (when (ready? db)
     (let [{:keys [cue assignments] :as state} (editor db)]
       (query db state token :inspect
              (cond-> {:cue-id (:id cue) :target-layouts assignments :limit page-size
                       :offset offset :span-offset span-offset}
                expected-basis (assoc :expected-patch-basis expected-basis)))))))

(defn- concise-result [{:keys [default candidates reason rejected]}]
  (let [{:keys [report report-total]} (some #(when (= default (:id %)) %) candidates)]
    {:default default :reason reason :rejected (mapv #(select-keys % [:id :reason]) rejected)
     :total (or report-total (count report))
     :rows (mapv (fn [entry]
                   (assoc (select-keys entry [:source-id :target-layout-id :dmx-spans :span-offset :span-total])
                          :pixels (or (:target-total entry) (count (:target-ids entry))))) report)}))

(def ^:private reasons
  {:source-cue-not-found "That cue version could not be found in the source export."
   :source-effect-not-found "The effect version pinned by this cue is missing from the source export."
   :source-heads-required "This cue needs an explicit source-head selection."
   :source-heads-outside-patch "Some of this cue’s source heads are missing from the exported patch."
   :invalid-block-mapping "Assign a distinct target layout to each source head."
   :incompatible-pixel-layout "The assigned layout is not fully patched as RGB pixels."
   :unsupported-block-effect "The pinned effect uses a layer or live input outside this assignment preview."
   :unsupported-block-scope "The pinned cue and effect do not agree on the source heads."
   :blocks-need-explicit-rgb-outputs "The effect must target explicit source heads with RGB or dimmer outputs."
   :blocks-need-fixture-independent-outputs "The effect depends on source fixture positions or another fixture-specific input."})

(defn- reason-text [reason]
  (or (get reasons reason)
      (when reason (str (-> reason name (str/replace #"[-_]" " ") str/capitalize) "."))
      "No eligible assignment preview was returned."))

(defn failed [db token message]
  (if (current? db token)
    (update db ::editor (fn [{:keys [phase cue] :as state}]
                          (cond-> (assoc (dissoc state :result :target-patch) :phase nil :token nil :error message)
                            (and (= phase :cue) (nil? cue)) (dissoc :cue-key))))
    db))

(defn received [db token {:keys [source target result reason]}]
  (let [{:keys [phase span-source patch-at-request expected-basis] :as state} (editor db)
        summary (when result (assoc (concise-result result) :patch-basis (:patch-basis target)))
        row (when (= :spans phase) (some #(when (= span-source (:source-id %)) %) (:rows summary)))]
    (cond
      (not (current? db token)) db
      (not= (:owner state) (projection/identity-of target))
      (failed db token "The target show changed. Choose the source export again.")
      (or (and (#{:inspect :spans} phase) (not= patch-at-request (patch-basis db)))
          (and expected-basis (not= expected-basis (:patch-basis target))))
      (failed db token "The target patch changed. Inspect the assignments again.")
      reason (failed db token (reason-text reason))
      (and (= :spans phase) (nil? row)) (failed db token (reason-text (or (:reason summary) (some :reason (:rejected summary)))))
      :else
      (assoc db ::editor (cond-> (assoc state :phase nil :token nil :target target :target-patch patch-at-request)
                           (= phase :catalog) (assoc :cues (:cues source) :source-show (:show-id source)
                                                     :cue-total (:total source) :cue-offset (:offset source))
                           (#{:cue :inspect} phase) (assoc :cue (:cue source) :heads (:heads source)
                                                           :head-total (:total source) :head-offset (:offset source))
                           (= phase :inspect) (assoc :result summary :inspected-patch patch-at-request)
                           (= phase :spans) (update-in [:result :rows] #(mapv (fn [item] (if (= span-source (:source-id item)) row item)) %)))))))

(defn visible-result [db]
  (let [{:keys [result inspected-patch]} (editor db)]
    (when (= inspected-patch (patch-basis db)) result)))

(defn head-page [db offset token]
  (let [{:keys [cue phase head-total] :as state} (editor db)
        preview (visible-result db)]
    (when (and (online? db) cue (nil? phase) (<= 0 offset) (< offset head-total))
      (if (:default preview)
        (inspect db offset 0 token (:patch-basis preview))
        (query db state token :cue {:cue-id (:id cue) :limit page-size :offset offset})))))

(defn span-page [db source-id offset token]
  (let [{:keys [cue assignments head-offset] :as state} (editor db)
        preview (visible-result db)
        row (some #(when (= source-id (:source-id %)) %) (:rows preview))]
    (when (and (ready? db) row (<= 0 offset) (< offset (:span-total row 0)))
      (query db (assoc state :span-source source-id) token :spans
             (cond-> {:cue-id (:id cue) :target-layouts assignments :limit page-size
                      :offset head-offset :span-offset offset}
               (:patch-basis preview) (assoc :expected-patch-basis (:patch-basis preview)))))))

(rf/reg-fx ::read-file
  (fn [{:keys [file token]}]
    (if (> (.-size file) max-file-bytes)
      (rf/dispatch [::failed token "Choose a show export no larger than 16 MiB."])
      (-> (.text file)
          (.then #(rf/dispatch [::file-ready token %]))
          (.catch #(rf/dispatch [::failed token (events/error-message %)]))))))

(rf/reg-event-fx ::file
  (fn [{:keys [db]} [_ file]]
    (when (online? db)
      (let [token (str (random-uuid))]
        {:db (begin-file db (.-name file) token) ::read-file {:file file :token token}}))))

(rf/reg-event-fx ::file-ready (fn [{:keys [db]} [_ token source]] (file-ready db token source)))

(rf/reg-event-fx ::search (fn [{:keys [db]} [_ term offset]] (search-cues db term offset (str (random-uuid)))))

(rf/reg-event-fx ::cue (fn [{:keys [db]} [_ key]] (select-cue db key (str (random-uuid)))))

(rf/reg-event-fx ::inspect
  (fn [{:keys [db]} _]
    (inspect db (or (:head-offset (editor db)) 0) 0 (str (random-uuid)))))

(rf/reg-event-fx ::spans (fn [{:keys [db]} [_ source-id offset]] (span-page db source-id offset (str (random-uuid)))))

(rf/reg-event-db ::received (fn [db [_ token response]] (received db token response)))

(rf/reg-event-db ::failed (fn [db [_ token message]] (failed db token message)))

(rf/reg-event-db ::assign (fn [db [_ source-id key]] (assign db source-id key)))

(rf/reg-event-fx ::head-page (fn [{:keys [db]} [_ offset]] (head-page db offset (str (random-uuid)))))

(rf/reg-event-db ::close (fn [db _] (dissoc db ::editor)))

(defn- pager [page pages item pending? select!]
  (when (> pages 1)
    [:div.rig-translation-actions
     [:button.button {:data-icon "chevron-left" :type "button" :aria-label (str "Previous " item) :disabled (or pending? (zero? page))
                      :on-click #(select! (dec page))} "Previous"]
     [:span.muted (str (inc page) " of " pages)]
     [:button.button {:data-icon "chevron-right" :type "button" :aria-label (str "Next " item) :disabled (or pending? (= page (dec pages)))
                      :on-click #(select! (inc page))} "Next"]]))

(defn- span-details [{:keys [source-id dmx-spans span-total span-offset]} pending?]
  (r/with-let [open? (r/atom false)]
    [:details.rig-translation-spans {:on-toggle #(reset! open? (.. % -currentTarget -open))}
     [:summary (str "DMX spans (" (or span-total (count dmx-spans)) ")")]
     (when @open?
       [:<>
        [:ul (for [{:keys [universe start end]} dmx-spans]
               ^{:key [universe start end]}
               [:li (str "Universe " universe " · " (if (= start end) start (str start "–" end)))])]
        [pager (quot (or span-offset 0) page-size) (js/Math.ceil (/ (or span-total (count dmx-spans)) page-size))
         "DMX spans" pending? #(rf/dispatch [::spans source-id (* page-size %)])]])]))

(defn- assignment [head layouts layout-query assignments report pending?]
  (let [source-id (:id head)
        {:keys [items more?]} (choices layouts layout-query assignments source-id)
        assigned (get assignments source-id)
        laid-out? (some #(= assigned (:id %)) items)]
    [:li.rig-translation-assignment
     [:label [:span (label head)]
      [:select {:value (if laid-out? (pr-str assigned) "") :disabled pending?
                :on-change #(rf/dispatch-sync [::assign source-id (.. % -target -value)])}
       [:option {:value ""} "Select a target layout"]
       (for [layout items :let [key (pr-str (:id layout))]]
         ^{:key key} [:option {:value key} (layout-label layout)])]]
     (cond
       report [:div.rig-translation-destination
               [:span (str (pr-str (:target-layout-id report)) " · " (:pixels report) " pixels")]
               [span-details report pending?]]
       (and assigned (not laid-out?)) [:span.small {:role "alert"} "This layout is no longer installed."]
       more? [:span.small.muted "Filter layouts to find more."])]))

(defn- assignments-panel [db layout-query]
  (let [{:keys [heads assignments phase result head-total head-offset]} (editor db)
        layouts (target-layouts db)
        preview (visible-result db)
        reports (into {} (map (juxt :source-id identity)) (:rows preview))
        pages (js/Math.ceil (/ (or head-total 0) page-size))
        page (quot (or head-offset 0) page-size)]
    [:section.rig-translation-section {:aria-label "Head assignments"}
     (if (seq layouts)
       [:<>
        [:label.rig-translation-filter [:span "Filter target layouts"]
         [:input {:type "search" :value @layout-query :max-length 120
                  :on-change #(reset! layout-query (.. % -target -value))}]]
        [:ul.rig-translation-assignments
         (for [head heads]
           ^{:key (pr-str (:id head))}
           [assignment head layouts @layout-query assignments (get reports (:id head)) (boolean phase)])]
        [pager page pages "source heads" (boolean phase) #(rf/dispatch [::head-page (* page-size %)])]
        [:div.rig-translation-actions
         [:button.button.primary {:data-icon "scan-search" :type "button" :disabled (not (ready? db))
                                  :on-click #(rf/dispatch [::inspect])} "Inspect assignments"]
         [:span.small.muted (str (count assignments) " of " head-total " assigned")]]]
       [:p.small.muted "The target rig has no installed pixel layouts."])
     (cond
       (and result (nil? preview))
       [:p.small {:role "status"} "The target patch changed. Inspect the assignments again."]

       (:default preview)
       [:p.small {:role "status"} (str (:total preview) " mapped heads in the preview.")]

       preview
       [:p.small {:role "alert"} (reason-text (or (:reason preview) (some :reason (:rejected preview))))])]))

(defn- fields [db]
  (r/with-let [cue-query (r/atom "") layout-query (r/atom "")]
    (let [{:keys [filename source source-show cues cue-key cue-term cue-total cue-offset cue phase error]} (editor db)
          pending? (boolean phase)]
      [:div.rig-translation-fields
       [:p.small.muted "Inspect a saved cue’s head assignments and DMX spans on this rig."]
       [:div.rig-translation-actions
        [:label.button.rig-translation-upload "Choose source export"
         [:input {:type "file" :accept ".transit,.edn" :aria-label "Choose source export" :disabled (not (online? db))
                  :on-change (fn [event]
                               (when-let [file (aget (.. event -target -files) 0)]
                                 (reset! cue-query "")
                                 (reset! layout-query "")
                                 (rf/dispatch [::file file]))
                               (set! (.. event -target -value) ""))}]]
        (when filename [:span.rig-translation-filename filename])]
       (when (and source (some? cues))
         [:<>
          [:form.rig-translation-search
           {:on-submit (fn [event] (.preventDefault event) (rf/dispatch [::search @cue-query 0]))}
           [:label [:span "Find a cue"]
            [:input {:type "search" :max-length 120 :value @cue-query :disabled pending?
                     :on-change #(reset! cue-query (.. % -target -value))}]]
           [:button.button {:data-icon "search" :type "submit" :disabled (or pending? (not (online? db)))} "Find cues"]]
          (if (seq cues)
            [:label [:span "Pinned cue"]
             [:select {:value (or cue-key "") :disabled (or pending? (not (online? db)))
                       :on-change #(do (reset! layout-query "") (rf/dispatch-sync [::cue (.. % -target -value)]))}
              [:option {:value ""} "Select a cue version"]
              (for [entry cues :let [key (pr-str (:id entry))]]
                ^{:key key} [:option {:value key} (cue-label entry)])]]
            [:p.small.muted "No cues matched this export and search."])
          [pager (quot (or cue-offset 0) cue-page-size) (js/Math.ceil (/ (or cue-total 0) cue-page-size))
           "cues" pending? #(rf/dispatch [::search cue-term (* cue-page-size %)])]
          (when cue
            [:div.rig-translation-section
             [:p.small.muted (str (pr-str source-show) " · effect " (pr-str (:effect-id cue)) " v" (:effect-version cue))]
             [assignments-panel db layout-query]])])
       (when pending? [:p.small.muted {:role "status"} (case phase :file "Reading source export…"
                                                               :inspect "Inspecting assignments…"
                                                               :spans "Reading DMX spans…"
                                                               "Reading cue definitions…")])
       (when error [:p.small {:role "alert"} error])
       (when-not (online? db) [:p.small.muted "Connect to the target show to preview assignments."])])))

(defn panel []
  (r/with-let [open? (r/atom false)]
    [:details.panel.rig-translation
     {:on-toggle (fn [event]
                   (let [show? (.. event -currentTarget -open)]
                     (reset! open? show?)
                     (when-not show? (rf/dispatch [::close]))))}
     [:summary "Fixture translation preview"]
     (when @open? [db-slice/view panel-paths fields])]
    (finally (rf/dispatch [::close]))))

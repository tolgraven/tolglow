(ns tolglow.studio.zoom-preferences
  "Edit saved fixture fallback orders over Studio's typed show projection."
  (:require [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.rig.capability-rules :as rules]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.projection :as projection]))

(def default-order (get-in rules/table [:rows :zoom]))

(def ^:private fallback-labels {:zoom "Zoom" :aim "Aim" :density "Pixel density"})

(def ^:private layout-options
  [{:id (:path rules/layout-type-ids) :key "layout/path" :label "Pixel strip (path)" :layout? true}
   {:id (:grid rules/layout-type-ids) :key "layout/grid" :label "Pixel matrix (grid)" :layout? true}])

(def ^:private layout-ids (set (map :id layout-options)))

(def ^:private candidate-text
  {:preserve-degrees ["Preserve beam angle" "Match the source angle within the target’s zoom range."]
   :preserve-footprint ["Preserve beam footprint" "Eligible with measured zoom on both heads, known throws and a constant, reachable target aim."]
   :fixed-beam ["Keep the fixed beam" "Use the target’s fixed angle when it has no zoom channel."]
   :travel-to-level ["Travel to level" "Follow the sweep with dimmer levels on the static fixtures."]
   :travel-to-colour ["Travel to colour" "Sweep an authored gradient across the matched RGB fixtures."]
   :static ["Keep the role lit" "Use the cue’s steady colour and level."]
   :drop ["Drop the cue" "Omit the translated cue and leave other cues playing."]
   :blocks ["Fill pixel blocks" "Give each source fixture a block of target pixels."]
   :sample-point ["Sample pixel positions" "Use selected source pixels on individual target fixtures."]
   :extrude ["Extrude the strip" "Repeat the strip across each matrix row."]
   :sample-row ["Sample a matrix row" "Use one matrix row to drive the strip."]
   :unroll ["Unroll the strip" "Follow the strip across alternating matrix rows."]})

(def ^:private view-path [:server-projection :view])

(def ^:private panel-paths
  (into [[::editor] [:connection :connected?]]
        (map #(into view-path %))
        [[:runtime-id] [:show-id] [:epoch] [:settings rules/settings-scope]
         [:fixture-types] [:rig :fixtures]]))

(defn- view [db] (get-in db view-path))

(defn- owner [db] (projection/identity-of (view db)))

(defn- editor [db]
  (let [state (::editor db) identity (owner db)]
    (if (= identity (:identity state)) state {:identity identity :type-keys [nil nil] :attribute :zoom})))

(defn- saved-overrides [db]
  (get-in (view db) [:settings rules/settings-scope :overrides]))

(defn type-options [db]
  (let [attribute (:attribute (editor db))
        density? (= :density attribute)
        names (into {} (map (juxt :id :name)) (:fixture-types (view db)))
        archived (into #{}
                       (mapcat (fn [[pair rows]]
                                 (if (and (not density?) (contains? rows attribute))
                                   pair
                                   (remove layout-ids pair))))
                       (saved-overrides db))
        ids (into (into archived (keys names)) (map :fixture-type-id) (get-in (view db) [:rig :fixtures]))
        fixtures (into [] (comp (filter rules/fixture-type-id?)
                                (map (fn [id] {:id id :key (pr-str id)
                                               :label (if-let [label (get names id)]
                                                        (str label " · " (pr-str id))
                                                        (pr-str id))}))) ids)]
    (vec (sort-by (juxt :label :key) (cond-> fixtures density? (into layout-options))))))

(defn- option-for [options key]
  (some #(when (= key (:key %)) %) options))

(defn- compatible? [source target]
  (or (nil? source) (nil? target)
      (and (= (:layout? source) (:layout? target))
           (or (not (:layout? source)) (not= (:id source) (:id target))))))

(defn- awaiting-revision? [db]
  (when-let [request (:request (editor db))]
    (or (nil? (:revision request)) (< (:revision (view db) 0) (:revision request)))))

(rf/reg-sub ::awaiting-revision? (fn [db _] (awaiting-revision? db)))

(defn model
  ([db] (model db (awaiting-revision? db)))
  ([db pending?]
   (let [{:keys [identity attribute type-keys draft request error]} (editor db)
         options (type-options db)
         [source target :as selected] (mapv #(option-for options %) (or type-keys [nil nil]))
         pair (mapv :id selected)
         saved (if (= :density attribute)
                 (get-in (rules/settings (get-in (view db) [:settings rules/settings-scope])) [:overrides pair attribute])
                 (get-in (saved-overrides db) [pair attribute]))
         base-order (or saved (get-in rules/table [:rows attribute] default-order))
         draft (when-not (and request (not pending?)) draft)
         stale? (and draft (not= saved (:base draft)))
         order (if (and draft (not stale?)) (:order draft) base-order)]
     {:identity identity :attribute attribute :pair pair :options options
      :type-keys (mapv :key selected)
      :choices [(filterv #(compatible? % target) options) (filterv #(compatible? source %) options)]
      :ready? (and source target (compatible? source target))
      :order order :saved saved :dirty? (not= order base-order) :stale? stale?
      :pending? pending? :error error
      :online? (and (:runtime-id identity) (true? (get-in db [:connection :connected?])))})))

(defn select-attribute [db attribute]
  (let [{current :attribute :as state} (editor db)]
    (if (or (= attribute current) (not (contains? fallback-labels attribute)) (awaiting-revision? db))
      db
      (assoc db ::editor (-> state (assoc :attribute attribute) (dissoc :draft :error :request))))))

(defn select-type [db index key]
  (let [{:keys [choices type-keys pending?]} (model db)]
    (if (and (not pending?) (#{0 1} index)
             (or (= "" key) (option-for (nth choices index) key)))
      (assoc db ::editor (-> (editor db)
                            (assoc :type-keys (assoc type-keys index (not-empty key)))
                            (dissoc :draft :error :request)))
      db)))

(defn move [db candidate offset]
  (let [{:keys [order saved pending? ready?]} (model db)
        from (first (keep-indexed (fn [index id] (when (= id candidate) index)) order))
        to (when from (+ from offset))]
    (if (and ready? (not pending?) (#{-1 1} offset) to (<= 0 to (dec (count order))))
      (assoc db ::editor (-> (editor db)
                            (assoc :draft {:base saved :order (assoc order from (nth order to) to candidate)})
                            (dissoc :error :request)))
      db)))

(defn save [db action token]
  (let [{:keys [identity attribute pair order saved ready? pending? online? dirty?]} (model db)
        clear? (= :clear action)]
    (when (and online? ready? (not pending?) (if clear? saved (and (= :save action) dirty?)))
      {:db (assoc db ::editor (-> (editor db) (assoc :request {:token token}) (dissoc :error)))
       :studio/http {:path "/api/settings" :typed? true :raw-response? true
                     :body {:scope rules/settings-scope :values {:fixture-pair pair :attribute attribute
                                                                 :expected-order saved
                                                                 :order (when-not clear? order)}
                            :runtime-id (:runtime-id identity) :expected-epoch (:epoch identity)}
                     :on-success [::saved identity token]
                     :on-failure [::failed identity token]}})))

(defn receipt [db identity token revision error]
  (let [state (editor db)]
    (if (and (= identity (:identity state)) (= token (get-in state [:request :token])))
      (assoc db ::editor (if revision
                          (assoc-in state [:request :revision] revision)
                          (-> state (assoc :error error) (dissoc :request))))
      db)))

(rf/reg-event-db ::select (fn [db [_ index key]] (select-type db index key)))

(rf/reg-event-db ::select-attribute (fn [db [_ attribute]] (select-attribute db attribute)))

(rf/reg-event-db ::move (fn [db [_ candidate offset]] (move db candidate offset)))

(rf/reg-event-fx ::save (fn [{:keys [db]} [_ action]] (save db action (str (random-uuid)))))

(rf/reg-event-db ::saved
  (fn [db [_ identity token ack]]
    (receipt db identity token (:revision ack)
             (or (:message ack) "The show has not confirmed that edit. Check the current order before retrying."))))

(rf/reg-event-db ::failed (fn [db [_ identity token error]] (receipt db identity token nil error)))

(defn- type-picker [label index options selected pending?]
  [:label.zoom-preference-type
   [:span label]
   [:select {:value (or selected "") :disabled (or pending? (empty? options))
             :on-change #(rf/dispatch-sync [::select index (.. % -target -value)])}
    [:option {:value ""} "Select a fixture type"]
    (for [{:keys [key label]} options]
      ^{:key key} [:option {:value key} label])]])

(defn- order-list [attribute order pending?]
  [:ol.zoom-candidate-order {:aria-label (str (fallback-labels attribute) " candidate order")}
   (for [[index candidate] (map-indexed vector order)
         :let [[label description] (candidate-text candidate)]]
     ^{:key candidate}
     [:li {:data-candidate (name candidate)}
      [:div.zoom-candidate-text [:strong label] [:span.small.muted description]]
      [:div.zoom-candidate-moves
       [:button.button {:type "button" :aria-label (str "Move " label " earlier") :disabled (or pending? (zero? index))
                        :on-click #(rf/dispatch-sync [::move candidate -1])} "Up"]
       [:button.button {:type "button" :aria-label (str "Move " label " later") :disabled (or pending? (= index (dec (count order))))
                        :on-click #(rf/dispatch-sync [::move candidate 1])} "Down"]]])])

(defn- editor-fields [db]
  (let [pending? @(rf/subscribe [::awaiting-revision?])
        {:keys [attribute options choices type-keys ready? order online? saved dirty? stale? error]} (model db pending?)
        type-label (if (= :density attribute) " fixture type or pixel layout" " fixture type")]
    [:div.zoom-preference-fields
     [:p.small.muted "Translation tries the candidates in order and uses the first one eligible for the cue and fixtures."]
     [:label.zoom-preference-type
      [:span "Fallback attribute"]
      [:select {:value (name attribute) :disabled pending?
                :on-change #(rf/dispatch-sync [::select-attribute (keyword (.. % -target -value))])}
       (for [attribute [:zoom :aim :density]]
         ^{:key attribute} [:option {:value (name attribute)} (fallback-labels attribute)])]]
     [:div.zoom-preference-types
      [type-picker (str "Source" type-label) 0 (first choices) (first type-keys) pending?]
      [type-picker (str "Target" type-label) 1 (second choices) (second type-keys) pending?]]
     (if ready?
       [:<>
        [order-list attribute order pending?]
        [:div.zoom-preference-footer
         [:div.rig-editor-actions
          [:button.button.primary {:type "button" :disabled (or (not online?) pending? (not dirty?))
                                   :on-click #(rf/dispatch [::save :save])} "Save order"]
          [:button.button {:type "button" :disabled (or (not online?) pending? (not saved))
                           :on-click #(rf/dispatch [::save :clear])} "Restore default"]]
         (if error
           [:span.small {:role "alert"} error]
           [:span.small.muted {:role "status"}
            (cond
              (not online?) "Connect to the show to save."
              pending? "Waiting for the show to confirm…"
              stale? "The saved order changed. The current order is shown."
              dirty? "Unsaved order"
              saved "Custom order saved"
              :else "Using built-in order")])]]
       (when (empty? options)
         [:p.small.muted "Publish a fixture type in the library to start a preference."]))]))

(defn panel []
  (r/with-let [open? (r/atom false)]
    [:details.panel.zoom-preferences {:on-toggle #(reset! open? (.. % -currentTarget -open))}
     [:summary "Fixture fallback order"]
     (when @open? [db-slice/view panel-paths editor-fields])]))

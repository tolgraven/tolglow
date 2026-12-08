(ns tolglow.studio.run-signals
  "Arming and inspecting the next run's selected signals from Perform."
  (:require [clojure.string :as str]
            [tolglow.studio.ui.row :as row]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.events :as events]
            [tolglow.studio.numeric-display :as numeric]
            [tolglow.studio.visibility :as visibility]))

(def query [:run-signals/status])

(def sources [[:port "Routed signals"] [:event "Audio events"] [:control "Parameter moves"]])

(def active-phases #{:armed :launching :queued :recording :ending :ready :saving :save-failed})

(defn- show-identity [db] (select-keys (:show db) [:runtime-id :epoch]))

(defn- state [db]
  (let [identity (show-identity db)
        state (:run-signals db)]
    (if (= identity (:identity state)) state {:identity identity})))

(rf/reg-sub ::identity (fn [db _] (show-identity db)))

(rf/reg-sub ::panel
  (fn [db _]
    (assoc (state db) :session (:session db) :cues (get-in db [:show :cues])
           :connected? (get-in db [:connection :connected?]))))

(rf/reg-sub ::recordings-revision
  (fn [db _]
    (when (get-in db [:connection :connected?])
      (select-keys (state db) [:identity :last-saved-id]))))

(defn- summary-path [{:keys [recording-id track-id from]}]
  (str "/api/run-signals/summary?recording-id=" (js/encodeURIComponent recording-id)
       "&track-id=" (js/encodeURIComponent track-id) (when (some? from) (str "&from=" from))))

(defn- request-effects [db op params]
  (let [{:keys [identity requests] :as model} (state db)
        key (case op :recordings :recordings :summary :summary :capture)
        write? (#{:arm :finish :cancel} op)]
    (when (and (get-in db [:connection :connected?]) (:runtime-id identity) (some? (:epoch identity))
               (or (not (get requests key)) (#{:summary :recordings} op)))
      (let [token {:id (str (random-uuid)) :op op :identity identity}
            path (case op
                   :summary (summary-path params)
                   (str "/api/run-signals/" (name op)))]
        {:db (assoc db :run-signals
                    (cond-> (-> model (assoc-in [:requests key] token) (update :errors dissoc key))
                      (= :summary op) (dissoc :summary)))
         :studio/http (cond-> {:path path :raw-response? true
                              :on-success [::result key token] :on-failure [::failed key token]}
                        write? (assoc :body (merge identity params) :typed? true :timeout-ms 30000))}))))

(rf/reg-event-fx ::request
  (fn [{:keys [db]} [_ op params]] (request-effects db op params)))

(rf/reg-event-db ::result
  (fn [db [_ key token reply]]
    (let [model (state db)]
      (if (= token (get-in model [:requests key]))
        (let [model (update model :requests dissoc key)]
          (assoc db :run-signals
                 (case key
                   :recordings (assoc model :recordings (:recordings reply))
                   :summary (assoc model :summary reply)
                   model)))
        db))))

(rf/reg-event-db ::failed
  (fn [db [_ key token message]]
    (let [model (state db)]
      (if (= token (get-in model [:requests key]))
        (assoc db :run-signals (-> model (update :requests dissoc key) (assoc-in [:errors key] message)))
        db))))

(defn- saved-id [{:keys [phase id]}]
  (when (= :saved phase) id))

(rf/reg-event-fx ::capture
  (fn [{:keys [db]} [_ result]]
    (let [model (state db)
          {:keys [identity capture]} (:value result)]
      (cond
        (= (:identity model) identity)
        (let [id (saved-id capture)]
          {:db (assoc db :run-signals
                      (cond-> (-> model (assoc :capture capture) (dissoc :stream-error))
                        id (assoc :last-saved-id id)))})

        (:error result) {:db (assoc db :run-signals (assoc model :stream-error "Signal capture status is unavailable."))}
        :else {}))))

(defn- capture-label [{:keys [phase cue-name take-id message frames-dropped truncated?]} owned?]
  (case phase
    :armed (if owned? (str "Armed for the next launch of " cue-name " from this window.")
                (str "Another window armed capture for " cue-name "."))
    :launching (str "Waiting for " cue-name " to launch.")
    :queued (str cue-name " is queued. Recording starts when it fires.")
    :recording (str "Recording " cue-name " through the end of its run.")
    :ending (str "Finishing " cue-name "’s run record.")
    :ready (str "Ready to save · " take-id)
    :saving (str "Saving signals for " take-id "…")
    :save-failed (str "Could not save " take-id ". " message)
    :saved (str "Saved to " take-id (when truncated? (str " · Truncated (" frames-dropped " frames dropped)")))
    :cancelled message
    :failed (str "Capture failed. " message)
    nil))

(defn- request [op & [payload]] (rf/dispatch [::request op payload]))

(defn- inspector [{:keys [recordings capture summary requests errors]} connected?]
  (r/with-let [recording-choice (r/atom nil) track-choice (r/atom nil)]
    (let [default-id (if (= :saved (:phase capture)) (:id capture) (:id (first recordings)))
          recording (or (some #(when (= @recording-choice (:id %)) %) recordings)
                        (some #(when (= default-id (:id %)) %) recordings)
                        (first recordings))
          track (or (some #(when (= @track-choice (:id %)) %) (:tracks recording)) (first (:tracks recording)))
          selection {:recording-id (:id recording) :track-id (some-> (:id track) events/wire-id)}
          summary (when (and (= (:id recording) (:recording-id summary)) (= (:id track) (:track-id summary))) summary)
          cells (:cells summary)
          first-shown (:beat (first cells))
          last-shown (:beat (last cells))]
      [:div.run-signal-inspector
       (when-let [error (:recordings errors)] [:p.small {:role "alert"} error])
       (if (seq recordings)
         [:<>
          [:div.run-signal-fields
           [:label [:span "Recording"]
            [:select {:aria-label "Recording" :value (or (:id recording) "")
                      :on-change #(do (reset! recording-choice (.. % -target -value)) (reset! track-choice nil))}
             (for [{:keys [id attached-to]} recordings]
               ^{:key id} [:option {:value id} (or (:take-id attached-to) id)])]]
           (when track
             [:label [:span "Track"]
              [:select {:aria-label "Track" :value (events/wire-id (:id track))
                        :on-change (fn [event]
                                     (let [value (.. event -target -value)]
                                       (reset! track-choice (some #(when (= value (events/wire-id (:id %))) (:id %)) (:tracks recording)))))}
               (for [{:keys [id]} (:tracks recording)] ^{:key id} [:option {:value (events/wire-id id)} (events/wire-id id)])]])]
          (when recording [:p.small.muted (str "Recording ID " (:id recording) " · " (:frames recording) " frames"
                                              (when (:truncated? recording) " · Truncated"))])
          (if track
            [:div.button-row
             [:button {:data-icon "scan-search" :type "button" :disabled (or (not connected?) (:summary requests))
                       :on-click #(request :summary selection)} "Inspect track"]
             [:span.small.muted (str (:rows track) " rows · " (events/wire-id (:unit track))
                                    (when (pos? (:dropped track)) (str " · " (:dropped track) " dropped")))]]
            [:p.small.muted "No selected signals were observed in this run."])]
         [:p.small.muted (if (:recordings requests) "Loading saved signals…" "No saved signal recordings.")])
       (when-let [error (:summary errors)] [:p.small {:role "alert"} error])
       (when summary
         (if (seq cells)
           [:<>
            [:table.run-signal-beats
             [:caption "Per-beat summary"]
             [:thead [:tr [:th {:scope "col"} "Beat"] [:th {:scope "col"} "Level"] [:th {:scope "col"} "Peak"] [:th {:scope "col"} "Onset"]]]
             [:tbody
              (for [{:keys [beat level peak onset?]} cells]
                ^{:key beat} [:tr [:th {:scope "row"} (numeric/number-label beat)]
                              [:td (if (some? level) (numeric/number-label level) "—")]
                              [:td (if (some? peak) (numeric/number-label peak) "—")]
                              [:td (if onset? "Yes" "—")]])]]
            [:div.button-row
             [:button {:data-icon "chevron-left" :type "button" :disabled (or (not connected?) (<= first-shown (:first-beat summary)))
                       :on-click #(request :summary (assoc selection :from (- first-shown 16)))} "Earlier beats"]
             [:button {:data-icon "chevron-right" :type "button" :disabled (or (not connected?) (> (inc last-shown) (:last-beat summary)))
                       :on-click #(request :summary (assoc selection :from (inc last-shown)))} "Later beats"]]]
           [:p.small.muted "This track has no rows."]))])))

(defn- capture-feed
  "The ordinary cue launch uses this arm token even while the panel is offscreen."
  []
  (r/with-let [feed (r/track! (fn []
                               (let [identity @(rf/subscribe [::identity])
                                     result @(rf/subscribe [:studio/remote-result query :fresh])]
                                 (when (or (= identity (get-in result [:value :identity])) (:error result))
                                   (rf/dispatch [::capture result])))))]
    nil
    (finally (r/dispose! feed))))

(defn- recordings-feed []
  (r/with-let [feed (r/track! (fn []
                               (when @(rf/subscribe [::recordings-revision])
                                 (request :recordings))))]
    nil
    (finally (r/dispose! feed))))

(defn panel [performing?]
  (r/with-let [inspect? (r/atom false) cue-choice (r/atom nil)
               source-choice (r/atom (into #{} (map first) sources))]
    (let [{:keys [capture cues session connected? requests errors stream-error] :as model} @(rf/subscribe [::panel])
          {:keys [phase id]} capture
          active? (active-phases phase)
          blocking? (#{:arm :finish :cancel} (get-in requests [:capture :op]))
          action? (and connected? (not blocking?))
          cue (or (some #(when (= @cue-choice (events/wire-id (:id %))) %) cues) (first cues))]
      [row/row {:id "perform/signal-recording" :title "Signal recording" :body-class "run-signal-panel"
                :status (cond (or (:capture errors) stream-error) :error active? :active :else :faint)
                ;; The row line is one clipped line: it names the phase,
                ;; the body carries the whole sentence.
                :values [["" (if phase (str/replace (name phase) "-" " ") "not armed")]]}
       (when performing? [capture-feed])
       [:div.run-signal-body
          (when-let [label (capture-label capture (= session (:session-id capture)))]
            [:p.small {:role "status"} label])
          (when (or (:capture errors) stream-error) [:p.small {:role "alert"} (or (:capture errors) stream-error)])
          (when-not active?
            [:<>
             [:div.run-signal-fields
              [:label [:span "Cue"]
               [:select {:aria-label "Cue" :value (if cue (events/wire-id (:id cue)) "") :on-change #(reset! cue-choice (.. % -target -value))}
                (for [{:keys [id name]} cues] ^{:key id} [:option {:value (events/wire-id id)} (or name (events/wire-id id))])]]]
             [:fieldset.run-signal-sources
              [:legend "Signals to capture"]
              (doall
               (for [[source label] sources]
                 ^{:key source} [:label [:input {:type "checkbox" :checked (contains? @source-choice source)
                                                 :on-change #(swap! source-choice (if (.. % -target -checked) conj disj) source)}]
                                  label]))]])
          [:div.button-row
           (when-not active?
             [:button {:data-icon "zap" :type "button" :disabled (or (not action?) (nil? cue) (empty? @source-choice))
                       :on-click #(request :arm {:cue-id (:id cue) :sources @source-choice :session-id session})}
              "Arm next launch"])
           (when (#{:ready :save-failed} phase)
             [:button {:data-icon "save" :type "button" :disabled (not action?) :on-click #(request :finish {:id id})} "Save recording"])
           (when (and active? (not= :saving phase))
             [:button {:data-icon "x" :type "button" :disabled (not action?) :on-click #(request :cancel {:id id})} "Cancel capture"])
           [:button {:type "button" :aria-expanded @inspect? :disabled (and (not connected?) (not @inspect?))
                     :on-click #(swap! inspect? not)} "Saved recordings"]
           (when @inspect? [:button {:data-icon "refresh-cw" :type "button" :disabled (or (not connected?) (:recordings requests))
                                    :on-click #(request :recordings)} "Refresh recordings"])]
          (when @inspect?
            [visibility/watch-visibility
             (fn [in-view?]
               [:<>
                (when (and performing? in-view?) [recordings-feed])
                [inspector model connected?]])])]])))

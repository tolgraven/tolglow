(ns tolglow.studio.agent-observation
  (:require [goog.crypt :as crypt]
            [goog.crypt.Sha256]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.events :as events]
            [tolglow.studio.projection :as projection]))

(def ^:private state-path [:debug :observation])

(def ^:private profiles ["tick" "compact" "full"])

(def ^:private envelope-fields
  #{"schema" "kind" "profile" "token" "base" "digest" "id" "wake"})

(defn- owner [db] (projection/identity-of (:show db)))

(defn- active-state [db]
  (when (= :observation (get-in db [:debug :tab]))
    (when-let [state (get-in db state-path)]
      (if (= (owner db) (:owner state))
        state
        (assoc (select-keys state [:session :profile]) :owner (owner db))))))

(rf/reg-event-db ::open
  (fn [db [_ session]]
    (if (= :observation (get-in db [:debug :tab]))
      (assoc-in db state-path {:session session :profile "compact" :owner (owner db)})
      db)))

(rf/reg-event-db ::close
  (fn [db [_ session]]
    (if (= session (get-in db (conj state-path :session)))
      (update db :debug dissoc :observation)
      db)))

(rf/reg-event-db ::profile
  (fn [db [_ profile]]
    (let [{:keys [pending] :as state} (active-state db)]
      (if (and state (nil? pending) (some #{profile} profiles) (not= profile (:profile state)))
        (assoc-in db state-path (assoc (select-keys state [:session :owner]) :profile profile))
        db))))

(rf/reg-event-fx ::read
  (fn [{:keys [db]} [_ kind request-id]]
    (let [{:keys [owner session profile pending snapshot delta] :as state} (active-state db)
          base (when (= kind :delta) (:token (or delta snapshot)))]
      (when (and session (:runtime-id owner) (nil? pending) (or (= kind :snapshot) base))
        (let [params (js/URLSearchParams. (clj->js (cond-> {:session session :profile profile}
                                                    base (assoc :base base))))]
          {:db (assoc-in db state-path (-> state
                                           (assoc :pending {:request-id request-id :base base})
                                           (dissoc :error)))
           :studio/http {:path (str "/api/agent/observation?" (.toString params))
                         :json-text? true
                         :on-success [::received session request-id]
                         :on-failure [::failed session request-id]}})))))

(defn- pending-state [db session request-id]
  (let [state (active-state db)]
    (when (and (= session (:session state)) (= request-id (get-in state [:pending :request-id])))
      state)))

(defn- observation-id [id]
  ;; Match the server's observation ID without exposing the raw show name on its wire.
  (let [text (events/wire-id id)]
    (if (re-matches #"[A-Za-z0-9][A-Za-z0-9_.:/+-]{0,63}" text)
      text
      (let [digest (goog.crypt.Sha256.)]
        (.update digest (crypt/stringToUtf8ByteArray text))
        (str "~" (subs (crypt/byteArrayToHex (.digest digest)) 0 12))))))

(defn- envelope [text profile {:keys [runtime-id show-id epoch]} base]
  (try
    (let [document (js/JSON.parse text)
          field #(aget document %)
          kind (field "kind")
          changes (field "changes")
          token (field "token")
          identity (field "id")]
      (when (and (= "tolglow-agent-obs/1" (field "schema"))
                 (= profile (field "profile"))
                 (= epoch (some-> identity (aget "epoch")))
                 (= runtime-id (aget identity "runtime"))
                 (= (observation-id show-id) (aget identity "show"))
                 (string? token)
                 (or (= "snapshot" kind)
                     (and (= "delta" kind) base (= base (field "base")) (array? changes))))
        {:kind kind :token token :base (field "base") :digest (field "digest")
         :frame (aget identity "frame")
         :wake (vec (field "wake"))
         :changes (when changes (alength changes))
         :fields (into [] (remove envelope-fields) (js/Object.keys document))
         :text text}))
    (catch :default _ nil)))

(rf/reg-event-db ::received
  (fn [db [_ session request-id text]]
    (if-let [{:keys [owner profile pending] :as state} (pending-state db session request-id)]
      (let [state (dissoc state :pending)]
        (assoc-in db state-path
                  (if-let [result (envelope text profile owner (:base pending))]
                    (if (= "snapshot" (:kind result))
                      (-> state (assoc :snapshot result :section "clock") (dissoc :delta))
                      (assoc state :delta result))
                    (assoc state :error "The server returned an unexpected observation."))))
      db)))

(rf/reg-event-db ::failed
  (fn [db [_ session request-id message]]
    (if-let [state (pending-state db session request-id)]
      (assoc-in db state-path (assoc (dissoc state :pending) :error message))
      db)))

(rf/reg-event-db ::section
  (fn [db [_ section]]
    (let [{:keys [snapshot] :as state} (active-state db)]
      (if (and snapshot (or (= "" section) (some #{section} (:fields snapshot))))
        (assoc-in db state-path (assoc state :section section))
        db))))

(rf/reg-sub ::state (fn [db _] (active-state db)))

(defn- pretty-json [{:keys [text]} section]
  (let [document (js/JSON.parse text)]
    (js/JSON.stringify (if (seq section) (aget document section) document) nil 2)))

(defn- receipt [{:keys [frame token base digest wake]}]
  [:dl
   (for [[label value] [["Frame" frame] ["Token" token] ["Base" base] ["Digest" digest]]
         :when (some? value)]
     ^{:key label} [:div [:dt label] [:dd [:code value]]])
   [:div.debug-observation-wake
    [:dt "Wake"]
    [:dd (if (seq wake)
           (for [reason wake] ^{:key reason} [:code reason])
           "None")]]])

(defn- snapshot-view [snapshot section]
  [:section.debug-inspector {:aria-label "Snapshot"}
   [:h2 "Snapshot"]
   (if snapshot
     [:<>
      [receipt snapshot]
      [:label "Snapshot section"
       [:select {:value (or section "")
                 :on-change #(rf/dispatch [::section (.. % -target -value)])}
        [:option {:value ""} "Whole snapshot"]
        (for [field (:fields snapshot)]
          ^{:key field} [:option {:value field} field])]]
      [:pre {:aria-label "Snapshot JSON" :tab-index 0} (pretty-json snapshot section)]]
     [:p.debug-empty "Read a snapshot of the current committed frame."])])

(defn- delta-view [delta]
  [:section.debug-inspector {:aria-label "Latest delta"}
   [:h2 "Latest delta"]
   (if delta
     [:<>
      [receipt delta]
      [:p.debug-count (:changes delta) (if (= 1 (:changes delta)) " change" " changes")]
      [:pre {:aria-label "Delta JSON" :tab-index 0} (pretty-json delta nil)]]
     [:p.debug-empty "Read a delta after a snapshot to inspect the changes."])])

(defn panel []
  (r/with-let [session (str "studio-debug-" (random-uuid))
               _ (rf/dispatch [::open session])]
    (let [{:keys [owner profile pending snapshot delta section error]} @(rf/subscribe [::state])
          enabled? (and (:runtime-id owner) (nil? pending))]
      [:section.debug-observation {:aria-label "Agent observation"}
       [:div.debug-observation-tools
        [:label "Profile"
         [:select {:value (or profile "compact") :disabled (boolean pending)
                   :on-change #(rf/dispatch [::profile (.. % -target -value)])}
          (for [profile profiles] ^{:key profile} [:option {:value profile} profile])]]
        [:button.button {:type "button" :disabled (not enabled?)
                         :on-click #(rf/dispatch [::read :snapshot (random-uuid)])}
         "Read snapshot"]
        [:button.button {:type "button" :disabled (not (and enabled? snapshot))
                         :on-click #(rf/dispatch [::read :delta (random-uuid)])}
         "Read delta"]]
       [:div.debug-observation-status
        [:span "Manual reads"]
        [:code "tolglow-agent-obs/1"]
        [:small "Session " [:code session]]
        [:span {:role "status"} (cond pending "Reading committed state…" error error)]]
       [:div.debug-observation-results
        [snapshot-view snapshot section]
        [delta-view delta]]])
    (finally (rf/dispatch [::close session]))))

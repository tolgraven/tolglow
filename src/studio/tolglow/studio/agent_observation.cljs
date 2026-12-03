(ns tolglow.studio.agent-observation
  (:require [clojure.string :as str]
            [goog.crypt :as crypt]
            [goog.crypt.Sha256]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.events :as events]
            [tolglow.studio.projection :as projection]))

(def ^:private state-path [:debug :observation])

(def ^:private profiles ["tick" "compact" "full"])

(def ^:private envelope-fields
  #{"schema" "kind" "profile" "token" "base" "digest" "id" "wake"})

(defonce ^:private stream (atom nil))

(defn- stop-stream! [session]
  (let [{:keys [socket retry] :as current} @stream]
    (when (= session (:session current))
      (reset! stream nil)
      (js/clearTimeout retry)
      (when socket
        (set! (.-onmessage socket) nil)
        (set! (.-onclose socket) nil)
        (.close socket 1000 "Leaving observation stream")))))

(defn- stream-current? [session generation]
  (let [current @stream]
    (and (= session (:session current)) (= generation (:generation current)))))

(rf/reg-fx ::connect
  (fn [{:keys [session generation profile base]}]
    (when-let [previous (:session @stream)] (stop-stream! previous))
    (let [url (js/URL. "/api/agent/observation/stream" (.-href js/location))
          params (.-searchParams url)
          closed! #(when (stream-current? session generation)
                     (rf/dispatch-sync [::stream-closed session generation]))]
      (set! (.-protocol url) (if (= "https:" (.-protocol url)) "wss:" "ws:"))
      (.set params "session" session)
      (.set params "profile" profile)
      (when base (.set params "base" base))
      (reset! stream {:session session :generation generation})
      (try
        (let [socket (js/WebSocket. (.-href url))]
          (swap! stream assoc :socket socket)
          (set! (.-onmessage socket)
                #(when (stream-current? session generation)
                   (rf/dispatch-sync [::stream-envelope session generation (.-data %)])))
          (set! (.-onclose socket) closed!))
        (catch :default _ (swap! stream assoc :retry (js/setTimeout closed! 0)))))))

(rf/reg-fx ::disconnect stop-stream!)

(rf/reg-fx ::retry
  (fn [[session generation attempt]]
    (stop-stream! session)
    (reset! stream {:session session
                    :retry (js/setTimeout #(rf/dispatch-sync [::reconnect session generation])
                                          (min 5000 (* 250 (js/Math.pow 2 attempt))))})))

(rf/reg-fx ::ack
  (fn [[session generation token]]
    (let [socket (:socket @stream)]
      (when (and (stream-current? session generation) socket (= 1 (.-readyState socket)))
        (try (.send socket (js/JSON.stringify (clj->js {:op "ack" :token token})))
             (catch :default _ (.close socket 4000 "Observation acknowledgement failed")))))))

(defn- owner [db] (projection/identity-of (:show db)))

(defn- active-state [db]
  (when (= :observation (get-in db [:debug :tab]))
    (when-let [state (get-in db state-path)]
      (if (= (owner db) (:owner state))
        state
        (-> state
            (dissoc :snapshot :delta :section :pending :error :preview :preview-request :preview-error)
            (assoc :owner (owner db)))))))

(defn- latest-token [{:keys [delta snapshot]}] (:token (or delta snapshot)))

(defn- connect-stream [db {:keys [session profile hidden? follow?] :as state}]
  (if (and follow? (not hidden?))
    (let [state (-> state (assoc :stream-status :connecting) (update :generation (fnil inc 0)))]
      {:db (assoc-in db state-path state)
       ::connect {:session session :generation (:generation state) :profile profile
                  :base (latest-token state)}})
    {:db (assoc-in db state-path state)}))

(rf/reg-event-db ::open
  (fn [db [_ session hidden?]]
    (if (= :observation (get-in db [:debug :tab]))
      (assoc-in db state-path {:session session :profile "compact" :owner (owner db) :hidden? hidden?})
      db)))

(rf/reg-event-fx ::close
  (fn [{:keys [db]} [_ session]]
    (if (= session (get-in db (conj state-path :session)))
      {:db (update db :debug dissoc :observation) ::disconnect session}
      {:db db})))

(rf/reg-event-fx ::profile
  (fn [{:keys [db]} [_ profile]]
    (let [{:keys [pending] :as state} (active-state db)]
      (if (and state (nil? pending) (some #{profile} profiles) (not= profile (:profile state)))
        (connect-stream db (-> state
                               (dissoc :snapshot :delta :section :error :attempt)
                               (assoc :profile profile)))
        {:db db}))))

(rf/reg-event-fx ::follow
  (fn [{:keys [db]} [_ session]]
    (let [{:keys [owner pending follow? hidden?] :as state} (active-state db)]
      (when (= session (:session state))
        (if follow?
          {:db (assoc-in db state-path (assoc state :follow? false :stream-status :paused))
           ::disconnect session}
          (when (and (:runtime-id owner) (nil? pending))
            (connect-stream db (-> state (dissoc :error :attempt)
                                   (assoc :follow? true :stream-status (when hidden? :hidden))))))))))

(rf/reg-event-fx ::visibility
  (fn [{:keys [db]} [_ session hidden?]]
    (let [state (active-state db)]
      (when (and (= session (:session state)) (not= (boolean (:hidden? state)) hidden?))
        (let [state (assoc state :hidden? hidden?)]
          (if (and hidden? (:follow? state))
            {:db (assoc-in db state-path (assoc state :stream-status :hidden)) ::disconnect session}
            (connect-stream db state)))))))

(defn- live-state [db session generation]
  (let [state (active-state db)]
    (when (and (:follow? state) (not (:hidden? state))
               (= session (:session state)) (= generation (:generation state)))
      state)))

(defn- retry-stream [db {:keys [session generation attempt] :or {attempt 0} :as state}]
  {:db (assoc-in db state-path (assoc state :stream-status :reconnecting :attempt (min 5 (inc attempt))))
   ::retry [session generation attempt]})

(rf/reg-event-fx ::stream-closed
  (fn [{:keys [db]} [_ session generation]]
    (when-let [state (live-state db session generation)]
      (when (not= :reconnecting (:stream-status state)) (retry-stream db state)))))

(rf/reg-event-fx ::reconnect
  (fn [{:keys [db]} [_ session generation]]
    (when-let [state (live-state db session generation)]
      (when (= :reconnecting (:stream-status state)) (connect-stream db state)))))

(rf/reg-event-fx ::read
  (fn [{:keys [db]} [_ kind request-id]]
    (let [{:keys [owner session profile pending follow?] :as state} (active-state db)
          base (when (= kind :delta) (latest-token state))]
      (when (and session (:runtime-id owner) (nil? pending) (not follow?) (or (= kind :snapshot) base))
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
                 (string? token) (re-matches #"[A-Za-z0-9-]{1,64}" token)
                 (or (= "snapshot" kind)
                     (and (= "delta" kind) base (= base (field "base")) (array? changes))))
        {:kind kind :token token :base (field "base") :digest (field "digest")
         :frame (aget identity "frame")
         :wake (vec (field "wake"))
         :changes (when changes (alength changes))
         :fields (into [] (remove envelope-fields) (js/Object.keys document))
         :text text}))
    (catch :default _ nil)))

(defn- install-envelope [state result]
  (if (= "snapshot" (:kind result))
    (-> state (assoc :snapshot result :section "clock") (dissoc :delta))
    (assoc state :delta result)))

(rf/reg-event-fx ::stream-envelope
  (fn [{:keys [db]} [_ session generation text]]
    (when-let [{:keys [owner profile] :as state} (live-state db session generation)]
      (when (not= :reconnecting (:stream-status state))
        (if-let [result (envelope text profile owner (latest-token state))]
          {:db (assoc-in db state-path (-> state (install-envelope result)
                                           (assoc :stream-status :following :attempt 0)))
           ::ack [session generation (:token result)]}
          (retry-stream db state))))))

(rf/reg-event-db ::received
  (fn [db [_ session request-id text]]
    (if-let [{:keys [owner profile pending] :as state} (pending-state db session request-id)]
      (let [state (dissoc state :pending)]
        (assoc-in db state-path
                  (if-let [result (envelope text profile owner (:base pending))]
                    (install-envelope state result)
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

(rf/reg-event-fx ::preview
  (fn [{:keys [db]} [_ request-id cue-id bars]]
    (let [{:keys [owner session preview-request] :as state} (active-state db)]
      (when (and (:runtime-id owner) (nil? preview-request))
        {:db (assoc-in db state-path (-> state
                                        (assoc :preview-request request-id)
                                        (dissoc :preview :preview-error)))
         :studio/http {:path "/api/agent/observation/preview"
                       :body {:runtime-id (:runtime-id owner) :expected-epoch (:epoch owner)
                              :cue-id cue-id :offsets (if (pos? bars) [{:bars bars}] [])}
                       :raw-response? true
                       :on-success [::preview-result session request-id]
                       :on-failure [::preview-result session request-id]}}))))

(rf/reg-event-db ::preview-result
  (fn [db [_ session request-id result]]
    (let [{:keys [owner preview-request] :as state} (active-state db)
          id (get result "id")]
      (if (and (= session (:session state)) (= request-id preview-request))
        (assoc-in db state-path
                  (merge (dissoc state :preview-request)
                         (cond
                           (string? result) {:preview-error result}
                           (and (= "tolglow-look-preview/1" (get result "schema"))
                                (= (:runtime-id owner) (get id "runtime"))
                                (= (:epoch owner) (get id "epoch"))
                                (= (observation-id (:show-id owner)) (get id "show"))) {:preview result}
                           :else {:preview-error "The server returned an unexpected look preview."})))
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

(defn- preview-view [{:keys [owner preview preview-request preview-error]}]
  (r/with-let [cue (r/atom "") bars (r/atom "1")]
    (let [offset (if (str/blank? @bars) js/NaN (js/Number @bars))
          ready? (and (:runtime-id owner) (not preview-request) (not (str/blank? @cue))
                      (js/Number.isFinite offset) (<= 0 offset))
          changes (get preview "changes")]
      [:section.debug-inspector {:aria-label "Candidate look"}
       [:h2 "Candidate look"]
       [:form.debug-observation-tools
        {:on-submit (fn [event]
                      (.preventDefault event)
                      (when ready? (rf/dispatch [::preview (random-uuid) (str/trim @cue) offset])))}
        [:label "Cue ID"
         [:input {:value @cue :max-length 256 :required true :on-change #(reset! cue (.. % -target -value))}]]
        [:label "Bars ahead"
         [:input {:type "number" :min 0 :step "any" :value @bars :required true
                  :on-change #(reset! bars (.. % -target -value))}]]
        [:button.button {:type "submit" :disabled (not ready?)} "Preview cue"]]
       (cond
         preview-request [:p {:role "status"} "Measuring candidate…"]
         preview-error [:p {:role "status"} preview-error]
         (= "unavailable" (get preview "status")) [:p {:role "status"} "Preview unavailable · " (get preview "reason")]
         (some? changes)
         [:<>
          [:p.debug-count "Baseline frame " (get-in preview ["id" "frame"]) " · Look v" (get preview "v")
           " · " (count changes) (if (= 1 (count changes)) " change" " changes")]
          [:pre {:aria-label "Candidate look changes" :tab-index 0}
           (js/JSON.stringify (clj->js changes) nil 2)]
          [:details
           [:summary "Measured looks"]
           [:pre {:aria-label "Measured looks JSON" :tab-index 0}
            (js/JSON.stringify (clj->js (select-keys preview ["baseline" "candidate"])) nil 2)]]])])))

(defn- watch-page! [session]
  (let [page-active? (volatile! true)
        visibility! #(rf/dispatch-sync [::visibility session (or (not @page-active?) (.-hidden js/document))])
        hide! #(do (vreset! page-active? false) (visibility!))
        show! #(do (vreset! page-active? true) (visibility!))]
    (.addEventListener js/document "visibilitychange" visibility!)
    (.addEventListener js/window "pagehide" hide!)
    (.addEventListener js/window "pageshow" show!)
    (fn []
      (.removeEventListener js/document "visibilitychange" visibility!)
      (.removeEventListener js/window "pagehide" hide!)
      (.removeEventListener js/window "pageshow" show!)
      (stop-stream! session))))

(defn panel []
  (r/with-let [session (str "studio-debug-" (random-uuid))
               _ (rf/dispatch [::open session (.-hidden js/document)])
               unwatch! (watch-page! session)]
    (let [{:keys [owner profile pending snapshot delta section error follow? stream-status] :as state} @(rf/subscribe [::state])
          available? (and (:runtime-id owner) (nil? pending))
          manual? (and available? (not follow?))]
      [:section.debug-observation {:aria-label "Agent observation"}
       [:div.debug-observation-tools
        [:label "Profile"
         [:select {:value (or profile "compact") :disabled (boolean pending)
                   :on-change #(rf/dispatch-sync [::profile (.. % -target -value)])}
          (for [profile profiles] ^{:key profile} [:option {:value profile} profile])]]
        [:button.button {:type "button" :disabled (not manual?)
                         :on-click #(rf/dispatch [::read :snapshot (random-uuid)])}
         "Read snapshot"]
        [:button.button {:type "button" :disabled (not (and manual? snapshot))
                         :on-click #(rf/dispatch [::read :delta (random-uuid)])}
         "Read delta"]
        [:button.button {:type "button" :disabled (not (or follow? available?))
                         :on-click #(rf/dispatch-sync [::follow session])}
         (if follow? "Pause" "Follow live")]]
       [:div.debug-observation-status
        [:code "tolglow-agent-obs/1"]
        [:small "Session " [:code session]]
        [:span {:role "status"}
         (cond
           pending "Reading committed state…"
           error error
           :else (case stream-status
                   :connecting "Connecting to live observations…"
                   :following "Following live"
                   :reconnecting "Reconnecting to live observations…"
                   :hidden "Live observations suspended while hidden"
                   :paused "Paused"
                   "Manual reads"))]]
       [:div.debug-observation-results
        [snapshot-view snapshot section]
        [delta-view delta]]
       [preview-view state]])
    (finally (unwatch!) (rf/dispatch [::close session]))))

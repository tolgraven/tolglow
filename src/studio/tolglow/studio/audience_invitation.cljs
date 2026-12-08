(ns tolglow.studio.audience-invitation
  (:require [clojure.string :as str]
            [tolglow.studio.show-window :as show-window]
            [re-frame.core :as rf]
            [tolglow.studio.events :as events]
            [tolglow.studio.ui.row :as row]))

(defn- session [db]
  [(get-in db [:show :runtime-id]) (get-in db [:show :epoch])])

(defn view-model [remote form]
  (let [sources (set (:sources remote))
        selected (:device-id form)]
    (if (:id remote)
      (merge remote (select-keys form [:pending? :error]))
      (merge {:stage-name "Dance floor" :origin ""} remote form
             {:device-id (cond (sources selected) selected
                               (sources "audience") "audience"
                               :else (first (:sources remote)))}))))

(defn- state [db]
  (view-model (get-in db [:show :connection-status :stage-invitation])
              (get-in db [:connections :stage-form])))

(rf/reg-sub ::remote (fn [db _] (get-in db [:show :connection-status :stage-invitation])))
(rf/reg-sub ::form (fn [db _] (get-in db [:connections :stage-form])))
(rf/reg-sub ::state :<- [::remote] :<- [::form] (fn [[remote form] _] (view-model remote form)))
(rf/reg-event-db ::edit
  (fn [db [_ field value]] (assoc-in db [:connections :stage-form field] value)))

(rf/reg-event-fx ::operate
  (fn [{:keys [db]} [_ op]]
    (let [stage (state db)
          body (if (= op :start) (select-keys stage [:device-id :stage-name :origin]) {:stage-id (:id stage)})]
      {:db (update-in db [:connections :stage-form] #(-> % (dissoc :error) (assoc :pending? true)))
       :studio/http {:path (str "/api/sensors/stage/" (name op)) :body body
                     :on-success [::complete (session db)] :on-failure [::failed (session db)]}})))

(rf/reg-event-db ::complete
  (fn [db [_ expected _]]
    (if (= expected (session db)) (update-in db [:connections :stage-form] dissoc :pending?) db)))
(rf/reg-event-db ::failed
  (fn [db [_ expected error]]
    (if (= expected (session db))
      (update-in db [:connections :stage-form] #(-> % (dissoc :pending?) (assoc :error (events/error-message error))))
      db)))

(def phase-label {"idle" "Closed" "starting" "Starting" "discoverable" "Discoverable"
                  "bluetooth-unavailable" "Bluetooth unavailable" "advertising-failed" "Advertising failed"
                  "exited" "Bridge exited"})

(defn- edit [field event]
  (rf/dispatch-sync [::edit field (.. event -target -value)]))

(defn- setup [{:keys [stage-name origin device-id sources receiver? pending?]}]
  [:div
   [:div.connection-fields
    [:label "Stage name" [:input {:value stage-name :max-length 48 :on-change #(edit :stage-name %)}]]
    [:label "Invocation origin" [:input {:type "url" :value origin :placeholder "https://lights.example.org"
                                         :on-change #(edit :origin %)}]]
    [:label "Enrolled sensor"
     [:select {:value (or device-id "") :on-change #(edit :device-id %)}
      (when (empty? sources) [:option {:value ""} "Pair a sensor"])
      (for [id sources] ^{:key id} [:option {:value id} id])]]]
   (when-not receiver? [:p.small "Start an OSC receiver on loopback or all interfaces to host this stage."])
   [:button#stage-start.button.primary (show-window/device-control {:data-icon "play" :type "button" :disabled (or pending? (not receiver?) (nil? device-id)
                                                                      (str/blank? origin) (str/blank? stage-name))
                                         :on-click #(rf/dispatch [::operate :start])}
                                        @(rf/subscribe [:show-window/preview-only])) "Start stage"]])

(defn- running [{:keys [url id stage-name device-id pending?]}]
  (let [png (str "/api/sensors/stage/qr?id=" id)]
    [:div
     [:p (str stage-name " · " device-id)]
     (when url [:div.stage-invitation-qr
                [:img {:src png :width 160 :height 160 :alt "Scan to join this stage"}]
                [:div [:label "Invitation URL" [:input {:type "url" :read-only true :value url}]]
                 [:p "This QR expires when the stage stops or the show reloads."]
                 [:p [:a.button {:href png :download "tolglow-stage.png"} "Save QR image"]]]])
     [:button.button {:data-icon "square" :type "button" :disabled pending? :on-click #(rf/dispatch [::operate :stop])} "Stop stage"]]))

(defn panel []
  (let [{:keys [available? phase id error] :as stage} @(rf/subscribe [::state])]
    (when available?
      [:section.panel.stage-invitation
       [:div.view-heading [:h2 "Stage invitation"] [:span.badge {:role "status"} (get phase-label phase phase)]]
       (when error [:p.connection-error {:role "alert"} error])
       (if id [running stage] [setup stage])])))

(defn row
  "The stage invitation as a Connections row; nothing where the host can't
  offer one."
  []
  (let [{:keys [available? phase id error]} @(rf/subscribe [::state])]
    (when available?
      [row/row {:id "connections/invitation" :title "Stage invitation"
                :status (cond error :error id :success :else :faint)
                :values [["" (str/lower-case (str (get phase-label phase phase)))]]}
       [panel]])))

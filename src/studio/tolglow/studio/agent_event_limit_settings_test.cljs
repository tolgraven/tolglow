(ns tolglow.studio.agent-event-limit-settings-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as r]
            [tolglow.studio.agent-event-limit-settings :as limits]
            [tolglow.studio.events]
            [tolglow.studio.projection :as projection]))

(def show-identity {:runtime-id "run-1" :show-id :show :epoch 3})

(def ^:private in-force {:events-per-bar 16 :events-per-bar-per-source 8 :looks-per-bar 4 :pending-events 128
                         :cancels-per-phrase 8 :dwell-bars 1 :moods-per-bar 1 :moods-per-phrase 2
                         :palettes-per-phrase 1})

(defn- projection-view [revision configured]
  (merge show-identity
         {:revision revision :frame-number revision
          :agent-event-limits {:bar 3 :events-this-bar 5 :phrase 0 :cancels-by-source []
                               :events-by-source [{:source {:adapter :agent :session-id "chat"} :count 5}]
                               :limits in-force :next-limits (merge in-force configured)}}))

(defn- db []
  (let [view (projection-view 10 {})]
    {:server-projection {:view view :token "10"} :show (projection/presentation view)
     :connection {:connected? true} :session "studio-1" :stream-id "stream-1"}))

(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(defn- apply-event [db event] (:db (transition db event)))

(defn- install [db view]
  (apply-event db [:studio/stream-frame "studio-1" (:stream-id db)
                   {:protocol projection/protocol :kind :full :token (str (:revision view))
                    :identity (projection/identity-of view) :view view}]))

(defn- html [db] (renderToStaticMarkup (r/as-element [limits/view db])))

(deftest the-panel-shows-this-bar-and-the-configured-limits
  (let [markup (html (install (db) (projection-view 11 {:events-per-bar 12})))]
    (is (str/includes? markup "Agent schedule limits · this bar 5 of 16 events"))
    (is (str/includes? markup "<li><span>chat</span> <strong>5</strong></li>"))
    (is (= 9 (count (re-seq #"<form" markup))))
    (is (re-find #"id=\"agent-event-limit-events-per-bar\"[^>]*value=\"12\"" markup) "the field edits the configured limit")
    (is (str/includes? markup "This bar still uses 16."))))

(deftest a-save-sends-one-limit-with-the-value-it-was-edited-from
  (let [db (apply-event (db) [::limits/edit :looks-per-bar show-identity 4 "2"])
        effects (transition db [::limits/save :looks-per-bar show-identity])
        body (get-in effects [:studio/http :body])]
    (is (= :agent-event-limits (:scope body)))
    (is (= {:looks-per-bar 2} (:values body)))
    (is (= {:looks-per-bar 4} (:expected-event-limits body)))
    (testing "an accepted write settles once the projection shows it"
      (let [pending (:db effects)
            id (get-in pending [:tolglow.studio.agent-event-limit-settings/form-looks-per-bar :pending :id])
            accepted (apply-event pending [::limits/received :looks-per-bar show-identity id {:status :accepted :revision 12}])
            installed (install accepted (projection-view 12 {:looks-per-bar 2}))]
        (is (some? id))
        (is (nil? (:tolglow.studio.agent-event-limit-settings/form-looks-per-bar installed)))
        (is (re-find #"id=\"agent-event-limit-looks-per-bar\"[^>]*value=\"2\"" (html installed)))))
    (testing "a rejection keeps the draft and shows the reason"
      (let [pending (:db effects)
            id (get-in pending [:tolglow.studio.agent-event-limit-settings/form-looks-per-bar :pending :id])
            refused (apply-event pending [::limits/received :looks-per-bar show-identity id
                                          {:status :rejected :message "Another operator changed this limit."}])]
        (is (str/includes? (html refused) "Another operator changed this limit."))))))

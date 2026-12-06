(ns tolglow.studio.agent-retarget-settings-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as r]
            [tolglow.studio.agent-retarget-settings :as limits]
            [tolglow.studio.events]
            [tolglow.studio.projection :as projection]))

(def show-identity {:runtime-id "run-1" :show-id :show :epoch 3})

(defn- projection-view [id revision current configured]
  (merge id {:revision revision :frame-number revision
             :agent-rate-limits {:bar 6 :current-retargets-per-bar current :next-retargets-per-bar configured
                                 :refusals [] :other-refusals 0}}))

(defn- db []
  (let [view (projection-view show-identity 10 2 2)]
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

(defn- edit [db displayed-limit text]
  (apply-event db [::limits/edit show-identity displayed-limit text]))

(defn- html [db] (renderToStaticMarkup (r/as-element [limits/view db])))

(deftest the-panel-shows-the-effective-limit-and-bounded-refusals
  (let [db (install (db) (-> (projection-view show-identity 11 2 0)
                             (update :agent-rate-limits assoc
                                     :refusals [{:source {:adapter :agent :session-id "mix-agent"} :count 3}
                                                {:source {:adapter :agent} :count 2}]
                                     :other-refusals 1)))
        markup (html db)
        input (re-find #"<input[^>]*>" markup)]
    (is (str/includes? markup "aria-label=\"Agent retargets\""))
    (is (str/includes? markup "for=\"agent-retarget-limit\">Retargets per bar"))
    (is (every? #(str/includes? input %) ["type=\"number\"" "min=\"0\"" "step=\"1\"" "value=\"0\""]))
    (is (str/includes? markup "This bar: 2 · Configured: 0 · New bars use the configured limit."))
    (is (str/includes? markup "<summary>Rate-limited retargets · 6</summary>"))
    (is (str/includes? markup "<li><span>mix-agent</span><strong>3</strong></li>"))
    (is (str/includes? markup "<li><span>Unnamed agent</span><strong>2</strong></li>"))
    (is (str/includes? markup "<li><span>Other sources</span><strong>1</strong></li>"))
    (is (not (str/includes? markup "<details open")))
    (is (not (str/includes? (html (install db (projection-view show-identity 12 0 0))) "New bars use the configured limit.")))
    (is (not (str/includes? (html (install db (projection-view show-identity 12 0 0))) "Rate-limited retargets")))))

(deftest saving-zero-follows-the-stream-in-either-reply-order
  (let [{saving :db request :studio/http} (transition (edit (db) 2 "0") [::limits/save show-identity])
        acknowledged (conj (:on-success request) {:status :accepted :revision 11})
        committed (projection-view show-identity 11 2 0)
        settled-after-ack (install (apply-event saving acknowledged) committed)
        settled-after-stream (apply-event (install saving committed) acknowledged)]
    (is (= {:scope :agent-rate-limits :values {:retargets-per-bar 0} :expected-retargets-per-bar 2
            :runtime-id "run-1" :expected-epoch 3 :source {:session-id "studio-1"}}
           (:body request)))
    (is (= "/api/settings" (:path request)))
    (is (true? (:typed? request)))
    (is (str/includes? (html (apply-event saving acknowledged)) "This bar: 2 · Configured: 2 · Saving…"))
    (is (str/includes? (html (install saving committed)) "Saving…"))
    (doseq [settled [settled-after-ack settled-after-stream]]
      (is (nil? (::limits/form settled)))
      (is (str/includes? (html settled) "This bar: 2 · Configured: 0")))))

(deftest invalid-values-and-disconnected-projections-do-not-send-settings
  (doseq [text ["" "-1" "1.5" "9007199254740991.1" "9007199254740992"]]
    (let [{:keys [db] :as result} (transition (edit (db) 2 text) [::limits/save show-identity])]
      (is (nil? (:studio/http result)) text)
      (is (str/includes? (html db) "Enter a whole number of retargets") text)))
  (let [draft (assoc (edit (db) 2 "3") :awaiting-full? true)]
    (is (nil? (:studio/http (transition draft [::limits/save show-identity]))))
    (is (str/includes? (html draft) "Reconnecting…"))))

(deftest a-concurrent-owner-edit-preserves-the-draft-and-updates-its-basis-only-on-input
  (let [draft (edit (db) 2 "0")
        {saving :db request :studio/http} (transition draft [::limits/save show-identity])
        refused (apply-event saving (conj (:on-rejection request) {:status :rejected :code :stale-retarget-limit
                                                                   :message "The configured limit changed."}))
        committed (projection-view show-identity 11 2 4)
        conflict (install refused committed)
        revised (edit conflict 4 "1")]
    (is (re-find #"<p[^>]*role=\"alert\"[^>]*>The configured limit changed\." (html refused)))
    (is (= "0" (:text (::limits/form conflict))))
    (is (str/includes? (html (install draft committed)) "Edit your value again"))
    (is (nil? (:studio/http (transition conflict [::limits/save show-identity]))))
    (is (= 4 (get-in (transition revised [::limits/save show-identity]) [:studio/http :body :expected-retargets-per-bar])))
    (is (nil? (::limits/form (apply-event conflict [::limits/reset show-identity]))))))

(deftest pending-replies-are-resolved-by-a-reconnect-without-resending
  (let [{saving :db request :studio/http} (transition (edit (db) 2 "4") [::limits/save show-identity])
        uncertain (apply-event saving (conj (:on-success request) {:status :pending}))
        disconnected (apply-event uncertain [:studio/stream-closed "studio-1" "stream-1" "closed"])
        opening (apply-event disconnected [:studio/stream-opening "studio-1" "stream-2"])
        reconnected (install opening (projection-view show-identity 11 2 4))]
    (is (str/includes? (html uncertain) "Save could not be confirmed."))
    (is (= "4" (:text (::limits/form opening))))
    (is (nil? (::limits/form reconnected)))
    (is (str/includes? (html reconnected) "This bar: 2 · Configured: 4"))))

(deftest a-replacement-owner-drops-the-form-and-ignores-late-replies-and-ui-events
  (let [{saving :db request :studio/http} (transition (edit (db) 2 "0") [::limits/save show-identity])]
    (doseq [new-id [(assoc show-identity :epoch 4) (assoc show-identity :runtime-id "run-2") (assoc show-identity :show-id :new-show)]]
      (let [replaced (install saving (projection-view new-id 12 3 3))]
        (is (nil? (::limits/form replaced)))
        (is (= replaced (apply-event replaced (conj (:on-success request) {:status :accepted :revision 12}))))
        (is (= replaced (apply-event replaced (conj (:on-rejection request) {:status :rejected :message "Old reply."}))))
        (is (= replaced (apply-event replaced [::limits/edit show-identity 2 "5"])))
        (is (nil? (:studio/http (transition replaced [::limits/save show-identity]))))))))

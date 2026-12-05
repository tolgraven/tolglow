(ns tolglow.studio.agent-launch-budget-test
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as r]
            [tolglow.studio.agent-launch-budget :as budget]
            [tolglow.studio.events]
            [tolglow.studio.projection :as projection]))

(def ^:private show-identity {:runtime-id "launch-run" :show-id :show :epoch 3})

(defn- projection-view [id revision limit]
  (assoc id :revision revision :frame-number revision :agent-launches-per-beat limit))

(defn- db []
  (let [view (projection-view show-identity 10 8)]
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

(defn- edit [db baseline text unlimited?]
  (apply-event db [::budget/edit show-identity baseline {:text text :unlimited? unlimited?}]))

(defn- save [db] (transition db [::budget/save show-identity]))

(defn- html [db] (renderToStaticMarkup (r/as-element [budget/view db])))

(deftest a-launch-budget-edit-confirms-the-committed-value-in-either-order
  (is (str/includes? (html (db)) "for=\"agent-launch-budget-limit\">Launches per beat"))
  (is (str/includes? (html (db)) "Configured: 8"))
  (doseq [[text unlimited? value display] [["0" false 0 "0"] ["8" true :unlimited "Unlimited"]]]
    (let [{saving :db request :studio/http} (save (edit (db) 8 text unlimited?))
          accepted (conj (:on-success request) {:status :accepted :revision 11})
          committed (projection-view show-identity 11 value)]
      (is (= "/api/agent/launch-budget" (:path request)))
      (is (= {:launches-per-beat value :expected-launches-per-beat 8 :runtime-id "launch-run" :expected-epoch 3
              :source {:session-id "studio-1"}}
             (:body request)))
      (is (str/includes? (html (apply-event saving accepted)) "Configured: 8 · Saving…"))
      (doseq [settled [(install (apply-event saving accepted) committed)
                       (apply-event (install saving committed) accepted)]]
        (is (nil? (::budget/form settled)))
        (is (str/includes? (html settled) (str "Configured: " display)))))))

(deftest conflicts-and-invalid-values-retain-the-draft-without-saving
  (doseq [text ["" "-1" "0.5" "9007199254740992"]]
    (let [{:keys [db] :as result} (save (edit (db) 8 text false))]
      (is (nil? (:studio/http result)))
      (is (str/includes? (html db) "Enter a whole number of launches"))))
  (let [draft (edit (db) 8 "3" false)
        committed (projection-view show-identity 11 5)
        conflict (install draft committed)
        rebased (edit conflict 5 "4" false)]
    (is (nil? (:studio/http (save (assoc draft :awaiting-full? true)))))
    (is (str/includes? (html conflict) "The configured limit changed"))
    (is (= "3" (:text (::budget/form conflict))))
    (is (nil? (:studio/http (save conflict))))
    (is (= 5 (get-in (save rebased) [:studio/http :body :expected-launches-per-beat])))
    (is (nil? (::budget/form (apply-event conflict [::budget/reset show-identity]))))))

(deftest uncertain-or-late-replies-are-owned-by-the-original-show-and-request
  (let [{saving :db request :studio/http} (save (edit (db) 8 "3" false))
        uncertain (apply-event saving (:on-uncertain request))
        committed (projection-view show-identity 11 3)
        rejected (conj (:on-rejection request) {:status :rejected :message "The show changed."})]
    (is (nil? (:studio/http (save saving))))
    (is (str/includes? (html uncertain) "Save could not be confirmed."))
    (is (nil? (::budget/form (install uncertain committed))))
    (is (str/includes? (html (apply-event saving rejected)) "The show changed."))
    (doseq [identity [(assoc show-identity :epoch 4) (assoc show-identity :runtime-id "replacement-runtime")]]
      (let [replaced (install saving (projection-view identity 11 6))]
        (is (nil? (::budget/form replaced)))
        (is (= replaced (apply-event replaced rejected)))
        (is (nil? (:studio/http (save replaced))))))))

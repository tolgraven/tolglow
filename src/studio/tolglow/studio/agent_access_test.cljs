(ns tolglow.studio.agent-access-test
  "The HTTP agent credential panel (#930) and who-posted labels in the
  Scheduled list, through the registered events and the rendered markup."
  (:require [cljs.test :refer-macros [deftest is testing]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as r]
            [tolglow.studio.agent-access :as access]
            [tolglow.studio.events :as events]))

(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(defn- html [state] (renderToStaticMarkup (r/as-element [access/view state true])))

(def ^:private active
  {:configured? true :revoked? false :revoked-at-ms nil
   :sessions [{:session-id "http-agent/claude" :calls 3 :first-ms 1000 :last-ms 2000}
              {:session-id "http-agent/mcp" :calls 1 :first-ms 1500 :last-ms 1500}]})

(deftest the-panel-reads-and-revokes-the-listener-credential
  (let [db {:connection {:connected? true} :session "tab-1"}
        load (transition db [::access/load])]
    (is (= "/api/agent/credential" (get-in load [:studio/http :path])))
    (is (nil? (get-in load [:studio/http :body])) "reading is a GET")
    (let [loaded (:db (transition (:db load) [::access/loaded active]))
          state (get-in loaded [:ui :agent-credential])
          markup (html state)]
      (is (str/includes? markup "data-credential=\"active\""))
      (is (str/includes? markup "http-agent/claude"))
      (is (str/includes? markup "3 calls"))
      (is (str/includes? markup "1 call"))
      (is (str/includes? markup "Revoke the agent credential"))
      (is (not (str/includes? markup "Revoke now")) "revoking takes a second, explicit press")
      (let [confirming (:db (transition loaded [::access/confirm true]))
            revoke (transition confirming [::access/revoke])]
        (is (str/includes? (html (get-in confirming [:ui :agent-credential])) "Confirm revoking the agent credential"))
        (is (= "/api/agent/credential/revoke" (get-in revoke [:studio/http :path])))
        (is (= {} (get-in revoke [:studio/http :body])))
        (let [revoked (get-in (:db (transition (:db revoke) [::access/loaded (assoc active :revoked? true :revoked-at-ms 3000)]))
                              [:ui :agent-credential])
              markup (html revoked)]
          (is (str/includes? markup "data-credential=\"revoked\""))
          (is (not (str/includes? markup "Revoke the agent credential")) "a revoked credential offers no second revoke")
          (is (str/includes? markup "http-agent/claude") "the sessions stay listed after revocation"))))
    (testing "a refused request keeps the last status and shows the error"
      (let [failed (get-in (:db (transition {:ui {:agent-credential {:status active :pending true}}}
                                            [::access/failed "Agent credential unavailable"]))
                           [:ui :agent-credential])]
        (is (= active (:status failed)))
        (is (not (:pending failed)))
        (is (str/includes? (html failed) "Agent credential unavailable"))))
    (testing "a listener without an agent credential says so and offers no revoke"
      (let [markup (html {:status {:configured? false :revoked? false :sessions []}})]
        (is (str/includes? markup "data-credential=\"none\""))
        (is (not (str/includes? markup "Revoke the agent credential")))))))

(deftest a-scheduled-entry-names-who-posted-it
  (is (= {:kind "web" :label "this tab"} (events/source-poster "tab-1" {:adapter "web" :session-id "tab-1"})))
  (is (= {:kind "web" :label "another Studio tab"} (events/source-poster "tab-1" {:adapter :web :session-id "tab-2"})))
  (is (= {:kind "agent" :label "agent http-agent/claude"}
         (events/source-poster "tab-1" {:adapter :agent :session-id "http-agent/claude" :run-id "r"})))
  (is (= {:kind "repl" :label "REPL"} (events/source-poster "tab-1" {:adapter :repl :session-id "repl"})))
  (is (= {:kind "push-3" :label "push-3 push"} (events/source-poster nil {:adapter :push-3 :session-id "push"})))
  (is (= {:kind "show" :label "show"} (events/source-poster "tab-1" nil))))

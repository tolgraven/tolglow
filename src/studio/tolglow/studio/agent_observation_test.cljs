(ns tolglow.studio.agent-observation-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.agent-observation :as observation]
            [tolglow.studio.events-test :refer [transition]]))

(def initial
  {:debug {:tab :observation}
   :show {:runtime-id "host" :show-id "gig" :epoch 7}})

(def snapshot
  {"schema" "tolglow-agent-obs/1" "profile" "compact"
   "id" {"runtime" "host" "show" "gig" "epoch" 7 "frame" 32}
   "token" "one" "kind" "snapshot" "wake" ["start"] "clock" {"bar" 1}})

(def delta
  (assoc snapshot "kind" "delta" "base" "one" "token" "two" "wake" ["grid:bar"]
                  "changes" [["set" ["clock" "bar"] 2]]))

(defn record-response [request document]
  (:db (transition (:db request) (conj (get-in request [:studio/http :on-success])
                                       (js/JSON.stringify (clj->js document))))))

(defn query [request]
  (.-searchParams (js/URL. (get-in request [:studio/http :path]) "http://localhost")))

(defn opened [] (:db (transition initial [::observation/open "debug-window"])))

(deftest reads-continue-from-the-last-accepted-token-of-the-profile
  (let [db (opened)
        first-read (transition db [::observation/read :snapshot :r1])
        first-db (record-response first-read snapshot)
        second-read (transition first-db [::observation/read :delta :r2])
        second-db (record-response second-read delta)
        next-read (transition second-db [::observation/read :delta :r3])
        reset-db (record-response next-read (assoc snapshot "token" "three" "wake" ["resync"]))
        tick-db (:db (transition second-db [::observation/profile "tick"]))
        tick-read (transition tick-db [::observation/read :snapshot :r4])]
    (is (nil? (:studio/http (transition db [::observation/read :delta :early]))))
    (is (nil? (:studio/http (transition (:db first-read) [::observation/read :snapshot :duplicate]))))
    (is (true? (get-in first-read [:studio/http :json-text?])))
    (is (= "compact" (.get (query first-read) "profile")))
    (is (= "debug-window" (.get (query first-read) "session")))
    (is (nil? (.get (query first-read) "base")))
    (is (= "one" (.get (query second-read) "base")))
    (is (= ["grid:bar"] (get-in second-db [:debug :observation :delta :wake])))
    (is (= "two" (.get (query next-read) "base")))
    (is (= ["resync"] (get-in reset-db [:debug :observation :snapshot :wake])))
    (is (nil? (get-in reset-db [:debug :observation :delta])))
    (is (nil? (:studio/http (transition tick-db [::observation/read :delta :wrong-profile]))))
    (is (= "tick" (.get (query tick-read) "profile")))
    (is (nil? (.get (query tick-read) "base")))))

(deftest late-replies-cannot-become-a-basis-after-navigation-or-show-replacement
  (let [request (transition (opened) [::observation/read :snapshot :r1])
        pending (:db request)
        reply (conj (get-in request [:studio/http :on-success]) (js/JSON.stringify (clj->js snapshot)))
        navigated (assoc-in pending [:debug :tab] :events)
        replaced (assoc-in pending [:show :epoch] 8)
        closed (:db (transition pending [::observation/close "debug-window"]))
        remounted (:db (transition closed [::observation/open "other-window"]))
        next-read (transition replaced [::observation/read :snapshot :new-epoch])]
    (doseq [db [navigated replaced closed remounted]]
      (is (= db (:db (transition db reply)))))
    (is (nil? (.get (query next-read) "base")))
    (is (nil? (get-in (record-response next-read snapshot) [:debug :observation :snapshot])))
    (is (= "one" (get-in (record-response next-read (assoc-in snapshot ["id" "epoch"] 8))
                         [:debug :observation :snapshot :token])))))

(deftest a-failed-or-mismatched-delta-keeps-the-previous-token
  (let [db (record-response (transition (opened) [::observation/read :snapshot :r1]) snapshot)
        request (transition db [::observation/read :delta :r2])
        failure (conj (get-in request [:studio/http :on-failure]) "Observation unavailable")
        failed (:db (transition (:db request) failure))
        invalid (record-response request (assoc delta "base" "another"))]
    (is (= "Observation unavailable" (get-in failed [:debug :observation :error])))
    (is (= "The server returned an unexpected observation." (get-in invalid [:debug :observation :error])))
    (doseq [db [failed invalid]]
      (is (= "one" (.get (query (transition db [::observation/read :delta :retry])) "base"))))))

(deftest a-response-must-identify-the-requested-runtime-and-show
  (let [request (transition (opened) [::observation/read :snapshot :r1])
        unicode-show (assoc-in initial [:show :show-id] "Gíg #2023")
        unicode-db (:db (transition unicode-show [::observation/open "debug-window"]))
        unicode-request (transition unicode-db [::observation/read :snapshot :r2])]
    (doseq [[key value] [["runtime" "replacement-host"] ["show" "other-show"]]]
      (let [refused (record-response request (assoc-in snapshot ["id" key] value))]
        (is (nil? (get-in refused [:debug :observation :snapshot])))
        (is (= "The server returned an unexpected observation." (get-in refused [:debug :observation :error])))))
    (is (= "one" (get-in (record-response unicode-request (assoc-in snapshot ["id" "show"] "~a7e090d5e270"))
                         [:debug :observation :snapshot :token])))))

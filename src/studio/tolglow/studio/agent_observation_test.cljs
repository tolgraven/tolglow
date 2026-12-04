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

(deftest a-candidate-preview-belongs-to-the-requesting-show-and-window
  (let [request (transition (opened) [::observation/preview :r1 "ember" 1])
        pending (:db request)
        reply {"schema" "tolglow-look-preview/1" "id" (get snapshot "id") "status" "ok" "changes" []}
        receive (fn [db result] (:db (transition db (conj (get-in request [:studio/http :on-success]) result))))
        replaced (assoc-in pending [:show :epoch] 8)
        navigated (assoc-in pending [:debug :tab] :events)]
    (is (= {:runtime-id "host" :expected-epoch 7 :cue-id "ember" :offsets [{:bars 1}]}
           (get-in request [:studio/http :body])))
    (is (= reply (get-in (receive pending reply) [:debug :observation :preview])))
    (is (= replaced (receive replaced reply)))
    (is (= navigated (receive navigated reply)))
    (is (string? (get-in (receive pending (assoc-in reply ["id" "show"] "other"))
                         [:debug :observation :preview-error])))
    (is (= "Unknown cue" (get-in (receive pending "Unknown cue") [:debug :observation :preview-error])))))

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

(defn receive-stream [db {:keys [session generation]} document]
  (transition db [::observation/stream-envelope session generation (js/JSON.stringify (clj->js document))]))

(deftest follow-acknowledges-only-installed-envelopes-and-resumes-the-last-token
  (let [start (transition (opened) [::observation/follow "debug-window"])
        lease (::observation/connect start)
        first-frame (receive-stream (:db start) lease snapshot)
        second-frame (receive-stream (:db first-frame) lease delta)
        paused (transition (:db second-frame) [::observation/follow "debug-window"])
        resumed (transition (:db paused) [::observation/follow "debug-window"])
        next-lease (::observation/connect resumed)
        next-frame (assoc delta "base" "two" "token" "three")]
    (is (nil? (:base lease)))
    (is (= ["debug-window" 1 "one"] (::observation/ack first-frame)))
    (is (= ["debug-window" 1 "two"] (::observation/ack second-frame)))
    (is (= "two" (get-in second-frame [:db :debug :observation :delta :token])))
    (is (nil? (:studio/http (transition (:db second-frame) [::observation/read :snapshot :during-live]))))
    (is (= "debug-window" (::observation/disconnect paused)))
    (is (= "two" (get-in paused [:db :debug :observation :delta :token])))
    (is (nil? (::observation/ack (receive-stream (:db paused) lease next-frame))))
    (is (= {:session "debug-window" :generation 2 :profile "compact" :base "two"} next-lease))
    (is (nil? (::observation/ack (receive-stream (:db resumed) lease next-frame))))
    (is (= ["debug-window" 2 "three"] (::observation/ack (receive-stream (:db resumed) next-lease next-frame))))))

(deftest follow-can-continue-a-manual-capture
  (let [manual (record-response (transition (opened) [::observation/read :snapshot :manual]) snapshot)
        start (transition manual [::observation/follow "debug-window"])
        accepted (receive-stream (:db start) (::observation/connect start) delta)
        paused (transition (:db accepted) [::observation/follow "debug-window"])
        manual-delta (record-response (transition (:db paused) [::observation/read :delta :manual-delta])
                                      (assoc delta "base" "two" "token" "three"))
        resumed (transition manual-delta [::observation/follow "debug-window"])]
    (is (= "one" (get-in start [::observation/connect :base])))
    (is (= ["debug-window" 1 "two"] (::observation/ack accepted)))
    (is (= "three" (get-in resumed [::observation/connect :base])))))

(deftest profile-and-replacement-show-require-snapshots
  (let [start (transition (opened) [::observation/follow "debug-window"])
        lease (::observation/connect start)
        first-frame (receive-stream (:db start) lease snapshot)
        profile (transition (:db first-frame) [::observation/profile "full"])
        full-lease (::observation/connect profile)
        full-snapshot (assoc snapshot "profile" "full" "token" "full-1")
        full-frame (receive-stream (:db profile) full-lease full-snapshot)
        replacement (assoc-in (:db full-frame) [:show :epoch] 8)
        old-delta (receive-stream replacement full-lease (assoc delta "profile" "full" "base" "full-1"))
        new-frame (receive-stream replacement full-lease (assoc-in full-snapshot ["id" "epoch"] 8))]
    (is (= {:session "debug-window" :generation 2 :profile "full" :base nil} full-lease))
    (is (nil? (get-in profile [:db :debug :observation :snapshot])))
    (is (nil? (::observation/ack (receive-stream (:db profile) lease delta))))
    (is (nil? (::observation/ack old-delta)))
    (is (= ["debug-window" 2 0] (::observation/retry old-delta)))
    (is (nil? (get-in old-delta [:db :debug :observation :snapshot])))
    (is (= ["debug-window" 2 "full-1"] (::observation/ack new-frame)))))

(deftest visibility-and-exit-retire-connections-and-reconnect-timers
  (let [start (transition (opened) [::observation/follow "debug-window"])
        lease (::observation/connect start)
        first-frame (receive-stream (:db start) lease snapshot)
        lost (transition (:db first-frame) [::observation/stream-closed "debug-window" 1])
        retry-event [::observation/reconnect "debug-window" 1]
        retry (transition (:db lost) retry-event)
        hidden (transition (:db lost) [::observation/visibility "debug-window" true])
        visible (transition (:db hidden) [::observation/visibility "debug-window" false])
        navigated (assoc-in (:db lost) [:debug :tab] :events)
        exited (transition navigated [::observation/close "debug-window"])]
    (is (= ["debug-window" 1 0] (::observation/retry lost)))
    (is (= "one" (get-in retry [::observation/connect :base])))
    (is (= "debug-window" (::observation/disconnect hidden)))
    (is (nil? (::observation/connect (transition (:db hidden) retry-event))))
    (is (nil? (::observation/ack (receive-stream (:db hidden) lease delta))))
    (is (= "one" (get-in visible [::observation/connect :base])))
    (is (= "debug-window" (::observation/disconnect exited)))
    (is (nil? (::observation/connect (transition navigated retry-event))))
    (is (nil? (::observation/ack (receive-stream (:db exited) lease delta))))))

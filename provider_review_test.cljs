(ns tolglow.studio.provider-review-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.connections :as connections]
            [tolglow.studio.events-test :as events]))

(defn step [db event]
  (:db (events/transition db event)))

(deftest pre-acknowledgement-status-must-pin-the-migrated-id
  (let [legacy {:mixer-index 7 :mixer-name "Loopback" :channels 1}
        original {:device-id "coreaudio:original" :name "Loopback"}
        replacement {:device-id "coreaudio:replacement" :name "Loopback"}
        runtime (assoc events/base :connections {:visible? true :inputs [original]})
        loaded (step (assoc-in runtime [:show :connection-status :audio] {:state "idle" :config legacy})
                     [:connections/pushed])
        dirty (step loaded [:connections/select-audio-width "2"])
        start (events/transition dirty [:connections/audio-start])
        config (get-in start [:fx 0 1 :body])
        pending (:db start)
        token (connections/token pending)
        published (step (assoc-in pending [:show :connection-status :audio] {:state "running" :config config})
                        [:connections/pushed])
        acknowledged (step published [:connections/action-complete token :audio-start {:state "starting" :config config}])
        stopped (step (assoc-in acknowledged [:show :connection-status :audio] {:state "stopped" :config config})
                      [:connections/pushed])
        updated (step stopped [:connections/loaded token :inputs [(assoc original :name "Renamed") replacement]])
        restarted (events/transition updated [:connections/audio-start])]
    (is (= "coreaudio:original" (:device-id config)))
    (is (= "coreaudio:original" (get-in restarted [:fx 0 1 :body :device-id]))
        (str "Second start emitted " (pr-str (get-in restarted [:fx 0 1 :body]))))))

(deftest duplicate-selectors-are-rejected-when-migrating-as-well-as-when-picked-directly
  (let [original {:device-id "coreaudio:one" :name "Old name"}
        duplicate {:device-id "coreaudio:one" :name "A second row"}
        context (assoc events/base :connections {:visible? true :inputs [duplicate original]
                                                 :audio-form (assoc connections/audio-defaults :input "7" :expected-name "Old name")})
        migrated (events/transition context [:connections/audio-start])
        directly-picked (update-in context [:connections :audio-form] assoc :input "device:coreaudio:one")]
    (is (empty? (:fx (events/transition directly-picked [:connections/audio-start]))))
    (is (empty? (:fx migrated))
        (str "Migration emitted " (pr-str (get-in migrated [:fx 0 1 :body]))))))

(defn push-audio
  ([db state config] (push-audio db state config nil))
  ([db state config run-id]
   (step (assoc-in db [:show :connection-status :audio]
                   (cond-> {:state state :config config} run-id (assoc :run-id run-id)))
         [:connections/pushed])))

(defn initial-capture-db []
  (let [config {:device-id "coreaudio:original" :mixer-name "Original" :channels 1}
        devices [{:device-id "coreaudio:original" :name "Original"}
                 {:device-id "coreaudio:newer" :name "Newer"}]]
    (push-audio (assoc events/base :connections {:visible? true :inputs devices}) "stopped" config)))

(defn emitted-config [result]
  (dissoc (get-in result [:fx 0 1 :body]) :runtime-id :expected-epoch))

(defn panel-control [db selector]
  (first (filter #(and (vector? %) (= selector (first %)))
                 (tree-seq coll? seq (connections/audio-panel (connections/state db))))))

(deftest a-pending-start-disables-capture-form-edits-and-a-reopened-view-fences-the-old-reply
  (let [initial (initial-capture-db)
        start (events/transition initial [:connections/audio-start])
        pending (:db start)
        config (emitted-config start)
        token (connections/token pending)]
    (doseq [control [:select#audio-input :select#audio-channels :button#audio-start.button.primary :button#audio-stop.button]]
      (is (true? (get-in (panel-control pending control) [1 :disabled])) (name control)))
    (let [closed (step pending [:connections/close])
          reopened (step closed [:connections/open])
          ready (push-audio reopened "stopped" config)
          chosen (step ready [:connections/select-audio-input "device:coreaudio:newer"])
          late (events/transition chosen [:connections/action-complete token :audio-start {:state "starting" :config config}])
          preserved (or (:db late) chosen)]
      (is (false? (get-in (panel-control ready :select#audio-input) [1 :disabled])))
      (is (not= token (connections/token reopened)))
      (is (= "coreaudio:newer" (:device-id (connections/audio-payload preserved)))))))

(deftest a-late-start-reply-must-not-replace-a-newer-capture-published-by-another-operator
  (let [initial (initial-capture-db)
        start-a (events/transition initial [:connections/audio-start])
        request-a (emitted-config start-a)
        waiting (:db start-a)
        token-a (connections/token waiting)
        a-saw-running (push-audio waiting "running" request-a "run-a")
        b-running (push-audio initial "running" request-a "run-a")
        stop-b (events/transition b-running [:connections/action :audio-stop])
        b-stopped (-> (:db stop-b)
                      (step [:connections/action-complete (connections/token b-running) :audio-stop {:state "stopped"}])
                      (push-audio "stopped" request-a "run-a"))
        chosen-b (step b-stopped [:connections/select-audio-input "device:coreaudio:newer"])
        start-b (events/transition chosen-b [:connections/audio-start])
        request-b (emitted-config start-b)
        a-saw-new (push-audio a-saw-running "running" request-b "run-b")
        old-reply (step a-saw-new [:connections/action-complete token-a :audio-start {:state "starting" :config request-a :run-id "run-a"}])
        stopped (push-audio old-reply "stopped" request-b "run-b")
        restarted (events/transition stopped [:connections/audio-start])]
    (is (false? (get-in (panel-control b-running :button#audio-stop.button) [1 :disabled])))
    (is (= "/api/audio/stop" (get-in stop-b [:fx 0 1 :path])))
    (is (false? (get-in (panel-control b-stopped :select#audio-input) [1 :disabled])))
    (is (false? (get-in (panel-control chosen-b :button#audio-start.button.primary) [1 :disabled])))
    (is (= "coreaudio:newer" (:device-id request-b)))
    (is (= "device:coreaudio:newer" (get-in a-saw-new [:connections :audio-form :input])))
    (is (= "coreaudio:newer" (:device-id (emitted-config restarted)))
        (str "Post-stop request emitted " (pr-str (emitted-config restarted))))))

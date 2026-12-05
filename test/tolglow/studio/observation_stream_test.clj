(ns tolglow.studio.observation-stream-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [ring.adapter.jetty :as jetty]
            [tolglow.agent-observation :as observation]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.observation-stream :as stream])
  (:import [java.net URI]
           [java.net.http HttpClient WebSocket WebSocket$Listener WebSocketHandshakeException]
           [java.util.concurrent CountDownLatch ExecutionException LinkedBlockingQueue TimeUnit]))

(def ^:private path "/api/agent/observation/stream")

(defn- connect
  ([port query] (connect port query (str "http://127.0.0.1:" port)))
  ([port query origin]
   (let [inbox (LinkedBlockingQueue.)
         closed (promise)
         text (StringBuilder.)
         builder (.header (.newWebSocketBuilder (HttpClient/newHttpClient)) "Origin" origin)
         socket (.get (.buildAsync builder (URI. (str "ws://127.0.0.1:" port path "?" query))
                                   (reify WebSocket$Listener
                                     (onOpen [_ s] (.request s 1))
                                     (onText [_ s part last?]
                                       (.append text ^CharSequence part)
                                       (when last?
                                         (.offer inbox (json/read-str (.toString text)))
                                         (.setLength text 0))
                                       (.request s 1)
                                       nil)
                                     (onClose [_ _ code reason] (deliver closed [code reason]) nil)))
                      5 TimeUnit/SECONDS)]
     {:socket socket :inbox inbox :closed closed})))

(defn- send! [{:keys [^WebSocket socket]} message]
  (.get (.sendText socket (json/write-str message) true) 3 TimeUnit/SECONDS))

(defn- acknowledge! [client envelope]
  (send! client {"op" "ack" "token" (get envelope "token")}))

(defn- receive [{:keys [^LinkedBlockingQueue inbox]}]
  (or (.poll inbox 5 TimeUnit/SECONDS)
      (throw (ex-info "Expected an observation envelope" {}))))

(defn- quiet? [{:keys [^LinkedBlockingQueue inbox]}]
  (nil? (.poll inbox 175 TimeUnit/MILLISECONDS)))

(defn- release! [{:keys [^WebSocket socket]}]
  (.get (.sendClose socket WebSocket/NORMAL_CLOSURE "paused") 3 TimeUnit/SECONDS))

(defn- abort! [{:keys [^WebSocket socket]}] (.abort socket))

(defn- await! [pred]
  (loop [remaining 100]
    (or (pred)
        (when (pos? remaining)
          (Thread/sleep 20)
          (recur (dec remaining))))))

(defn- runtime! [opts exercise!]
  (let [runtime (show/create-runtime (merge {:workspace-options nil} opts))
        handler (studio/handler runtime)
        server (jetty/run-jetty handler {:host "127.0.0.1" :port 0 :join? false})
        port (.getLocalPort (first (.getConnectors server)))
        hub (get-in @(:observers runtime) [:studio :observation-stream])]
    (try
      (show/tick! runtime 0)
      (exercise! runtime handler port hub)
      (finally (show/stop! runtime) (.stop server)))))

(defn- change! [runtime ms command]
  (let [receipt (show/submit! runtime command)]
    (show/tick! runtime ms)
    (is (= :accepted (:status (deref receipt 3000 nil))))))

(defn- frame [envelope] (get-in envelope ["id" "frame"]))

(deftest two-websockets-have-independent-acknowledged-bases
  (runtime! {}
    (fn [runtime handler port hub]
      (let [get! (fn [query headers]
                   (handler {:request-method :get :uri path :query-string query :scheme :http
                             :headers (merge {"host" (str "127.0.0.1:" port)} headers)}))]
        (is (= 426 (:status (get! "session=valid" {}))))
        (is (= 400 (:status (get! "session=valid&profile=unrecognized"
                                  {"upgrade" "websocket" "connection" "Upgrade"}))))
        (is (= 403 (try (connect port "session=foreign" "https://foreign.example")
                        (catch ExecutionException error
                          (.statusCode (.getResponse ^WebSocketHandshakeException (.getCause error)))))))
        (is (not (realized? (:worker hub)))))
      (let [fast (connect port "session=fast")
            slow (connect port "session=slow")]
        (try
          (let [fast-start (receive fast)
                slow-start (receive slow)]
            (is (= ["snapshot" "tolglow-agent-obs/1"]
                   (mapv fast-start ["kind" "schema"])))
            (is (= "snapshot" (get slow-start "kind")))
            (send! fast {"op" "ack" "token" "wrong"})
            (change! runtime 100 {:op :master/set :value 0.6})
            (is (quiet? fast) "wrong ACK keeps the in-flight snapshot")
            (acknowledge! fast fast-start)
            (let [first-update (receive fast)]
              (is (= ["delta" (get fast-start "token")]
                     (mapv first-update ["kind" "base"])))
              (is (some #{"human"} (get first-update "wake")))
              (acknowledge! fast first-update)
              (show/tick! runtime 400)
              (is (quiet? fast) "ordinary frames within the bar do not project an update")
              (show/tick! runtime 2100)
              (let [bar-update (receive fast)]
                (is (= (get first-update "token") (get bar-update "base")))
                (is (some #{"grid:bar"} (get bar-update "wake")))
                (acknowledge! fast bar-update)
                (change! runtime 2200 {:op :master/set :value 0.3})
                (let [newest (receive fast)]
                  (is (< (frame bar-update) (frame newest)))
                  (is (quiet? slow) "the slow socket still holds one envelope")
                  (acknowledge! slow slow-start)
                  (let [caught-up (receive slow)
                        repl (-> (show/agent-observation runtime {:session "slow"})
                                 observation/encode json/read-str)]
                    (is (= ["delta" (get slow-start "token")] (mapv caught-up ["kind" "base"])))
                    (is (= (frame newest) (frame caught-up)))
                    (is (= (get repl "token") (get caught-up "token")))
                    (is (= (observation/sections-of repl)
                           (observation/apply-delta (observation/sections-of slow-start) caught-up))))))))
          (release! slow)
          (is (await! #(= 1 (count @(:clients hub)))))
          (abort! fast)
          (is (await! #(empty? @(:clients hub))))
          (finally (abort! slow) (abort! fast)))))))

(deftest performer-hold-wakes-the-stream-on-a-stopped-transport
  (runtime! {}
    (fn [runtime _ port _]
      (change! runtime 100 {:op :transport/set :transport {:playing? false}})
      (let [client (connect port "session=performer-holds&profile=full")]
        (try
          (let [start (receive client)
                initial (observation/sections-of start)
                push {:adapter :push-3 :session-id "surface-for-test"}]
            (acknowledge! client start)
            (change! runtime 200 {:op :variable/set :variable :section :value 2 :source push})
            (let [touch (receive client)
                  held (observation/apply-delta initial touch)
                  row (first (get-in held ["humans" "holds"]))
                  scheduled (first (:holds (show/schedule runtime)))]
              (is (some #{"human"} (get touch "wake")))
              (is (= ["var/section" "push-3"] (mapv #(get row %) ["dest" "by"])))
              (is (and (number? (get row "until_beat"))
                       (== (:until-beat scheduled) (get row "until_beat"))))
              (is (= (get-in initial ["clock" "beat"]) (get-in held ["clock" "beat"])))
              (acknowledge! client touch)
              (change! runtime 500 {:op :holds/clear :source push})
              (let [cleared (receive client)]
                (is (= ["human"] (get cleared "wake")))
                (is (= (get touch "token") (get cleared "base")))
                (is (= [] (get-in (observation/apply-delta held cleared) ["humans" "holds"]))))))
          (finally (abort! client)))))))

(deftest an-audio-section-wakes-a-late-ack-within-the-bar
  (runtime! {}
    (fn [runtime _ port _]
      (let [client (connect port "session=sections&profile=tick")]
        (try
          (let [start (receive client)
                {:keys [events!]} (show/audio-callbacks runtime)]
            (is (events! [{:type :audio/section-change :version 1 :boundary-beat 0.0 :confirmed-at-beat 0.2
                           :confidence 0.9 :evidence {:drivers [:bass-pattern]} :clock-source :manual
                           :clock-epoch 0 :time-ms 100.0 :sequence 1}]))
            (show/tick! runtime 100)
            (show/tick! runtime 400)
            (is (quiet? client))
            (acknowledge! client start)
            (let [latest (receive client)]
              (is (= ["delta" (get start "token")] (mapv latest ["kind" "base"])))
              (is (= (:frame-number (:model @(:state runtime))) (frame latest)))
              (is (= ["event:audio/section-change"] (get latest "wake")))))
          (finally (release! client)))))))

(deftest an-ack-sees-the-frame-and-its-event-stamps-together
  (let [staged (CountDownLatch. 1)
        resume (CountDownLatch. 1)
        offer stream/events!]
    (with-redefs [stream/events!
                  (fn [hub events]
                    (when (some #(= :audio/section-change (:type %)) events)
                      (.countDown staged)
                      (when-not (.await resume 8 TimeUnit/SECONDS)
                        (throw (ex-info "Test did not release event handoff" {}))))
                    (offer hub events))]
      (runtime! {}
        (fn [runtime _ port hub]
          (let [client (connect port "session=coherent&profile=tick")]
            (try
              (let [start (receive client)
                    {:keys [events!]} (show/audio-callbacks runtime)
                    _ (is (events! [{:type :audio/section-change :version 1 :boundary-beat 0.0
                                     :confirmed-at-beat 0.2 :confidence 0.9 :time-ms 100.0 :sequence 1}]))
                    owner (future (change! runtime 100 {:op :master/set :value 0.6}))]
                (is (.await staged 5 TimeUnit/SECONDS))
                (is (= 0.6 (get-in @(:state runtime) [:model :master])) "the model was installed")
                (acknowledge! client start)
                (is (await! #(= (get start "token") (:base @(first (vals @(:clients hub)))))))
                (is (quiet? client) "the wake is published with the frame's committed events")
                (let [repl (show/agent-observation runtime {:session "repl-barrier" :profile :tick})
                      resumed (connect port (str "session=repl-barrier&profile=tick&base=" (get repl "token")))]
                  (try
                    (is (quiet? resumed) "a newer REPL base cannot resume to the preceding frame")
                    (.countDown resume)
                    (is (deref owner 4000 false))
                    (let [delta (receive client)
                          continuation (receive resumed)]
                      (is (= #{"human" "event:audio/section-change"} (set (get delta "wake"))))
                      (is (= ["delta" (get repl "token") (get repl "token")]
                             (mapv continuation ["kind" "base" "token"])))
                      (is (= (frame repl) (frame continuation))))
                    (finally (abort! resumed)))))
              (finally (.countDown resume) (abort! client)))))))))

(deftest resume-across-repl-and-sockets-with-snapshot-fallbacks
  (runtime! {}
    (fn [runtime _ port hub]
      (let [opts {:session "repl-follow" :profile :compact}
            resume #(connect port (str "session=repl-follow&profile=" %1 "&base=" (get %2 "token")))
            repl (show/agent-observation runtime opts)]
        (change! runtime 100 {:op :master/set :value 0.8})
        (let [same (resume "compact" repl)
              profile-change (resume "full" repl)]
          (try
            (let [from-repl (receive same)]
              (is (= ["delta" (get repl "token")] (mapv from-repl ["kind" "base"])))
              (is (= ["snapshot" "full" ["resync"]]
                     (mapv (receive profile-change) ["kind" "profile" "wake"])))
              (change! runtime 200 {:op :master/set :value 0.7})
              (let [from-ws (show/agent-observation runtime (assoc opts :base (get from-repl "token")))]
                (is (= ["delta" (get from-repl "token")] (mapv from-ws ["kind" "base"]))))
              (change! runtime 300 {:op :show/restart})
              (is (quiet? same) "epoch change respects the outstanding envelope")
              (acknowledge! same from-repl)
              (let [epoch (receive same)]
                (is (= ["snapshot" nil ["epoch"]] (mapv epoch ["kind" "base" "wake"])))
                (is (not= (get-in from-repl ["id" "epoch"]) (get-in epoch ["id" "epoch"])))))
            (finally (release! same) (release! profile-change))))
        (is (await! #(empty? @(:clients hub))))
        (let [old (show/agent-observation runtime opts)]
          (doseq [ms (range 400 1100 100)]
            (show/tick! runtime ms)
            (show/agent-observation runtime opts))
          (let [expired (resume "compact" old)]
            (try (is (= ["snapshot" nil ["resync"]] (mapv (receive expired) ["kind" "base" "wake"])))
                 (finally (release! expired)))))))))

(deftest idle-and-blocked-observer-leave-the-capture-owner-free
  (let [project observation/observe
        calls (atom [])
        entered (CountDownLatch. 1)
        resume (CountDownLatch. 1)
        captured (atom 0)]
    (with-redefs [observation/observe
                  (fn [store input options]
                    (swap! calls conj (.getName (Thread/currentThread)))
                    (when (= "blocked" (:session options))
                      (.countDown entered)
                      (when-not (.await resume 8 TimeUnit/SECONDS)
                        (throw (ex-info "Test did not release projector" {}))))
                    (project store input options))]
      (runtime! {:sink {:send! (fn [_ _] (swap! captured inc))}}
        (fn [runtime _ port hub]
          (show/tick! runtime 100)
          (is (empty? @calls))
          (let [client (connect port "session=blocked")]
            (try
              (is (.await entered 5 TimeUnit/SECONDS))
              (let [owner-tick (future
                                 (let [before @captured]
                                   (change! runtime 200 {:op :master/set :value 0.4})
                                   (show/tick! runtime 225)
                                   (show/tick! runtime 250)
                                   [@captured before]))]
                (let [[after before] (deref owner-tick 4000 [0 0])]
                  (is (= 3 (- after before)) "capture kept delivering frames while projection was blocked")
                  (is (= 0.4 (get-in @(:state runtime) [:model :master])))))
              (is (= ["tolglow-agent-observations"] @calls))
              (release! client)
              (is (await! #(empty? @(:clients hub))))
              (.countDown resume)
              (show/tick! runtime 2500)
              (is (quiet? client) "retired lease cannot deliver the in-progress projection")
              (is (= 1 (count @calls)))
              (let [next (connect port "session=teardown")]
                (try
                  (is (= "snapshot" (get (receive next) "kind")))
                  (show/stop! runtime)
                  (is (= [1001 "Studio stopped"] (deref (:closed next) 4000 nil)))
                  (is (empty? @(:clients hub)))
                  (finally (abort! next))))
              (finally (.countDown resume) (abort! client)))))))))

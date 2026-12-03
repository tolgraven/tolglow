(require '[ring.adapter.jetty :as jetty]
         '[ring.middleware.params :refer [wrap-params]]
         '[tolglow.studio.state-stream :as stream]
         '[tolglow.studio.state-stream-test]
         '[tolglow.transit :as transit])
(import '[java.net URI]
        '[java.net.http HttpClient WebSocket WebSocket$Listener]
        '[java.util.concurrent LinkedBlockingQueue TimeUnit])

(def await-view! #'tolglow.studio.state-stream-test/await-stream-state!)
(def send-control! #'tolglow.studio.state-stream-test/send-control)
(def eventually #'tolglow.studio.state-stream-test/eventually)

(defn check! [condition context]
  (when-not condition (throw (ex-info "Isolation check failed" context))))

(defn connect! [^HttpClient http port session]
  (let [messages (LinkedBlockingQueue.)
        closed (promise)
        text (StringBuilder.)
        listener (reify WebSocket$Listener
                   (onOpen [_ socket] (.request socket 1))
                   (onText [_ socket chunk last?]
                     (.append text ^CharSequence chunk)
                     (when last?
                       (.offer messages (transit/decode (.toString text)))
                       (.setLength text 0))
                     (.request socket 1)
                     nil)
                   (onClose [_ _ code reason] (deliver closed [code reason]) nil)
                   (onError [_ _ error] (deliver closed error)))]
    {:socket (.get (.buildAsync (.newWebSocketBuilder http)
                                (URI. (str "ws://127.0.0.1:" port "/api/state/stream?session=" session))
                                listener)
                   5 TimeUnit/SECONDS)
     :messages messages :closed closed :cursor (atom nil)}))

(defn await! [client tag matches?]
  (let [current (:view @(:cursor client))]
    (if (matches? current) current
        (:view (await-view! client (:cursor client) tag (comp matches? :view))))))

(defn probe! [warm?]
  (let [entered (promise) release (promise)
        active (atom 0) peak (atom 0) calls (atom [])
        leases (atom {:opened 0 :detached 0 :closed 0})
        clients (atom [])
        frame-of #(get-in % [:model :frame-number])
        slow [:probe/slow] fast [:probe/fast]
        hub (stream/create #(assoc (:model %) :runtime-id "probe") (constantly nil)
                           {:runtime-id "probe" :get-graph (constantly nil)
                            :surfaces {:probe/slow
                                       (fn [_]
                                         (swap! leases update :opened inc)
                                         {:observe! (fn [_] #(swap! leases update :detached inc))
                                          :close! #(swap! leases update :closed inc)
                                          :sample! (fn [source]
                                                     (swap! peak max (swap! active inc))
                                                     (try
                                                       (let [frame (frame-of source)]
                                                         (swap! calls conj frame)
                                                         (when (= 1 frame)
                                                           (deliver entered (.getName (Thread/currentThread)))
                                                           (deref release 15000 nil))
                                                         frame)
                                                       (finally (swap! active dec))))})
                                       :probe/fast (fn [_] {:sample! frame-of})}})
        server (jetty/run-jetty (wrap-params #(stream/response hub %))
                                {:host "127.0.0.1" :port 0 :join? false})
        port (.getLocalPort (first (.getConnectors server)))
        publish! #(stream/publish! hub {:model {:show-id :probe :epoch 0 :revision 0
                                                :frame-number % :other-field [:committed %]}})
        status #(stream/sampling-status hub)
        slow-result #(get-in % [:subscriptions slow])
        expected (if warm? {:value 0 :stale {:reason :late :frame-number 0}}
                     {:error :unavailable :stale {:reason :late}})]
    (with-open [http (HttpClient/newHttpClient)]
      (try
        (publish! (if warm? 0 1))
        (let [holder (connect! http port "holder")
              _ (swap! clients conj holder)
              spectator (connect! http port "spectator")]
          (swap! clients conj spectator)
          (doseq [client @clients] (await! client :first-view some?))
          (send-control! holder {:op :queries :queries [slow fast]})
          (when warm?
            (await! holder :warm-sample #(= {:value 0} (slow-result %)))
            (publish! 1))
          (let [worker (deref entered 3000 nil)]
            (check! (= "tolglow-query-sample" worker) {:sampler-thread worker})
            (prn {:scenario (if warm? :warm :cold) :started worker}))
          (doseq [frame [1 2 3]]
            (when (> frame 1) (publish! frame))
            (let [spectator-view (await! spectator [:spectator frame] #(= frame (:frame-number %)))
                  holder-view (await! holder [:holder frame]
                                      #(and (= frame (:frame-number %))
                                            (= {:value frame} (get-in % [:subscriptions fast]))
                                            (= expected (slow-result %))))]
              (check! (and (empty? (:subscriptions spectator-view))
                           (= [:committed frame] (:other-field holder-view))
                           (= 1 @active))
                      {:frame frame :active @active :holder holder-view :spectator spectator-view})
              (prn {:frame frame :spectator (:frame-number spectator-view)
                    :holder-other-field (:other-field holder-view)
                    :holder-fast (get-in holder-view [:subscriptions fast])
                    :holder-slow (slow-result holder-view) :active-slow @active})))
          (let [{:keys [totals queries threads]} (status)
                {:keys [counts stale in-flight?] :as query} (get queries slow)]
            (check! (and in-flight? (= (:stale expected) stale)
                         (<= 1 (:late counts) (:late totals))
                         (<= 2 (:skipped counts) (:skipped totals))) {:sample-status query :totals totals})
            (prn {:while-blocked query :totals totals :threads threads}))
          (deliver release true)
          (await! holder :fresh-newest #(and (= 3 (:frame-number %)) (= {:value 3} (slow-result %))))
          (let [query (get-in (status) [:queries slow])]
            (check! (and (= 1 @peak) (= (if warm? [0 1 3] [1 3]) @calls)
                         (not (:stale query)) (not (:in-flight? query)))
                    {:calls @calls :peak @peak :sample-status query})
            (prn {:fresh {:value 3} :calls @calls :peak-concurrent-samples @peak :sample-status query}))
          (stream/close! hub)
          (let [closes (mapv #(deref (:closed %) 3000 :timeout) @clients)]
            (check! (= [[1001 "Studio stopped"] [1001 "Studio stopped"]] closes) {:sockets closes})
            (eventually "lease, stream and sampler teardown"
                        #(and (= {:opened 1 :detached 1 :closed 1} @leases)
                              (zero? (get-in (status) [:threads :live]))
                              (empty? (:queries (status))) (empty? (:closing (status)))
                              (not (.isAlive ^Thread @(:worker hub)))))
            (prn {:teardown @leases :sockets closes :status (status)})))
        (finally
          (deliver release true)
          (stream/close! hub)
          (doseq [client @clients] (.abort ^WebSocket (:socket client)))
          (.stop server))))
    (check! (.isStopped server) {:jetty-state (.getState server)})
    (prn {:jetty-state (.getState server)})))

(dotimes [attempt (or (some-> *command-line-args* first parse-long) 1)]
  (prn {:attempt (inc attempt)})
  (doseq [warm? [true false]] (probe! warm?)))

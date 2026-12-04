(require '[clojure.string :as str]
         '[tolglow.persistence :as persistence]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.transit :as transit])

(defn checked [expected actual context]
  (when-not (= expected actual)
    (throw (ex-info (str "Mismatch in " context) {:expected expected :actual actual})))
  actual)

(defn checked-period [expected actual context]
  (checked expected actual context)
  (checked true (ratio? actual) (str context " JVM type")))

(defn tick-until! [runtime reply time-ms]
  (let [deadline (+ (System/nanoTime) 15000000000)]
    (loop []
      (if (realized? reply)
        @reply
        (do (when (< deadline (System/nanoTime)) (throw (ex-info "Owner timed out" {:time-ms time-ms})))
            (show/tick! runtime time-ms)
            (Thread/sleep 5)
            (recur))))))

(defn post! [runtime app body time-ms]
  (let [reply (future
                (app {:request-method :post :uri "/api/modulation/bind"
                      :headers {"host" "localhost" "content-type" "application/transit+json"
                                "accept" "application/transit+json" "x-tolglow-form" "studio-v1"}
                      :body (java.io.StringReader. body)}))]
    (try (tick-until! runtime reply time-ms)
         (finally (future-cancel reply)))))

(defn read-period [app]
  (let [response (app {:request-method :get :uri "/api/state"
                       :headers {"host" "localhost" "accept" "application/transit+json"}})]
    (checked 200 (:status response) "GET /api/state")
    (checked true (str/includes? (:body response) "tolglow/ratio.v1") "Studio Transit response tag")
    (let [instance (first (:instances (transit/decode (:body response))))]
      (get-in instance [:parameter-sources :level :sources 0 :binding :period :beats]))))

(defn acceptance! []
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil :serial-effects? true})
        app (studio/handler runtime)
        file (str (System/getProperty "java.io.tmpdir") "/ratio-show.transit")]
    (try
      (let [launch (show/submit! runtime :command {:op :cue/launch :cue-id :ember})
            id (:instance-id (tick-until! runtime launch 0))]
        (checked true (string? id) "launched instance")
        (doseq [[period offset] [[1/4 10] [1/2 20] [1/3 30]]]
          (let [body (transit/encode {:instance-id id :param :level
                                      :binding {:type :lfo :waveform :triangle :period {:beats period}
                                                :from 0.1 :to 0.9}})
                response (post! runtime app body offset)]
            (checked true (str/includes? body "tolglow/ratio.v1") "Studio Transit request tag")
            (checked-period period (get-in (transit/decode-command body) [:binding :period :beats])
                            "Transit command decoder")
            (when-not (= 200 (:status response))
              (throw (ex-info "Studio refused binding" (update response :body transit/decode))))
            (checked :accepted (:status (transit/decode (:body response))) "POST receipt")
            (checked-period period
                            (get-in @(:state runtime) [:model :instances id :parameter-bindings :level
                                                      :binding :period :beats])
                            "committed owner period")
            (checked-period period (read-period app) "Studio projection period")))
        (show/save-show! runtime file)
        (let [saved (persistence/read-string (slurp file))]
          (checked-period 1/3 (get-in saved [:model :instances id :parameter-bindings :level
                                           :binding :period :beats])
                          "saved checkpoint period"))
        (let [receipt (tick-until! runtime (show/load-show! runtime file) 40)
              instances (get-in @(:state runtime) [:model :instances])
              restored (get-in (first (vals instances)) [:parameter-bindings :level :binding :period :beats])]
          (checked :accepted (:status receipt) "owner load receipt")
          (checked-period 1/3 restored "loaded checkpoint period")
          (checked-period 1/3 (read-period app) "Studio projection after load")))
      (prn {:studio-post-periods [1/4 1/2 1/3] :checkpoint-period 1/3 :result :passed})
      (finally (show/stop! runtime) (shutdown-agents)))))

(acceptance!)

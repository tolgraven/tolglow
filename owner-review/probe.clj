(ns tolglow.qa.owner-guard-review
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is run-tests testing]]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.transit :as transit])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]))

(def client (HttpClient/newHttpClient))

(def operator {:operator-id "repl/owner-guard-review"})

(defn model [runtime] (:model @(:state runtime)))

(defn stage [runtime] (first (show/staged-cues runtime)))

(defn tick-receipt [runtime time receipt]
  (let [deadline (+ (System/nanoTime) 8000000000)]
    (loop []
      (cond
        (realized? receipt) @receipt
        (< (System/nanoTime) deadline) (do (show/tick! runtime time) (Thread/sleep 5) (recur))
        :else (throw (ex-info "Owner receipt timeout" {:time time}))))))

(defn submit! [runtime time command]
  (tick-receipt runtime time (show/submit! runtime :command command operator)))

(defn post! [runtime port format time command]
  (let [request (merge {:epoch (:epoch (model runtime)) :runtime-id (:id runtime)
                        :source {:adapter "web" :session-id "stage-guard-probe"}} command)
        content-type (if (= :transit format) "application/transit+json" "application/json")
        body (if (= :transit format) (transit/encode request)
                (json/write-str (update request :op #(subs (str %) 1))))
        http-request (-> (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" port "/api/command")))
                         (.timeout (Duration/ofSeconds 8))
                         (.header "X-Tolglow-Form" "studio-v1")
                         (.header "Content-Type" content-type)
                         (.header "Accept" "application/transit+json")
                         (.POST (HttpRequest$BodyPublishers/ofString body))
                         (.build))]
    (tick-receipt runtime time
                  (future (let [response (.send client http-request (HttpResponse$BodyHandlers/ofString))]
                            [(.statusCode response) (transit/decode (.body response))])))))

(defn summarize [[http ack]] [http (:status ack) (:code ack)])

(defn malformed-retries [launch]
  [(update launch :expected-cue-version inc)
   (update launch :expected-effect-version inc)
   (dissoc launch :expected-cue-version)
   (dissoc launch :expected-effect-version)
   (update launch :stage-sequence inc)])

(defn launch-payload [stage]
  {:op :cue-stage/launch :stage-id (:stage-id stage) :stage-sequence (:sequence stage)
   :expected-cue-version (:cue-version stage) :expected-effect-version (:effect-version stage)})

(deftest all-loopback-command-routes-fence-an-old-opening
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil})
        {:keys [port stop!]} (studio/listen! runtime {:host "127.0.0.1" :port 0})
        post (partial post! runtime port)]
    (try
      (let [[_ original] (post :transit 10 {:op :cue-stage/open :cue-id :ember :stage-id "reused" :command-id "open-old"})
            old (:stage-sequence original)
            base {:stage-id "reused" :param :level :control-id "knob" :gesture-id "reused-gesture"}
            old-gesture (assoc base :stage-sequence old)
            open-again {:op :cue-stage/open :cue-id :ice :stage-id "reused" :command-id "open-new" }
            edit (assoc old-gesture :op :cue-stage/edit :command-id "edit-old" :value 0.8)
            original-edit (post :transit 15 edit)]
        (is (= [:accepted old] [(:status original) (:sequence (stage runtime))]))
        (is (= [200 :accepted nil] (summarize original-edit)))
        (is (= [200 :accepted nil] (summarize (post :json 20 (assoc old-gesture :op :cue-stage/cancel :command-id "cancel-old")))))
        (let [[_ reopened] (post :json 25 open-again)
              new (:stage-sequence reopened)
              new-gesture (assoc base :stage-sequence new)
              starting-level (get-in (stage runtime) [:params :level])]
          (is (< old new))
          (is (= [200 :accepted nil] (summarize (post :transit 30 (assoc new-gesture :op :gesture/begin :command-id "new-begin")))))
          (is (= [200 :accepted nil] (summarize (post :json 31 (assoc new-gesture :op :gesture/sample :command-id "new-sample"
                                                                           :sequence 1 :value 0.32)))))
          (is (= original-edit (post :transit 35 edit)) "An exact retry returns its historical receipt.")
          (is (= [422 :rejected :command-id-conflict]
                 (summarize (post :json 36 (assoc edit :stage-sequence new)))))
          (doseq [format [:json :transit]
                  [index operation] (map-indexed vector
                                      [{:op :cue-stage/edit :value 0.7}
                                       {:op :param/set :value 0.7}
                                       {:op :cue-stage/set :value 0.7}
                                       {:op :gesture/begin}
                                       {:op :gesture/sample :sequence 2 :value 0.75}
                                       {:op :gesture/end :last-sequence 1}
                                       {:op :gesture/cancel}
                                       {:op :cue-stage/launch}
                                       {:op :cue-stage/launch :grid {:bars 1}}
                                       {:op :cue-stage/cancel}])]
            (let [result (post format 40 (merge old-gesture operation {:command-id (str (name format) "-stale-" index)}))]
              (prn :ingress format (name (:op operation)) (summarize result))
              (is (= [422 :rejected :stage-replaced] (summarize result)) (str format operation))))
          (is (not= starting-level (get-in (stage runtime) [:params :level])))
          (is (= [new :staged 0.32] ((juxt :sequence :status #(get-in % [:params :level])) (stage runtime))))
          (is (empty? (:instances (model runtime))))
          (is (= [200 :accepted nil] (summarize (post :transit 45 (assoc new-gesture :op :gesture/end :command-id "new-end"
                                                                              :last-sequence 1)))))
          (let [launch (assoc (launch-payload (stage runtime)) :grid {:bars 1} :command-id "grid-launch")
                [status receipt] (post :transit 50 launch)
                [_ duplicate] (post :json 55 launch)]
            (prn :queued (select-keys receipt [:status :due-beat :command-id])
                 :duplicate (select-keys duplicate [:status :due-beat :command-id :duplicate?]))
            (is (= [200 :pending :pending true] [status (:status receipt) (:status duplicate) (:duplicate? duplicate)]))
            (doseq [wrong (malformed-retries launch)]
              (is (= [422 :rejected :command-id-conflict] (summarize (post :json 56 wrong)))))
            (let [[_ other-grid] (post :json 57 (assoc launch :grid {:beats 2}))]
              (prn :different-grid-same-id-while-pending (select-keys other-grid [:status :due-beat :duplicate?])))
            (is (empty? (:instances (model runtime))))
            (show/tick! runtime 2000)
            (let [fired (show/quantized-cue-status runtime "grid-launch")
                  [_ completed-retry] (post :transit 2010 launch)]
              (prn :fired (select-keys fired [:status :instance-id :admitted-at])
                   :completed-retry (select-keys completed-retry [:status :instance-id :stage-id]))
              (is (= :fired (:status fired)))
              (is (= [:accepted (:instance-id fired) "reused"]
                     ((juxt :status :instance-id :stage-id) completed-retry)))
              (is (= {:level 0.32} (:params (get-in (model runtime) [:instances (:instance-id fired)]))))
              (is (nil? (stage runtime)))
              (doseq [wrong (malformed-retries launch)]
                (is (= [422 :rejected :command-id-conflict] (summarize (post :transit 2015 wrong)))))
              (let [[_ other-grid] (post :transit 2016 (assoc launch :grid {:beats 2}))]
                (prn :different-grid-same-id-after-fire (select-keys other-grid [:status :instance-id])))
              (let [[_ reopened] (post :transit 2020 (assoc open-again :command-id "open-after-fired"))
                    actual (stage runtime)]
                (is (< new (:stage-sequence reopened)))
                (is (= completed-retry (second (post :json 2030 launch))))
                (is (= [422 :rejected :command-id-conflict]
                       (summarize (post :json 2040 (assoc launch :stage-sequence (:stage-sequence reopened))))))
                (is (= actual (stage runtime)))
                (is (= 1 (count (:instances (model runtime))))))))))
      (finally (stop!) (show/stop! runtime)))))

(deftest deferred-launch-uses-both-projected-versions
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil})
        {:keys [port stop!]} (studio/listen! runtime {:host "127.0.0.1" :port 0})
        post (partial post! runtime port)]
    (try
      (is (= [200 :accepted nil] (summarize (post :transit 5 {:op :cue-stage/open :stage-id "v" :cue-id :ember
                                                             :command-id "open-version"}))))
      (let [observed (launch-payload (stage runtime))
            current-cue (get-in (model runtime) [:registry :cues :ember])
            new-cue (-> current-cue (dissoc :version) (assoc :name "Ember Revised"))]
        (is (= :accepted (:status (submit! runtime 10 {:op :cue/put :cue new-cue
                                                       :expected-version (:version current-cue)}))))
        (is (not= (:expected-cue-version observed) (:cue-version (stage runtime))))
        (is (= (:expected-effect-version observed) (:effect-version (stage runtime))))
        (doseq [[format grid] [[:transit nil] [:json {:bars 1}]]]
          (let [ack (post format 15 (cond-> (assoc observed :command-id (str "old-cue-" (name format)))
                                       grid (assoc :grid grid)))]
            (prn :changed-cue format (summarize ack))
            (is (= [422 :rejected :stage-revised] (summarize ack)))))
        (let [after-cue (launch-payload (stage runtime))
              current-effect (get-in (model runtime) [:registry :effects :ember])
              effect (-> current-effect (update :version inc)
                         (assoc-in [:params :level :bounds] [0.0 0.5])
                         (assoc-in [:params :level :default] 0.25)
                         (assoc-in [:params :level :recommended] [0.15 0.45]))
              revised (tick-receipt runtime 20 (show/submit! runtime :definition {:kind :effects :definition effect}))]
          (is (= :accepted (:status revised)))
          (is (= (:expected-cue-version after-cue) (:cue-version (stage runtime))))
          (is (not= (:expected-effect-version after-cue) (:effect-version (stage runtime))))
          (doseq [[format grid] [[:json nil] [:transit {:bars 1}]]]
            (let [ack (post format 25 (cond-> (assoc after-cue :command-id (str "old-effect-" (name format)))
                                         grid (assoc :grid grid)))]
              (prn :changed-effect format (summarize ack))
              (is (= [422 :rejected :stage-revised] (summarize ack)))))
          (is (empty? (:instances (model runtime))))
          (is (empty? (:pending-cue-launches (show/snapshot runtime))))
          (let [approved (assoc (launch-payload (stage runtime)) :grid {:bars 1} :command-id "approved")
                [_ receipt] (post :transit 30 approved)]
            (is (= :pending (:status receipt)))
            (show/tick! runtime 2000)
            (is (= :fired (:status (show/quantized-cue-status runtime "approved")))))))
      (finally (stop!) (show/stop! runtime)))))

(let [result (run-tests 'tolglow.qa.owner-guard-review)]
  (prn :version (clojure-version) :result result)
  (shutdown-agents)
  (System/exit (if (zero? (+ (:fail result) (:error result))) 0 1)))

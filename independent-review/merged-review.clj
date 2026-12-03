(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as frame]
         '[clojure.data.json :as json]
         '[clojure.test :refer [deftest is run-tests]]
         '[tolglow.agent-observation :as observation]
         '[tolglow.agent-log :as log]
         '[tolglow.automation.prediction :as prediction]
         '[tolglow.automation.prediction-test :as forecast-test]
         '[tolglow.show :as show]
         '[tolglow.show.look-test]
         '[tolglow.agent-observation-test]
         '[tolglow.studio :as studio]
         '[tolglow.studio.access :as access]
         '[tolglow.transit :as transit])

(defn fixture-vector [runtime] (get-in @(:state runtime) [:model :rig :fixtures]))

(deftest capture-and-patch-change-between-call-and-render
  (let [packets (atom [])
        runtime (#'forecast-test/virtual-show packets)
        arguments {:cue-id "prospective" :params {:draw 0.8} :offsets [{:bars 1}]}
        http (studio/handler runtime)]
    (try
      (#'forecast-test/submit-at! runtime 0 :command {:op :cue/launch :cue-id :current})
      (show/tick! runtime 125)
      (let [call #(show/dispatch-tool! runtime "preview_look" arguments {})
            expected (call)
            start-patches (count @packets)
            original (fixture-vector runtime)
            replacement [(assoc (first original) :address 41 :position [-10 10 0] :groups [:replacement-a])
                         (assoc (second original) :address 45 :position [10 50 0] :groups [:replacement-b])]
            resolve observation/resolve-tool]
        (is (= "ok" (get expected "status")))
        (with-redefs [observation/resolve-tool
                      (fn [model tool args]
                        (#'forecast-test/submit-at! runtime 250 :rig {:fixtures replacement})
                        (is (identical? (fixture-vector runtime) (:fixtures @(:patch runtime))))
                        (resolve model tool args {}))]
          (is (= expected (call))))
        (is (= (inc start-patches) (count @packets)))
        (is (= (set [:replacement-a :replacement-b]) (into #{} (mapcat :groups) (fixture-vector runtime))))
        (is (not= (get-in expected ["id" "frame"]) (get-in (call) ["id" "frame"])))
        (is (= #{"replacement-a" "replacement-b"}
               (set (keys (get-in (call) ["baseline" "groups" "rows"])))))
        (let [request (fn [method headers data]
                        {:request-method method :uri "/api/agent/observation/preview"
                         :scheme :http :headers (merge {"host" "localhost" "content-type" "application/json"} headers)
                         :body (java.io.StringReader. (json/write-str data))})
              token "synthetic-room-operator-token"
              guarded (access/authenticated http token)
              route (fn [data] (http (request :post {} data)))
              status (fn [response] (get (json/read-str (:body response)) "status"))
              current (call)]
          (is (= 405 (:status (http (request :get {} arguments)))))
          (is (= 403 (:status (http (request :post {"origin" "http://example.invalid"} arguments)))))
          (is (= 401 (:status (guarded (request :post {} arguments)))))
          (is (= current (json/read-str (:body (guarded (request :post {"authorization" (str "Bearer " token)} arguments))))))
          (is (= 409 (:status (route (assoc arguments :runtime-id "other-session")))))
          (is (<= 400 (:status (route (assoc arguments :expected-epoch -1))) 499))
          (is (= "unavailable" (status (route (assoc arguments :cue-id "unpatched-typo")))))
          (is (= "unavailable" (status (route (assoc arguments :offsets [{:bars 0}])))))
          (let [too-many (mapv #(hash-map :beats %) (range 1 18))]
            (is (= "invalid-look-preview" (get (json/read-str (:body (route (assoc arguments :offsets too-many)))) "code"))))
          (let [transit-response (http (assoc (request :post {"content-type" "application/transit+json"
                                                             "accept" "application/transit+json"
                                                             "x-tolglow-form" "studio-v1"} arguments)
                                             :body (java.io.StringReader. (transit/encode arguments))))]
            (is (= current (transit/decode (:body transit-response)))))
          (let [snapshot @(:state runtime)
                before @packets]
            (dotimes [_ 2] (is (= current (call))))
            (is (identical? snapshot @(:state runtime)))
            (is (= before @packets)))
          (prn {:case :current-contract
                :milliseconds (status (route (assoc arguments :offsets [{:ms 125}])))
                :duration-conversion-overflow-status (:status (route (assoc arguments :offsets [{:bars 1.0E308}])))
                :replay-tool-class (#'log/tool-class "preview_look")
                :look-version (get current "v")})))
      (finally (show/stop! runtime)))))

(defn bare-look [groups]
  (let [fixture {:id :lamp :position [0 0 0] :universe 1 :address 1 :groups groups
                 :channels {:dimmer 1 :pan 2 :tilt 3}}
        patch (frame/compile-patch [fixture])
        output #(frame/resolve-contributions patch [{:kind :assignments :assignments
                                                      [{:target-id :lamp :attribute :dimmer :value %}]}])]
    {:state {:model {:show-id :vtest :frame-number 8 :rig {:fixtures [fixture]}} :output (output 0.0)}
     :runtime-id :reader :output output}))

(deftest delta-nulls-removals-and-membership-growth
  (let [input (bare-look [:test])
        store (observation/create-store)
        preview #(observation/look-preview store input {:forecast %})
        look0 (preview ((:output input) 1.0))
        look1 (preview {})
        snapshot (get look1 "baseline")
        candidate (get look1 "candidate")]
    (is (= {"look" (get look0 "candidate")} (observation/apply-delta {"look" (get look0 "baseline")} look0)))
    (let [dark (bare-look [:test])
          light (assoc-in dark [:state :output] ((:output dark) 1.0))
          reversed (observation/look-preview store light {:forecast ((:output dark) 0.0)})]
      (is (= {"look" (get reversed "candidate")}
             (observation/apply-delta {"look" (get reversed "baseline")} reversed)))
      (is (some (fn [[op path value]] (and (= "set" op) (= ["look" "groups" "rows" "test" 4] path) (nil? value)))
                (get reversed "changes"))))
    (is (= [["remove" ["look" "groups" "rows" "test"]]]
           (filter #(= "remove" (first %)) (get look1 "changes"))))
    (is (= {"look" candidate} (observation/apply-delta {"look" snapshot} look1)))
    (with-redefs [observation/max-changes 1]
      (let [fallback (preview ((:output input) 1.0))]
        (is (= [["set" ["look"] (get fallback "candidate")]] (get fallback "changes")))
        (is (= {"look" (get fallback "candidate")}
               (observation/apply-delta {"look" (get fallback "baseline")} fallback)))))
    (let [input (bare-look (mapv #(keyword (str "local-group-" %)) (range 4200)))
          preview (observation/look-preview (observation/create-store) input {:forecast ((:output input) 1.0)})
          payload (json/write-str preview)]
      (is (= "unavailable" (get preview "status")))
      (is (= "look-preview-too-large" (get preview "reason")))
      (is (not-any? #(contains? preview %) ["baseline" "candidate" "changes"]))
      (is (< (count payload) 512))
      (prn {:case :large-rig-known-group-count :groups 4200 :ops (count (get preview "changes"))
            :response-bytes (count payload)}))))

(let [{:keys [fail error]} (run-tests 'user 'tolglow.automation.prediction-test
                                     'tolglow.show.look-test 'tolglow.agent-observation-test)]
  (shutdown-agents)
  (System/exit (if (zero? (+ fail error)) 0 1)))

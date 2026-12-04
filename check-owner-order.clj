(require '[clojure.data.json :as json]
         '[tolglow.audio.stem-routes :as routes]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.studio.stem-routing-host-test])
(import '[java.io ByteArrayInputStream])

(defn expect [wanted actual]
  (when-not (= wanted actual)
    (throw (ex-info "Unexpected owner observation" {:wanted wanted :actual actual}))))

(defn accepted-command! [runtime command]
  (let [reply (show/submit! runtime command)]
    (show/tick! runtime 0.0)
    (expect :accepted (:status (deref reply 1000 :missing)))))

(defn post! [runtime handler path body time]
  (let [counter (:ingress-order runtime)
        before @counter
        identity {:runtime-id (:id runtime) :expected-epoch (get-in @(:state runtime) [:model :epoch])}
        request {:request-method :post :uri path :headers {"host" "localhost" "content-type" "application/json"}
                 :body (ByteArrayInputStream. (.getBytes (json/write-str (merge identity body)) "UTF-8"))}
        reply (future (handler request))]
    (loop [remaining 1000]
      (when-not (or (realized? reply) (locking (:lock runtime) (not= before @counter)))
        (when (zero? remaining) (throw (ex-info "Request never entered the queue" {:path path})))
        (Thread/sleep 1)
        (recur (dec remaining))))
    (show/tick! runtime time)
    (let [response (deref reply 2000 :timeout)]
      (expect 200 (:status response))
      (expect "accepted" (:status (json/read-str (:body response) :key-fn keyword))))))

(defn patch-state [runtime]
  (let [routing (get-in @(:state runtime) [:model :routing])]
    [(get-in routing [:spec :revision])
     (:enabled? routing)
     (-> routing :spec :destinations vals first :knob-id)]))

(defn prove [kind]
  (let [model ((deref #'tolglow.studio.stem-routing-host-test/model))
        runtime (show/create-runtime {:model model :workspace-options nil :recovery false :workers 1
                                      :sink {:send! (fn [_ _])}})
        atomic? (= :atomic-control kind)]
    (try
      (accepted-command! runtime {:op :knob/create :knob-id :a :name "Fixture A"})
      (accepted-command! runtime {:op :knob/create :knob-id :b :name "Fixture B"})
      (let [handler (studio/handler runtime)
            original (if (= :cue kind)
                       (routes/with-level-route nil :guitar :wash :level {})
                       (routes/with-knob-route nil :guitar :a {}))
            replacement (assoc (routes/with-knob-route nil :guitar :b {}) :revision 2)]
        (post! runtime handler "/api/patch/save"
               (cond-> {:source (pr-str original)} atomic? (assoc :enable? true)) 10.0)
        (let [after-first (patch-state runtime)]
          (expect [1 atomic? (when (not= :cue kind) :a)] after-first)
          (post! runtime handler "/api/patch/save" {:source (pr-str replacement)} 20.0)
          (post! runtime handler "/api/patch/enabled" {:enabled? false} 30.0)
          (let [after-replacement (patch-state runtime)]
            (expect [2 false :b] after-replacement)
            (when-not atomic?
              ;; This is the exact follow-up produced when the first Studio save reply arrives.
              (post! runtime handler "/api/patch/enabled" {:enabled? true} 40.0))
            (expect [2 (not atomic?) :b] (patch-state runtime))
            ((:features! (show/audio-callbacks runtime))
             {:time-ms 45.0 :stems {:guitar {:level 0.75 :onset-count 0}}
              :capture {:run-id "synthetic-race"}})
            (show/tick! runtime 46.0)
            (let [after-input (get-in @(:state runtime) [:model :knobs :knobs :b :value])]
              (expect (if atomic? 0.0 0.75) after-input)
              (prn {:flow kind :after-first after-first :replacement-disabled after-replacement
                    :after-first-receipt (patch-state runtime) :replacement-knob-after-input after-input})))))
      (finally (show/stop! runtime)))))

(try (doseq [kind [:knob :cue :atomic-control]] (prove kind))
     (finally (shutdown-agents)))

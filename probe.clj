(require '[clojure.test :as test]
         '[tolglow.audio.stem-routes :as stems]
         '[tolglow.demo :as demo]
         '[tolglow.event-subscribers :as subscribers]
         '[tolglow.persistence :as persistence]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.transit :as wire])

(def shared-id :routing/stem-kick)
(def shown (assoc-in (stems/onset-subscriber :kick :ember {:id shared-id :grid {:beats 1/4}})
                     [:actions 0 :launch] {:mode :one-shot}))
(def replacement (stems/onset-subscriber :kick :ice {:id shared-id :grid {:beats 1/2}}))
(def sentinel (stems/onset-subscriber :snare :flash))

(defn make-model [show-id definition]
  (-> (assoc (demo/model) :show-id show-id)
      (subscribers/configure {:op :save :subscriber definition})
      (subscribers/configure {:op :save :subscriber sentinel})))

(defn identity-fields [runtime]
  {:runtime-id (:id runtime)
   :expected-epoch (get-in @(:state runtime) [:model :epoch])})

(defn catalog [handler]
  (let [{:keys [status body]} (handler {:uri "/api/event-subscribers"
                                       :request-method :get
                                       :headers {"accept" "application/transit+json"}})]
    (assert (= status 200))
    (:subscribers (wire/decode body))))

(defn find-row [catalog id] (some #(when (= id (:id %)) %) catalog))

(defn send-owner! [runtime clock op payload]
  (let [receipt (show/submit! runtime op (wire/decode (wire/encode payload)))]
    (show/tick! runtime (swap! clock + 25))
    (deref receipt 1000 {:status :unsettled})))

(defn summary [rows]
  (mapv (fn [row] [(:id row) (get-in row [:actions 0 :select :ids 0])]) rows))

(defn check-remove! [runtime clock handler label fields expected-status expected-rows]
  (let [before (catalog handler)
        reply (send-owner! runtime clock :event-subscriber (merge {:op :remove} fields))
        after (catalog handler)]
    (prn {:case label :status (:status reply) :message (:message reply)
          :removed (vec (remove (set (summary after)) (summary before))) :remaining (summary after)})
    (test/is (= expected-status (:status reply)))
    (test/is (= expected-rows (set after)))))

(defn with-show [f]
  (let [packets (atom 0)
        runtime (show/create-runtime {:model (make-model "show-a" shown)
                                      :workspace-options nil :serial-effects? true
                                      :sink {:description {:type :memory}
                                             :send! (fn [_ _] (swap! packets inc))}})
        clock (atom 0)]
    (try
      (f runtime clock (studio/handler runtime))
      (prn {:captured-memory-packets @packets})
      (finally (show/stop! runtime)))))

(test/deftest delayed-old-show-catalog
  (with-show
    (fn [runtime clock handler]
      (let [identity-a (identity-fields runtime)
            displayed (find-row (catalog handler) shared-id)
            incoming (persistence/write-string (make-model "show-b" replacement))]
        (test/is (= shown displayed))
        (test/is (= :accepted (:status (send-owner! runtime clock :import (assoc identity-a :source incoming)))))
        (let [identity-b (identity-fields runtime)
              legacy-id (keyword (subs (str (:id displayed)) 1))]
          (prn {:replacement-show (get-in @(:state runtime) [:model :show-id])
                :epoch-a (:expected-epoch identity-a) :epoch-b (:expected-epoch identity-b)
                :displayed (summary [displayed]) :current (summary (catalog handler))})
          (test/is (= "show-b" (get-in @(:state runtime) [:model :show-id])))
          (test/is (not= identity-a identity-b))
          (test/is (= shared-id legacy-id))
          (check-remove! runtime clock handler :old-owner-refused
                         (assoc identity-a :id legacy-id :expected-subscriber displayed)
                         :rejected #{replacement sentinel})
          (check-remove! runtime clock handler :new-owner-expected-old-row-refused
                         (assoc identity-b :id legacy-id :expected-subscriber displayed)
                         :rejected #{replacement sentinel})
          (check-remove! runtime clock handler :legacy-old-row-removes-different-current-action
                         (assoc identity-b :id legacy-id)
                         :accepted #{sentinel}))))))

(test/deftest subscriber-edited-in-place
  (with-show
    (fn [runtime clock handler]
      (let [identity (identity-fields runtime)
            displayed (find-row (catalog handler) shared-id)]
        (test/is (= :accepted (:status (send-owner! runtime clock :event-subscriber
                                                    (assoc identity :op :save :subscriber replacement
                                                           :expected-subscriber displayed)))))
        (test/is (= identity (identity-fields runtime)))
        (check-remove! runtime clock handler :same-show-edited-row-refused
                       (assoc identity :id shared-id :expected-subscriber displayed)
                       :rejected #{replacement sentinel})
        (check-remove! runtime clock handler :legacy-same-show-deletes-edited-action
                       (assoc identity :id shared-id)
                       :accepted #{sentinel})
        (check-remove! runtime clock handler :expected-row-refuses-if-already-gone
                       (assoc identity :id shared-id :expected-subscriber replacement)
                       :rejected #{sentinel})))))

(test/deftest exact-catalog-definition-and-keyword-id
  (with-show
    (fn [runtime clock handler]
      (let [identity (identity-fields runtime)
            displayed (find-row (catalog handler) shared-id)
            ui-id (subs (str (:id displayed)) 1)]
        (test/is (keyword? (:id displayed)))
        (test/is (keyword? (get-in displayed [:actions 0 :op])))
        (test/is (ratio? (get-in displayed [:actions 0 :grid :beats])))
        (prn {:catalog-row displayed :typed-id (:id displayed) :ui-label ui-id})
        (check-remove! runtime clock handler :rendered-id-text-is-not-a-valid-server-id
                       (assoc identity :id ui-id :expected-subscriber displayed)
                       :rejected #{shown sentinel})
        (check-remove! runtime clock handler :stringified-nested-op-is-not-exact-definition
                       (assoc identity :id (:id displayed)
                              :expected-subscriber (assoc-in displayed [:actions 0 :op] "cue/launch"))
                       :rejected #{shown sentinel})
        (let [display-route (get-in (stems/routes [displayed] nil) [:kick :onsets 0])
              reconstructed (assoc displayed :actions (:actions display-route)
                                   :enabled? (:enabled? display-route))]
          (test/is (not (contains? (first (:actions display-route)) :launch)))
          (test/is (true? (:enabled? display-route)))
          (check-remove! runtime clock handler :display-route-is-not-exact-definition
                         (assoc identity :id (:id displayed) :expected-subscriber reconstructed)
                         :rejected #{shown sentinel}))
        (check-remove! runtime clock handler :fresh-complete-typed-catalog-row-removes-ember
                       (assoc identity :id (:id displayed) :expected-subscriber displayed)
                       :accepted #{sentinel})))))

(let [result (test/run-tests)]
  (shutdown-agents)
  (System/exit (if (zero? (+ (:fail result) (:error result))) 0 1)))

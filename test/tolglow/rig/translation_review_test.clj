(ns tolglow.rig.translation-review-test
  "Translation review (#889): planning on the review worker, the shared
  projection over the tolglow-xrig/1 record and operator edits logged as
  human decisions."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.translate-test :as translate-test]
            [tolglow.rig.translation-review :as review]
            [tolglow.rig.xrig :as xrig]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.transit :as transit])
  (:import (java.io ByteArrayInputStream)))

(defn- source-model
  "The translate test show plus a cue on the back pixel strip, a role the
  movers-pars rig does not have, so one role decision has candidates."
  []
  (update (#'translate-test/show-on (reference/model :pars-strip)) :registry registry/publish
          :cues {:id :strip :effect-id :wave :selector {:group-id :back.pixel}}))

(defn- with-runtime [f]
  (let [runtime (show/create-runtime {:model (source-model) :workspace-options nil})]
    (try (f runtime) (finally (show/stop! runtime)))))

(defn- planned [runtime]
  (let [id (:review-id (review/operate! runtime {:op :translation/plan :target :movers-pars}))]
    [id (review/await-ready runtime id 20000)]))

(deftest a-plan-lists-every-decision-the-translation-made
  (with-runtime
    (fn [runtime]
      (let [reply (review/operate! runtime {:op :translation/plan :target :movers-pars})
            ready (review/await-ready runtime (:review-id reply) 20000)
            direct (xrig/record (:model @(:state runtime)) :movers-pars)]
        (is (= [:accepted :planning] ((juxt :status :review-status) reply)))
        (is (= :ready (:status ready)))
        (is (= (get-in direct ["result" "digest"]) (:digest ready)) "the same record the REPL's xrig/record gives")
        (is (= (mapv #(get % "id") (get direct "decisions")) (mapv :key (:items ready))))
        (is (= (count (get-in direct ["report" "lost"])) (count (:lost ready)) (get-in ready [:counts :lost])))
        (is (every? #(= {:type :rules} (:actor %)) (:items ready)))
        (is (some #(= ["cue" "pair"] (:group %)) (:items ready)) "items are grouped by cue")
        (is (= ["to:back.beam"] (filter #{"to:back.beam"} (:alternatives (first (filter #(= "d-role-back.pixel" (:key %))
                                                                                         (:items ready)))))))
        (is (= (select-keys (:model @(:state runtime)) [:show-id :epoch :revision]) (:source ready)))))))

(deftest an-edit-is-a-human-decision-and-feedback-on-the-one-it-replaced
  (with-runtime
    (fn [runtime]
      (let [[id {:keys [items]}] (planned runtime)
            target (first items)
            reply (review/operate! runtime {:op :translation/decide :review-id id :decision (:key target)
                                            :edit {:choice :pin} :actor {:adapter :repl :session-id "s1"}}
                                   1234)
            after (review/projection runtime id)
            edited (first (filter #(= (:key target) (:key %)) (:items after)))
            human {:type :human :adapter :repl :session-id "s1"}]
        (is (= :accepted (:status reply)))
        (is (= human (:actor edited)))
        (is (= {:choice :pin} (:edit edited)))
        (is (= {:class (:class target) :reason (:reason target) :choice (:choice target) :by "rule"} (:replaced edited)))
        (is (= [{:replaces (:key target) :edit {:choice :pin} :actor human :at-ms 1234}]
               (:log after) (:feedback edited)))
        (is (= 1 (get-in after [:counts :edited])))
        (testing "refusals name their reason"
          (is (= :unknown-decision (:code (review/operate! runtime {:op :translation/decide :review-id id
                                                                   :decision "d-nope" :edit {:choice :pin}}))))
          (is (= :invalid-edit (:code (review/operate! runtime {:op :translation/decide :review-id id
                                                               :decision (:key target) :edit {:choice :candidate}}))))
          (is (= :not-a-candidate (:code (review/operate! runtime {:op :translation/decide :review-id id
                                                                  :decision "d-role-back.pixel"
                                                                  :edit {:choice :candidate :value "to:nowhere"}}))))
          (is (= :unknown-review (:code (review/operate! runtime {:op :translation/decide :review-id "x"
                                                                 :decision (:key target) :edit {:choice :pin}}))))
          (is (= :unknown-operation (:code (review/operate! runtime {:op :translation/burn})))))))))

(deftest picking-another-candidate-derives-its-dependants-again
  (with-runtime
    (fn [runtime]
      (let [[id before] (planned runtime)
            source (:model @(:state runtime))
            expected (-> (xrig/record source :movers-pars)
                         (xrig/choose "d-role-back.pixel" "to:back.beam")
                         (xrig/refresh source :movers-pars))
            reply (review/operate! runtime {:op :translation/decide :review-id id :decision "d-role-back.pixel"
                                            :edit {:choice :candidate :value "to:back.beam"}})
            after (review/projection runtime id)
            role (first (filter #(= "d-role-back.pixel" (:key %)) (:items after)))]
        (is (= :accepted (:status reply)))
        (is (= "to:back.beam" (:choice role)))
        (is (= (get-in expected ["result" "digest"]) (:digest after)))
        (is (not= (:digest before) (:digest after)) "the translated show changed")
        (is (not-any? :stale? (:items after)) "the dependants were derived again")))))

(deftest planning-a-slow-translation-does-not-delay-committed-frames
  (with-runtime
    (fn [runtime]
      (let [release (promise)
            derive! xrig/derive-record]
        (with-redefs [xrig/derive-record (fn [& args] @release (apply derive! args))]
          (try
           (let [id (:review-id (review/operate! runtime {:op :translation/plan :target :movers-pars}))
                durations (vec (for [i (range 20)]
                                 (let [start (System/nanoTime)]
                                   (show/tick! runtime (* 25.0 (inc i)))
                                   (/ (- (System/nanoTime) start) 1e6))))
                planning (review/projection runtime id)]
            (deliver release true)
            (is (= :planning (:status planning)) "the plan was still running through every frame")
            (is (= 500.0 (double (get-in @(:state runtime) [:model :time-ms]))) "every frame committed")
            (is (< (apply max durations) 1000.0) (str "frame durations " durations))
            (is (= :ready (:status (review/await-ready runtime id 20000)))))
           ;; A failed assertion must not leave the shared worker blocked.
           (finally (deliver release true))))))))

(deftest stretched-moves-unreachable-aims-and-stand-ins-are-flagged
  (let [flags #'review/flags]
    (is (= #{:stretched} (flags {"rule" "XR13" "reason" "solved-on-target"})))
    (is (= #{:unreachable} (flags {"rule" "XR13" "reason" "aim-path-refused"})))
    (is (= #{:stand-in} (flags {"rule" "XR8" "reason" "stand-in"})))
    (is (= #{} (flags {"rule" "XR4" "reason" "assigned"})))))

(deftest a-runtime-keeps-its-newest-reviews
  (with-runtime
    (fn [runtime]
      (let [ids (mapv #(:review-id (review/operate! runtime {:op :translation/plan :target :pars} %)) (range 6))]
        (is (= (subvec ids 2) (review/reviews-of runtime)))
        (is (nil? (review/projection runtime (first ids))))))))

(defn- post [app data mime]
  (let [response (app {:request-method :post :uri "/api/translation/review"
                       :headers {"host" "localhost" "accept" "application/transit+json" "content-type" mime}
                       :body (ByteArrayInputStream. (.getBytes ^String (transit/encode data) "UTF-8"))})]
    (assoc response :data (when (= 200 (:status response)) (transit/decode (:body response))))))

(deftest studio-sends-the-same-operations-and-reads-the-same-projection
  (with-runtime
    (fn [runtime]
      (let [app (studio/handler runtime)
            mime "application/transit+json"
            planned (:data (post app {:op :translation/plan :target :movers-pars} mime))
            id (:review-id planned)
            _ (review/await-ready runtime id 20000)
            read (:data (post app {:op :translation/projection :review-id id} mime))
            repl-read (review/projection runtime id)
            decided (:data (post app {:op :translation/decide :review-id id :decision "d-role-back.pixel"
                                      :edit {:choice :candidate :value "to:back.beam"}
                                      :actor {:type :rules :adapter :repl}} mime))
            after (review/projection runtime id)]
        (is (= [:accepted :planning] ((juxt :status :review-status) planned)))
        (is (= repl-read read)
            "the Studio read is the REPL projection, before the edit")
        (is (= :accepted (:status decided)))
        (is (= {:type :human :adapter :studio}
               (:actor (first (filter #(= "d-role-back.pixel" (:key %)) (:items after)))))
            "a Studio edit is a human decision by the Studio operator, whatever actor the client names")
        (is (= :invalid-target (:code (:data (post app {:op :translation/plan :target {:rig {}}} mime))))
            "Studio plans onto named reference rigs only")
        (is (= [id] (mapv :review-id (:reviews (:data (post app {:op :translation/reviews} mime))))))
        (is (= :unknown-review (:code (:data (post app {:op :translation/projection :review-id "nope"} mime)))))
        (is (= 415 (:status (post app {:op :translation/plan :target :pars} "application/json")))
            "the route takes typed Transit only")))))

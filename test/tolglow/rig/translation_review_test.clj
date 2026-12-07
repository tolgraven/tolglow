(ns tolglow.rig.translation-review-test
  "Translation review (#889): planning on the review worker, the shared
  projection over the tolglow-xrig/1 record and operator edits logged as
  human decisions."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.persistence :as persistence]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.translate-test :as translate-test]
            [tolglow.rig.translation-review :as review]
            [tolglow.rig.xrig :as xrig]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.transit :as transit])
  (:import (java.io ByteArrayInputStream File)))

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

(deftest a-lost-edit-drops-the-cue-from-audition-and-apply
  (with-runtime
    (fn [runtime]
      (let [[id {:keys [items]}] (planned runtime)
            cue-item (first (filter #(= "cue" (first (:group %))) items))
            cue-id (keyword (second (:group cue-item)))
            reply (review/operate! runtime {:op :translation/decide :review-id id :decision (:key cue-item)
                                            :edit {:choice :lost}})
            record (:record (get @(#'review/held runtime) id))]
        (is (= :accepted (:status reply)))
        (is (= "lost" (get (first (filter #(= (xrig/drop-decision-id cue-id) (get % "id")) (get record "decisions"))) "chosen")))
        (is (nil? (get-in (#'review/translated-show (get @(#'review/held runtime) id)) [:registry :cues cue-id])))
        (is (= :cannot-drop (:code (review/operate! runtime {:op :translation/decide :review-id id
                                                             :decision "d-role-back.pixel" :edit {:choice :lost}}))))
        (is (= :cannot-drop (:code (review/operate! runtime {:op :translation/decide :review-id id
                                                             :decision (xrig/drop-decision-id cue-id)
                                                             :edit {:choice :lost}}))) "a drop is not dropped again")))))

(deftest pin-and-confirm-hold-the-current-answer-as-a-human-choice
  (with-runtime
    (fn [runtime]
      (let [[id _] (planned runtime)
            decision (fn [] (first (filter #(= "d-role-back.pixel" (get % "id"))
                                           (get-in @(#'review/held runtime) [id :record "decisions"]))))
            before (decision)]
        (is (= "rule" (get before "by")))
        (is (= :accepted (:status (review/operate! runtime {:op :translation/decide :review-id id
                                                            :decision "d-role-back.pixel" :edit {:choice :pin}}))))
        (is (= [(get before "chosen") "human"] [(get (decision) "chosen") (get (decision) "by")])
            "a refresh now keeps it while it stays a candidate")))))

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

(deftest a-plan-takes-the-venue-signals-the-operator-asserts
  (with-runtime
    (fn [runtime]
      (is (= :invalid-signals (:code (review/operate! runtime {:op :translation/plan :target :movers-pars
                                                               :signals [42]}))))
      (let [id (:review-id (review/operate! runtime {:op :translation/plan :target :movers-pars
                                                     :signals ["audio/low-rms" :audio/energy]}))
            ready (review/await-ready runtime id 20000)
            record (:record (get @(#'review/held runtime) id))]
        (is (= :ready (:status ready)))
        (is (= {"asserted" true "signals" {"audio/energy" "audio" "audio/low-rms" "audio"}}
               (get-in record ["target" "inventory"])))))))

(deftest stretched-moves-unreachable-aims-and-stand-ins-are-flagged
  (let [flags #'review/flags]
    (is (= #{:stretched} (flags {"rule" "XR13" "reason" "solved-on-target"})))
    (is (= #{:unreachable} (flags {"rule" "XR13" "reason" "aim-path-refused"})))
    (is (= #{:stand-in} (flags {"rule" "XR8" "reason" "stand-in"})))
    (is (= #{:stand-in} (flags {"kind" "signal" "rule" "XJ10" "reason" "no-signal-of-that-meaning"
                                "chosen" "stand-in:gated:audio/energy"})))
    (is (= #{} (flags {"kind" "signal" "rule" "XJ10" "chosen" "substitute:audio/low-rms"})))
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
        (testing "a Studio apply keeps the document for download and writes no file"
          (let [file (File/createTempFile "studio-apply" ".transit")
                _ (.delete file)
                applied (:data (post app {:op :translation/apply :review-id id :path (str file)} mime))
                download (app {:request-method :get :uri "/api/translation/review/document"
                               :query-string (str "review-id=" id) :headers {"host" "localhost"}})]
            (is (= :accepted (:status applied)))
            (is (nil? (:path applied)))
            (is (not (.exists file)) "Studio cannot name a host path")
            (is (= 200 (:status download)))
            (is (= (review/document runtime id) (:body download)))
            (is (= 404 (:status (app {:request-method :get :uri "/api/translation/review/document"
                                      :query-string "review-id=nope" :headers {"host" "localhost"}}))))))
        (is (= [id] (mapv :review-id (:reviews (:data (post app {:op :translation/reviews} mime))))))
        (is (= :unknown-review (:code (:data (post app {:op :translation/projection :review-id "nope"} mime)))))
        (is (= 415 (:status (post app {:op :translation/plan :target :pars} "application/json")))
            "the route takes typed Transit only")))))

(defn- ticking
  "Run f on another thread while frames tick here, as an owner loop would;
  an audition waits for the owner to stage it."
  [runtime t0 f]
  (let [result (future (f))]
    (loop [t t0]
      (if (or (realized? result) (> t (+ t0 20000)))
        [(deref result 100 ::missing) t]
        (do (show/tick! runtime t) (Thread/sleep 2) (recur (+ t 25.0)))))))

(deftest an-audition-plays-the-translation-on-the-target-rig-and-apply-writes-a-new-show
  (let [packets (atom [])
        runtime (show/create-runtime {:model (source-model) :workspace-options nil
                                      :audition {:max-live-share ##Inf}
                                      :sink {:send! (fn [universes _] (swap! packets conj (update-vals universes vec)))}})]
    (try
      (let [launched (show/submit! runtime :command {:op :cue/launch :cue-id :wave :launch {:mode :persistent}
                                                     :source {:adapter :repl :session-id "t"}})
            _ (show/tick! runtime 25.0)
            _ (is (= :accepted (:status (deref launched 2000 nil))))
            [id ready] (planned runtime)
            target-heads (set (map :id (get-in (reference/model :movers-pars) [:rig :fixtures])))
            live-before (do (dotimes [i 4] (show/tick! runtime (+ 50.0 (* 25 i)))) (peek @packets))
            [staged t] (ticking runtime 200.0 #(review/operate! runtime {:op :translation/audition :review-id id
                                                                          :actor {:adapter :repl :session-id "t"}}))]
        (is (= :ready (:status ready)))
        (is (= :accepted (:status staged)) (pr-str staged))
        (is (= [:wave] (:cue-ids staged)) "the cue running when it was planned")
        (dotimes [i 6] (show/tick! runtime (+ t (* 25 i))) (show/await-audition runtime 5000))
        (let [draft (show/scene-draft runtime)
              {:keys [target-order fields]} (get-in @(:scene-draft runtime) [:frame :output :compact])]
          (is (= :auditioning (:status draft)))
          (is (= {:kind :translation :review-id id :target :movers-pars} (select-keys (get-in draft [:draft :preview]) [:kind :review-id :target])))
          (is (pos? (get-in draft [:frames :rendered])))
          (is (= target-heads (set target-order)) "the audition renders the target rig's heads")
          (is (some pos? (seq (get-in fields [:intensity :values]))) "with the launched cue lighting them")
          (is (= live-before (peek @packets)) "live output keeps the committed frame")
          (is (nil? (:draft-output (show/snapshot runtime))) "the live rig's Room does not draw another rig's heads")
          (let [{{:keys [source target]} :look} (review/request runtime {:op :translation/look :review-id id})]
            (is (= target-heads (set (map :id (get-in target [:rig :fixtures])))) "the target look is on the target rig")
            (is (seq (get-in target [:output :values])))
            (is (every? target-heads (keys (get-in target [:output :values]))))
            (is (= (get-in @(:state runtime) [:model :rig]) (:rig source)) "the source look is the live show")
            (is (seq (get-in source [:output :values])))
            (is (nil? (:look (review/request runtime {:op :translation/look :review-id "other"})))))
          (is (= :translation (get-in (show/snapshot runtime) [:scene-draft :draft :preview :kind])))
          (is (= [:wave] (get-in (review/projection runtime id) [:audition :cue-ids]))))
        (testing "another Room draft cannot replace it without a discard"
          (let [reply (show/submit! runtime :command {:op :scene-draft/stage :draft-id "scene" :operations []
                                                      :source {:adapter :studio :session-id "t"}})]
            (show/tick! runtime 1000.0)
            (is (= :draft-active (:code (deref reply 2000 nil))))))
        (testing "cue IDs are checked, and a review ends only its own audition"
          (is (= :invalid-cues (:code (review/operate! runtime {:op :translation/audition :review-id id :cue-ids :wave}))))
          (let [revision (:revision (:model @(:state runtime)))
                other (show/submit! runtime :translation-audition {:op :discard :review-id "other"})]
            (show/tick! runtime 1050.0)
            (is (false? (:discarded? (deref other 2000 nil))))
            (is (= :auditioning (:status (show/scene-draft runtime))))
            (is (= revision (:revision (:model @(:state runtime)))) "staging and discarding never change the show")))
        (let [[ended] (ticking runtime 1100.0 #(review/operate! runtime {:op :translation/audition :review-id id :discard? true}))]
          (is (= [:accepted true] ((juxt :status :discarded?) ended)))
          (is (nil? (show/scene-draft runtime)))
          (is (nil? (:look (review/request runtime {:op :translation/look :review-id id}))) "no look once the audition ends")
          (is (nil? (:audition (review/projection runtime id)))))
        (testing "apply writes a new show document with the record and leaves the running show"
          (let [file (File/createTempFile "translated" ".transit")
                before (:model @(:state runtime))
                applied (review/operate! runtime {:op :translation/apply :review-id id :path (str file)})
                document (persistence/read-string (slurp file))]
            (is (= :accepted (:status applied)) (pr-str applied))
            (is (= (:digest ready) (:digest applied)))
            (is (= (slurp file) (review/document runtime id)))
            (is (= target-heads (set (map :id (get-in document [:model :rig :fixtures])))))
            (is (= (get-in ready [:record-id]) (get-in (xrig/saved-record (:model document)) ["id"])))
            (is (identical? before (:model @(:state runtime))))
            (is (= (:digest ready) (get-in (review/projection runtime id) [:applied :digest])))
            (is (= :accepted (:status (review/operate! runtime {:op :translation/decide :review-id id
                                                                 :decision "d-role-back.pixel" :edit {:choice :pin}}))))
            (is (nil? (review/document runtime id)) "an edit after apply drops the document it outdated")
            (is (nil? (:applied (review/projection runtime id))))
            (.delete file))))
      (finally (show/stop! runtime)))))

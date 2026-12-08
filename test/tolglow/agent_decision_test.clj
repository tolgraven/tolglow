(ns tolglow.agent-decision-test
  "One agent decision through the real show owner (#853): its parts apply in
  order or not at all, a repeated delivery returns the first receipt, and
  scope, millisecond and stale-basis refusals happen before the owner."
  (:require [afterglow.control.model :as control]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [tolglow.agent-decision :as decision]
            [tolglow.agent-observation :as observation]
            [tolglow.integrations.agent-wire :as wire]
            [tolglow.show :as show]))

(defn- runtime []
  (show/create-runtime
   {:model (control/new-show
            {:show-id :decision-test
             :transport {:beat 0.0 :bpm 120.0 :playing? true :meter {:beats-per-bar 4 :bars-per-phrase 4}}
             :registry {:effects {:wash {:id :wash :version 1 :category :light
                                         :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                                         :outputs {:dimmer {:op :param :key :level}}}}
                        :cues {:wash {:id :wash :effect-id :wash :version 1}}}
             :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
    :sink {:send! (fn [_ _])} :workspace-options nil :serial-effects? true}))

(defn- decide-at! [rt time-ms d opts]
  (let [result (future (decision/decide! rt d opts))]
    (loop [n 0]
      (when (and (not (realized? result)) (< n 200))
        (show/tick! rt (+ time-ms n)) (Thread/sleep 2) (recur (inc n))))
    (deref result 2000 ::timeout)))

(def ^:private control #{:control})

(defn- upcoming [rt] (mapv :event-id (:upcoming (show/schedule rt))))

(defn- upcoming-ids [rt] (mapv (comp str :event-id) (:upcoming (show/schedule rt))))

(defn- set-mood [id bar value] {:op :variable/set :id id :at {:bar bar} :variable :mood :value value})

(deftest a-decision-applies-cancel-move-and-post-in-order
  (let [rt (runtime)]
    (try
      (let [first-plan (decide-at! rt 10 {:id "d1" :events [(set-mood "a" 4 1) (set-mood "b" 5 2) (set-mood "c" 6 3)]}
                                   {:session "chat" :scopes control})]
        (is (= :accepted (:status first-plan)) (pr-str first-plan))
        (is (= ["a" "b" "c"] (upcoming rt))))
      (let [revised (decide-at! rt 300 {:id "d2"
                                        :cancel [{:event-ids ["a"]}]
                                        :move [{:event-id "b" :at {:bar 8}}]
                                        :events [(set-mood "d" 7 4)]}
                                {:session "chat" :scopes control})]
        (is (= :accepted (:status revised)) (pr-str revised))
        (is (= ["a"] (:cancelled revised)))
        (is (= [{:event-id "b" :due-beat 32.0}] (mapv #(update % :due-beat double) (:moved revised))))
        (is (= ["d"] (:event-ids revised)))
        (is (= #{"b" "c" "d"} (set (upcoming rt)))))
      (testing "one failing part refuses the whole decision and changes nothing"
        (let [before (show/schedule rt)
              refused (decide-at! rt 600 {:id "d3"
                                          :cancel [{:event-ids ["c"]}]
                                          :move [{:event-id "missing" :at {:bar 9}}]}
                                  {:session "chat" :scopes control})]
          (is (= :rejected (:status refused)))
          (is (re-find #"move 0" (:message refused)) (:message refused))
          (is (= (:upcoming before) (:upcoming (show/schedule rt))) "the cancel part did not apply")))
      (testing "a repeated decision ID returns the first receipt and applies nothing twice"
        (let [again (decide-at! rt 900 {:id "d2"
                                        :cancel [{:event-ids ["a"]}]
                                        :move [{:event-id "b" :at {:bar 8}}]
                                        :events [(set-mood "d" 7 4)]}
                                {:session "chat" :scopes control})
              reused (decide-at! rt 950 {:id "d2" :events [(set-mood "e" 9 5)]} {:session "chat" :scopes control})]
          (is (= ["d"] (:event-ids again)) (pr-str again))
          (is (= [:rejected :command-id-conflict] ((juxt :status :code) reused)) "the same ID with other parts is refused")
          (is (= #{"b" "c" "d"} (set (upcoming rt))))))
      (testing "an over-quota decision is refused by name and applies nothing"
        (let [before (show/schedule rt)
              many (decide-at! rt 1100 {:id "q1" :cancel [{:event-ids ["c"]}]
                                        :events (mapv #(set-mood (str "q" %) 20 %) (range 9))}
                               {:session "chat" :scopes control})]
          (is (= [:rejected :rate-limited] ((juxt :status :code) many)) (pr-str many))
          (is (= (:upcoming before) (:upcoming (show/schedule rt))) "the cancel part did not apply")))
      (testing "an agent cannot cancel another session's events in a decision"
        (let [other (decide-at! rt 1200 {:id "o1" :cancel [{:event-ids ["c"]}] :events [(set-mood "o" 9 1)]}
                                {:session "other" :scopes control})]
          (is (= :rejected (:status other)) "a replacement must not run beside an event it could not cancel")
          (is (re-find #"cancel 0: No pending event of yours" (:message other)))
          (is (some #{"c"} (upcoming rt)))
          (is (not (some #{"o"} (upcoming rt))))))
      (testing "a keyword session is the same session as its name"
        (is (= ["c"] (:cancelled (decide-at! rt 1300 {:id "k1" :cancel [{:event-ids ["c"]}]} {:session :chat :scopes control})))))
      (testing "free-form values may hold an :ms key; timing may not"
        (is (= :accepted (:status (decide-at! rt 1400 {:id "v1" :events [{:op :variable/set :id "v" :at {:bar 9} :variable :latency
                                                                          :value {:ms 20}}]}
                                              {:session "chat" :scopes control}))))
        (is (= :accepted (:status (decide-at! rt 1500 {:id "v2" :events [{:op :variable/set :id "w" :delay {:beats 2}
                                                                          :variable :mood :value 1}]}
                                              {:session "chat" :scopes control})))
            "a musical :delay is timing"))
      (finally (show/stop! rt)))))

(deftest the-next-observation-joins-outcomes-to-decisions
  (let [rt (runtime)
        feedback (fn [session] (observation/feedback-section (:model @(:state rt)) {:session session :salt "salt"}))]
    (try
      (is (= :accepted (:status (decide-at! rt 10 {:id "d1" :events [{:op :variable/set :id "now" :variable :mood :value 1}
                                                                      (set-mood "later" 8 2)]}
                                            {:session "chat" :scopes #{:control :immediate}}))))
      (is (= :accepted (:status (decide-at! rt 300 {:id "d2" :cancel [{:event-ids ["later"]}]} {:session "chat" :scopes control}))))
      (is (= [{"decision" "d1" "event" "now" "status" "fired"} {"decision" "d1" "event" "later" "status" "cancelled"}]
             (mapv #(dissoc % "at_beat" "reason") (feedback "chat"))))
      (is (= [] (feedback "other")) "another session sees none of them")
      (testing "a ramp's own outcome keeps the decision too"
        (is (= :accepted (:status (decide-at! rt 600 {:id "d3" :events [{:op :variable/set :id "seed" :variable :energy :value 0.0 :at {:bar 1}}
                                                                       {:op :param/ramp :id "fade" :target :variable :variable :energy
                                                                        :to 1.0 :over {:beats 1} :at {:bar 1}}]}
                                              {:session "chat" :scopes control}))))
        (doseq [t (range 700 4000 100)] (show/tick! rt t))
        (is (= [["seed" "fired"] ["fade" "fired"] ["fade" "completed"]]
               (for [e (feedback "chat") :when (= "d3" (get e "decision"))] [(get e "event") (get e "status")]))
            (pr-str (filter #(= "fade" (:event-id %)) (:recent (show/schedule rt))))))
      (is (not (re-find #"chat" (pr-str (feedback "chat")))) "no session ID is projected")
      (finally (show/stop! rt)))))

(deftest host-checks-refuse-before-the-owner
  (let [rt (runtime)
        codes #(set (map :code (:errors %)))]
    (try
      (is (= #{:out-of-scope} (codes (decide-at! rt 10 {:id "s1" :events [(set-mood "a" 4 1)]} {:session "s" :scopes #{}}))))
      (is (= #{:out-of-scope}
             (codes (decide-at! rt 20 {:id "s2" :events [{:op :cue/launch :id "now" :cue-id :wash}]}
                                {:session "s" :scopes control})))
          "an untimed launch needs the immediate scope")
      (is (= :accepted (:status (decide-at! rt 30 {:id "s3" :events [{:op :cue/launch :id "now" :cue-id :wash}]}
                                            {:session "s" :scopes #{:control :immediate}}))))
      (is (= #{:milliseconds}
             (codes (decide-at! rt 40 {:id "s4" :events [{:op :param/ramp :id "r" :at {:bar 4} :cue-id :wash :param :level
                                                          :to 1.0 :over {:ms 500}}]}
                                {:session "s" :scopes control}))))
      (testing "master and blackout writes are refused by name"
        (doseq [[id event] [["m1" {:op :master/set :id "m" :value 0.2 :at {:bar 4}}]
                            ["m2" {:op :blackout/set :id "b" :value true :at {:bar 4}}]
                            ["m3" {:op :param/ramp :id "r" :target :master :to 0.0 :over {:beats 4} :at {:bar 4}}]]]
          (let [ack (decide-at! rt 45 {:id id :events [event]} {:session "s" :scopes control})]
            (is (= [:rejected :human-authority] [(:status ack) (:code ack)]) (pr-str ack)))))
      (is (= #{:invalid-decision} (codes (decide-at! rt 50 {:id "bad id!" :events [(set-mood "x" 4 1)]} {:session "s" :scopes control}))))
      (testing "a basis that no longer holds is refused as stale"
        (is (= :accepted (:status (decide-at! rt 60 {:id "s5" :events [(set-mood "y" 6 1)]} {:session "s" :scopes control}))))
        (let [model (:model @(:state rt))
              record (wire/request-record "req-1" (wire/request-basis model {:adapter :agent :session-id "s"} "o-1"))
              reply (show/cancel-events! rt {:event-ids ["y"]})]
          (show/tick! rt 400)
          (is (= :accepted (:status (deref reply 1000 ::missing))))
          (let [stale (decide-at! rt 500 {:id "s6" :events [(set-mood "z" 7 1)]} {:session "s" :scopes control :record record})]
            (is (= :stale-basis (:code stale)) (pr-str stale))
            (is (not (some #{"z"} (upcoming rt)))))))
      (finally (show/stop! rt)))))

(defn- budget [rt] (get-in @(:state rt) [:model :settings :lighting-budget]))

(deftest configure-parts-apply-with-the-rest-or-not-at-all
  (let [rt (runtime)
        configure #{:control :configure}
        operator! (fn [t values]
                    (let [reply (show/submit! rt :settings {:scope :lighting-budget :values values})]
                      (show/tick! rt t)
                      (deref reply 1000 ::missing)))]
    (try
      (is (= :accepted (:status (operator! 5 {:enabled? true :global {:limit 0.8}}))))
      (testing "a configure part and a post commit together"
        (let [ack (decide-at! rt 10 {:id "c1" :configure [{:kind :budget :request {:limit 0.6}}]
                                     :events [(set-mood "after" 4 1)]}
                              {:session "s" :scopes configure})]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= [:budget] (mapv :kind (:configured ack))) "the receipt says what each part did")
          (is (= 0.6 (get-in (budget rt) [:global :limit])))
          (is (some #{"after"} (upcoming rt)))))
      (testing "a repeated decision returns the first receipt and applies nothing twice"
        (let [revision (:revision (:model @(:state rt)))
              again (decide-at! rt 20 {:id "c1" :configure [{:kind :budget :request {:limit 0.6}}]
                                       :events [(set-mood "after" 4 1)]}
                                {:session "s" :scopes configure})]
          (is (= :accepted (:status again)))
          (is (= revision (:revision (:model @(:state rt)))))))
      (testing "a refused configure part refuses the whole decision with its path"
        (let [before (budget rt)
              ack (decide-at! rt 30 {:id "c2" :configure [{:kind :budget :request {:limit 0.95}}]
                                     :events [(set-mood "never" 5 1)]}
                              {:session "s" :scopes configure})]
          (is (= :rejected (:status ack)) (pr-str ack))
          (is (= :agent-budget-loosening (:code ack)) "the part's own code is on the ack")
          (is (= [:configure 0] (get-in ack [:details :path])) (pr-str ack))
          (is (= before (budget rt)))
          (is (not (some #{"never"} (upcoming rt))))))
      (testing "a failing schedule part rolls back the configure parts before it"
        (let [before (budget rt)
              ack (decide-at! rt 40 {:id "c3" :configure [{:kind :budget :request {:limit 0.4}}]
                                     :cancel [{:event-ids ["no-such-event"]}]}
                              {:session "s" :scopes configure})]
          (is (= :rejected (:status ack)) (pr-str ack))
          (is (= before (budget rt)))))
      (testing "host checks: the configure scope, timed non-auto parts, unknown kinds, milliseconds"
        (let [codes #(set (map :code (:errors %)))]
          (is (= #{:out-of-scope} (codes (decide-at! rt 50 {:id "c4" :configure [{:kind :budget :request {:limit 0.5}}]}
                                                     {:session "s" :scopes control}))))
          (is (= #{:timed-configure-unsupported}
                 (codes (decide-at! rt 60 {:id "c5" :configure [{:kind :budget :request {:limit 0.5} :at "next-bar"}]}
                                    {:session "s" :scopes configure}))))
          (is (= #{:invalid-configure} (codes (decide-at! rt 70 {:id "c6" :configure [{:kind :rig :request {}}]}
                                                          {:session "s" :scopes configure}))))
          (is (= #{:milliseconds}
                 (codes (decide-at! rt 80 {:id "c7" :configure [{:kind :auto :request {:enabled? true :interval {:ms 500}}}]}
                                    {:session "s" :scopes configure}))))
          (is (= #{:milliseconds}
                 (codes (decide-at! rt 85 {:id "c8" :configure [{:kind :auto :request {:enabled? true :interval-ms 500
                                                                                     :launch {:duration-ms 200}}}]}
                                    {:session "s" :scopes configure}))))
          (doseq [[id parts] [["c9" ["budget"]] ["c10" [{:kind :budget :request "x"}]] ["c11" {:kind :budget}]
                              ["c12" (vec (repeat 9 {:kind :budget :request {:limit 0.5}}))]]]
            (is (= #{:invalid-configure} (codes (decide-at! rt 90 {:id id :configure parts} {:session "s" :scopes configure})))
                (pr-str parts)))))
      (testing "configure_auto's {:configuration ..} shape starts auto"
        (let [ack (decide-at! rt 100 {:id "c13" :configure [{:kind :auto :request {:configuration {:enabled? true :interval {:bars 1}}}}]}
                              {:session "s" :scopes configure})]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (true? (get-in @(:state rt) [:model :auto :enabled?])))))
      (testing "a decision with a basis may configure: the basis is checked before the parts"
        (let [model (:model @(:state rt))
              record (wire/request-record "req-c" (wire/request-basis model {:adapter :agent :session-id "s"} "o-c"))
              ack (decide-at! rt 110 {:id "c14" :configure [{:kind :budget :request {:limit 0.5}}]} {:session "s" :scopes configure
                                                                                                    :record record})]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= 0.5 (get-in (budget rt) [:global :limit])))))
      (finally (show/stop! rt)))))

(def ^:private drift
  {:id "agent/drift" :version 1 :name "Drift"
   :params {:level {:type :number :default 0.4 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(deftest author-parts-publish-before-the-rest
  (let [rt (runtime)
        author #{:control :author-data}
        registry #(get-in @(:state rt) [:model :registry])]
    (try
      (testing "an effect and its cue publish, then the post launches the cue"
        (let [ack (decide-at! rt 10 {:id "a1" :author [{:kind :effect :definition drift}
                                                      {:kind :cue :cue {:id "agent/drift" :effect-id "agent/drift" :version 1}}]
                                     :events [{:op :cue/launch :id "drift-in" :cue-id "agent/drift" :at {:bar 4}}]}
                              {:session "s" :scopes author})]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= 2 (count (:authored ack))))
          (is (get-in (registry) [:effects "agent/drift"]))
          (is (get-in (registry) [:cues "agent/drift"]))
          (is (some #{"drift-in"} (upcoming rt)))))
      (testing "a repeated decision publishes nothing again"
        (let [version (get-in (registry) [:effects "agent/drift" :version])
              again (decide-at! rt 20 {:id "a1" :author [{:kind :effect :definition drift}
                                                         {:kind :cue :cue {:id "agent/drift" :effect-id "agent/drift" :version 1}}]
                                       :events [{:op :cue/launch :id "drift-in" :cue-id "agent/drift" :at {:bar 4}}]}
                                {:session "s" :scopes author})]
          (is (= :accepted (:status again)))
          (is (= [:effect :cue] (mapv :kind (:authored again))) "a repeat still lists what it published")
          (is (= version (get-in (registry) [:effects "agent/drift" :version])))))
      (testing "the same decision ID with a changed definition is a conflict, not the old receipt"
        (let [changed (decide-at! rt 25 {:id "a1" :author [{:kind :effect :definition (assoc-in drift [:params :level :default] 0.8)}
                                                           {:kind :cue :cue {:id "agent/drift" :effect-id "agent/drift" :version 1}}]
                                         :events [{:op :cue/launch :id "drift-in" :cue-id "agent/drift" :at {:bar 4}}]}
                                  {:session "s" :scopes author})]
          (is (= :command-id-conflict (:code changed)))))
      (testing "with a basis, the decision's own publications do not make it stale"
        (let [model (:model @(:state rt))
              record (wire/request-record "req-a" (wire/request-basis model {:adapter :agent :session-id "s"} "o-a"))
              ack (decide-at! rt 27 {:id "a7" :author [{:kind :effect :definition (assoc drift :id "agent/glow")}
                                                      {:kind :cue :cue {:id "agent/glow" :effect-id "agent/glow" :version 1}}]
                                     :events [{:op :cue/launch :id "glow-in" :cue-id "agent/glow" :at {:bar 6}}]}
                              {:session "s" :scopes author :record record})]
          (is (= :accepted (:status ack)) (pr-str ack))))
      (testing "a refused definition refuses the decision with its path and posts nothing"
        (let [ack (decide-at! rt 30 {:id "a2" :author [{:kind :effect :definition (assoc drift :id "agent/bad" :outputs {:dimmer {:op :no-such-op}})}]
                                     :events [{:op :cue/launch :id "bad-in" :cue-id "agent/drift" :at {:bar 5}}]}
                              {:session "s" :scopes author})]
          (is (= :rejected (:status ack)) (pr-str ack))
          (is (= [:author 0] (get-in ack [:details :path])))
          (is (not (some #{"bad-in"} (upcoming rt))))))
      (testing "host checks: the author-data scope, code tiers, malformed parts"
        (let [codes #(set (map :code (:errors %)))]
          (is (= #{:out-of-scope} (codes (decide-at! rt 40 {:id "a3" :author [{:kind :effect :definition drift}]}
                                                     {:session "s" :scopes control}))))
          (is (= #{:out-of-scope} (codes (decide-at! rt 50 {:id "a4" :author [{:kind :effect :tier :code :definition drift}]}
                                                     {:session "s" :scopes author}))))
          (is (= #{:invalid-author} (codes (decide-at! rt 60 {:id "a5" :author [{:kind :shader :definition drift}]}
                                                       {:session "s" :scopes author}))))
          (is (= #{:invalid-author} (codes (decide-at! rt 70 {:id "a6" :author [{:kind :cue :cue {}}]}
                                                       {:session "s" :scopes author}))))))
      (finally (show/stop! rt)))))

(defn- ticking [rt time-ms f]
  (let [result (future (f))]
    (loop [n 0]
      (when (and (not (realized? result)) (< n 400))
        (show/tick! rt (+ time-ms n)) (Thread/sleep 2) (recur (inc n))))
    (deref result 4000 ::timeout)))

(defn- example [file]
  (json/read-str (slurp (str "docs/research/native-agent/examples/" file)) :key-fn keyword))

(deftest act-decisions-lower-to-the-parts-decide-takes
  (testing "what lowers to nothing today is refused by name, not dropped"
    (let [codes (fn [file] (set (map (juxt :path :code) (:errors (decision/lower-act (example file))))))]
      (is (empty? (codes "action.author-effect.json")) "audition lowers (#853)")
      (is (= [{:part 0 :cue-id "agent/violet-drift"}] (:audition (:decision (decision/lower-act (example "action.author-effect.json")))))
          "an auditioned effect is heard through the decision's cue")
      (is (= #{[[:author 0 :audition] :invalid-decision]}
             (set (map (juxt :path :code) (:errors (decision/lower-act {:author [{:kind "shader" :audition true :definition {}}]}))))))
      (is (= #{[[:author 0 :audition] :invalid-decision]}
             (set (map (juxt :path :code) (:errors (decision/lower-act {:author [{:kind "cue" :audition true :cue {:effect-id "x"}}]}))))))
      (is (= #{[[:author 0 :transient] :unsupported-part]}
             (set (map (juxt :path :code) (:errors (decision/lower-act {:author [{:kind "effect" :transient true :definition {}}]}))))))
      (is (not-any? #(= :intent (last (first %))) (codes "action.plan-phrase.json")) "intents lower (#645)")
      (is (empty? (codes "action.plan-phrase.json")) "every plan-phrase part lowers (#645)")
      (is (not-any? #(= [:post 0 :guard 0] (vec (take 4 (first %)))) (codes "action.plan-phrase.json")) "var guards lower (#645)")))
  (testing "parts map one to one"
    (is (= {:decision {:id "d1" :note "n"
                       :events [{:op "variable/set" :variable "mood" :value 1 :group "g" :intent ["build"]}
                                {:op "param/set" :label "mine" :value 1}]
                       :cancel [{:event-ids ["a"]} {:group "g2"} {:mine? true}]
                       :move [{:event-id "b" :grid {:bars 1}}]
                       :configure [{:kind :auto :request {:enabled? true} :at "next-bar"}]}
            :errors []}
           (decision/lower-act {:schema "tolglow-agent-act/1" :id :d1 :note "n"
                                :post [{:group "g" :intent ["build"] :events [{:op "variable/set" :variable "mood" :value 1 :now true}]}
                                       {:events [{:op "param/set" :label "mine" :value 1}]}]
                                :cancel [{:ids ["a"]} {:group "g2"} {:mine true}]
                                :move [{:id "b" :grid {:bars 1}}]
                                :configure [{:kind "auto" :configuration {:enabled? true} :at_line "next-bar"}]})))))

(deftest act-lowering-refuses-what-it-cannot-carry-faithfully
  (let [codes #(set (map (juxt :path :code) (:errors (decision/lower-act %))))]
    (is (= #{[[:cancel 0 :ids] :invalid-decision]} (codes {:cancel [{:ids "lift-1"}]})))
    (testing "a group's intent is a list of tags, and its events don't set their own (#645)"
      (let [e {:op "variable/set" :variable "mood" :value 1 :at {:bar 8}}]
        ;; JSON normalization reads a lone intent string as a keyword.
        (is (= #{[[:post 0 :intent] :invalid-decision]} (codes {:post [{:intent :build :events [e]}]})))
        (is (= #{[[:post 0 :intent] :invalid-decision]} (codes {:post [{:intent ["a" "b" "c" "d" "e"] :events [e]}]})))
        (is (= #{[[:post 0 :events 0 :intent] :invalid-decision] [[:post 0 :events 0 :group] :invalid-decision]}
               (codes {:post [{:group "g" :intent ["build"] :events [(assoc e :intent ["accent"] :group "h")]}]})))
        (is (= ["build"] (get-in (decision/lower-act {:post [{:intent [:build] :events [e]}]}) [:decision :events 0 :intent])))
        (is (empty? (codes {:post [{:intent [] :events [(assoc e :intent ["accent"])]}]})))
        (testing "until and on_failure lower onto each event; a cancel-rest group defaults its ID"
          (let [{:keys [decision errors]} (decision/lower-act {"post" [{"on_failure" "cancel-rest" "until" {"bar" 12} "events" [e e]}]} "d-7")]
            (is (empty? errors))
            (is (= [["d-7/0" :cancel-rest {:bar 12}]] (distinct (map (juxt :group :on-failure :until) (:events decision)))))))
        (is (= #{[[:post 0 :group] :invalid-decision]} (codes {:post [{:on_failure "cancel-rest" :events [e]}]})))
        (is (= #{[[:post 0 :on_failure] :invalid-decision]} (codes {:post [{:group "g" :on_failure "retry" :events [e]}]})))
        (is (= #{[[:post 0 :until] :invalid-decision]} (codes {:post [{:group "g" :until 40 :events [e]}]})))
        (testing "var guards lower onto each event; other guard kinds and continuous checks are refused by name"
          (is (= [{:var "audio/energy" :op "gt" :value 0.5}]
                 (get-in (decision/lower-act {"post" [{"guard" [{"var" "audio/energy" "op" "gt" "value" 0.5}] "check" "due" "events" [e]}]})
                         [:decision :events 0 :guard])))
          (is (= #{[[:post 0 :guard 0 :section] :needs-scheduler-extension]}
                 (codes {:post [{:guard [{:section "break"}] :check "continuous" :events [e]}]})))
          (is (= #{[[:post 0 :check] :invalid-decision]} (codes {:post [{:check "continuous" :events [e]}]})))
          (is (= :continuous (get-in (decision/lower-act {:post [{:guard [{:var "x" :op "gt" :value 1}] :check "continuous" :events [e]}]})
                                     [:decision :events 0 :check])))
          (is (= #{[[:post 0 :guard 0] :invalid-decision]} (codes {:post [{:guard ["loud"] :events [e]}]})))
          (is (= #{[[:post 0 :guard 0 :for_bars] :needs-scheduler-extension]}
                 (codes {:post [{:guard [{:var "x" :op "gt" :value 1 :for_bars 2}] :events [e]}]})))
          (is (= #{[[:post 0 :events 0 :guard] :invalid-decision]} (codes {:post [{:events [(assoc e :guard [{:var "x" :op "gt" :value 1}])]}]})))
          (is (empty? (codes {:post [{:guard [] :check false :events [e]}]})))
          (is (= [{:budget {:max-lit 8}}]
                 (get-in (decision/lower-act {"post" [{"guard" [{"budget" {"max_lit" 8}}] "events" [e]}]}) [:decision :events 0 :guard])))
          (is (= #{[[:post 0 :guard 0 :budget] :invalid-decision]} (codes {:post [{:guard [{:budget {:max_lit "8"}}] :events [e]}]})))
          (is (= #{[[:post 0 :events 0 :check] :invalid-decision]} (codes {:post [{:events [(assoc e :check "continuous")]}]})))
          (is (= [{:no-event "audio/section-change"}]
                 (get-in (decision/lower-act {:post [{:guard [{:no_event "audio/section-change" :since "post"}] :events [e]}]})
                         [:decision :events 0 :guard])))
          (is (= #{[[:post 0 :guard 0] :invalid-decision]}
                 (codes {:post [{:guard [{:no_event "audio/section-change" :var "audio/energy" :op "gt" :value 0.5}] :events [e]}]})))
          (is (= #{[[:post 0 :guard 0 :since] :invalid-decision]} (codes {:post [{:guard [{:var "x" :op "gt" :value 1 :since "post"}] :events [e]}]})))
          (is (= [{:human-idle {:target :param :instance-id "2:17" :param :level} :for {:bars 2}}
                  {:human-idle {:target :variable :variable :mood} :for {:beats 4}}]
                 (get-in (decision/lower-act {"post" [{"guard" [{"human_idle" {"dest" "2:17/level" "for" {"bars" 2}}}
                                                                {"human_idle" {"dest" "var/mood" "for" {"beat" 4}}}]
                                                       "events" [e]}]})
                         [:decision :events 0 :guard])))
          (is (= [[1 true] [1 true]] (map (juxt :rank :optional) (get-in (decision/lower-act {:post [{:rank 1 :optional true :events [e e]}]}) [:decision :events]))))
          (is (= #{[[:post 0 :rank] :invalid-decision]} (codes {:post [{:rank 9 :events [e]}]})))
          (is (= #{[[:post 0 :guard 0 :human_idle :dest] :invalid-decision]} (codes {:post [{:guard [{:human_idle {:dest "nowhere" :for {:bars 1}}}] :events [e]}]}))))))
    (testing "string keys reach the host checks as keywords"
      (let [{:keys [decision]} (decision/lower-act {"post" [{"events" [{"op" "cue/launch" "cue-id" "wash" "at" {"ms" 500}}]}]})]
        (is (= #{:milliseconds}
               (set (map :code (decision/refusals nil (assoc decision :id "x") {:scopes #{:control}})))))))
    (testing "only sets and ends skip timing without the immediate scope"
      (is (= [[:events 0]] (map :path (decision/refusals nil {:id "x" :events [{:op :macro/run :macro-id :strobe}]} {:scopes #{:control}}))))
      (is (empty? (decision/refusals nil {:id "x" :events [{:op "instance/end" :select {:ids ["2:1"]}}]} {:scopes #{:control}}))))))

(deftest inspect-parts-read-without-changing-anything
  (let [rt (runtime)]
    (try
      (let [revision (:revision (:model @(:state rt)))
            asks {:inspect [{:what "cue" :id "wash"} {:what "fixtures" :limit 1} {:what "schedule"}]}
            ack (ticking rt 10 #(show/dispatch-tool! rt "decide" asks {:run-id "r" :conversation-id "c" :command-id "r/1"}))]
        (is (= :accepted (:status ack)) (pr-str ack))
        (is (= [:cue :fixtures :schedule] (mapv :what (:inspect ack))))
        (is (= "wash" (name (get-in ack [:inspect 0 :view :id]))))
        (is (= {:total 1 :offset 0} (select-keys (get-in ack [:inspect 1 :view]) [:total :offset])))
        (is (= revision (:revision (:model @(:state rt)))) "inspecting commits nothing"))
      (testing "views are read after the decision's other parts apply"
        (let [ack (ticking rt 100 #(show/agent-decide! rt {:id "post-and-look"
                                                           :post [{:events [{:op "variable/set" :id "m1" :variable "mood" :value 1 :at {:bar 8}}]}]
                                                           :inspect [{:what "schedule"}]}
                                                       {:session "repl"}))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (re-find #"m1" (pr-str (get-in ack [:inspect 0 :view]))))))
      (testing "a view that cannot be read answers with its error, after the decision committed"
        (let [ack (ticking rt 300 #(show/agent-decide! rt {:id "post-then-bad-look"
                                                           :post [{:events [{:op "variable/set" :id "m2" :variable "mood" :value 2 :at {:bar 9}}]}]
                                                           :inspect [{:what "lighting" :id "no-such-group"} {:what "fixtures" :offset nil}]}
                                                       {:session "repl"}))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (string? (get-in ack [:inspect 0 :error])))
          (is (= 1 (get-in ack [:inspect 1 :view :total])))))
      (testing "a malformed part is refused, not thrown"
        (is (= [[:inspect 0] :invalid-decision]
               ((juxt (comp :path first :errors) :code) (decision/decide-act! rt {:inspect ["cue"]} {:session "s"})))))
      (testing "look-views and an unknown ID are named"
        (is (= [[:inspect 0] :unsupported-part]
               ((juxt (comp :path first :errors) :code) (decision/decide-act! rt {:inspect [{:what "look-views"}]} {:session "s"}))))
        (is (re-find #"No cue" (str (get-in (show/agent-decide! rt {:inspect [{:what "cue" :id "nope"}]} {:session "s"})
                                            [:inspect 0 :error])))))
      (finally (show/stop! rt)))))

(deftest act-decisions-apply-through-the-repl-and-the-decide-tool
  (let [rt (runtime)]
    (try
      (testing "the author example publishes, auditions and launches on the real owner"
        (let [act (-> (example "action.author-effect.json")
                      (assoc :id "violet")
                      (dissoc :basis))
              ack (ticking rt 10 #(show/agent-decide! rt act {:session "repl"}))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= [0] (mapv :part (:audition ack))))
          (is (= [0.0 1.0 2.0 3.0] (mapv :beats (:samples (first (:audition ack))))) "four positions across the first bar")
          (is (= #{"ok"} (set (map :status (:samples (first (:audition ack)))))) (pr-str (:audition ack)))
          (is (= [:effect :cue] (mapv :kind (:authored ack))))
          (is (= ["violet-in"] (mapv name (:event-ids ack))))))
      (testing "sets apply now without the immediate scope; launches do not"
        (let [act {:id "now-1" :post [{:events [{:op "variable/set" :variable "mood" :value 2 :now true}]}]}
              ack (ticking rt 200 #(show/agent-decide! rt act {:session "repl" :scopes #{:control}}))
              launch (ticking rt 400 #(show/agent-decide! rt {:id "now-2" :post [{:events [{:op "cue/launch" :cue-id "wash" :now true}]}]}
                                                          {:session "repl" :scopes #{:control}}))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= [:rejected :out-of-scope [:events 0]] ((juxt :status :code (comp :path first :errors)) launch)))))
      (testing "the decide tool resolves textual IDs, and a redelivered call returns its first receipt"
        (let [args {:post [{:group "lift" :events [{:op "cue/launch" :cue-id "wash" :id "lift-1" :at {:bar 12}}]}]}
              meta {:run-id "run-1" :conversation-id "chat-9" :tool-call-id "call_0" :command-id "run-1/call_0"}
              ack (ticking rt 600 #(show/dispatch-tool! rt "decide" args meta))
              again (ticking rt 800 #(show/dispatch-tool! rt "decide" args meta))
              mine (ticking rt 1000 #(show/dispatch-tool! rt "decide" {:id "drop-mine" :cancel [{:mine true}]}
                                                          (assoc meta :tool-call-id "call_1" :command-id "run-1/call_1")))
              ;; Providers reuse call_0 in the next turn; the run keeps the decisions apart.
              next-turn (ticking rt 1200 #(show/dispatch-tool! rt "decide" {:post [{:events [{:op "cue/launch" :cue-id "wash" :id "lift-2" :at {:bar 14}}]}]}
                                                               (assoc meta :run-id "run-2" :command-id "run-2/call_0")))]
          (is (= :accepted (:status ack)) (pr-str ack))
          (is (= (:event-ids ack) (:event-ids again)))
          (is (= ["lift-1"] (mapv name (:event-ids again))))
          (is (= :accepted (:status mine)) (pr-str mine))
          (is (= ["lift-1"] (mapv name (:cancelled mine))) "mine reaches this conversation's own events")
          (is (= ["lift-2"] (mapv name (:event-ids next-turn))) (pr-str next-turn))))
      (testing "Studio's list keeps each decision's latest outcome; an agent's inspection leaves it out"
        (decision/decide-act! rt {:id "bad-group" :post [{:group "g" :guard [{:section "break"}] :events [{:op "param/set" :label "own" :value 1}]}]}
                              {:session "repl"})
        (show/dispatch-tool! rt "decide" {:id "ghost" :post [{:events [{:op "cue/launch" :cue-id "~deadbeef0000" :at {:bar 30}}]}]}
                             {:run-id "r" :conversation-id "chat-9" :command-id "r/ghost"})
        (let [entries (into {} (map (juxt :decision-id identity)) @(:agent-decisions rt))]
          (is (= {:status :accepted :parts {:author 2 :post 1}}
                 (select-keys (get entries "violet") [:status :parts])))
          (is (= [:effect :cue] (mapv :kind (:authored (get entries "violet")))))
          (is (= [:rejected :out-of-scope [:events 0]] ((juxt :status :code :path) (get entries "now-2"))))
          (is (= "repl" (:session (get entries "now-2"))))
          (is (= :needs-scheduler-extension (:code (get entries "bad-group"))) "a lowering refusal is listed")
          (is (= [:rejected "chat-9"] ((juxt :status :session) (get entries "ghost"))) "an unresolved ID is listed")
          (is (contains? (show/snapshot rt) :agent-decisions))
          (is (not (contains? (show/dispatch-tool! rt "inspect_show" {} {:run-id "r"}) :agent-decisions)))))
      (finally (show/stop! rt)))))

(deftest groups-and-intents-select-what-to-cancel
  ;; #645: a group ID and intent tags ride on each event, its outcome and the
  ;; projection; cancel takes them as criteria, an agent reaching only its own.
  (let [rt (runtime)]
    (try
      (let [plan {:id "plan" :post [{:group "g-break" :intent ["breakdown" "section:break"]
                                     :events [{:op "variable/set" :id "b1" :variable "mood" :value 1 :at {:bar 8}}
                                              {:op "variable/set" :id "b2" :variable "mood" :value 2 :at {:bar 9}}]}
                                    {:group "g-return" :intent ["return"]
                                     :events [{:op "variable/set" :id "r1" :variable "mood" :value 3 :at {:bar 10}}]}]}
            ack (ticking rt 10 #(show/agent-decide! rt plan {:session "s"}))
            upcoming (into {} (map (juxt :event-id identity)) (:upcoming (show/schedule rt)))]
        (is (= :accepted (:status ack)) (pr-str ack))
        (is (= ["g-break" ["breakdown" "section:break"]] ((juxt :group :intent) (get upcoming "b1"))))
        (testing "another session's cancel by intent reaches nothing of this one"
          (let [other (ticking rt 100 #(show/agent-decide! rt {:id "o" :cancel [{:intent "breakdown"}]} {:session "other"}))]
            (is (= [] (:cancelled other)) (pr-str other))
            (is (= #{"b1" "b2" "r1"} (set (upcoming-ids rt))))))
        (testing "cancel by intent, then by group"
          (let [by-intent (ticking rt 200 #(show/agent-decide! rt {:id "c1" :cancel [{:intent "section:break"}]} {:session "s"}))]
            (is (= #{"b1" "b2"} (set (:cancelled by-intent))) (pr-str by-intent))
            (is (= ["r1"] (upcoming-ids rt))))
          (let [by-group (ticking rt 300 #(show/dispatch-tool! rt "cancel_scheduled" {:group "g-return"}
                                                               {:run-id "r" :conversation-id "s" :command-id "r/c2"}))]
            (is (= ["r1"] (mapv name (:event-ids by-group))) (pr-str by-group))
            (is (empty? (upcoming-ids rt)))))
        (testing "outcomes keep the group and tags"
          (let [recent (into {} (map (juxt :event-id identity)) (:recent (show/schedule rt)))]
            (is (= ["g-break" ["breakdown" "section:break"]] ((juxt :group :intent) (get recent "b1")))))))
      (testing "a REPL cancel may name the group as a keyword"
        (ticking rt 350 #(show/agent-decide! rt {:id "kw" :post [{:group "g-kw" :events [{:op "variable/set" :id "k1" :variable "mood" :value 1 :at {:bar 30}}]}]} {:session "repl"}))
        (is (= ["k1"] (upcoming-ids rt)))
        (let [r (ticking rt 360 #(deref (show/cancel-events! rt {:group :g-kw}) 3000 ::timeout))]
          (is (= ["k1"] (mapv name (:event-ids r))) (pr-str r)))
        (is (empty? (upcoming-ids rt))))
      (testing "a malformed tag is refused with the event's path"
        (let [bad (ticking rt 400 #(show/agent-decide! rt {:id "bad" :post [{:intent ["Not A Tag"]
                                                                          :events [{:op "variable/set" :variable "mood" :value 1 :at {:bar 20}}]}]}
                                                      {:session "s"}))]
          (is (= :rejected (:status bad)))
          (is (re-find #"lowercase tags" (str (:message bad))) (pr-str bad))))
      (finally (show/stop! rt)))))


(deftest every-act-example-is-accepted-by-the-real-owner
  ;; #853 acceptance: the documented examples, on a rig that has what they name.
  (let [effect {:id :look :version 1 :category :intensity
                :params {:level {:type :number :default 0.5 :bounds [0.0 1.0]}
                         :period {:type :number :default 1.0 :bounds [0.1 16.0]}
                         :width {:type :number :default 1.0 :bounds [0.0 4.0]}
                         :drive {:type :number :default 1.0 :bounds [0.0 2.0]}}
                :outputs {:dimmer {:op :param :key :level}}}
        rt (show/create-runtime
            {:model (control/new-show
                     {:show-id :examples
                      :transport {:beat 0.0 :bpm 120.0 :playing? true :meter {:beats-per-bar 4 :bars-per-phrase 4}}
                      :registry {:effects {:look effect}
                                 :cues {:breath {:id :breath :effect-id :look :version 1}
                                        :chase {:id :chase :effect-id :look :version 1}}}
                      :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}
                                       {:id :right :universe 1 :address 2 :channels {:dimmer 1}}]}})
             :sink {:send! (fn [_ _])} :workspace-options nil :serial-effects? true})
        launch! (fn [t cue] (:instance-id (ticking rt t #(deref (show/submit! rt {:op :cue/launch :cue-id cue :command-id (str "seed-" t)
                                                                                     :source {:adapter :repl :session-id "op"}
                                                                                     :launch {:mode :persistent}})
                                                                    1000 nil))))]
    (try
      (let [narrow (launch! 10 :breath)
            chase (launch! 20 :chase)
            plan (-> (example "action.plan-phrase.json")
                     (dissoc :basis) (assoc :id "plan-phrase")
                     (update :post (fn [groups] (mapv (fn [g] (update g :events (fn [es] (mapv #(cond-> %
                                                                                                (= "2:21" (:instance-id %)) (assoc :instance-id narrow)
                                                                                                (= "2:22" (:instance-id %)) (assoc :instance-id chase))
                                                                                             es))))
                                                      groups))))
            author (-> (example "action.author-effect.json") (dissoc :basis) (assoc :id "author-effect"))]
        (is (and narrow chase))
        (doseq [[t act] [[100 author] [300 plan]]]
          (let [ack (ticking rt t #(show/agent-decide! rt act {:session "examples"}))]
            (is (= :accepted (:status ack)) (str (:id act) " " (pr-str (select-keys ack [:status :code :message :errors]))))
            (is (= (count (mapcat :events (:post act))) (count (:event-ids ack))) (str (:id act) " posts every event"))))
        (is (= #{"br-dim" "br-chase-out" "br-breath" "br-narrow" "ret-wash" "ret-chase" "violet-in"}
               (set (map (comp name :event-id) (:upcoming (show/schedule rt)))))
            "all of them wait on the music"))
      (finally (show/stop! rt)))))

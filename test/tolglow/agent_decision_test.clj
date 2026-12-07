(ns tolglow.agent-decision-test
  "One agent decision through the real show owner (#853): its parts apply in
  order or not at all, a repeated delivery returns the first receipt, and
  scope, millisecond and stale-basis refusals happen before the owner."
  (:require [afterglow.control.model :as control]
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
             (codes (decide-at! rt 20 {:id "s2" :events [{:op :variable/set :id "now" :variable :mood :value 1}]}
                                {:session "s" :scopes control})))
          "an untimed event needs the immediate scope")
      (is (= :accepted (:status (decide-at! rt 30 {:id "s3" :events [{:op :variable/set :id "now" :variable :mood :value 1}]}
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

(defn- gpu-runtime [playing?]
  (show/create-runtime
   {:model (control/new-show
            {:show-id :gpu-admission-test
             :transport {:beat 0.0 :bpm 120.0 :playing? playing? :meter {:beats-per-bar 4 :bars-per-phrase 4}}
             :rig {:fixtures (vec (for [i (range 8)] {:id (keyword (str "p" i)) :universe 1 :address (inc i)
                                                      :channels {:dimmer 1} :position [(double i) 0.0 0.0]}))}})
    :sink {:send! (fn [_ _])} :workspace-options nil :serial-effects? true :batch? true :compute-backend :distributed}))

(defn- publish! [rt source]
  (let [reply (show/submit! rt :definition {:kind :effects :source source
                                            :definition {:id :sweep :version 1 :category :light
                                                         :outputs {:dimmer {:op :position :axis :x}}}})]
    (doseq [t (range 0 400 20)] (show/tick! rt t))
    (deref reply 2000 ::missing-reply)))

(deftest an-agent-gpu-definition-waits-for-a-stopped-transport
  ;; #830: an agent definition that compiles to expression groups would
  ;; compile on the owner of a GPU show, inside the frame budget.
  (let [agent {:adapter :agent :session-id "gpu"}
        repl {:adapter :repl :session-id "repl"}]
    (let [rt (gpu-runtime true)]
      (try
        (let [ack (publish! rt agent)]
          (is (= [:rejected :gpu-compile-while-playing] [(:status ack) (get-in ack [:details :code])]) (pr-str ack)))
        (is (= :accepted (:status (publish! rt repl))) "an operator publishes whenever")
        (finally (show/stop! rt))))
    (let [rt (gpu-runtime false)]
      (try
        (is (= :accepted (:status (publish! rt agent))) "stopped, an agent may publish it")
        (finally (show/stop! rt))))))

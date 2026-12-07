(ns tolglow.agent-event-limits-test
  "Agent schedule allowances at the show owner (#831): accepted events per bar
  in total and per source, pending agent events and own cancellations per
  phrase. Human posts are never limited and a changed limit applies at the
  next bar line."
  (:require [afterglow.control.model :as control]
            [clojure.test :refer [deftest is testing]]
            [tolglow.agent-event-limits :as event-limits]
            [tolglow.show :as show]))

(def ^:private repl {:adapter :repl :session-id "repl"})

(defn- agent-src [session] {:adapter :agent :session-id session})

;; 120 BPM in 4/4: a bar is 2,000 ms, a phrase (4 bars) 8,000 ms.
(defn- runtime []
  (show/create-runtime
   {:model (control/new-show
            {:show-id :event-limits-test
             :transport {:beat 0.0 :bpm 120.0 :playing? true :meter {:beats-per-bar 4 :bars-per-phrase 4}}
             :registry {:effects {:wash {:id :wash :version 1 :category :light
                                         :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                                         :outputs {:dimmer {:op :param :key :level}}}}
                        :cues {:wash {:id :wash :effect-id :wash :version 1}}}
             :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
    :sink {:send! (fn [_ _])} :workspace-options nil :serial-effects? true}))

(defn- submit-at! [rt time-ms type payload]
  (let [reply (show/submit! rt type payload)]
    (show/tick! rt time-ms)
    (deref reply 1000 ::missing-reply)))

(defn- variable-events
  ([prefix n] (variable-events prefix n 64))
  ([prefix n bar]
   ;; Far ahead, so nothing fires during the test.
   (vec (for [i (range n)] {:op "variable/set" :id (str prefix "-" i) :at {:bar bar} :variable :mood :value i}))))

(defn- post-at!
  ([rt time-ms source prefix n] (post-at! rt time-ms source prefix n 64))
  ([rt time-ms source prefix n bar]
   (submit-at! rt time-ms :command {:op :schedule/post :source source :events (variable-events prefix n bar)})))

(defn- limits [rt] (:agent-event-limits (show/snapshot rt)))

(defn- refusal [ack] [(:status ack) (:code ack) (get-in ack [:details :limit])])

(deftest agents-share-each-bar-and-humans-are-never-limited
  (let [rt (runtime)]
    (try
      (is (= [:rejected :rate-limited :events-per-bar-per-source] (refusal (post-at! rt 10 (agent-src "a") "a" 10)))
          "nine or more events due in one bar from one source refuse the whole batch")
      (is (empty? (:upcoming (show/schedule rt))))
      (is (= 8 (count (:event-ids (post-at! rt 20 (agent-src "a") "a" 8)))))
      (is (= 8 (count (:event-ids (post-at! rt 30 (agent-src "b") "b" 8)))))
      (is (= [:rejected :rate-limited :events-per-bar] (refusal (post-at! rt 40 (agent-src "c") "c" 1)))
          "sixteen agent events in total may fall due in one bar")
      (is (= 3 (count (:event-ids (post-at! rt 50 (agent-src "c") "c" 3 65)))) "the next bar is its own allowance")
      (testing "a plan spread over coming bars is not charged to one bar"
        (is (= :accepted (:status (submit-at! rt 60 :command
                                              {:op :schedule/post :source (agent-src "d")
                                               :events (vec (for [i (range 16)] {:op "variable/set" :id (str "d-" i)
                                                                                 :at {:bar (+ 80 (quot i 4))}
                                                                                 :variable :mood :value i}))})))))
      (testing "withdrawing and reposting does not refill a bar"
        (is (= :accepted (:status (submit-at! rt 70 :command {:op :schedule/cancel :source (agent-src "a")
                                                              :event-ids ["a-0"]}))))
        (is (= [:rejected :rate-limited :events-per-bar]
               (refusal (submit-at! rt 80 :command {:op :schedule/post :source (agent-src "a")
                                                    :events [{:op "variable/set" :id "a-again" :at {:bar 64}
                                                              :variable :mood :value 1}]})))))
      (testing "moving an event into a full bar is charged there"
        (is (= [:rejected :rate-limited :events-per-bar]
               (refusal (submit-at! rt 82 :command {:op :schedule/move :source (agent-src "c") :event-id "c-0" :at {:bar 64}}))))
        (is (= :accepted (:status (submit-at! rt 84 :command {:op :schedule/move :source repl :event-id "c-0" :at {:bar 64}})))
            "a human move is never limited"))
      (testing "keyword and string session IDs are separate sources"
        (is (= 8 (count (:event-ids (post-at! rt 86 {:adapter :agent :session-id :k1} "k1" 8 90)))))
        (is (= 8 (count (:event-ids (post-at! rt 88 {:adapter :agent :session-id :k2} "k2" 8 90))))))
      (testing "a human post into the same bar is accepted in full"
        (let [h (post-at! rt 90 repl "h" 20)]
          (is (= 20 (count (:event-ids h))))))
      (finally (show/stop! rt)))))

(deftest pending-agent-events-and-own-cancellations-are-bounded
  (let [rt (runtime)]
    (try
      (is (= :accepted (:status (submit-at! rt 5 :settings {:scope :agent-event-limits :source repl
                                                           :values {:pending-events 10 :cancels-per-phrase 3}}))))
      (testing "a per-bar limit changed mid-bar applies from the next bar line"
        (is (= 8 (count (:event-ids (post-at! rt 10 (agent-src "a") "a" 8)))))
        (is (= :accepted (:status (submit-at! rt 12 :settings {:scope :agent-event-limits :source repl
                                                              :values {:pending-events 10 :cancels-per-phrase 3
                                                                       :events-per-bar 4}}))))
        (is (= 16 (get-in (limits rt) [:limits :events-per-bar])))
        (is (= 4 (get-in (limits rt) [:next-limits :events-per-bar])))
        (is (= :accepted (:status (submit-at! rt 14 :settings {:scope :agent-event-limits :source repl
                                                              :values {:pending-events 10 :cancels-per-phrase 3}})))))
      (is (= [:rejected :rate-limited :pending-events] (refusal (post-at! rt 2010 (agent-src "b") "b" 3 70)))
          "pending agent events stop at ten")
      (let [ack (post-at! rt 2015 (agent-src "b") "b" 2 70)]
        (is (= 2 (count (:event-ids ack))) (pr-str ack)))
      (testing "an agent cancels its own events up to its phrase allowance"
        (let [refused (submit-at! rt 2020 :command {:op :schedule/cancel :source (agent-src "a")
                                                    :event-ids ["a-0" "a-1" "a-2" "a-3"]})]
          (is (= [:rejected :rate-limited] ((juxt :status :code) refused)) (pr-str refused))
          (is (= 8 (count (filter #(= "a" (get-in % [:source :session-id])) (:upcoming (show/schedule rt)))))
              "a refused cancellation cancels nothing"))
        (is (= :accepted (:status (submit-at! rt 2030 :command {:op :schedule/cancel :source (agent-src "a")
                                                                :event-ids ["a-0" "a-1" "a-2"]}))))
        (is (= :rejected (:status (submit-at! rt 2040 :command {:op :schedule/cancel :source (agent-src "a")
                                                                :event-ids ["a-3"]}))))
        (is (= [{:source (agent-src "a") :count 3}] (:cancels-by-source (limits rt))))
        (testing "standing down, withdrawing everything it has pending, is always allowed"
          (let [ack (submit-at! rt 2045 :command {:op :schedule/cancel :source (agent-src "a") :posted-by (agent-src "a")})]
            (is (= :accepted (:status ack)) (pr-str ack))
            (is (= 5 (count (:event-ids ack))))))
        (testing "a human cancels without limit"
          (is (= :accepted (:status (submit-at! rt 2050 :command {:op :schedule/cancel :source repl
                                                                  :event-ids ["b-0" "b-1"]})))))
        (testing "the next phrase restores the allowance"
          (is (= 2 (count (:event-ids (post-at! rt 8005 (agent-src "a") "late" 2 80)))))
          (is (= :accepted (:status (submit-at! rt 8010 :command {:op :schedule/cancel :source (agent-src "a")
                                                                  :event-ids ["late-0"]}))))
          (is (= [{:source (agent-src "a") :count 1}] (:cancels-by-source (limits rt))) "a new phrase counts afresh")))
      (testing "agents cannot change the limits"
        (is (= :rejected (:status (submit-at! rt 8020 :settings {:scope :agent-event-limits :source (agent-src "a")
                                                                 :values {:events-per-bar 64}})))))
      (testing "an edit made against a value another operator has since changed is refused"
        (let [stale (submit-at! rt 8025 :settings {:scope :agent-event-limits :source repl
                                                   :values {:looks-per-bar 2} :expected-event-limits {:looks-per-bar 5}})]
          (is (= :rejected (:status stale)) (pr-str stale)))
        (is (= :accepted (:status (submit-at! rt 8026 :settings {:scope :agent-event-limits :source repl
                                                                 :values {:looks-per-bar 2}
                                                                 :expected-event-limits {:looks-per-bar 4}}))))
        (is (= 2 (get-in (limits rt) [:next-limits :looks-per-bar])))
        (is (= 3 (get-in (limits rt) [:next-limits :cancels-per-phrase])) "other limits keep their values"))
      (testing "invalid settings are refused"
        (is (= :rejected (:status (submit-at! rt 8030 :settings {:scope :agent-event-limits :source repl
                                                                 :values {:pending-events 999}})))))
      (finally (show/stop! rt)))))

(deftest looks-per-bar-and-minimum-dwell
  (let [rt (runtime)
        launch (fn [id bar & [mode]] (cond-> {:op "cue/launch" :id id :at {:bar bar} :cue-id :wash}
                                       mode (assoc :launch {:mode mode})))]
    (try
      (testing "four looks may launch in one bar; one-shots are not looks"
        (is (= [:rejected :rate-limited :looks-per-bar]
               (refusal (submit-at! rt 10 :command {:op :schedule/post :source (agent-src "a")
                                                    :events (mapv #(launch (str "l" %) 64) (range 5))}))))
        (is (= :accepted (:status (submit-at! rt 20 :command {:op :schedule/post :source (agent-src "a")
                                                              :events (conj (mapv #(launch (str "l" %) 64) (range 4))
                                                                            (launch "shot" 64 :one-shot))}))))
        (is (= [:rejected :rate-limited :looks-per-bar]
               (refusal (submit-at! rt 30 :command {:op :schedule/post :source (agent-src "b") :events [(launch "b-l" 64)]})))
            "the look allowance is shared by every agent"))
      (testing "an agent's look lives at least a bar before an agent may end it"
        (let [launched (submit-at! rt 40 :command {:op :cue/launch :cue-id :wash :source (agent-src "a")
                                                   :launch {:mode :persistent}})
              id (:instance-id launched)
              end (fn [time-ms event-id timing source]
                    (submit-at! rt time-ms :command {:op :schedule/post :source source
                                                     :events [(merge {:op "instance/end" :id event-id :instance-id id} timing)]}))]
          (is (= :accepted (:status launched)) (pr-str launched))
          (is (= [:rejected :rate-limited :dwell-bars] (refusal (end 50 "early" {:at {:beat 2}} (agent-src "b")))))
          (is (= :accepted (:status (end 60 "on-time" {:at {:bar 2}} (agent-src "b")))))
          (is (= :accepted (:status (end 70 "human" {:at {:beat 1}} repl))) "a human ends it whenever")))
      (finally (show/stop! rt)))))

(deftest mood-and-palette-changes-are-limited-per-bar-and-phrase
  (let [rt (runtime)
        mood (fn [id bar & [palette?]]
               {:op "auto/configure" :id id :at {:bar bar}
                :request (cond-> {:enabled? true :scope {:cue-ids [:wash]}} palette? (assoc :randomize {:params :none :palette [{:color [1 0 0]}]}))})
        post (fn [time-ms session events] (submit-at! rt time-ms :command {:op :schedule/post :source (agent-src session) :events events}))]
    (try
      (is (= [:rejected :rate-limited :moods-per-bar] (refusal (post 10 "a" [(mood "m1" 8) (mood "m2" 8)])))
          "one mood change per bar line")
      (is (= :accepted (:status (post 20 "a" [(mood "m1" 8) (mood "m2" 9)]))))
      (is (= [:rejected :rate-limited :moods-per-phrase] (refusal (post 30 "b" [(mood "m3" 10)])))
          "two per phrase, across agents")
      (testing "a change that has not happened can be revised"
        (is (= :accepted (:status (submit-at! rt 32 :command {:op :schedule/cancel :source (agent-src "a") :event-ids ["m2"]}))))
        (is (= :accepted (:status (post 34 "a" [(mood "m4" 9)])))))
      (is (= :accepted (:status (post 40 "b" [(mood "p1" 12 true)]))) "the next phrase")
      (is (= [:rejected :rate-limited :palettes-per-phrase] (refusal (post 50 "b" [(mood "p2" 13 true)])))
          "one palette change per phrase")
      (is (= :accepted (:status (submit-at! rt 60 :command {:op :schedule/post :source repl
                                                            :events [(mood "h1" 8) (mood "h2" 8)]})))
          "a human is never limited")
      (is (= :accepted (:status (post 70 "a" [{:op "auto/configure" :id "s1" :at {:bar 8} :request {:enabled? false}}
                                              {:op "auto/configure" :id "s2" :at {:bar 9} :request {:enabled? false}}])))
          "stopping auto is standing down, never limited")
      (finally (show/stop! rt)))))

(deftest agent-auto-changes-applied-now-count
  (let [rt (runtime)
        configure (fn [time-ms source]
                    (submit-at! rt time-ms :auto (cond-> {:enabled? true :seed 1 :interval {:beats 1} :scope {:cue-ids [:wash]}}
                                                   source (assoc :source source))))]
    (try
      (is (= :accepted (:status (configure 10 (agent-src "a")))))
      (let [ack (configure 20 (agent-src "b"))]
        (is (= [:rejected :rate-limited :moods-per-bar] (refusal ack)) "a change applied now counts like a posted one"))
      (is (= :accepted (:status (configure 30 nil))) "a human is never limited")
      (finally (show/stop! rt)))))

(deftest applied-changes-outlast-recent-and-bar-checks-only-new-moods
  (let [model {:transport {:beat 0.0 :playing? true :meter {:beats-per-bar 4 :bars-per-phrase 4}}}
        a (agent-src "a")]
    (testing "applied changes are kept for the phrase, whatever else fires"
      (let [m (-> model (event-limits/record-change a 1.0 false) (event-limits/record-change repl 2.0 true))]
        (is (= [[1.0 false]] (event-limits/applied-changes m)) "human changes are not counted")
        (is (= [] (event-limits/applied-changes (assoc-in m [:transport :beat] 16.0))) "the next phrase starts clean")
        (is (= [] (event-limits/applied-changes (assoc-in m [:transport :meter :bars-per-phrase] 8)))
            "a meter change renumbers phrases")))
    (is (nil? (:refusal (event-limits/admit-events model a [] [4.0] [] {:moods [4.0 4.0] :palettes [] :new-changes []})))
        "an event that is not a mood change is not refused for the moods already in its bar")))

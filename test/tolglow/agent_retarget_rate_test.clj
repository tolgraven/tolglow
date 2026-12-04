(ns tolglow.agent-retarget-rate-test
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]))

(def ^:private dimmer-schema {:type :number :default 0.0 :bounds [0.0 1.0]})

(defn- harness [beats-per-bar]
  (let [frame (atom nil)
        effect {:id :wash :version 1 :category :light
                :params {:level dimmer-schema :trim dimmer-schema}
                :outputs {:dimmer {:op :add :args [{:op :param :key :level} {:op :param :key :trim}]}}}
        model (control/new-show
                {:show-id :retarget-test
                 :transport {:beat 0.0 :bpm 120.0 :playing? true
                             :meter {:beats-per-bar beats-per-bar :bars-per-phrase 4}}
                 :registry {:effects {:wash effect} :cues {:wash {:id :wash :effect-id :wash :version 1}}}
                 :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}
                                  {:id :right :universe 1 :address 2 :channels {:dimmer 1}}]}})
        sink {:send! (fn [universes _]
                       (let [packet (artnet/artdmx-packet 1 1 (get universes 1))]
                         (reset! frame (mapv #(bit-and 255 (aget ^bytes packet %)) [18 19]))))}]
    {:runtime (show/create-runtime {:model model :sink sink :workspace-options nil :serial-effects? true})
     :frame frame}))

(defn- command-at! [runtime time-ms command]
  (let [reply (show/submit! runtime command)]
    (show/tick! runtime time-ms)
    (deref reply 1000 ::missing-reply)))

(defn- tool-at! [runtime time-ms session command-id tool arguments]
  ;; Drive the owner immediately after the real tool has enqueued its command,
  ;; before the tool waits for the receipt. All timing comes from logical ticks.
  (let [submit! show/submit!]
    (with-redefs [show/submit! (fn [rt type payload]
                                (let [receipt (submit! rt type payload nil)]
                                  (show/tick! rt time-ms)
                                  receipt))]
      (show/dispatch-tool! runtime tool arguments
                           {:conversation-id session :run-id (str session "-run") :command-id command-id}))))

(defn- set-at! [runtime time-ms session command-id instance-id param value]
  (tool-at! runtime time-ms session command-id "set_parameter"
            {:instance-id instance-id :param param :value value}))

(defn- launch! [runtime target]
  (let [receipt (command-at! runtime 0 {:op :cue/launch :cue-id :wash
                                        :source {:adapter :repl :session-id "repl"}
                                        :launch {:mode :persistent :targets [target]}})]
    (is (= :accepted (:status receipt)))
    (:instance-id receipt)))

(defn- outcome [runtime event-id]
  (last (filter #(= event-id (:event-id %)) (:recent (show/schedule runtime)))))

(defn- limit-context [instance-id bar]
  {:destination {:target :param :instance-id instance-id :param :level}
   :bar bar :limit 2})

(deftest two-agents-share-the-per-destination-limit-across-beats
  (let [{:keys [runtime frame]} (harness 4)]
    (try
      (let [left (launch! runtime :left)
            right (launch! runtime :right)]
        (testing "a retry and a new no-op set leave the second slot available"
          (let [first-set (set-at! runtime 250 "agent-a" "first" left :level 0.2)]
            (is (= :accepted (:status first-set)))
            (is (= [51 0] @frame))
            (is (= first-set (set-at! runtime 350 "agent-a" "first" left :level 0.2)))
            (is (= :accepted (:status (set-at! runtime 400 "agent-b" "same-value" left :level 0.2))))
            (is (= [51 0] @frame))))
        (let [second-set (set-at! runtime 750 "agent-b" "second" left :level 0.8)]
          (is (= :accepted (:status second-set)))
          (is (= [204 0] @frame))
          (is (= second-set (set-at! runtime 1000 "agent-b" "second" left :level 0.8))))
        (testing "the third write from either agent leaves the committed value and DMX at the second value"
          (let [refusal (set-at! runtime 1250 "agent-a" "third" left :level 0.4)]
            (is (= [:rejected :rate-limited] ((juxt :status :code) refusal)))
            (is (= (limit-context left 0) (select-keys (:details refusal) [:destination :bar :limit])))
            (is (= 0.8 (get-in @(:state runtime) [:model :instances left :params :level])))
            (is (= [204 0] @frame))))
        (testing "another instance and another parameter each have their own allowance"
          (is (= :accepted (:status (set-at! runtime 1350 "agent-b" "right-level" right :level 0.4))))
          (is (= [204 102] @frame))
          (is (= :accepted (:status (set-at! runtime 1450 "agent-b" "left-trim" left :trim 0.2))))
          (is (= [255 102] @frame)))
        (testing "the bar line restores the allowance and human writes still apply after it is spent"
          (is (= :accepted (:status (set-at! runtime 2000 "agent-a" "next-first" left :level 0.4))))
          (is (= [153 102] @frame))
          (is (= :accepted (:status (set-at! runtime 2100 "agent-b" "next-second" left :level 0.6))))
          (is (= [204 102] @frame))
          (doseq [[now adapter value expected] [[2200 :push-3 0.2 [102 102]]
                                                [2300 :repl 0.0 [51 102]]]]
            (is (= :accepted (:status (command-at! runtime now {:op :param/set :instance-id left :param :level
                                                                :value value :source {:adapter adapter :session-id (name adapter)}}))))
            (is (= expected @frame)))))
      (finally (show/stop! runtime)))))

(deftest scheduled-sets-and-ramp-starts-share-the-limit-with-direct-writes-in-three-four
  (let [{:keys [runtime frame]} (harness 3)]
    (try
      (let [left (launch! runtime :left)
            action {:instance-id left :param :level}
            events (mapv #(merge action %)
                         [{:id "ramp-first" :op :param/ramp :to 0.8 :over {:beats 1} :at {:beat 0.5}}
                          {:id "set-limited" :op :param/set :value 0.2 :at {:beat 2.5}}
                          {:id "ramp-limited" :op :param/ramp :to 1.0 :over {:beats 1} :at {:beat 2.75}}
                          {:id "set-next" :op :param/set :value 0.4 :at {:beat 3}}])]
        (is (= :accepted (:status (tool-at! runtime 100 "agent-b" "plan" "schedule_events" {:events events}))))
        (show/tick! runtime 250)
        (is (= :fired (:status (outcome runtime "ramp-first"))))
        (is (= ["ramp-first"] (mapv :event-id (:ramps (show/schedule runtime)))))
        (show/tick! runtime 500)
        (is (= [102 0] @frame))
        (show/tick! runtime 750)
        (is (= [204 0] @frame))
        (is (= :completed (:status (outcome runtime "ramp-first"))))
        (testing "samples and completion did not spend an extra slot"
          (is (= :accepted (:status (set-at! runtime 900 "agent-a" "after-ramp" left :level 0.6))))
          (is (= [153 0] @frame)))
        (testing "the quota applies when the scheduled retarget is due"
          (doseq [[now event] [[1250 "set-limited"] [1375 "ramp-limited"]]]
            (show/tick! runtime now)
            (let [refusal (outcome runtime event)]
              (is (= [:cancelled :rate-limited] ((juxt :status :reason) refusal)))
              (is (= (limit-context left 0) (select-keys refusal [:destination :bar :limit]))))
            (is (empty? (:ramps (show/schedule runtime))))
            (is (= [153 0] @frame))))
        (testing "the scheduled set fires at the 3/4 bar line and spends the first slot there"
          (show/tick! runtime 1500)
          (is (= 3.0 (:beat (show/schedule runtime))))
          (is (= :fired (:status (outcome runtime "set-next"))))
          (is (= [102 0] @frame))
          (is (= :accepted (:status (set-at! runtime 1600 "agent-a" "next-direct" left :level 0.8))))
          (is (= [204 0] @frame))
          (let [refusal (set-at! runtime 1700 "agent-b" "next-extra" left :level 0.2)]
            (is (= [:rejected :rate-limited] ((juxt :status :code) refusal)))
            (is (= (limit-context left 1) (select-keys (:details refusal) [:destination :bar :limit]))))
          (is (= [204 0] @frame))))
      (finally (show/stop! runtime)))))

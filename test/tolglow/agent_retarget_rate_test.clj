(ns tolglow.agent-retarget-rate-test
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.connections :as connections]
            [tolglow.persistence :as persistence]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.transit :as transit])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(def ^:private dimmer-schema {:type :number :default 0.0 :bounds [0.0 1.0]})

(def ^:private repl {:adapter :repl :session-id "repl"})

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

(defn- submit-at! [runtime time-ms type payload]
  (let [reply (show/submit! runtime type payload)]
    (show/tick! runtime time-ms)
    (deref reply 1000 ::missing-reply)))

(defn- command-at! [runtime time-ms command]
  (submit-at! runtime time-ms :command command))

(defn- dispatch-at! [time-ms dispatch!]
  ;; Tick after the public adapter enqueues its command and before it waits.
  (let [submit! show/submit!]
    (with-redefs [show/submit! (fn [rt type payload & [authority]]
                                (let [receipt (submit! rt type payload authority)]
                                  (show/tick! rt time-ms)
                                  receipt))]
      (dispatch!))))

(defn- tool-at! [runtime time-ms session command-id tool arguments]
  (dispatch-at! time-ms #(show/dispatch-tool! runtime tool arguments
                                             {:conversation-id session :run-id (str session "-run")
                                              :command-id command-id})))

(defn- set-at! [runtime time-ms session command-id instance-id param value]
  (tool-at! runtime time-ms session command-id "set_parameter"
            {:instance-id instance-id :param param :value value}))

(defn- launch!
  ([runtime target] (launch! runtime 0 target))
  ([runtime time-ms target]
   (let [receipt (command-at! runtime time-ms {:op :cue/launch :cue-id :wash
                                              :source repl
                                              :launch {:mode :persistent :targets [target]}})]
     (is (= :accepted (:status receipt)))
     (:instance-id receipt))))

(defn- outcome [runtime event-id]
  (last (filter #(= event-id (:event-id %)) (:recent (show/schedule runtime)))))

(defn- limit-context [instance-id bar]
  {:destination {:target :param :instance-id instance-id :param :level}
   :bar bar :limit 2})

(def ^:private studio-headers {"host" "localhost" "accept" "application/transit+json"})

(defn- studio-read
  ([handler uri] (studio-read handler uri nil))
  ([handler uri query]
   (let [response (handler {:request-method :get :uri uri :query-string query :headers studio-headers})]
     (is (= 200 (:status response)))
     (transit/decode (:body response)))))

(defn- studio-limit [handler]
  (get-in (studio-read handler "/api/settings") [:agent-rate-limits :retargets-per-bar]))

(defn- rate-status [runtime handler]
  (let [owner (:agent-rate-limits (show/snapshot runtime))
        studio (:agent-rate-limits (studio-read handler "/api/state"))]
    (is (= owner studio))
    owner))

(defn- bar-limits [rate-status]
  ((juxt :bar :current-retargets-per-bar :next-retargets-per-bar) rate-status))

(defn- source-count [session-id count]
  {:source {:adapter :agent :session-id session-id} :count count})

(defn- studio-settings-at!
  ([runtime handler time-ms limit] (studio-settings-at! runtime handler time-ms limit {}))
  ([runtime handler time-ms limit editing-basis]
   (let [payload (merge editing-basis
                        {:scope "agent-rate-limits" :values {:retargets-per-bar limit}
                         :runtime-id (:id runtime) :expected-epoch (get-in @(:state runtime) [:model :epoch])})
         response (dispatch-at! time-ms
                    #(handler {:request-method :post :uri "/api/settings"
                               :headers (assoc studio-headers "content-type" "application/transit+json"
                                                              "x-tolglow-form" "studio-v1")
                               :body (ByteArrayInputStream. (.getBytes ^String (transit/encode payload) StandardCharsets/UTF_8))}))]
     [(:status response) (transit/decode (:body response))])))

(defn- settings-at! [runtime time-ms source limit]
  (submit-at! runtime time-ms :settings {:scope :agent-rate-limits
                                        :values {:retargets-per-bar limit} :source source}))

(defn- rate-receipt [ack]
  [(:status ack) (:code ack) (select-keys (:details ack) [:bar :limit])])

(deftest a-visited-bar-keeps-its-limit-after-an-adjacent-phase-nudge
  (doseq [attempt? [false true]]
    (testing (if attempt? "the initial visit refused a write" "the initial visit had no writes")
      (let [{:keys [runtime frame]} (harness 7/2)
            manager (connections/sync (:connections runtime))
            status #(bar-limits (:agent-rate-limits (show/snapshot runtime)))
            step! (fn [beat time-ms]
                    (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms time-ms
                                                       :beat beat :bpm 120 :playing? true :confidence 1
                                                       :meter {:beats-per-bar 7/2 :bars-per-phrase 4}})
                    (show/tick! runtime time-ms))]
        (try
          (let [left (launch! runtime :left)]
            (is (= :accepted (:status (settings-at! runtime 50 repl 0))))
            (sync/select-source! manager :midi-clock)
            (step! 3.55 100)
            (is (= [1 0 0] (status)))
            (when attempt?
              (is (= [:rejected :rate-limited {:bar 1 :limit 0}]
                     (rate-receipt (set-at! runtime 100 "agent" "first" left :level 0.2)))))
            (step! 3.45 150)
            (is (= :accepted (:status (settings-at! runtime 150 repl 1))))
            (is (= [0 2 1] (status)))

            (step! 3.55 200)
            (is (= [1 0 1] (status)))
            (is (= [:rejected :rate-limited {:bar 1 :limit 0}]
                   (rate-receipt (set-at! runtime 200 "agent" "revisit" left :level 0.4))))
            (is (= [0 0] @frame))

            (step! 7.05 250)
            (is (= [2 1 1] (status)))
            (is (= :accepted (:status (set-at! runtime 250 "agent" "new-bar" left :level 0.8))))
            (is (= [204 0] @frame)))
          (finally (show/stop! runtime)))))))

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

(deftest the-allowance-and-scheduled-retarget-share-a-fractional-bar-line
  (let [{:keys [runtime frame]} (harness 1/3)
        status #(bar-limits (:agent-rate-limits (show/snapshot runtime)))]
    (try
      (let [left (launch! runtime :left)]
        (is (= :accepted
               (:status (command-at! runtime 0 {:op :transport/set :source repl :transport {:bpm 20}}))))
        (is (= :accepted (:status (settings-at! runtime 50 repl 0))))
        (is (= :accepted
               (:status (tool-at! runtime 100 "agent" "fractional-bar-plan" "schedule_events"
                                  {:events [{:id "next-bar" :op :param/set :instance-id left :param :level
                                             :value 0.8 :at {:bar 1}}]}))))
        (show/tick! runtime (Math/nextDown (Math/nextDown 1000.0)))
        (is (= (Math/nextDown (double 1/3)) (:beat (show/schedule runtime))))
        (is (= [0 2 0] (status)))
        (is (nil? (outcome runtime "next-bar")))

        (show/tick! runtime 1000)
        (is (= (double 1/3) (:beat (show/schedule runtime))))
        (is (= [1 0 0] (status)))
        (is (= {:status :cancelled :reason :rate-limited :bar 1 :limit 0}
               (select-keys (outcome runtime "next-bar") [:status :reason :bar :limit])))
        (is (= [0 0] @frame)))
      (finally (show/stop! runtime)))))

(deftest an-explicit-bar-and-the-next-bar-grid-use-the-same-decimal-meter-line
  (let [{:keys [runtime frame]} (harness 2.1)
        status #(bar-limits (:agent-rate-limits (show/snapshot runtime)))]
    (try
      (let [left (launch! runtime :left)
            event {:op :param/set :instance-id left :param :level :value 0.8}
            events [(assoc event :id "explicit-bar" :at {:bar 3})
                    (assoc event :id "next-grid" :grid {:bars 1})
                    (assoc event :id "three-bar-grid" :grid {:bars 3.0})
                    (assoc event :id "phrase-grid" :grid {:phrases 1})]]
        (is (= :accepted
               (:status (command-at! runtime 0 {:op :transport/set :source repl
                                                :transport {:bpm 126 :meter {:beats-per-bar 2.1 :bars-per-phrase 3}}}))))
        (is (= :accepted (:status (settings-at! runtime 2100 repl 0))))
        (is (= :accepted
               (:status (tool-at! runtime 2200 "agent" "decimal-bar-plan" "schedule_events" {:events events}))))
        (is (= [6.3 6.3 6.3 6.3] (mapv :due-beat (:upcoming (show/schedule runtime)))))

        (show/tick! runtime (Math/nextDown 3000.0))
        (is (= (Math/nextDown 6.3) (:beat (show/schedule runtime))))
        (is (= [2 2 0] (status)))
        (is (nil? (outcome runtime "explicit-bar")))
        (is (nil? (outcome runtime "next-grid")))

        (show/tick! runtime 3000)
        (is (= 6.3 (:beat (show/schedule runtime))))
        (is (= [3 0 0] (status)))
        (doseq [{:keys [id]} events]
          (is (= {:status :cancelled :reason :rate-limited :bar 3 :limit 0}
                 (select-keys (outcome runtime id) [:status :reason :bar :limit]))))
        (is (= [0 0] @frame))

        (show/tick! runtime (Math/nextUp 3000.0))
        (is (= (Math/nextUp 6.3) (:beat (show/schedule runtime))))
        (is (= [3 0 0] (status))))
      (finally (show/stop! runtime)))))

(deftest operator-rate-settings-take-effect-at-the-next-seven-eight-bar-and-survive-restore
  (let [{:keys [runtime frame]} (harness 7/2)
        handler (studio/handler runtime)
        status #(rate-status runtime handler)
        write! (fn [time-ms instance-id value]
                 (set-at! runtime time-ms "settings-agent" (str "settings-level-" time-ms) instance-id :level value))]
    (try
      (let [left (launch! runtime :left)]
        (is (= [0 2 2] (bar-limits (status))))
        (is (= :accepted (:status (write! 250 left 0.2))))
        (testing "Studio writes the shared setting, while agent and invalid requests leave it intact"
          (let [basis {:expected-retargets-per-bar 2}
                [status ack] (studio-settings-at! runtime handler 500 1 basis)]
            (is (= [200 :accepted] [status (:status ack)]))
            (let [[status ack] (studio-settings-at! runtime handler 525 7 basis)]
              (is (= [422 :rejected] [status (:status ack)]))
              (is (= {:code :stale-retarget-limit :current 1} (:details ack)))
              (is (= 1 (studio-limit handler)))))
          (let [ack (settings-at! runtime 550 {:adapter :agent :session-id "settings-agent"} 5)]
            (is (= [:rejected :operator-required] [(:status ack) (get-in ack [:details :code])])))
          (let [[status ack] (studio-settings-at! runtime handler 575 -1)]
            (is (= [422 :rejected :invalid-agent-rate-limits] [status (:status ack) (get-in ack [:details :code])])))
          (is (= 1 (studio-limit handler)))
          (is (= [0 2 1] (bar-limits (status)))))
        (testing "the previous budget lasts until beat 3.5, then the Studio limit applies"
          (is (= :accepted (:status (write! 600 left 0.4))))
          (is (= [:rejected :rate-limited {:bar 0 :limit 2}] (rate-receipt (write! 1749 left 0.6))))
          (let [before-line (status)]
            (is (= [0 2 1] (bar-limits before-line)))
            (is (= [(source-count "settings-agent" 1)] (:refusals before-line))))
          (is (= [102 0] @frame))
          (show/tick! runtime 1750)
          (is (= 3.5 (:beat (show/schedule runtime))))
          (is (= [1 1 1] (bar-limits (status))) "The next budget is visible before any write in this bar")
          (is (= :accepted (:status (write! 1750 left 0.8))))
          (is (= [:rejected :rate-limited {:bar 1 :limit 1}] (rate-receipt (write! 1760 left 0.6))))
          (is (= [(source-count "settings-agent" 2)] (:refusals (status))))
          (is (= [204 0] @frame)))
        (let [source (show/export-show-source runtime)
              saved (:model (persistence/read-string source))
              epoch (:epoch (show/snapshot runtime))]
          (testing "the REPL edits the same setting for the following bar"
            (is (= :accepted (:status (settings-at! runtime 1770 repl 0))))
            (is (= 0 (studio-limit handler)))
            (is (= [1 1 0] (bar-limits (status))))
            (is (= [:rejected :rate-limited {:bar 1 :limit 1}] (rate-receipt (write! 1780 left 0.6))))
            (is (= [:rejected :rate-limited {:bar 2 :limit 0}] (rate-receipt (write! 3500 left 0.6))))
            (is (= [(source-count "settings-agent" 4)] (:refusals (status)))))
          (testing "restore carries the saved limit into a fresh budget in the saved bar"
            (is (= 1 (get-in saved [:settings :agent-rate-limits :retargets-per-bar])))
            (is (nil? (get-in saved [:extensions :tolglow.agent-retargets/windows])))
            (is (nil? (get-in saved [:extensions :tolglow.agent-retargets/refusals])))
            (is (= :accepted (:status (submit-at! runtime 3510 :import {:source source}))))
            (is (= (inc epoch) (:epoch (studio-read handler "/api/state"))))
            (is (= 1 (studio-limit handler)))
            (let [restored-status (status)]
              (is (= [1 1 1] (bar-limits restored-status)))
              (is (= [] (:refusals restored-status)))
              (is (= 0 (:other-refusals restored-status))))
            (let [restored (:model @(:state runtime))
                  restored-id (first (keys (:instances restored)))
                  time-ms (:time-ms restored)]
              (is (not= left restored-id))
              (is (= :accepted (:status (write! (+ time-ms 10) restored-id 0.4))))
              (is (= [:rejected :rate-limited {:bar 1 :limit 1}]
                     (rate-receipt (write! (+ time-ms 20) restored-id 0.6))))
              (is (= [(source-count "settings-agent" 1)] (:refusals (status))))
              (is (= [102 0] @frame))))))
      (finally (show/stop! runtime)))))

(deftest an-admitted-linked-knob-envelope-reaches-its-target-past-the-first-two-samples
  (let [{:keys [runtime frame]} (harness 4)]
    (try
      (let [left (launch! runtime :left)
            created (command-at! runtime 50 {:op :knob/create :knob-id "ramp-test" :name "Ramped"
                                             :source repl :value 0.0
                                             :links [{:id "level" :destination {:kind :param :cue-id :wash :param :level}
                                                      :range [0.0 1.0] :envelope {:attack {:beats 1} :release {:beats 1}}}]})
            turn (tool-at! runtime 125 "agent-a" "knob-envelope-turn" "knob"
                           {:op "set" :knob-id "ramp-test" :value 1.0})]
        (is (= [:accepted :accepted] (mapv :status [created turn])))
        (is (= [51 102 153 204 255 255]
               (mapv (fn [time-ms] (show/tick! runtime time-ms) (first @frame)) [225 325 425 525 625 725])))
        (is (= 1.0 (get-in @(:state runtime) [:model :instances left :params :level]))))
      (finally (show/stop! runtime)))))

(defn- level-envelope-link [beats]
  {:id "level" :destination {:kind :param :cue-id :wash :param :level}
   :range [0.0 1.0] :envelope {:attack {:beats beats} :release {:beats beats}}})

(defn- knob-at! [runtime time-ms session command-id knob-id fields]
  (tool-at! runtime time-ms session command-id "knob" (assoc fields :knob-id knob-id)))

(defn- knob-state [runtime knob-id]
  (get-in @(:state runtime) [:model :knobs :knobs knob-id]))

(deftest retarget-refusals-group-direct-scheduled-and-linked-writes-by-session
  (let [{:keys [runtime]} (harness 4)
        handler (studio/handler runtime)
        dispatch! (fn [time-ms session run tool arguments]
                    (dispatch-at! time-ms
                      #(show/dispatch-tool! runtime tool arguments
                         {:conversation-id session :run-id run :actor (str run "-actor") :command-id run})))
        post! (fn [time-ms]
                (dispatch! time-ms "session-a" "plan" "schedule_events"
                           {:events [{:id "two-targets" :op :param/set :cue-id :wash
                                      :param :level :value 0.75 :at {:beat 5}}]}))
        turn! (fn [time-ms knob-id]
                (dispatch! time-ms "session-b" knob-id "knob" {:op "set" :knob-id knob-id :value 0.5}))]
    (try
      (let [left (launch! runtime :left)
            right (launch! runtime :right)
            direct! (fn [time-ms]
                      (dispatch! time-ms "session-a" "direct" "set_parameter"
                                 {:instance-id left :param :level :value 0.25}))
            expected {:status :cancelled :reason :rate-limited :bar 1 :limit 0}
            envelope (level-envelope-link 1)]
        (doseq [[id link] [["immediate" (dissoc envelope :envelope)] ["ramped" envelope]]]
          (is (= :accepted (:status (command-at! runtime 50 {:op :knob/create :knob-id id :name id
                                                             :source repl :value 0.0 :links [link]})))))
        (is (not= left right))
        (is (= :accepted (:status (settings-at! runtime 100 repl 0))))
        (let [posted (post! 2020)
              {:keys [runtime-id epoch revision]} (studio-read handler "/api/state")]
          (is (= :accepted (:status posted)))
          (is (= [] (:refusals (rate-status runtime handler))) "Posting does not attempt the retarget")
          (doseq [time-ms [2100 2150]]
            (is (= [:rejected :rate-limited {:bar 1 :limit 0}] (rate-receipt (direct! time-ms)))))
          (let [query (str "runtime-id=" runtime-id "&epoch=" epoch "&revision=" revision)
                partial (studio-read handler "/api/state" query)]
            (is (true? (:partial? partial)) "The denial leaves the authoring revision unchanged")
            (is (= [(source-count "session-a" 1)] (get-in partial [:agent-rate-limits :refusals]))))
          (doseq [time-ms [2200 2250]]
            (let [receipt (turn! time-ms "immediate")]
              (is (= :accepted (:status receipt)))
              (is (= [[:rejected :rate-limited]] (mapv (juxt :status :code) (:links receipt))))))
          (doseq [time-ms [2300 2350]]
            (is (= [:rejected :rate-limited {:bar 1 :limit 0}] (rate-receipt (turn! time-ms "ramped")))))
          (is (= #{(source-count "session-a" 1) (source-count "session-b" 3)}
                 (set (:refusals (rate-status runtime handler)))))
          (show/tick! runtime 2501)
          (is (= expected (select-keys (outcome runtime "two-targets") (keys expected))))
          (is (= posted (post! 2510)))
          (let [due (rate-status runtime handler)]
            (is (= #{(source-count "session-a" 3) (source-count "session-b" 3)} (set (:refusals due))))
            (is (= 0 (:other-refusals due)))
            (is (= :accepted (:status (settings-at! runtime 2600 repl 1))))
            (is (= :accepted (:status (direct! 4010))) "The same refused ID can still be admitted in the next bar")
            (is (= (:refusals due) (:refusals (rate-status runtime handler)))))))
      (finally (show/stop! runtime)))))

(deftest retarget-refusal-source-rows-are-bounded-and-retained
  (let [{:keys [runtime]} (harness 4)
        handler (studio/handler runtime)]
    (try
      (let [left (launch! runtime :left)
            refuse! (fn [id session]
                      (show/submit! runtime {:op :param/set :instance-id left :param :level :value 0.5
                                             :command-id id :source {:adapter :agent :session-id session}}))
            named-sources (mapv #(str "session-" %) (range 66))]
        (is (= :accepted (:status (settings-at! runtime 100 repl 0))))
        (let [replies (into [(refuse! "overlong-label" (apply str (repeat 129 "x")))
                             (refuse! "anonymous" nil)]
                            (map #(refuse! % %)) named-sources)]
          (show/tick! runtime 2000)
          (is (= {:rate-limited 68} (frequencies (map #(:code (deref % 1000 ::timeout)) replies)))))
        (let [known (set (cons {:source {:adapter :agent} :count 1}
                               (map #(source-count % 1) (take 63 named-sources))))
              before (rate-status runtime handler)]
          (is (= known (set (:refusals before))))
          (is (= 64 (count (:refusals before))))
          (is (= 4 (:other-refusals before)))
          (let [replies [(refuse! "retained-again" (first named-sources))
                         (refuse! "overflow-again" (peek named-sources))]]
            (show/tick! runtime 2100)
            (is (= [:rate-limited :rate-limited]
                   (mapv #(:code (deref % 1000 ::timeout)) replies))))
          (let [after (rate-status runtime handler)]
            (is (= (-> known (disj (source-count "session-0" 1)) (conj (source-count "session-0" 2)))
                   (set (:refusals after))))
            (is (= 5 (:other-refusals after))))))
      (finally (show/stop! runtime)))))

(deftest agents-share-the-allowance-for-starting-and-retargeting-a-knob-envelope
  (let [{:keys [runtime frame]} (harness 4)
        knob-id "moving-level"
        turn! (fn [time-ms agent command-id value]
                (knob-at! runtime time-ms agent command-id knob-id {:op "set" :value value}))]
    (try
      (let [left (launch! runtime :left)]
        (is (= :accepted (:status (command-at! runtime 50 {:op :knob/create :knob-id knob-id :name "Moving level"
                                                            :source repl :value 0.0 :links [(level-envelope-link 1)]}))))
        (testing "unchanged turns before or during a move do not spend an allowance"
          (is (= :accepted (:status (turn! 75 "agent-a" "same-start-a" 0.0))))
          (is (= :accepted (:status (turn! 100 "agent-b" "same-start-b" 0.0))))
          (is (= :accepted (:status (turn! 125 "agent-a" "start" 1.0))))
          (is (= :accepted (:status (turn! 225 "agent-b" "same-target" 1.0))))
          (is (= [51 0] @frame))
          (is (= :accepted (:status (turn! 325 "agent-b" "retarget" 0.8)))))
        (testing "a third authored move is refused and continuation stays free"
          (let [rejected (knob-at! runtime 375 "agent-a" "extra" knob-id {:op "nudge" :delta -0.5})]
            (is (= [:rejected :rate-limited] ((juxt :status :code) rejected)))
            (is (= "extra" (:command-id rejected)))
            (is (= (limit-context left 0) (select-keys (:details rejected) [:destination :bar :limit]))))
          (is (= 0.8 (:value (knob-state runtime knob-id))))
          (is (= :accepted (:status (turn! 425 "agent-a" "same-exhausted" 0.8))))
          (let [right (launch! runtime 450 :right)
                link (get-in (show/snapshot runtime) [:knobs :knobs 0 :links 0])]
            (is (some? right))
            (is (= [left right] (:targets link)) "Either running instance can receive the next turn")
            (is (= [left] (get-in link [:moving :targets])) "Only the original instance is moving"))
          (show/tick! runtime 550)
          (is (= [204 0] @frame) "The admitted move completes without writing the later launch"))
        (testing "a human can turn the knob in the same bar after both agent slots were spent"
          (is (= :accepted (:status (command-at! runtime 650 {:op :knob/set :knob-id knob-id
                                                               :source repl :value 0.4}))))
          (show/tick! runtime 1150)
          (is (= [102 102] @frame))))
      (finally (show/stop! runtime)))))

(deftest replacing-a-moving-link-spends-an-allowance-and-keeps-the-last-admitted-envelope
  (let [{:keys [runtime frame]} (harness 4)
        knob-id "agent-owned-level"
        knob! (fn [time-ms command-id fields]
                (knob-at! runtime time-ms "agent-a" command-id knob-id fields))]
    (try
      (let [left (launch! runtime :left)]
        (is (= :accepted (:status (knob! 25 "create" {:op "create" :name "Agent level" :value 0.0}))))
        (is (= :accepted (:status (knob! 50 "add" {:op "link" :link (level-envelope-link 1)}))))
        (is (= :accepted (:status (knob! 125 "start" {:op "set" :value 1.0}))))
        (let [replacement (knob! 225 "replace" {:op "link" :link (level-envelope-link 2)})
              links (:links (knob-state runtime knob-id))
              rejected (knob! 325 "extra-link" {:op "link" :link (assoc (level-envelope-link 1) :range [0.0 0.5])})]
          (is (= [:accepted true] ((juxt :status :replaced?) replacement)))
          (is (= [:rejected :rate-limited] ((juxt :status :code) rejected)))
          (is (= (limit-context left 0) (select-keys (:details rejected) [:destination :bar :limit])))
          (is (= links (:links (knob-state runtime knob-id))))
          (is (= :accepted (:status (knob! 375 "same-link" {:op "link" :link (level-envelope-link 2)}))))
          (show/tick! runtime 775)
          (is (= [191 0] @frame) "The admitted two-beat envelope still has its rate")
          (show/tick! runtime 1225)
          (is (= [255 0] @frame))))
      (finally (show/stop! runtime)))))

(deftest an-equal-value-write-that-interrupts-a-knob-move-spends-an-agent-allowance
  (doseq [mode [:direct :scheduled :available :performer]]
    (testing (name mode)
      (let [{:keys [runtime frame]} (harness 4)
            knob-id "moving-level"]
        (try
          (let [left (launch! runtime :left)
                write! (fn [now id value] (set-at! runtime now "agent" id left :level value))]
            (is (= :accepted (:status (command-at! runtime 50 {:op :knob/create :knob-id knob-id
                                                               :name "Moving level" :source repl :value 0.0
                                                               :links [(level-envelope-link 1)]}))))
            (is (= :accepted (:status (knob-at! runtime 125 "agent" "first" knob-id {:op "set" :value 1.0}))))
            (when (not= :available mode)
              (is (= :accepted (:status (knob-at! runtime 325 "agent" "second" knob-id {:op "set" :value 0.8})))))
            (show/tick! runtime 375)
            (let [value (get-in @(:state runtime) [:model :instances left :params :level])
                  captured @frame]
              (is (< 0.0 value 0.8))
              (case mode
                :direct
                (is (= [:rejected :rate-limited {:bar 0 :limit 2}]
                       (rate-receipt (write! 375 "same-value" value))))
                :scheduled
                (do (is (= :accepted
                           (:status (tool-at! runtime 375 "agent" "equal-value-plan" "schedule_events"
                                              {:events [{:id "equal-value" :op :param/set :instance-id left
                                                         :param :level :value value :at {:beat 0.75}}]}))))
                    (is (= {:status :cancelled :reason :rate-limited :bar 0 :limit 2}
                           (select-keys (outcome runtime "equal-value") [:status :reason :bar :limit]))))
                :available
                (do (is (= :accepted (:status (write! 375 "same-value" value))))
                    (is (= [:rejected :rate-limited {:bar 0 :limit 2}]
                           (rate-receipt (write! 400 "extra" 0.7)))))
                :performer
                (is (= :accepted (:status (command-at! runtime 375 {:op :param/set :instance-id left
                                                                    :param :level :value value :source repl})))))
              (show/tick! runtime 1000)
              (is (= (if (#{:direct :scheduled} mode) [204 0] captured) @frame))))
          (finally (show/stop! runtime)))))))

(deftest a-move-with-an-exhausted-target-does-not-write-sibling-links-or-spend-their-allowance
  (let [{:keys [runtime frame]} (harness 4)
        knob-id "two-links"]
    (try
      (let [left (launch! runtime :left)
            right (launch! runtime :right)
            trim {:id "trim" :destination {:kind :param :instance-id left :param :trim} :range [0.0 1.0]}]
        (is (= :accepted (:status (command-at! runtime 50 {:op :knob/create :knob-id knob-id :name "Two links"
                                                            :source repl :value 0.0
                                                            :links [trim (level-envelope-link 1)]}))))
        (is (= :accepted (:status (set-at! runtime 125 "agent-a" "right-first" right :level 0.2))))
        (is (= :accepted (:status (set-at! runtime 225 "agent-b" "right-second" right :level 0.4))))
        (let [before (knob-state runtime knob-id)
              rejected (knob-at! runtime 325 "agent-a" "both-links" knob-id {:op "set" :value 0.45})]
          (is (= [:rejected :rate-limited] ((juxt :status :code) rejected)))
          (is (= (limit-context right 0) (select-keys (:details rejected) [:destination :bar :limit])))
          (is (= before (knob-state runtime knob-id)))
          (show/tick! runtime 825)
          (is (= [0 102] @frame) "Neither the immediate write nor the envelope was admitted"))
        (is (= :accepted (:status (set-at! runtime 925 "agent-a" "trim-first" left :trim 0.2))))
        (is (= :accepted (:status (set-at! runtime 1025 "agent-b" "trim-second" left :trim 0.4))))
        (is (= [:rejected :rate-limited]
               ((juxt :status :code) (set-at! runtime 1125 "agent-b" "trim-third" left :trim 0.6))))
        (is (= [102 102] @frame)))
      (finally (show/stop! runtime)))))

(deftest restoring-an-agent-envelope-keeps-only-its-original-destinations
  (let [{:keys [runtime frame]} (harness 4)
        knob-id "saved-envelope"]
    (try
      (let [left (launch! runtime :left)]
        (is (= :accepted (:status (command-at! runtime 50 {:op :knob/create :knob-id knob-id :name "Saved envelope"
                                                            :source repl :value 0.0 :links [(level-envelope-link 1)]}))))
        (is (= :accepted (:status (knob-at! runtime 125 "agent-a" "saved-turn" knob-id {:op "set" :value 1.0}))))
        (show/tick! runtime 225)
        (is (= [51 0] @frame))
        (let [source (show/export-show-source runtime)]
          (is (= :accepted (:status (submit-at! runtime 250 :import {:source source}))))
          (let [restored (first (keys (get-in @(:state runtime) [:model :instances])))]
            (is (some? restored))
            (is (not= left restored))
            (is (some? (launch! runtime 350 :right)))
            (show/tick! runtime 725)
            (is (= [255 0] @frame) "The restored launch finishes its move and the later launch stays untouched")
            (let [{:keys [history history-order]} (get-in @(:state runtime) [:model :control])
                  source (some (fn [id]
                                 (let [{:keys [op instance-id param source]} (get-in history [id :command])]
                                   (when (and (= :param/set op) (= restored instance-id) (= :level param)) source)))
                               (rseq history-order))]
              (is (= {:adapter :agent :session-id "agent-a"} (select-keys source [:adapter :session-id])))))))
      (finally (show/stop! runtime)))))

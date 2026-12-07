(ns tolglow.human-holds-test
  "A performer's hold keeps agents off a control they touched, and agent
  writes on one line resolve by admission order (#854). Every scenario goes
  through the real owner command path and observes captured ArtDmx packets."
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [clojure.test :refer [deftest is testing]]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [tolglow.composition :as composition]
            [tolglow.connections :as connections]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.lighting-scenes-test :as lighting]
            [tolglow.persistence :as files]
            [tolglow.show :as show]))

(def ^:private effect
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- live-model []
  (control/new-show
   {:show-id :hold-test :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:wash effect}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}}))

(def ^:private agent-a {:adapter :agent :session-id "conversation-a"})

(def ^:private agent-b {:adapter :agent :session-id "conversation-b"})

(def ^:private push {:adapter :push-3 :session-id "push"})

(def ^:private x-touch {:adapter :x-touch :session-id "x-touch"})

(def ^:private repl {:adapter :repl :session-id "repl"})

(def ^:private operator {:operator-id :front-of-house})

(defn- harness
  ([] (harness {}))
  ([options]
   (let [packets (atom [])
         sink {:send! (fn [universes _]
                        (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}]
     {:rt (show/create-runtime (merge {:model (live-model) :sink sink :workspace-options nil} options))
      :packets packets})))

(defn- dense-agent-model
  "These tests fill one beat past the owner's per-tick command limit; the #831
  agent allowances would refuse that schedule first."
  []
  (assoc-in (live-model) [:settings :agent-event-limits]
            {:events-per-bar 4096 :events-per-bar-per-source 4096 :looks-per-bar 4096 :pending-events 256}))

(defn- dimmer [packets] (bit-and 255 (nth (peek @packets) 18)))

(defn- at!
  "Submit at time ms (120 BPM from beat 0 at 0 ms: beat = ms / 500), tick and
  return the receipt."
  ([rt time payload] (at! rt time payload nil))
  ([rt time payload authority]
   (let [reply (show/submit! rt :command payload authority)]
     (show/tick! rt time)
     (deref reply 1000 ::missing))))

(defn- tool!
  "Call an agent tool through show/dispatch-tool!, ticking the owner one
  millisecond at a time until it answers."
  [rt tool arguments metadata]
  (let [result (future (show/dispatch-tool! rt tool arguments metadata))]
    (loop [n 0]
      (when (and (not (realized? result)) (< n 400))
        (show/tick! rt (inc (get-in @(:state rt) [:model :time-ms])))
        (Thread/sleep 2)
        (recur (inc n))))
    (deref result 1000 ::timeout)))

(defn- beat [rt] (get-in @(:state rt) [:model :transport :beat]))

(defn- recent [rt] (:recent (show/schedule rt)))

(defn- outcome [rt event-id]
  (select-keys (last (filter #(= event-id (:event-id %)) (recent rt))) [:event-id :status :reason :by :held-by]))

(defn- launch! [rt]
  (:instance-id (at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent} :source repl})))

(defn- ramp [id event-id timing to over source]
  (merge {:op :param/ramp :event-id event-id :instance-id id :param :level :to to :over over :source source}
         timing))

(deftest a-push-write-holds-its-parameter-against-agent-ramps-until-the-bar-line
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            destination {:target :param :instance-id id :param :level}
            ;; Posted before the hold, due inside it.
            before (at! rt 250 (ramp id "before" {:at {:beat 6}} 1.0 {:beats 1} agent-a))
            ;; Beat 2: the grace ends on the first bar line at least one bar later, beat 8.
            pushed (at! rt 1000 {:op :param/set :instance-id id :param :level :value 0.4 :source push})
            held (show/schedule rt)
            snapshot-holds (get-in (show/snapshot rt) [:schedule :holds])
            compact (show/dispatch-tool! rt "inspect_schedule" {} {:run-id "run-a" :conversation-id "conversation-a"})
            inside (at! rt 1500 (ramp id "inside" {:in {:beats 1}} 1.0 {:beats 1} agent-a))
            after (at! rt 1500 (ramp id "after" {:at {:bar 2}} 1.0 {:beats 2} agent-a))
            frames (into (sorted-map) (map (fn [t] (show/tick! rt t) [(beat rt) (dimmer packets)]))
                         (range 2000 5250 250))]
        (is (= :accepted (:status before)))
        (is (= :accepted (:status pushed)))
        (testing "the hold is in the shared schedule projection, the Studio snapshot and the agent's compact view"
          (is (= [{:destination destination :touched? false :touched-beat 2.0 :released-beat 2.0 :until-beat 8.0
                   :source push}]
                 (:holds held)))
          (is (= (:holds held) snapshot-holds))
          (is (= [[(str id "/level") 8.0]] (:holds compact))))
        (testing "an agent ramp posted inside the hold is refused with the hold named"
          (is (= :rejected (:status inside)))
          (is (= :human-held (:code inside)))
          (is (= {:reason :human-held :destination destination :held-by push :until-beat 8.0}
                 (select-keys (:details inside) [:reason :destination :held-by :until-beat]))))
        (is (= :accepted (:status after)) "one due on the bar line that ends the grace is accepted")
        (testing "the ramp posted before the hold is cancelled when due"
          (is (= {:event-id "before" :status :cancelled :reason :human-held :held-by push} (outcome rt "before"))))
        (testing "the performer's value stays on the wire until the bar line, then the agent ramp starts there"
          (is (every? #(= 102 %) (vals (subseq frames < 8.0))) (pr-str frames))
          (is (= 102 (get frames 8.0)) "the ramp starts from the performer's value on beat 8")
          (is (<= 178 (get frames 9.0) 179))
          (is (= 255 (get frames 10.0)) (pr-str frames))
          (is (= {:event-id "after" :status :completed} (select-keys (last (recent rt)) [:event-id :status]))))
        (testing "the hold has ended in every view"
          (is (empty? (:holds (show/schedule rt))))
          (is (empty? (get-in (show/snapshot rt) [:schedule :holds])))))
      (finally (show/stop! rt)))))

(defn- fractional-release-scenario [release-ms end-bar]
  (let [model (update (live-model) :transport assoc :bpm 500/7
                      :meter {:beats-per-bar 5/7 :bars-per-phrase 4})
        {:keys [rt packets]} (harness {:model model})]
    (try
      (let [id (launch! rt)
            gesture {:instance-id id :param :level :control-id :encoder-1
                     :gesture-id :fractional-release :source push}
            begin (at! rt 100 (assoc gesture :op :gesture/begin) operator)
            sample (at! rt 200 (assoc gesture :op :gesture/sample :sequence 1 :value 0.4) operator)
            release (at! rt release-ms (assoc gesture :op :gesture/end :last-sequence 1) operator)
            hold (first (:holds (show/schedule rt)))
            compact (show/dispatch-tool! rt "inspect_schedule" {} {:run-id "fractional-release"})
            set-level {:op :param/set :instance-id id :param :level :value 0.8 :source agent-a}
            refused (at! rt 601 set-level)
            posted (at! rt 601 (assoc set-level :event-id "first-permitted" :at {:bar end-bar}))
            frames (mapv (fn [ms]
                           (show/tick! rt ms)
                           {:ms ms :beat (beat rt) :dimmer (dimmer packets)
                            :holds (:holds (show/schedule rt))})
                         [1199 1200 1799 1800])]
        {:instance-id id :gesture-statuses (mapv :status [begin sample release])
         :hold hold :compact (:holds compact)
         :refused (select-keys refused [:status :code :details])
         :posted (select-keys posted [:status :code :details :due-beats])
         :outcome (outcome rt "first-permitted") :frames frames})
      (finally (show/stop! rt)))))

(deftest a-push-release-on-a-fractional-bar-line-holds-for-one-full-bar
  (let [line (/ 5.0 7.0)]
    (doseq [[release-ms release-beat end-bar end-beat compact-end expected-dimmers]
            [[(Math/nextDown 600.0) (Math/nextDown line) 2 (/ 10.0 7.0) 1.429 [102 204 204 204]]
             [600.0 line 2 (/ 10.0 7.0) 1.429 [102 204 204 204]]
             [(Math/nextUp 600.0) (Math/nextUp line) 3 (/ 15.0 7.0) 2.143 [102 102 102 204]]]]
      (testing (str "a release at " release-ms " ms")
        (let [{:keys [instance-id gesture-statuses hold compact refused posted outcome frames]}
              (fractional-release-scenario release-ms end-bar)]
          (is (= [:accepted :accepted :accepted] gesture-statuses))
          (is (= {:touched? false :released-beat release-beat :until-beat end-beat :source push}
                 (select-keys hold [:touched? :released-beat :until-beat :source])))
          (is (= [[(str instance-id "/level") compact-end]] compact))
          (is (= [:rejected :human-held] ((juxt :status :code) refused)))
          (is (= push (get-in refused [:details :held-by])))
          (is (= end-beat (get-in refused [:details :until-beat])))
          (is (= :accepted (:status posted)))
          (is (= {:event-id "first-permitted" :status :fired} outcome))
          (is (= expected-dimmers (mapv :dimmer frames)))
          (is (empty? (:holds (peek frames)))))))))

(deftest direct-agent-tool-writes-to-a-held-control-are-refused
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            meta (fn [command-id] {:run-id "run-a" :conversation-id "conversation-a" :command-id command-id})
            _ (at! rt 1000 {:op :param/set :instance-id id :param :level :value 0.4 :source push})
            set-tool (tool! rt "set_parameter" {:instance-id id :param "level" :value 0.9} (meta "tool-set"))
            stop-tool (tool! rt "stop_instance" {:instance-id id} (meta "tool-stop"))
            ramp-tool (tool! rt "schedule_events" {:events [{:id "soon" :op "param/ramp" :instance-id id :param "level"
                                                             :to 1.0 :over {:beats 1} :in {:beats 1}}]}
                             (meta "tool-ramp"))]
        (is (= [:rejected :human-held] ((juxt :status :code) set-tool)))
        (is (= [:rejected :human-held] ((juxt :status :code) stop-tool)) "a hold on a parameter covers ending its instance")
        (is (= [:rejected :human-held] ((juxt :status :code) ramp-tool)))
        (is (some? (get-in @(:state rt) [:model :instances id])))
        (show/tick! rt 3000)
        (is (= 102 (dimmer packets)))
        (show/tick! rt 4100)
        (testing "after the grace the same tool writes again"
          (is (= :accepted (:status (tool! rt "set_parameter" {:instance-id id :param "level" :value 0.9} (meta "tool-set-2")))))
          (show/tick! rt 4500)
          (is (= 230 (dimmer packets)))))
      (finally (show/stop! rt)))))

(deftest a-held-opacity-refuses-an-agent-group-write-as-one-command
  (let [packets (atom [])
        published (atom [])
        model (update-in (live-model) [:rig :fixtures] conj
                         {:id :right :universe 1 :address 2 :channels {:dimmer 1}})
        rt (show/create-runtime {:model model :workspace-options nil
                                 :sink {:send! (fn [universes _]
                                                 (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}})
        launch (fn [time fixture]
                 (at! rt time {:op :cue/launch :cue-id :wash :source repl
                               :launch {:mode :persistent :params {:level 1.0} :targets [fixture]}}))
        group (fn [time source selector action]
                (at! rt time {:op :group/apply :source source :selector selector :action action}))
        frame #(mapv (fn [i] (bit-and 255 (nth (peek @packets) i))) [18 19])
        live-view #(let [snapshot (show/snapshot rt)]
                     {:revision (:revision snapshot)
                      :instances (mapv (fn [{:keys [id phase system]}] [id phase (:opacity system)])
                                       (:instances snapshot))
                      :preview (get-in snapshot [:output :values])})]
    (try
      (show/attach-observer! rt :grouped-opacity
                             (fn [] {:events! (fn [_ events _ _] (reset! published events))
                                     :tracing? (constantly false) :frame! (constantly nil)
                                     :close! (constantly nil)}))
      (let [held (:instance-id (launch 0 :left))
            free (:instance-id (launch 250 :right))
            held-selector {:instance-ids [held]}
            free-selector {:instance-ids [free]}
            both-selector {:categories [:intensity] :cue-ids [:wash]}
            opacity (fn [value] {:op :instance/opacity-set :value value})]
        (is (and (some? held) (some? free) (not= held free)))
        (is (= :accepted (:status (at! rt 500 {:op :instance/opacity-set :instance-id held
                                              :value 0.4 :source push}))))
        (is (= [102 255] (frame)))
        (let [before (live-view)]
          (doseq [[time selector action] [[600 held-selector (opacity 0.0)]
                                         [700 both-selector (opacity 0.0)]
                                         [800 both-selector {:op :instance/opacity-toggle}]
                                         [900 both-selector {:op :instance/end}]
                                         [950 both-selector {:op :instance/end :force? true}]]]
            (let [receipt (group time agent-a selector action)]
              (is (= [:rejected :human-held] ((juxt :status :code) receipt)))
              (is (= {:target :opacity :instance-id held} (get-in receipt [:details :destination])))
              (is (= push (get-in receipt [:details :held-by])))
              (is (= before (live-view)) "the command publishes neither a partial edit nor a changed preview")
              (is (= [102 255] (frame)))
              (is (some #(and (= :command/rejected (:type %))
                              (= :human-held (get-in % [:data :code]))) @published))
              (is (not-any? #(#{:instance/system-changed :instance/released :instance/removed} (:type %))
                            @published)))))
        (testing "an allowed selection and an unrelated system control still apply"
          (is (= [:rejected :unknown-instance]
                 ((juxt :status :code) (group 975 agent-a {:instance-ids [held "missing"]} (opacity 0.0)))))
          (let [receipt (group 1000 agent-a free-selector (opacity 0.5))]
            (is (= [:accepted [free]] ((juxt :status :instance-ids) receipt)))
            (is (= [102 128] (frame))))
          (is (= :accepted (:status (group 1100 agent-a held-selector {:op :instance/gain-set :value 1.0}))))
          (is (= [102 128] (frame))))
        (testing "a performer can adjust both members, and the agent can after the grace"
          (is (= :accepted (:status (group 1200 repl both-selector (opacity 0.8)))))
          (is (= [204 204] (frame)))
          (is (= #{held free} (set (map (comp :instance-id :destination) (:holds (show/schedule rt))))))
          (is (= :accepted (:status (group 4500 agent-a both-selector (opacity 0.6)))))
          (is (= [153 153] (frame)))
          (is (= :accepted (:status (group 4600 agent-a free-selector {:op :instance/end :force? true}))))
          (is (= [153 0] (frame)))))
      (finally (show/stop! rt)))))

(deftest an-encoder-held-for-eight-bars-keeps-the-hold-and-a-stop-does-not-shorten-it
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            gesture {:instance-id id :param :level :control-id :encoder-1 :gesture-id :g1 :source x-touch}
            begun (at! rt 500 (assoc gesture :op :gesture/begin) operator)
            ;; Touched at beat 3: the earliest end is beat 8, the hold's end is unknown.
            inside (at! rt 1500 (ramp id "inside" {:in {:beats 1}} 1.0 {:beats 1} agent-a))
            later (at! rt 1500 {:op :param/set :event-id "bar-4" :instance-id id :param :level :value 1.0
                                :at {:bar 4} :source agent-a})
            touched (vec (for [k (range 1 9)]
                           (let [t (+ 500 (* 2000 k))
                                 sampled (at! rt t (assoc gesture :op :gesture/sample :sequence k :value (* 0.1 k)) operator)]
                             [(beat rt) (:status sampled) (mapv :touched? (:holds (show/schedule rt))) (dimmer packets)])))
            during (outcome rt "bar-4")
            ended (at! rt 16750 (assoc gesture :op :gesture/end :last-sequence 8) operator)
            released (:holds (show/schedule rt))
            stopped (at! rt 17000 {:op :transport/set :transport {:playing? false} :source repl})
            _ (doseq [t (range 17500 27500 1000)] (show/tick! rt t))
            stopped-beat (beat rt)
            stopped-holds (:holds (show/schedule rt))
            early (at! rt 27250 {:op :param/set :event-id "early" :instance-id id :param :level :value 0.1
                                 :at {:beat 39} :source agent-a})
            back (at! rt 27250 {:op :param/set :event-id "back" :instance-id id :param :level :value 0.1
                                :at {:bar 10} :source agent-a})
            resumed (at! rt 27500 {:op :transport/set :transport {:playing? true} :source repl})
            ;; Beat 34 at 27500 ms; beat 40 at 30500 ms.
            frames (into (sorted-map) (map (fn [t] (show/tick! rt t) [(beat rt) (dimmer packets)]))
                         (range 27750 31000 250))]
        (is (= :accepted (:status begun)))
        (is (= [:rejected :human-held] ((juxt :status :code) inside)))
        (is (= :accepted (:status later)) "due past the earliest end, it is checked again when due")
        (testing "every bar of the eight the encoder is held keeps the hold"
          (is (= (mapv (fn [k] (+ 1.0 (* 4 k))) (range 1 9)) (mapv first touched)))
          (is (every? (fn [[_ status holds]] (and (= :accepted status) (= [true] holds))) touched) (pr-str touched))
          (is (= (mapv #(Math/round (* 25.5 %)) (range 1 9)) (mapv peek touched))
              "the performer's samples reach the wire"))
        (is (= {:event-id "bar-4" :status :cancelled :reason :human-held :held-by x-touch} during)
            "an agent write due while the encoder is held is cancelled")
        (is (= :accepted (:status ended)))
        (testing "release at beat 33.5 starts the grace: it ends on bar line 40"
          (is (= [{:touched? false :released-beat 33.5 :until-beat 40.0}]
                 (mapv #(select-keys % [:touched? :released-beat :until-beat]) released))))
        (testing "a transport stop holds the hold's position"
          (is (= :accepted (:status stopped)))
          (is (= 34.0 stopped-beat))
          (is (= released stopped-holds) "ten stopped seconds do not shorten it"))
        (is (= [:rejected :human-held] ((juxt :status :code) early)))
        (is (= :accepted (:status back)))
        (is (= :accepted (:status resumed)))
        (testing "after release the agent writes again from the bar line that ends the grace"
          (is (every? #(= 204 %) (vals (subseq frames < 40.0))) (pr-str frames))
          (is (every? #(= 26 %) (vals (subseq frames >= 40.0))) (pr-str frames))
          (is (= {:event-id "back" :status :fired} (select-keys (outcome rt "back") [:event-id :status])))
          (is (empty? (:holds (show/schedule rt))))))
      (finally (show/stop! rt)))))

(defn- line-scenario
  "Post param sets due on beat 4 (bar 1) in order, one post each, then play
  past it. posts are [source event-id value]."
  [posts]
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            receipts (vec (map-indexed (fn [i [source event-id value]]
                                         (at! rt (+ 250 (* 50 i))
                                              {:op :param/set :event-id event-id :instance-id id :param :level
                                               :value value :at {:bar 1} :source source}))
                                       posts))]
        (doseq [t (range 1000 2750 250)] (show/tick! rt t))
        {:receipts (mapv :status receipts)
         :level (get-in @(:state rt) [:model :instances id :params :level])
         :outcomes (into {} (map (fn [[_ event-id]] [event-id (outcome rt event-id)])) posts)
         :recent (mapv #(dissoc % :time-ms) (recent rt))
         :packets @packets})
      (finally (show/stop! rt)))))

(deftest two-agent-sessions-on-one-line-resolve-by-admission-order
  (let [a-first (line-scenario [[agent-a "a-set" 0.2] [agent-b "b-set" 0.6]])
        b-first (line-scenario [[agent-b "b-set" 0.6] [agent-a "a-set" 0.2]])]
    (is (= [:accepted :accepted] (:receipts a-first)))
    (testing "the first admitted stands; the later records :superseded with the winner's event ID"
      (is (== 0.2 (:level a-first)))
      (is (= {:event-id "a-set" :status :fired} (get-in a-first [:outcomes "a-set"])))
      (is (= {:event-id "b-set" :status :cancelled :reason :superseded :by "a-set"} (get-in a-first [:outcomes "b-set"])))
      (is (= 51 (bit-and 255 (nth (peek (:packets a-first)) 18)))))
    (testing "reversing the admission order reverses the winner"
      (is (== 0.6 (:level b-first)))
      (is (= {:event-id "a-set" :status :cancelled :reason :superseded :by "b-set"} (get-in b-first [:outcomes "a-set"]))))
    (testing "replaying the same command log gives the same outcomes and output"
      (let [again (line-scenario [[agent-a "a-set" 0.2] [agent-b "b-set" 0.6]])]
        (is (= (:recent a-first) (:recent again)))
        (is (= (:packets a-first) (:packets again)))))
    (testing "one session's own later event on the line still supersedes its earlier one"
      (let [own (line-scenario [[agent-a "a-1" 0.2] [agent-a "a-2" 0.6]])]
        (is (== 0.6 (:level own)))
        (is (= :fired (get-in own [:outcomes "a-1" :status])))
        (is (= :fired (get-in own [:outcomes "a-2" :status])))))
    (testing "the scheduler carries no rank an agent could raise its write with"
      (let [{:keys [rt]} (harness)]
        (try
          (let [id (launch! rt)
                ranked (at! rt 250 {:op :schedule/post :source agent-b
                                    :events [{:id "ranked" :op :param/set :instance-id id :param :level :value 0.6
                                              :at {:bar 1} :rank 99}]})]
            (is (= [:rejected :invalid-schedule] ((juxt :status :code) ranked))))
          (finally (show/stop! rt)))))))

(deftest a-humans-scheduled-event-on-the-line-stands-over-both-agents
  (doseq [order [[[agent-a "a-set" 0.2] [repl "human" 0.9] [agent-b "b-set" 0.6]]
                 [[repl "human" 0.9] [agent-a "a-set" 0.2] [agent-b "b-set" 0.6]]
                 [[agent-a "a-set" 0.2] [agent-b "b-set" 0.6] [repl "human" 0.9]]]]
    (let [{:keys [level outcomes packets]} (line-scenario order)]
      (testing (pr-str (mapv second order))
        (is (== 0.9 level))
        (is (= 230 (bit-and 255 (nth (peek packets) 18))))
        (is (= :fired (get-in outcomes ["human" :status])))
        (doseq [event-id ["a-set" "b-set"]]
          (is (= {:event-id event-id :status :cancelled :reason :human-held :held-by repl} (get outcomes event-id)))))))
  (testing "with no grace the human's event holds nothing past itself; later agent events are superseded by it"
    (let [{:keys [rt]} (harness)]
      (try
        (let [id (launch! rt)
              _ (show/submit! rt :settings {:scope :agent-holds :values {:grace-bars 0} :source repl})
              post! (fn [t source event-id value]
                      (at! rt t {:op :param/set :event-id event-id :instance-id id :param :level :value value
                                 :at {:bar 1} :source source}))]
          (post! 250 repl "human" 0.9)
          (post! 300 agent-a "a-set" 0.2)
          (doseq [t (range 1000 2750 250)] (show/tick! rt t))
          (is (== 0.9 (get-in @(:state rt) [:model :instances id :params :level])))
          (is (= {:event-id "a-set" :status :cancelled :reason :superseded :by "human"} (outcome rt "a-set"))))
        (finally (show/stop! rt))))))

(deftest an-admitted-human-write-wins-before-any-agent-output-across-the-frame-budget
  (doseq [{:keys [label filler-count filler-beat first-dimmer agent-select human-select scheduled-launch?]
           :or {filler-count 127 filler-beat 4 first-dimmer 230}}
          [{:label "exact instance IDs"}
           {:label "earlier due work" :filler-count 128 :filler-beat 3 :first-dimmer 0}
           {:label "agent cue selector" :agent-select {:cue-id :wash}}
           {:label "agent effect selector" :agent-select {:effect-id :wash}}
           {:label "human cue selector" :human-select {:cue-id :wash}}
           {:label "human effect selector" :human-select {:effect-id :wash}}
           {:label "agent wildcard selector" :agent-select {:select {:pick :all}}}
           {:label "human wildcard selector" :human-select {:select {:pick :all}}}
           {:label "instance created by a same-beat launch" :filler-count 126 :scheduled-launch? true
            :agent-select {:cue-id :scheduled-wash} :human-select {:effect-id :wash}}]]
    (testing label
      ;; Allow more time for the real effect workers in this fixture. The
      ;; assertions exercise the scheduler's 128-command limit per owner tick.
      (let [{:keys [rt packets]} (harness {:worker-timeout-ms 10000 :model (dense-agent-model)})]
        (try
          (let [id (when-not scheduled-launch? (launch! rt))
                fillers (mapv (fn [i] {:id (str "filler-" i) :op :variable/set :variable :filler
                                      :value i :at {:beat filler-beat}})
                              (range filler-count))
                change (fn [event-id value selector timing]
                         (merge {:id event-id :op :param/set :param :level :value value}
                                (or selector {:instance-id id}) timing))]
            (when scheduled-launch?
              (is (= :accepted
                     (:status (at! rt 0 {:op :registry/publish :kind :cues :source repl
                                         :definition {:id :scheduled-wash :effect-id :wash :version 1}})))))
            (doseq [batch (partition-all 64 fillers)]
              (is (= :accepted (:status (at! rt 250 {:op :schedule/post :source agent-a :events (vec batch)})))))
            (when scheduled-launch?
              (is (= :accepted
                     (:status (at! rt 251 {:op :schedule/post :source repl
                                           :events [{:id "launch" :op :cue/launch :cue-id :scheduled-wash
                                                     :at {:beat 4}}]})))))
            (doseq [[event-id value session] [["a" 0.2 "a"] ["b" 0.6 "b"]]]
              (is (= :accepted
                     (:status (tool! rt "schedule_events"
                                     {:events [(change event-id value agent-select {:at {:bar 1}})]}
                                     {:conversation-id session :run-id "run" :command-id (str "post-" event-id)})))))
            (is (= :accepted
                   (:status (at! rt 500 {:op :schedule/post :source repl
                                         :events [(change "human" 0.9 human-select {:grid {:beats 4}})]}))))
            (show/tick! rt 2000)
            (is (nil? (get-in @(:state rt) [:status :error])) "The first due frame commits")
            (is (= first-dimmer (dimmer packets)))
            (is (= :fired (:status (outcome rt (str "filler-" (dec filler-count))))))
            (when scheduled-launch?
              (is (= :fired (:status (outcome rt "launch")))))
            (is (= (when (= 230 first-dimmer) :fired) (:status (outcome rt "human"))))
            (doseq [event-id ["a" "b"]]
              (is (empty? (outcome rt event-id))))
            (show/tick! rt 2020)
            (is (nil? (get-in @(:state rt) [:status :error])) "The next due frame commits")
            (is (= 230 (dimmer packets)))
            (is (= :fired (:status (outcome rt "human"))))
            (doseq [event-id ["a" "b"]]
              (is (= {:event-id event-id :status :cancelled :reason :human-held :held-by repl} (outcome rt event-id))))
            (is (empty? (:upcoming (show/schedule rt)))))
          (finally (show/stop! rt)))))))

(deftest a-same-beat-performer-write-protects-the-instance-from-ending
  (doseq [[op control] [[:instance/kill {:op :param/set :param :level}]
                        [:instance/end {:op :instance/opacity}]]
          selection? [false true]
          grace-bars [0 1]]
    (testing (str op " after " (:op control) ", selector " selection? ", grace " grace-bars)
      (let [{:keys [rt packets]} (harness)]
        (try
          (let [id (launch! rt)
                post! (fn [t source event]
                        (at! rt t {:op :schedule/post :source source
                                   :events [(assoc event :at {:beat 4})]}))
                targets (if selection? {:cue-id :wash} {:instance-id id})]
            (let [settings (show/submit! rt :settings {:scope :agent-holds :values {:grace-bars grace-bars} :source repl})]
              (show/tick! rt 200)
              (is (= :accepted (:status (deref settings 1000 nil)))))
            (is (= :accepted (:status (post! 250 agent-a (merge {:id "end" :op op} targets)))))
            (is (= :accepted (:status (post! 500 repl (assoc control :id "performer" :instance-id id :value 0.9)))))
            (show/tick! rt 2000)
            (is (contains? (get-in @(:state rt) [:model :instances]) id))
            (is (= :fired (:status (outcome rt "performer"))))
            (let [end (outcome rt "end")]
              (is (= :cancelled (:status end)))
              (if (zero? grace-bars)
                (is (= [:superseded "performer"] ((juxt :reason :by) end)))
                (is (= [:human-held repl] ((juxt :reason :held-by) end)))))
            (when (= :param/set (:op control))
              (is (= 230 (dimmer packets)))))
          (finally (show/stop! rt)))))))

(deftest same-beat-precedence-preserves-other-destinations-and-agent-selection-order
  (doseq [selection? [false true]]
    (let [{:keys [rt]} (harness)]
      (try
        (let [held-id (launch! rt)
              other-id (launch! rt)
              change (fn [event-id destination value]
                       (merge {:id event-id :op :param/set :param :level :value value :at {:beat 4}} destination))]
          (is (not= held-id other-id))
          (is (= :accepted
                 (:status (at! rt 250 {:op :schedule/post :source agent-a
                                       :events [(change "first" (if selection? {:cue-id :wash} {:instance-id held-id}) 0.2)]}))))
          (is (= :accepted
                 (:status (at! rt 300 {:op :schedule/post :source agent-b
                                       :events [(change "other" {:instance-id other-id} 0.6)]}))))
          (is (= :accepted
                 (:status (at! rt 500 {:op :schedule/post :source repl
                                       :events [(change "human" {:instance-id held-id} 0.9)]}))))
          (show/tick! rt 2000)
          (is (== 0.9 (get-in @(:state rt) [:model :instances held-id :params :level])))
          (if selection?
            (do
              (is (== 0.2 (get-in @(:state rt) [:model :instances other-id :params :level])))
              (is (= [{:reason :human-held :destination {:target :param :param :level :instance-id held-id}
                       :held-by repl}]
                     (:yielded (first (filter #(= "first" (:event-id %)) (recent rt))))))
              (is (= {:event-id "other" :status :cancelled :reason :superseded :by "first"} (outcome rt "other"))))
            (do
              (is (== 0.6 (get-in @(:state rt) [:model :instances other-id :params :level])))
              (is (= ["other" "human" "first"] (mapv :event-id (recent rt)))))))
        (finally (show/stop! rt))))))

(deftest concurrent-human-and-agent-writes-never-let-the-agent-write-inside-the-hold
  (dotimes [_ 12]
    (let [{:keys [rt packets]} (harness)]
      (try
        (let [id (launch! rt)
              start (java.util.concurrent.CountDownLatch. 1)
              send! (fn [payload] (future (.await start) (show/submit! rt :command payload)))
              ;; Beat 3 is inside the hold a push write at beat 0 starts (to bar line 4).
              agents [(send! {:op :param/set :event-id "a-set" :instance-id id :param :level :value 0.2
                              :at {:beat 3} :source agent-a})
                      (send! {:op :param/set :event-id "b-set" :instance-id id :param :level :value 0.6
                              :at {:beat 3} :source agent-b})]
              human (send! {:op :param/set :instance-id id :param :level :value 0.4 :source push})
              _ (.countDown start)
              replies (mapv deref (conj agents human))
              _ (show/tick! rt 250)
              [a b h] (mapv #(deref % 1000 ::missing) replies)]
          (doseq [t (range 500 3000 250)] (show/tick! rt t))
          (is (= :accepted (:status h)))
          (doseq [[event-id receipt] [["a-set" a] ["b-set" b]]]
            (if (< (:revision receipt (Long/MAX_VALUE)) (:revision h))
              (is (= {:event-id event-id :status :cancelled :reason :human-held :held-by push} (outcome rt event-id))
                  "admitted before the push write, it is cancelled when due inside the hold")
              (is (= [:rejected :human-held] ((juxt :status :code) receipt))
                  "admitted after the push write, it is refused when posted")))
          (is (== 0.4 (get-in @(:state rt) [:model :instances id :params :level])))
          (is (= 102 (dimmer packets))))
        (finally (show/stop! rt))))))

(deftest concurrent-agent-sessions-resolve-by-the-order-the-owner-admitted-them
  (dotimes [_ 12]
    (let [{:keys [rt]} (harness)]
      (try
        (let [id (launch! rt)
              start (java.util.concurrent.CountDownLatch. 1)
              send! (fn [payload] (future (.await start) (show/submit! rt :command payload)))
              replies [(send! {:op :param/set :event-id "a-set" :instance-id id :param :level :value 0.2
                               :at {:bar 1} :source agent-a})
                       (send! {:op :param/set :event-id "b-set" :instance-id id :param :level :value 0.6
                               :at {:bar 1} :source agent-b})]
              _ (.countDown start)
              promises (mapv deref replies)
              _ (show/tick! rt 250)
              [a b] (mapv #(deref % 1000 ::missing) promises)
              [winner loser value] (if (< (:revision a) (:revision b)) ["a-set" "b-set" 0.2] ["b-set" "a-set" 0.6])]
          (doseq [t (range 500 2750 250)] (show/tick! rt t))
          (is (= [:accepted :accepted] [(:status a) (:status b)]))
          (is (== value (get-in @(:state rt) [:model :instances id :params :level])))
          (is (= {:event-id loser :status :cancelled :reason :superseded :by winner} (outcome rt loser))))
        (finally (show/stop! rt))))))

(deftest the-grace-is-an-operator-setting
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (launch! rt)
            settings! (fn [values source]
                        (let [reply (show/submit! rt :settings {:scope :agent-holds :values values :source source})]
                          (show/tick! rt (inc (get-in @(:state rt) [:model :time-ms])))
                          (deref reply 1000 ::missing)))
            until (fn [t] (at! rt t {:op :param/set :instance-id id :param :level :value 0.5 :source push})
                    (:until-beat (first (:holds (show/schedule rt)))))]
        (is (= 8.0 (until 1000)) "by default the grace ends on the first bar line at least one bar after beat 2")
        (is (= :accepted (:status (settings! {:grace-bars 2} repl))))
        (is (= 16.0 (until 3000)) "two bars from beat 6 ends on bar line 16")
        (is (= :rejected (:status (settings! {:grace-bars 17} repl))))
        (is (= :rejected (:status (settings! {:grace-bars 0} agent-a))) "an agent cannot shorten its own exclusion")
        (is (= :accepted (:status (settings! {:grace-bars 0} repl))))
        (is (nil? (until 3500)) "with a zero grace an ungestured write holds nothing past itself"))
      (finally (show/stop! rt)))))

(deftest holds-start-only-from-human-writes-and-never-survive-a-restore
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (launch! rt)]
        (at! rt 250 {:op :param/set :instance-id id :param :level :value 0.3 :source agent-a})
        (at! rt 300 {:op :param/set :instance-id id :param :level :value 0.3 :source {:adapter :composition :session-id "m"}})
        (is (empty? (:holds (show/schedule rt))) "an agent or a macro write holds nothing")
        (at! rt 500 {:op :variable/set :variable :section :value 2 :source repl})
        (at! rt 500 {:op :instance/opacity-set :instance-id id :value 0.5 :source x-touch})
        (is (= [{:target :opacity :instance-id id} {:target :variable :variable :section}]
               (mapv :destination (:holds (show/schedule rt))))
            "an opacity write and a REPL variable write hold their destinations")
        (is (= [:rejected :human-held]
               ((juxt :status :code) (at! rt 750 {:op :variable/set :variable :section :value 3 :source agent-a}))))
        (let [model (:model @(:state rt))
              restored (files/thaw (live-model) (files/freeze model))]
          (is (seq (get-in model [:event-subscribers :holds])))
          (is (nil? (get-in restored [:event-subscribers :holds])) "a restored show starts untouched")
          (is (empty? (:holds (subscribers/schedule-view restored))))))
      (finally (show/stop! rt)))))

(deftest staged-gestures-and-launch-leave-the-live-instances-hold-in-place
  (let [{:keys [rt]} (harness)]
    (try
      (let [live-id (launch! rt)
            _ (at! rt 1000 {:op :param/set :instance-id live-id :param :level :value 0.4 :source push})
            holds (:holds (show/schedule rt))
            stage (at! rt 1050 {:op :cue-stage/open :cue-id :wash :stage-id "next-wash" :source repl})
            gesture {:stage-id "next-wash" :param :level :control-id :encoder-1 :gesture-id :stage-turn :source push}]
        (is (= :accepted (:status stage)))
        (is (= :accepted (:status (at! rt 1100 (assoc gesture :op :gesture/begin) operator))))
        (is (= :accepted (:status (at! rt 1150 (assoc gesture :op :gesture/sample :sequence 1 :value 0.75) operator))))
        (is (= :accepted (:status (at! rt 1200 (assoc gesture :op :gesture/end :last-sequence 1) operator))))
        (is (= holds (:holds (show/schedule rt))))
        (let [{:keys [status instance-id]} (at! rt 1250 {:op :cue-stage/launch :stage-id "next-wash"
                                                       :command-id "launch-next-wash" :source repl})]
          (is (= :accepted status))
          (is (and instance-id (not= live-id instance-id)))
          (is (= 0.75 (get-in @(:state rt) [:model :instances instance-id :params :level])))
          (is (empty? (show/staged-cues rt)))
          (is (= holds (:holds (show/schedule rt))))
          (is (= [:rejected :human-held]
                 ((juxt :status :code)
                  (at! rt 1300 {:op :param/set :instance-id live-id :param :level :value 0.2 :source agent-a}))))
          (is (= :accepted
                 (:status (at! rt 1300 {:op :param/set :instance-id instance-id
                                         :param :level :value 0.2 :source agent-a}))))))
      (finally (show/stop! rt)))))

(deftest holds-keep-their-musical-time-across-seeks-with-an-empty-queue
  (doseq [[to expected] [[50.0 [56.0]] [0.0 [4.0]]]]
    (let [{:keys [rt]} (harness)
          manager (connections/sync (:connections rt))
          clock! (fn [position at discontinuity?]
                   (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms at :beat position
                                                      :bpm 120 :playing? true :confidence 1
                                                      :discontinuity? discontinuity?}))]
      (try
        (sync/select-source! manager :midi-clock)
        (clock! 0.0 0 false)
        (let [id (launch! rt)
              _ (clock! 2.0 1000 false)
              _ (at! rt 1000 {:op :param/set :instance-id id :param :level :value 0.4 :source push})
              before (mapv :until-beat (:holds (show/schedule rt)))]
          (is (= [8.0] before))
          (is (empty? (get-in @(:state rt) [:model :event-subscribers :runs])) "nothing is queued")
          (clock! to 1250 true)
          (show/tick! rt 1250)
          (is (= to (get-in @(:state rt) [:model :transport :beat])))
          (is (= expected (mapv :until-beat (:holds (show/schedule rt))))
              (str "a seek from beat 2 to beat " to " keeps the hold's place relative to its release, on the bar grid")))
        (finally (show/stop! rt))))))

(defn- many-scenario
  "Launch 130 washes, hold the instances at held with Push writes and let an
  agent set every wash at once; the selection fires over two owner cycles."
  [held]
  (let [{:keys [rt]} (harness)]
    (try
      (let [ids (vec (for [i (range 130)] (:instance-id (at! rt (inc i) {:op :cue/launch :cue-id :wash :launch {:mode :persistent}
                                                                          :source repl}))))
            _ (doseq [i held] (at! rt 200 {:op :param/set :instance-id (ids i) :param :level :value 0.4 :source push}))
            posted (at! rt 250 {:op :param/set :event-id "all" :cue-id :wash :param :level :value 0.9
                                :in {:beats 1} :source agent-a})]
        (doseq [t (range 500 1500 50)] (show/tick! rt t))
        (let [levels (mapv #(get-in @(:state rt) [:model :instances % :params :level]) ids)
              entry (last (filter #(= "all" (:event-id %)) (recent rt)))]
          {:posted (:status posted) :entry entry :fired (count (filter #(== 0.9 %) levels))
           :held (mapv levels held) :ids ids}))
      (finally (show/stop! rt)))))

(deftest a-selection-over-two-cycles-counts-every-yield
  (doseq [held [[0 1] [128 129]]]
    (testing (str "held instances " held)
      (let [{:keys [posted entry fired ids] held-levels :held} (many-scenario held)]
        (is (= :accepted posted))
        (is (= 128 fired))
        (is (every? #(== 0.4 %) held-levels))
        (is (= :fired (:status entry)) "128 targets fired, so the run is not cancelled")
        (is (= (set (map ids held)) (set (map (comp :instance-id :destination) (:yielded entry))))
            "the yields from either cycle are listed")
        (is (every? #(= :human-held (:reason %)) (:yielded entry))))))
  (testing "a selection whose every target is held over two cycles is cancelled"
    (let [{:keys [entry fired]} (many-scenario (range 130))]
      (is (zero? fired))
      (is (= [:cancelled :human-held] [(:status entry) (:reason entry)])))))

(deftest a-humans-ramp-holds-its-destination-until-it-ends-and-the-grace
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            ;; Beat 0.5 to 16.5; the grace ends on bar line 24.
            human (at! rt 250 {:op :param/ramp :event-id "human-fade" :instance-id id :param :level :to 1.0
                               :over {:bars 4} :source repl})
            _ (doseq [t (range 500 1500 250)] (show/tick! rt t))
            holds (:holds (show/schedule rt))
            agent (at! rt 1500 {:op :param/set :event-id "agent-set" :instance-id id :param :level :value 0.0
                                :in {:beats 1} :source agent-a})
            agent-ramp (at! rt 1500 (ramp id "agent-ramp" {:in {:beats 2}} 0.0 {:beats 1} agent-b))
            later (at! rt 1500 {:op :param/set :event-id "after" :instance-id id :param :level :value 0.2
                                :at {:bar 6} :source agent-a})]
        (is (= :accepted (:status human)))
        (is (= [{:destination {:target :param :instance-id id :param :level} :released-beat 16.5 :until-beat 24.0
                 :source repl}]
               (mapv #(select-keys % [:destination :released-beat :until-beat :source]) holds)))
        (is (= [:rejected :human-held] ((juxt :status :code) agent)))
        (is (= [:rejected :human-held] ((juxt :status :code) agent-ramp)))
        (is (= :accepted (:status later)))
        (doseq [t (range 1750 12750 250)] (show/tick! rt t))
        (is (= {:event-id "human-fade" :status :completed} (select-keys (outcome rt "human-fade") [:event-id :status]))
            "the human's ramp runs to its end")
        (is (= {:event-id "after" :status :fired} (select-keys (outcome rt "after") [:event-id :status])))
        (is (= 51 (dimmer packets))))
      (finally (show/stop! rt)))))

(defn- macro-model []
  (composition/save (live-model) {:id :lift :mode :macro :slots [{:cue-id :wash :params {}}]}))

(deftest an-agent-cannot-stop-a-macro-whose-instance-a-performer-holds
  (let [packets (atom [])
        rt (show/create-runtime {:model (macro-model) :workspace-options nil
                                 :sink {:send! (fn [universes _] (swap! packets conj (vec (artnet/artdmx-packet 1 1 (get universes 1)))))}})]
    (try
      (is (= :accepted (:status (at! rt 0 {:op :macro/run :macro-id :lift :source repl}))))
      (let [id (first (keys (get-in @(:state rt) [:model :instances])))
            phase #(get-in @(:state rt) [:model :instances id :phase])]
        (at! rt 500 {:op :param/set :instance-id id :param :level :value 0.6 :source push})
        (let [direct (at! rt 750 {:op :macro/stop :macro-id :lift :source agent-a})
              scheduled (at! rt 750 {:op :schedule/post :source agent-a
                                     :events [{:id "stop-lift" :op :macro/stop :macro-id :lift :in {:beats 1}}]})]
          (is (= [:rejected :human-held] ((juxt :status :code) direct)))
          (is (= :accepted (:status scheduled)))
          (doseq [t (range 1000 2000 250)] (show/tick! rt t))
          (is (= {:event-id "stop-lift" :status :cancelled :reason :human-held :held-by push} (outcome rt "stop-lift")))
          (is (= :running (phase)) "the held instance keeps running")
          (is (= 153 (dimmer packets))))
        (testing "after the grace the agent's stop releases it"
          (is (= :accepted (:status (at! rt 4500 {:op :macro/stop :macro-id :lift :source agent-a}))))
          (is (not= :running (phase)))))
      (finally (show/stop! rt)))))

(deftest an-agent-scene-change-cannot-replace-a-held-scene-instance
  (let [rt (lighting/local true) t (atom 0)]
    (try
      (is (= :accepted (:status (lighting/issue! rt t :lighting-scene {:op :apply :group-id :wash :target 0.72 :effect-ids []
                                                                         :source repl}))))
      (lighting/ticks! rt t 10)
      (let [id (:instance-id (lighting/group! rt :wash))]
        (is (some? id))
        (is (= :accepted (:status (lighting/issue! rt t :command {:op :instance/opacity-set :instance-id id :value 0.5
                                                                   :source x-touch}))))
        (let [vary (lighting/issue! rt t :lighting-scene {:op :vary :group-id :wash :target 0.4 :effect-ids []
                                                           :source agent-a})]
          (is (= [:rejected :human-held] ((juxt :status :code) vary)))
          (is (= id (:instance-id (lighting/group! rt :wash))) "the held scene instance is not replaced"))
        (testing "an operator may still vary it"
          (is (= :accepted (:status (lighting/issue! rt t :lighting-scene {:op :vary :group-id :wash :target 0.4 :effect-ids []
                                                                             :source repl}))))
          (is (not= id (:instance-id (lighting/group! rt :wash))))))
      (finally (show/stop! rt)))))

(deftest operators-clear-holds-and-a-detached-surface-releases-its-gestures
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (launch! rt)
            gesture {:instance-id id :param :level :control-id :encoder-1 :gesture-id :g1 :source x-touch}]
        (at! rt 500 (assoc gesture :op :gesture/begin) operator)
        (at! rt 500 {:op :variable/set :variable :section :value 1 :source push})
        (is (= [true false] (mapv :touched? (:holds (show/schedule rt)))))
        (testing "a surface session that goes away releases the gestures it left open into the grace"
          (is (= :accepted (:status (at! rt 750 {:op :holds/release-session :session-id "x-touch"
                                                 :source {:adapter :studio :session-id "device-disconnect"}}))))
          (is (= [{:touched? false :released-beat 1.5 :until-beat 8.0}]
                 (mapv #(select-keys % [:touched? :released-beat :until-beat])
                       (filter #(= :param (get-in % [:destination :target])) (:holds (show/schedule rt)))))))
        (testing "an agent cannot clear holds"
          (is (= :rejected (:status (at! rt 800 {:op :holds/clear :source agent-a}))))
          (is (= 2 (count (:holds (show/schedule rt))))))
        (testing "an operator clears one hold, then all"
          (is (= :accepted (:status (at! rt 900 {:op :holds/clear :destination {:target "variable" :variable "section"}
                                                 :source {:adapter :web :session-id "tab"}}))))
          (is (= [:param] (mapv (comp :target :destination) (:holds (show/schedule rt)))))
          (let [reply (show/clear-holds! rt)]
            (show/tick! rt 1000)
            (is (= :accepted (:status (deref reply 1000 ::missing)))))
          (is (empty? (:holds (show/schedule rt))))
          (is (= :accepted (:status (at! rt 1250 {:op :param/set :instance-id id :param :level :value 0.1
                                                  :source agent-a}))))))
      (finally (show/stop! rt)))))

(deftest a-meter-change-moves-a-holds-end-to-the-new-bar-lines
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (launch! rt)]
        (at! rt 1000 {:op :param/set :instance-id id :param :level :value 0.4 :source push})
        (is (= [8.0] (mapv :until-beat (:holds (show/schedule rt)))))
        (is (= :accepted (:status (at! rt 1250 {:op :transport/set :transport {:meter {:beats-per-bar 3 :bars-per-phrase 4}}
                                                :source repl}))))
        (is (= [6.0] (mapv :until-beat (:holds (show/schedule rt))))
            "released at beat 2, one bar of three beats later is beat 5; the next bar line is 6"))
      (finally (show/stop! rt)))))

(deftest an-expired-hold-cannot-return-when-the-grace-changes
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            set-level (fn [time value source]
                        (at! rt time {:op :param/set :instance-id id :param :level :value value :source source}))]
        (is (= :accepted (:status (set-level 1000 0.4 push))))
        (is (= 102 (dimmer packets)))
        (is (= [8.0] (mapv :until-beat (:holds (show/schedule rt)))))
        (show/tick! rt 4000)
        (is (empty? (:holds (show/schedule rt))))
        (let [reply (show/submit! rt :settings {:scope :agent-holds :values {:grace-bars 2} :source repl})]
          (show/tick! rt 4250)
          (is (= :accepted (:status (deref reply 1000 ::missing)))))
        (is (empty? (:holds (show/schedule rt))))
        (is (= :accepted (:status (set-level 4500 0.8 agent-a))))
        (is (= 204 (dimmer packets))))
      (finally (show/stop! rt)))))

(deftest an-overdue-event-still-yields-to-the-hold-on-its-due-beat
  (let [{:keys [rt packets]} (harness {:model (dense-agent-model)})]
    (try
      (let [id (launch! rt)]
        (doseq [offset [0 64]]
          (is (= :accepted
                 (:status (at! rt 500 {:op :schedule/post :source agent-a
                                       :events (mapv (fn [i] {:id (str "filler-" i) :op :variable/set
                                                             :variable :filler :value i :at {:beat 6}})
                                                     (range offset (+ offset 64)))})))))
        (is (= :accepted
               (:status (at! rt 500 {:op :param/set :event-id "overdue" :instance-id id :param :level :value 0.8
                                     :at {:beat 6} :source agent-a}))))
        (is (= :accepted
               (:status (at! rt 1000 {:op :param/set :instance-id id :param :level :value 0.4 :source push}))))
        (show/tick! rt 4250)
        (is (= ["overdue"] (mapv :event-id (:upcoming (show/schedule rt)))))
        (is (empty? (:holds (show/schedule rt))))
        (let [reply (show/submit! rt :settings {:scope :agent-holds :values {:grace-bars 2} :source repl})]
          (show/tick! rt 4500)
          (is (= :accepted (:status (deref reply 1000 ::missing)))))
        (is (empty? (:holds (show/schedule rt))))
        (is (= {:event-id "overdue" :status :cancelled :reason :human-held :held-by push}
               (outcome rt "overdue")))
        (is (= 102 (dimmer packets))))
      (finally (show/stop! rt)))))

(deftest an-agent-cannot-move-a-queued-write-into-a-performer-hold
  (let [{:keys [rt packets]} (harness)]
    (try
      (let [id (launch! rt)
            posted (at! rt 500 {:op :param/set :event-id "move-me" :instance-id id :param :level :value 0.8
                                :at {:beat 8} :source agent-a})]
        (is (= :accepted (:status posted)))
        (is (= :accepted (:status (at! rt 1000 {:op :param/set :instance-id id :param :level :value 0.4 :source push}))))
        (is (= [:rejected :human-held]
               ((juxt :status :code)
                (at! rt 1250 {:op :schedule/move :event-id "move-me" :at {:beat 6} :source agent-a}))))
        (is (= [8.0] (mapv :due-beat (:upcoming (show/schedule rt)))))
        (show/tick! rt 3000)
        (is (= 102 (dimmer packets)))
        (show/tick! rt 4000)
        (is (= :fired (:status (outcome rt "move-me"))))
        (is (= 204 (dimmer packets))))
      (finally (show/stop! rt)))))

(deftest an-instance-end-must-clear-every-hold-at-admission
  (let [model (assoc-in (live-model) [:registry :effects :wash :params :accent]
                        {:type :number :default 0.0 :bounds [0.0 1.0]})
        {:keys [rt packets]} (harness {:model model})]
    (try
      (let [id (launch! rt)
            gesture {:instance-id id :param :accent :control-id :encoder-1 :gesture-id :accent :source push}
            end-event {:op "instance/end" :instance-id id}
            post! (fn [command-id event]
                    (tool! rt "schedule_events" {:events [event]}
                           {:run-id "run-a" :conversation-id (:session-id agent-a) :command-id command-id}))
            level-hold {:reason :human-held :destination {:target :param :instance-id id :param :level}
                        :held-by repl :touched? false :until-beat 28.0}]
        (is (= :accepted (:status (at! rt 500 (assoc gesture :op :gesture/begin) operator))))
        ;; The ramp starts on beat 4, ends on beat 24 and protects the instance until beat 28.
        (is (= :accepted (:status (at! rt 2000 (ramp id "human-fade" {:at {:beat 4}} 1.0 {:bars 5} repl)))))
        (is (= [{:touched? true :until-beat nil} {:touched? false :until-beat 28.0}]
               (mapv #(select-keys % [:touched? :until-beat]) (:holds (show/schedule rt)))))
        (testing "an open gesture that could release sooner does not mask the ramp's hold"
          (let [receipt (post! "try-early-end" (assoc end-event :id "early-end" :at {:beat 12}))]
            (is (= [:rejected :human-held] ((juxt :status :code) receipt)))
            (is (= level-hold (select-keys (:details receipt) (keys level-hold))))
            (is (= 0 (get-in receipt [:details :index])))
            (is (empty? (:upcoming (show/schedule rt))))))
        (testing "a refused move preserves the original slot at the ending bar line"
          (let [posted (post! "post-later-end" (assoc end-event :id "later-end" :at {:beat 28}))
                moved (at! rt 2250 {:op :schedule/move :event-id "later-end" :source agent-a :at {:beat 12}})]
            (is (= [:accepted [28.0]] ((juxt :status :due-beats) posted)))
            (is (= [:rejected :human-held] ((juxt :status :code) moved)))
            (is (= level-hold (select-keys (:details moved) (keys level-hold))))
            (is (= [["later-end" 28.0]] (mapv (juxt :event-id :due-beat) (:upcoming (show/schedule rt)))))))
        (is (= :accepted (:status (at! rt 2500 (assoc gesture :op :gesture/end :last-sequence 0) operator))))
        (show/tick! rt 6000)
        (is (= 102 (dimmer packets)))
        (is (contains? (get-in @(:state rt) [:model :instances]) id))
        (is (empty? (outcome rt "later-end")))
        (show/tick! rt 12000)
        (is (= 255 (dimmer packets)))
        (show/tick! rt 14000)
        (is (= :fired (:status (outcome rt "later-end")))))
      (finally (show/stop! rt)))))

(deftest the-actor-on-a-source-is-bounded-text
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (launch! rt)
            post! (fn [event-id actor]
                    (at! rt 250 {:op :param/set :event-id event-id :instance-id id :param :level :value 0.4 :in {:bars 4}
                                 :source (assoc agent-a :actor actor)}))
            actor-of (fn [event-id] (some #(when (= event-id (:event-id %)) (get-in % [:source :actor]))
                                          (:upcoming (show/schedule rt))))]
        (is (= :accepted (:status (post! "named" "profile/strobe-tamer"))))
        (is (= :accepted (:status (post! "huge" {:big (vec (range 2000))}))))
        (is (= :accepted (:status (post! "long" (apply str (repeat 129 "x"))))))
        (is (= "profile/strobe-tamer" (actor-of "named")))
        (is (nil? (actor-of "huge")))
        (is (nil? (actor-of "long"))))
      (finally (show/stop! rt)))))

(deftest inspect-schedule-lists-yields-and-caps-holds
  (let [{:keys [rt]} (harness)]
    (try
      (let [id (launch! rt)]
        (at! rt 250 {:op :param/set :event-id "agent-set" :instance-id id :param :level :value 0.2 :at {:beat 3}
                     :source agent-a})
        (at! rt 500 {:op :param/set :instance-id id :param :level :value 0.4 :source push})
        (doseq [t (range 750 2000 250)] (show/tick! rt t))
        (is (= ["agent-set" :cancelled :human-held]
               (last (:recent (show/dispatch-tool! rt "inspect_schedule" {} {:run-id "r"}))))))
      (let [model (reduce (fn [m i] (assoc-in m [:event-subscribers :holds {:target :variable :variable (keyword (str "v" i))}]
                                              {:destination {:target :variable :variable (keyword (str "v" i))}
                                               :touched-beat 0.0 :released-beat 100.0}))
                          (update (:model @(:state rt)) :event-subscribers dissoc :holds) (range 70))
            compact (subscribers/compact-view model)]
        (is (= 64 (count (:holds compact))))
        (is (= 70 (:holds-total compact))))
      (finally (show/stop! rt)))))

(ns tolglow.connection-tools-test
  "Agent tools for connection setup (#1488): inspect_connections reads what
  Studio's Connections view reads, and configure_connections runs the same
  sync, audio and output operations. Driven at the tool boundary an agent and
  the REPL share."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [tolglow.demo :as demo]
            [tolglow.integrations.agent :as agent]
            [tolglow.show :as show]))

(defn- tool! [r tool arguments]
  (show/dispatch-tool! r tool arguments {:run-id "run" :conversation-id "agent" :command-id "agent/c"}))

(defn- configure! [r arguments] (tool! r "configure_connections" arguments))

(defn- sync-config [r] (:config (show/sync-action! r :status nil)))

(defn- as-json
  "What an HTTP agent holds after reading a result, and sends back."
  [value]
  (json/read-str (json/write-str value) :key-fn keyword))

(defn- refusal-code [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo error (:code (ex-data error)))))

(defmacro ^:private with-show [[r options] & body]
  `(let [~r (show/start! (merge {:model (demo/model) :recovery false} ~options))]
     (try ~@body (finally (show/stop! ~r)))))

(deftest both-tools-are-declared-for-agents
  (let [declared (into {} (map (juxt :name identity)) agent/default-tools)
        problems #(agent/validate-arguments (:parameters (declared "configure_connections")) %)]
    (is (= {:type "object" :properties {} :additionalProperties false} (:parameters (declared "inspect_connections"))))
    (is (empty? (problems {:target "sync" :op "source" :source-id "manual"})))
    (is (seq (problems {:target "fog" :op "configure"})) "a target outside sync, audio and output does not pass the schema")
    (is (seq (problems {:target "sync" :op "configure" :page-id "main"})) "nor does a field Studio's own save carries")))

(deftest an-agent-reads-connection-state
  (with-show [r {}]
    (let [seen (tool! r "inspect_connections" {})]
      (is (= (as-json (sync-config r)) (as-json (get-in seen [:sync :config]))) "the saved sync configuration")
      (is (= :manual (get-in seen [:sync :clock :selected-source])) "the show clock's source")
      (is (= [:idle false] ((juxt :state :running?) (:audio seen))) "capture is idle")
      (is (every? #(or (vector? %) (string? (:error %))) [(:midi-ports seen) (:audio-inputs seen)])
          "each device list, or why the host could not read it")
      (is (= (get-in @(:state r) [:model :settings :output :presentation]) (get-in seen [:output :presentation])))
      (is (nil? (:preview-only seen))))))

(deftest a-chat-run-can-carry-a-mapped-live-configuration
  ;; Automap keys the Live tables by MIDI note and controller number, and a
  ;; Chat run refuses a tool result whose map keys are not text.
  (with-show [r {}]
    (show/sync-action! r :configure {:config (assoc-in (sync-config r) [:live :enabled?] true)})
    (let [mappings (get-in (sync-config r) [:live :mappings])
          seen (tool! r "inspect_connections" {})]
      (is (seq mappings) "the demo page mapped")
      (is (every? integer? (keys mappings)))
      (is (#'agent/portable? seen))
      (is (= (set (map str (keys mappings))) (set (keys (get-in seen [:sync :config :live :mappings])))))
      (testing "and so can the answer to a save"
        (let [saved (configure! r {:target "sync" :op "configure" :config {:link {:port 17123}}})]
          (is (= :accepted (:status saved)))
          (is (#'agent/portable? saved))))
      (testing "the read-back, as JSON, is a config the agent may send"
        (let [saved (configure! r {:target "sync" :op "configure"
                                   :config (assoc-in (as-json (get-in seen [:sync :config])) [:link :port] 17124)})]
          (is (= :accepted (:status saved)) (pr-str (select-keys saved [:status :message])))
          (is (= 17124 (get-in (sync-config r) [:link :port])))
          (is (= mappings (get-in (sync-config r) [:live :mappings])) "with the operator's mappings as they were"))))))

(deftest an-agent-saves-sync-configuration-and-selects-the-clock
  (with-show [r {}]
    (show/sync-action! r :configure {:config (-> (sync-config r)
                                                 (assoc-in [:midi :expected-input-name] "Operator's port")
                                                 (assoc-in [:live :channel] 5))})
    (let [saved (configure! r {:target "sync" :op "configure" :config {:link {:port 17123}}})]
      (is (= :accepted (:status saved)))
      (is (= "agent/c" (:command-id saved)))
      (is (not (contains? saved :ignored)))
      (is (= 17123 (get-in (tool! r "inspect_connections" {}) [:sync :config :link :port])) "read back as saved")
      (is (= ["Operator's port" 5] [(get-in (sync-config r) [:midi :expected-input-name]) (get-in (sync-config r) [:live :channel])])
          "a section the agent left out keeps what was saved")
      (is (not (get-in (tool! r "inspect_connections" {}) [:sync :active?])) "saving opens nothing"))
    (testing "the clock source"
      (is (= :accepted (:status (configure! r {:target "sync" :op "source" :source-id "manual"}))))
      (is (= :rejected (:status (configure! r {:target "sync" :op "source"}))) "needs a source-id"))
    (testing "what the sync manager refuses is a rejection with its reason, and no save"
      (let [before (sync-config r)]
        (doseq [config [{:link {:port "nope"}} {:link {:port 0}} {:lights {:on? true}} {:live {:endpoint "http://example.com/live"}}]]
          (let [answer (configure! r {:target "sync" :op "configure" :config config})]
            (is (= [:rejected :invalid-connection-request :invalid-config] ((juxt :status :code :reason) answer)) (pr-str config))))
        (is (= before (sync-config r)))))
    (testing "disconnect answers with the session as it is afterwards"
      (let [answer (configure! r {:target "sync" :op "disconnect"})]
        (is (= :accepted (:status answer)))
        (is (not (get-in answer [:result :active?])))))))

(deftest live-mappings-and-control-mode-stay-as-the-operator-saved-them
  ;; A pad or controller mapping writes later as the adapter, outside every
  ;; agent limit, so an agent cannot author one or turn MIDI control on.
  (with-show [r {}]
    (show/sync-action! r :configure {:config (assoc-in (sync-config r) [:live :enabled?] true)})
    (let [before (sync-config r)
          answer (configure! r {:target "sync" :op "configure"
                                :config {:live {:channel 7 :mode "live"
                                                :mappings {"1" {:cue-id "ice" :mode "persistent"}}
                                                :parameters {"2" {:cue-id "ice" :param "level" :bounds [0 100]}}
                                                :pairing {:track-index 0 :clip-slot-index 0}}
                                         :midi {:control? true :expected-input-name "Agent's port"}}})
          after (sync-config r)]
      (is (= :accepted (:status answer)))
      (is (= ["live.mappings" "live.mode" "live.pairing" "live.parameters" "midi.control?"] (:ignored answer)))
      (is (= [7 "Agent's port"] [(get-in after [:live :channel]) (get-in after [:midi :expected-input-name])])
          "the rest of each section is saved")
      (is (= (select-keys (:live before) [:mappings :parameters :observed-parameters :mode :pairing])
             (select-keys (:live after) [:mappings :parameters :observed-parameters :mode :pairing])))
      (is (false? (get-in after [:midi :control?])))
      (testing "and text keys are not a way around that"
        (doseq [config [{"live" {"mappings" {}}} {:live {"mappings" {"1" {:cue-id "ice"}}}} {:midi {"control?" true}}]]
          (is (= [:rejected :invalid-config] ((juxt :status :reason) (configure! r {:target "sync" :op "configure" :config config})))
              (pr-str config)))
        (is (= after (sync-config r)))))))

(deftest an-agent-sets-how-late-frames-are-delivered
  (with-show [r {}]
    (let [presentation #(get-in @(:state r) [:model :settings :output :presentation])
          output! #(configure! r {:target "output" :op "configure" :config {:presentation %}})
          ack (output! {:mode "hold-fade" :fade-ms 150})]
      (is (= [:accepted "agent/c"] [(:status ack) (:command-id ack)]) (pr-str ack))
      (is (= [:hold-fade 150] ((juxt :mode :fade-ms) (presentation))))
      (testing "a field left out keeps what is saved"
        (is (= :accepted (:status (output! {:latency-ms 40}))))
        (is (= [:hold-fade 150 40] ((juxt :mode :fade-ms :latency-ms) (presentation)))))
      (testing "the frame period is not an agent's, and timing stays within Studio's form"
        (let [before (presentation)]
          (doseq [patch [{:mode "hold-fade" :period-ms 1.0e-6} {:fade-ms 1.0e-6} {:fade-ms 0} {:fade-ms 60000}
                         {:latency-ms 500} {:latency-ms -1} {:mode "strobe"} {:fade-ms "100"}]]
            (is (= [:rejected :invalid-connection-request] ((juxt :status :code) (output! patch))) (pr-str patch)))
          (is (= before (presentation))))))))

(deftest an-agent-starts-and-stops-audio-capture
  (let [opened (promise) opens (atom 0) closed (atom 0) released (promise)]
    (with-show [r {:audio-options {:list-inputs! (fn [] [{:mixer-index 0 :name "Desk"}])
                                   :open-source! (fn [config]
                                                   (swap! opens inc)
                                                   (deliver opened config)
                                                   {:read! (fn [& _] @released -1)
                                                    :close! #(do (swap! closed inc) (deliver released true))})}}]
      (is (= [{:mixer-index 0 :name "Desk"}] (:audio-inputs (tool! r "inspect_connections" {}))))
      (let [started (configure! r {:target "audio" :op "start"
                                   :config {:mixer-index 0 :mixer-name "Desk" :sample-rate 44100 :channels 2}})]
        (is (= :accepted (:status started)) (pr-str started))
        (is (= [0 "Desk" 2] ((juxt :mixer-index :mixer-name :channels) (deref opened 5000 nil))) "the worker opened that input")
        (is (#'agent/portable? started)))
      (let [stopped (configure! r {:target "audio" :op "stop"})]
        (is (= :accepted (:status stopped)))
        (is (= 1 @closed))
        (is (= :stopped (get-in stopped [:result :state]))))
      (testing "what the capture validator refuses is a rejection with its reason"
        (is (= [:rejected :invalid-config]
               ((juxt :status :reason) (configure! r {:target "audio" :op "start" :config {:default? true :channels 99}}))))
        (is (= 1 @opens))))))

(deftest what-moves-light-or-hardware-stays-with-the-operator
  (with-show [r {}]
    (let [before (get-in @(:state r) [:model :settings])
          rejected? #(= :rejected (:status (configure! r %)))]
      (testing "output configure reaches the presentation setting only"
        (is (rejected? {:target "output" :op "configure" :config {:pause-look {:mode "ambient" :level 1.0}}}))
        (is (rejected? {:target "output" :op "configure"
                        :config {:presentation {:mode "direct"} :pause-look {:mode "ambient" :level 1.0}}})))
      (testing "no pair outside the declared ones"
        (is (rejected? {:target "audio" :op "connect"}))
        (is (rejected? {:target "output" :op "start"}))
        (is (rejected? {:target "fog-control" :op "configure" :config {:enabled? true}}))
        (is (rejected? {:target "lighting-capacity" :op "configure" :config {:enabled? false}})))
      (testing "a recording replay names a path on this machine"
        (is (rejected? {:target "audio" :op "start" :config {:file "/tmp/x.wav"}}))
        (is (rejected? {:target "audio" :op "start" :config {"file" "/tmp/x.wav"}}))
        (is (rejected? {:target "audio" :op "start" :config {:default? true :file-paced? false}})))
      (is (= before (get-in @(:state r) [:model :settings])) "no setting moved"))))

(deftest a-preview-only-show-refuses-to-open-devices-for-an-agent
  (with-show [r {:model nil :preview-only {:message "Another show owns this machine's devices."}}]
    (is (= "Another show owns this machine's devices." (:preview-only (tool! r "inspect_connections" {}))))
    (is (= :preview-only (refusal-code #(configure! r {:target "sync" :op "connect"}))))
    (is (= :preview-only (refusal-code #(configure! r {:target "audio" :op "start" :config {:default? true}}))))))

(ns tolglow.connection-tools-test
  "Agent tools for connection setup (#1488): inspect_connections reads what
  Studio's Connections view reads, and configure_connections runs the same
  sync, audio and output operations. Driven at the tool boundary an agent and
  the REPL share."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.demo :as demo]
            [tolglow.integrations.agent :as agent]
            [tolglow.show :as show]))

(defn- tool! [r tool arguments]
  (show/dispatch-tool! r tool arguments {:run-id "run" :conversation-id "agent" :command-id "agent/c"}))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo error (select-keys (ex-data error) [:code]))))

(deftest both-tools-are-declared-for-agents
  (let [declared (into {} (map (juxt :name identity)) agent/default-tools)]
    (is (contains? declared "inspect_connections"))
    (is (empty? (agent/validate-arguments (:parameters (declared "configure_connections"))
                                          {:target "sync" :op "source" :source-id "manual"})))
    (is (seq (agent/validate-arguments (:parameters (declared "configure_connections")) {:target "fog" :op "configure"}))
        "a target outside sync, audio and output does not pass the schema")))

(deftest an-agent-reads-connection-state
  (let [r (show/start! {:model (demo/model) :recovery false})]
    (try
      (let [seen (tool! r "inspect_connections" {})]
        (is (= (:config (show/sync-action! r :status nil)) (get-in seen [:sync :config])) "the saved sync configuration")
        (is (contains? (:sync seen) :clock))
        (is (map? (:audio seen)))
        (is (contains? seen :midi-ports))
        (is (contains? seen :audio-inputs))
        (is (contains? (:output seen) :presentation))
        (is (nil? (:preview-only seen))))
      (finally (show/stop! r)))))

(deftest an-agent-saves-sync-configuration-and-selects-the-clock
  (let [r (show/start! {:model (demo/model) :recovery false})]
    (try
      (let [config (get-in (tool! r "inspect_connections" {}) [:sync :config])
            saved (tool! r "configure_connections" {:target "sync" :op "configure" :config (assoc-in config [:link :port] 17123)})]
        (is (= :accepted (:status saved)))
        (is (= "agent/c" (:command-id saved)))
        (is (= 17123 (get-in (tool! r "inspect_connections" {}) [:sync :config :link :port])) "read back as saved")
        (is (false? (boolean (get-in (tool! r "inspect_connections" {}) [:sync :active?]))) "saving opens nothing"))
      (testing "the clock source"
        (is (= :accepted (:status (tool! r "configure_connections" {:target "sync" :op "source" :source-id "manual"}))))
        (is (= :rejected (:status (tool! r "configure_connections" {:target "sync" :op "source"}))) "needs a source-id"))
      (testing "an invalid configuration is the sync manager's refusal, not a save"
        (is (some? (refusal #(tool! r "configure_connections" {:target "sync" :op "configure" :config {:link {:port "nope"}}})))))
      (finally (show/stop! r)))))

(deftest an-agent-sets-how-late-frames-are-delivered
  (let [r (show/start! {:model (demo/model) :recovery false})]
    (try
      (let [ack (tool! r "configure_connections" {:target "output" :op "configure" :config {:presentation {:mode "hold-fade"}}})]
        (is (= :accepted (:status ack)) (pr-str ack))
        (is (= "hold-fade" (name (get-in (tool! r "inspect_connections" {}) [:output :presentation :mode])))))
      (finally (show/stop! r)))))

(deftest what-moves-light-or-hardware-stays-with-the-operator
  (let [r (show/start! {:model (demo/model) :recovery false})
        before (get-in @(:state r) [:model :settings])
        rejected? #(= :rejected (:status (tool! r "configure_connections" %)))]
    (try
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
        (is (rejected? {:target "audio" :op "start" :config {:file "/tmp/x.wav"}})))
      (is (= before (get-in @(:state r) [:model :settings])) "no setting moved")
      (finally (show/stop! r)))))

(deftest a-preview-only-show-refuses-to-open-devices-for-an-agent
  (let [r (show/start! {:recovery false :preview-only {:message "Another show owns this machine's devices."}})]
    (try
      (is (= "Another show owns this machine's devices." (:preview-only (tool! r "inspect_connections" {}))))
      (is (= {:code :preview-only} (refusal #(tool! r "configure_connections" {:target "sync" :op "connect"}))))
      (is (= {:code :preview-only} (refusal #(tool! r "configure_connections" {:target "audio" :op "start" :config {}}))))
      (finally (show/stop! r)))))

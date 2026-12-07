(ns tolglow.agents-test
  (:require [afterglow.control.model :as model]
            [clojure.test :refer :all]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [ring.core.protocols :as protocols]
            [tolglow.agents :as agents]
            [tolglow.agents.credentials :as credentials]
            [tolglow.connections :as connections]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.web :as web])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream Closeable]
           [java.util.concurrent CountDownLatch TimeUnit]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn stream-text [text]
  (str "data: " (json/write-str {:choices [{:index 0 :delta {:content text}}]}) "\n\n"
       "data: [DONE]\n\n"))

(def fixture-snapshot
  {:show-id :main :epoch 4 :revision 12 :time-ms 1000
   :rig {:fixtures [{:id :left :name "Left RGBW" :position [-1 3 0]
                     :channels {:red 1 :green 2 :blue 3 :white 4 :dimmer 5}
                     :capabilities #{:color :dimmer} :api-key "must-not-be-in-context"}]}
   :effects [{:id :ember :version 3 :params {:level {:type :number :default 0.3 :bounds [0 1]}}}]
   :cues [{:id :red-cue :effect-id :ember :version 2}]
   :instances [{:id "4:1" :cue-id :red-cue :phase :running}]
   :status {:output {:type :preview}} :provider {:credential "also-private"}})

(defn callbacks [events completed]
  {:snapshot! (constantly fixture-snapshot)
   :dispatch! (fn [_ _ _] {:ok? true})
   :emit! #(swap! events conj %)
   :done! #(swap! completed conj %)})

(defn configure-local! [manager]
  (agents/configure! manager {:provider :self-hosted :model "local"
                              :endpoint "http://127.0.0.1:1/v1/chat/completions"}))

(defn await-result [handle] (deref (:result handle) 5000 ::timeout))

(deftest configuration-is-network-free-and-credentials-never-enter-public-state
  (let [calls (atom 0) manager (agents/create-manager {:transport (fn [& _] (swap! calls inc))})
        secret "runtime-secret-12345"]
    (try
      (let [config (agents/configure! manager {:provider "openai" :model "chosen-model" :api-key secret})]
        (is (:ready? config))
        (is (:credential-configured? config))
        (is (= 0 @calls))
        (is (not (str/includes? (pr-str config) secret)))
        (is (not (str/includes? (pr-str @(:state manager)) secret))))
      (is (:credential-configured? (agents/configure! manager {:model "new-model"})))
      (let [changed (agents/configure! manager {:provider :anthropic :model "different-model"})]
        (is (:configured? changed))
        (is (false? (:ready? changed)))
        (is (false? (:credential-configured? changed))))
      (is (:ready? (configure-local! manager)))
      (agents/configure! manager {:credential secret})
      (is (false? (:credential-configured? (agents/configure! manager {:clear-credential? true}))))
      (finally (agents/close! manager)))))

(deftest invalid-configuration-is-rejected-without-leaking-payload
  (let [manager (agents/create-manager)]
    (try
      (doseq [payload [{:provider :openai :model "" :credential "private-secret"}
                       {:provider :unknown :model "x" :credential "private-secret"}
                       {:provider :self-hosted :model "x" :endpoint "file:///tmp/private-secret"}
                       {:provider :openai :model "x" :credential "private-secret\nheader"}
                       {:provider :openai :model "x" :credential "private-secret" :max-rounds 33}]]
        (let [error (try (agents/configure! manager payload) nil (catch Exception error error))]
          (is error)
          (is (not (str/includes? (str error (ex-data error)) "private-secret")))))
      (is (false? (:configured? (agents/public-config manager))))
      (finally (agents/close! manager)))))

(deftest chat-captures-current-context-streams-and-calls-completion-once
  (let [requests (atom []) events (atom []) done (atom []) secret "secret-for-this-run"
        manager (agents/create-manager
                 {:transport (fn [request consume! _]
                               (swap! requests conj request)
                               (consume! (stream-text (str "Result " secret)))
                               {:status 200})})]
    (try
      (agents/configure! manager {:provider :openai :model "model" :credential secret})
      (let [handle (agents/start-chat! manager {:message "Make a moody red cue." :run-id "one"} (callbacks events done))
            result (await-result handle)
            sent (json/read-str (:body (first @requests)) :key-fn keyword)
            prompt (get-in sent [:messages 0 :content])]
        (is (= :completed (:status result)))
        (is (= "Result [REDACTED]" (:text result)))
        (is (= 1 (count @done)))
        (is (= 0 (:active-runs (agents/public-config manager))))
        (is (str/includes? prompt "Left RGBW"))
        (is (str/includes? prompt "publish_effect"))
        (is (str/includes? prompt "one-shot"))
        (is (not (str/includes? prompt "must-not-be-in-context")))
        (is (not (str/includes? prompt "also-private")))
        (is (not (str/includes? (pr-str [@events @done sent]) secret)))
        (is (= "Bearer secret-for-this-run" (get-in (first @requests) [:headers "authorization"])))
        (is (thrown? clojure.lang.ExceptionInfo
                     (agents/start-chat! manager {:message "Retry" :run-id "one"} (callbacks events done))))
        ;; Returned history contains a server system prompt; replace it rather
        ;; than rejecting ordinary continued conversation or keeping stale rig.
        (let [next (agents/start-chat! manager {:message "Now purple." :messages (:messages result) :run-id "two"}
                                       (callbacks events done))]
          (is (= :completed (:status (await-result next))))
          (is (= 1 (count (filter #(= "system" (:role %))
                                  (:messages (json/read-str (:body (second @requests)) :key-fn keyword))))))))
      (finally (agents/close! manager)))))

(deftest context-size-is-bounded-for-large-pixel-rigs
  (let [snapshot (assoc fixture-snapshot :rig {:fixtures (mapv (fn [i] {:id (str "pixel-" i) :channels {:red 1 :green 2 :blue 3}})
                                                             (range 10000))})
        summary (agents/summarize-snapshot snapshot)
        prompt (agents/system-prompt snapshot)]
    (is (= 10000 (:fixture-count summary)))
    (is (<= (count (:fixtures summary)) 64))
    (is (< (count prompt) 45000))))

(deftest worker-and-queue-bounds-cancellation-and-close-are-explicit
  (let [gate (CountDownLatch. 1) entered (promise) events (atom []) done (atom [])
        manager (agents/create-manager {:workers 1 :queue-size 1
                                        :transport (fn [_ consume! _]
                                                     (deliver entered true)
                                                     (.await gate 10 TimeUnit/SECONDS)
                                                     (consume! (stream-text "done"))
                                                     {:status 200})})]
    (try
      (configure-local! manager)
      (let [one (agents/start-chat! manager {:message "One" :run-id "one"} (callbacks events done))]
        (is (true? (deref entered 3000 false)))
        (let [two (agents/start-chat! manager {:message "Two" :run-id "two"} (callbacks events done))]
          (is (= 2 (:active-runs (agents/public-config manager))))
          (is (= :busy (try (agents/start-chat! manager {:message "Three"} (callbacks events done)) nil
                            (catch clojure.lang.ExceptionInfo error (:agents/error (ex-data error))))))
          (is (true? ((:cancel! two))))
          (is (false? ((:cancel! two))))
          (is (= :cancelled (:status (await-result two))))
          ((:cancel! one))
          (is (= :cancelled (:status (await-result one))))
          (is (= 2 (count @done)))
          (is (= 0 (:active-runs (agents/public-config manager))))))
      (is (:closed? (agents/close! manager)))
      (is (false? (:ready? (agents/public-config manager))))
      (is (false? (:credential-configured? (agents/public-config manager))))
      (is (= :closed (try (agents/start-chat! manager {:message "After close"} (callbacks events done)) nil
                          (catch clojure.lang.ExceptionInfo error (:agents/error (ex-data error))))))
      (finally (.countDown gate) (agents/close! manager)))))

(deftest queued-runs-retain-their-start-time-provider-configuration
  (let [gate (CountDownLatch. 1) entered (promise) requests (atom [])
        manager (agents/create-manager
                 {:workers 1 :queue-size 1
                  :transport (fn [request consume! _]
                               (swap! requests conj request)
                               (when (= 1 (count @requests)) (deliver entered true) (.await gate 5 TimeUnit/SECONDS))
                               (consume! (stream-text "ok")) {:status 200})})
        hooks (callbacks (atom []) (atom []))]
    (try
      (agents/configure! manager {:provider :openai :model "old-model" :credential "old-key"})
      (let [one (agents/start-chat! manager {:message "One"} hooks)]
        (is (true? (deref entered 3000 false)))
        (let [two (agents/start-chat! manager {:message "Two"} hooks)]
          (agents/configure! manager {:model "new-model" :credential "new-key"})
          (.countDown gate)
          (is (= :completed (:status (await-result one))))
          (is (= :completed (:status (await-result two))))
          (is (= ["old-model" "old-model"] (mapv #(get (json/read-str (:body %)) "model") @requests)))
          (is (= ["Bearer old-key" "Bearer old-key"] (mapv #(get-in % [:headers "authorization"]) @requests)))
          (is (= "new-model" (:model (agents/public-config manager))))))
      (finally (.countDown gate) (agents/close! manager)))))

(deftest callback-failure-does-not-leak-worker-capacity
  (let [manager (agents/create-manager {:transport (fn [_ consume! _] (consume! (stream-text "ok")) {:status 200})})]
    (try
      (configure-local! manager)
      (let [handle (agents/start-chat! manager {:message "Go"}
                                       {:snapshot! (constantly fixture-snapshot)
                                        :dispatch! (fn [& _] {})
                                        :emit! (fn [_] (throw (Exception. "Disconnected")))
                                        :done! (fn [_] (throw (Exception. "Closed sink")))})]
        (is (= :cancelled (:status (await-result handle))))
        (is (= 0 (:active-runs (agents/public-config manager)))))
      (finally (agents/close! manager)))))

(deftest closing-an-active-manager-cancels-runs-and-clears-secret-references
  (let [entered (promise) gate (CountDownLatch. 1) done (atom [])
        manager (agents/create-manager {:transport (fn [_ consume! _]
                                                     (deliver entered true)
                                                     (.await gate 10 TimeUnit/SECONDS)
                                                     (consume! (stream-text "late")) {:status 200})})]
    (try
      (agents/configure! manager {:provider :openai :model "model" :credential "close-secret"})
      (let [handle (agents/start-chat! manager {:message "Go"} (callbacks (atom []) done))]
        (is (true? (deref entered 3000 false)))
        (is (:closed? (agents/close! manager)))
        (is (= :cancelled (:status (await-result handle))))
        (is (= 1 (count @done)))
        (is (false? (:credential-configured? (agents/public-config manager))))
        (is (= 0 (:active-runs (agents/public-config manager)))))
      (finally (.countDown gate) (agents/close! manager)))))

(deftest invalid-input-is-rejected-before-consuming-capacity
  (let [requests (atom 0)
        manager (agents/create-manager {:max-message-chars 8 :max-history-messages 2
                                        :transport (fn [& _] (swap! requests inc))})]
    (try
      (configure-local! manager)
      (doseq [payload [{:message "message-too-long"} {:message ""}
                       {:message "Go" :messages [{:role :invalid :content "bad"}]}]]
        (is (= :invalid-message
               (try (agents/start-chat! manager payload (callbacks (atom []) (atom []))) nil
                    (catch clojure.lang.ExceptionInfo error (:agents/error (ex-data error)))))))
      (is (= 0 @requests))
      (is (= 0 (:active-runs (agents/public-config manager))))
      (finally (agents/close! manager)))))

(defn tool-stream [id name arguments]
  (str "data: " (json/write-str {:choices [{:index 0 :delta {:content "Inspecting."
                                                                         :tool_calls [{:index 0 :id id :function {:name name :arguments (json/write-str arguments)}}]}}]}) "\n\n"
       "data: [DONE]\n\n"))

(def empty-export
  {:version 1 :config {:provider :self-hosted :model "local" :endpoint "http://127.0.0.1:1/v1/chat/completions"}
   :credential-ref nil :selected-conversation-id nil :conversations []})

(deftest persisted-credentials-and-conversations-restore-without-network-or-tools
  (let [directory (Files/createTempDirectory "tolglow-agent-keys-" (make-array FileAttribute 0))
        path (.resolve directory "credentials.edn") store (credentials/file-store path)
        requests (atom []) transport (fn [request consume! _] (swap! requests conj request)
                                      (consume! (stream-text "Saved reply")) {:status 200})
        one (agents/create-manager {:credential-store store :transport transport})
        two (agents/create-manager {:credential-store (credentials/file-store path) :transport transport})
        hooks (callbacks (atom []) (atom []))]
    (try
      (agents/configure! one {:provider :openai :model "remembered-model" :credential "fake-persistent-key"})
      (is (= :completed (:status (await-result (agents/start-chat! one {:message "First question" :conversation-id "chat-one"} hooks)))))
      (let [saved (agents/export-state one) reference (:credential-ref saved)]
        (is (credentials/valid-reference? reference))
        (is (not (str/includes? (pr-str saved) "fake-persistent-key")))
        (is (not (str/includes? (pr-str @(:state one)) "fake-persistent-key")))
        (agents/close! one)
        (let [different (assoc-in saved [:config :endpoint] "https://second-provider.test/v1/chat/completions")
              result (agents/restore! two different)]
          (is (false? (:ready? result)))
          (is (= :missing-reference (:credential-error result))))
        (is (:ready? (agents/restore! two saved)))
        (is (= 1 (count @requests)))
        (is (= "chat-one" (:selected-conversation-id (agents/history two))))
        (is (= [:user :assistant] (mapv :role (get-in (agents/history two) [:conversations 0 :messages]))))
        (is (= :completed (:status (await-result (agents/start-chat! two {:message "Continue" :conversation-id "chat-one"} hooks)))))
        (let [request (last @requests) sent (json/read-str (:body request) :key-fn keyword)]
          (is (= "Bearer fake-persistent-key" (get-in request [:headers "authorization"])))
          (is (= ["system" "user" "assistant" "user"] (mapv :role (:messages sent)))))
        (is (= 4 (count (get-in (agents/history two) [:conversations 0 :messages]))))
        (agents/configure! two {:clear-credential? true})
        (is (nil? ((:get! store) reference)))
        (is (nil? (:credential-ref (agents/export-state two)))))
      (finally (agents/close! one) (agents/close! two)
               (doseq [file (reverse (file-seq (.toFile directory)))] (.delete file))))))

(deftest missing-local-key-keeps-settings-but-does-not-claim-readiness
  (let [manager (agents/create-manager) reference "credential-12345678-1234-1234-1234-123456789abc"
        saved (assoc empty-export :config {:provider :openai :model "remembered"} :credential-ref reference)]
    (try
      (let [result (agents/restore! manager saved)]
        (is (:configured? result))
        (is (false? (:ready? result)))
        (is (= :store-unavailable (:credential-error result)))
        (is (= reference (:credential-ref (agents/export-state manager)))))
      (is (= :not-configured
             (try (agents/start-chat! manager {:message "Go"} (callbacks (atom []) (atom []))) nil
                  (catch clojure.lang.ExceptionInfo error (:agents/error (ex-data error))))))
      (finally (agents/close! manager)))))

(deftest portable-agent-state-validates-matched-tool-history-and-secret-references
  (let [entry {:id "chat" :title "Tools" :updated-at-ms 0 :status :completed
               :messages [{:role :user :content "Inspect"}
                          {:role :assistant :content "" :tool-calls [{:id "tool-one" :name "inspect_show" :arguments {}}]}
                          {:role :tool :tool-call-id "tool-one" :content {:ok? true}}]}
        saved (assoc empty-export :conversations [entry] :selected-conversation-id "chat")]
    (is (= (dissoc saved :config) (dissoc (agents/validate-state saved) :config)))
    (is (= 8 (get-in (agents/validate-state saved) [:config :max-rounds])))
    (doseq [bad [(assoc saved :api-key "forbidden") (assoc-in saved [:config :credential] "forbidden")
                 (assoc saved :credential-ref "plaintext-key")
                 (assoc-in saved [:conversations 0 :messages] [{:role :tool :tool-call-id "orphan" :content {}}])
                 (update-in saved [:conversations 0 :messages] pop)
                 (assoc-in saved [:conversations 0 :updated-at-ms] Double/NaN)
                 (assoc saved :selected-conversation-id "missing")]]
      (is (thrown? clojure.lang.ExceptionInfo (agents/validate-state bad))))))

(deftest tool-calls-and-results-survive-bounded-history-round-trips
  (let [calls (atom 0) manager (agents/create-manager
                               {:max-history-messages 3
                                :transport (fn [_ consume! _]
                                             (consume! (if (= 1 (swap! calls inc)) (tool-stream "inspect" "inspect_show" {})
                                                           (stream-text "Ready"))) {:status 200})})
        hooks (callbacks (atom []) (atom []))]
    (try
      (configure-local! manager)
      (is (= :completed (:status (await-result (agents/start-chat! manager {:message "Inspect" :conversation-id "bounded"} hooks)))))
      (let [saved (agents/export-state manager) messages (get-in saved [:conversations 0 :messages])]
        (is (= [:assistant :tool :assistant] (mapv :role messages)))
        (is (= "inspect" (get-in messages [0 :tool-calls 0 :id]) (:tool-call-id (second messages))))
        (is (= {:ok? true} (:content (second messages))))
        (is (get-in saved [:conversations 0 :truncated?]))
        (is (= saved (agents/validate-state saved))))
      (is (= :completed (:status (await-result (agents/start-chat! manager {:message "Continue" :conversation-id "bounded"} hooks)))))
      (is (<= (count (get-in (agents/history manager) [:conversations 0 :messages])) 3))
      (finally (agents/close! manager)))))

(deftest in-flight-tool-snapshot-retains-unknown-outcomes-without-replaying
  (let [entered (CountDownLatch. 1) gate (CountDownLatch. 1) dispatches (atom 0) calls (atom 0)
        manager (agents/create-manager {:transport (fn [_ consume! _]
                                                     (consume! (if (= 1 (swap! calls inc)) (tool-stream "action" "inspect_show" {})
                                                                   (stream-text "Continued"))) {:status 200})})
        restored-calls (atom 0) restored (agents/create-manager {:transport (fn [& _] (swap! restored-calls inc))})
        hooks (assoc (callbacks (atom []) (atom []))
                     :dispatch! (fn [& _] (swap! dispatches inc) (.countDown entered) (.await gate) {:ok? true}))]
    (try
      (configure-local! manager)
      (let [handle (agents/start-chat! manager {:message "Inspect" :conversation-id "interrupted"} hooks)]
        (is (.await entered 2 TimeUnit/SECONDS))
        (is (= :conversation-busy
               (try (agents/start-chat! manager {:message "Again" :conversation-id "interrupted"} hooks) nil
                    (catch clojure.lang.ExceptionInfo error (:agents/error (ex-data error))))))
        (let [saved (agents/export-state manager) messages (get-in saved [:conversations 0 :messages])]
          (is (= :interrupted (get-in saved [:conversations 0 :status])))
          (is (= [:user :assistant :tool] (mapv :role messages)))
          (is (= :outcome-unknown-after-interruption (get-in messages [2 :content :error])))
          (agents/restore! restored saved)
          (is (zero? @restored-calls))
          (is (= 1 @dispatches)))
        (is (:completed? (agents/cancel-all! manager)))
        (is (= :cancelled (:status (await-result handle))))
        (is (:ready? (agents/public-config manager)))
        (is (= :completed (:status (await-result (agents/start-chat! manager {:message "Continue" :conversation-id "interrupted"} hooks)))))
        (is (= 1 @dispatches)))
      (finally (.countDown gate) (agents/close! manager) (agents/close! restored)))))

(deftest partial-stream-text-and-failure-status-are-portable
  (let [entered (CountDownLatch. 1) gate (CountDownLatch. 1)
        manager (agents/create-manager {:transport (fn [_ consume! _]
                                                     (consume! (str "data: " (json/write-str {:choices [{:delta {:content "Partial response"}}]}) "\n\n"))
                                                     (.countDown entered) (.await gate) {:status 200})})]
    (try
      (configure-local! manager)
      (let [handle (agents/start-chat! manager {:message "Begin" :conversation-id "partial"} (callbacks (atom []) (atom [])))]
        (is (.await entered 2 TimeUnit/SECONDS))
        (is (= "Partial response" (get-in (agents/export-state manager) [:conversations 0 :messages 1 :content])))
        (agents/cancel-all! manager)
        (is (= :cancelled (:status (await-result handle))))
        (let [saved (agents/export-state manager)]
          (is (= :cancelled (get-in saved [:conversations 0 :status])))
          (is (= "Partial response" (get-in saved [:conversations 0 :messages 1 :content])))))
      (finally (.countDown gate) (agents/close! manager)))))

(deftest conversation-count-is-bounded-and-selection-persists
  (let [manager (agents/create-manager {:conversation-limit 2
                                        :transport (fn [_ consume! _] (consume! (stream-text "Reply")) {:status 200})})]
    (try
      (configure-local! manager)
      (doseq [id ["one" "two" "three"]]
        (is (= :completed (:status (await-result (agents/start-chat! manager {:message id :conversation-id id} (callbacks (atom []) (atom []))))))))
      (is (= ["two" "three"] (mapv :id (:conversations (agents/history manager)))))
      (agents/select-conversation! manager "two")
      (is (= "two" (:selected-conversation-id (agents/export-state manager))))
      (is (thrown? clojure.lang.ExceptionInfo (agents/select-conversation! manager "one")))
      (finally (agents/close! manager)))))

(deftest agent-steers-a-group-on-the-musical-clock-and-reads-back-both-axes
  (let [fixtures [{:id :front :groups ["stage/front" "shared"] :channels {:dimmer 1} :universe 1 :address 1}
                  {:id :back :groups [:stage/back :shared] :channels {:dimmer 1} :universe 1 :address 2}]
        model (-> (model/new-show {})
                  (assoc :rig {:fixtures fixtures} :pages {"music/front" {:id "music/front" :cells {}}})
                  (assoc-in [:variables :audio/energy] 0.61))
        rounds [["configure_energy_autopilot"
                 {:group-id "stage/front" :enabled? true :targets {:brightness 0.3}
                  :audio-targets ["activity"] :interval {:beats 0.5} :window {:bars 2}
                  :duration {:phrases 1} :preference "parameters" :strategy "gradual"}]
                ["inspect_lighting" {}]
                ["configure_energy_autopilot" {:targets {:brightness 0.25}}]
                ["configure_energy_autopilot" {:scope "global" :enabled? false}]]
        requests (atom [])
        transport (fn [request consume! _]
                    (let [n (dec (count (swap! requests conj (json/read-str (:body request) :key-fn keyword))))]
                      (consume! (if-let [[tool args] (get rounds n)]
                                  (tool-stream (str n) tool args)
                                  (stream-text "Done"))))
                    {:status 200})
        rt (show/start! {:model model :workspace-options nil :agent-options {:transport transport}})
        manager (show/agent-manager rt)
        settings #(get-in @(:state rt) [:model :settings :autopilot])
        events (atom [])]
    (try
      (configure-local! manager)
      (let [handle (show/start-chat! rt {:message "Conduct the front with the music."}
                                     {:emit! #(swap! events conj %) :done! (fn [_])})
            result (await-result handle)
            replies (->> @events (filter #(= :tool/result (:type %))) (mapv :result))
            view (:autopilot (second replies))]
        (is (= :completed (:status result)) (str result))
        (is (some #(= "configure_energy_autopilot" (get-in % [:function :name])) (:tools (first @requests))))
        (is (= [:accepted :accepted :accepted] (mapv :status [(get replies 0) (get replies 2) (get replies 3)])))
        (is (= true (:enabled? view)))
        (is (= {:group-id "stage/front"} (:scope view)))
        (is (= {:brightness 0.3 :activity 0.61} (:targets view)))
        (is (every? number? (map #(get-in view [:statistics % :mean]) [:brightness :activity])))
        (is (= {:interval {:beats 0.5} :window {:bars 2} :duration {:phrases 1} :preference :parameters
                :strategy :gradual :scope :global :enabled? false
                :targets {:brightness 0.25 :activity {:variable [:audio/energy] :default 0}}}
               (settings))))
      (let [before (settings)
            call #(show/dispatch-tool! rt "configure_energy_autopilot" % {})]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"existing group" (call {:group-id "missing"})))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"one autopilot scope" (call {:scope "global" :group-id "stage/back"})))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fixed target" (call {:audio-targets ["activity"] :targets {:activity 0.5}})))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"previous show session"
                              (show/dispatch-tool! rt "configure_energy_autopilot" {:enabled? true} {:expected-epoch -1})))
        (is (= :rejected (:status (call {:window {:beats 0 :bars 1}}))))
        ;; The agent boundary refuses a name two groups share (#923).
        (is (= [:rejected :unresolved-id [:ambiguous-id]]
               ((juxt :status :code #(map :reason (:errors %))) (call {:group-id "shared"}))))
        (is (= before (settings)))
        (is (= :accepted (:status (call {:page-id "music/front"}))))
        (is (= {:page-id "music/front"} (:scope (settings)))))
      (finally (show/stop! rt)))))

(deftest show-chat-and-studio-share-tool-admission-through-restore
  (let [waiting (CountDownLatch. 2)
        allow-tool (promise)
        transport (fn [request consume! _]
                    (let [messages (:messages (json/read-str (:body request) :key-fn keyword))]
                      (case (count (filter #(= "tool" (:role %)) messages))
                        0 (consume! (tool-stream "current" "inspect_lighting" {}))
                        1 (do (.countDown waiting)
                              (when (deref allow-tool 10000 false)
                                (consume! (tool-stream "stale" "launch_cue" {:cue-id "ember"}))))
                        2 (consume! (stream-text "Done"))))
                    {:status 200})
        runtime (show/create-runtime {:workspace-options nil :agent-options {:transport transport}})
        headless-events (atom [])]
    (try
      (configure-local! (show/agent-manager runtime))
      (let [source (show/export-show-source runtime)
            initial-epoch (:epoch (show/snapshot runtime))
            headless (show/start-chat! runtime {:message "Inspect lighting" :run-id "repl"}
                                       {:emit! #(swap! headless-events conj %) :done! identity})
            app (studio/handler runtime)
            response (app {:request-method :post :uri "/api/chat" :headers {"host" "localhost"}
                           :body (ByteArrayInputStream.
                                  (.getBytes "{\"message\":\"Inspect lighting\",\"run-id\":\"studio\"}" "UTF-8"))})]
        (is (= 200 (:status response)))
        (is (= "text/event-stream; charset=utf-8" (get-in response [:headers "Content-Type"])))
        (with-open [body ^Closeable (:body response)]
          (let [ring-events (future
                              (let [output (ByteArrayOutputStream.)]
                                (protocols/write-body-to-stream body response output)
                                (into [] (comp (filter #(str/starts-with? % "data: "))
                                               (map #(json/read-str (subs % 6))))
                                      (str/split-lines (.toString output "UTF-8")))))
                retire! connections/retire!]
            (is (.await waiting 5000 TimeUnit/MILLISECONDS))
            (let [receipt (show/submit! runtime :import {:source source})]
              ;; Let the provider answer after publication, before retirement
              ;; cancels the old manager and prevents it from calling any tool.
              (with-redefs [connections/retire! (fn [retired]
                                                 (try
                                                   (deliver allow-tool true)
                                                   (await-result headless)
                                                   (deref ring-events 5000 ::timeout)
                                                   (finally (retire! retired))))]
                (show/tick! runtime 1))
              (is (= :accepted (:status (deref receipt 5000 ::timeout)))))
            (let [events (deref ring-events 5000 ::timeout)
                  results (mapv :result (filter #(= :tool/result (:type %)) @headless-events))
                  ring-results (mapv #(get % "result") (filter #(= "tool/result" (get % "type")) events))]
              (is (= :completed (:status (await-result headless))))
              (is (= "completed" (get-in (last events) ["result" "status"])))
              (is (= (mapv web/json-data results) ring-results))
              (is (= initial-epoch (:epoch (first results))))
              (is (= {:ok? false :error :tool-failed :message "Agent run belongs to a previous show session"}
                     (second results))))
            (show/tick! runtime 2)
            (is (= (inc initial-epoch) (:epoch (show/snapshot runtime))))
            (is (empty? (:instances (show/snapshot runtime)))))))
      (finally
        (deliver allow-tool true)
        (show/stop! runtime)))))

(deftest queued-chat-does-not-send-a-restored-show-to-its-provider
  (let [provider-entered (promise)
        release-provider (promise)
        requests (atom [])
        transport (fn [request consume! _]
                    (swap! requests conj (json/read-str (:body request) :key-fn keyword))
                    (deliver provider-entered true)
                    (when (deref release-provider 10000 false)
                      (consume! (stream-text "Done")))
                    {:status 200})
        runtime (show/create-runtime {:workspace-options nil
                                      :agent-options {:workers 1 :transport transport}})
        callbacks {:emit! identity :done! identity}]
    (try
      (configure-local! (show/agent-manager runtime))
      (let [source (show/export-show-source runtime)
            initial-epoch (:epoch (show/snapshot runtime))
            active (show/start-chat! runtime {:message "Hold worker"} callbacks)]
        (is (true? (deref provider-entered 5000 false)))
        (let [queued (show/start-chat! runtime {:message "Inspect after waiting"} callbacks)
              receipt (show/submit! runtime :import {:source source})
              retire! connections/retire!]
          (is (not (realized? (:result queued))))
          ;; Keep the old manager alive just past publication so the queued job
          ;; reaches its first snapshot before cancellation can hide the race.
          (with-redefs [connections/retire! (fn [retired]
                                             (try
                                               (deliver release-provider true)
                                               (await-result queued)
                                               (finally (retire! retired))))]
            (show/tick! runtime 1))
          (is (= :accepted (:status (deref receipt 5000 ::timeout))))
          (is (= (inc initial-epoch) (:epoch (show/snapshot runtime))))
          (is (= :completed (:status (await-result active))))
          (is (= {:status :error :error :chat-failed}
                 (select-keys (await-result queued) [:status :error])))
          (is (= 1 (count @requests)))))
      (finally
        (deliver release-provider true)
        (show/stop! runtime)))))

(deftest in-flight-show-inspection-discards-a-projection-after-restore
  (let [runtime (show/create-runtime {:workspace-options nil})
        entered (promise)
        continue (promise)
        project show/project-snapshot]
    (try
      (let [source (show/export-show-source runtime)
            epoch (:epoch (show/snapshot runtime))]
        (with-redefs [show/project-snapshot
                      (fn [owner state]
                        (deliver entered true)
                        (when-not (deref continue 5000 false)
                          (throw (ex-info "Timed out waiting for restore" {})))
                        (project owner state))]
          (let [lookup (future
                         (try
                           (show/dispatch-tool! runtime "inspect_show" {} {:expected-epoch epoch})
                           (catch clojure.lang.ExceptionInfo error (ex-message error))))]
            (is (true? (deref entered 5000 false)))
            (let [receipt (show/submit! runtime :import {:source source})]
              (show/tick! runtime 1)
              (is (= :accepted (:status (deref receipt 5000 ::timeout)))))
            (deliver continue true)
            (is (= "Agent run belongs to a previous show session"
                   (deref lookup 5000 ::timeout)))))
        (is (= (inc epoch)
               (:epoch (show/dispatch-tool! runtime "inspect_show" {} {:expected-epoch (inc epoch)})))))
      (finally
        (deliver continue true)
        (show/stop! runtime)))))

(deftest macro-titles-come-from-one-bounded-provider-request
  (let [requests (atom [])
        manager (agents/create-manager {:transport (fn [req] (swap! requests conj req)
                                                     {:status 200 :body (json/write-str {:choices [{:message {:content "\"Kill the lights.\"\nextra"}}]})})})]
    (try
      (testing "without a provider nothing is sent"
        (is (= :unavailable (:status (agents/macro-title! manager ["Toggle blackout"]))))
        (is (empty? @requests)))
      (agents/configure! manager {:provider :self-hosted :model "local" :endpoint "http://127.0.0.1:9/v1/chat/completions"})
      (testing "a configured provider gets one non-streamed request without tools; the reply is cleaned"
        (is (= {:status :accepted :title "Kill the lights"} (agents/macro-title! manager ["Toggle blackout" "Go to Rig & space"])))
        (let [body (json/read-str (:body (first @requests)) :key-fn keyword)]
          (is (= 1 (count @requests)))
          (is (false? (:stream body)))
          (is (nil? (:tools body)))
          (is (re-find #"1\. Toggle blackout\n2\. Go to Rig & space" (:content (last (:messages body)))))))
      (testing "invalid steps are refused before any request"
        (is (= :rejected (:status (agents/macro-title! manager []))))
        (is (= :rejected (:status (agents/macro-title! manager [(apply str (repeat 201 "x"))]))))
        (is (= 1 (count @requests))))
      (testing "a finished request leaves no tracked job"
        (is (zero? (:active-runs (agents/public-config manager)))))
      (finally (agents/close! manager)))))

(deftest macro-title-requests-are-cancelled-and-tracked
  (let [entered (promise)
        manager (agents/create-manager {:transport (fn [_] (deliver entered true) (Thread/sleep 60000)
                                                     {:status 200 :body "{}"})})]
    (try
      (agents/configure! manager {:provider :self-hosted :model "local" :endpoint "http://127.0.0.1:9/v1/chat/completions"})
      (testing "cancel-all! stops an in-flight title request and frees the worker"
        (let [answer (future (agents/macro-title! manager ["Toggle blackout"]))]
          (is (deref entered 2000 false))
          (is (= 1 (:active-runs (agents/public-config manager))))
          (agents/cancel-all! manager)
          (is (= :unavailable (:status (deref answer 2000 nil))))
          (is (zero? (:active-runs (agents/public-config manager))))))
      (testing "a timed-out request is cancelled rather than left holding a worker"
        (with-redefs [agents/macro-title-timeout-ms 100]
          (is (= "The AI provider did not answer in time" (:message (agents/macro-title! manager ["Toggle blackout"])))))
        (is (zero? (:active-runs (agents/public-config manager)))))
      (finally (agents/close! manager)))))

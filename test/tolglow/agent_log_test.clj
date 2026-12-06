(ns tolglow.agent-log-test
  "The per-decision agent record and decision replay (#856). Decisions come
  from the real tolglow.integrations.agent/run! with a recorded provider
  transport; the show cases dispatch through show/dispatch-tool! on a
  headless runtime with captured output. No provider, device or output is
  opened."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.agent-log :as log]
            [tolglow.agent-log.writer :as writer]
            [tolglow.integrations.agent :as agent]
            [tolglow.rehearsal :as rehearsal]
            [tolglow.rehearsal.agent-script :as script]
            [tolglow.rehearsal.passage :as passage]
            [tolglow.show :as show])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-log []
  (str (.toFile (Files/createTempDirectory "agent-log" (make-array FileAttribute 0))) "/session.jsonl"))

(defn- sse-event [data] (str "data: " (json/write-str data) "\n\n"))

(defn- sse-round [text calls]
  (str (sse-event {:choices [{:index 0 :delta {:content text}}]})
       (apply str (map-indexed (fn [i {:keys [id name arguments]}]
                                 (sse-event {:choices [{:index 0 :delta {:tool_calls [{:index i :id id :function {:name name :arguments (json/write-str arguments)}}]}}]}))
                               calls))
       "data: [DONE]\n\n"))

(def ^:private config {:provider :self-hosted :endpoint "http://recorded.invalid/v1/chat/completions" :model "recorded"})

(def ^:private calls
  [{:id "c1" :name "set_parameter" :arguments {:instance-id "i-7" :param "level" :value 0.5}}
   {:id "c2" :name "launch_cue" :arguments {:cue-id "wash" :launch {:mode "one-shot"}}}
   {:id "c3" :name "launch_cue" :arguments {:cue-id 4}}])

(defn- capture-dispatch [sent]
  (fn [tool arguments metadata]
    (swap! sent conj [tool arguments (:command-id metadata)])
    (if (= "set_parameter" tool)
      {:status :accepted :revision 12}
      {:status :rejected :code :unknown-cue :message "No such cue"})))

(def ^:private context
  {:session {:show "main" :epoch 2 :runtime "studio-1"}
   :actor {:role "scripted" :profile "rehearsal"}
   :clock {:observed_beat 132.0 :frame 51290 :rev 1844}})

(defn- run-recorded!
  "Run recorded rounds through agent/run!; return the decisions handed to
  :on-decision and the commands dispatched. Each round's basis is taken
  before its request from a revision counter that the dispatched commands
  advance, as an owner's would."
  [& [{:keys [credential messages rounds on-decision max-tool-calls dispatch basis? provider] :or {basis? true}}]]
  (let [decisions (atom []) sent (atom []) revision (atom 1844)
        dispatch (or dispatch (capture-dispatch sent))
        outcome (agent/run! (if provider (assoc config :provider provider) config) credential (or messages [{:role :user :content "Lift the wash."}]) agent/default-tools
                            (fn [tool arguments metadata] (swap! revision inc) (dispatch tool arguments metadata)) (fn [_])
                            (cond-> {:transport (rehearsal/recorded-transport (or rounds [(sse-round "Lifting." calls) (sse-round "Done." [])]))
                                     :run-id "night-1:r1" :conversation-id "night-1" :max-tool-calls (or max-tool-calls 32)
                                     :on-decision (fn [d] (swap! decisions conj d) (when on-decision (on-decision d)))}
                              basis? (assoc :decision-basis (fn [] {:clock {:observed_beat 132.0 :frame 51290 :rev @revision}}))))]
    {:outcome outcome :decisions @decisions :sent @sent}))

(def ^:private basis {:epoch 2 :rev 1844})

(defn- write-log [decisions]
  (let [path (temp-log) w (writer/open! path)
        built (mapv #(log/decision-record context %) decisions)]
    (doseq [entry built] (is (writer/log! w entry)))
    (is (:drained? (writer/close! w)))
    {:path path :built built}))

(defn- logged-record
  "Write the first decision of a recorded run and read it back."
  [& [options]]
  (let [{:keys [decisions] :as run} (run-recorded! options)
        {:keys [path]} (write-log decisions)]
    (assoc run :path path :record (first (writer/read-records path)) :blob (writer/blob-loader path))))

(deftest a-round-trip-writes-and-reads-back-each-decision
  (let [{:keys [outcome decisions sent]} (run-recorded!)
        {:keys [path built]} (write-log decisions)
        records (writer/read-records path)
        blob (writer/blob-loader path)]
    (is (= :completed (:status outcome)))
    (is (= 2 (count decisions)) "one decision per provider round")
    (is (= (mapv :record built) records) "a record reads back equal to what was built")
    (is (= [] (:torn (meta records))))
    (is (every? empty? (map log/validate-record records)))
    (let [[first-round final] records]
      (is (= "tolglow-agent-log/1" (:schema first-round)))
      (is (= {:id "night-1" :show "main" :epoch 2 :runtime "studio-1" :run "night-1:r1" :conversation "night-1"}
             (:session first-round)))
      (is (= ["night-1:r1/0" "night-1:r1/1"] (mapv :decision records)))
      (is (= {:role "scripted" :profile "rehearsal" :backend "self-hosted" :model "recorded"} (:actor first-round)))
      (testing "each round records the basis it was requested on, not the run's"
        (is (= [1844 1846] (mapv #(get-in % [:clock :rev]) records)) "the first round's two dispatched commands moved it")
        (is (= ["round" "round"] (mapv #(get-in % [:clock :basis]) records))))
      (testing "the raw reply and the request are content-addressed blobs"
        (is (= (sse-round "Lifting." calls) (blob (get-in first-round [:output :raw]))))
        (is (= "Lift the wash." (get-in (json/read-str (blob (get-in first-round [:request :ref])) :key-fn keyword)
                                        [:messages 0 :content])))
        (is (= (get-in first-round [:request :ref]) (get-in first-round [:observation :snapshot_ref]))
            "without a resolver the request messages are the observation"))
      (testing "validated commands carry their command IDs, validity and bounded receipts"
        (is (= [["night-1:r1/c1" "set_parameter" true] ["night-1:r1/c2" "launch_cue" true] ["night-1:r1/c3" "launch_cue" false]]
               (mapv (juxt :command-id :op :valid) (:commands first-round))))
        (is (= {:status "accepted" :revision 12} (dissoc (get-in first-round [:commands 0 :receipt]) :digest)))
        (is (= [["set_parameter" {:instance-id "i-7" :param "level" :value 0.5} "night-1:r1/c1"]
                ["launch_cue" {:cue-id "wash" :launch {:mode "one-shot"}} "night-1:r1/c2"]] sent)
            "the invalid call never reached the dispatcher")
        (is (= "rejected" (get-in first-round [:validation :status])))
        (is (= [{:call "c3" :path ["cue-id"] :message "Expected JSON type string"}] (get-in first-round [:validation :errors]))))
      (testing "immediate outcomes and timing"
        (is (= [{:event "night-1:r1/c2" :status "rejected" :reason "unknown-cue"}
                {:event "night-1:r1/c3" :status "rejected" :reason "invalid-tool-call"}] (:outcomes first-round)))
        (is (every? #(and (number? %) (<= 0 %)) (vals (get-in first-round [:clock :latency_ms]))))
        (is (= #{:policy :admit} (set (keys (get-in first-round [:clock :latency_ms]))))))
      (is (= [] (:commands final)))
      (is (= "accepted" (get-in final [:validation :status]))))
    (testing "host context cannot replace the provider that decides the decoder"
      (is (= "self-hosted" (get-in (:record (log/decision-record (assoc-in context [:actor :backend] "anthropic") (first decisions)))
                                   [:actor :backend]))))))

(deftest decision-replay-reproduces-the-logged-commands-without-a-model
  (let [{:keys [record blob sent]} (logged-record)
        options {:blob blob :basis basis}
        replayed (log/replay-decision record options)]
    (is (:ok? replayed) (pr-str replayed))
    (is (= (mapv #(select-keys % [:command-id :op :valid :arguments_digest]) (:commands record))
           (mapv #(select-keys % [:command-id :op :valid :arguments_digest]) (:commands replayed))))
    (is (= "Lifting." (:text replayed)))
    (is (= (log/replay-decision record options) replayed) "replay is a pure function of the record and its blobs")
    (testing "replay! re-applies the valid commands with their logged IDs, epoch, conversation and revision chain"
      (let [again (atom []) metadata (atom [])
            result (log/replay! record options
                                (fn [tool arguments meta]
                                  (swap! metadata conj (select-keys meta [:expected-epoch :expected-revision :conversation-id :run-id :tool-call-id]))
                                  ((capture-dispatch again) tool arguments meta)))]
        (is (:ok? result))
        (is (= sent @again) "the same tools, arguments and command IDs as the live round")
        (is (= [{:expected-epoch 2 :expected-revision 1844 :conversation-id "night-1" :run-id "night-1:r1" :tool-call-id "c1"}
                {:expected-epoch 2 :expected-revision 12 :conversation-id "night-1" :run-id "night-1:r1" :tool-call-id "c2"}] @metadata)
            "the second command expects the revision the first one left")
        (is (true? (:receipts-match? result)))))))

(deftest non-object-tool-arguments-keep-their-rejections-and-valid-siblings
  (let [path (temp-log)
        w (writer/open! path)
        invalid-values [[] "wash" 17 true false nil]
        invalid-calls (mapv (fn [index arguments] {:id (str "bad-" index) :name "launch_cue" :arguments arguments})
                            (range) invalid-values)
        [first-call last-call] calls
        round (sse-round "A mixed round." (into [first-call] (conj invalid-calls last-call)))
        {:keys [outcome sent]} (run-recorded! {:rounds [round (sse-round "Done." [])]
                                               :on-decision (log/decision-hook w context)})
        counts (writer/close! w)
        [record final] (writer/read-records path)
        blob (writer/blob-loader path)]
    (is (= :completed (:status outcome)))
    (is (= ["night-1:r1/c1" "night-1:r1/c2"] (mapv last sent)))
    (is (= {:written 2 :refused 0 :drained? true} (select-keys counts [:written :refused :drained?])))
    (is (= [0 1] (mapv :round [record final])))
    (when (= 0 (:round record))
      (let [commands (:commands record)
            rejected (filterv #(false? (:valid %)) commands)
            replay-sent (atom [])
            replay (log/replay! record {:basis basis :blob blob} (capture-dispatch replay-sent))]
        (is (empty? (log/validate-record record)))
        (is (= round (blob (get-in record [:output :raw]))))
        (is (= "rejected" (get-in record [:validation :status])))
        (is (= (mapv #(hash-map :call (:id %) :path [] :message "Expected JSON type object") invalid-calls)
               (get-in record [:validation :errors])))
        (is (every? #(and (false? (:dispatched %)) (not (contains? % :arguments))) rejected))
        (is (= invalid-values (mapv (comp json/read-str blob :arguments_ref) rejected)))
        (is (= (mapv log/digest invalid-values) (mapv :arguments_digest rejected)))
        (is (= (mapv #(str "night-1:r1/" (:id %)) invalid-calls)
               (mapv :event (filter #(= "invalid-tool-call" (:reason %)) (:outcomes record)))))
        (is (:ok? replay) (pr-str replay))
        (is (= sent @replay-sent))
        (is (true? (:receipts-match? replay)))))))

(deftest replay-keeps-tool-id-conflicts-undispatched
  (let [[first-call new-call] calls
        conflict (assoc-in first-call [:arguments :value] 0.9)
        dispatcher-refusal (assoc first-call :id "dispatcher-refusal")
        refusal {:ok? false :error :tool-id-conflict}
        sent (atom [])
        dispatch! (fn [sent]
                    (fn [tool arguments metadata]
                      (let [result ((capture-dispatch sent) tool arguments metadata)]
                        (if (= "dispatcher-refusal" (:tool-call-id metadata)) refusal result))))
        {:keys [decisions outcome]} (run-recorded! {:rounds [(sse-round "Set." [first-call])
                                                             (sse-round "Change." [conflict new-call])
                                                             (sse-round "Repeat." [first-call dispatcher-refusal])
                                                             (sse-round "Done." [])]
                                                  :dispatch (dispatch! sent)})
        {:keys [path]} (write-log decisions)
        [_ conflicted repeated] (writer/read-records path)
        blob (writer/blob-loader path)
        options (fn [record] {:basis (assoc basis :rev (get-in record [:clock :rev])) :blob blob})
        replay! (fn [record]
                  (let [again (atom [])
                        result (log/replay! record (options record) (dispatch! again))]
                    {:result result :sent @again}))]
    (is (= :completed (:status outcome)))
    (is (= ["night-1:r1/c1" "night-1:r1/c2" "night-1:r1/dispatcher-refusal"] (mapv last @sent)))
    (is (= {:result refusal :dispatched? false :replayed? false}
           (select-keys (get-in decisions [1 :results 0]) [:result :dispatched? :replayed?])))
    (is (= {:valid true :dispatched false}
           (select-keys (get-in conflicted [:commands 0]) [:valid :dispatched :replayed])))
    (is (= "tool-id-conflict" (get-in conflicted [:commands 0 :receipt :error])))
    (is (= {:valid true :dispatched false :replayed true}
           (select-keys (get-in repeated [:commands 0]) [:valid :dispatched :replayed])))
    (let [legacy (update conflicted :commands #(mapv (fn [command] (dissoc command :dispatched)) %))
          receipt (get-in legacy [:commands 0 :receipt])
          spilled (assoc-in legacy [:commands 0 :receipt]
                            {:digest (:digest receipt) :ref (log/blob-ref (json/write-str receipt))})]
      (doseq [record [conflicted legacy spilled]]
        (let [{:keys [result sent]} (replay! record)]
          (is (:ok? result) (pr-str result))
          (is (false? (get-in result [:commands 0 :dispatched])))
          (is (= ["night-1:r1/c2"] (mapv last sent)))
          (is (true? (:receipts-match? result))))))
    (let [{:keys [result sent]} (replay! repeated)]
      (is (:ok? result) (pr-str result))
      (is (= ["night-1:r1/dispatcher-refusal"] (mapv last sent))
          "A real dispatcher can return the same refusal and is still replayed")
      (is (true? (:receipts-match? result))))
    (let [{:keys [result sent]} (replay! (assoc-in conflicted [:commands 1 :dispatched] false))]
      (is (= :commands-differ (:code result)))
      (is (empty? sent)))))

(deftest replay-refuses-another-epoch-or-basis-and-never-asks-a-model
  (let [{:keys [record blob]} (logged-record)
        dispatched (atom 0)
        replay! #(log/replay! record % (fn [& _] (swap! dispatched inc) {:status :accepted}))]
    (is (= :epoch-mismatch (:code (replay! {:blob blob :basis (assoc basis :epoch 3)}))))
    (testing "a model basis identifies its show even when the epoch and revision coincide"
      (let [model {:show-id "main" :epoch 2 :revision 1844}]
        (is (:ok? (log/replay-decision record {:blob blob :basis (log/model-basis model)})))
        (is (= :show-mismatch (:code (replay! {:blob blob :basis (log/model-basis (assoc model :show-id "other"))}))))
        (is (:ok? (log/replay-decision record {:blob blob :basis basis})) "explicit epoch/revision bases remain supported")))
    (let [refusal (replay! {:blob blob :basis (assoc basis :rev 1845)})]
      (is (= :basis-mismatch (:code refusal)))
      (is (= {:expected {:rev 1844} :actual {:rev 1845}} (select-keys refusal [:expected :actual]))))
    (is (= :basis-mismatch (:code (replay! {:blob blob :basis (assoc basis :digest "sha256:other")}))))
    (testing "the revision is required, whatever else the basis names"
      (is (= :basis-missing (:code (replay! {:blob blob :basis {:epoch 2}}))))
      (is (= :basis-missing (:code (replay! {:blob blob :basis {:epoch 2 :digest (get-in record [:observation :digest])}})))))
    (is (= :tools-mismatch (:code (replay! {:blob blob :basis basis :tools (pop agent/default-tools)}))))
    (testing "a missing or altered reply is refused; there is no model to fall back on"
      (is (= :missing-reply (:code (replay! {:blob (constantly nil) :basis basis}))))
      (is (= :missing-reply (:code (replay! {:blob (constantly (sse-round "Other." [])) :basis basis}))))
      (is (= :missing-reply (:code (replay! {:basis basis})))))
    (is (= :commands-differ
           (:code (log/replay! (assoc-in record [:commands 0 :arguments_digest] "sha256:edited")
                               {:blob blob :basis basis} (fn [& _] (swap! dispatched inc))))))
    (is (= :invalid-record (:code (log/replay! (dissoc record :observation) {:blob blob :basis basis} (fn [& _] (swap! dispatched inc))))))
    (is (zero? @dispatched) "nothing is dispatched on a refusal"))
  (testing "without :decision-basis a later round only has the run's clock and is not replayed against it"
    (let [{:keys [decisions]} (run-recorded! {:basis? false})
          {:keys [path]} (write-log decisions)
          [first-round later] (writer/read-records path)]
      (is (= ["run" "run"] (mapv #(get-in % [:clock :basis]) [first-round later])) "even round 0 has only the pre-run clock")
      (is (= :basis-missing (:code (log/replay-decision first-round {:blob (writer/blob-loader path) :basis basis}))))
      (is (= :basis-missing (:code (log/replay-decision later {:blob (writer/blob-loader path) :basis basis})))))))

(deftest replay-never-writes-a-redaction-into-the-show
  (testing "a cue ID with sk- inside a word is not a key and replays exactly"
    (is (= "dusk-fade-to-blue-wash" (log/scrub-text "dusk-fade-to-blue-wash")))
    (is (= "a [REDACTED] b" (log/scrub-text "a sk-proj-abcdefghijklmnopqrstuv b")))
    (let [dusk [{:id "d1" :name "launch_cue" :arguments {:cue-id "dusk-fade-to-blue-wash"}}]
          {:keys [record blob]} (logged-record {:rounds [(sse-round "Dusk." dusk) (sse-round "Done." [])]})
          sent (atom [])]
      (is (nil? (:redacted record)))
      (is (:ok? (log/replay! record {:blob blob :basis basis} (capture-dispatch sent))))
      (is (= [["launch_cue" {:cue-id "dusk-fade-to-blue-wash"} "night-1:r1/d1"]] @sent))))
  (testing "a command whose arguments were redacted is refused, not re-applied"
    (let [secret [{:id "s1" :name "put_cue" :arguments {:cue {:id "c" :api_key "plain-secret-value"}}}]
          {:keys [record blob]} (logged-record {:rounds [(sse-round "Secret." secret) (sse-round "Done." [])]})
          dispatched (atom 0)
          replay! #(log/replay! % {:blob blob :basis basis} (fn [& _] (swap! dispatched inc) {:status :accepted}))]
      (is (true? (get-in record [:commands 0 :redacted])))
      (is (= {:cue {:id "c" :api_key "[REDACTED]"}} (get-in record [:commands 0 :arguments])))
      (is (= :redacted-reply (:code (replay! record))) "the reply that carried it was not kept")
      (let [{clean :record clean-blob :blob} (logged-record)]
        (is (= :redacted-arguments
               (:code (log/replay! (assoc-in clean [:commands 0 :redacted] true) {:blob clean-blob :basis basis}
                                   (fn [& _] (swap! dispatched inc) {:status :accepted}))))
            "a kept reply with a redacted command is refused as well"))
      (is (zero? @dispatched)))))

(defn- fragmented-round
  "One OpenAI-compatible reply that streams text in 4-character deltas and
  the tool arguments in fragments that split a field name."
  [text argument-fragments]
  (str (apply str (map #(sse-event {:choices [{:index 0 :delta {:content (apply str %)}}]}) (partition-all 4 text)))
       (sse-event {:choices [{:index 0 :delta {:tool_calls [{:index 0 :id "f1" :function {:name "put_cue" :arguments ""}}]}}]})
       (apply str (map #(sse-event {:choices [{:index 0 :delta {:tool_calls [{:index 0 :function {:arguments %}}]}}]})
                       argument-fragments))
       "data: [DONE]\n\n"))

(deftest secrets-never-reach-the-log
  (let [credential "sk-ant-api03-live-credential-0123456789"
        path (temp-log) w (writer/open! path)
        {:keys [decisions]} (run-recorded!
                             {:credential credential
                              :messages [{:role :user :content (str "My key is " credential " and openai sk-proj-abcdefghijklmnopqrstuv")}]
                              :rounds [(sse-round (str "Echo " credential) [{:id "s1" :name "put_cue"
                                                                              :arguments {:cue {:id "c" :api_key "plain-secret-value"
                                                                                                :headers {:Authorization "Bearer abcdefghijkl"}}}}])
                                       (sse-round "Done." [])]
                              :on-decision (log/decision-hook w context)})]
    (is (= 2 (count decisions)))
    (is (= 2 (:written (writer/close! w))))
    (let [dir (.getParentFile (io/file path))
          everything (apply str (map slurp (filter #(.isFile %) (file-seq dir))))]
      (is (not (str/includes? everything credential)))
      (is (not (str/includes? everything "sk-proj-abcdefghijklmnopqrstuv")))
      (is (not (str/includes? everything "plain-secret-value")))
      (is (not (str/includes? everything "abcdefghijkl")))
      (is (str/includes? everything "[REDACTED]"))
      (is (every? true? (map :redacted (writer/read-records path))) "the credential sat in every round's messages"))))

(deftest a-secret-split-across-stream-events-is-not-kept
  (let [credential "sk-ant-api03-live-credential-0123456789"
        path (temp-log) w (writer/open! path)
        round (fragmented-round (str "Your key is " credential ".")
                                ["{\"cue\":{\"id\":\"c\",\"api_" "key\":\"plain-sec" "ret-value\"}}"])
        {:keys [decisions]} (run-recorded! {:credential credential
                                            :rounds [round (sse-round "Done." [])]
                                            :on-decision (log/decision-hook w context)})]
    (is (not (str/includes? round credential)) "no event holds the credential whole")
    (is (= 2 (count decisions)))
    (is (= 2 (:written (writer/close! w))))
    (let [dir (.getParentFile (io/file path))
          everything (apply str (map slurp (filter #(.isFile %) (file-seq dir))))
          [record] (writer/read-records path)]
      (is (not (str/includes? everything "sk-ant-")) "no fragment of the key's prefix either")
      (is (not (str/includes? everything "ret-value")))
      (is (= ["raw-redacted"] (:omitted record)))
      (is (true? (:redacted record)))
      (is (= "Your key is [REDACTED]." (:text (json/read-str ((writer/blob-loader path) (get-in record [:output :parsed])) :key-fn keyword))))
      (is (= :redacted-reply (:code (log/replay-decision record {:blob (writer/blob-loader path) :basis basis})))))))

(deftest a-record-is-bounded-and-spills-to-blobs-before-it-is-refused
  (let [big (apply str (repeat 20000 "x"))
        {:keys [decisions]} (run-recorded! {:rounds [(sse-round "Big." [{:id "b1" :name "put_cue" :arguments {:cue {:id "big" :note big}}}])
                                                    (sse-round "Done." [])]})
        {:keys [record blobs]} (log/decision-record context (first decisions))
        line (json/write-str record)
        command (first (:commands record))]
    (is (<= (log/utf8-size line) (:record-bytes log/limits)))
    (is (not (contains? command :arguments)) "large arguments are not inline")
    (is (= {:cue {:id "big" :note big}} (json/read-str (get blobs (:arguments_ref command)) :key-fn keyword)))
    (is (not (str/includes? line big))))
  (testing "a normal 20-call round with full receipts spills arguments and receipts, and still replays"
    (let [twenty (vec (for [i (range 20)] {:id (str "t" i) :name "set_parameter"
                                           :arguments {:instance-id (str "inst-" i (apply str (repeat 900 "i"))) :param "p" :value i}}))
          receipt (fn [i] {:status :accepted :revision (+ 1845 i)
                           :event-ids (vec (for [j (range 64)] (str "event-" i "-" j (apply str (repeat 50 "e")))))})
          dispatch (fn [_ arguments _] (receipt (:value arguments)))
          path (temp-log) w (writer/open! path)
          {:keys [outcome]} (run-recorded! {:rounds [(sse-round "Twenty." twenty) (sse-round "Done." [])]
                                            :dispatch dispatch :on-decision (log/decision-hook w context)})
          stats (writer/close! w)
          [record] (writer/read-records path)]
      (is (= :completed (:status outcome)))
      (is (= {:written 2 :refused 0} (select-keys stats [:written :refused])) (pr-str stats))
      (is (every? #(and (:arguments_ref %) (get-in % [:receipt :ref])) (:commands record)))
      (let [result (log/replay! record {:blob (writer/blob-loader path) :basis basis} dispatch)]
        (is (:ok? result))
        (is (true? (:receipts-match? result)) "the spilled receipts are read back from their blobs"))
      (testing "a corrupt later receipt prevents even the first command from dispatching"
        (let [last-command (peek (:commands record))
              sent (atom [])
              _ (spit (writer/blob-file path (get-in last-command [:receipt :ref])) "Corrupt synthetic receipt")
              refused (log/replay! record {:blob (writer/blob-loader path) :basis basis}
                                   (fn [& call] (swap! sent conj call)))]
          (is (= {:ok? false :code :invalid-receipt-blob :command-id (:command-id last-command)}
                 (select-keys refused [:ok? :code :command-id])))
          (is (empty? @sent))))))
  (testing "a decision that cannot be bounded is refused, counted and never thrown into the run"
    (let [long-id (apply str (repeat 240 "z"))
          many (vec (for [i (range 128)] {:id (str long-id i) :name "no_such_tool" :arguments {}}))
          path (temp-log) w (writer/open! path)
          {:keys [outcome decisions]} (run-recorded! {:rounds [(sse-round "Many." many) (sse-round "Done." [])] :max-tool-calls 128
                                                      :on-decision (log/decision-hook w context)})]
      (is (= :completed (:status outcome)))
      (is (= :invalid-record (:agent-log/error (ex-data (try (log/decision-record context (first decisions)) (catch Exception e e))))))
      (let [stats (writer/close! w)]
        (is (= 1 (:refused stats)) (pr-str stats))
        (is (= 1 (:written stats)) "the final round is still logged"))))
  (testing "a hook failure of any kind is counted, never thrown into the run"
    (let [path (temp-log) w (writer/open! path)
          {:keys [outcome]} (run-recorded! {:on-decision (log/decision-hook w (fn [_] (throw (AssertionError. "context failed"))))})
          stats (writer/close! w)]
      (is (= :completed (:status outcome)))
      (is (= 2 (:refused stats)))))
  (testing "an oversized reply is left out, named, and cannot be replayed"
    (let [{:keys [decisions]} (run-recorded!)]
      (with-redefs [log/limits (assoc log/limits :blob-bytes 32)]
        (let [{:keys [record blobs]} (log/decision-record context (first decisions))]
          (is (= ["request" "raw" "parsed"] (:omitted record)))
          (is (not (contains? blobs (get-in record [:output :raw]))))
          (is (= :missing-reply (:code (log/replay-decision record {:blob blobs :basis basis})))))))))

(deftest a-blocked-writer-never-blocks-the-caller
  (let [release (promise) entered (promise)
        path (temp-log)
        w (writer/open! path {:capacity 2 :append! (fn [_ _] (deliver entered true) @release) :put-blob! (fn [& _])})
        {:keys [decisions]} (run-recorded!)
        entry (log/decision-record context (first decisions))]
    (try
      (let [calls (future (vec (repeatedly 200 #(writer/log! w entry))))
            results (deref calls 30000 ::blocked)]
        (is (not= ::blocked results) "every log! returned while the disk was stuck")
        (is (true? (deref entered 30000 false)) "the writer thread is inside the stuck append")
        (is (zero? (:written (writer/stats w))) "nothing was written while it was stuck")
        (when (vector? results)
          (let [accepted (count (filter true? results))]
            (is (<= 2 accepted 3) "the queue holds its capacity, plus the record the stuck thread holds")
            (is (= (- 200 accepted) (:dropped (writer/stats w))))
            (deliver release nil)
            (let [stats (writer/close! w)]
              (is (:drained? stats))
              (is (= accepted (:written stats)))))))
      (finally (deliver release nil) (writer/close! w)))
    (is (false? (writer/log! w entry)) "a closed writer accepts nothing")))

(deftest a-timed-out-close-still-drains-and-stops-the-writer
  (let [path (temp-log)
        first-entered (promise) release-first (promise)
        second-entered (promise) release-second (promise)
        w (writer/open! path {:capacity 1
                              :append! (fn [path line]
                                         (if (= "first" (:id (json/read-str line :key-fn keyword)))
                                           (do (deliver first-entered true) @release-first)
                                           (do (deliver second-entered true) @release-second))
                                         (spit path line :append true))})
        ^Thread thread (:thread w)
        entries [{:record {:id "first"}} {:record {:id "second"}}]]
    (try
      (is (writer/log! w (first entries)))
      (is (true? (deref first-entered 10000 false)))
      (is (writer/log! w (second entries)))
      (let [closed (deref (future (writer/close! w 10)) 10000 nil)]
        (is (= {:drained? false :accepted 2 :written 0 :queued 1}
               (select-keys closed [:drained? :accepted :written :queued]))
            "close returns while the append is blocked and the queue is full"))
      (deliver release-first nil)
      (is (true? (deref second-entered 10000 false)))
      (is (false? (writer/log! w {:record {:id "late"}})) "closing rejects admission even after a slot opens")
      (deliver release-second nil)
      (.join thread 5000)
      (is (not (.isAlive thread)) "the worker exits without another close")
      (is (= (mapv :record entries) (writer/read-records path)))
      (is (= {:accepted 2 :written 2 :dropped 1 :queued 0 :queued-bytes 0}
             (select-keys (writer/stats w) [:accepted :written :dropped :queued :queued-bytes])))
      (finally
        (deliver release-first nil)
        (deliver release-second nil)
        (.interrupt thread)
        (.join thread 5000)))))

(deftest concurrent-closes-drain-exactly-the-records-admitted-before-closure
  (let [path (temp-log)
        entered (promise) release (promise) start (promise)
        w (writer/open! path {:capacity 1 :append! (fn [path line]
                                                     (deliver entered true)
                                                     @release
                                                     (spit path line :append true))})
        ^Thread thread (:thread w)
        first-entry {:record {:id "first"}}
        racing-entry {:record {:id "racing"}}]
    (try
      (is (writer/log! w first-entry))
      (is (true? (deref entered 10000 false)))
      (let [producer (future @start (writer/log! w racing-entry))
            closers [(future @start (writer/close! w 0))
                     (future @start (writer/close! w 0))]]
        (deliver start nil)
        (let [admitted? (deref producer 10000 nil)
              records (cond-> [(:record first-entry)] (true? admitted?) (conj (:record racing-entry)))
              closed (mapv #(deref % 10000 nil) closers)]
          (is (boolean? admitted?))
          (is (every? #(false? (:drained? %)) closed))
          (is (false? (writer/log! w {:record {:id "late"}})))
          (deliver release nil)
          (.join thread 5000)
          (is (not (.isAlive thread)))
          (is (= records (writer/read-records path)))
          (is (= {:accepted (count records) :written (count records) :queued 0 :queued-bytes 0 :drained? true}
                 (select-keys (writer/close! w 0) [:accepted :written :queued :queued-bytes :drained?])))))
      (finally
        (deliver start nil)
        (deliver release nil)
        (.interrupt thread)
        (.join thread 5000)))))

(deftest a-stopped-writer-refuses-and-a-torn-line-does-not-lose-the-log
  (let [{:keys [decisions]} (run-recorded!)
        entry (log/decision-record context (first decisions))]
    (testing "a writer whose thread has stopped drops and says so"
      (let [w (writer/open! (temp-log))
            ^Thread thread (:thread w)]
        (.interrupt thread)
        (.join thread 30000)
        (is (false? (writer/log! w entry)))
        (is (= {:accepted 0 :dropped 1} (select-keys (writer/stats w) [:accepted :dropped])))
        (is (= "The writer thread stopped" (:last-error (writer/stats w))))))
    (testing "a torn final line is skipped and flagged, and the next append starts on a fresh line"
      (let [path (temp-log)
            w (writer/open! path)]
        (writer/log! w entry)
        (writer/close! w)
        (spit path "{\"schema\":\"tolglow-agent-lo" :append true)
        (let [records (writer/read-records path)]
          (is (= [(:record entry)] records))
          (is (= [2] (:torn (meta records)))))
        (let [w (writer/open! path)]
          (writer/log! w entry)
          (writer/close! w))
        (let [records (writer/read-records path)]
          (is (= [(:record entry) (:record entry)] records))
          (is (= [2] (:torn (meta records)))))))))

(deftest the-research-examples-are-valid-records
  (doseq [example ["decision-log.record.json" "decision-log.translator.json"]]
    (let [record (json/read-str (slurp (io/file "docs/research/native-agent/examples" example)) :key-fn keyword)]
      (is (empty? (log/validate-record record)) example))))

(defn- owner-dispatch
  "A capture dispatcher that keeps a revision the way the show owner does:
  a :command tool with :expected-revision is refused unless it matches, an
  accepted command increments it, a refusal reports it unchanged and
  inspect_show reports it. foreign! runs before each dispatch, as another
  source committing at that moment would."
  [revision sent foreign!]
  (fn [tool arguments metadata]
    (foreign! tool)
    (swap! sent conj [tool (:expected-revision metadata)])
    (cond
      (and (contains? metadata :expected-revision) (not= (:expected-revision metadata) @revision))
      {:status :rejected :code :stale-revision :revision @revision}
      (= "inspect_show" tool) {:revision @revision :cues []}
      (= "inspect_schedule" tool) {:upcoming []}
      (= "preview_look" tool) {"schema" "tolglow-look-preview/1" "id" {"rev" @revision} "changes" []}
      (= "missing" (:instance-id arguments)) {:status :rejected :code :unknown-instance :revision @revision}
      (= "pending" (:instance-id arguments)) {:status :pending :message "Command remains queued"}
      :else {:status :accepted :revision (swap! revision inc)})))

(defn- replay-sequence
  "Log one round of tool calls against an owner-like dispatcher starting at
  revision 10, then replay it from revision 10 with foreign! injecting
  commits. Returns the replay result and [tool expected-revision] sent."
  [round-calls foreign & [options]]
  (let [revision (atom 10)
        live (owner-dispatch revision (atom []) (fn [_]))
        {:keys [record blob]} (logged-record {:rounds [(sse-round "Go." round-calls) (sse-round "Done." [])] :dispatch live})
        record (assoc-in record [:clock :rev] 10)
        _ (reset! revision 10)
        sent (atom [])
        result (log/replay! record (merge {:blob blob :basis {:epoch 2 :rev 10}} options)
                            (owner-dispatch revision sent #(foreign % revision)))]
    {:result result :sent @sent}))

(defn- set-param [id instance value] {:id id :name "set_parameter" :arguments {:instance-id instance :param "p" :value value}})

(deftest the-revision-guard-survives-read-only-tools-and-refusals
  (testing "a commit during a read-only tool stops the replay instead of resetting the guard"
    (doseq [[read-tool arguments] [["inspect_show" {}] ["preview_look" {:cue-id "ember"}]]]
      (let [{:keys [result sent]} (replay-sequence [(set-param "a" "i" 1) {:id "b" :name read-tool :arguments arguments} (set-param "c" "i" 2)]
                                                   (fn [tool revision] (when (= read-tool tool) (swap! revision inc))))]
        (is (= :stale-revision (:code result)))
        (is (= [["set_parameter" 10] [read-tool nil]] sent) "the second set_parameter was never sent"))))
  (testing "a read-only tool without a revision carries the guard, so the owner refuses the moved revision"
    (let [{:keys [result sent]} (replay-sequence [(set-param "a" "i" 1) {:id "b" :name "inspect_schedule" :arguments {}} (set-param "c" "i" 2)]
                                                 (fn [tool revision] (when (= "inspect_schedule" tool) (swap! revision inc))))]
      (is (= :stale-revision (:code result)))
      (is (= [["set_parameter" 10] ["inspect_schedule" nil] ["set_parameter" 11]] sent))))
  (testing "a refused command keeps the guard at its unchanged revision"
    (let [{:keys [result sent]} (replay-sequence [(set-param "a" "missing" 1) (set-param "c" "i" 2)] (fn [_ _]))]
      (is (:ok? result) (pr-str result))
      (is (= [["set_parameter" 10] ["set_parameter" 10]] sent))))
  (testing "a mutating command that leaves no revision ends guarded replay while commands remain"
    (let [{:keys [result sent]} (replay-sequence [(set-param "a" "pending" 1) (set-param "c" "i" 2)] (fn [_ _]))]
      (is (= :revision-unknown (:code result)))
      (is (= [["set_parameter" 10]] sent))))
  (testing "tools the owner cannot guard are refused unless the caller opts in"
    (let [calls [(set-param "a" "i" 1) {:id "q" :name "put_cue" :arguments {:cue {:id "c"}}}]
          refused (replay-sequence calls (fn [_ _]))
          allowed (replay-sequence calls (fn [_ _]) {:allow-unguarded? true})]
      (is (= {:code :unguarded-tools :command-ids ["night-1:r1/q"]} (select-keys (:result refused) [:code :command-ids])))
      (is (= [] (:sent refused)))
      (is (:ok? (:result allowed)))
      (is (= [["set_parameter" 10] ["put_cue" nil]] (:sent allowed))))))

(defn- anthropic-thinking-round
  "An Anthropic stream that thinks in 4-character thinking deltas, then says OK."
  [thinking]
  (str (sse-event {:type "message_start" :message {:id "m1" :usage {}}})
       (sse-event {:type "content_block_start" :index 0 :content_block {:type "thinking" :thinking ""}})
       (apply str (map #(sse-event {:type "content_block_delta" :index 0 :delta {:type "thinking_delta" :thinking (apply str %)}})
                       (partition-all 4 thinking)))
       (sse-event {:type "content_block_stop" :index 0})
       (sse-event {:type "content_block_delta" :index 1 :delta {:type "text_delta" :text "OK."}})
       (sse-event {:type "message_delta" :delta {:stop_reason "end_turn"} :usage {}})
       (sse-event {:type "message_stop"})))

(defn- log-dir-text [path]
  (apply str (map slurp (filter #(.isFile %) (file-seq (.getParentFile (io/file path)))))))

(deftest decoded-tool-input-credentials-omit-the-original-stream
  (let [credential "fixture-éclairage"]
    (doseq [arguments [{:cue-id credential} {:cue-id "wash" :launch {credential "fixture"}}]]
      (let [raw (sse-round "Recorded fixture." [{:id "c1" :name "launch_cue" :arguments arguments}])
            _ (is (not (str/includes? raw credential)) "The wire representation escapes the Unicode character")
            {:keys [record decisions blob]} (logged-record {:credential credential :rounds [raw (sse-round "Done." [])]})]
        (is (true? (:reply-redacted? (first decisions))))
        (is (nil? (:raw (first decisions))))
        (is (some #{"raw-redacted"} (:omitted record)))
        (is (= :redacted-reply (:code (log/replay-decision record {:basis basis :blob blob}))))))))

(deftest decoded-provider-metadata-keys-omit-the-original-stream
  (let [credential "fixture-éclairage"
        encoded-key (json/write-str credential)]
    (doseq [[key value omit?] [[credential 687321 true] [credential {} true] [credential [] true]
                              ["fixture-label" "ordinary metadata" false]]]
      (let [path (temp-log)
            w (writer/open! path)
            raw (str (sse-event {:choices [{:index 0 :delta {:provider_metadata [{key value}]}}]})
                     (sse-round "Done." []))
            {:keys [outcome decisions]} (run-recorded! {:credential credential :rounds [raw]
                                                        :on-decision (log/decision-hook w context)})
            counts (writer/close! w)
            [record] (writer/read-records path)
            blob (writer/blob-loader path)
            stored (log-dir-text path)
            replay (log/replay-decision record {:basis basis :blob blob})]
        (is (= :completed (:status outcome)))
        (is (= {:written 1 :refused 0 :drained? true} (select-keys counts [:written :refused :drained?])))
        (is (not (str/includes? raw credential)))
        (is (= omit? (str/includes? raw encoded-key)))
        (is (not (str/includes? stored credential)))
        (is (not (str/includes? stored encoded-key)))
        (is (= (when-not omit? raw) (:raw (first decisions))))
        (if omit?
          (do
            (is (true? (:reply-redacted? (first decisions))))
            (is (= ["raw-redacted"] (:omitted record)))
            (is (= :redacted-reply (:code replay))))
          (do
            (is (= raw (blob (get-in record [:output :raw]))))
            (is (:ok? replay) (pr-str replay))))))))

(deftest decoded-provider-field-names-use-the-loggers-secret-patterns
  (let [credential "synthetic-session-only"
        shaped "sk-proj-syntheticfixtureonly0000000"]
    (doseq [[field value omit?] [[shaped 687321 true] [shaped {} true] [shaped [] true]
                                ["api_key" {} true] ["fixture-label" [] false]]]
      (let [event (sse-event {:choices [{:index 0 :delta {:provider_metadata [{field value}]}}]})
            encoded (str "\"" (format "\\u%04x" (int (first field))) (subs field 1) "\"")
            raw (str (str/replace event (json/write-str field) encoded) (sse-round "Done." []))
            {:keys [path outcome record decisions blob]} (logged-record {:credential credential :rounds [raw]})
            stored (log-dir-text path)
            replay (log/replay-decision record {:basis basis :blob blob})]
        (is (= :completed (:status outcome)))
        (is (str/includes? raw encoded) "the provider's wire data escapes the first character")
        (is (= raw (:raw (first decisions))) "the active session credential was absent")
        (if omit?
          (do
            (is (= ["raw-redacted"] (:omitted record)))
            (is (not (str/includes? stored encoded)))
            (when (= shaped field) (is (not (str/includes? stored field))))
            (is (= :redacted-reply (:code replay))))
          (do
            (is (= raw (blob (get-in record [:output :raw]))))
            (is (:ok? replay))))))))

(deftest secrets-in-ignored-deltas-and-in-keys-are-not-kept
  (let [credential "sk-ant-api03-live-credential-0123456789"]
    (testing "a credential split across Anthropic thinking deltas"
      (let [path (temp-log) w (writer/open! path)
            round (anthropic-thinking-round (str "The key is " credential " so I should not repeat it."))]
        (run-recorded! {:credential credential :provider :anthropic :rounds [round]
                        :on-decision (log/decision-hook w context)})
        (is (= 1 (:written (writer/close! w))) "a reply without tool calls ends the run")
        (is (not (str/includes? (log-dir-text path) "sk-ant-")))
        (is (= ["raw-redacted"] (:omitted (first (writer/read-records path)))))))
    (testing "an OpenRouter reasoning delta carrying a secret-shaped key"
      (let [path (temp-log) w (writer/open! path)
            key "sk-or-v1-abcdefghijklmnopqrstuvwxyz"
            round (str (apply str (map #(sse-event {:choices [{:index 0 :delta {:reasoning (apply str %)}}]}) (partition-all 4 key)))
                       (sse-event {:choices [{:index 0 :delta {:content "OK."}}]}) "data: [DONE]\n\n")]
        (run-recorded! {:rounds [round (sse-round "Done." [])] :on-decision (log/decision-hook w context)})
        (writer/close! w)
        (is (not (str/includes? (log-dir-text path) "abcdefghijklmnop")))
        (is (= ["raw-redacted"] (:omitted (first (writer/read-records path)))))))
    (testing "interleaved reasoning choices keep their own fragment order"
      (let [reasoning (fn [index text] (sse-event {:choices [{:index index :delta {:reasoning text}}]}))
            raw (str (reasoning 0 "sk-proj-ab") (reasoning 1 " A separate choice. ")
                     (reasoning 0 "cdefghijklmnopqrstuv") (sse-round "Okay." []))
            {:keys [decisions]} (run-recorded! {:rounds [raw]})
            {:keys [record blobs]} (log/decision-record context (first decisions))]
        (is (= ["raw-redacted"] (:omitted record)))
        (is (not-any? #(= raw %) (vals blobs)))))
    (testing "numeric values under secret-named provider metadata are omitted"
      (let [raw (str (sse-event {:choices [{:index 0 :delta {:provider_metadata {:credential 687321}}}]})
                     (sse-round "Okay." []))
            {:keys [decisions]} (run-recorded! {:rounds [raw]})
            {:keys [record blobs]} (log/decision-record context (first decisions))]
        (is (= ["raw-redacted"] (:omitted record)))
        (is (not-any? #(str/includes? % "687321") (vals blobs)))))
    (testing "a credential used as a JSON object key, in arguments and in validation paths"
      (let [path (temp-log) w (writer/open! path)
            keyed [{:id "k" :name "put_cue" :arguments {:cue {:id "c" (keyword credential) 1}}}
                   {:id "k2" :name "launch_cue" :arguments {:cue-id "x" (keyword credential) 1}}]]
        (run-recorded! {:credential credential :rounds [(sse-round "Keys." keyed) (sse-round "Done." [])]
                        :on-decision (log/decision-hook w context)})
        (writer/close! w)
        (let [[record] (writer/read-records path)]
          (is (not (str/includes? (log-dir-text path) credential)))
          (is (= [{:call "k2" :path ["[REDACTED]"] :message "Unknown tool argument"}] (get-in record [:validation :errors])))
          (is (true? (:redacted record))))))))

(deftest the-scrubber-covers-common-secret-forms
  (doseq [[text expected] [["{\"openai_api_key\":\"abc\"}" "{\"openai_api_key\":\"[REDACTED]\"}"]
                           ["{\"auth_token\":\"t\",\"secret_key\":\"s\",\"aws_secret_access_key\":\"a\"}"
                            "{\"auth_token\":\"[REDACTED]\",\"secret_key\":\"[REDACTED]\",\"aws_secret_access_key\":\"[REDACTED]\"}"]
                           ["{\"password\":\"pa\\\"ss\",\"next\":\"keep\"}" "{\"password\":\"[REDACTED]\",\"next\":\"keep\"}"]
                           ["https://x?api_key=abc123&ok=1" "https://x?api_key=[REDACTED]&ok=1"]
                           ["Authorization: Basic dXNlcjpwYXNz" "Authorization: [REDACTED]"]
                           ["curl -H Bearer%20abcdefghijk" "curl -H [REDACTED]"]
                           ["MY_sk-proj-abcdefghijklmnopqrstuv" "MY_[REDACTED]"]
                           ["dusk-fade-to-blue-wash" "dusk-fade-to-blue-wash"]]]
    (is (= expected (log/scrub-text text)) text))
  (is (= {:cue {:openai_api_key "[REDACTED]" "Secret_Key" "[REDACTED]" :id "c"}}
         (log/scrub {:cue {:openai_api_key "x" "Secret_Key" "y" :id "c"}})))
  (is (= "{\"password\":\"[REDACTED]\"}"
         (log/scrub-text (json/write-str {:password (apply str (repeat 12000 "x"))}))))
  (testing "receipt and outcome projections scrub values before persisting them"
    (let [sample "sk-proj-abcdefghijklmnopqrstuv"
          {:keys [decisions]} (run-recorded! {:dispatch (fn [& _] {:status :rejected :revision 1844 :code sample
                                                                   :event-ids ["ok" sample (keyword sample)]
                                                                   :provider-detail "never persisted"})})
          {:keys [record]} (log/decision-record context (first decisions))]
      (is (= ["ok" log/redacted log/redacted] (get-in record [:commands 0 :receipt :event-ids])))
      (is (= log/redacted (get-in record [:commands 0 :receipt :code])))
      (is (= log/redacted (get-in record [:outcomes 0 :reason])))
      (is (nil? (get-in record [:commands 0 :receipt :provider-detail])))
      (is (true? (:redacted record))))))

(deftest storage-bounds-use-utf8-and-name-omitted-blobs
  (let [{:keys [decisions]} (run-recorded!)
        entry (log/decision-record context (first decisions))
        release (promise)
        w (writer/open! (temp-log) {:max-queued-bytes 1 :append! (fn [_ _] @release)})]
    (try
      (is (false? (writer/log! w entry)) "an entry larger than the byte bound is dropped")
      (is (= {:accepted 0 :dropped 1 :queued-bytes 0} (select-keys (writer/stats w) [:accepted :dropped :queued-bytes])))
      (finally (deliver release nil) (writer/close! w))))
  (testing "an argument blob over the blob bound is left out and named"
    (let [big (apply str (repeat 300 "x"))
          {:keys [decisions]} (run-recorded! {:rounds [(sse-round "Big." [{:id "b1" :name "put_cue" :arguments {:cue {:id "big" :note big}}}])
                                                      (sse-round "Done." [])]})]
      (with-redefs [log/limits (assoc log/limits :blob-bytes 200 :inline-arguments-bytes 100)]
        (let [{:keys [record blobs]} (log/decision-record context (first decisions))]
          (is (some #{"arguments"} (:omitted record)))
          (is (not (contains? blobs (get-in record [:commands 0 :arguments_ref]))))))))
  (testing "a round above the command cap is recorded as incomplete"
    (let [{:keys [decisions]} (run-recorded!)]
      (with-redefs [log/limits (assoc log/limits :commands 1)]
        (let [{:keys [record blobs]} (log/decision-record context (first decisions))]
          (is (= ["commands"] (:omitted record)))
          (is (= 1 (count (:commands record))))
          (is (= :commands-differ (:code (log/replay-decision record {:blob blobs :basis basis}))))))))
  (testing "a raw reply within the character count can exceed the blob and queue byte budgets"
    (let [raw (str/replace (sse-round "sample-utf8" []) "sample-utf8" (apply str (repeat 136 "界")))
          {:keys [decisions]} (run-recorded! {:rounds [raw]})
          {:keys [record blobs] :as entry} (log/decision-record context (first decisions))
          char-budget (+ (inc (count (json/write-str record))) (reduce + (map count (vals blobs))))
          w (writer/open! (temp-log) {:max-queued-bytes char-budget})]
      (is (= raw (get blobs (get-in record [:output :raw]))))
      (try
        (is (false? (writer/log! w entry)))
        (is (zero? (:queued-bytes (writer/stats w))))
        (finally (writer/close! w)))
      (with-redefs [log/limits (assoc log/limits :blob-bytes (count raw))]
        (let [{:keys [record blobs]} (log/decision-record context (first decisions))]
          (is (some #{"raw"} (:omitted record)))
          (is (not-any? #(= raw %) (vals blobs)))))
      (with-redefs [agent/max-logged-reply-chars (dec (count raw))]
        (let [decision (first (:decisions (run-recorded! {:rounds [raw]})))]
          (is (nil? (:raw decision)) "overflow keeps no partial raw capture")
          (is (= 136 (count (:text decision))) "the live decoded reply is intact"))))))

;; Through the real show owner ---------------------------------------------------

(defn- capture-sink [captured] {:send! (fn [universes _] (reset! captured universes))})

(defn- runtime [model]
  (doto (show/create-runtime {:model model :sink (capture-sink (atom nil)) :workspace-options nil})
    (show/tick! 0.0)))

(defn- on-owner!
  "Run f on another thread while ticking the headless owner at time 0, as a
  rehearsal does, so dispatch-tool!'s queued commands commit."
  [rt f]
  (let [result (future (f))]
    (loop [n 0]
      (show/tick! rt 0.0)
      (when-not (realized? result)
        (when (> n 20000) (throw (ex-info "The owner did not finish" {})))
        (Thread/sleep 0 50000)
        (recur (inc n))))
    @result))

(defn- show-dispatch [rt]
  (fn [tool arguments metadata]
    (show/dispatch-tool! rt tool arguments (merge (select-keys (:model @(:state rt)) [:epoch :show-id]) metadata))))

(deftest a-show-decision-replays-onto-the-same-epoch-and-is-refused-on-another
  (let [p (passage/concert 670 :a {})
        {:keys [run-id text] tool-calls :calls prompt :prompt} (script/suggestion p 0 0.0)
        model (passage/model (:bpm p))
        live (runtime model)
        path (temp-log) w (writer/open! path)]
    (try
      (let [context (log/model-context (:model @(:state live)) {:runtime "rehearsal" :actor {:role "scripted" :profile "rehearsal"}})
            observed (log/model-basis (:model @(:state live)))
            outcome (on-owner! live #(agent/run! rehearsal/provider-config nil [{:role :user :content prompt}] agent/default-tools
                                                 (show-dispatch live) (fn [_])
                                                 {:transport (rehearsal/recorded-transport [(sse-round text tool-calls) (sse-round "Done." [])])
                                                  :run-id run-id :conversation-id "concert-a"
                                                  :on-decision (log/decision-hook w context)
                                                  :decision-basis (fn [] (log/model-context (:model @(:state live)) {}))}))]
        (is (= :completed (:status outcome)))
        (is (= 2 (:written (writer/close! w))))
        (let [[record final] (writer/read-records path)
              receipts (mapv :receipt (:commands record))]
          (is (= ["schedule_events" "configure_auto"] (mapv :op (:commands record))))
          (is (every? #(= "accepted" (:status %)) receipts) (pr-str receipts))
          (is (seq (:event-ids (first receipts))))
          (is (< (get-in record [:clock :rev]) (get-in final [:clock :rev])) "the final round was requested after the commands committed")
          (testing "onto a fresh owner in the same epoch and on the same basis, the commands and receipts repeat"
            (let [fresh (runtime model)]
              (try
                (is (= observed (log/model-basis (:model @(:state fresh)))))
                (is (= {:code :unguarded-tools :command-ids [(str run-id "/auto")]}
                       (select-keys (log/replay! record {:blob (writer/blob-loader path)
                                                         :basis (log/model-basis (:model @(:state fresh)))}
                                                 (fn [& _] (throw (ex-info "dispatched" {}))))
                                    [:code :command-ids]))
                    "configure_auto has no owner revision guard, so replay refuses it by default")
                (let [result (on-owner! fresh #(log/replay! record {:blob (writer/blob-loader path) :allow-unguarded? true
                                                                     :basis (log/model-basis (:model @(:state fresh)))}
                                                            (show-dispatch fresh)))]
                  (is (:ok? result) (pr-str (dissoc result :commands)))
                  (is (true? (:receipts-match? result)) (pr-str (:receipts result)))
                  (is (= (:upcoming (show/schedule live)) (:upcoming (show/schedule fresh)))
                      "the replayed decision posts the same scheduled events"))
                (finally (show/stop! fresh)))))
          (testing "the owner refuses a command when another commit lands between the basis check and dispatch"
            (let [fresh (runtime model)
                  dispatch (show-dispatch fresh)]
              (try
                (let [result (on-owner! fresh #(log/replay! record {:blob (writer/blob-loader path) :allow-unguarded? true
                                                                     :basis (log/model-basis (:model @(:state fresh)))}
                                                            (fn [tool arguments metadata]
                                                              (deref (show/submit! fresh :command {:op :transport/set :source {:adapter :repl}
                                                                                                    :transport {:playing? false}})
                                                                     30000 nil)
                                                              (dispatch tool arguments metadata))))]
                  (is (= :stale-revision (:code result)) (pr-str result))
                  (is (= 1 (count (:receipts result))) "nothing after the refusal is sent")
                  (is (empty? (:upcoming (show/schedule fresh))) "the refused post scheduled nothing"))
                (finally (show/stop! fresh)))))
          (testing "another epoch is refused before anything reaches the owner"
            (let [other (runtime (update model :epoch (fnil inc 0)))
                  dispatched (atom 0)]
              (try
                (is (= :epoch-mismatch (:code (log/replay! record {:blob (writer/blob-loader path)
                                                                   :basis (log/model-basis (:model @(:state other)))}
                                                           (fn [& _] (swap! dispatched inc))))))
                (is (zero? @dispatched))
                (finally (show/stop! other)))))
          (testing "the same owner after its revision moved on is off the basis"
            (is (= :basis-mismatch (:code (log/replay-decision record {:blob (writer/blob-loader path)
                                                                       :basis (log/model-basis (:model @(:state live)))})))))))
      (finally (show/stop! live)))))

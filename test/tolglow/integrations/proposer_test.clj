(ns tolglow.integrations.proposer-test
  "The proposal contract (#826): one recorded request through a scripted
  backend of each kind (in-process, loopback HTTP, a recorded Anthropic SSE
  stream in structured output) yields the same admitted proposals from one
  calling function; refusals carry distinct codes; nothing that leaves the
  host or is retained names a credential, device address or file path. No
  network beyond loopback and no real provider."
  (:require [afterglow.control.model :as control]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.integrations.proposer :as proposer])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]))

(def ^:private effect
  {:id :wash :version 1 :category :light
   :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level}}})

(defn- show-model []
  (control/new-show
   {:show-id :proposer-test :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:wash effect}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}}))

(def ^:private source {:adapter :agent :session-id "local"})

(def ^:private credential "test-only-provider-credential-826")

(def ^:private reply-text
  "The recorded Claude reply's structured-output text: two alternatives."
  (-> (slurp (io/resource "tolglow/integrations/agent_wire/anthropic-proposer.reply.json"))
      (json/read-str :key-fn keyword) :content first :text))

(defn- built [model & [overrides]]
  (proposer/request model (merge {:request-id "w-0001/local" :source source :obs "o-0001"
                                  :window-beats 16 :deadline-beat 60.0
                                  :open {:lanes ["intensity"] :max-events 12}
                                  :goals ["warm and slow until the drop"]
                                  :context {:cues ["wash"] :beat 0.0}}
                                 overrides)))

(defn- sse [text]
  (let [event (fn [m] (str "event: " (:type m) "\ndata: " (json/write-str m) "\n\n"))
        chunks (map #(apply str %) (partition-all 97 text))]
    (apply str
           (event {:type "message_start" :message {:id "msg_sse" :usage {:input_tokens 900}}})
           (event {:type "content_block_start" :index 0 :content_block {:type "text" :text ""}})
           (concat (for [c chunks] (event {:type "content_block_delta" :index 0 :delta {:type "text_delta" :text c}}))
                   [(event {:type "content_block_stop" :index 0})
                    (event {:type "message_delta" :delta {:stop_reason "end_turn"} :usage {:output_tokens 410}})
                    (event {:type "message_stop"})]))))

(defn- serve!
  "A loopback proposer service answering every POST with body-fn's text."
  [body-fn]
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
        received (atom [])]
    (.createContext server "/propose"
                    (reify HttpHandler
                      (handle [_ exchange]
                        (let [^HttpExchange exchange exchange
                              in (slurp (.getRequestBody exchange))
                              out (.getBytes ^String (body-fn in) "UTF-8")]
                          (swap! received conj in)
                          (.sendResponseHeaders exchange 200 (alength out))
                          (with-open [o (.getResponseBody exchange)] (.write o out))))))
    (.start server)
    {:url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/propose")
     :received received :stop! #(.stop server 0)}))

(defn- shape [proposals] (mapv #(select-keys % [:id :confidence :events :groups :basis :request-id]) proposals))

(deftest one-request-through-each-backend-kind-yields-the-same-proposals
  (let [model (show-model)
        exchange (built model)
        service (serve! (constantly reply-text))
        provider-sent (atom [])
        backends [(proposer/in-process :recorded (fn [request] (is (= (proposer/request-data (:request exchange)) request)) reply-text))
                  (proposer/http :loopback (:url service))
                  (proposer/provider :claude {:provider :anthropic :model "claude-haiku-5-5" :max-tokens 8192 :stream? true}
                                     (constantly credential)
                                     (fn [req options] (swap! provider-sent conj [req options]) {:status 200 :body (sse reply-text)}))]]
    (try
      (is (= [] (proposer/check-request (:request exchange))) "the request follows its schema")
      (let [results (mapv #(proposer/propose! % exchange (constantly model)) backends)]
        (is (every? :ok? results) (pr-str (map #(select-keys % [:code :errors]) results)))
        (is (= 1 (count (distinct (map (comp shape :proposals) results)))) "every backend kind gives the same proposals")
        (is (= ["p1" "p2"] (map :id (:proposals (first results)))))
        (is (every? #(= (:revision model) (:revision %)) results) "each names the snapshot it was checked against")
        (is (= [:recorded :loopback :claude] (map :backend results))))
      (testing "the loopback service received exactly the request JSON"
        (is (= [(json/read-str (proposer/request-json (:request exchange)))]
               (map json/read-str @(:received service)))))
      (testing "the provider call is structured output with the request as the user message and a deadline timeout"
        (let [[[req options]] @provider-sent
              body (json/read-str (:body req))]
          (is (= "json_schema" (get-in body ["output_config" "format" "type"])))
          (is (not (contains? body "tool_choice")))
          (is (not (contains? body "temperature")))
          (is (= (proposer/request-json (:request exchange))
                 (get-in body ["messages" 0 "content" 0 "text"])))
          (is (= proposer/proposer-instructions (get-in body ["system"])) "instructions travel as the system prompt")
          (is (= 30000 (:timeout-ms options)) "60 beats at 120 BPM from beat 0")
          (is (false? @(:cancelled? options)) "an answered call was not cancelled")))
      (finally ((:stop! service))))))

(defn- reply-with [f]
  (json/write-str (update (json/read-str reply-text :key-fn keyword) :proposals f)))

(deftest a-reply-that-cannot-be-used-is-refused-with-a-distinct-code
  (let [model (show-model)
        exchange (built model)
        propose (fn [reply & [now]] (proposer/propose! (proposer/in-process :scripted (constantly reply))
                                                       exchange (constantly (or now model))))]
    (testing "fails the schema"
      (let [r (propose (reply-with #(update % 0 dissoc :note)))]
        (is (= [false :invalid-reply :wire] [(:ok? r) (:code r) (:stage r)]))))
    (testing "not JSON"
      (is (= [:invalid-reply :not-json] ((juxt :code :stage) (propose "{\"proposals\": [")))))
    (testing "outside the owner's bounds"
      (is (= [:invalid-reply :bounds] ((juxt :code :stage) (propose (reply-with #(assoc-in % [0 :confidence] 7)))))))
    (testing "names an unknown ID"
      (let [r (propose (reply-with #(assoc-in % [0 :events 0 :select :ids] ["ghost"])))]
        (is (= :unknown-id (:code r)))
        (is (= [[:proposals 0 :events 0 :select :ids]] (map :path (:errors r))))
        (is (re-find #"No cue \"ghost\"" (:message (first (:errors r)))))))
    (testing "arrives after its deadline beat"
      (let [r (propose reply-text (assoc-in model [:transport :beat] 61.0))]
        (is (= :late (:code r)))))
    (testing "carries a basis from another show epoch or auto session"
      (is (= :stale-basis (:code (propose reply-text (update model :epoch (fnil inc 0)))))
          "epoch")
      (let [r (propose reply-text (assoc-in model [:auto :state :owner-id] "auto/9/1"))]
        (is (= :stale-basis (:code r)))
        (is (= [[:basis :auto-session]] (map :path (:errors r))))))
    (testing "runs a macro the show does not have"
      (let [r (propose (reply-with #(assoc-in % [0 :events 0] (merge (get-in % [0 :events 0])
                                                                     {:op "macro/run" :select {:ids ["ghost-macro"] :categories [] :pick "all"}
                                                                      :launch_mode "none" :params []}))))]
        (is (= :unknown-id (:code r)) (pr-str (:errors r)))
        (is (re-find #"No macro \"ghost-macro\"" (str (:message (first (:errors r))))))))
    (testing "a malformed answer that also arrives late is late"
      (is (= :late (:code (propose "{" (assoc-in model [:transport :beat] 61.0))))))
    (testing "echoes another observation"
      (let [r (propose (reply-with #(assoc-in % [0 :basis_obs] "o-9999")))]
        (is (= [:invalid-reply :basis] [(:code r) (:stage r)]))))
    (testing "the backend fails or answers HTTP errors"
      (is (= :backend-error (:code (proposer/propose! (proposer/backend :boom :in-process {} (fn [& _] (throw (ex-info "down" {}))))
                                                      exchange (constantly model)))))
      (is (= :backend-error (:code (proposer/propose! (proposer/http :refusing "http://127.0.0.1:9/propose"
                                                                     {:post! (fn [& _] {:status 503 :body ""})})
                                                      exchange (constantly model))))))
    (testing "a refusal carries no proposals, so nothing can be posted"
      (is (not-any? #(contains? % :proposals)
                    [(propose (reply-with #(assoc-in % [0 :events 0 :select :ids] ["ghost"])))
                     (propose reply-text (assoc-in model [:transport :beat] 61.0))])))))

(deftest the-deadline-is-a-transport-beat-converted-when-sent
  (let [model (show-model)]
    (is (= 30000 (proposer/budget-ms model 60.0 1234)) "60 beats at 120 BPM")
    (is (= 0 (proposer/budget-ms (assoc-in model [:transport :beat] 70.0) 60.0 1234)))
    (is (= 1234 (proposer/budget-ms (assoc-in model [:transport :playing?] false) 60.0 1234))
        "a stopped transport holds the deadline")
    (is (= 0 (proposer/budget-ms (-> model (assoc-in [:transport :playing?] false) (assoc-in [:transport :beat] 70.0)) 60.0 1234))
        "a deadline already passed while stopped gets no budget")
    (is (= 16.0 (:deadline-beat (:request (built model {:deadline-beat nil})))) "the deadline defaults to the window's end")
    (testing "a backend slower than the budget is answered :late at the budget, not when it returns"
      (let [slow (proposer/backend :slow :in-process {} (fn [_ token _] (Thread/sleep 2000) {:ok? true :value {}}))
            ;; Two beats at 120 BPM: one second.
            exchange (built model {:deadline-beat 2.0})
            started (System/nanoTime)
            r (proposer/propose! slow exchange (constantly model))
            ms (/ (- (System/nanoTime) started) 1e6)]
        (is (= :late (:code r)))
        (is (< ms 1900) (str "answered at the budget, before the backend returned: " ms " ms"))))
    (testing "the token tells a backend it was abandoned"
      (let [seen (promise)
            slow (proposer/backend :slow :in-process {}
                                   (fn [_ token _] (proposer/on-cancel! token #(deliver seen :cancelled)) (Thread/sleep 2000) nil))]
        (proposer/propose! slow (built model {:deadline-beat 0.5}) (constantly model))
        (is (= :cancelled (deref seen 1000 :never)))))
    (testing "a deadline already passed is late without calling the backend"
      (let [called (atom false)
            r (proposer/propose! (proposer/in-process :x (fn [_] (reset! called true) reply-text))
                                 (built model {:deadline-beat 0.0}) (constantly model))]
        (is (= :late (:code r)))
        (is (false? @called))))
    (testing "while stopped, the beat does not advance, so a held deadline is not late on arrival"
      (let [stopped (assoc-in model [:transport :playing?] false)
            r (proposer/propose! (proposer/in-process :x (constantly reply-text)) (built stopped {:deadline-beat 2.0})
                                 (constantly stopped) {:held-ms 500})]
        (is (:ok? r))))))

(deftest requests-replies-and-log-entries-name-no-credential-address-or-path
  (let [model (show-model)
        exchange (built model)
        sent (atom [])
        backend (proposer/provider :claude {:provider :anthropic :model "claude-haiku-5-5" :max-tokens 8192 :stream? false}
                                   (constantly credential)
                                   (fn [req _] (swap! sent conj req)
                                     {:status 200 :body (slurp (io/resource "tolglow/integrations/agent_wire/anthropic-proposer.reply.json"))}))
        result (proposer/propose! backend exchange (constantly model))
        entry (proposer/log-entry (:request exchange) result)
        secrets [credential]]
    (is (:ok? result))
    (is (= [] (proposer/leaks (json/read-str (proposer/request-json (:request exchange))) secrets)))
    (is (= [] (proposer/leaks (json/read-str reply-text) secrets)))
    (is (= [] (proposer/leaks entry secrets)))
    (is (= [] (proposer/leaks (:config backend) secrets)) "the backend's public config holds no credential")
    (is (= {:request-id "w-0001/local" :source "agent/local" :backend "claude" :ok? true}
           (select-keys entry [:request-id :source :backend :ok?])))
    (is (= [{:id "p1" :confidence 0.7 :events 3} {:id "p2" :confidence 0.3 :events 1}] (:proposals entry)))
    (testing "the check finds what it should"
      (is (= 3 (count (proposer/leaks {:a (str "Bearer " credential) :b "/Users/tol/show.edn" :c ["10.0.0.7:6454"]} secrets)))))
    (testing "the credential reaches only the provider request's header"
      (let [[req] @sent]
        (is (not (str/includes? (:body req) credential)))))
    (testing "qualified keywords keep their namespace and sets become vectors"
      (is (= {"op" "cue/launch" "a/id" 1 "b/id" 2 "tags" ["x" "y"]}
             (get (json/read-str (proposer/request-json (:request (built model {:context {:op :cue/launch :a/id 1 :b/id 2 :tags #{:y :x}}}))))
                  "context"))))
    (testing "a request carries JSON data only and refuses a non-schema document"
      (is (thrown? clojure.lang.ExceptionInfo (built model {:context {:socket (Object.)}})))
      (is (thrown? clojure.lang.ExceptionInfo (built model {:open {:max-proposals 9}}))))))

(deftest an-http-backend-is-loopback-unless-explicitly-hosted
  (is (thrown? clojure.lang.ExceptionInfo (proposer/http :x "http://192.168.1.4:9000/propose")))
  (is (thrown? clojure.lang.ExceptionInfo (proposer/http :x "http://user:pw@127.0.0.1:9000/propose")))
  (is (thrown? clojure.lang.ExceptionInfo (proposer/http :x "http://agents.example/propose" {:remote? true}))
      "a hosted backend needs https")
  (is (= :http (:kind (proposer/http :x "http://127.0.0.2:9000/propose"))))
  (is (= :hosted (:kind (proposer/http :x "https://agents.example/propose" {:remote? true}))))
  (is (= {:url "http://127.0.0.1:9000/propose"} (:config (proposer/http :x "http://127.0.0.1:9000/propose?key=abc")))
      "the logged URL drops the query"))

(deftest the-real-provider-transport-reads-a-streamed-structured-reply
  ;; providers/http-transport! against a loopback endpoint answering one SSE
  ;; stream: the chunks it hands to its callback become the reply text.
  (let [model (show-model)
        service (serve! (constantly (sse reply-text)))
        backend (proposer/provider :claude {:provider :anthropic :model "claude-haiku-5-5" :max-tokens 8192 :stream? true
                                            :endpoint (:url service)}
                                   (constantly credential) proposer/http-provider-transport)]
    (try
      (let [r (proposer/propose! backend (built model) (constantly model))]
        (is (:ok? r) (pr-str (select-keys r [:code :errors])))
        (is (= ["p1" "p2"] (map :id (:proposals r)))))
      (finally ((:stop! service))))))

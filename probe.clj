(require '[clojure.string :as string]
         '[clojure.test :as test]
         '[ring.websocket :as ws]
         '[tolglow.render.workers :as workers]
         '[tolglow.render.workers-test]
         '[tolglow.studio.output-isolation-test :as isolation]
         '[tolglow.transit :as transit])
(import '[java.nio.charset StandardCharsets] '[java.security MessageDigest] '[java.util HexFormat])

(def source "test/tolglow/studio/output_isolation_test.clj")

(defn digest [data]
  (.formatHex (HexFormat/of)
              (.digest (MessageDigest/getInstance "SHA-256")
                       (.getBytes (pr-str data) StandardCharsets/UTF_8))))

(defn capture-packets [expect observed]
  (let [packets @(ns-resolve 'tolglow.studio.output-isolation-test 'packets)
        cpu (packets expect)
        peer (packets observed)]
    (prn :lighting {:frames (count peer) :first-id (:frame-id (first peer))
                    :last-id (:frame-id (peek peer))
                    :bytes (reduce + (for [packet peer, values (vals (:bytes packet))] (count values)))
                    :cpu-sha256 (digest cpu) :peer-sha256 (digest peer)
                    :identical? (= cpu peer)})))

(defn run! [scenario]
  (when (= "fragment-red" scenario)
    (let [text (slurp source)
          legacy (string/replace-first text
                   "(when last?\n                         (let [{:keys [op id] :as packet}"
                   "(when true\n                         (let [{:keys [op id] :as packet}")]
      (assert (not= text legacy))
      (load-string legacy)))
  (let [stamp (System/nanoTime)
      test-var #'isolation/a-stalled-compute-peer-costs-one-deadline-and-leaves-output-untouched
      check-var (ns-resolve 'tolglow.studio.output-isolation-test 'check-packets)
      check @check-var
      stalled-var (ns-resolve 'tolglow.studio.output-isolation-test 'stalled-peer)
      stalled @stalled-var
      response workers/response
      report test/report
      trace (atom nil)
      errors (atom [])
      summary (binding [test/*report-counters* (ref test/*initial-report-counters*)]
                (with-redefs-fn {check-var (fn [expect observed] (capture-packets expect observed) (check expect observed))
                                 stalled-var (fn [port] (let [peer (stalled port)] (reset! trace (:trace peer)) peer))
                                 #'workers/response
                                 (fn [hub request]
                                   (let [result (response hub request)]
                                     (if (and (= "admission-red" scenario) (::ws/listener result))
                                       (update-in result [::ws/listener :on-message]
                                                  (fn [receive]
                                                    (fn [socket text]
                                                      (if (= :ready (:op (transit/decode text)))
                                                        (prn :suppressed-ready (select-keys (transit/decode text) [:op :id]))
                                                        (receive socket text)))))
                                       result)))
                                 #'test/report
                                 (fn [event]
                                   (case (:type event)
                                     :error (do (swap! errors conj (ex-message (:actual event)))
                                                (prn :error (ex-message (:actual event)) (ex-data (:actual event)))
                                                (test/inc-report-counter :error))
                                     :pass (do (when (string? (:message event))
                                                 (prn :pass (:message event) (:actual event)))
                                               (report event))
                                     (report event)))}
                  #(test/test-var test-var))
                @test/*report-counters*)]
  (prn :client (some-> @trace deref))
  (prn :result {:scenario scenario :elapsed-ms (quot (- (System/nanoTime) stamp) 1000000) :summary summary})
  (case scenario
    "green" (assert (= {:test 1 :fail 0 :error 0} (dissoc summary :pass)))
    "fragment-red" (assert (= ["Timed out waiting for the pool to admit the ready reply"] @errors))
    "admission-red" (assert (= ["Timed out waiting for the pool to admit the ready reply"] @errors)))))

(doseq [scenario *command-line-args*]
  (run! scenario)
  (when (= "green" scenario)
    (let [result (test/run-tests 'tolglow.studio.output-isolation-test 'tolglow.render.workers-test)]
      (prn :namespaces result)
      (assert (zero? (+ (:fail result) (:error result)))))))
(shutdown-agents)

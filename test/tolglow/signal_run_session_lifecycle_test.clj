(ns tolglow.signal-run-session-lifecycle-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.demo :as demo]
            [tolglow.show :as show]
            [tolglow.signal-tracks.recorder :as recorder]
            [tolglow.signal-tracks.session :as session]))

(defn- start-show []
  (let [runtime (show/create-runtime {:model (demo/model)
                                      :sink {:send! (fn [_ _])}
                                      :live-runs {:record-id "lifecycle-review"}
                                      :workers 1 :workspace-options nil})]
    (show/tick! runtime 0)
    runtime))

(defn- identity-fields [runtime]
  (select-keys (show/snapshot runtime) [:runtime-id :epoch]))

(defn- arm! [runtime]
  (:capture (session/action! runtime :arm (merge (identity-fields runtime)
                                                 {:cue-id :ember :session-id "review-window" :sources [:control]}))))

(defn- launch! [runtime id launch-overrides]
  (session/submit! runtime (merge (identity-fields runtime)
                                  {:op :cue/launch :command-id "review-launch" :cue-id :ember
                                   :signal-capture-id id :source {:type :web :session-id "review-window"}
                                   :launch {:mode :persistent}}
                                  launch-overrides)))

(defn- attached? [runtime handle]
  (contains? @(:observers runtime) (:observer-id handle)))

(defn- recorder-stopped? [handle]
  (let [^Thread writer (:writer handle)]
    (.join writer 250)
    (not (.isAlive writer))))

(deftest stale-admission-settles-without-a-status-subscriber
  (let [runtime (start-show)
        state (:run-signal-session runtime)
        surface (session/studio-surface runtime [session/query-id])
        wakes (atom 0)
        unsubscribe! ((:observe! surface) #(swap! wakes inc))]
    (try
      (let [armed (arm! runtime)
            before @wakes]
        (is (= :armed (:phase armed)))
        (is (pos? before))
        (unsubscribe!)
        (let [reply (launch! runtime (:id armed) {:runtime-id "stale-runtime"})
              handle (:writer @state)]
          (show/tick! runtime 100)
          (is (= :rejected (:status (deref reply 5000 nil))))
          (is (= before @wakes) "Removed status observation gets no wake on later commands")
          (is (some? handle))
          (is (true? (recorder-stopped? handle)) "A rejected launch must stop its writer without a status sampler")
          (is (not (attached? runtime handle)) "A rejected launch must detach its frame observer without a status sampler")
          (is (nil? (:writer @state)))
          (is (empty? @(get @(:live-runs runtime) :take-watches)))
          (let [fresh (arm! runtime)]
            (is (= :armed (:phase fresh)))
            (is (not= (:id armed) (:id fresh)))
            (is (not (attached? runtime handle)))
            (is (true? (recorder-stopped? handle))))))
      (finally (unsubscribe!) (show/stop! runtime)))))

(deftest running-capture-ends-on-restart-without-a-status-subscriber
  (let [runtime (start-show)
        state (:run-signal-session runtime)
        before (identity-fields runtime)]
    (try
      (let [armed (arm! runtime)
            reply (launch! runtime (:id armed) {})
            handle (:writer @state)]
        (show/tick! runtime 100)
        (is (= :accepted (:status (deref reply 5000 nil))))
        (is (= :running (:phase (recorder/run-status handle))))
        (let [receipt (show/submit! runtime :command {:op :show/restart :command-id "review-restart"})]
          (show/tick! runtime 200)
          (is (= :accepted (:status (deref receipt 5000 nil)))))
        (is (< (:epoch before) (:epoch (identity-fields runtime))))
        (is (true? (recorder-stopped? handle)) "A stale run must stop its writer without a status sampler")
        (is (not (attached? runtime handle)) "A stale run must detach its observer without a status sampler")
        (is (nil? @state))
        (is (empty? @(get @(:live-runs runtime) :take-watches)))
        (let [fresh (arm! runtime)]
          (is (= :armed (:phase fresh)))
          (is (not= (:id armed) (:id fresh)))
          (is (true? (recorder-stopped? handle)))
          (is (not (attached? runtime handle)))))
      (finally (show/stop! runtime)))))

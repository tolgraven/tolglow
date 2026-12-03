(ns tolglow.studio.restart-host-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.show :as show]
            [tolglow.audio.capture :as audio]
            [tolglow.connections :as connections]
            [tolglow.repl.sessions :as repl-manager]
            [tolglow.persistence :as persistence]
            [tolglow.studio.routing-host-test :as fixture]
            [afterglow.sync :as sync]
            [afterglow.sync.session :as session]
            [tolglow.integrations.live-sync :as live-sync])
  (:import [java.util.concurrent CountDownLatch LinkedBlockingQueue TimeUnit]))

(defn await! [^CountDownLatch latch] (.await latch 2 TimeUnit/SECONDS))

(defn result [receipt] (deref (:completion receipt) 3000 ::timeout))

(deftest restart-clears-performance-ownership-and-retains-definitions-and-repl-locals
  (let [runtime (show/create-runtime {:model (fixture/model)})]
    (try
      (let [id (fixture/prepare! runtime (fixture/spec))
            conn (:connections runtime) repls (connections/repls conn) agents (connections/agents conn)
            graph (connections/reactive conn)
            composition {:id :loop :mode :sequence :timebase :beats :loop :loop
                         :slots [{:cue-id :wash :duration {:beats 1}}]}]
        (is (= :completed (:status (result (repl-manager/submit! repls "main" "(def retained-local 42)")))))
        (fixture/apply-at! runtime :composition composition 0)
        (fixture/apply-at! runtime :composition-run {:id :loop} 0)
        (fixture/apply-at! runtime :auto {:enabled? true :seed 2 :interval {:beats 1} :count 1 :scope :all} 0)
        (fixture/apply-at! runtime :modulation-start {:id :random :seed 2 :every {:beats 1/4} :params [:level]} 0)
        (fixture/apply-at! runtime :modulation-hold {:instance-id id :params [:level]} 0)
        (fixture/apply-at! runtime :response {:id :response :params [:level] :envelope {:attack {:beats 2}}} 0)
        (swap! (:leases runtime) assoc "human" 0)
        (let [before (:model @(:state runtime))
              old-audio (show/audio-callbacks runtime) old-sync (show/sync-callbacks runtime)
              restart (show/submit! runtime {:op :show/restart})
              stale (show/submit! runtime {:op :cue/launch :cue-id :wash})]
          (is (seq (:composition-runs before)))
          (is (true? (get-in before [:auto :enabled?])))
          (show/tick! runtime 100)
          (is (= :accepted (:status @restart)))
          (is (= :rejected (:status @stale)))
          (let [after (:model @(:state runtime))]
            (is (= 1 (:epoch after)))
            (is (empty? (:instances after)))
            (is (empty? (:composition-runs after)))
            (is (empty? (:composition-tokens after)))
            (is (= (:compositions before) (:compositions after)))
            (is (= (:registry before) (:registry after)))
            (is (false? (get-in after [:auto :enabled?])))
            (is (= (get-in before [:auto :config]) (get-in after [:auto :config])))
            (is (nil? (get-in after [:auto :state])))
            (is (empty? (get-in after [:modulation :controllers])))
            (is (empty? (get-in after [:modulation :holds])))
            (is (= :random (get-in after [:settings :modulation :saved-controllers 0 :id])))
            (is (false? (get-in after [:responses 0 :enabled?])))
            (is (= (get-in before [:responses 0 :envelope]) (get-in after [:responses 0 :envelope])))
            (is (false? (get-in after [:routing :enabled?])))
            (is (empty? (get-in after [:routing :state :routes])))
            (is (= (get-in before [:routing :spec]) (get-in after [:routing :spec])))
            (is (empty? @(:leases runtime)))
            (is (false? ((:events! old-audio) [{:type :old}])))
            (is (nil? ((:events! old-sync) (fixture/observation "old" 127 0))))
            (is (identical? repls (connections/repls conn)))
            (is (identical? agents (connections/agents conn)))
            (is (identical? graph (connections/reactive conn)))
            (is (= "42" (:result (result (repl-manager/submit! repls "main" "retained-local")))))
            (let [saved (show/export-show runtime)
                  restored (persistence/thaw after saved)]
              (is (= 2 (:schema-version saved)))
              (is (nil? (get-in restored [:auto :state])))
              (is (= 2 (:schema-version (persistence/freeze restored))))))
          (show/tick! runtime 4000)
          (is (empty? (:instances (show/snapshot runtime))))
          (is (every? zero? (get-in (show/snapshot runtime) [:output :values :head :emitted-color])))))
      (finally (show/stop! runtime)))))

(deftest restart-rebinds-active-midi-without-reopening-and-discards-old-queued-input
  (let [opened (promise) entered (CountDownLatch. 1) release (CountDownLatch. 1)
        opens (atom 0) closes (atom []) reference (atom nil)
        runtime (show/create-runtime {:model (fixture/model)
                                        :sync-options {:midi-factory
                                                       (fn [_ _] {:open! (fn [receive!] (swap! opens inc) (deliver opened receive!) :midi)
                                                                  :close! (fn [_] (swap! closes conj (Thread/holdsLock (:lock @reference))))})}})]
    (reset! reference runtime)
    (try
      (show/sync-action! runtime :configure {:midi {:enabled? true :input-index 0 :control? true}
                                               :live {:mappings {60 {:cue-id :wash :mode :held}}}})
      (let [callbacks (show/sync-callbacks runtime) conn (:connections runtime) manager (connections/sync conn)]
        (connections/start-sync! conn (assoc callbacks :events!
                                              (fn [event] ((:events! callbacks) event)
                                                (when (= :sync/observation (:type event))
                                                  (.countDown entered) (.await release 3 TimeUnit/SECONDS)) true)))
        (let [receive! (deref opened 2000 nil) run-id (sync/active-run-id manager)]
          (receive! {:type :midi/message :source-id :midi-clock :time-ms 0 :bytes [0x90 60 127]})
          (is (await! entered))
          (receive! {:type :midi/message :source-id :midi-clock :time-ms 1 :bytes [0x90 60 127]})
          (is (= :accepted (:status (fixture/apply-at! runtime :command {:op :show/restart} 10))))
          (.countDown release)
          (is (session/flush! manager))
          (show/tick! runtime 20)
          (is (empty? (:instances (show/snapshot runtime))))
          (is (= run-id (sync/active-run-id manager)))
          (is (= 1 @opens))
          (is (empty? @closes))
          (is (false? ((:commands! callbacks) [{:op :cue/launch :cue-id :wash}])))
          (receive! {:type :midi/message :source-id :midi-clock :time-ms 30 :bytes [0x90 60 127]})
          (is (session/flush! manager))
          (show/tick! runtime 40)
          (is (= ["1:1"] (mapv :id (:instances (show/snapshot runtime)))))
          (is (= 40 (get-in @(:state runtime) [:model :routing :ports fixture/source-id :clock :time-ms])))
          (is (true? (get-in (connections/export-state conn) [:integrations :sync :wanted?])))))
      (finally (.countDown release) (show/stop! runtime)))
    (is (= [false] @closes))))

(defn- await-live-value [read! expected]
  (let [deadline (+ (System/nanoTime) 3000000000)]
    (loop [value (read!)]
      (if (or (= expected value) (>= (System/nanoTime) deadline))
        value
        (do (Thread/sleep 5) (recur (read!)))))))

(defn- live-mode [manager]
  (get-in (sync/export-state manager) [:config :live :mode]))

(defn- exercise-interrupted-handoff! [interruption newer-request?]
  (let [bad-mode? (= :invalid-mode interruption)
        racing-readback? (= :racing-readback interruption)
        held-lighting? (= :lost-lighting-receipt interruption)
        before-send? (or bad-mode? racing-readback? (= :before-send interruption))
        target-mode (if held-lighting? :lighting :live)
        initial-mode (if held-lighting? :live :lighting)
        old-blocked (promise)
        release-old (promise)
        fresh-inspect (promise)
        release-inspect (promise)
        retried-inspect (promise)
        release-retry (promise)
        newer-sent (promise)
        release-newer (promise)
        remote-mode (atom initial-mode)
        surface-modes (atom [])
        requests (atom [])
        handoffs (atom [])
        reads (atom 0)
        retired-id (atom nil)
        late-receipt (atom nil)
        runtime (show/create-runtime
                 {:model (fixture/model) :workspace-options nil :recovery false :workers 1
                  :sync-options
                  {:live-factory
                   (fn [_]
                     {:open! (constantly :fixture)
                      :close! (constantly nil)
                      :request! (fn [_ id op payload]
                                  (swap! requests conj op)
                                  (case op
                                    :inspect
                                    (let [sample (swap! reads inc)]
                                      (when (= 2 sample)
                                        (deliver fresh-inspect true)
                                        (deref release-inspect 5000 nil))
                                      (when (and racing-readback? (= 3 sample))
                                        (deliver retried-inspect true)
                                        (deref release-retry 5000 nil))
                                      {:id id :status :executed
                                       :result (cond
                                                 (and bad-mode? (= 2 sample)) {:sample sample}
                                                 (and bad-mode? (= 3 sample)) {:sample sample :mode "unknown"}
                                                 :else {:sample sample :mode @remote-mode})})

                                    :handoff
                                    (do
                                      (swap! handoffs conj (:mode payload))
                                      (if before-send?
                                        (do (deliver newer-sent true)
                                            (deref release-newer 5000 nil)
                                            (reset! remote-mode (:mode payload))
                                            {:id id :status :executed})
                                        (do (reset! retired-id id)
                                            (reset! remote-mode (:mode payload))
                                            (deliver old-blocked true)
                                            (deref release-old 5000 nil)
                                            (throw (ex-info "Lost the handoff receipt" {:sync/error :timeout})))))

                                    {:id id :status :executed}))})}})
        conn (:connections runtime)
        manager (connections/sync conn)
        callbacks (show/sync-callbacks runtime)
        event! (:events! callbacks)]
    (try
      (show/sync-action! runtime :configure {:live {:enabled? true :mode initial-mode :poll-ms 10000
                                                   :mappings {60 {:cue-id :wash :mode :held}}}})
      (with-redefs [session/emit! (let [emit! session/emit!]
                                   (fn [m run event]
                                     (when (identical? m manager)
                                       (when (= :surface/mode (:type event))
                                         (swap! surface-modes conj (:mode event)))
                                       (when (and @retired-id (= @retired-id (:id event)))
                                         (reset! late-receipt event)))
                                     (emit! m run event)))]
        (connections/start-sync! conn
          (assoc callbacks :events! (fn [event]
                                     (when (and before-send? (= :surface/mode (:type event)) (= :live (:mode event)))
                                       (deliver old-blocked true)
                                       (deref release-old 5000 nil))
                                     (event! event))))
        (is (= 1 (await-live-value #(get-in (sync/status manager) [:recording :sample]) 1)))
        (is (:accepted? (show/sync-action! runtime :handoff {:mode target-mode})))
        (is (true? (deref old-blocked 3000 false)))
        (let [run-id (sync/active-run-id manager)
              epoch (get-in @(:state runtime) [:model :epoch])
              before {:local (live-mode manager) :companion @remote-mode
                      :handoffs @handoffs}]
          (is (= :accepted (:status (fixture/apply-at! runtime :command {:op :show/restart} 20))))
          (is (= (inc epoch) (get-in @(:state runtime) [:model :epoch])))
          (is (= run-id (sync/active-run-id manager)))
          (deliver release-old true)
          (is (true? (deref fresh-inspect 3000 false)))
          (when newer-request?
            (is (:accepted? (show/sync-action! runtime :handoff {:mode :live})))
            (is (session/flush! manager)))
          (let [held (when held-lighting?
                       (is (:accepted? (show/sync-action! runtime :live
                                         {:protocol-version 1 :bridge-id "tolglow-m4l" :sync-session-id run-id
                                          :event-id "new-held-note" :kind "midi"
                                          :event {:type "note-on" :origin "live-input" :note 60 :velocity 100 :channel 1}})))
                       (is (session/flush! manager))
                       (show/tick! runtime 30)
                       (let [ids (keys (get-in @(:state runtime) [:model :instances]))]
                         (is (= 1 (count ids)))
                         ids))]
            (if racing-readback?
              (let [^Thread owner @(:thread (:active @(:state manager)))]
                (locking (:lock manager)
                  (deliver release-inspect true)
                  (is (= Thread$State/BLOCKED
                         (await-live-value #(.getState owner) Thread$State/BLOCKED)))
                  (is (= :accepted (:status (fixture/apply-at! runtime :command {:op :show/restart} 30))))
                  (reset! remote-mode :live))
                (is (true? (deref retried-inspect 3000 false)))
                (is (= :live (live-mode manager)))
                (is (:accepted? (show/sync-action! runtime :live
                                  {:protocol-version 1 :bridge-id "tolglow-m4l" :sync-session-id run-id
                                   :event-id "note-during-retry" :kind "midi"
                                   :event {:type "note-on" :origin "live-input" :note 60 :velocity 100 :channel 1}})))
                (is (session/flush! manager))
                (show/tick! runtime 40)
                (is (empty? (:instances (show/snapshot runtime))))
                (deliver release-retry true)
                (is (= 3 (await-live-value #(get-in (sync/status manager) [:recording :sample]) 3)))
                (is (= [:live] @surface-modes)))
              (do
                (deliver release-inspect true)
                (is (= 2 (await-live-value #(get-in (sync/status manager) [:recording :sample]) 2)))
                (when held-lighting?
                  (show/tick! runtime 40)
                  (is (= held (keys (get-in @(:state runtime) [:model :instances]))))
                  (is (= [:lighting] @surface-modes))))))
          (when bad-mode?
            (doseq [sample [2 3]]
              (is (= [:live :lighting] [(live-mode manager) @remote-mode]))
              ;; Advance the inspect deadline without waiting for the configured interval.
              (reset! (:next-poll (:active @(:state manager))) 0)
              (is (= (inc sample) (await-live-value #(get-in (sync/status manager) [:recording :sample])
                                                     (inc sample))))))
          (when newer-request?
            (is (true? (deref newer-sent 3000 false)))
            (is (= [:live :lighting] [(live-mode manager) @remote-mode]))
            (deliver release-newer true)
            (is (= :live (await-live-value #(deref remote-mode) :live))))
          (let [drained (promise)]
            (is (session/enqueue-io! manager (:active @(:state manager)) #(deliver drained true)))
            (is (true? (deref drained 3000 false)))
            (is (session/flush! manager)))
          (let [never-sent? (and before-send? (not newer-request?))
                reconciled-to-initial? (and never-sent? (not racing-readback?))
                expected (if reconciled-to-initial? initial-mode target-mode)]
            (is (= [expected expected] [(live-mode manager) @remote-mode]))
            (is (= (if never-sent? [] [target-mode]) @handoffs))
            (is (not-any? #{:show-clip} @requests))
            (is (nil? @late-receipt))
            {:interruption interruption
             :newer-explicit-handoff? newer-request?
             :before-restart before
             :after-readback {:local (live-mode manager) :companion @remote-mode
                              :handoffs @handoffs}
             :epoch [epoch (get-in @(:state runtime) [:model :epoch])]
             :retained-live-run? (= run-id (sync/active-run-id manager))
             :companion-operations @requests
             :retired-receipt-delivered? (some? @late-receipt)})))
      (finally
        (deliver release-old true)
        (deliver release-inspect true)
        (deliver release-newer true)
        (deliver release-retry true)
        (show/stop! runtime)))))

(deftest restart-adopts-the-companion-mode-after-an-interrupted-live-handoff
  (exercise-interrupted-handoff! :before-send false)
  (exercise-interrupted-handoff! :lost-receipt false))

(deftest restart-readback-ignores-an-inspect-without-a-valid-mode
  (exercise-interrupted-handoff! :invalid-mode false))

(deftest same-mode-restart-readback-leaves-new-held-notes-in-place
  (exercise-interrupted-handoff! :lost-lighting-receipt false))

(deftest a-fresh-explicit-handoff-takes-precedence-over-restart-readback
  (exercise-interrupted-handoff! :before-send true))

(deftest a-second-restart-can-retire-inspect-before-ownership-changes
  (exercise-interrupted-handoff! :racing-readback false))

(deftest restart-retains-a-confirmed-live-mode-without-a-takeover
  (let [handoffs (atom [])
        remote-mode (atom :lighting)
        runtime (show/create-runtime
                 {:model (fixture/model) :workspace-options nil :recovery false :workers 1
                  :sync-options
                  {:live-factory
                   (fn [_]
                     {:open! (constantly :fixture)
                      :close! (constantly nil)
                      :request! (fn [_ id op payload]
                                  (when (= :handoff op)
                                    (swap! handoffs conj (:mode payload))
                                    (reset! remote-mode (:mode payload)))
                                  {:id id :status :executed :result {:mode @remote-mode}})})}})
        manager (connections/sync (:connections runtime))]
    (try
      (show/sync-action! runtime :configure {:live {:enabled? true :mode :lighting :poll-ms 100}})
      (show/sync-action! runtime :start {})
      (is (= :lighting (await-live-value #(get-in (sync/status manager) [:recording :mode]) :lighting)))
      (is (:accepted? (show/sync-action! runtime :handoff {:mode :live})))
      (is (= :live (await-live-value #(deref remote-mode) :live)))
      (let [drained (promise)]
        (is (session/enqueue-io! manager (:active @(:state manager)) #(deliver drained true)))
        (is (true? (deref drained 3000 false)))
        (is (session/flush! manager)))
      (is (= :accepted (:status (fixture/apply-at! runtime :command {:op :show/restart} 20))))
      (reset! remote-mode :lighting)
      (is (= :lighting (await-live-value #(get-in (sync/status manager) [:recording :mode]) :lighting)))
      (is (= :live (live-mode manager)))
      (is (= [:live] @handoffs))
      (finally (show/stop! runtime)))))

(deftest delayed-stop-and-rebind-cannot-target-new-resource-ownership
  (let [closed (atom 0)
        capture (audio/create-manager {:open-source! (fn [_]
                                                       (let [done (promise)]
                                                         {:read! (fn [& _] @done -1)
                                                          :close! #(do (swap! closed inc) (deliver done true))}))})
        sync-manager (live-sync/create-manager)]
    (try
      (let [config {:default? true}
            first-run (audio/start! capture config {:events! identity})]
        (is (:stopped? (audio/stop! capture)))
        (let [new-run (audio/start! capture config {:events! identity})]
          (audio/stop! capture 0 (:run-id first-run))
          (is (= (:run-id new-run) (audio/active-run-id capture)))
          (is (not (realized? (:result new-run))))))
      (let [first-run (sync/start! sync-manager {:events! identity})]
        (is (:stopped? (sync/stop! sync-manager)))
        (let [new-run (sync/start! sync-manager {:events! identity})]
          (sync/stop! sync-manager 0 (:run-id first-run))
          (is (= (:run-id new-run) (sync/active-run-id sync-manager)))
          (is (not (realized? (:result new-run))))))
      (finally (audio/close! capture) (sync/close! sync-manager))))
  (let [runtime (show/create-runtime {:model (fixture/model)}) conn (:connections runtime)]
    (try
      (fixture/apply-at! runtime :command {:op :show/restart} 0)
      (let [generation (:generation (connections/status conn))
            old-audio (show/audio-callbacks runtime) old-sync (show/sync-callbacks runtime)]
        (fixture/apply-at! runtime :command {:op :show/restart} 0)
        (is (= {:rebound? false :reason :retired-generation}
               (connections/rebind-restart! conn generation old-audio old-sync)))
        (is (nil? ((:events! old-sync) (fixture/observation "stale" 127 0))))
        (let [seen (atom []) generation (:generation (connections/status conn))]
          ;; This new run began after restart committed and already has fresh
          ;; callbacks. Delayed completion of restart must not replace them.
          (connections/start-sync! conn {:events! #(swap! seen conj %)})
          (is (= {:rebound? false :reason :replaced-run}
                 (:sync (connections/rebind-restart! conn generation (show/audio-callbacks runtime)
                                                     (show/sync-callbacks runtime)))))
          (session/ingest! (connections/sync conn) {:type :midi/message :source-id :midi-clock :time-ms 0 :bytes [0xfa]})
          (is (session/flush! (connections/sync conn)))
          (is (some #(= :sync/clock (:type %)) @seen)))
        (show/stop! runtime)
        (is (= {:rebound? false :reason :retired-generation}
               (connections/rebind-restart! conn (:generation (connections/status conn)) old-audio old-sync))))
      (finally (show/stop! runtime)))))

(deftest restart-rebinds-audio-at-block-boundary-without-waiting-for-blocked-read
  (let [input (LinkedBlockingQueue.) reads (mapv (fn [_] (CountDownLatch. 1)) (range 3))
        read-index (atom -1) opens (atom 0) closes (atom []) reference (atom nil)
        runtime (show/create-runtime
                  {:model (fixture/model)
                   :audio-options {:open-source!
                                   (fn [_] (swap! opens inc)
                                     {:started-at-ms 0.0
                                      :read! (fn [buffer offset length]
                                               (when-let [latch (get reads (swap! read-index inc))] (.countDown ^CountDownLatch latch))
                                               (if (= :eof (.take input)) -1
                                                 (do ;; The injected PCM sample clock advances with
                                                     ;; delivered frames, independently of test/JIT speed.
                                                     (swap! (:clock @reference) update :time-ms +
                                                            (* 1000.0 (/ (quot length 2) 48000.0)))
                                                     (dotimes [i (quot length 2)]
                                                       (aset-byte buffer (+ offset (* i 2)) (unchecked-byte 0))
                                                       (aset-byte buffer (+ offset (* i 2) 1) (unchecked-byte 32))) length)))
                                      :close! #(do (swap! closes conj (Thread/holdsLock (:lock @reference))) (.offer input :eof))})}})]
    (reset! reference runtime)
    (try
      (show/audio-action! runtime :start {:default? true :sample-rate 48000.0 :channels 1 :block-frames 480})
      (is (await! (reads 0)))
      (let [manager (connections/audio (:connections runtime)) run-id (audio/active-run-id manager)
            restarted (future (fixture/apply-at! runtime :command {:op :show/restart} 100))]
        (is (= :accepted (:status (deref restarted 1000 ::blocked))))
        (is (= run-id (audio/active-run-id manager)))
        (is (empty? @closes))
        (.offer input :block)
        (is (await! (reads 1)))
        (is (nil? (:error (audio/status manager))))
        (is (nil? (:features @(:audio-input runtime))) "In-flight block still carries the old epoch")
        (.offer input :block)
        (is (await! (reads 2)))
        (show/tick! runtime 200)
        (is (= 0.25 (get-in @(:state runtime) [:model :variables :audio :features :rms])))
        (is (= 0.25 (get-in @(:state runtime) [:model :routing :ports "audio/rms" :value])))
        (is (= 1 (:epoch @(:audio-input runtime))))
        (is (= 1 @opens))
        (is (true? (get-in (connections/export-state (:connections runtime)) [:integrations :audio-capture :capture-wanted?]))))
      (finally (show/stop! runtime)))
    (is (= [false] @closes))))

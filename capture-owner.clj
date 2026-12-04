(require '[afterglow.control.model :as control]
         '[clojure.data.json :as json]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])
(import '[java.util.concurrent Executors ScheduledExecutorService TimeUnit])

(def operator {:adapter :repl :session-id "evidence-repl"})

(defn emit! [value]
  (println (str "RETARGET-QA " (json/write-str value)))
  (flush))

(defn fixtureless-show []
  (let [effect {:id :wash :version 1 :category :light
                :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                :outputs {:dimmer {:op :param :key :level}}}]
    (control/new-show
     {:show-id :studio-retarget-demo
      :transport {:beat 0.0 :bpm 120.0 :playing? true
                  :meter {:beats-per-bar 4 :bars-per-phrase 4}}
      :registry {:effects {:wash effect}
                 :cues {:wash {:id :wash :name "Wash" :effect-id :wash :version 1}}}
      :rig {:fixtures []}})))

(defn owner-reply! [receipt]
  (deref receipt 6000 {:status :timeout}))

(defn check-accepted! [reply]
  (when-not (= :accepted (:status reply))
    (throw (ex-info "Capture setup command failed" {:reply reply})))
  reply)

(defn await-clock! [runtime ms]
  (let [deadline (+ (System/nanoTime) 6000000000)]
    (loop []
      (when (< (get-in @(:state runtime) [:model :time-ms]) ms)
        (when (< deadline (System/nanoTime))
          (throw (ex-info "Owner did not reach the requested clock" {:ms ms})))
        (Thread/sleep 10)
        (recur)))))

(defn readback [runtime instance-id captures]
  (let [model (:model @(:state runtime))
        studio (show/snapshot runtime)]
    {:beat (get-in studio [:schedule :beat])
     :agent-rate-limits (:agent-rate-limits studio)
     :configured-limit (get-in model [:settings :agent-rate-limits :retargets-per-bar] 2)
     :level (get-in model [:instances instance-id :params :level])
     :fixture-count (count (get-in model [:rig :fixtures]))
     :capture @captures}))

(defn run-owner! [credential-path]
  (let [clock (atom 0)
        captures (atom {:frames 0 :nonempty-packets 0})
        sink {:send! (fn [universes _]
                       (swap! captures (fn [stats]
                                         (cond-> (update stats :frames inc)
                                           (seq universes) (update :nonempty-packets inc)))))
              :close! (fn [])}
        runtime (show/create-runtime {:model (fixtureless-show) :sink sink
                                      :workspace-options nil :serial-effects? true
                                      :credential-path credential-path :recovery false})
        ^ScheduledExecutorService ticks (Executors/newSingleThreadScheduledExecutor)
        tick-error (atom nil)]
    (try
      ;; Tick the actual owner while the browser and the REPL submit commands.
      ;; The transport only advances when the runner moves the logical clock.
      (.scheduleAtFixedRate ticks ^Runnable (fn []
                                             (try (show/tick! runtime @clock)
                                                  (catch Throwable error
                                                    (compare-and-set! tick-error nil error))))
                            0 30 TimeUnit/MILLISECONDS)
      (let [launch (check-accepted!
                    (owner-reply! (show/submit! runtime {:op :cue/launch :cue-id :wash
                                                        :source operator :launch {:mode :persistent}})))
            instance-id (:instance-id launch)
            web (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (emit! {:port (:port web) :instance-id instance-id})
          (doseq [line (line-seq (java.io.BufferedReader. *in*))
                  :let [{:strs [op ms value source command]} (json/read-str line)]]
            (when-let [error @tick-error] (throw error))
            (emit!
             (case op
               "advance" (do (when-not (<= @clock ms)
                               (throw (ex-info "Capture clock cannot move backwards" {:ms ms})))
                             (reset! clock ms)
                             (await-clock! runtime ms)
                             (readback runtime instance-id captures))
               "readback" (readback runtime instance-id captures)
               "repl-limit" (owner-reply! (show/submit! runtime :settings {:scope :agent-rate-limits
                                                                          :source operator
                                                                          :values {:retargets-per-bar value}}))
               "retarget" (select-keys (show/dispatch-tool! runtime "set_parameter"
                                                          {:instance-id instance-id :param :level :value value}
                                                          {:conversation-id source :run-id (str source "-capture")
                                                           :command-id command})
                                       [:status :code :details :command-id])
               (throw (ex-info "Unknown capture command" {:op op})))))
          (finally ((:stop! web)))))
      (finally
        (.shutdownNow ticks)
        (.awaitTermination ticks 2 TimeUnit/SECONDS)
        (show/stop! runtime)
        (shutdown-agents)))))

(run-owner! (first *command-line-args*))

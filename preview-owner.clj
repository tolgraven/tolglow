(require '[clojure.data.json :as json]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(defn run! [directory ready-path]
  (let [runtime (show/start! {:workspace-options nil :workers 1 :defer-recovery? true
                              :recovery {:directory directory
                                         :timeline {:interval-ms 4000 :retain 12}}})
        listener (studio/listen! runtime {:port 0})
        submit! (fn [payload & [actor]]
                  (let [reply (deref (show/submit! runtime :command payload actor) 5000 {})]
                    (assert (= :accepted (:status reply)) (pr-str reply))
                    reply))]
    (try
      (let [ember (:instance-id (submit! {:op :cue/launch :cue-id :ember
                                         :launch {:mode :persistent :params {:level 0.30}}}))
            ice (:instance-id (submit! {:op :cue/launch :cue-id :ice
                                       :launch {:mode :persistent :params {:level 0.25}}}))
            gesture {:instance-id ember :param :level :control-id "level" :gesture-id "first-turn"}
            actor {:operator-id "Preview operator"}]
        (submit! (assoc gesture :op :gesture/begin) actor)
        (submit! (assoc gesture :op :gesture/sample :sequence 1 :value 0.56) actor)
        (submit! (assoc gesture :op :gesture/end :last-sequence 1) actor)
        (submit! {:op :master/set :value 0.32 :source {:adapter :sequencer :session-id "checkpoint-qa"}})
        (show/activate-recovery! runtime)
        (spit ready-path (json/write-str {:origin (str "http://127.0.0.1:" (:port listener))}))
        (let [deadline (+ (System/nanoTime) 12000000000)]
          (loop []
            (when-not (seq (get-in (show/recovery-status runtime) [:timeline :entries]))
              (assert (< (System/nanoTime) deadline) "The first timeline capture did not complete")
              (Thread/sleep 25)
              (recur))))
        (submit! {:op :param/set :instance-id ice :param :level :value 0.78
                  :source {:adapter :sequencer :session-id "checkpoint-qa"}})
        (submit! {:op :master/set :value 0.76 :source {:adapter :sequencer :session-id "checkpoint-qa"}})
        (println "Preview contains the operator turn and autonomous changes.")
        (flush)
        @(promise))
      (finally
        ((:stop! listener))
        (show/stop! runtime)))))

(apply run! *command-line-args*)

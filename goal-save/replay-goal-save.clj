(require '[afterglow.control.model :as model]
         '[clojure.data.json :as json]
         '[clojure.java.shell :as shell]
         '[tolglow.agent-goals :as goals]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])
(let [[mode evidence] *command-line-args*
      model (model/new-show {:show-id :goal-rank-review
                             :transport {:playing? false :beat 0.0 :bpm 120.0}
                             :rig {:fixtures [{:id :preview-dimmer :universe 1 :address 1
                                                :channels {:dimmer 1}}]}})
      runtime (show/start! {:model model :workspace-options nil :recovery false
                            :credential-path (str (System/getProperty "java.io.tmpdir") "/credentials.edn")}
                           (fn [_] {:send! (fn [& _]) :close! (constantly nil)}))]
  (try
    (doseq [[id text] [["opening" "Opening review goal"]
                       ["bridge" "Bridge review goal"]
                       ["finale" "Finale review goal"]]]
      (let [ack (deref (show/submit! runtime :agent-goal {:op :put :goal {:id id :scope :set :text text}
                                                         :source {:adapter :repl :session-id "review"}}) 5000 nil)]
        (assert (= :accepted (:status ack)) (pr-str [id ack]))))
    (let [listener (studio/listen! runtime {:host "127.0.0.1" :port 0})
          origin (str "http://127.0.0.1:" (:port listener))]
      (try
        (let [{:keys [exit out]} (shell/sh "sha256sum" "src/studio/tolglow/studio/agent_goals.cljs"
                                          "src/studio/tolglow/studio/events.cljs"
                                          "resources/studio/js/main.js"
                                          "resources/studio/compute/runtime/transport.js")]
          (assert (zero? exit) "Could not hash production sources and assets")
          (print out)
          (flush))
        (let [browser (-> (ProcessBuilder. ["node" "./replay-goal-save.mjs" origin mode evidence])
                          (.inheritIO)
                          (.start))
              exit (.waitFor browser)]
          (assert (zero? exit) "Browser capture failed")
          (let [bridge (some #(when (= "bridge" (:id %)) %) (goals/active (:model @(:state runtime))))
                expected (if (= "baseline" mode) [2 "Bridge at the first save"] [nil nil])]
            (assert (= expected [(:revision bridge) (:text bridge)]) (pr-str bridge))
            (println mode "final owner Bridge revision" (:revision bridge))))
        (finally ((:stop! listener)))))
    (finally
      (show/stop! runtime)
      (shutdown-agents))))

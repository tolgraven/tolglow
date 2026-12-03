(require '[afterglow.control.model :as model]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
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
        (let [browser (-> (ProcessBuilder. ["node" "./replay-goal-order.mjs" origin mode evidence])
                          (.inheritIO)
                          (.start))
              exit (.waitFor browser)]
          (assert (zero? exit) "Browser capture failed")
          (let [rows (mapv #(select-keys % [:id :order :revision :text]) (goals/active (:model @(:state runtime))))]
            (assert (= ["bridge" "finale" "opening"] (mapv :id rows)) (pr-str rows))
            (spit (io/file evidence "owner.json")
                  (json/write-str {:tolglow (System/getenv "PROOF_REVISION")
                                    :afterglow "b80b3452fd36fa34712bffc4abcf3521f6c6c5ee"
                                    :final-owner-goals rows}))))
        (finally ((:stop! listener)))))
    (finally
      (show/stop! runtime)
      (shutdown-agents))))

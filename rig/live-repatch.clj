(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.rig.pixel-layout :as pixels]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[afterglow.control.model :as control])

(defn layout [id n universe z]
  {:id id :shape :path :color-layout :rgb :universe universe :address 1
   :points [[-2 2 z] [2 2 z]] :pixels n :diffuser-radius-m 0.04})

(defn solid [id color targets]
  {:id id :version 1 :targets targets :outputs {:color {:op :const :value color}}})

(let [[port dir] *command-line-args*
      root (doto (io/file dir) .mkdirs)
      rigs [(layout :A 3 1 0) (layout :B 2 2 1) (layout :C 137 3 2)]
      rig (pixels/materialize {:fixtures [] :pixel-layouts rigs :room {:width 12 :height 6 :depth 10}})
      by-layout (group-by :pixel-layout-id (:fixtures rig))
      red (solid :qa-red [1 0 0] (mapv :id (:A by-layout)))
      blue (solid :qa-blue [0 0 1] (mapv :id (into (:B by-layout) (:C by-layout))))
      model (control/new-show {:show-id :fixture-identity-qa :rig rig
                               :registry {:effects {:qa-red red :qa-blue blue}
                                          :cues {:red {:id :red :effect-id :qa-red :version 1}
                                                 :blue {:id :blue :effect-id :qa-blue :version 1}}}})
      sink {:description {:type :capture} :send! (fn [_ _]) :close! (fn [])}
      runtime (show/start! {:model model :workspace-options nil :recovery false :workers 2}
                          (constantly sink))
      listener (try (studio/listen! runtime {:host "127.0.0.1" :port (Long/parseLong port)})
                    (catch Throwable error (show/stop! runtime) (throw error)))]
  (try
    (doseq [cue [:red :blue]]
      (let [receipt (deref (show/submit! runtime :command {:op :cue/launch :cue-id cue}) 20000 nil)]
        (assert (= :accepted (:status receipt)) (pr-str receipt))))
    (spit (io/file root "ready.json") (json/write-str {:port (:port listener)}))
    (loop []
      (when-not (.exists (io/file root "stop"))
        (Thread/sleep 100)
        (recur)))
    (finally (try ((:stop! listener)) (finally (show/stop! runtime))))))
(shutdown-agents)

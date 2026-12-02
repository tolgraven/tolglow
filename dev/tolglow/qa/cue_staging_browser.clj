(ns tolglow.qa.cue-staging-browser
  "Run the optimized Studio against the preview-only demo show and exercise
  staged cue launches (#477) in headless Chrome. Phase studio stages Ember from
  its cue actions, edits the staged level twice, undoes and redoes one edit and
  launches it. Phase repl checks that a stage opened and edited from the REPL
  appears on the open page, then cancels it there. Phase grid launches a
  stage on the bar and cancels another while its launch waits; phase colour
  sets a staged colour through the shared parameter control. Phase xy checks
  both components from one pointer edit. Phases rapid-now and rapid-grid
  immediately launch after adjusting the pad and colour. Usage:
  lein with-profile +dev run -m tolglow.qa.cue-staging-browser [directory] [port] [phase ...]"
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.show :as show]))

(defn- accepted! [ack what]
  (when-not (= :accepted (:status ack)) (throw (ex-info (str "Could not " what) {:ack ack})))
  ack)

(defn- node! [& args]
  (let [{:keys [exit out err]} (apply shell/sh "node" "dev/studio/cue-staging-browser-qa.mjs" args)]
    (print out) (flush)
    (when-not (zero? exit)
      (binding [*out* *err*] (print err) (flush))
      (throw (ex-info "Staged cue browser check failed" {:phase (last args) :error err})))))

(def ^:private phases ["studio" "grid" "colour" "repl" "xy" "rapid-now" "rapid-grid"])

(defn- browser-model []
  (let [study {:id :qa-aim :version 1 :name "Aim study" :duration {:bars 4}
               :params {:aim {:name "Aim" :type :vector :size 3 :default [2 3 4] :bounds [0 10]
                              :component-schemas (vec (repeat 3 {:type :integer :bounds [0 10]}))}
                        :tint {:name "Tint" :type :color :default [1.0 0.0 0.0]}}
               :outputs {:color (demo/param :tint) :dimmer (demo/constant 0.5)}}]
    (reduce (fn [model [id label cell]]
              (-> model
                  (assoc-in [:registry :cues id] {:id id :version 1 :name label :effect-id :qa-aim})
                  (assoc-in [:pages :main :cells cell] id)))
            (assoc-in (demo/model) [:registry :effects :qa-aim] study)
            [[:qa-xy "Pad study" [4 1]] [:qa-now "Immediate study" [5 1]] [:qa-grid "Grid study" [6 1]]])))

(defn -main [& [directory port & selected]]
  (when-not (every? (set phases) selected)
    (throw (ex-info "Unknown staged cue browser phase" {:selected selected :phases phases})))
  (let [port (Long/parseLong (or port "19920"))
        host (app/start! {:init {:components [:show] :modules [:web-server]}
                          :show {:model (browser-model) :workspace-options nil :recovery false}
                          :web-server {:host "127.0.0.1" :port port}})
        origin (str "http://127.0.0.1:" port)
        directory (or directory "target/cue-staging-browser")
        operator {:operator-id "repl/cue-staging-qa"}
        repl! (fn [command & [authority]]
                (accepted! @(show/submit! host :command (merge {:source {:adapter :repl :session-id "qa"}} command)
                                          authority)
                           (pr-str command)))]
    (try
      (.mkdirs (io/file directory))
      (doseq [phase (or (seq selected) phases)]
        (case phase
          "colour" (do (accepted! @(show/submit! host :definition
                                                {:kind :effects
                                                 :definition {:id :tint :version 1 :name "Tint" :duration {:bars 2}
                                                              :params {:tint {:type :color :default [1.0 0.0 0.0]}
                                                                       :level {:type :number :default 0.8 :bounds [0.0 1.0]}}
                                                              :outputs {:color (demo/param :tint) :dimmer (demo/param :level)}}})
                                  "publish the tint effect")
                       (repl! {:op :cue/put :cue {:id :tint :name "Tint" :effect-id :tint}})
                       (repl! {:op :cue-stage/open :cue-id :tint :stage-id "tint"}))
          "repl" (do (repl! {:op :cue-stage/open :cue-id :ice :stage-id "from-repl"})
                     (repl! {:op :cue-stage/edit :stage-id "from-repl" :param :level :value 0.42} operator)
                     (println "REPL staged:" (mapv (juxt :stage-id :status :params) (show/staged-cues host))))
          nil)
        (node! origin directory phase)
        (case phase
          "studio" (let [instances (vals (:instances (:model @(:state host))))]
                     (println "After the Studio launch:" (mapv (juxt :cue-id (comp :level :params)) instances)
                              "history" (mapv (juxt :id :parameter :after :stage-id :cue-id)
                                              (:nodes (show/operator-history host)))))
          "repl" (let [instances (vals (:instances (:model @(:state host))))]
                   (println "After the Studio cancel: stages" (count (show/staged-cues host))
                            "instances" (mapv :cue-id instances)
                            "history" (mapv (juxt :id :stage-id) (:nodes (show/operator-history host))))
                   (when (or (seq (show/staged-cues host)) (some #(= :ice (:cue-id %)) instances))
                     (throw (ex-info "The Studio cancel left a stage or launched a cue" {}))))
          nil))
      (finally (app/stop! host) (shutdown-agents)))))

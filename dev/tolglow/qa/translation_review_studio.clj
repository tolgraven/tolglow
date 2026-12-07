(ns tolglow.qa.translation-review-studio
  "Captured-output show for the translation review browser check (#889).
  The reference pars-and-strip rig with the translate test's cues, one cue
  running, lighting packets in an in-memory capture sink. Only the loopback
  web server is opened.

  $W/bin/repl run tolglow.qa.translation-review-studio <port> <work-dir>

  Writes state.json with the captured packet count and the last packet's
  hash at \"ready\" and whenever a file named `sample` appears (the host
  removes it), and stops when `stop` appears."
  (:require [clojure.data.json :as json]
            [tolglow.registry :as registry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles]
            [tolglow.show :as show])
  (:import [java.io File]))

(def ^:private wave
  {:id :wave :version 1
   :params {:level {:type :number :default 0.8 :bounds [0.0 1.0]}}
   :outputs {:dimmer {:op :param :key :level} :color [1.0 0.5 0.2]}})

(defn model
  "The pars-and-strip reference show with a role cue, a cue on two named pars
  and a cue on the back pixel strip, a role the movers-pars rig lacks."
  []
  (-> (reference/model :pars-strip)
      (update :registry registry/publish :effects wave)
      (update :registry registry/publish :cues {:id :wave :effect-id :wave :selector (roles/selector :front.wash)})
      (update :registry registry/publish :cues {:id :pair :effect-id :wave
                                                :selector {:fixture-ids [:front-par-2 :front-par-3]}})
      (update :registry registry/publish :cues {:id :strip :effect-id :wave :selector {:group-id :back.pixel}})))

(defn -main [& [port work-dir]]
  (let [directory (doto (File. (str work-dir)) (.mkdirs))
        packets (atom {:count 0 :hash nil})
        runtime (show/start! {:model (model) :workspace-options nil :recovery false}
                             (constantly {:send! (fn [universes _]
                                                   (swap! packets #(-> % (update :count inc)
                                                                       (assoc :hash (hash (update-vals universes vec))))))
                                          :description {:type :capture}}))
        web ((requiring-resolve 'tolglow.studio/listen!) runtime {:host "127.0.0.1" :port (Long/parseLong (str port))})
        state! (fn [step] (spit (File. directory "state.json") (json/write-str (assoc @packets :step step)))
                 (println "translation-review-qa" step) (flush))]
    (try
      (deref (show/submit! runtime {:op :cue/launch :cue-id :wave :launch {:mode :persistent}
                                    :source {:adapter :repl :session-id "qa-operator"}})
             5000 nil)
      (Thread/sleep 300)
      (state! "ready")
      (loop [n 0]
        (cond
          (.exists (File. directory "stop")) (state! "stopping")
          (.exists (File. directory "sample")) (do (.delete (File. directory "sample")) (state! (str "sample-" n)) (recur (inc n)))
          :else (do (Thread/sleep 50) (recur n))))
      (finally
        ((:stop! web))
        (show/stop! runtime)
        (shutdown-agents)))))

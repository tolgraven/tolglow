(ns tolglow.qa.studio-browser
  "Exercise Studio against a disposable Ring host with its own credential store."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.show :as show])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def scenarios {"agent-observation" "dev/studio/agent-observation-browser-qa.mjs"
                "assistant-layout" "dev/studio/assistant-layout-qa.mjs"
                "audience-zones" "dev/studio/audience-zones-qa.mjs"
                "dmx-channel-map" "dev/studio/dmx-channel-map-qa.mjs"
                "event-feed-layout" "dev/studio/event-feed-layout-qa.mjs"
                "keyframe-ceilings" "dev/studio/keyframe-browser-qa.mjs"
                "reactive-effect-authoring" "dev/studio/reactive-effect-authoring-qa.mjs"
                "registry-editor-layout" "dev/studio/registry-editor-layout-qa.mjs"
                "room-light-budget" "dev/studio/room-light-budget-qa.mjs"
                "room-readouts" "dev/studio/room-readout-qa.mjs"})

(defn wide-demo
  "The demo show with `n` heads in two rows, enough to exceed every full-light budget."
  [n]
  (assoc-in (demo/model) [:rig :fixtures]
            (mapv (fn [i]
                    (-> (nth (demo/fixtures) (mod i 8))
                        (assoc :id (keyword (str "head-" (inc i))) :name (str "Beam " (inc i))
                               :position [(- (* (mod i 10) 1.1) 4.95) 3.5 (if (< i 10) -1.5 1.0)]
                               :address (inc (* i 12)))))
                  (range n))))

(defn- post-forecast-example! [host directory]
  (let [receipt (deref (show/submit! host {:op :schedule/post :source {:adapter :agent :session-id "browser-qa"}
                                          :events [{:id "forecast-wash" :op :cue/launch :cue-id :forecast-preview :at {:beat 200.5}}
                                                   {:id "forecast-sweep" :op :cue/launch :cue-id :sweep :at {:beat 200.5}}]})
                        5000 {:status :pending})]
    (when-not (= :accepted (:status receipt))
      (throw (ex-info "Could not commit the forecast example" {:receipt receipt})))
    (spit (io/file directory "schedule-receipt.edn") (pr-str receipt))
    (spit (io/file directory "repl-launch-forecast.edn") (pr-str (show/launch-forecast host)))))

(defn dmx-channel-demo
  "The demo heads plus a 7-colour wash with a reserved footprint channel and a
  hue/gobo/fan fixture, so one universe shows every channel kind."
  []
  (update-in (demo/model) [:rig :fixtures] into
             [{:id :wash-7 :name "Wash 7ch" :position [0 3.5 1] :universe 1 :address 101 :footprint 8
               :channels {:red 1 :green 2 :blue 3 :white 4 :amber 5 :uv 6 :dimmer 7}}
              {:id :hue-gobo :name "Hue gobo" :position [1 3.5 1] :universe 1 :address 112
               :channels {:hue 1 :saturation 2 :dimmer 3 :gobo 4 :fan 5}}]))

(def scenario-options
  {"dmx-channel-map" (fn [] {:model (dmx-channel-demo)})
   "room-light-budget" (fn [] {:model (wide-demo 20)})
   "agent-observation" (fn [] {:prepare! post-forecast-example!
                               :model (-> (demo/model)
                                          (assoc-in [:registry :effects :forecast-dimmer]
                                                    {:id :forecast-dimmer :version 1 :targets [:head-1]
                                                     :outputs {:dimmer {:op :const :value 0.5}}})
                                          (assoc-in [:registry :cues :forecast-preview]
                                                    {:id :forecast-preview :version 1 :effect-id :forecast-dimmer}))})})

(defn run-browser! [script output {:keys [prepare!] :as show-options}]
  (let [directory (io/file output)
        store (Files/createTempDirectory "tolglow-browser-qa" (make-array FileAttribute 0))]
    (try
      (let [host (app/start! {:init {:components [:show] :modules [:web-server]}
                              :show (merge {:model (demo/model) :workspace-options nil :recovery false} (dissoc show-options :prepare!)
                                           {:credential-path (str (.resolve store "credentials.edn"))})
                              ;; TOLGLOW_QA_PORT pins a port, e.g. from a lane's block; 0 picks a free one.
                              :web-server {:host "127.0.0.1" :port (parse-long (or (System/getenv "TOLGLOW_QA_PORT") "0"))}})]
        (try
          (.mkdirs directory)
          (when prepare! (prepare! host directory))
          (let [origin (str "http://127.0.0.1:" (get-in host [:application :modules :web-server :port]))
                {:keys [exit out err]} (shell/sh "node" script origin (str directory))]
            (print out) (flush)
            (when-not (zero? exit)
              (binding [*out* *err*] (print err) (flush))
              (throw (ex-info "Studio browser check failed" {:script script :error err}))))
          (finally (app/stop! host))))
      (finally
        (doseq [file (reverse (file-seq (.toFile store)))] (io/delete-file file))
        (shutdown-agents)))))

(defn -main [scenario & [output]]
  (if-let [script (scenarios scenario)]
    (run-browser! script (or output (str "target/" scenario)) (if-let [options (scenario-options scenario)] (options) {}))
    (throw (ex-info "Unknown browser scenario" {:scenario scenario}))))

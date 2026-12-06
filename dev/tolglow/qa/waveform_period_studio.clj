(ns tolglow.qa.waveform-period-studio
  "Preview-only fixture for the production Studio waveform period check."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.show :as show]))

(defn- accepted! [reply]
  (let [receipt (deref reply 10000 nil)]
    (when-not (= :accepted (:status receipt))
      (throw (ex-info "QA setup command failed" {:receipt receipt})))
    receipt))

(defn -main [& [directory]]
  (let [directory (io/file (or directory "target/waveform-period-qa"))
        host (app/start! {:init {:components [:show] :modules [:web-server]}
                          :show {:model (demo/model) :workspace-options nil :recovery false}
                          :web-server {:host "127.0.0.1" :port 0}})]
    (try
      (.mkdirs directory)
      (let [launch (accepted! (show/submit! host :command {:op :cue/launch :cue-id :breathe
                                                           :launch {:mode :persistent}}))
            id (:instance-id launch)
            origin (str "http://127.0.0.1:" (get-in host [:application :modules :web-server :port]))
            change (io/file directory "change-period-from-repl")
            binding {:type :lfo :waveform :sine :period {:bars 1}
                     :phase-reference :launch :from 0.1 :to 0.9}
            replacement {:type :lfo :waveform :triangle :period {:bars 2}
                         :phase-reference :transport :phase 0.25 :from 0.3 :to 0.7}
            target {:instance-id id :param :level}
            bind! #(accepted! (show/submit! host :modulation-bind (assoc target :binding %)))]
        (io/delete-file change true)
        (bind! binding)
        (let [repl (future (loop []
                             (when (.exists change)
                               (let [operation (slurp change)]
                                 (io/delete-file change)
                                 (case operation
                                   "period" (bind! (assoc binding :period {:bars 2}))
                                   "replace" (bind! replacement)
                                   "detach" (accepted! (show/submit! host :modulation-unbind target)))))
                             (Thread/sleep 50)
                             (recur)))]
          (try
            (let [{:keys [exit out err]} (shell/sh "node" "dev/studio/waveform-period-picker-qa.mjs"
                                                 origin id (str directory))]
              (print out)
              (flush)
              (when-not (zero? exit)
                (throw (ex-info "Studio waveform period browser check failed" {:exit exit :stderr err}))))
            (finally (future-cancel repl))))
        (let [{:keys [instances]} (show/snapshot host)
              instance (some #(when (= id (:id %)) %) instances)
              period (get-in instance [:parameter-sources :level :sources 0 :binding :period])]
          (when-not (= {:beats 16} period)
            (throw (ex-info "REPL projection did not retain the Studio edit" {:period period})))
          (println "REPL projection confirmed" (pr-str period))))
      (finally (app/stop! host) (shutdown-agents)))))

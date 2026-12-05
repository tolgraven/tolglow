(require '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show])

(def named-cues
  [[:north-wash "North wash"] [:back-light "Back light"] [:beam-sweep "Beam sweep"]
   [:low-fill "Low fill"] [:edge-light "Edge light"]])

(def due-beat 240.5)

(defn preview-model []
  (reduce (fn [model [index [cue-id title]]]
            (-> model
                (assoc-in [:registry :effects cue-id]
                          {:id cue-id :name title :version 1
                           :targets [(keyword (str "head-" (inc index)))]
                           :outputs {:dimmer (demo/constant 0.5)}})
                (assoc-in [:registry :cues cue-id]
                          {:id cue-id :name title :version 1 :effect-id cue-id})))
          (demo/model) (map-indexed vector named-cues)))

(defn print-edn! [file data]
  (spit file (with-out-str (pprint/pprint data))))

(defn post-cues! [runtime output]
  (let [limit ((requiring-resolve 'tolglow.show/agent-launch-limit) runtime)
        _ (assert (= 3 limit) (str "Studio REPL must commit the cap before posting cues. Read " limit))
        receipt (show/dispatch-tool! runtime "schedule_events"
                    {:events (mapv (fn [[cue-id title]]
                                    {:id (name cue-id) :label title :op :cue/launch
                                     :cue-id cue-id :at {:beat due-beat}}) named-cues)}
                    {:conversation-id "capture-agent" :run-id "capture-run"
                     :command-id "730fedfd-57dc-44b8-a797-47cb3483406c"})
        schedule (show/schedule runtime)]
    (print-edn! (io/file output "agent-owner-receipt.edn") receipt)
    (print-edn! (io/file output "repl-schedule.edn")
                {:agent-launches-per-beat limit
                 :upcoming (mapv #(select-keys % [:event-id :label :op :due-beat]) (:upcoming schedule))
                 :recent (mapv #(select-keys % [:event-id :status :reason :stage :due-beat :code]) (:recent schedule))
                 :forecast (show/launch-forecast runtime)})
    (assert (= :accepted (:status receipt)) receipt)
    (assert (= #{"north-wash" "back-light" "beam-sweep"} (set (map :event-id (:upcoming schedule)))) schedule)
    (assert (= #{["low-fill" :rejected :over-budget] ["edge-light" :rejected :over-budget]}
               (set (map (juxt :event-id :status :reason) (:recent schedule)))) schedule)
    (assert (= [3] (mapv :launch-count (:beats (show/launch-forecast runtime)))))
    (spit (io/file output "posted.ready") "ready\n")))

(defn capture! [script output mode]
  (when-let [ready (System/getenv "TOLGLOW_QA_STUDIO_ASSETS_READY")]
    (let [requested (io/file ready)]
      (loop [remaining 1200]
        (when-not (.isFile requested)
          (when (zero? remaining) (throw (ex-info "Studio production assets never arrived" {})))
          (Thread/sleep 500)
          (recur (dec remaining))))))
  (.mkdirs (io/file output))
  (let [store (java.nio.file.Files/createTempDirectory "tolglow-studio-budget" (make-array java.nio.file.attribute.FileAttribute 0))
        runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                             :show {:model (preview-model) :recovery false :workspace-options nil
                                    :credential-path (str (.resolve store "credentials.edn"))}
                             :web-server {:host "127.0.0.1" :port 0}})
        origin (str "http://127.0.0.1:" (get-in runtime [:application :modules :web-server :port]))
        process (-> (ProcessBuilder. ^java.util.List ["node" script origin output mode])
                    (.inheritIO) (.start))]
    (try
      (when-not (= "baseline" mode)
        (let [deadline (+ (System/nanoTime) 60000000000)
              configured (io/file output "configured.ready")]
          (loop []
            (cond
              (.isFile configured) (post-cues! runtime output)
              (not (.isAlive process)) (throw (ex-info "Chromium exited before configuring a cap" {:status (.exitValue process)}))
              (< (System/nanoTime) deadline) (do (Thread/sleep 50) (recur))
              :else (throw (ex-info "Chromium never configured a cap" {}))))))
      (when-not (and (.waitFor process 60 java.util.concurrent.TimeUnit/SECONDS)
                     (zero? (.exitValue process)))
        (throw (ex-info "Studio browser capture failed" {})))
      (finally
        (when (.isAlive process) (.destroyForcibly process))
        (app/stop! runtime)
        (doseq [file (reverse (file-seq (.toFile store)))] (io/delete-file file))
        (shutdown-agents)))))

(let [[script output mode] *command-line-args*]
  (capture! script output mode))

(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.audio.stem-routes :as stem-routes]
         '[tolglow.demo :as demo]
         '[tolglow.event-subscribers :as subscribers]
         '[tolglow.persistence :as persistence]
         '[tolglow.qa.audio-lfo-studio :as audio-qa]
         '[tolglow.show :as show]
         '[tolglow.stems :as stems]
         '[tolglow.studio :as studio])

(import '[java.nio.file Files StandardCopyOption])

(def shared-id :routing/stem-kick)
(def flash-id :routing/parallel-flash)
(def ember (assoc-in (stem-routes/onset-subscriber :kick :ember {:id shared-id :grid {:beats 1/4}})
                      [:actions 0 :launch] {:mode :one-shot}))
(def ice (stem-routes/onset-subscriber :kick :ice {:id shared-id :grid {:beats 1/2}}))
(def flash (stem-routes/onset-subscriber :kick :flash {:id flash-id}))

(defn model [id onset]
  (-> (demo/model)
      (assoc :show-id id)
      (update :transport merge {:bpm 120.0 :playing? false})
      (subscribers/configure {:op :save :subscriber onset})
      (subscribers/configure {:op :save :subscriber flash})))

(defn authority [runtime]
  {:runtime-id (:id runtime)
   :expected-epoch (get-in @(:state runtime) [:model :epoch])})

(defn submit! [runtime operation args]
  (let [receipt (deref (show/submit! runtime operation (merge (authority runtime) args))
                       8000 {:status :pending})]
    (when-not (= :accepted (:status receipt))
      (throw (ex-info "Fixture owner request was refused" {:receipt receipt :operation operation})))
    receipt))

(defn start-audio! [runtime]
  (stems/start! runtime {:default? true :sample-rate 48000 :channels 1 :block-frames 480}
                [{:id :kick :channel 1 :preset :kick}])
  (let [deadline (+ (System/nanoTime) 5000000000)]
    (loop []
      (let [status (show/audio-action! runtime :status {})]
        (cond
          (= :running (:state status)) status
          (or (not= :starting (:state status)) (> (System/nanoTime) deadline))
          (throw (ex-info "Synthetic stem source did not start" {:audio status}))
          :else (do (Thread/sleep 25) (recur)))))))

(defn publish! [directory filename value]
  (let [temporary (io/file directory (str filename ".tmp"))
        target (io/file directory filename)]
    (spit temporary value)
    (Files/move (.toPath temporary) (.toPath target)
                (into-array java.nio.file.CopyOption [StandardCopyOption/REPLACE_EXISTING
                                                       StandardCopyOption/ATOMIC_MOVE]))))

(defn receipt [runtime packets]
  (let [current (:model @(:state runtime))
        rows (get-in current [:event-subscribers :subscribers])
        audio (show/audio-action! runtime :status {})]
    {:show (str (:show-id current))
     :epoch (:epoch current)
     :packets @packets
     :audio {:state (:state audio) :stems (mapv :id (get-in audio [:config :stems]))}
     :routes (into {} (map (fn [row]
                             [(subs (str (:id row)) 1)
                              (some-> row (get-in [:actions 0 :select :ids 0]) name)]))
                   rows)}))

(let [directory (first *command-line-args*)
      file #(io/file directory %)
      runtime-ref (atom nil)
      packets (atom 0)
      passage (double-array (map #(* 0.20 (Math/sin (/ (* 2.0 Math/PI 180.0 %) 48000.0)))
                                 (range 48000)))
      paced (audio-qa/paced-source #(#'audio-qa/show-time @runtime-ref)
                                   #(get-in @(:state @runtime-ref) [:model :transport])
                                   passage 120.0 (constantly false))
      source #(update (paced %) :started-at-ms (fn [origin] (max 0.0 (- origin 150.0))))
      memory-sink (fn [_] {:description {:type :memory}
                           :send! (fn [_ _] (swap! packets inc))
                           :close! (fn [])})
      runtime (show/start! {:workspace-options nil :recovery false
                            :model (model "show-a" ember)
                            :audio-options {:open-source! source}}
                           memory-sink)
      server (studio/listen! runtime {:host "127.0.0.1" :port 0})]
  (reset! runtime-ref runtime)
  (try
    (start-audio! runtime)
    (publish! directory "port" (str (:port server)))
    (let [commands {"edit-ice" #(submit! runtime :event-subscriber
                                         {:op :save :subscriber ice :expected-subscriber ember})
                    "reset-ember" #(submit! runtime :event-subscriber
                                            {:op :save :subscriber ember :expected-subscriber ice})
                    "import-show-b" #(submit! runtime :import
                                               {:source (persistence/write-string (model "show-b" ice))})
                    "restart-audio" #(do (stems/stop! runtime) (start-audio! runtime))}]
      (while (not (.exists (file "stop")))
        (doseq [[name action] commands
                :let [reply (str name ".json")]
                :when (and (.exists (file name)) (not (.exists (file reply))))]
          (action)
          (publish! directory reply (json/write-str (receipt runtime packets))))
        (Thread/sleep 20)))
    (finally ((:stop! server)) (show/stop! runtime) (shutdown-agents))))

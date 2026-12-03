(require '[afterglow.control.codecs.push-2 :as push-2-codec]
         '[clojure.data.json :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show])
(import '[java.nio.file Files StandardCopyOption])

(defn- capture-transport [receiver]
  {:open! (fn [receive!] (reset! receiver receive!) :capture)
   :send! (fn [_ _])
   :close! (fn [_])})

(defn attach-timeline-zoom-fixtures! [runtime]
  (let [two (atom nil)
        three (atom nil)]
    (show/connect-device! runtime :push-2
      {:session-id "timeline-qa-push-2" :schedule! nil :history-button false
       :midi (capture-transport two)})
    (show/connect-device! runtime :push-3
      {:session-id "timeline-qa-push-3" :schedule! nil :user-mode? true
       :expression-mode :poly-aftertouch
       ;; A synthetic user layout, kept explicit to exercise capture decoding.
       :layout {:encoders {:tempo {:channel 2 :controller 14}}}
       :transport (capture-transport three)})
    (doseq [index (range 128)]
      (@two (assoc (push-2-codec/palette-write 0 index [0 0 0 0]) 6 4)))
    {:push-2 {:receive! @two :status 0xb0}
     :push-3 {:receive! @three :status 0xb2}}))

(defn- receipt! [folder name value]
  (let [scratch (.toPath (io/file folder (str name ".writing")))
        target (.toPath (io/file folder name))]
    (spit (.toFile scratch) (json/write-str value))
    (Files/move scratch target (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE]))))

(let [[control-dir] *command-line-args*
      folder (io/file control-dir)
      _ (.mkdirs folder)
      runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                           :show {:model (demo/model) :workspace-options nil :recovery false}
                           :web-server {:host "127.0.0.1" :port 0}})]
  (try
    (let [devices (attach-timeline-zoom-fixtures! runtime)
          port (get-in runtime [:application :modules :web-server :port])
          request #(:request (show/timeline runtime))]
      (receipt! folder "ready.json" {:port port :request (request) :output "preview"})
      (println "timeline-push-qa ready" port)
      (flush)
      (while (not (.exists (io/file folder "stop")))
        (doseq [command (sort-by #(.getName %) (.listFiles folder))
                :let [name (.getName command)]
                :when (re-matches #"turn-[0-9]+\.edn" name)
                :let [receipt-name (str/replace name #"\.edn$" ".json")]
                :when (not (.exists (io/file folder receipt-name)))]
          (let [result (try
                         (let [{:keys [device steps]} (edn/read-string (slurp command))
                               {:keys [receive! status]} (get devices device)]
                           (when-not (and receive! (integer? steps) (<= -64 steps 63))
                             (throw (ex-info "Expected a fixture device and a signed MIDI detent count" {:source name})))
                           (let [before (request)
                                 packet [status 14 (if (neg? steps) (+ 128 steps) steps)]]
                             (receive! packet)
                             {:device device :packet packet :before before :request (request)}))
                         (catch Exception e {:error (ex-message e)}))]
            (receipt! folder receipt-name result)))
        (Thread/sleep 25)))
    (finally
      (app/stop! runtime)
      (shutdown-agents))))

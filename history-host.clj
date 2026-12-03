(require '[afterglow.control.codecs.push-2 :as codec]
         '[afterglow.control.devices.session :as device]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[clojure.java.shell :as shell]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])
(import '[com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
        '[java.net InetSocketAddress]
        '[java.nio.charset StandardCharsets]
        '[java.nio.file Files]
        '[java.nio.file.attribute FileAttribute])

(defn qa-model []
  (reduce
   (fn [model [cue fixture]]
     (-> model
         (assoc-in [:registry :effects cue :targets] [fixture])
         (assoc-in [:registry :effects cue :params :level :default] 0.5)
         (assoc-in [:registry :effects cue :envelope :attack] {:beats 0})
         (assoc-in [:registry :cues cue :duration] {:bars 64})))
   (demo/model) [[:ember :head-1] [:ice :head-2]]))

(defn capture! [output universes frame]
  (when-let [^bytes values (get universes 1)]
    (let [dimmers (mapv #(bit-and 255 (aget values %)) [0 12])]
      (swap! output
             (fn [{:keys [packets changes]}]
               (let [packets (inc packets)]
                 {:packets packets
                  :changes (cond-> changes
                             (not= dimmers (:dimmers (peek changes)))
                             (conj {:packet packets :frame frame :dimmers dimmers}))}))))))

(defn trace [runtime output]
  (let [snapshot (show/snapshot runtime)
        history (show/operator-history runtime)
        [ember ice] (map (fn [cue] (some #(when (= cue (:cue-id %)) (get-in % [:params :level])) (:instances snapshot)))
                         [:ember :ice])]
    {:cursor (:current-id history)
     :identity (:identity history)
     :position (:position history)
     :retention (:retention history)
     :nodes (:nodes history)
     :levels [ember ice]
     :instances (mapv #(select-keys % [:id :cue-id :phase :params]) (:instances snapshot))
     :emitted (mapv #(first (get-in snapshot [:output :values % :emitted-color])) [:head-1 :head-2])
     :output @output}))

(defn handle [f]
  (reify HttpHandler
    (handle [_ exchange]
      (let [^HttpExchange exchange exchange
            [status value] (try
                             [200 (f (.getPath (.getRequestURI exchange)))]
                             (catch Throwable error
                               (binding [*out* *err*] (println (ex-message error) (ex-data error)))
                               [500 {:error (ex-message error) :data (ex-data error)}]))
            bytes (.getBytes (json/write-str value) StandardCharsets/UTF_8)]
        (.set (.getResponseHeaders exchange) "Content-Type" "application/json")
        (.sendResponseHeaders exchange status (alength bytes))
        (with-open [body (.getResponseBody exchange)] (.write body bytes))))))

(let [store (.toFile (Files/createTempDirectory "tolglow-510-history-qa" (make-array FileAttribute 0)))
      [browser-script artifact frames] *command-line-args*
      saved (io/file store "branch-show.transit")
      output (atom {:packets 0 :changes []})
      input (atom nil)
      outstanding-led-queries (atom 0)
      led-replies (atom 0)
      led-query (codec/sysex 0 [9])
      led-ack (codec/sysex 0 [9 100])
      send! (fn [bytes]
              (@input bytes)
              (loop [remaining 16]
                (when (pos? @outstanding-led-queries)
                  (when (zero? remaining)
                    (throw (ex-info "Push requested too many consecutive LED acknowledgements" {})))
                  (swap! outstanding-led-queries dec)
                  (swap! led-replies inc)
                  (@input led-ack)
                  (recur (dec remaining)))))
      host (show/start! {:model (qa-model) :workers 1 :workspace-options nil
                         :recovery false :credential-path (str (io/file store "credentials.edn"))}
                        (constantly {:description {:type :capture}
                                     :send! #(capture! output %1 %2)
                                     :close! (fn [])}))]
  (try
    (let [studio (studio/listen! host {:host "127.0.0.1" :port 0})
          control (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
      (try
        (let [push (show/connect-device! host :push-2
                                        {:session-id "history-qa-capture" :operator-gestures? true
                                         :schedule! nil :feedback-source nil
                                         :midi {:open! #(do (reset! input %) :capture)
                                                :send! (fn [_ messages]
                                                         (doseq [message messages :when (= led-query message)]
                                                           (swap! outstanding-led-queries inc)))
                                                :close! (fn [_])}})
              pad! (fn [x y]
                     (let [note (codec/pad-note x y)]
                       (send! [0x90 note 127])
                       (send! [0x80 note 0]))
                     (let [{:keys [local errors]} (device/snapshot push)]
                       (when-not (and (:selected-instance local) (empty? errors))
                         (throw (ex-info "Push pad failed" {:errors errors})))))
              samples! (fn [values]
                         (doseq [value values]
                           (Thread/sleep 26)
                           (send! [0xb0 71 value])))
              touch! #(send! [0x90 0 127])
              release! #(send! [0x80 0 0])
              device-state! #(let [{:keys [status failure errors local last-ack]} (device/snapshot push)]
                               {:status status :failure failure :errors errors :led-replies @led-replies
                                :ack (select-keys last-ack [:status :code :message :history-cursor :discarded])
                                :local (select-keys local [:selected-instance :encoder-gestures :encoder-releases :touches])})
              turn! (fn [values]
                      (touch!)
                      (let [touched (device-state!)]
                        (samples! values)
                        (let [sampled (device-state!)]
                          (release!)
                          {:touched touched :sampled sampled :released (device-state!)})))
              state! #(trace host output)
              external! (fn [cue value]
                          (let [id (some #(when (= cue (:cue-id %)) (:id %)) (:instances (show/snapshot host)))
                                command {:op :param/set :instance-id id :param :level :value value
                                         :source {:origin :auto} :operator-id "studio/forged"}
                                ack (deref (show/submit! host :command command) 5000 ::timeout)]
                            (when-not (= :accepted (:status ack))
                              (throw (ex-info "Unattended test edit was refused" {:cue cue :ack ack})))
                            (assoc (state!) :ack (select-keys ack [:status :revision]))))]
          (doseq [index (range 128)]
            (send! (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
          (.createContext
           control "/"
           (handle
            (fn [path]
              (case path
                "/state" (state!)
                "/launch-ember" (do (pad! 0 0) (state!))
                "/first-detents" (do (touch!) (samples! (repeat 5 5)) (state!))
                "/release" (do (release!) (state!))
                "/second-turn" (let [gesture (turn! (repeat 4 10))] (assoc (state!) :device gesture))
                "/fork-turn" (let [gesture (turn! (repeat 4 119))] (assoc (state!) :device gesture))
                "/ice-turn" (do (pad! 4 0) (let [gesture (turn! (repeat 4 8))] (assoc (state!) :device gesture)))
                "/auto-ice" (external! :ice 0.23)
                "/auto-ember" (external! :ember 0.44)
                "/save" (do (show/save-show! host (str saved)) (state!))
                "/restore" (let [ack (deref (show/load-show! host (str saved)) 8000 ::timeout)]
                             (when-not (= :accepted (:status ack))
                               (throw (ex-info "Saved history restore was refused" {:ack ack})))
                             (assoc (state!) :restore (select-keys ack [:status :revision :epoch])))
                "/device" (device-state!)
                (throw (ex-info "Unknown QA action" {:path path}))))))
          (.start control)
          (let [origin (str "http://127.0.0.1:" (:port studio))
                test-origin (str "http://127.0.0.1:" (.getPort (.getAddress control)))
                {:keys [exit out err]} (shell/sh "node" browser-script origin test-origin artifact frames)]
            (print out err) (flush)
            (when-not (zero? exit)
              (throw (ex-info "Integrated Chrome check failed" {:exit exit})))))
        (finally
          (.stop control 0)
          ((:stop! studio)))))
    (finally
      (show/stop! host)
      (doseq [file (reverse (file-seq store))] (io/delete-file file))
      (shutdown-agents))))

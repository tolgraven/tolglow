(require '[afterglow.control.model :as control]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.application :as app]
         '[tolglow.integrations.fake-live :as fake]
         '[tolglow.integrations.live-connection :as live]
         '[tolglow.integrations.phrase-clip :as phrase-clip]
         '[tolglow.show :as show])
(import '[java.nio.file Files StandardCopyOption])

(def fixture-model
  (control/new-show
   {:show-id :capture-live-rehearsal
    :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:red-wash {:id :red-wash :version 1 :targets [:left] :outputs {:dimmer 0.25}}
                         :blue-wash {:id :blue-wash :version 1 :targets [:right] :outputs {:dimmer 0.75}}}
               :cues {:red {:id :red :version 1 :name "Red" :effect-id :red-wash}
                      :blue {:id :blue :version 1 :name "Blue" :effect-id :blue-wash}}}
    :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}
                     {:id :right :universe 1 :address 2 :channels {:dimmer 1}}]}}))

(defn bridge-factory [live-set operations]
  (fn [_]
    (let [inner (fake/transport live-set {:json? true})]
      {:open! (fn [_] :bridge)
       :close! (fn [_])
       :request! (fn [handle id op payload]
                   (if (contains? live/operations op)
                     (do (swap! operations conj (name op))
                         ((:request! inner) handle id op payload))
                     {:id id :status :executed :result {}}))})))

(defn publish! [directory filename content]
  (let [temporary (io/file directory (str filename ".tmp"))
        target (io/file directory filename)]
    (spit temporary content)
    (Files/move (.toPath temporary) (.toPath target)
                (into-array java.nio.file.CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                      StandardCopyOption/REPLACE_EXISTING]))))

(defn publish-json! [directory filename data]
  (publish! directory filename (json/write-str data)))

(defn note-values [{:keys [pitch start duration velocity]}]
  [pitch (double start) (double duration) velocity])

(defn bridge-receipt [live-set operations]
  (let [{:keys [selected tracks]} @live-set]
    {:operations @operations :selected selected
     :clips (vec (for [{:keys [track-id name slots]} tracks
                       [slot {:keys [clip-id clip] clip-name :name}] (sort-by key slots)]
                   {:trackId track-id :trackName name :slot slot :id clip-id :name clip-name
                    :notes (mapv note-values (:notes clip))}))}))

(defn beat [runtime]
  (get-in @(:state runtime) [:model :transport :beat]))

(defn- stopped? [directory]
  (.exists (io/file directory "stop")))

(defn await-beat! [runtime directory target]
  (let [deadline (+ (System/nanoTime) 12000000000)]
    (loop []
      (when (stopped? directory)
        (throw (ex-info "Stopped during fixture preparation" {})))
      (when (< (beat runtime) target)
        (when (> (System/nanoTime) deadline)
          (throw (ex-info "Fixture transport did not reach target beat" {:target target :actual (beat runtime)})))
        (Thread/sleep 20)
        (recur)))))

(defn submit! [runtime payload]
  (let [source {:adapter :repl :session-id "combined-capture-browser-fixture"}
        ack (deref (show/submit! runtime (assoc payload :source source)) 5000 ::timeout)]
    (when-not (= :accepted (:status ack))
      (throw (ex-info "Fixture command was refused" {:payload payload :ack ack})))
    ack))

(defn record! [runtime directory cue previous]
  (submit! runtime {:op :transport/set :transport {:playing? true}})
  (let [next-bar (* 4.0 (Math/ceil (/ (+ 0.25 (beat runtime)) 4.0)))
        bar-start (max next-bar (or (:barEnd previous) 0.0))
        bar-end (+ bar-start 4.0)]
    (await-beat! runtime directory (+ bar-start (if previous 0.75 0.25)))
    (let [id (:instance-id (submit! runtime {:op :cue/launch :cue-id cue :launch {:mode :persistent}}))
          start (beat runtime)]
      (await-beat! runtime directory (+ start 1.0))
      (submit! runtime {:op :instance/end :instance-id id})
      (submit! runtime {:op :transport/set :transport {:playing? false}})
      (let [saved (show/capture-phrase! runtime {:bars 1 :end-beat bar-end})
            layout (get-in @(:phrase-capture runtime) [:last :layout])
            notes (mapv note-values (mapcat :notes (vals (phrase-clip/phrase->clips (:phrase saved) layout))))
            expected-id (if previous 2 1)]
        (when-not (and (= :captured (:status saved)) (= expected-id (:capture-id saved))
                       (= [cue] (:cues saved)) (= 1 (count notes))
                       (seq (:download-id saved)))
          (throw (ex-info "Fixture did not capture the expected single cue"
                          {:cue cue :take (dissoc saved :phrase) :notes notes})))
        {:captureId (:capture-id saved) :downloadId (:download-id saved) :cue (name cue)
         :barEnd bar-end :notes notes}))))

(defn save-midi! [runtime directory download-id]
  (let [{:keys [bytes]} (show/capture-action! runtime :smf {:download-id download-id})]
    (with-open [output (io/output-stream (io/file directory "repl.mid"))]
      (.write output ^bytes bytes))))

(defn actions! [runtime directory live-set operations first-take]
  (when (.delete (io/file directory "another"))
    (let [second-take (record! runtime directory :blue first-take)]
      (assert (not= (ffirst (:notes first-take)) (ffirst (:notes second-take)))
              "Fixture takes must have different pitches")
      (save-midi! runtime directory (:downloadId second-take))
      (publish-json! directory "second.json" second-take)))
  (doseq [label ["before" "stale" "current" "focus"]
          :when (.delete (io/file directory (str "audit-" label)))]
    (publish-json! directory (str "bridge-" label ".json") (bridge-receipt live-set operations))))

(let [directory (doto (io/file (first *command-line-args*)) (.mkdirs))
      live-set (fake/create {:tracks [{:name "Bass" :arm? true :input {:port "Keyboard" :channel 1}}]
                             :envelope-lanes? true})
      operations (atom [])
      runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                           :show {:model fixture-model :workspace-options nil :recovery false
                                  :sync-options {:live-factory (bridge-factory live-set operations)}}
                           :web-server {:host "127.0.0.1" :port 0}})]
  (try
    (show/sync-action! runtime :configure {:config {:live {:enabled? true}}})
    (show/sync-action! runtime :start {})
    (let [first-take (record! runtime directory :red nil)]
      (publish-json! directory "first.json" first-take)
      (publish! directory "port" (get-in runtime [:application :modules :web-server :port]))
      (while (not (stopped? directory))
        (actions! runtime directory live-set operations first-take)
        (Thread/sleep 30)))
    (finally
      (app/stop! runtime)
      (shutdown-agents))))

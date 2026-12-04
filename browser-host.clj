(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.application :as app]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.audio.stem-fixtures :as fixtures]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.stems :as stems])

(def control (io/file (System/getenv "CONTROL")))

(defn file [name] (io/file control name))

(defn record! [name data]
  (let [temp (file (str name ".tmp"))]
    (spit temp (json/write-str data))
    (assert (.renameTo temp (file name)))))

(defn accepted! [reply]
  (let [ack (deref reply 5000 {:status :pending})]
    (assert (= :accepted (:status ack)) (pr-str ack))
    ack))

(defn submit! [runtime command]
  (accepted! (show/submit! runtime :command (assoc command :source {:adapter :repl :session-id "877-repl"}))))

(defn readback [runtime]
  (let [model (:model @(:state runtime))
        view (lfo/lfo-view model :wash)
        knob (fn [id] (-> (get-in model [:knobs :knobs id])
                          (select-keys [:value :links])
                          (update :links #(mapv (fn [link] (pr-str (:destination link))) %))))]
    {:beat (get-in model [:transport :beat]) :playing (get-in model [:transport :playing?])
     :config (pr-str (:config view)) :morph (pr-str (get-in view [:config :morph]))
     :band (get-in view [:config :band]) :smoothing (get-in view [:config :smoothing])
     :progress (:progress view) :shape (select-keys view [:current :to :from])
     :commits (:commits view) :routing (pr-str (stems/routes runtime))
     :routing-enabled (get-in model [:routing :enabled?]) :patch-id (pr-str (get-in model [:routing :spec :id]))
     :typed-knobs [(knob :swell) (knob "swell")]}))

(let [wav (file "capture.wav")
      model (demo/model)
      _ (fixtures/write-wav! (fixtures/render {:bpm 120.0 :bars 32}) wav)
      runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                           :show {:model model :workspace-options nil :recovery false}
                           :web-server {:host "127.0.0.1" :port 19895}})
      action! (fn [name operation]
                (when (.exists (file name))
                  (assert (.delete (file name)))
                  (operation)
                  (record! (str name ".json") (readback runtime))))]
  (try
    (submit! runtime {:op :audio-lfo/configure :lfo-id :wash :name "Guitar shape"
                      :config {:band :bass :morph {:beats 4/3}}})
    (doseq [id [:swell "swell"]]
      (submit! runtime {:op :knob/create :knob-id id :name "Swell" :value 0.1}))
    (accepted! (:receipt (stems/route-onset! runtime :kick :flash)))
    (stems/replay-file! runtime (str wav) fixtures/stem-layout)
    (record! "ready.json" (assoc (readback runtime) :port 19895))
    (while (not (.exists (file "stop")))
      (action! "repl-turn" #(submit! runtime {:op :knob/set :knob-id :swell :value 0.23}))
      (action! "repl-morph" #(submit! runtime {:op :audio-lfo/configure :lfo-id :wash :config {:morph {:beats 4/3}}}))
      (action! "repl-route" #(accepted! (:enabled (stems/route-knob! runtime :bass "swell"))))
      (action! "refuse-route" #(let [{:keys [saved enabled]} (stems/route-knob! runtime :guitar :missing)]
                                  (assert (= {:status :rejected} (select-keys (deref saved 5000 nil) [:status])))
                                  (assert (= @saved (deref enabled 5000 nil)))))
      (action! "remove-text-knob" #(submit! runtime {:op :knob/remove :knob-id "swell"}))
      (action! "pause" #(submit! runtime {:op :transport/set :transport {:playing? false}}))
      (action! "resume" #(submit! runtime {:op :transport/set :transport {:playing? true}}))
      (record! "owner.json" (readback runtime))
      (Thread/sleep 80))
    (finally
      (app/stop! runtime)
      (.delete wav)
      (shutdown-agents))))

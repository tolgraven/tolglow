(require '[afterglow.control.model :as control]
         '[afterglow.output.artnet :as artnet]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.agent-observation :as observation]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])
(import '[java.net URI]
        '[java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
        '[java.nio.file Files StandardCopyOption])

(def push {:adapter :push-3 :session-id "push-capture"})
(def operator {:operator-id :front-of-house})
(def repl {:adapter :repl :session-id "repl-capture"})
(def agent-source {:adapter :agent :session-id "observation-agent"})

(defn model []
  (let [wash {:id :wash :version 1 :category :light
              :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}
                       :accent {:type :number :default 0.0 :bounds [0.0 1.0]}}
              :outputs {:dimmer {:op :param :key :level}}}]
    (control/new-show
     {:show-id :hold-observation
      :transport {:playing? true :beat 0.0 :bpm 120.0}
      :registry {:effects {:wash wash}
                 :cues {:wash {:id :wash :effect-id :wash :version 1}}}
      :rig {:fixtures [{:id :wash :universe 1 :address 1 :channels {:dimmer 1}}]}})))

(defn check [expected actual message]
  (when-not (= expected actual)
    (throw (ex-info message {:expected expected :actual actual})))
  actual)

(defn command! [runtime beat command & [authority]]
  (let [result (show/submit! runtime :command command authority)]
    (show/tick! runtime (* beat 500.0))
    (deref result 3000 ::timeout)))

(defn accepted! [receipt]
  (check :accepted (:status receipt) (str "Owner refused: " (pr-str receipt)))
  receipt)

(defn put-json! [dir name data]
  (let [file (io/file dir name) temp (io/file dir (str name ".tmp"))]
    (spit temp (with-out-str (json/pprint data)))
    (Files/move (.toPath temp) (.toPath file)
                (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE]))))

(defn await-file [dir name]
  (let [file (io/file dir name)]
    (loop [i 0]
      (cond
        (.exists (io/file dir "stop")) (throw (ex-info "Browser stopped" {:file name}))
        (.exists file) (json/read-str (slurp file))
        (>= i 3000) (throw (ex-info "Browser handshake timed out" {:file name}))
        :else (do (Thread/sleep 20) (recur (inc i)))))))

(defn capture! [runtime evidence stage]
  (let [snapshot (show/agent-observation runtime {:profile :full :session "performer-hold-repl"})
        wire (json/read-str (observation/encode snapshot))]
    (put-json! evidence (str "repl-" stage ".json") wire)
    (select-keys wire ["token" "digest" "id" "humans"])))

(defn get-json! [http origin path]
  (let [request (.build (HttpRequest/newBuilder (URI/create (str origin path))))
        response (.send http request (HttpResponse$BodyHandlers/ofString))]
    (check 200 (.statusCode response) path)
    (json/read-str (.body response))))

(defn cross-read! [runtime origin control receipt]
  (let [browser (await-file control "browser-active.json")
        browser-base (get browser "token")
        browser-session (get browser "session")
        from-browser (show/agent-observation runtime {:profile :full :session browser-session :base browser-base})
        repl-token (get receipt "token")
        http (HttpClient/newHttpClient)
        from-repl (get-json! http origin (str "/api/agent/observation?profile=full&session=performer-hold-repl&base=" repl-token))
        repl-page (show/agent-observation-page runtime ["humans" "holds"]
                    {:profile :full :session "performer-hold-repl" :base repl-token :offset 1 :limit 1})
        http-page (get-json! http origin (str "/api/agent/observation/page?path=humans.holds"
                                             "&offset=1&limit=1&profile=full&session=" browser-session "&base=" browser-base))]
    (check ["delta" browser-base (get receipt "digest") []]
           (mapv #(get from-browser %) ["kind" "base" "digest" "changes"])
           "The REPL did not continue a Studio token on the same committed frame")
    (check ["delta" repl-token (get receipt "digest") []]
           (mapv #(get from-repl %) ["kind" "base" "digest" "changes"])
           "Studio HTTP and the REPL did not agree on the same committed frame")
    (check (json/read-str (observation/canonical-json repl-page)) http-page
           "Studio HTTP and the REPL did not agree on the performer holds page")
    (check (subvec (get-in receipt ["humans" "holds"]) 1)
           (get http-page "rows") "Expected the second performer hold on the page")
    {:studio-to-repl from-browser :repl-to-http from-repl :holds-page http-page}))

(let [[control evidence] *command-line-args*
      dimmer (atom nil)
      sink {:send! (fn [universes _]
                     (when-let [payload (get universes 1)]
                       (reset! dimmer (bit-and 255 (aget ^bytes (artnet/artdmx-packet 1 1 payload) 18)))))}
      runtime (show/create-runtime {:model (model) :sink sink :workspace-options nil})]
  (try
    (let [instance (:instance-id (accepted! (command! runtime 0 {:op :cue/launch :cue-id :wash :source repl
                                                                :launch {:mode :persistent}})))
          gesture {:instance-id instance :param :accent :control-id :encoder-1
                   :gesture-id :accent-touch :source push}
          level {:op :param/set :instance-id instance :param :level}
          _ (accepted! (command! runtime 1 (assoc gesture :op :gesture/begin) operator))
          _ (accepted! (command! runtime 1 (assoc gesture :op :gesture/sample :sequence 1 :value 0.5) operator))
          _ (accepted! (command! runtime 2 (assoc level :source repl :value 0.4)))
          refused (select-keys (command! runtime 2 (assoc level :source agent-source :value 0.8)) [:status :code])
          active-byte (check 102 @dimmer "Expected the performer's captured ArtDMX byte")
          _ (check {:status :rejected :code :human-held} refused "Expected a hold refusal")
          _ (check [[true nil] [false 8.0]]
                   (mapv (juxt :touched? :until-beat) (:holds (show/schedule runtime)))
                   "Expected one touched and one grace hold")
          active (capture! runtime evidence "active")
          web (studio/listen! runtime {:host "127.0.0.1" :port 0})]
      (try
        (let [origin (str "http://127.0.0.1:" (:port web))
              _ (spit (io/file control "port") (:port web))
              cross (cross-read! runtime origin control active)
              _ (accepted! (command! runtime 4 (assoc gesture :op :gesture/end :last-sequence 1) operator))
              _ (check [[false 8.0] [false 8.0]]
                       (mapv (juxt :touched? :until-beat) (:holds (show/schedule runtime)))
                       "Expected both grace holds through beat 8")
              released (capture! runtime evidence "released")
              _ (put-json! control "released.json" released)
              _ (await-file control "browser-released.json")
              _ (show/tick! runtime 4000.0)
              _ (check [] (:holds (show/schedule runtime)) "Expected expiry at beat 8")
              resumed (select-keys (accepted! (command! runtime 8 (assoc level :source agent-source :value 0.8))) [:status])
              expired-byte (check 204 @dimmer "Expected the agent's captured ArtDMX byte after expiry")
              expired (capture! runtime evidence "expired")]
          (put-json! control "expired.json" expired)
          (await-file control "browser-expired.json")
          (put-json! evidence "repl-receipt.json"
                     {:tolglow (System/getenv "CAPTURE_TOLGLOW")
                      :afterglow (System/getenv "CAPTURE_AFTERGLOW")
                      :instance instance :cross-read cross
                      :active {:beat 2 :dimmer-byte active-byte :agent refused :observation active}
                      :released {:beat 4 :observation released}
                      :expired {:beat 8 :dimmer-byte expired-byte :agent resumed :observation expired}}))
        (finally ((:stop! web)))))
    (finally (show/stop! runtime) (shutdown-agents))))

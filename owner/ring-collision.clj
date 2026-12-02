(require '[afterglow.control.model :as control]
         '[tolglow.show :as show]
         '[tolglow.studio.web :as web]
         '[tolglow.transit :as transit])

(import '[java.io ByteArrayInputStream]
        '[java.nio.charset StandardCharsets])

(def cue "wash-97a")

(def keyword-cue (keyword cue))

(def destination {:kind :param :cue-id cue :param :level})

(def keyword-destination (assoc destination :cue-id keyword-cue))

(def envelope {:attack {:beats 1.234567890123456789M} :release {:bars 7/8}})

(def link {:id "string" :destination destination :range [1/8 7/8] :envelope envelope})

(def collision (assoc link :id "keyword" :destination keyword-destination))

(def model (control/new-show {:show-id :ring-probe
                              :transport {:playing? true :bpm 120.0 :beat 0.0}
                              :rig {:fixtures [{:id :fixture-1 :universe 1 :address 1 :channels {:dimmer 1}}]}
                              :registry {:effects {:wash {:id :wash :version 1
                                                           :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                                                           :outputs {:dimmer {:op :param :key :level}}}}
                                         :cues (into {} (map #(vector % {:id % :effect-id :wash :version 1})
                                                             [cue keyword-cue]))}}))

(def runtime (show/create-runtime {:model model :sink {:send! (fn [_ _])}
                                   :workspace-options nil :physical-now-ms (constantly 0)}))

(defn submit [type payload]
  (let [receipt (show/submit! runtime type payload)]
    (show/tick! runtime 0)
    receipt))

(defn repl [payload]
  (let [ack (deref (submit :command (assoc payload :source {:adapter :repl})) 3000 ::missing)]
    (assert (= :accepted (:status ack)) (pr-str ack))
    ack))

(def app (web/app {:submit! submit :snapshot! (fn [_] (show/snapshot runtime)) :heartbeat! (fn [_] nil)}))

(def command {:op :knob/link :knob-id "k" :link (select-keys link [:id :destination])
              :expected-envelope envelope :envelope-changes {:release {:bars 3/7}}
              :source {:adapter "web" :session-id "test-ring"}})

(defn post [form? id payload]
  (let [body (.getBytes (transit/encode (assoc payload :command-id id :epoch 0)) StandardCharsets/UTF_8)
        headers (cond-> {"content-type" "application/transit+json" "accept" "application/transit+json"}
                  form? (assoc "x-tolglow-form" "studio-v1"))
        response (app {:request-method :post :uri "/api/command" :scheme :http
                       :headers headers :body (ByteArrayInputStream. body)})]
    [(:status response) (transit/decode (:body response))]))

(defn saved-state []
  (let [m (:model @(:state runtime))]
    {:revision (:revision m)
     :knob (get-in m [:knobs :knobs "k"])}))

(try
  (doseq [id [cue keyword-cue]]
    (repl {:op :cue/launch :cue-id id :launch {:mode :persistent}}))
  (repl {:op :knob/create :knob-id "k" :name "K" :links [link collision]})
  (let [before (saved-state)
        [form-status refused] (post true "form" command)
        [collision-status wrong-target] (post false "collision" (assoc-in command [:link :destination] keyword-destination))
        _ (assert (= before (saved-state)) (pr-str (saved-state)))
        [typed-status accepted] (post false "typed" command)
        [saved preserved] (get-in (saved-state) [:knob :links])]
    (assert (= {:status :rejected :code :invalid-knob} (select-keys refused [:status :code])) (pr-str refused))
    (assert (= {:status :rejected :code :invalid-knob} (select-keys wrong-target [:status :code])) (pr-str wrong-target))
    (assert (= :accepted (:status accepted)) (pr-str accepted))
    (assert (= destination (:destination saved)) (pr-str saved))
    (assert (= keyword-destination (:destination preserved)) (pr-str preserved))
    (assert (= (assoc envelope :release {:bars 3/7}) (:envelope saved)) (pr-str saved))
    (assert (= envelope (:envelope preserved)) (pr-str preserved))
    (assert (= (inc (:revision before)) (:revision (saved-state))) (pr-str (saved-state)))
    (prn {:revisions *command-line-args*
          :form {:http form-status :receipt refused}
          :wrong-target {:http collision-status :receipt wrong-target}
          :typed {:http typed-status :receipt accepted}
          :links [saved preserved]}))
  (finally (show/stop! runtime) (shutdown-agents)))

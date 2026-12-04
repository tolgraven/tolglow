(require '[afterglow.control.model :as control]
         '[clojure.data.json :as json]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(defn studio-replay []
  (let [wire (atom nil)
        fixture {:id :a :universe 1 :address 1 :channels {:dimmer 1}}
        effect {:id :wash :version 1 :targets [:a] :params {} :outputs {:dimmer 0.3}}
        cue {:id :wash :version 1 :effect-id :wash}
        model (assoc (control/new-show {:registry {:effects {:wash effect} :cues {:wash cue}}})
                     :rig {:fixtures [fixture]})
        rt (show/create-runtime {:model model :workspace-options nil
                                 :sink {:send! (fn [universes _]
                                                 (reset! wire (bit-and 0xff (first (get universes 1)))))}})
        app (studio/handler rt)
        read-state (fn []
                     (let [response (app {:request-method :get :uri "/api/state"})]
                       (assert (= 200 (:status response)) (pr-str response))
                       (json/read-str (:body response) :key-fn keyword)))
        observe! (fn [label expected-playing expected-mode expected-wire]
                   (let [direct (show/snapshot rt)
                         browser (read-state)
                         direct-level (get-in direct [:output :values :a :intensity])
                         browser-level (get-in browser [:output :values :a :intensity])]
                     (assert (= expected-wire @wire))
                     (assert (= expected-playing (get-in direct [:transport :playing?]) (get-in browser [:transport :playing?])))
                     (assert (= expected-mode (get-in direct [:settings :output :pause-look :mode])))
                     (assert (= (some-> expected-mode name) (get-in browser [:settings :output :pause-look :mode])))
                     (assert (number? browser-level) (pr-str (get-in browser [:output :values])))
                     (assert (== direct-level browser-level))
                     (assert (= expected-wire (Math/round (* 255.0 browser-level))))
                     (prn [label @wire browser-level])))
        repl! (fn [at operation payload]
                (let [ack (show/submit! rt operation payload)]
                  (show/tick! rt at)
                  (assert (= :accepted (:status (deref ack 1000 nil))))))
        web! (fn [at path payload]
               (let [response (future
                                (app {:request-method :post :uri path
                                      :headers {"host" "localhost" "content-type" "application/json"}
                                      :body (java.io.ByteArrayInputStream. (.getBytes (json/write-str payload) "UTF-8"))}))
                     deadline (+ (System/nanoTime) 3000000000)]
                 (try
                   (loop []
                     (if (realized? response)
                       (let [reply @response]
                         (assert (= 200 (:status reply)) (pr-str reply))
                         (assert (= "accepted" (:status (json/read-str (:body reply) :key-fn keyword))) (pr-str reply)))
                       (do (assert (< (System/nanoTime) deadline) "Studio command deadline")
                           (show/tick! rt at)
                           (Thread/sleep 5)
                           (recur))))
                   (finally (future-cancel response)))))]
    (try
      (repl! 0 :settings {:scope :hdr :values {:enabled? true
                        :gain {:waveform :saw :period {:ms 4000} :range [1.0 3.0]}}})
      (repl! 0 :command {:op :cue/launch :cue-id :wash})
      (repl! 1000 :command {:op :transport/set :transport {:playing? false}})
      (observe! :repl-stop false nil 115)
      (web! 1100 "/api/settings" {:scope "output" :values {:pause-look {:mode "ambient" :level 0.2}}})
      (observe! :studio-ambient false :ambient 51)
      (web! 1200 "/api/settings" {:scope "output" :values {:pause-look {:mode "blackout"}}})
      (observe! :studio-blackout false :blackout 0)
      (repl! 1300 :settings {:scope :output :values {:pause-look {:mode :show}}})
      (observe! :repl-running-cues false :show 115)
      (web! 1500 "/api/command" {:op "master/set" :value 0.5})
      (observe! :studio-master-half false :show 57)
      (repl! 1900 :command {:op :master/set :value 1.0})
      (observe! :repl-master-full false :show 115)
      (web! 2000 "/api/command" {:op "transport/set" :transport {:playing? true}})
      (observe! :studio-play true :show 115)
      (show/tick! rt 2100)
      (observe! :after-play true :show 119)
      (finally (show/stop! rt)))))

(try (studio-replay) (finally (shutdown-agents)))

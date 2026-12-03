(require '[afterglow.control.model :as control]
         '[afterglow.render.frame :as frame]
         '[afterglow.runtime.replay :as replay]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[tolglow.automation.prediction :as prediction]
         '[tolglow.effects :as fx]
         '[tolglow.show :as show])

(def ids [:current :deferred])

(def fixtures
  (mapv (fn [id address]
          {:id id :position [0 0 0] :universe 1 :address address
           :channels {:dimmer 1 :red 2 :green 3 :blue 4}}) ids [1 5]))

(def level {:type :number :default 0.2 :bounds [0.0 1.0]})

(defn original [id]
  (fx/effect id {:targets [id] :params {:draw level :wave (assoc level :default 0.4)}}
    (fx/intensity (fx/param :draw)) (fx/output :red (fx/param :wave))))

(defn submit-at! [runtime at type payload]
  (let [reply (show/submit! runtime type payload)]
    (show/tick! runtime at)
    (let [ack (deref reply 5000 {:status :timeout})]
      (assert (= :accepted (:status ack)) (pr-str ack))
      ack)))

(defn packet-summary [packet]
  {:channels-1-through-8 (subvec packet 0 8)
   :bytes (count packet)
   :digest (replay/digest packet)})

(defn run-capture [preview]
  (let [packets (atom [])
        patch (frame/compile-patch fixtures)
        model (control/new-show {:show-id :forecast-fallback-proof :rig {:fixtures fixtures}
                                 :registry {:effects (zipmap ids (map original ids))
                                            :cues (into {} (map (fn [id] [id {:id id :effect-id id :version 1}])) ids)}})
        runtime (show/create-runtime {:model model :recovery false :workspace-options nil :workers 1
                                      :worker-timeout-ms 10000 :effect-log! (fn [_])
                                      :sink {:send! (fn [universes _]
                                                      (swap! packets conj (mapv #(bit-and 255 %) (get universes 1))))}})
        rejected (assoc (original :current) :version 2
                        :params {:divisor (assoc level :default 0.0)}
                        :outputs {:dimmer (fx/divide 0.5 (fx/param :divisor))})
        deferred (fx/effect :deferred {:targets [:deferred] :version 2 :params {:draw level}}
                   (fx/intensity (fx/param :draw)) (fx/output :red 0.9))]
    (try
      (let [[failed-id deferred-id]
            (mapv (fn [id]
                    (:instance-id (submit-at! runtime 0 :command
                                              {:op :cue/launch :cue-id id :command-id (str "proof-" (name id))
                                               :launch {:reload-policy :preserve-state}}))) ids)
            sample (fn []
                     (let [{:keys [model resolved-param-overrides] :as snapshot} @(:state runtime)
                           sent @packets
                           committed (peek sent)
                           hypothetical (get-in (frame/portable-frame (preview runtime model patch)) [:universes 1])]
                       (assert (= 512 (count committed) (count hypothetical)))
                       (assert (identical? snapshot @(:state runtime)))
                       (assert (= sent @packets))
                       {:show-time-ms (:time-ms model)
                        :frame-number (:frame-number model)
                        :versions {:current (get-in model [:instances failed-id :effect-version])
                                   :rejected (get-in model [:instances failed-id :reload-fault :effect-version])
                                   :deferred (get-in model [:instances deferred-id :effect-version])
                                   :registered-deferred (get-in model [:registry :effects :deferred :version])}
                        :resolved-deferred-wave (get-in resolved-param-overrides [deferred-id :wave])
                        :committed (packet-summary committed)
                        :hypothetical (packet-summary hypothetical)
                        :equal-512-bytes? (= committed hypothetical)
                        :no-state-or-capture-write? true}))]
        (submit-at! runtime 1 :modulation-bind
                    {:instance-id deferred-id :param :wave
                     :binding {:type :lfo :waveform :saw :period {:beats 1}
                               :phase-reference :transport :from 0.1 :to 0.9}})
        (show/tick! runtime 124)
        (let [before (sample)
              receipts (mapv #(show/submit! runtime :definition {:kind :effects :definition %}) [rejected deferred])]
          (show/tick! runtime 125)
          (assert (= [:accepted :accepted] (mapv #(:status (deref % 5000 nil)) receipts)))
          (let [fallback (sample)]
            (assert (= [51 77 0 0] (subvec (get-in fallback [:committed :channels-1-through-8]) 4 8)))
            (assert (= {:current 1 :rejected 2 :deferred 1 :registered-deferred 2} (:versions fallback)))
            (show/tick! runtime 126)
            (let [next (sample)]
              (assert (= 2 (get-in next [:versions :deferred])))
              (submit-at! runtime 127 :response {:id :mute :params [:draw] :range [0.0 0.0]})
              [before fallback next (sample)]))))
      (finally (show/stop! runtime)))))

(let [[mode tolglow-pin afterglow-pin edn-path rows-path] *command-line-args*
      use-owner? (= "candidate" mode)
      owner-preview (ns-resolve 'tolglow.show 'hypothetical-frame)
      _ (assert (= use-owner? (some? owner-preview)))
      preview (if use-owner?
                (fn [runtime _ _] (owner-preview runtime []))
                (fn [_ model patch] (prediction/frame model patch [] (:time-ms model))))
      captured (run-capture preview)
      forecasted-red (get-in (second captured) [:hypothetical :channels-1-through-8 5])
      response (last captured)
      dimmers (fn [kind] (mapv (get-in response [kind :channels-1-through-8]) [0 4]))
      result {:tolglow tolglow-pin :afterglow afterglow-pin
              :java (System/getProperty "java.version")
              :entry (if use-owner? 'tolglow.show/hypothetical-frame 'tolglow.automation.prediction/frame)
              :universe 1 :red-channel 6 :frames (vec (take 3 captured))
              :authored-zero-response response}]
  (assert (= (if use-owner? 77 230) forecasted-red))
  (assert (= [0 0] (dimmers :committed)))
  (assert (= (if use-owner? [0 0] [51 51]) (dimmers :hypothetical)))
  (when use-owner? (assert (every? :equal-512-bytes? captured)))
  (with-open [writer (io/writer edn-path)]
    (binding [*out* writer] (pprint/pprint result)))
  (with-open [writer (io/writer rows-path)]
    (doseq [{:keys [show-time-ms committed hypothetical]} (:frames result)]
      (.write writer (str show-time-ms "," (get-in committed [:channels-1-through-8 5]) ","
                          (get-in hypothetical [:channels-1-through-8 5]) "," (:digest committed) "\n"))))
  (shutdown-agents))

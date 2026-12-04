(require '[afterglow.control.model :as control]
         '[tolglow.show :as show])

(defn probe [mode]
  (let [frames (atom [])
        look {:id :wash :version 1 :targets [:a] :params {}
              :outputs {:dimmer 0.3}}
        fixtures [{:id :a :universe 1 :address 1 :channels {:dimmer 1}}]
        model (assoc (control/new-show {:transport {:playing? true :beat 0.0 :bpm 120.0}
                                        :registry {:effects {:wash look}
                                                   :cues {:wash {:id :wash :version 1 :effect-id :wash}}}})
                     :rig {:fixtures fixtures})
        rt (show/create-runtime {:model model :workspace-options nil
                                 :sink {:send! (fn [universes _]
                                                 (swap! frames conj (bit-and 0xff (first (get universes 1)))))}})
        step! (fn [t & [type payload]]
                (let [receipt (when type (show/submit! rt type payload))]
                  (show/tick! rt t)
                  (when-let [error (get-in @(:state rt) [:status :error])]
                    (throw (ex-info "Tick error" {:error error})))
                  (when receipt
                    (let [ack (deref receipt 1000 nil)]
                      (assert (= :accepted (:status ack)) (pr-str ack))))
                  [t (peek @frames)]))]
    (try
      (step! 0 :settings {:scope :hdr :values {:enabled? true
                 :gain {:waveform :saw :period {:ms 4000} :range [1.0 3.0]}}})
      (step! 0 :settings {:scope :output :values {:pause-look {:mode mode :level 0.2}}})
      (step! 0 :command {:op :cue/launch :cue-id :wash})
      [mode [(step! 900) (step! 1000 :command {:op :transport/set :transport {:playing? false}})
             (step! 1500) (step! 2000 :command {:op :transport/set :transport {:playing? true}})
             (step! 2100)]]
      (finally (show/stop! rt)))))

(doseq [mode [:show :ambient :blackout]]
  (prn (probe mode)))

(shutdown-agents)

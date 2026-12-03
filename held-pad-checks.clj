(require '[tolglow.show :as show]
         '[tolglow.clock :as clock]
         '[tolglow.event-subscribers :as subs]
         '[tolglow.connections :as connections]
         '[afterglow.sync :as sync]
         '[afterglow.sync.session :as session])

(defn check [label expected actual]
  (prn label expected actual)
  (assert (= expected actual) (str label " " (pr-str actual))))

(def owner {:adapter :push-2 :session-id "owned-936"})
(defn held [id]
  {:op :cue/launch :cue-id :ember :grid {:bars 1} :command-id id :gesture-id id
   :launch {:mode :held} :source owner})
(defn release [id]
  {:op :cue/cancel-launch :launch-command-id id :command-id (str id "-release")
   :source owner :reason :held-release})
(defn clock! [runtime manager at beat]
  (session/apply-clock! manager nil {:type :clock :source-id :midi-clock :time-ms at :beat beat
                                    :bpm 120.0 :playing? true :confidence 1.0})
  (show/tick! runtime at))
(defn cmd! [runtime at command]
  (let [receipt (show/submit! runtime command)]
    (show/tick! runtime at)
    (deref receipt 1000 :missing)))
(defn timing [runtime id] (show/quantized-cue-status runtime id))

(let [runtime (show/create-runtime {:workspace-options nil})
      manager (connections/sync (:connections runtime))]
  (try
    (sync/select-source! manager :midi-clock)
    (clock! runtime manager 100 4.03)
    (check :schedule-held :pending (:status (cmd! runtime 100 (held "cancelled"))))
    (clock! runtime manager 125 3.78)
    (check :quarter-beat-keeps-pending :pending (:status (timing runtime "cancelled")))
    (let [answer (show/submit! runtime (release "cancelled"))]
      (clock! runtime manager 300 8.0)
      (check :release-on-exact-boundary :cancelled (:status (deref answer 1000 :missing))))
    (check :cancelled-hold-never-launches 0 (count (:instances (:model @(:state runtime)))))
    (clock! runtime manager 325 8.03)
    (check :schedule-second-held :pending (:status (cmd! runtime 325 (held "fired"))))
    (clock! runtime manager 350 7.78)
    (check :second-quarter-beat-keeps-target 12 (long (:due-beat (timing runtime "fired"))))
    (clock! runtime manager 500 12.0)
    (check :second-hold-fires :fired (:status (timing runtime "fired")))
    (clock! runtime manager 525 11.75)
    (check :release-after-reverse-cross :accepted (:status (cmd! runtime 525 (release "fired"))))
    (clock! runtime manager 600 12.1)
    (let [id (:instance-id (timing runtime "fired"))]
      (check :recross-does-not-restart-hold false
             (= :running (get-in @(:state runtime) [:model :instances id :phase]))))
    (finally (show/stop! runtime))))

(let [grid {:due-beat 8 :anchor :absolute :index 0 :steps [{:grid {:bars 1}}]}
      model {:transport {:beat 7.9 :meter {:beats-per-bar 4 :bars-per-phrase 4}}
             :event-subscribers {:runs [grid]}}
      meter {:beats-per-bar 3 :bars-per-phrase 4}
      due #(get-in % [:event-subscribers :runs 0 :due-beat])]
  (check :legacy-three-argument-rebase 8 (due (subs/rebase-clock model -0.25 7.65)))
  (check :legacy-two-argument-rebase 8 (due (clock/rebase model {:beat 7.65})))
  (check :known-seek-uses-new-meter 9.0 (double (due (clock/rebase model {:beat 7.9 :meter meter :discontinuity? true}))))
  (check :legacy-explicit-source-counts-as-seek 9.0 (double (due (clock/rebase model {:beat 7.9 :meter meter :source :midi-clock}))))
  (check :fallback-override-keeps-old-grid 8 (due (clock/rebase model {:beat 7.9 :meter meter :source :midi-clock
                                                                     :discontinuity? false}))))

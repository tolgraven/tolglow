(require '[clojure.data.json :as json]
         '[tolglow.agent-observation :as observation]
         '[tolglow.agent-observation-test :as fixture]
         '[tolglow.show :as show])

(let [cue @#'fixture/red-cue
      clock (atom 0.0)
      runtime (#'fixture/runtime {:model (#'fixture/wide-id-model)})
      id (observation/wire-id cue)
      request {:cue-id id :launch {:mode "persistent"}}
      session "desk"
      options {:profile :full :session session}]
  (try
    (show/tick! runtime @clock)
    (let [initial (show/agent-observation runtime options)
          basis {:session session :basis (get initial "token")}
          _ (assert (contains? (get-in initial ["catalog" "cues" "rows"]) id))
          call! (fn [] (#'fixture/tool! runtime clock "launch_cue" request {:observation basis}))
          launched (call!)
          removed (#'fixture/submit! runtime (swap! clock + 125.0) :command {:op :cue/delete :cue-id cue})
          stale (call!)
          result {:cue (name cue) :alias id :launch (select-keys launched [:status])
                  :removal (select-keys removed [:status]) :after-removal (select-keys stale [:status :code :errors])}]
      (assert (= [:accepted :accepted :rejected :stale-id]
                 [(:status launched) (:status removed) (:status stale) (get-in stale [:errors 0 :reason])]))
      (spit (System/getenv "OBSERVATION_RECEIPT") (json/write-str result)))
    (finally (show/stop! runtime))))

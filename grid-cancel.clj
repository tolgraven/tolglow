(require '[tolglow.show :as show] 'tolglow.surface.push-staging-test)
(let [fixtures 'tolglow.surface.push-staging-test
      harness (ns-resolve fixtures 'with-capture)
      open-stage! (ns-resolve fixtures 'open-stage!)
      send! (ns-resolve fixtures 'send!)
      instances (ns-resolve fixtures 'instances)
      bytes #(deref (ns-resolve fixtures %))
      directory (or (first *command-line-args*) ".")]
  (doseq [kind [:push-2 :push-3]]
    (harness kind {:bars 1}
             (fn [{:keys [views commands runtime time] :as capture}]
               (let [stage (open-stage! capture)
                     _ (apply send! capture (map bytes ['touch-down 'detent 'pad-up 'touch-up]))
                     scheduled (first (show/staged-cues runtime))
                     before-beat (count (instances runtime))
                     view (peek @views)
                     _ (apply send! capture (map bytes ['delete-down 'delete-up]))
                     _ (show/tick! runtime (reset! time 2010))
                     after-cancel (count (instances runtime))]
                 (assert (= [:scheduled 4.0 0 0]
                            [(:status scheduled) (:due-beat scheduled) before-beat after-cancel]))
                 (spit (str directory "/" (name kind) "-grid-cancel.edn")
                       (pr-str {:device kind
                                :opening (select-keys stage [:stage-id :sequence :cue-id :params])
                                :scheduled (select-keys scheduled [:stage-id :status :grid :due-beat :params])
                                :queued-view (select-keys view [:stage-id :stage-status :title :parameters])
                                :instance-count-before-beat before-beat
                                :instance-count-after-cancel-and-beat after-cancel
                                :commands (mapv (fn [{:keys [command ack authority]}]
                                                  {:command (select-keys command [:op :stage-id :stage-sequence :source
                                                                                  :param :sequence :value :gesture-id :last-sequence
                                                                                  :grid :raw])
                                                   :ack (select-keys ack [:status :history-cursor :instance-id :stage-id :due-beat])
                                                   :actor (:operator-id authority)}) @commands)})))))))
(shutdown-agents)

(require '[tolglow.cue-staging-revision-test :as fixture]
         '[tolglow.show :as show])
(def operator @#'fixture/operator)
(defn assert-equal [label expected actual]
  (prn label expected actual)
  (assert (= expected actual) (str label " " (pr-str actual))))
(defn command! [rt at op expected-status]
  (let [reply (#'fixture/apply-at! rt op at operator)]
    (assert (= expected-status (:status reply)) (pr-str [op reply]))
    reply))
(defn edit-live! [rt at id token value]
  (let [target {:instance-id id :param :level :control-id "review" :gesture-id token}]
    (command! rt at (assoc target :op :gesture/begin) :accepted)
    (command! rt at (assoc target :op :gesture/sample :sequence 1 :value value) :accepted)
    (command! rt at (assoc target :op :gesture/end :last-sequence 1) :accepted)))
(defn parents [nodes] (into {} (map (juxt :id :parent-id)) nodes))
(let [rt (#'fixture/runtime)]
  (try
    (let [live-id (:instance-id (command! rt 0 {:op :cue/launch :cue-id :ice :launch {:params {:level 0.2}}} :accepted))]
      (edit-live! rt 1 live-id "L1" 0.4)
      (command! rt 2 {:op :cue-stage/open :cue-id :ember :stage-id "waiting"} :accepted)
      (command! rt 3 {:op :cue-stage/edit :stage-id "waiting" :param :level :value 0.3 :command-id "staged"} :accepted)
      (edit-live! rt 4 live-id "L2" 0.5)
      (#'fixture/undo! rt 5)
      (#'fixture/undo! rt 6)
      (edit-live! rt 7 live-id "L3" 0.6)
      (command! rt 8 {:op :cue-stage/launch :stage-id "waiting" :grid {:bars 1} :command-id "stage-queue"} :pending)
      (command! rt 9 {:op :cue/launch :cue-id :ember :grid {:bars 1} :command-id "regular-queue"} :pending)
      (command! rt 10 {:op :cue-stage/open :cue-id :ember :stage-id "preview"} :accepted)
      (let [g {:stage-id "preview" :param :level :control-id "review" :gesture-id "temporary"}]
        (command! rt 11 (assoc g :op :gesture/begin :temporary? true) :accepted)
        (command! rt 12 (assoc g :op :gesture/sample :sequence 1 :value 0.19) :accepted))
      (command! rt 13 {:op :schedule/post :source {:adapter :repl :session-id "offline"}
                       :events [{:id "persisted" :op :cue/launch :cue-id :ice :at {:bar 4}}]} :accepted)
      (let [initial (show/operator-history rt)
            snapshot (show/export-show rt)
            model (:model snapshot)
            tree (get-in model [:control :edit-history])
            out (show/export-show-source rt)
            reply (show/submit! rt :import {:source out})]
        (assert-equal :live-parent-tree {0 nil 1 0 2 1 3 2 4 1} (parents (:nodes initial)))
        (assert-equal :saved-parent-tree {0 nil 1 0 3 1 4 1} (into {} (map (fn [[id n]] [id (:parent n)])) (:nodes tree)))
        (assert-equal :saved-cursor 4 (:cursor tree))
        (assert-equal :stage-open-gestures-omitted nil (:open tree))
        (assert-equal :saved-targets #{[:instance-param live-id :level]} (set (keys (:generations tree))))
        (assert-equal :saved-stages-omitted nil (get-in model [:control :tolglow.cue-staging/stages]))
        (assert-equal :saved-queue-omitted nil (get-in model [:control :tolglow.cue-timing/queue]))
        (assert-equal :live-model-remains-open 2 (count (show/staged-cues rt)))
        (assert-equal :live-preview-value 0.19 (get-in (some #(when (= "preview" (:stage-id %)) %) (show/staged-cues rt)) [:params :level]))
        (assert-equal :live-grid-intent :pending (:status (show/quantized-cue-status rt "stage-queue")))
        (show/tick! rt 14)
        (assert-equal :restore :accepted (:status (deref reply 3000 :timeout)))
        (assert-equal :restored-stage-count 0 (count (show/staged-cues rt)))
        (assert-equal :restored-no-stage-intent nil (show/quantized-cue-status rt "stage-queue"))
        (assert-equal :restored-no-ordinary-intent nil (show/quantized-cue-status rt "regular-queue"))
        (assert-equal :restored-schedule-id "persisted" (:event-id (first (:upcoming (show/schedule rt)))))
        (assert-equal :restored-parent-tree {0 nil 1 0 3 1 4 1} (parents (:nodes (show/operator-history rt))))
        (assert-equal :restored-undo-cursor 1 (:history-cursor (#'fixture/undo! rt 20)))
        (assert-equal :restored-alternate-redo-cursor 3 (:history-cursor (#'fixture/redo! rt 3 30)))
        (assert-equal :restored-alternate-level [0.5] (mapv #(get-in % [:params :level]) (vals (:instances (#'fixture/model rt)))))
        (show/tick! rt 2100)
        (assert-equal :crossing-old-boundary-stays-dark-for-ember [:ice]
                      (mapv :cue-id (vals (:instances (#'fixture/model rt)))))))
    (finally (show/stop! rt))))
(shutdown-agents)

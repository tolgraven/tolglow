(require '[afterglow.control.model :as control]
         '[tolglow.audio.shape :as shape]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.connections :as connections]
         '[tolglow.show :as show])
(import '[java.util.concurrent LinkedBlockingQueue])

(defn submit-at! [runtime at operation]
  (let [receipt (show/submit! runtime :command operation)]
    (show/tick! runtime at)
    (let [reply (deref receipt 5000 ::timeout)]
      (assert (= :accepted (:status reply)) (pr-str reply)))))

(defn fill! [^bytes buffer offset length start]
  (let [count (quot length 2)]
    (dotimes [i count]
      (let [index (+ start i)
            amplitude (+ 6000 (* 2 index))
            sample (long (* amplitude (Math/sin (* index 0.11))))
            at (+ offset (* i 2))]
        (aset-byte buffer at (unchecked-byte sample))
        (aset-byte buffer (inc at) (unchecked-byte (bit-shift-right sample 8)))))
    count))

(def ^:dynamic *observe-read* (fn [_]))

(defn start-runtime [input opens]
  (let [observe-read *observe-read*
        runtime
        (show/create-runtime
         {:model (control/new-show {:show-id :shape-restart-probe
                                    :time-ms 5000.0
                                    :transport {:playing? true :bpm 120.0 :beat 10.0 :time-ms 5000.0}
                                    :rig {:fixtures [{:id :head :universe 1 :address 1 :channels {:dimmer 1}}]}})
          :workspace-options nil :workers 1 :recovery false :sink {:send! (fn [_ _])}
          :audio-options
          {:open-source! (fn [_]
                           (swap! opens inc)
                           (let [frame (atom 0)]
                             {:started-at-ms 0.0
                              :read! (fn [buffer offset length]
                                       (observe-read @frame)
                                       (if (= :eof (.take input))
                                         -1
                                         (do (swap! frame + (fill! buffer offset length @frame))
                                             length)))
                              :close! (fn [])}))}})]
    (show/tick! runtime 5000.0)
    (submit-at! runtime 5000.0 {:op :audio-lfo/configure :lfo-id :bass
                              :config {:extract :envelope :band :full :points 8 :window {:beats 1}}})
    runtime))

(defn start-input! [runtime input]
  (let [handle (connections/start-audio! (:connections runtime)
                                         {:default? true :sample-rate 8000.0 :channels 1 :block-frames 400}
                                         (show/audio-callbacks runtime))]
    (dotimes [_ 11] (.offer input :block))
    handle))

(defn view [runtime]
  (select-keys (lfo/lfo-view (:model @(:state runtime)) :bass) [:status :commits :last]))

(defn pending [runtime]
  (select-keys (get-in @(:audio-input runtime) [:shapes :bass])
               [:status :seq :run-id :extractor-generation :window]))

(defn completed! [handle input]
  (.offer input :eof)
  (let [outcome (deref (:result handle) 10000 ::timeout)]
    (assert (= :completed (:status outcome)) (pr-str outcome))))

(defn restart-probe []
  (let [input (LinkedBlockingQueue.)
        opens (atom 0)
        entered (promise)
        release (promise)
        finish-job shape/finish-job
        runtime (start-runtime input opens)]
    (try
      (with-redefs [shape/finish-job (fn [job]
                                      (deliver entered (select-keys job [:seq :extractor-generation :window]))
                                      (assert (= true (deref release 30000 ::timeout)))
                                      (finish-job job))]
        (let [handle (start-input! runtime input)
              job (deref entered 15000 ::timeout)
              before (view runtime)]
          (assert (map? job) (pr-str {:job job :before before :capture (connections/status (:connections runtime))}))
          (assert (= :waiting (:status before)) (pr-str before))
          (submit-at! runtime 5010.0 {:op :show/restart})
          (let [epoch (:epoch (show/snapshot runtime))
                same-run (= (:run-id handle) (get-in @(:state (connections/audio (:connections runtime))) [:run :run-id]))]
            (assert (= 1 epoch) (pr-str epoch))
            (assert same-run)
            (deliver release true)
            (completed! handle input)
            (let [posted (pending runtime)]
              (show/tick! runtime 5010.0)
              (println "RESTART_PROBE" (pr-str {:job job :before before :epoch epoch :opens @opens
                                                :post-restart-mailbox posted :after (view runtime)}))))))
      (finally
        (deliver release true)
        (show/stop! runtime)))))

(defn eof-overlap-probe []
  (let [input (LinkedBlockingQueue.)
        opens (atom 0)
        first-job? (atom true)
        entered (promise)
        release (promise)
        old-delivered (promise)
        finish-job shape/finish-job
        runtime (start-runtime input opens)]
    (try
      (with-redefs [shape/finish-job (fn [job]
                                      (when (compare-and-set! first-job? true false)
                                        (deliver entered (select-keys job [:seq :extractor-generation :window]))
                                        (assert (= true (deref release 30000 ::timeout))))
                                      (finish-job job))]
        (let [old-run (start-input! runtime input)
              old-job (deref entered 15000 ::timeout)]
          (assert (map? old-job) (pr-str {:job old-job :view (view runtime)}))
          (completed! old-run input)
          (assert (not (realized? release)))
          (submit-at! runtime 5000.0 {:op :audio-lfo/configure :lfo-id :bass :config {:band :bass}})
          (submit-at! runtime 5000.0 {:op :audio-lfo/configure :lfo-id :bass :config {:band :full}})
          (let [fresh-run (start-input! runtime input)]
            (completed! fresh-run input)
            (let [fresh-pending (pending runtime)]
              (assert (= (:run-id fresh-run) (:run-id fresh-pending)) (pr-str fresh-pending))
              (add-watch (:audio-input runtime) :observe-old-publication
                         (fn [_ _ _ state]
                           (let [posted (get-in state [:shapes :bass])]
                             (when (= (:run-id old-run) (:run-id posted))
                               (deliver old-delivered (select-keys posted [:status :seq :run-id
                                                                          :extractor-generation :window]))))))
              (deliver release true)
              (let [late (deref old-delivered 5000 ::not-published)]
                (show/tick! runtime 5000.0)
                (println "EOF_OVERLAP_PROBE"
                         (pr-str {:old-job old-job :fresh-pending fresh-pending :late late
                                  :opens @opens :after (view runtime)
                                  :committed-source (get-in @(:state runtime)
                                                            [:model :audio-lfos :lfos :bass :source-seq])})))))))
      (finally
        (deliver release true)
        (remove-watch (:audio-input runtime) :observe-old-publication)
        (show/stop! runtime)))))

(defn continued-restart-probe []
  (let [input (LinkedBlockingQueue.)
        opens (atom 0)
        first-published (promise)
        second-job (promise)
        retired-read (promise)
        release (promise)
        decisions (atom [])
        finish-job shape/finish-job
        runtime (binding [*observe-read* #(when (= % 8400) (deliver retired-read %))]
                  (start-runtime input opens))]
    (try
      (add-watch (:audio-input runtime) :observe-first-shape
                 (fn [_ _ _ state]
                   (when-let [posted (get-in state [:shapes :bass])]
                     (deliver first-published posted))))
      (with-redefs [shape/finish-job (fn [job]
                                      (let [seen (select-keys job [:seq :extractor-generation :window])]
                                        (swap! decisions conj seen)
                                        (when (= 1 (get-in seen [:window :index]))
                                          (deliver second-job seen)
                                          (assert (= true (deref release 30000 ::timeout)))))
                                      (finish-job job))]
        (let [handle (start-input! runtime input)
              first-result (deref first-published 12000 ::timeout)]
          (assert (= 1 (:seq first-result)) (pr-str first-result))
          (show/tick! runtime 5000.0)
          (assert (= 1 (:commits (view runtime))) (pr-str (view runtime)))
          (dotimes [_ 10] (.offer input :block))
          (assert (= 2 (:seq (deref second-job 12000 ::timeout))))
          (assert (= 8400 (deref retired-read 12000 ::timeout)))
          (submit-at! runtime 5010.0 {:op :show/restart})
          (deliver release true)
          (dotimes [_ 20] (.offer input :block))
          (completed! handle input)
          (let [latest (pending runtime)]
            (show/tick! runtime 5010.0)
            (println "CONTINUED_RESTART_PROBE"
                     (pr-str {:opens @opens :worker-jobs @decisions :pending latest
                              :after (view runtime)
                              :committed-source (get-in @(:state runtime)
                                                        [:model :audio-lfos :lfos :bass :source-seq])})))))
      (finally
        (deliver release true)
        (remove-watch (:audio-input runtime) :observe-first-shape)
        (show/stop! runtime)))))

(restart-probe)
(eof-overlap-probe)
(continued-restart-probe)
(shutdown-agents)

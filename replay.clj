(require '[afterglow.control.codecs.push-2 :as push-2]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.controllers.content-browser-display :as catalog]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.show.recovery :as recovery]
         '[tolglow.studio :as studio]
         '[tolglow.studio.display :as display])

(import '[java.nio.file Files]
        '[java.nio.file.attribute FileAttribute]
        '[java.util.concurrent ArrayBlockingQueue TimeUnit]
        '[javax.imageio ImageIO])

(def controls
  {:toggle {:channel 0 :controller 56} :back {:channel 0 :controller 55}
   [:select 0] {:channel 0 :controller 20}
   [:checkpoint :named] {:channel 0 :controller 102}
   [:checkpoint :recovery] {:channel 0 :controller 103}
   :confirm {:channel 0 :controller 104}})

(defn await! [reason f]
  (let [deadline (+ (System/nanoTime) 25000000000)]
    (loop []
      (or (f)
          (if (< (System/nanoTime) deadline)
            (do (Thread/sleep 12) (recur))
            (throw (ex-info "Timed out waiting for replay step" {:step reason})))))))

(defn frame! [^ArrayBlockingQueue queue reason pred]
  (await! reason (fn [] (when-let [frame (.poll queue 40 TimeUnit/MILLISECONDS)]
                          (when (pred frame) frame)))))

(defn checkpoint [{:keys [view]}] (get-in view [:saved-show-catalog :checkpoint :status]))
(defn owner [runtime] (select-keys (:model @(:state runtime)) [:show-id :epoch :master]))

(defn press! [receive channel]
  (receive [0xb0 channel 127])
  (receive [0xb0 channel 0]))

(defn persist-frame! [directory kind run label {:keys [image serial]}]
  (let [filename (str (name kind) "-" (name run) "-" (name label) ".png")]
    (assert (= [960 160] [(.getWidth image) (.getHeight image)]))
    (assert (ImageIO/write image "png" (io/file directory filename)))
    {:file filename :serial serial}))

(defn scenario! [directory kind run]
  (let [push2? (= :push-2 kind)
        target (if push2? :tour :festival)
        target-name (if push2? "Tour rehearsal" "Festival rehearsal")
        temp (.toFile (Files/createTempDirectory "push1219-checkpoint-" (make-array FileAttribute 0)))
        file (io/file temp "checkpoint.transit")
        runtime (show/start! {:workspace-options nil :workers 1 :frame-rate 20
                              :model (assoc (demo/model) :show-id (if push2? :main target) :master 0.37)
                              :recovery {:enabled? (not push2?) :directory temp :interval-ms 40}}
                             (constantly nil))
        server (studio/listen! runtime {:host "127.0.0.1" :port 0})
        origin (str "http://127.0.0.1:" (:port server))
        id (name kind)
        events (atom [])
        t0 (System/nanoTime)
        log! (fn [event data]
               (locking events
                 (let [next-event (merge {:event event :n (inc (count @events))
                                          :ms (double (/ (- (System/nanoTime) t0) 1.0e6))}
                                         data)]
                   (swap! events conj next-event)
                   next-event)))
        registry? #(contains? @(:devices runtime) id)
        opens (atom 0) closes (atom []) callbacks (atom {})
        midi-batches (atom {}) display-opens (atom 0) serial (atom 0)
        frames (ArrayBlockingQueue. 16)
        replacement-opening (promise) owner-gate-armed (promise) release-owner-gate (promise)
        replacement-display-captured (promise) release-display-gate (promise)
        first-pending (atom false) first-restored (atom false)
        display-first? (= run :display-first)
        persisted (atom {})
        gate-worker (atom nil)
        record-frame! (fn [generation {:keys [view] :as frame} complete!]
                        (let [frame (assoc frame :serial (swap! serial inc) :generation generation)
                              status (checkpoint frame)
                              restored? (and (= 2 generation) (= :restored status)
                                             (compare-and-set! first-restored false true))]
                          (when restored?
                            (log! :restored-pixels {:generation generation :registered (registry?)})
                            (deliver replacement-display-captured frame)
                            (when (not display-first?)
                              (assert (= :go (deref release-display-gate 24000 :timeout)))))
                          (complete!)
                          (when (and (= 1 generation) (= :pending status)
                                     (compare-and-set! first-pending false true))
                            (log! :pending-presented {:generation generation :registered (registry?)}))
                          (when restored?
                            (log! :restored-presented {:generation generation :registered (registry?)}))
                          (when-not (.offer frames frame) (.poll frames) (.offer frames frame))))
        options (cond->
                 {:session-id id :schedule! nil :timeout-ms 60000
                  :catalog-controls controls
                  :catalog-saves (if push2? [{:show-id target :name target-name :source-kind :named
                                              :handle :capture/tour :path file}]
                                         [{:show-id target :name target-name :source-kind :recovery
                                           :handle :capture/festival}])
                  :midi {:open! (fn [receive!]
                                  (let [lease (swap! opens inc)]
                                    (swap! callbacks assoc lease receive!)
                                    (log! :midi-open {:lease lease :registered (registry?)})
                                    (when (= 2 lease)
                                      (deliver replacement-opening :go)
                                      (when display-first?
                                        (assert (= :go (deref owner-gate-armed 15000 :timeout)))))
                                    lease))
                         :close! (fn [lease]
                                   (swap! closes conj lease)
                                   (log! :midi-close {:lease lease :registered (registry?)}))
                         :send! (fn [lease packets]
                                  (swap! midi-batches
                                    (fn [counts]
                                      (-> counts
                                          (update-in [lease :batches] (fnil inc 0))
                                          (update-in [lease :messages] (fnil + 0) (count packets))))))}
                  :display-options {:browser-executable "/usr/bin/chromium" :url (str origin "/push-display")
                                    :startup-timeout-ms 60000 :capture-timeout-ms 30000 :max-fps 8
                                    :no-sandbox? true :shutdown-timeout-ms 5000
                                    :sink {:device kind :open! #(swap! display-opens inc) :close! (fn [_])
                                           :render! (fn [generation frame] (record-frame! generation frame (constantly nil)))
                                           :render-with-receipt! record-frame!}}}
                 (not push2?) (assoc :user-mode? true :expression-mode :poly-aftertouch
                                     :layout {:encoders {:level {:channel 0 :controller 71}}
                                              :encoder-touches {:level {:channel 0 :note 0}}}
                                     :encoder-bindings {:level {:param :level}}))
        capture-backend display/process-capture]
    (add-watch (:devices runtime) ::measure
      (fn [_ _ before after]
        (let [old (get before id) current (get after id)]
          (when-not (identical? old current)
            (log! (if current :registry-install :registry-retire)
                  {:generation (if current @opens (count @closes)) :registered (boolean current)})))))
    (try
      (if push2?
        (let [saved (show/create-runtime {:workspace-options nil :workers 1
                                          :model (assoc (demo/model) :show-id target :master 0.37)})]
          (try (show/save-show! saved file) (finally (show/stop! saved))))
        (await! :working-recovery #(contains? (:available (show/recovery-status runtime)) :recovery)))
      (recovery/close! @(:recovery runtime))
      (assert (= :accepted (:status (deref (show/submit! runtime {:op :master/set :value 0.91}) 10000 {}))))
      (when display-first?
        (reset! gate-worker
          (future
            (when (= :go (deref replacement-opening 45000 :timeout))
              (locking (:lock runtime)
                (log! :owner-lock-held {:registered (registry?)})
                (deliver owner-gate-armed :go)
                (deref release-owner-gate 45000 :timeout))))))
      (with-redefs [display/process-capture
                    (fn [opts] (update (capture-backend opts) :capture!
                                 (fn [capture!] (fn [handle view] {:view view :image (capture! handle view)}))))]
        (let [old-device (catalog/connect-device! runtime kind options)
              old-input (get @callbacks 1)
              before (owner runtime)]
          (when push2?
            (doseq [i (range 128)] (old-input (assoc (push-2/palette-write 0 i [0 0 0 0]) 6 4)))
            (old-input (push-2/sysex 0 [0x09])))
          (frame! frames :initial-frame #(nil? (get-in % [:view :saved-show-catalog])))
          (press! old-input 56)
          (frame! frames :catalog #(get-in % [:view :saved-show-catalog :rows 0]))
          (press! old-input 20)
          (frame! frames :preview #(get-in % [:view :saved-show-catalog :preview]))
          (press! old-input (if push2? 102 103))
          (frame! frames :ready #(= :ready (checkpoint %)))
          (press! old-input 104)
          (let [pending (frame! frames :pending #(= :pending (checkpoint %)))]
            (swap! persisted assoc :pending (persist-frame! directory kind run :pending pending)))
          (let [captured (deref replacement-display-captured 35000 ::no-restored-frame)]
            (assert (map? captured) (pr-str {:kind kind :run run :events @events}))
            (assert (= {:show-id target :epoch (inc (:epoch before)) :master 0.37} (owner runtime)))
            (assert (= [1] @closes))
            (if display-first?
              (let [presented (frame! frames :presented-before-registry #(= :restored (checkpoint %)))]
                (assert (not (registry?)) (pr-str @events))
                (log! :seen-without-session {:generation (:generation presented) :registered false})
                (swap! persisted assoc :restored (persist-frame! directory kind run :restored presented))
                (deliver release-owner-gate :go))
              (do
                (await! :registered-before-presentation registry?)
                (assert (not-any? #(= :restored-presented (:event %)) @events))
                (log! :seen-registered-before-ack {:registered true})
                (deliver release-display-gate :go)
                (let [presented (frame! frames :presented-after-registry #(= :restored (checkpoint %)))]
                  (swap! persisted assoc :restored (persist-frame! directory kind run :restored presented)))))
            (let [replacement (await! :replacement-key #(get @(:devices runtime) id))]
              (assert (not (identical? replacement old-device)))
              (assert (= [2 [1]] [@opens @closes])))
            (let [fresh-input (get @callbacks 2)]
              (assert (and (ifn? fresh-input) (not (identical? old-input fresh-input))))
              (log! :retired-back {:lease 1})
              (press! old-input 55)
              (let [after-old @serial]
                (frame! frames :retired-input-inert #(and (> (:serial %) after-old) (= :restored (checkpoint %))))
                (log! :retired-back-inert {:lease 1})
                (let [before-fresh @serial]
                  (log! :replacement-back {:lease 2 :registered (registry?)})
                  (press! fresh-input 55)
                  (let [returned (frame! frames :fresh-input-back
                                    #(and (> (:serial %) before-fresh) (= 2 (:generation %))
                                          (nil? (get-in % [:view :saved-show-catalog]))))]
                    (swap! persisted assoc :returned (persist-frame! directory kind run :returned returned))
                    (log! :replacement-returned-live {:lease 2 :registered (registry?)}))))))))
      {:profile kind :gate run :before-epoch 0 :after (owner runtime)
       :midi-opens @opens :midi-closes-before-teardown @closes
       :midi-output (into {} (map (fn [[lease counts]] [(str lease) counts])) @midi-batches)
       :frames @persisted :events @events}
      (finally
        (deliver replacement-opening :abort)
        (deliver owner-gate-armed :abort)
        (deliver release-owner-gate :go)
        (deliver release-display-gate :go)
        (when-let [worker @gate-worker] (deref worker 2000 nil))
        (remove-watch (:devices runtime) ::measure)
        (show/stop! runtime)
        ((:stop! server))
        (doseq [entry (reverse (file-seq temp))] (io/delete-file entry))))))

(let [[output tolglow-pin afterglow-pin gate] *command-line-args*
      directory (doto (io/file output) .mkdirs)
      gates (if (= gate "all") [:display-first :registration-first] [(keyword gate)])
      result (atom {:tolglow tolglow-pin :afterglow afterglow-pin :scenarios []})]
  (assert (.isFile (io/file "resources/studio/js/manifest.edn")) "Optimized Studio is required")
  (try
    (doseq [kind [:push-2 :push-3] run gates]
      (println "Replay" kind run)
      (flush)
      (swap! result update :scenarios conj (scenario! directory kind run))
      (spit (io/file directory "report.json") (json/write-str @result)))
    (finally (shutdown-agents))))

(require '[clojure.pprint :as pprint]
         '[tolglow.rehearsal :as rehearsal]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])

(defn trace-take [script options]
  (let [real-tick show/tick!
        real-callbacks show/audio-callbacks
        real-attach recorder/attach!
        tick-entries (atom [])
        feature-entries (atom [])
        attached (atom nil)]
    (let [take (with-redefs [show/tick! (fn [rt time-ms & [slot]]
                                         (let [before (get-in @(:state rt) [:model :frame-number] 0)
                                               result (real-tick rt time-ms slot)
                                               {:keys [model status]} @(:state rt)
                                               tail (get-in model [:routing :ports "stem/bass/level"])]
                                           (swap! tick-entries conj {:driver-time-ms time-ms
                                                                     :beat (get-in model [:transport :beat])
                                                                     :frame-before before :frame-after (:frame-number model)
                                                                     :render-error (:error status)
                                                                     :observed-at-ms (:observed-at-ms tail)
                                                                     :observed-value (:value tail)})
                                           result))
                             show/audio-callbacks (fn [rt]
                                                    (let [callbacks (real-callbacks rt)]
                                                      (update callbacks :features!
                                                              (fn [offer!]
                                                                (fn [features]
                                                                  (swap! feature-entries conj
                                                                         {:observed-time-ms (:time-ms features)
                                                                          :queued-at-beat (get-in @(:state rt) [:model :transport :beat])
                                                                          :bass (get-in features [:stems :bass :level])})
                                                                  (offer! features))))))
                             recorder/attach! (fn [rt opts]
                                                (let [handle (real-attach rt opts)]
                                                  (reset! attached handle)
                                                  handle))]
                 (rehearsal/run-take script options))]
      {:take take :ticks @tick-entries :features @feature-entries
       :progress (some-> @attached recorder/progress)})))

(defn summarize-frame [frame]
  (assoc (select-keys frame [:beat :t :dmx-hash])
         :verse-wash (into {} (keep (fn [[id entry]]
                                      (when (= :verse-wash (:cue-id entry))
                                        [id (get-in entry [:params :level])]))) (:instances frame))))

(defn around [beat trial]
  (let [near? #(<= (Math/abs (- (double %) beat)) 0.375)]
    {:frames (mapv summarize-frame (filter #(near? (:beat %)) (get-in trial [:take :frames])))
     :owner-ticks (filterv #(near? (:beat %)) (:ticks trial))
     :capture-blocks (filterv #(near? (:queued-at-beat %)) (:features trial))}))

(defn render-fault-control []
  (let [section (assoc (first passage/concert-sections) :bars 1)
        script (assoc (passage/concert 670 :b {:sections [section] :agent-lag-beats 8})
                      :onsets [{:stem :kick :beat 0.0} {:stem :snare :beat 0.0}]
                      :levels [] :gestures [] :routes {:onsets {:kick :kick-hit :snare :snare-hit}})
        render-var (ns-resolve 'tolglow.show 'render-frame)
        render-original @render-var
        source (with-redefs-fn {render-var (fn [rt previous model t options]
                                            (if (== t 250.0)
                                              (throw (ex-info "Injected render fault" {:time-ms t}))
                                              (render-original rt previous model t options)))}
                 #(trace-take script {:record-signals? true :max-frames 5}))
        bundle (get-in source [:take :signal-tracks])
        replay (trace-take script {:signal-tracks bundle :max-frames 5})
        summarize (fn [trial]
                    (mapv (fn [{:keys [beat dmx-hash instances]}]
                            {:beat beat :digest dmx-hash
                             :cue-starts (into {} (map (fn [[_ instance]]
                                                       [(:cue-id instance) (:started-at-beat instance)])) instances)})
                          (get-in trial [:take :frames])))
        source-frames (summarize source)
        replay-frames (summarize replay)
        source-faults (filterv :render-error (:ticks source))
        source-after (get source-frames 2)
        replay-earlier (get replay-frames 1)]
    (assert (= [0.5] (mapv :beat source-faults)))
    (assert (= {:kick-hit 0.75 :snare-hit 0.75} (:cue-starts source-after)))
    (assert (= {:kick-hit 0.5 :snare-hit 0.5} (:cue-starts replay-earlier)))
    {:source-owner-faults source-faults
     :source-frames source-frames :replay-frames replay-frames
     :recording (select-keys (:recording bundle) [:frames :frames-dropped :truncated?])
     :onset-rows (into {} (map (fn [id] [id (:rows (tracks/track bundle id))]))
                      ["event/stem/kick/onset" "event/stem/snare/onset"])}))

(defn queue-pressure-candidate []
  (require 'tolglow.signal-tracks-test)
  (let [fixture (fn [id] (ns-resolve 'tolglow.signal-tracks-test id))
        script ((fixture 'pressure-passage))
        run (fixture 'run-with-full-signal-queue)
        {:keys [take boundary]} (run script nil)
        bundle (:signal-tracks take)
        replay (rehearsal/run-take script {:signal-tracks bundle :max-frames 7})
        same-time (run (assoc script :agent-lag-beats 0) nil)
        failure (run script (ex-info "Injected writer fault" {}))]
    {:queue-boundary boundary
     :recording (select-keys (:recording bundle) [:frames :frames-dropped :truncated?])
     :bass-rows (:rows (tracks/track bundle "stem/bass/level"))
     :replay-matches? (= (:frames take) (:frames replay))
     :same-time-agent-boundary (:boundary same-time)
     :same-time-agent-receipts (get-in same-time [:take :agent 0 :receipts])
     :writer-fault {:boundary (:boundary failure) :message (some-> (:error failure) ex-message)
                    :errors (:errors (ex-data (:error failure)))}}))


(require '[tolglow.event-subscribers :as subscribers]
         '[tolglow.events.callbacks :as callbacks])

(def ^:dynamic *owner-tick* nil)

(defn onset-key [event]
  (let [data (:data event event)]
    (when (= :audio/onset (:type event))
      [(:stem data) (:beat data) (:time-ms data) (get-in event [:time :beat])])))

(defn runs [model]
  (mapv (fn [{:keys [id steps index event subscriber due-beat waiting? scheduled anchor]}]
          [id (or subscriber (:event-id scheduled)) (:op (get steps index)) due-beat
           (or anchor :relative) waiting? (onset-key event)])
        (get-in model [:event-subscribers :runs])))

(defn note! [k v] (when *owner-tick* (vswap! *owner-tick* assoc k v)))

(defn collect [script options]
  (let [trace (atom [])
        offered (atom [])
        tick! show/tick!
        callback-provider show/audio-callbacks
        admit subscribers/admit
        advance subscribers/advance
        callback-results callbacks/results
        render-var (ns-resolve 'tolglow.show 'render-frame)
        render @render-var
        take (with-redefs-fn
               {#'show/tick!
                (fn [rt t & [slot]]
                  (let [before (:model @(:state rt))
                        row (volatile! {:time-ms t :before-frame (:frame-number before 0)
                                        :before-beat (get-in before [:transport :beat])
                                        :input-audio (into [] (keep onset-key) (:events @(:audio-input rt)))
                                        :queue-size (.size ^java.util.Collection (:queue rt))})]
                    (binding [*owner-tick* row]
                      (try
                        (tick! rt t slot)
                        (finally
                          (let [{:keys [model status]} @(:state rt)]
                            (swap! trace conj
                                   (assoc @row :after-frame (:frame-number model)
                                               :after-beat (get-in model [:transport :beat])
                                               :status-error (or (:error status) (:event-dispatch-error status))
                                               :commit-audio-count (get-in model [:variables :audio :event-count] 0)
                                               :callback-jobs-after (count @(get-in rt [:event-callbacks :jobs]))))))))))
                #'show/audio-callbacks
                (fn [rt]
                  (update (callback-provider rt) :events!
                          (fn [offer]
                            (fn [events]
                              (let [accepted (offer events)]
                                (swap! offered conj {:frame (get-in @(:state rt) [:model :frame-number])
                                                     :beat (get-in @(:state rt) [:model :transport :beat])
                                                     :accepted accepted :events (into [] (keep onset-key) events)})
                                accepted)))))
                #'subscribers/admit
                (fn [model events]
                  (let [result (admit model events)]
                    (note! :onset-admission (vec (keep-indexed
                                                 (fn [i event]
                                                   (when-let [key (onset-key event)]
                                                     [key (get-in result [:deliveries i])]))
                                                 events)))
                    (note! :runs-after-admission (runs (:model result)))
                    result))
                #'subscribers/advance
                (fn [model t results host]
                  (note! :runs-before-advance (runs model))
                  (let [result (advance model t results host)]
                    (note! :runs-after-advance (runs result))
                    (note! :last-step-error (get-in result [:event-subscribers :last-error]))
                    result))
                #'callbacks/results
                (fn [service]
                  (let [results (callback-results service)]
                    (note! :callback-state [(count @(:jobs service)) (keys results)])
                    results))
                render-var
                (fn [& args]
                  (try (apply render args)
                       (catch Exception error
                         (note! :render-exception {:class (.getName (class error))
                                                  :message (.getMessage error) :data (ex-data error)
                                                  :stack (mapv str (take 18 (.getStackTrace error)))})
                         (throw error))))}
               #(trace-take script options))]
    (assoc take :scheduler @trace :offered @offered)))

(defn frame-diff [take-a take-b]
  (keep-indexed (fn [i [a b]] (when (not= a b)
                                {:index i :beat (:beat a) :time-ms (:t a)
                                 :digests [(:dmx-hash a) (:dmx-hash b)]
                                 :starts (mapv #(into {} (map (fn [[id v]] [id [(:cue-id v) (:started-at-beat v)]])
                                                              (:instances %))) [a b])}))
                (map vector (get-in take-a [:take :frames]) (get-in take-b [:take :frames]))))

(defn trace-summary [run focus]
  (let [ticks (:scheduler run)
        same-time (filterv (fn [group] (> (count group) 1)) (partition-by :time-ms ticks))
        errors (filterv #(or (:status-error %) (:render-exception %)) ticks)]
    {:normal-visible-frames (count (get-in run [:take :frames]))
     :ticks (count ticks)
     :offered-onsets (reduce + (map (comp count :events) (:offered run)))
     :failed-offers (filterv #(not (:accepted %)) (:offered run))
     :owner-onset-consumptions (reduce + (map (comp count :input-audio) ticks))
     :onset-admissions (reduce + (map (comp count :onset-admission) ticks))
     :callback-steps (distinct (filter #(= :callback (nth % 2)) (mapcat :runs-after-admission ticks)))
     :positive-callback-jobs (count (filter (comp pos? :callback-jobs-after) ticks))
     :same-time-ticks (mapv (fn [group] {:time-ms (:time-ms (first group)) :count (count group)
                                        :before-beat (:before-beat (first group))
                                        :owner-queue-sizes (mapv :queue-size group)
                                        :relative-steps (distinct (filter #(= :relative (nth % 4)) (mapcat :runs-before-advance group)))})
                           same-time)
     :errors errors :recorder-progress (:progress run)
     :around-focus (filterv (fn [tick] (some #(<= (Math/abs (- (double (:after-beat tick)) %)) 0.26) focus)) ticks)}))

(require '[clojure.test :as tests] 'tolglow.signal-tracks-test)
(def prelude
  '[a-rehearsal-keeps-the-original-port-beat-when-the-recorder-queue-fills
    agent-ticks-at-the-same-beat-also-wait-for-the-signal-queue
    a-writer-fault-under-pressure-refuses-the-rehearsal-recording
    a-blocked-track-writer-does-not-delay-committed-frames
    replay-applies-distinct-writes-on-one-track-at-the-same-beat
    replay-preserves-an-integer-parameter-write])
(let [counters (ref tests/*initial-report-counters*)]
  (binding [tests/*report-counters* counters]
    (tests/test-vars (mapv #(ns-resolve 'tolglow.signal-tracks-test %) prelude)))
  (prn :context-tests @counters)
  (flush))

(try
  (let [script (passage/concert 670 :b)
        attempts (parse-long (or (first *command-line-args*) "3"))]
    (doseq [attempt (range 1 (inc attempts))]
      (let [source (collect script {:record-signals? true})
            bundle (get-in source [:take :signal-tracks])
            replay (collect script {:signal-tracks bundle})
            differences (vec (frame-diff source replay))
            focus (distinct (into (if (seq differences) [(:beat (first differences))] []) [5.5 39.5 66.75 91.5]))]
        (prn {:attempt attempt :source (trace-summary source focus) :replay (trace-summary replay focus)
              :recorded-event-rows (into {} (for [id ["event/stem/kick/onset" "event/stem/snare/onset"]]
                                               [id (count (:rows (tracks/track bundle id)))]))
              :differences (count differences) :first-difference (first differences)})
        (flush))))
  (finally (shutdown-agents)))

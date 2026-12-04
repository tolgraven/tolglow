(ns tolglow.qa.timeline
  "Preview-only synthetic show for the musical timeline browser check (#646).
  It runs the real owner, scheduler, capture worker and section analyzer on
  generated PCM that follows the show transport. No device, port or provider is
  opened except the loopback web server.

  lein run -m tolglow.qa.timeline <port> <control-dir>

  Choose a port other than 4190: Node's fetch refuses it as an unsafe port.

  Files in the control directory steer the scenario while it runs:
  `match-off` stops the simulated recording match, `match-boundary` limits it
  to the next eight seconds of the recording, `feel` selects Squares for the
  track-feel slot, and `stop` shuts the show down. Create `waveform-study`
  before starting the host to use a 16-minute recording with waveform bins.
  Create `matched-budget` before starting to use a fixed lit Room while the
  timeline, capture, and scheduler continue running."
  (:require [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.integrations.reference-position :as position]
            [tolglow.show :as show])
  (:import [java.io File]
           [java.util Random]))

(def ^:private sample-rate 48000.0)

(def ^:private section-beats 16)

(def ^:private planner {:adapter :agent :session-id "qa-planner"})

(def ^:private operator {:adapter :repl :session-id "qa-operator"})

(defn- show-time
  "Current time on the show's own clock, the clock the capture worker stamps."
  [runtime]
  (let [{:keys [origin-nanos time-ms]} @(:clock runtime)]
    (+ time-ms (/ (- (System/nanoTime) origin-nanos) 1.0e6))))

(defn- beat-at [{:keys [beat bpm time-ms playing?]} at-ms]
  (if (false? playing?) beat (+ beat (* (- at-ms time-ms) (/ bpm 60000.0)))))

;; Synthetic input ---------------------------------------------------------------

(defn- voice
  "One PCM sample for a musical position. Each section alternates two bass
  notes in the opposite order from the last, so the causal section analyzer
  confirms a bass-pattern change every `section-beats`. A mid stab and noise
  hats give the frequency-coloured waveform something to show."
  [beat seconds ^Random noise]
  (let [index (long (Math/floor beat))
        fraction (- beat index)
        section (quot index section-beats)
        notes (if (even? section) [48.0 84.0] [84.0 48.0])
        hz (nth notes (mod index 2))
        bass (* 0.34 (+ 0.6 (* 0.4 (Math/exp (* -4.0 fraction)))) (Math/sin (* 2.0 Math/PI hz seconds)))
        stab (if (odd? index)
               (* 0.3 (Math/exp (* -6.0 fraction)) (Math/sin (* 2.0 Math/PI 660.0 seconds)))
               0.0)
        half (- (* 2.0 beat) (Math/floor (* 2.0 beat)))
        hat (* 0.22 (Math/exp (* -18.0 half)) (- (* 2.0 (.nextDouble noise)) 1.0))]
    (+ bass stab hat)))

(defn- write-frames! [^bytes out offset start frames started-at-ms transport noise]
  (dotimes [i frames]
    (let [seconds (/ (+ start i) sample-rate)
          at-ms (+ started-at-ms (* 1000.0 seconds))
          value (voice (beat-at transport at-ms) seconds noise)
          pcm (long (* 32767.0 (max -1.0 (min 1.0 value))))
          at (+ offset (* 2 i))]
      (aset-byte out at (unchecked-byte (bit-and pcm 255)))
      (aset-byte out (inc at) (unchecked-byte (bit-shift-right pcm 8)))))
  (* 2 frames))

(defn paced-source
  "Open a mono signed-16 timeline input. Capture and synthesis share the show
  time of sample zero. Each read takes a fresh transport snapshot for tempo
  and playback changes. Delivery latency never shifts the sample clock."
  [now-ms transport-fn]
  (fn [_config]
    (let [started-at-ms (double (now-ms))
          origin (System/nanoTime)
          frames (atom 0)
          noise (Random. 646)
          closed? (atom false)]
      {:description {:name "Synthetic timeline input" :format :signed-16-pcm}
       :started-at-ms started-at-ms
       :read! (fn [^bytes out offset length]
                (let [count (quot length 2)
                      start @frames
                      due (+ origin (long (* 1.0e9 (/ (+ start count) sample-rate))) 4000000)]
                  (loop []
                    (let [wait (- due (System/nanoTime))]
                      (when (and (pos? wait) (not @closed?))
                        (Thread/sleep (long (max 1 (quot wait 1000000))))
                        (recur))))
                  (if @closed?
                    -1
                    (let [written (write-frames! out offset start count started-at-ms (transport-fn) noise)]
                      (swap! frames + count)
                      written))))
       :close! #(reset! closed? true)})))

;; Synthetic matched recording ----------------------------------------------------------

(def ^:private track-bpm 120.0)

(def ^:private track-hours
  "Length of the synthetic recording. The match follows the transport beat, so
  the forecast lasts this long at 120 BPM and longer at a slower tempo. It was
  96 sections, 12.8 minutes: past that end the timeline correctly showed no
  predicted section, and every browser check on an older host failed (#801)."
  4)

(defn- recording-waveform [duration-ms]
  (let [bins-per-beat 4
        frames-per-bin (long (/ (* sample-rate 60.0) track-bpm bins-per-beat))
        frames (long (* duration-ms (/ sample-rate 1000.0)))
        pattern (mapv (fn [index]
                        (let [beat (quot index bins-per-beat)
                              phase (/ (double (mod index bins-per-beat)) bins-per-beat)
                              low (* (if (even? (quot beat section-beats)) 0.45 0.32)
                                     (+ 0.45 (* 0.55 (Math/exp (* -5.0 phase)))))
                              mid (if (odd? beat) (* 0.29 (Math/exp (* -6.0 phase))) 0.03)
                              high (if (even? index) 0.16 0.04)
                              peak (+ low mid high)
                              rms (Math/sqrt (* 0.5 (+ (* low low) (* mid mid) (* high high))))]
                          [(- peak) peak rms low mid high]))
                      (range (* 2 section-beats bins-per-beat)))]
    {:provenance {:sample-rate-hz (long sample-rate) :frames frames}
     :waveform {:version 1 :frames-per-bin frames-per-bin
                :bins (into [] (take (quot frames frames-per-bin)) (cycle pattern))}}))

(defn- track-profile
  "Version 1 profiles of the same synthetic music in alternating families."
  [waveform?]
  (let [section-ms (* section-beats (/ 60000.0 track-bpm))
        duration-ms (if waveform? (* 16 60 1000.0) (* track-hours 3600000.0))
        sections (long (Math/ceil (/ duration-ms section-ms)))]
    (cond-> {:version 1 :reference {:id "qa:timeline-track" :version "qa:1"}
             :duration-ms (* sections section-ms)
             :sections (mapv (fn [index]
                               (cond-> {:id index :family-id (mod index 2)
                                        :start-position-ms (* index section-ms) :end-position-ms (* (inc index) section-ms)
                                        :start-beat (double (* index section-beats))
                                        :boundary-kind (if (zero? index) :file-start :confirmed-change)
                                        :boundary-confidence (if (zero? index) 1.0 (+ 0.6 (* 0.1 (mod index 4))))}
                                 (pos? index) (assoc :features {:signature {:bass-notes [(if (even? index) 48 84)]}})))
                             (range sections))}
      waveform? (merge (recording-waveform duration-ms)))))

(defn- match-loop
  "Publish a simulated match of the live music against the profile every 100
  ms: the recording position that corresponds to the transport beat, and the
  playback rate the current tempo implies. Each match carries a hard end
  position. The boundary marker fixes a shorter end until it is removed."
  [runtime running? profile ^File directory]
  (let [{:keys [provenance alignment-options now-ms! publish!]} (show/section-reference-callbacks runtime)
        recording-end (double (:duration-ms profile))
        off (File. directory "match-off")
        limit (File. directory "match-boundary")]
    (loop [state (position/new-state provenance alignment-options) boundary-ms nil]
      (when @running?
        (Thread/sleep 100)
        (let [{:keys [beat bpm]} (get-in @(:state runtime) [:model :transport])
              position-ms (* beat (/ 60000.0 track-bpm))
              boundary-ms (when (.exists limit)
                            (or boundary-ms (min recording-end (+ position-ms 8000.0))))
              end-ms (or boundary-ms recording-end)]
          (if (or (.exists off) (>= position-ms end-ms))
            (recur state boundary-ms)
            (let [now (now-ms!)
                  observation {:type :match :provenance provenance :occurrence (:occurrence state) :observed-at-ms now
                               :match {:reference (:reference profile) :position-ms position-ms
                                       :rate (/ bpm track-bpm) :score 0.93 :until-position-ms end-ms}}
                  next-state (try (position/advance state now observation)
                                  (catch clojure.lang.ExceptionInfo _ state))]
              (publish! next-state)
              (recur next-state boundary-ms))))))))

;; Scheduled content -----------------------------------------------------------------

(defn- plan
  "Events for the eight bars after `bar`, posted the way an agent plans a
  phrase: launches, sets, ramps with different curves, one action that cannot
  match anything and one the planner will withdraw."
  [bar tag]
  (let [id #(str tag "-" %)
        colour (nth [:ember :indigo :sage :amber :orchid :ice] (mod (quot bar 8) 6))]
    [{:id (id "wash") :label (str "Wash " (name colour)) :op :cue/launch :cue-id colour
      :launch {:mode :one-shot :duration {:bars 4}} :at {:bar (+ bar 1)}}
     {:id (id "swell") :label "Swell" :op :param/ramp :cue-id :breathe :param :level
      :to 1.0 :over {:bars 3} :curve :ease-in-out :at {:bar (+ bar 1)}}
     {:id (id "accent") :label "Accent" :op :cue/launch :cue-id :flash :launch {:mode :one-shot}
      :at {:bar (+ bar 2) :beat 2}}
     {:id (id "period") :label "Faster pulse" :op :param/set :cue-id :breathe :param :period :value 2
      :at {:bar (+ bar 3)}}
     {:id (id "phrase") :op :variable/set :variable :qa/phrase :value (quot bar 4) :at {:bar (+ bar 4)}}
     {:id (id "pull") :label "Pull back" :op :param/ramp :cue-id :breathe :param :level
      :to 0.25 :over {:bars 2} :curve {:type :cubic-bezier :points [0.1 0.9 0.2 1.0]} :at {:bar (+ bar 4) :beat 2}}
     {:id (id "ghost") :label "Missing target" :op :instance/end :select {:ids ["no-such-instance"]}
      :at {:bar (+ bar 5)}}
     {:id (id "spot") :label "Solitary" :op :cue/launch :cue-id :spot :launch {:mode :one-shot}
      :at {:bar (+ bar 6)}}
     {:id (id "slow") :label "Slow pulse" :op :param/set :cue-id :breathe :param :period :value 8
      :at {:bar (+ bar 7)}}
     {:id (id "settle") :label "Settle" :op :param/ramp :cue-id :breathe :param :level
      :to 0.6 :over {:beats 6} :curve :ease-out :at {:bar (+ bar 7)}}
     {:id (id "dropped") :label "Second thoughts" :op :cue/launch :cue-id :moon :at {:bar (+ bar 7) :beat 2}}]))

(defn- report! [what reply]
  (let [receipt (deref reply 5000 {:status :pending})]
    (when-not (= :accepted (:status receipt))
      (println "timeline-qa" what (pr-str (select-keys receipt [:status :message :details])))
      (flush))
    receipt))

(defn- fixed-room-model [model]
  ;; The higher-priority constant look holds the rendered attributes while
  ;; the ordinary scheduled cues continue to play and populate the Timeline.
  (let [id :qa/timeline-budget-light]
    (-> model
        (assoc-in [:registry :effects id]
                  {:id id :version 1 :name "Timeline QA fixed look" :params {}
                   :outputs {:color (demo/constant [0.8 0.4 0.16]) :dimmer (demo/constant 0.45)
                             :pan (demo/constant 0.48) :tilt (demo/constant 0.52)}})
        (assoc-in [:registry :cues id]
                  {:id id :version 1 :name "Timeline QA fixed look" :effect-id id :priority 127 :params {}}))))

(defn- post-block! [runtime base matched-budget?]
  (let [tag (str "b" base)]
    (report! "plan" (show/post-events! runtime (plan base tag) {:source planner}))
    (report! "operator" (show/post-events!
                         runtime
                         [{:id (str tag "-dip") :label (if matched-budget? "Master hold" "Master dip")
                           :op :param/ramp :target :master :to (if matched-budget? 1.0 0.7)
                           :over {:beats 2} :curve :sine :at {:bar (+ base 5) :beat 2}}
                          {:id (str tag "-restore") :label "Master up" :op :master/set :value 1.0
                           :at {:bar (+ base 6) :beat 2}}]
                         {:source operator}))
    (report! "withdraw" (show/submit! runtime {:op :schedule/cancel :event-ids [(str tag "-dropped")] :source planner}))))

(defn- direct!
  "Keep the queue stocked eight bars ahead, and act like the people around it:
  the operator dips and restores the master, the planner withdraws one event."
  [runtime running? matched-budget?]
  (loop [base nil]
    (when @running?
      (Thread/sleep 250)
      (let [{:keys [beat meter]} (get-in @(:state runtime) [:model :transport])
            bar (long (Math/floor (/ beat (:beats-per-bar meter 4))))]
        (cond
          (nil? base) (do (post-block! runtime (inc bar) matched-budget?) (recur (inc bar)))
          (>= bar (- base 1)) (do (post-block! runtime (+ base 8) matched-budget?) (recur (+ base 8)))
          :else (recur base))))))

(defn- follow-controls! [runtime running? ^File directory]
  (loop [shown? false]
    (when @running?
      (Thread/sleep 200)
      (let [wanted? (.exists (File. directory "feel"))]
        (when (not= wanted? shown?)
          ;; The built-in Squares personality: a colour, a split and a colour.
          (show/submit! runtime :personality (if wanted? {:op :select :id :squares} {:op :clear})))
        (when (.exists (File. directory "stop")) (reset! running? false))
        (recur wanted?)))))

(defn- accepted! [reply]
  (let [receipt (deref reply 5000 {:status :pending})]
    (when-not (= :accepted (:status receipt))
      (throw (ex-info "Timeline QA setup was not accepted" {:receipt receipt})))
    receipt))

(defn -main [& [port control-dir]]
  (let [directory (File. (str control-dir))
        matched-budget? (.exists (File. directory "matched-budget"))
        profile (track-profile (.exists (File. directory "waveform-study")))
        runtime-ref (atom nil)
        running? (atom true)
        open-source (paced-source #(show-time @runtime-ref)
                                  #(get-in @(:state @runtime-ref) [:model :transport]))
        runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                             :show {:model (cond-> (demo/model) matched-budget? fixed-room-model)
                                    :workspace-options nil :recovery false
                                    :audio-options {:open-source! open-source}
                                    :section-patterns {:enabled? true :patterns [:qa/a :qa/b] :on :bar}
                                    :section-reference {:profile profile
                                                        :provenance {:source-id :qa/deck :session-id "qa-1"
                                                                     :clock-id :host}}}
                             :web-server {:host "127.0.0.1" :port (Long/parseLong (str port))}})
        spawn (fn [name task]
                (doto (Thread. ^Runnable (fn [] (try (task)
                                                     (catch InterruptedException _)
                                                     (catch Throwable error (.printStackTrace error))))
                               ^String name)
                  (.setDaemon true) (.start)))]
    (reset! runtime-ref runtime)
    (try
      (.mkdirs directory)
      (doseq [scope [:lighting-activity :lighting-budget]]
        (accepted! (show/submit! runtime :settings {:scope scope :values {:enabled? true}})))
      (when matched-budget?
        (accepted! (show/submit! runtime {:op :master/set :value 1.0 :source operator}))
        (accepted! (show/submit! runtime {:op :cue/launch :cue-id :qa/timeline-budget-light
                                          :launch {:mode :persistent} :source operator})))
      (accepted! (show/submit! runtime {:op :cue/launch :cue-id :breathe :launch {:mode :persistent} :source operator}))
      (accepted! (show/register-event-subscriber!
                  runtime {:id :qa/phrase-accent :match {:type :clock/phrase}
                           :actions [{:op :cue/launch :select {:ids [:flash] :pick :first}
                                      :launch {:mode :one-shot} :delay {:beats 3}}]}))
      (show/audio-action! runtime :start {:default? true :sample-rate sample-rate :channels 1 :block-frames 480
                                          :analyzer-options {:sections {:beats-per-window 2}}})
      (spawn "timeline-qa-director" #(direct! runtime running? matched-budget?))
      (spawn "timeline-qa-match" #(match-loop runtime running? profile directory))
      (when matched-budget?
        (spit (File. directory "matched-budget-runtime") (:runtime-id (show/snapshot runtime))))
      (println "timeline-qa ready" (get-in runtime [:application :modules :web-server :port]))
      (flush)
      (follow-controls! runtime running? directory)
      (finally
        (reset! running? false)
        (app/stop! runtime)
        (shutdown-agents)))))

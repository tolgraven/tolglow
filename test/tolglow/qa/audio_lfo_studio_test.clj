(ns tolglow.qa.audio-lfo-studio-test
  "The audio LFO browser check's paced input (#878) through the real capture
  worker and shape worker, on the wall clock. Its passage must sit on the transport's bar lines
  as the capture timestamps them, or the cycle-mode LFO, which reads the band
  just before each bar line, hears the next bar's first note."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.audio-lfo :as lfo]
            [tolglow.audio.capture :as capture]
            [tolglow.audio.fixtures :as fixtures]
            [tolglow.qa.audio-lfo-studio :as studio]
            [tolglow.qa.timeline :as timeline]))

(defn- first-whole-bar
  "The first whole bar's extraction from the paced input through the real
  capture and shape workers, with the capture's transport clock-late-ms
  behind the transport the passage plays to."
  [bpm clock-late-ms]
  (let [sample-rate 48000.0
        config {:extract :cycle :band :full :morph {:bars 2} :smoothing 0.25}
        specs (lfo/extractor-specs (lfo/configure {:transport {:beat 0.0 :bpm bpm :playing? true :meter {:beats-per-bar 4}}}
                                                  {:lfo-id :synth-cycle :config config}))
        passage (fixtures/passage :delay-synth {:bpm bpm :bars 4 :sample-rate sample-rate})
        origin (System/nanoTime)
        ;; A show clock that is not the JVM's monotonic clock, as in a show.
        now-ms #(+ 5000.0 (/ (- (System/nanoTime) origin) 1.0e6))
        ;; The first bar line is 500 ms after the clock starts, so a slow
        ;; runner that opens the source late still sees it.
        transport {:beat (- 4.0 (* 0.5 (/ bpm 60.0))) :time-ms 5000.0
                   :bpm bpm :playing? true :meter {:beats-per-bar 4} :source :manual}
        late (update transport :beat - (* clock-late-ms (/ bpm 60000.0)))
        shapes (promise)
        manager (capture/create-manager {:now-ms now-ms
                                         :open-source! (studio/paced-source now-ms (constantly transport) passage bpm
                                                                            (constantly false))})]
    (try
      (capture/start! manager {:default? true :sample-rate sample-rate :channels 1 :block-frames 480}
                      {:events! (constantly true) :clock! (constantly late)
                       :shape-specs! (constantly specs) :shapes! #(deliver shapes %)})
      (:synth-cycle (deref shapes 10000 nil))
      (finally (capture/close! manager)))))

(deftest the-paced-input-keeps-the-passage-on-the-captured-bar-lines
  (let [extraction (first-whole-bar 120.0 0.0)]
    (testing "the first whole bar closes on the transport's bar grid"
      (let [{:keys [start-beat end-beat]} (:window extraction)]
        (is (= 4.0 (- (double (or end-beat 0.0)) (double (or start-beat 0.0)))) (pr-str extraction))
        (is (and (number? start-beat) (<= 4.0 start-beat) (zero? (mod start-beat 4.0))) (pr-str (:window extraction)))))
    (testing "the bar's last note, 82.5 Hz, is found with the default confidence"
      (is (= :ok (:status extraction)) (pr-str (dissoc extraction :shape :input)))
      (is (<= 0.8 (or (:confidence extraction) 0.0)))
      (is (< (Math/abs (- 82.5 (or (:frequency-hz extraction) 0.0))) 1.0)))))

(deftest the-paced-input-shapes-the-bar-at-the-tested-timing-edges
  (doseq [[bpm offset-ms guard-samples] [[120.0 10.0 750] [180.0 -25.0 500]]]
    (testing (str bpm " BPM, transport offset " offset-ms " ms")
      (let [extraction (first-whole-bar bpm offset-ms)]
        (is (= :ok (:status extraction)) (pr-str (dissoc extraction :shape :input)))
        (is (<= 0.8 (or (:confidence extraction) 0.0)))
        (is (< (Math/abs (- 82.5 (or (:frequency-hz extraction) 0.0))) 1.0))
        (is (= (/ guard-samples 48.0) (get-in extraction [:tail-guard :ms])))))))

(deftest the-delayed-synth-replays-across-the-tested-transport-offsets
  (doseq [bpm [70.0 120.0 180.0]
          :let [samples (fixtures/passage :delay-synth {:bpm bpm :bars 4})]
          offset-ms [-30.0 -25.0 -20.0 -10.0 -5.0 0.0 1.0 2.0 5.0 8.0 10.0]]
    (testing (str bpm " BPM, transport offset " offset-ms " ms")
      (let [{:keys [commits]} (lfo/replay samples {:bpm bpm :clock-offset-ms offset-ms
                                                   :config {:extract :cycle :band :full}})
            result (mapv #(select-keys % [:status :confidence :frequency-hz]) commits)]
        (is (<= 2 (count commits)))
        (if (and (= bpm 180.0) (= offset-ms -30.0))
          (is (some #(= :low-confidence (:status %)) result)
              "the delayed synth's echo enters the tail")
          (is (every? (fn [{:keys [status confidence frequency-hz]}]
                        (and (= :ok status) (<= 0.8 confidence) (< (Math/abs (- 82.5 frequency-hz)) 1.0)))
                      result)
              (pr-str result)))))))

(deftest timeline-pcm-follows-sample-time-and-the-live-transport
  (let [start 6200.0
        playing {:beat 0.97 :bpm 120.0 :time-ms start :playing? true}
        read-passage (fn [chunks]
                       (let [now (atom start)
                             transport (atom playing)
                             source ((timeline/paced-source #(deref now) #(deref transport)) {})
                             pcm (byte-array 1920)]
                         (try
                           (is (= start (:started-at-ms source)))
                           (reduce (fn [offset [bytes arrival clock]]
                                     (reset! now arrival)
                                     (reset! transport clock)
                                     (let [read ((:read! source) pcm offset bytes)]
                                       (is (= bytes read))
                                       (+ offset read)))
                                   0 chunks)
                           (vec pcm)
                           (finally ((:close! source))))))
        whole (read-passage [[1920 (+ start 24) playing]])
        with-change (fn [clock]
                      (read-passage [[960 (+ start 14) playing]
                                     [960 (+ start 104) clock]]))]
    (is (= whole (with-change playing)) "A late, split read produces identical samples.")
    (doseq [changed [(assoc playing :bpm 60.0 :beat 0.99 :time-ms (+ start 10))
                     (assoc playing :playing? false :beat 0.99 :time-ms (+ start 10))]]
      (let [pcm (with-change changed)]
        (is (= (subvec whole 0 960) (subvec pcm 0 960)))
        (is (not= (subvec whole 960) (subvec pcm 960)))))))

(ns tolglow.integrations.track-profile-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [tolglow.integrations.track-profile :as track-profile])
  (:import [java.io ByteArrayInputStream]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.file CopyOption Files Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [javax.sound.sampled AudioFileFormat$Type AudioFormat AudioInputStream AudioSystem]))

(def ^:private sample-rate 8000)

(def ^:private frames-per-beat 4000)

(def ^:private phrase-a [48.0 64.0 84.0 104.0])

(def ^:private phrase-b [84.0 104.0 48.0 64.0])

(def ^:private options {:beat-grid {:bpm 120}})

(defn- sine [hz phase seconds]
  (Math/sin (+ phase (* 2.0 Math/PI hz seconds))))

(defn- pcm16 [frames]
  (let [rng (java.util.Random. 514)
        phases (into {} (map (fn [hz] [hz (* 2.0 Math/PI (.nextDouble rng))]) (conj phrase-a 700.0)))
        buffer (doto (ByteBuffer/allocate (* 2 frames)) (.order ByteOrder/LITTLE_ENDIAN))]
    (dotimes [frame frames]
      (let [beat (quot frame frames-per-beat)
            notes (if (<= 8 beat 15) phrase-b phrase-a)
            note (nth notes (mod beat 4))
            seconds (/ (rem frame frames-per-beat) (double sample-rate))
            bass (* 10000.0 (sine note (get phases note) seconds))
            kick (* 2100.0 (Math/exp (/ (- seconds) 0.018)) (sine 56.0 0.0 seconds))
            texture (* 800.0 (sine 700.0 (get phases 700.0) seconds))]
        (.putShort buffer (short (Math/round (+ bass kick texture))))))
    (.array buffer)))

(defn- temp-wave []
  (Files/createTempFile "tolglow-track-profile-" ".wav" (make-array FileAttribute 0)))

(defn- write-pcm! [^Path path rate channels ^bytes data]
  (let [frames (quot (alength data) (* 2 channels))
        format (AudioFormat. (float rate) 16 channels true false)]
    (with-open [input (AudioInputStream. (ByteArrayInputStream. data) format frames)]
      (AudioSystem/write input AudioFileFormat$Type/WAVE (.toFile path)))))

(defn- write-wave! [path frames]
  (write-pcm! path sample-rate 1 (pcm16 frames)))

(defn- generated-pcm [frames channels sample]
  (let [buffer (doto (ByteBuffer/allocate (* 2 frames channels)) (.order ByteOrder/LITTLE_ENDIAN))]
    (dotimes [frame frames]
      (dotimes [channel channels]
        (.putShort buffer (short (sample frame channel)))))
    (.array buffer)))

(deftest local-pcm-profile-preserves-section-repetition-and-exact-recording-positions
  (let [path (temp-wave)
        renamed (temp-wave)
        frames (+ (* 24 frames-per-beat) 37)]
    (try
      (write-wave! path frames)
      (Files/copy path renamed (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))
      (let [profile (track-profile/analyze-file path options)
            copy (track-profile/analyze-file (.toFile renamed) options)
            revised (track-profile/analyze-file path {:beat-grid {:bpm 120.0 :anchor-beat 1.125}})
            {:keys [version reference provenance duration-ms beats sections events]} profile]
        (is (= 1 version))
        (is (= profile copy (edn/read-string (pr-str profile))))
        (is (= {:id "sha256:07a8f0b950be638dbac383593d8357428af4320088ea4c6397172ed7e92f830d"
                :version "sha256:c58628d880899d47104b0e70fc55a534ce44d9299f24816ed0ed26badc9b3533"}
               reference))
        (is (= (:waveform profile) (:waveform revised) (track-profile/validate-waveform! profile)))
        (is (nil? (track-profile/validate-waveform! (dissoc profile :waveform))))
        (is (= (:id reference) (get-in revised [:reference :id])))
        (is (not= (:version reference) (get-in revised [:reference :version])))
        (is (= {:kind :local-audio-file :identity-basis :native-rate-signed-pcm16-le
                :sample-rate-hz 8000.0 :channels 1 :frames frames} provenance))
        (is (= 12004.625 duration-ms))
        (is (= (mapv #(hash-map :beat % :position-ms (* % 500.0)) (range 25)) beats))
        (is (= [[8.0 4000.0 16.0 8000.0] [16.0 8000.0 24.0 12000.0]]
               (mapv (juxt :beat :position-ms :confirmed-at-beat :confirmation-position-ms) events)))
        (is (= [9.125 17.125] (mapv :beat (:events revised))))
        (is (= (mapv :position-ms events) (mapv :position-ms (:events revised))))
        (is (every? #(= :audio/section-change (:type %)) events))
        (is (every? #(<= 0.45 (:confidence %) 1.0) events))
        (is (= [[0.0 4000.0] [4000.0 8000.0] [8000.0 12004.625]]
               (mapv (juxt :start-position-ms :end-position-ms) sections)))
        (is (= [:file-start :confirmed-change :confirmed-change] (mapv :boundary-kind sections)))
        (is (= [0 1 0] (mapv :family-id sections)))
        (is (= (get-in sections [0 :features :signature]) (get-in sections [2 :features :signature])))
        (is (not= (get-in sections [0 :features :signature]) (get-in sections [1 :features :signature])))
        (is (every? #(= [:bass-pattern] (get-in % [:evidence :drivers])) events)))
      (finally
        (Files/deleteIfExists path)
        (Files/deleteIfExists renamed)))))

(deftest incomplete-final-phrase-does-not-invent-a-boundary
  (let [path (temp-wave)
        frames (+ (* 15 frames-per-beat) 37)]
    (try
      (write-wave! path frames)
      (let [profile (track-profile/analyze-file path options)]
        (is (= frames (get-in profile [:provenance :frames])))
        (is (= 7504.625 (:duration-ms profile)))
        (is (empty? (:events profile)))
        (is (= [[0.0 7504.625]] (mapv (juxt :start-position-ms :end-position-ms) (:sections profile))))
        (is (thrown? clojure.lang.ExceptionInfo (track-profile/analyze-file path {})))
        (is (thrown? clojure.lang.ExceptionInfo
                     (track-profile/analyze-file path {:beat-grid {:bpm 1000}})))
        (is (thrown? clojure.lang.ExceptionInfo
                     (track-profile/analyze-file path (assoc options :input-channel 2))))
        (is (thrown? clojure.lang.ExceptionInfo
                     (track-profile/analyze-file (.toUri path) options))))
      (finally (Files/deleteIfExists path)))))

(deftest waveform-summarizes-the-same-mix-and-keeps-the-final-partial-bin
  (let [path (temp-wave)
        frames 197
        left (fn [frame] (if (< frame 160) (if (even? frame) -32768 16384) 8192))]
    (try
      (write-pcm! path sample-rate 2
                  (generated-pcm frames 2 (fn [frame channel] (if (zero? channel) (left frame) 0))))
      (let [mixed (track-profile/analyze-file path options)
            selected (track-profile/analyze-file path (assoc options :input-channel 1))
            summary (fn [profile] (mapv #(subvec % 0 3) (get-in profile [:waveform :bins])))]
        (is (= 160 (get-in mixed [:waveform :frames-per-bin])))
        (is (= 24.625 (:duration-ms mixed)))
        (is (= frames (get-in mixed [:provenance :frames])))
        (is (= [[-0.5 0.25 0.3953] [0.125 0.125 0.125]] (summary mixed)))
        (is (= [[-1.0 0.5 0.7906] [0.25 0.25 0.25]] (summary selected)))
        (is (= (get-in mixed [:reference :id]) (get-in selected [:reference :id])))
        (is (not= (get-in mixed [:reference :version]) (get-in selected [:reference :version]))))
      (finally (Files/deleteIfExists path)))))

(deftest waveform-bands-distinguish-low-middle-and-high-audio
  (let [path (temp-wave)
        rate 48000
        span 4800
        tones [60.0 650.0 8000.0]]
    (try
      (write-pcm! path rate 1
                  (generated-pcm (* span (count tones)) 1
                                 (fn [frame _]
                                   (Math/round (* 12000.0 (sine (tones (quot frame span)) 0.0
                                                               (/ frame (double rate))))))))
      (let [profile (track-profile/analyze-file path options)
            bins (get-in profile [:waveform :bins])]
        (is (= 960 (get-in profile [:waveform :frames-per-bin])))
        (is (= 15 (count bins)))
        (doseq [[index dominant] [[4 3] [9 4] [14 5]]]
          (let [row (bins index)
                level (row dominant)
                others (remove #{dominant} [3 4 5])]
            (is (> level 0.15))
            (is (every? #(< (row %) level) others)))))
      (finally (Files/deleteIfExists path)))))

(deftest waveform-coarsens-full-columns-and-keeps-frame-weighted-power
  (let [path (temp-wave)
        max-bins (ns-resolve 'tolglow.integrations.track-profile 'waveform-max-bins)
        sample (fn [frame _]
                 (cond
                   (< frame 160) -32768
                   (< frame 320) 16384
                   (< frame 1920) 0
                   :else 8192))
        analyze (fn [frames]
                  (write-pcm! path sample-rate 1 (generated-pcm frames 1 sample))
                  (track-profile/analyze-file path options))]
    (try
      (with-redefs-fn
        {max-bins 4}
        (fn []
          (testing "the full budget uses the finer resolution until more frames arrive"
            (let [profile (analyze 640)]
              (is (= 160 (get-in profile [:waveform :frames-per-bin])))
              (is (= 4 (count (get-in profile [:waveform :bins]))))))
          (testing "a final single frame after the budget coarsens and keeps its exact amplitude"
            (let [profile (analyze 641)]
              (is (= 320 (get-in profile [:waveform :frames-per-bin])))
              (is (= [0.0 0.0 0.0] (subvec (peek (get-in profile [:waveform :bins])) 0 3)))))
          (testing "two reductions preserve extrema and weight equally sized groups by sample power"
            (let [profile (analyze 2097)
                  {:keys [frames-per-bin bins] :as waveform} (track-profile/validate-waveform! profile)]
              (is (= waveform (:waveform profile)))
              (is (= 640 frames-per-bin))
              (is (= 4 (count bins)))
              (is (= 262.125 (:duration-ms profile)))
              (is (= [[-1.0 0.5 0.559] [0.0 0.0 0.0] [0.0 0.0 0.0] [0.25 0.25 0.25]]
                     (mapv #(subvec % 0 3) bins)))))))
      (finally (Files/deleteIfExists path)))))

(deftest waveform-validation-checks-bounds-geometry-and-column-shape
  (let [silent [0.0 0.0 0.0 0.0 0.0 0.0]
        profile {:duration-ms 20.125 :provenance {:frames 161 :sample-rate-hz 8000.0}
                 :waveform {:version 1 :frames-per-bin 160 :bins [silent silent]}}]
    (is (= (:waveform profile) (track-profile/validate-waveform! profile)))
    (is (= (:waveform profile)
           (track-profile/validate-waveform!
             (assoc profile :duration-ms (* 1000.0 (/ 161.0 44100.0))
                    :provenance {:frames 161 :sample-rate-hz 44100M}))))
    (is (= 0.1235 (get-in (track-profile/validate-waveform! (assoc-in profile [:waveform :bins 0 3] 0.123456M))
                         [:bins 0 3])))
    (doseq [malformed [(assoc profile :waveform nil)
                       (assoc-in profile [:waveform :version] 2)
                       (assoc-in profile [:waveform :frames-per-bin] 0)
                       (assoc-in profile [:waveform :frames-per-bin] 160.5)
                       (assoc-in profile [:waveform :bins] [silent])
                       (assoc-in profile [:waveform :bins] (vec (repeat 8193 silent)))
                       (assoc-in profile [:waveform :bins 0] (pop silent))
                       (assoc-in profile [:waveform :bins 0 0] 0.9)
                       (assoc-in profile [:waveform :bins 0 2] Double/NaN)
                       (assoc-in profile [:waveform :bins 0 3] -0.01)
                       (assoc-in profile [:waveform :bins 0 5] 1.01)
                       (assoc-in profile [:provenance :sample-rate-hz] 96000.0)
                       (assoc profile :duration-ms 20.0)]]
      (is (thrown? clojure.lang.ExceptionInfo (track-profile/validate-waveform! malformed))))))

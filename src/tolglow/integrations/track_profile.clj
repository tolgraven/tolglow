(ns tolglow.integrations.track-profile
  "Offline, recording-relative section and waveform profiles from local audio."
  (:require [clojure.java.io :as io]
            [tolglow.audio.capture :as capture]
            [tolglow.audio.pcm :as pcm]
            [tolglow.integrations.analysis :as analysis]
            [tolglow.integrations.sections :as sections])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.nio.file Path]
           [java.security MessageDigest]
           [java.util HexFormat]
           [javax.sound.sampled AudioFormat AudioInputStream AudioSystem]))

(def ^:private profile-version 1)

(def ^:private algorithm
  "v2 places bass pitch evidence at the centre of its analysis window (#805)."
  :causal-bass-and-accents-v2)

(def ^:private hop-ms 10.0)

(def ^:private waveform-version 1)

(def ^:private waveform-max-bins 8192)

(defn- finite? [value]
  (and (number? value) (Double/isFinite (double value))))

(defn- options [{:keys [beat-grid beats-per-window input-channel] :or {beats-per-window 4} :as options}]
  (let [{:keys [bpm anchor-position-ms anchor-beat]
         :or {anchor-position-ms 0.0 anchor-beat 0.0}} beat-grid]
    (when-not (and (map? options) (every? #{:beat-grid :beats-per-window :input-channel} (keys options))
                   (map? beat-grid) (every? #{:bpm :anchor-position-ms :anchor-beat} (keys beat-grid))
                   (every? finite? [bpm anchor-position-ms anchor-beat]) (<= 1.0 bpm 1000.0)
                   (integer? beats-per-window) (<= 1 beats-per-window 16)
                   (or (nil? input-channel)
                       (and (integer? input-channel) (<= 1 input-channel pcm/max-channels))))
      (throw (ex-info "Track analysis requires a constant beat grid and a window of 1–16 beats" {})))
    {:beat-grid {:bpm (double bpm) :anchor-position-ms (double anchor-position-ms)
                 :anchor-beat (double anchor-beat)}
     :beats-per-window (int beats-per-window) :input-channel (some-> input-channel int)}))

(defn- local-file ^File [path]
  (let [^File file (cond
                     (instance? Path path) (.toFile ^Path path)
                     (or (instance? File path) (string? path)) (io/file path))]
    (when-not (and file (.isFile file))
      (throw (ex-info "Track analysis requires an existing local audio file" {})))
    file))

(defn- utf8 ^bytes [^String value] (.getBytes value StandardCharsets/UTF_8))

(defn- sha256 ^MessageDigest [] (MessageDigest/getInstance "SHA-256"))

(defn- sha-id [^bytes digest] (str "sha256:" (.formatHex (HexFormat/of) digest)))

(defn- frame-position-ms [frames rate] (* 1000.0 (/ frames rate)))

(defn- portable-level [value]
  (/ (Math/round (* 10000.0 (double value))) 10000.0))

(defn- waveform-row? [row]
  (and (vector? row) (= 6 (count row)) (every? finite? row)
       (<= -1.0 (row 0) (row 1) 1.0)
       (every? #(<= 0.0 % 1.0) (subvec row 2))))

(defn validate-waveform!
  "Return the optional waveform with bounded normalized amplitudes, or nil for
  a legacy track profile. Call once when registering the recording.

  Row i is [minimum maximum rms low-rms mid-rms high-rms]. It begins at
  i * frames-per-bin and ends at the earlier of the next bin or the decoded
  frame count. Convert both coordinates using the profile's sample rate."
  [{:keys [waveform provenance duration-ms] :as profile}]
  (when (contains? profile :waveform)
    (let [{:keys [version frames-per-bin bins]} waveform
          {:keys [frames sample-rate-hz]} provenance]
      (when-not (and (map? waveform) (= #{:version :frames-per-bin :bins} (set (keys waveform)))
                     (= waveform-version version)
                     (integer? frames) (<= 1 frames Long/MAX_VALUE)
                     (integer? frames-per-bin) (<= 1 frames-per-bin Long/MAX_VALUE)
                     (finite? sample-rate-hz) (<= 8000.0 sample-rate-hz 192000.0)
                     (finite? duration-ms) (pos? duration-ms)
                     (<= (Math/abs (- (double duration-ms)
                                      (double (frame-position-ms frames (double sample-rate-hz)))))
                         (max 1.0e-6 (* 1.0e-12 duration-ms)))
                     (vector? bins) (<= 1 (count bins) waveform-max-bins)
                     (= (count bins) (inc (quot (dec frames) frames-per-bin)))
                     (every? waveform-row? bins))
        (throw (ex-info "Invalid track waveform geometry or amplitudes" {:code :invalid-track-waveform})))
      (assoc waveform :bins (mapv #(mapv portable-level %) bins)))))

(defn- crossover [hz rate]
  (- 1.0 (Math/exp (/ (* -2.0 Math/PI hz) rate))))

(defn- waveform-hop [^doubles samples [low upper] [low-a upper-a]]
  ;; Same 200Hz/2kHz band convention as the live capture columns.
  (let [size (alength samples) low-a (double low-a) upper-a (double upper-a)]
    (loop [i 0 low (double low) upper (double upper) minimum 1.0 maximum -1.0
           squares 0.0 low-squares 0.0 mid-squares 0.0 high-squares 0.0]
      (if (= i size)
        [[low upper] [minimum maximum squares low-squares mid-squares high-squares]]
        (let [x (aget samples i)
              low (+ low (* low-a (- x low)))
              upper (+ upper (* upper-a (- x upper)))
              mid (- upper low)
              high (- x upper)]
          (recur (inc i) low upper (Math/min minimum x) (Math/max maximum x)
                 (+ squares (* x x)) (+ low-squares (* low low))
                 (+ mid-squares (* mid mid)) (+ high-squares (* high high))))))))

(defn- combine-columns [a b]
  (into [(min (a 0) (b 0)) (max (a 1) (b 1))]
        (map + (subvec a 2) (subvec b 2))))

(defn- append-waveform [state ^doubles samples coefficients]
  ;; A positive hop after a full bin vector needs another bin. Pair only full
  ;; columns, keeping power sums so later reductions still weight every frame.
  (let [{:keys [bins frames-per-bin partial partial-frames filters] :as state}
        (if (= waveform-max-bins (count (:bins state)))
          (-> state (update :bins #(mapv (fn [[a b]] (combine-columns a b)) (partition 2 %)))
              (update :frames-per-bin * 2))
          state)
        [filters column] (waveform-hop samples filters coefficients)
        partial (if partial (combine-columns partial column) column)
        partial-frames (+ partial-frames (alength samples))]
    (if (= partial-frames frames-per-bin)
      (assoc state :bins (conj bins partial) :partial nil :partial-frames 0 :filters filters)
      (assoc state :partial partial :partial-frames partial-frames :filters filters))))

(defn- portable-column [[minimum maximum & squares] frames]
  (into [(portable-level minimum) (portable-level maximum)]
        (map #(portable-level (min 1.0 (Math/sqrt (/ % frames)))) squares)))

(defn- finish-waveform [{:keys [bins frames-per-bin partial partial-frames]}]
  {:version waveform-version :frames-per-bin frames-per-bin
   :bins (cond-> (mapv #(portable-column % frames-per-bin) bins)
           partial (conj (portable-column partial partial-frames)))})

(defn- relative-beat [{:keys [bpm anchor-position-ms]} position-ms]
  (/ (- position-ms anchor-position-ms) (/ 60000.0 bpm)))

(defn- beat-position-ms [{:keys [bpm anchor-position-ms]} beat]
  (+ anchor-position-ms (* beat (/ 60000.0 bpm))))

(defn- half-beat-edge [beat]
  (let [edge (* 0.5 (Math/rint (* 2.0 beat)))]
    (if (< (Math/abs (- beat edge)) 1.0e-9) edge beat)))

(defn- reference-event [event grid position-ms]
  (let [boundary (:boundary-beat event)
        anchor (:anchor-beat grid)]
    (-> event
        (dissoc :boundary-beat :available-at-beat)
        (update :confirmed-at-beat + anchor)
        (assoc :beat (+ anchor boundary)
               :position-ms (beat-position-ms grid boundary)
               :confirmation-position-ms position-ms))))

(defn- scan-pcm [^AudioInputStream input rate channels hop-frames
                 {:keys [beat-grid beats-per-window input-channel]}]
  (let [frame-bytes (* 2 channels)
        buffer (byte-array (* frame-bytes hop-frames))
        digest (doto (sha256)
                 (.update (utf8 (str "tolglow/s16le/v1/" rate "/" channels "\n"))))
        coefficients [(crossover 200.0 rate) (crossover 2000.0 rate)]]
    (loop [frames 0 analyzer (analysis/new-analyzer {:hop-ms hop-ms})
           detector (sections/new-detector {:beats-per-window beats-per-window})
           windows [] events []
           waveform {:frames-per-bin (* 2 hop-frames) :bins [] :filters [0.0 0.0]
                     :partial nil :partial-frames 0}]
      (let [n (.readNBytes input buffer 0 (alength buffer))]
        (if (zero? n)
          (do
            (when (or (zero? frames) (and (<= 0 (.getFrameLength input)) (not= frames (.getFrameLength input))))
              (throw (ex-info "Track audio is empty or has fewer frames than declared" {:frames frames})))
            {:frames frames :id (sha-id (.digest digest)) :windows windows :events events
             :waveform (finish-waveform waveform)})
          (let [samples (capture/decode-pcm16 buffer 0 n channels false input-channel)
                end (+ frames (alength ^doubles samples))
                position-ms (frame-position-ms end rate)
                result (analysis/analyze analyzer {:samples samples :sample-rate rate
                                                   :started-at-ms (frame-position-ms frames rate)
                                                   :received-at-ms position-ms})
                features (:features result)
                beat (half-beat-edge (relative-beat beat-grid position-ms))
                ;; Bass pitch evidence is placed where it was heard, as live (#805).
                pitch-ms (- position-ms (get features :bass-pitch-delay-ms 0.0))
                ;; The final partial hop contributes to identity and duration.
                observation (when (= n (alength buffer))
                              (sections/observe-hop detector
                                                    {:beat beat
                                                     :pitch-beat (min beat (half-beat-edge (relative-beat beat-grid pitch-ms)))
                                                     :features features}))]
            (.update digest buffer 0 n)
            (recur end (:state result) (or (:state observation) detector)
                   (cond-> windows (:window observation) (conj (:window observation)))
                   (cond-> events (:event observation)
                     (conj (reference-event (:event observation) beat-grid position-ms)))
                   (append-waveform waveform samples coefficients))))))))

(defn- signature [{:keys [bass-pattern accent-pattern]}]
  {:bass-notes (mapv (fn [notes]
                      (ffirst (sort-by (fn [[note weight]] [(- weight) note]) notes))) bass-pattern)
   :accent-weights (mapv #(Math/round (* 32.0 %)) accent-pattern)})

(defn- summarize [windows]
  (let [eligible (filterv :eligible? windows)
        n (count eligible)]
    (if (pos? n)
      (let [window-power (map (fn [{:keys [rms]}] (* rms rms)) eligible)]
        {:eligible-windows n
         :rms (Math/sqrt (/ (reduce + window-power) n))
         :mean-pitch-coverage (/ (transduce (map :pitch-coverage) + eligible) n)
         :signature (signature (apply max-key :confidence eligible))})
      {:eligible-windows 0})))

(defn- section-timeline [grid duration-ms windows events]
  (let [anchor (:anchor-beat grid)
        points (into [{:position-ms 0.0 :beat (+ anchor (relative-beat grid 0.0)) :confidence 1.0}] events)
        ends (conj (subvec points 1) {:position-ms duration-ms :beat (+ anchor (relative-beat grid duration-ms))})]
    (loop [pairs (seq (map vector points ends)) windows windows families {} result []]
      (if-let [[start end] (first pairs)]
        (let [[within following] (split-with #(< (beat-position-ms grid (:start-beat %)) (:position-ms end)) windows)
              features (summarize within)
              sig (:signature features)
              family (when sig (get families sig (count families)))
              section (cond-> {:id (count result)
                               :start-position-ms (:position-ms start) :end-position-ms (:position-ms end)
                               :start-beat (:beat start) :end-beat (:beat end)
                               :boundary-kind (if (:type start) :confirmed-change :file-start)
                               :boundary-confidence (:confidence start) :features features}
                        family (assoc :family-id family))]
          (recur (next pairs) following (cond-> families sig (assoc sig family)) (conj result section)))
        result))))

(defn- beat-markers [grid duration-ms]
  (let [anchor (:anchor-beat grid)
        first-beat (long (Math/ceil (+ anchor (half-beat-edge (relative-beat grid 0.0)))))
        end-beat (long (Math/ceil (+ anchor (half-beat-edge (relative-beat grid duration-ms)))))]
    (into [] (comp (map (fn [beat] {:beat beat :position-ms (beat-position-ms grid (- beat anchor))}))
                   (filter #(<= 0.0 (:position-ms %)))
                   (filter #(< (:position-ms %) duration-ms)))
          (range first-beat end-beat))))

(defn analyze-file
  "Read a local Java Sound audio file into a portable track profile. Supply
  {:beat-grid {:bpm ... :anchor-position-ms 0.0 :anchor-beat 0.0}} with the
  recording's constant beat grid. Optional :beats-per-window defaults to four.
  Mono passes through and stereo defaults to the average. A one-based
  :input-channel selects a channel and is required above two channels.

  Positions use recording-relative milliseconds. Duration uses the actual
  decoded frame count. The reference ID hashes canonical signed-16-bit PCM
  with the original rate and channel layout. The reference version also
  identifies the analysis configuration. The optional waveform uses measured
  PCM of the same channel mix, with bins around 20ms or coarser on long files.
  Its version is independent of the recording and section analysis identities.
  Repeat families share a signature from comparable complete windows.
  Unconfirmed changes are absent."
  [path opts]
  (let [options (options opts)
        file (local-file path)]
    (with-open [source (AudioSystem/getAudioInputStream file)]
      (let [format (.getFormat source)
            rate (double (.getSampleRate format)) channels (.getChannels format)
            hop-frames (Math/round (* rate (/ hop-ms 1000.0)))
            grid (:beat-grid options)]
        (when-not (and (<= 8000.0 rate 192000.0) (pcm/valid-layout? channels (:input-channel options))
                       (<= (/ (frame-position-ms hop-frames rate) (/ 60000.0 (:bpm grid))) 0.125))
          (throw (ex-info "Track format or tempo cannot supply the analyzer's required hop cadence" {})))
        (let [target (AudioFormat. (float rate) 16 channels true false)]
          (with-open [input (AudioSystem/getAudioInputStream target source)]
            (let [{:keys [frames id windows events waveform]} (scan-pcm input rate channels hop-frames options)
                  duration-ms (frame-position-ms frames rate)
                  version-key [profile-version algorithm id (:bpm grid) (:anchor-position-ms grid)
                               (:anchor-beat grid) (:beats-per-window options) (:input-channel options)]
                  version (sha-id (.digest (sha256) (utf8 (pr-str version-key))))]
              {:version profile-version :reference {:id id :version version}
               :provenance {:kind :local-audio-file :identity-basis :native-rate-signed-pcm16-le
                            :sample-rate-hz rate :channels channels :frames frames}
               :analysis (assoc options :algorithm algorithm :hop-frames hop-frames)
               :duration-ms duration-ms :waveform waveform :beats (beat-markers grid duration-ms)
               :sections (section-timeline grid duration-ms windows events) :events events})))))))

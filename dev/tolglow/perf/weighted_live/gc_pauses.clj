(ns tolglow.perf.weighted-live.gc-pauses
  "Opt-in, same-JVM JFR pause receipts on the weighted capture clock."
  (:import [com.sun.management HotSpotDiagnosticMXBean]
           [java.io RandomAccessFile]
           [java.lang.management ManagementFactory]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute]
           [java.time Duration Instant]
           [jdk.jfr AnnotationElement Event EventFactory FlightRecorder Name Recording RecordingState ValueDescriptor]
           [jdk.jfr.consumer RecordedEvent RecordingFile]))

(def ^:private pause-event "jdk.GCPhasePause")

(def ^:private loss-event "jdk.DataLoss")

(def ^:private anchor-event "tolglow.WeightedLiveClockAnchor")

(def ^:private max-alignment-width-ns 1000000)

(defn- unavailable [reason]
  {:status :unavailable :reason reason})

(defn- monotonic-jfr-clock? []
  ;; HotSpot's regular JFR clock and System.nanoTime use the OS timer. The
  ;; experimental fast counter can instead be an unordered processor counter.
  (try
    (when-let [^HotSpotDiagnosticMXBean vm (ManagementFactory/getPlatformMXBean HotSpotDiagnosticMXBean)]
      (= "false" (.. vm (getVMOption "UseFastUnorderedTimeStamps") getValue)))
    (catch IllegalArgumentException _ false)))

(defn- unavailable-reason []
  (cond
    (not (FlightRecorder/isAvailable)) :flight-recorder-unavailable
    (not (monotonic-jfr-clock?)) :unverified-monotonic-clock
    :else
    (let [recorder (FlightRecorder/getFlightRecorder)
          names (into #{} (map #(.getName ^jdk.jfr.EventType %)) (.getEventTypes recorder))]
      (cond
        (not (every? names [pause-event loss-event])) :required-events-unavailable
        (some #(#{RecordingState/DELAYED RecordingState/RUNNING} (.getState ^Recording %))
              (.getRecordings recorder)) :another-recording-active))))

(defn- mark! [^EventFactory factory clock-ns]
  (let [^Event event (.newEvent factory)
        before (clock-ns)
        _ (.begin event)
        after (clock-ns)]
    (.end event)
    (.set event 0 (long before))
    (.set event 1 (long after))
    (.commit event)))

(defn- one-nanosecond-chunk? [^Path path]
  ;; JFR 2.x uses one tick-to-Instant conversion per chunk. Only a completed
  ;; single chunk with a nanosecond tick rate qualifies as one affine clock.
  ;; Compare the finalized chunk size at byte 8 with the dumped file length.
  (with-open [file (RandomAccessFile. (.toFile path) "r")]
    (and (>= (.length file) 68)
         (= 0x464c5200 (.readInt file))
         (= 2 (.readUnsignedShort file))
         (do (.seek file 8) (= (.length file) (.readLong file)))
         (do (.seek file 56) (= 1000000000 (.readLong file))))))

(defn- read-events [path]
  (with-open [file (RecordingFile. path)]
    (loop [result {:anchors [] :pauses []}]
      (if (.hasMoreEvents file)
        (let [event (.readEvent file)
              name (.. event getEventType getName)]
          (recur (condp = name
                   anchor-event (update result :anchors conj {:at (.getStartTime event)
                                                              :before-ns (.getLong event "beforeNs")
                                                              :after-ns (.getLong event "afterNs")})
                   pause-event (update result :pauses conj event)
                   loss-event (assoc result :data-loss? true)
                   result)))
        result))))

(defn- between-ns [^Instant start ^Instant end]
  (.toNanos (Duration/between start end)))

(defn- align [{:keys [anchors pauses data-loss?]}]
  (if-let [reason (cond data-loss? :recording-data-loss
                        (not= 2 (count anchors)) :missing-clock-anchors)]
    (unavailable reason)
    (let [[start end] (sort-by :at anchors)
          origin (:at start)
          span (between-ns origin (:at end))
          ;; Both start instants are bracketed by the benchmark clock. The
          ;; same shift must satisfy both brackets, without fitting a drift.
          low (max (:before-ns start) (- (:before-ns end) span))
          high (min (:after-ns start) (- (:after-ns end) span))]
      (if (and (pos? span) (<= 0 (- high low) max-alignment-width-ns)
               (< (:after-ns start) (:before-ns end)))
        {:status :aligned :event-type pause-event
         :clock {:coverage-ns [(:after-ns start) (:before-ns end)]
                 :offset-ns [low high]
                 :anchors (mapv #(assoc (dissoc % :at) :recording-ns (between-ns origin (:at %))) [start end])}
         :pauses (mapv (fn [^RecordedEvent pause]
                         {:gc-id (.getInt pause "gcId")
                          :start-ns (between-ns origin (.getStartTime pause))
                          :end-ns (between-ns origin (.getEndTime pause))})
                       (sort-by #(.getStartTime ^RecordedEvent %) pauses))}
        (assoc (unavailable :clock-alignment) :offset-ns [low high])))))

(defn- temporary-path []
  (Files/createTempFile "tolglow-weighted-pauses-" ".jfr" (make-array FileAttribute 0)))

(defn- anchor-factory []
  (EventFactory/create [(AnnotationElement. Name anchor-event)]
                       [(ValueDescriptor. Long/TYPE "beforeNs")
                        (ValueDescriptor. Long/TYPE "afterNs")]))

(defn- open-recording! [owned clock-ns]
  (let [path (temporary-path)
        _ (vswap! owned assoc :path path)
        factory (anchor-factory)
        _ (vswap! owned assoc :factory factory)
        recording (Recording.)]
    (vswap! owned assoc :recording recording)
    (doseq [name [pause-event anchor-event loss-event]]
      (doto (.enable recording ^String name)
        (.withThreshold Duration/ZERO)
        (.withoutStackTrace)))
    (.start recording)
    (mark! factory clock-ns)))

(defn- finish-recording! [{:keys [^Recording recording ^Path path factory]} clock-ns]
  (mark! factory clock-ns)
  (.stop recording)
  (.dump recording path)
  (if (one-nanosecond-chunk? path)
    (align (read-events path))
    (unavailable :unsupported-recording-clock)))

(defn- delete-file! [^Path path]
  (Files/deleteIfExists path))

(defn- cleanup! [{:keys [^Recording recording ^EventFactory factory path]}]
  ;; Try all owned resources even if an earlier close failed. Cleanup cannot
  ;; replace a producer exception with an instrumentation exception.
  (every? true?
          (mapv (fn [close!]
                  (try (close!) true (catch Exception _ false)))
                [#(when recording (.close recording))
                 #(when factory (.unregister factory))
                 #(when path (delete-file! path))])))

(defn- capture-recorded [owned clock-ns capture!]
  (let [cleaned? (volatile! false)
        report (try
                 (let [captured (capture!)
                       pauses (try
                                (finish-recording! @owned clock-ns)
                                (catch Exception _ (unavailable :recording-finalization-failed)))]
                   (assoc captured :gc-pauses pauses))
                 (finally (vreset! cleaned? (cleanup! @owned))))]
    (if @cleaned? report (assoc report :gc-pauses (unavailable :recording-cleanup-failed)))))

(defn observe
  "Run capture! once with a private recording. clock-ns is the elapsed clock
  used by its producer rows. JFR failures leave the ordinary capture usable."
  [clock-ns capture!]
  (if-let [reason (try (unavailable-reason) (catch Exception _ :recording-setup-failed))]
    (assoc (capture!) :gc-pauses (unavailable reason))
    (let [owned (volatile! {})
          started? (try (open-recording! owned clock-ns) true (catch Exception _ false))]
      (if started?
        (capture-recorded owned clock-ns capture!)
        (do (cleanup! @owned)
            (assoc (capture!) :gc-pauses (unavailable :recording-setup-failed)))))))

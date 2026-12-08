(ns tolglow.agent-log.writer
  "The owned IO boundary for the agent decision log (#856): one append-only
  JSON Lines file per session with content-addressed blobs in blobs/ beside
  it. Records reach the file through a bounded queue drained by the writer's
  own thread. log! never blocks: when the queue is full the record is
  dropped and counted, so a slow or stuck disk cannot hold up an agent run,
  let alone a frame. Nothing here runs inside swap!, and nothing is shared or
  exported as a side effect of logging."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [tolglow.agent-log :as agent-log])
  (:import [java.io File RandomAccessFile]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files StandardCopyOption StandardOpenOption OpenOption CopyOption]
           [java.util.concurrent ArrayBlockingQueue]
           [java.util.concurrent.atomic AtomicLong]))

(defn blob-file
  "Where blob ref (blob:sha256:<hex>) lives for the log at path."
  ^File [path ref]
  (let [[_ hex] (re-matches #"blob:sha256:([0-9a-f]{64})" (str ref))]
    (when-not hex (throw (ex-info "Not a blob reference" {:ref ref})))
    (io/file (.getParentFile (.getAbsoluteFile (io/file path))) "blobs" "sha256" hex)))

(defn- ends-mid-line?
  "True when file is not empty and its last byte is not a newline: a torn
  line from an interrupted append."
  [^File file]
  (and (.exists file) (pos? (.length file))
       (with-open [f (RandomAccessFile. file "r")]
         (.seek f (dec (.length f)))
         (not= 10 (.read f)))))

(def ^:private append-lock
  "Serialises appends in this JVM: a log's writer thread and the preference
  ledger's blind choices (tolglow.rehearsal.pairs) can share one file."
  (Object.))

(defn append-line!
  "Append line, starting on a fresh line after a torn one. Appends in this
  JVM never interleave; another process appending to the same file at the
  same moment can still tear a line, which readers skip."
  [path ^String line]
  (locking append-lock
    (let [file (io/file path)
          line (if (ends-mid-line? file) (str "\n" line) line)]
      (io/make-parents file)
      (Files/write (.toPath file) (.getBytes line StandardCharsets/UTF_8)
                   ^"[Ljava.nio.file.OpenOption;"
                   (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/APPEND
                                           StandardOpenOption/WRITE StandardOpenOption/DSYNC])))))

(defn- write-blob!
  "Write text at its content address once: to a temporary file, then an
  atomic move, so a reader never sees a partial blob."
  [path ref ^String text]
  (let [target (blob-file path ref)]
    (when-not (.exists target)
      (io/make-parents target)
      (let [tmp (File/createTempFile "blob" ".tmp" (.getParentFile target))]
        (try
          (Files/write (.toPath tmp) (.getBytes text StandardCharsets/UTF_8) ^"[Ljava.nio.file.OpenOption;" (into-array OpenOption []))
          (Files/move (.toPath tmp) (.toPath target)
                      ^"[Ljava.nio.file.CopyOption;" (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))
          (finally (.delete tmp)))))))

(defn- next-entry! [^ArrayBlockingQueue queue ^Object lock closed?]
  (locking lock
    (loop []
      (when-not (Thread/interrupted)
        (if-let [entry (.poll queue)]
          entry
          (when-not @closed?
            (.wait lock)
            (recur)))))))

(defn open!
  "Open the log at path (a .jsonl file) and start its writer thread.
  options: :capacity of the queue (default 256 records), :max-queued-bytes
  (default 64 MiB): the UTF-8 bytes held in queued or in-flight records and blobs, so
  a stalled disk cannot pin unbounded memory; and the boundary functions
  :append! [path line] and :put-blob! [path ref text], which default to the
  file system. Returns the writer; close! it."
  ([path] (open! path {}))
  ([path {:keys [capacity max-queued-bytes append! put-blob!]
          :or {capacity 256 max-queued-bytes 67108864 append! append-line! put-blob! write-blob!}}]
   (when-not (and (pos-int? capacity) (<= capacity 65536)) (throw (ex-info "Queue capacity is 1 to 65536 records" {:capacity capacity})))
   (when-not (pos-int? max-queued-bytes) (throw (ex-info "The queued byte bound must be positive" {:max-queued-bytes max-queued-bytes})))
   (let [queue (ArrayBlockingQueue. (int capacity))
         lock (Object.)
         closed? (atom false)
         queued-bytes (AtomicLong.)
         counters (into {} (map (fn [k] [k (AtomicLong.)])) [:accepted :written :dropped :refused :failed])
         last-error (atom nil)
         thread (Thread.
                 ^Runnable
                 (fn []
                   (loop []
                     ;; An interrupt stops the thread; log! then refuses.
                     (when-let [entry (try (next-entry! queue lock closed?) (catch InterruptedException _ nil))]
                       (try
                         (doseq [[ref text] (:blobs entry)] (put-blob! path ref text))
                         (append! path (:line entry))
                         (.incrementAndGet ^AtomicLong (:written counters))
                         (catch Throwable t
                           (.incrementAndGet ^AtomicLong (:failed counters))
                           (reset! last-error (.getMessage t)))
                         (finally (.addAndGet queued-bytes (- (long (:bytes entry))))))
                       (recur))))
                 (str "tolglow-agent-log " (.getName (io/file path))))]
     (.setDaemon thread true)
     (.start thread)
     {:path (str path) :queue queue :counters counters :last-error last-error :thread thread :closed? closed?
      :queued-bytes queued-bytes :max-queued-bytes max-queued-bytes :lock lock})))

(defn log!
  "Queue entry ({:record :blobs}, from agent-log/decision-record) for the
  writer thread. Returns true when queued, false when the writer is closed,
  its thread has stopped, or its queue is full by count or bytes;
  never waits on the disk. The check and the offer hold the writer's lock,
  which close! takes to end admission and wake the worker."
  [writer {:keys [record blobs]}]
  (let [{:keys [queue counters closed? ^Thread thread last-error ^AtomicLong queued-bytes max-queued-bytes ^Object lock]} writer
        line (str (json/write-str record) "\n")
        bytes (+ (agent-log/utf8-size line) (reduce + 0 (map agent-log/utf8-size (vals blobs))))
        queued? (locking lock
                  (let [alive? (.isAlive thread)]
                    (when-not (or alive? @closed?) (reset! last-error "The writer thread stopped"))
                    (and (not @closed?) alive?
                         (<= (+ (.get queued-bytes) bytes) max-queued-bytes)
                         (do (.addAndGet queued-bytes bytes)
                             (if (.offer ^ArrayBlockingQueue queue {:line line :blobs blobs :bytes bytes})
                               (do (.incrementAndGet ^AtomicLong (:accepted counters)) (.notify lock) true)
                               (do (.addAndGet queued-bytes (- bytes)) false))))))]
    (when-not queued? (.incrementAndGet ^AtomicLong (:dropped counters)))
    queued?))

(defn refuse!
  "Count a decision that made no valid record (agent-log/decision-hook)."
  [writer data]
  (.incrementAndGet ^AtomicLong (get-in writer [:counters :refused]))
  (reset! (:last-error writer) (str "Refused record: " (pr-str (select-keys data [:agent-log/error :errors]))))
  nil)

(defn stats
  "Counts of accepted, written, dropped (queue full or closed), refused
  (invalid record) and failed (IO error) records, and the last error."
  [writer]
  (assoc (update-vals (:counters writer) #(.get ^AtomicLong %))
         :queued (.size ^ArrayBlockingQueue (:queue writer))
         :queued-bytes (.get ^AtomicLong (:queued-bytes writer))
         :last-error @(:last-error writer)))

(defn close!
  "Stop accepting records, let the thread write what is queued and wait up
  to timeout-ms (default 5000) for it. The thread still drains and stops
  after a timeout. Returns stats and :drained?."
  ([writer] (close! writer 5000))
  ([writer timeout-ms]
   (let [^Thread thread (:thread writer)
         ^Object lock (:lock writer)
         timeout-ms (long timeout-ms)]
     (locking lock
       (reset! (:closed? writer) true)
       (.notify lock))
     (when (pos? timeout-ms) (.join thread timeout-ms))
     (let [stopped? (not (.isAlive thread))
           counts (stats writer)]
       (assoc counts :drained? (and stopped? (zero? (:queued counts))))))))

(defn read-records
  "Every record in the log at path, in order, as keyword-keyed data. A line
  that does not parse (torn by an interrupted append) is skipped; the
  result's metadata lists such lines by number under :torn."
  [path]
  (with-open [reader (io/reader path)]
    (let [parsed (keep-indexed (fn [i line]
                                 (when-not (str/blank? line)
                                   (try [:record (json/read-str line :key-fn keyword)]
                                        (catch Exception _ [:torn (inc i)]))))
                               (line-seq reader))
          parsed (vec parsed)]
      (with-meta (into [] (keep (fn [[kind value]] (when (= :record kind) value))) parsed)
        {:torn (into [] (keep (fn [[kind value]] (when (= :torn kind) value))) parsed)}))))

(defn blob-loader
  "A function from blob ref to its text for the log at path. It returns nil
  for a missing blob. It rejects oversized files, malformed UTF-8 and
  content that differs from its address."
  [path]
  (fn [ref]
    (let [file (blob-file path ref)]
      (when (.exists file)
        (with-open [input (Files/newInputStream (.toPath file) (make-array OpenOption 0))]
          (let [limit (:blob-bytes agent-log/limits)
                bytes (.readNBytes input (int (inc limit)))]
            (when (> (alength bytes) limit)
              (throw (ex-info "A blob exceeds the byte limit" {:ref ref :limit limit})))
            (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap bytes)))]
              (when-not (= ref (agent-log/blob-ref text))
                (throw (ex-info "A blob no longer matches its content address" {:ref ref})))
              text)))))))

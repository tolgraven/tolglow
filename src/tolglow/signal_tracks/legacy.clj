(ns tolglow.signal-tracks.legacy
  "Rehydrate the earlier reference-only show format from a trusted local store.
  The caller prepares the complete replacement model off the lighting owner."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [tolglow.signal-tracks :as tracks])
  (:import [java.io IOException PushbackReader StringReader]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption NoSuchFileException OpenOption Path]
           [java.nio.file.attribute BasicFileAttributes]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private state-key :tolglow.signal-tracks/recordings)

(def ^:private max-file-bytes (* 16 1024 1024))

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^"[Ljava.nio.file.OpenOption;" read-options (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(defn sibling-directory [file]
  (io/file (str file ".signal-tracks")))

(defn- fail! [reason]
  (throw (ex-info "Could not recover archived signal tracks" {:reason reason})))

(defn- reference? [[id {:keys [hash bytes summary]}]]
  (and (string? id) (<= 1 (count id) 256) (= id (:id summary))
       (string? hash) (re-matches #"sha256:[0-9a-f]{64}" hash)
       (pos-int? bytes)))

(defn- read-bytes [^Path directory {:keys [hash bytes]}]
  (when (> bytes max-file-bytes) (fail! :file-limit))
  (let [path (.resolve directory (str (subs hash 7) ".edn"))
        ^BasicFileAttributes attrs (Files/readAttributes path BasicFileAttributes no-links)]
    (when-not (.isRegularFile attrs) (fail! :not-a-regular-file))
    (when-not (= bytes (.size attrs)) (fail! :byte-length-mismatch))
    (with-open [stream (Files/newInputStream path read-options)]
      (let [data (.readNBytes stream (int (inc bytes)))
            digest (MessageDigest/getInstance "SHA-256")]
        (when-not (= bytes (alength data)) (fail! :byte-length-mismatch))
        (when-not (= (subs hash 7) (.formatHex (HexFormat/of) (.digest digest data)))
          (fail! :hash-mismatch))
        data))))

(defn- decode [^bytes data]
  (try
    (let [source (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap data)))
          eof (Object.)
          options {:readers {} :eof eof :default (fn [_ _] (fail! :unsupported-tag))}]
      (with-open [reader (PushbackReader. (StringReader. source))]
        (let [bundle (edn/read options reader)]
          (when-not (and (map? bundle) (identical? eof (edn/read options reader)))
            (fail! :invalid-bundle-data))
          bundle)))
    (catch IOException _ (fail! :invalid-bundle-data))
    (catch clojure.lang.ExceptionInfo error (throw error))
    (catch RuntimeException _ (fail! :invalid-bundle-data))
    (catch StackOverflowError _ (fail! :invalid-bundle-data))))

(defn- stage-recording [model id bundle]
  (when-not (= id (get-in bundle [:recording :id])) (fail! :recording-id-mismatch))
  (let [{prepared :bundle :as operation} (tracks/prepare-operation {:op :put :bundle bundle})
        existing (tracks/stored-bundle model id)]
    (when (and existing (not= existing prepared)) (fail! :recording-conflict))
    (when (> (count (into (set (keys (:tracks (tracks/stored model)))) (keys (:tracks prepared))))
             tracks/max-stored-tracks)
      (fail! :track-limit))
    ;; Previously accepted inline backups may exceed today's put budget.
    ;; Recheck the whole store even when this archived recording is already present.
    (:model (tracks/apply-prepared-operation model operation))))

(defn- recover-reference [directory {:keys [model] :as staged} [id ref]]
  (let [problem (fn [reason] (update staged :problems conj {:id id :reason reason}))]
    (try
      (update staged :model stage-recording id (decode (read-bytes directory ref)))
      (catch NoSuchFileException _ (problem :missing-file))
      (catch IOException _ (problem :unreadable-file))
      (catch SecurityException _ (problem :unreadable-file))
      (catch UnsupportedOperationException _ (problem :unreadable-file))
      (catch StackOverflowError _ (problem :invalid-bundle))
      (catch clojure.lang.ExceptionInfo error
        (let [{:keys [reason bytes limit]} (ex-data error)]
          (problem (or reason (if (and bytes (= limit tracks/max-stored-bytes)) :signal-budget :invalid-bundle))))))))

(defn- unresolved [model problems]
  {:model model :result {:status :not-recovered :problems problems}})

(defn- recover-references [model ^Path directory references check-save!]
  (if (Files/isSymbolicLink directory)
    (unresolved model [{:reason :not-a-regular-directory}])
    (let [{proposed :model :keys [problems]}
          (reduce (partial recover-reference directory) {:model model :problems []} (sort-by key references))]
      (if (seq problems)
        (unresolved model problems)
        (let [clean (update proposed :extensions dissoc state-key)]
          (try
            (check-save! clean)
            {:model clean :result {:status :recovered :recordings (vec (sort (keys references)))}}
            (catch clojure.lang.ExceptionInfo _
              (unresolved model [{:reason :backup-limit}]))))))))

(defn prepare
  "Stage all old references from a caller-selected local directory. The
  proposed inline model must pass check-save! before any records are adopted.
  Any failure returns the unchanged show and its reference information."
  [model directory check-save!]
  (if (contains? (:extensions model) state-key)
    (let [legacy (get-in model [:extensions state-key])
          references (:recordings legacy)]
      (cond
        (not (and (map? references) (= #{:recordings} (set (keys legacy)))))
        (unresolved model [{:reason :invalid-references}])

        (or (> (count references) tracks/max-stored-recordings)
            (> (count (into (set (keys (:recordings (tracks/stored model)))) (keys references)))
               tracks/max-stored-recordings))
        (unresolved model [{:reason :recording-limit}])

        (not (every? reference? references))
        (unresolved model [{:reason :invalid-references}])

        (empty? references)
        {:model (update model :extensions dissoc state-key)}

        (nil? directory)
        (unresolved model (mapv #(hash-map :id % :reason :source-required) (sort (keys references))))

        :else
        (try
          (recover-references model (.toPath (.getAbsoluteFile (io/file directory))) references check-save!)
          (catch java.nio.file.InvalidPathException _
            (unresolved model [{:reason :invalid-directory}]))
          (catch SecurityException _
            (unresolved model [{:reason :unreadable-directory}])))))
    {:model model}))

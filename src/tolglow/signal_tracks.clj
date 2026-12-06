(ns tolglow.signal-tracks
  "Signal tracks (#885): the values audio features, stems, sensors and
  controllers delivered during a performance, recorded beside it so the
  performance can be replayed on another rig or at another tempo.

  A recording folds committed show models (`observe`), never a source:
  - routing ports (`[:routing :ports]`): audio features, stem levels and
    onsets, MIDI, automation and control observations, one row whenever a
    port's capture time changed;
  - audio events the frame consumed (`[:variables :audio :events]`), one
    row per event, keeping the event's own musical beat;
  - parameter writes (`:param/set`) from human controller surfaces
    (`tolglow.event-subscribers/human-source?`), one row per accepted write,
    keeping the instance it addressed. Optional operator gesture rows use
    the canonical values from each command's committed write.

  Every row is `[beat time-ms value confidence & extra]`: the transport beat
  of the frame that resolved the value, the capture (show) time in
  milliseconds, the value and its confidence. A version 2 track also keeps
  one [sequence segment offset] entry per row under :row-order. The
  sequence spans all tracks and the segment gives the row its frame time.
  A track is bounded: rows past `:max-rows` are counted under `:dropped`
  and the track is marked `:truncated? true`.

  `finish` gives a bundle: the recording names each track by its SHA-256
  content hash and the tracks are kept beside it under that hash. Bundles
  are stored in the show model (`apply-operation`, message type
  `:signal-tracks`), so a full backup keeps them; `export-package` is the
  explicit sharing selection. Everything here is pure; the owned writer
  thread is `tolglow.signal-tracks.recorder`. See docs/signal-tracks.md."
  (:require [afterglow.time :as time]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.transit :as wire])
  (:import (java.nio.charset StandardCharsets)
           (java.security MessageDigest)
           (java.util Date HexFormat)))

(def version 2)

(def default-max-rows 4096)

(def max-max-rows 65536)

(def max-tracks
  "Tracks one recording may hold; sources past it are counted, not kept."
  256)

(def max-tempo-segments 1024)

(def max-stored-recordings 64)

(def max-stored-tracks 1024)

(def max-stored-bytes
  "Signal data's share of the 16 MiB show file, leaving space for the show."
  (* 8 1024 1024))

(def state-key
  "Saved under the show's :extensions, so full backups and show saves keep it."
  ::store)

(def base-columns [:beat :time-ms :value :confidence])

(def columns
  "Row columns by track source."
  {:port base-columns
   :event (conj base-columns :event-beat)
   :control (conj base-columns :instance-id)})

(def ^:private epsilon 1e-6)

(defn- fail! [message data] (throw (ex-info message (assoc data :signal-tracks/error :invalid))))

(defn- finite? [x] (time/finite-number? x))

(defn- id? [x] (or (keyword? x) (and (string? x) (<= 1 (count x) 256))))

(defn- recording-id? [id]
  (and (string? id) (re-matches #"[A-Za-z0-9:._-]{1,128}" id)))

(defn- attachment? [data]
  (and (map? data) (#{:rehearsal-take :run-take :command-recording} (:kind data))))

(defn- id-name
  "The readable name of an ID: a keyword's namespace and name, or a string."
  [x]
  (cond (keyword? x) (subs (str x) 1)
        (some? x) (str x)
        :else "unknown"))

;; ---------------------------------------------------------------------------
;; Content hashes

(defn- canonical
  "Maps become key-ordered maps so equal data always prints the same."
  [x]
  (cond (map? x) (into (sorted-map-by #(compare (pr-str %1) (pr-str %2)))
                       (map (fn [[k v]] [k (canonical v)])) x)
        (vector? x) (mapv canonical x)
        (set? x) (into (sorted-set-by #(compare (pr-str %1) (pr-str %2))) (map canonical) x)
        (sequential? x) (mapv canonical x)
        :else x))

(defn content-hash
  "The SHA-256 of a track's canonical EDN, as \"sha256:<hex>\"."
  [track]
  (binding [*print-length* nil *print-level* nil *print-meta* false
            *print-dup* false *print-readably* true *print-namespace-maps* true]
    (let [digest (.digest (MessageDigest/getInstance "SHA-256")
                          (.getBytes ^String (pr-str (canonical track)) StandardCharsets/UTF_8))]
      (str "sha256:" (.formatHex (HexFormat/of) digest)))))

;; ---------------------------------------------------------------------------
;; Recording

(def track-sources #{:port :event :control})

(defn new-recording
  "An empty recording. Options:
    :id           recording ID (string, required)
    :attached-to  what the tracks belong to: {:kind :rehearsal-take ...},
                  {:kind :run-take :take-id ...} or {:kind :command-recording ...}
    :max-rows     bound on rows kept per track (default 4096)
    :record-gestures?  include accepted numeric operator gesture samples and cancellations
    :sources      set of :port, :event and :control (default all three)."
  [{:keys [id attached-to max-rows sources record-gestures?]
    :or {max-rows default-max-rows sources track-sources}}]
  (when-not (recording-id? id)
    (fail! "A recording ID is 1-128 letters, digits or :._-" {:id id}))
  (when-not (attachment? attached-to)
    (fail! "A recording is attached to a :rehearsal-take, :run-take or :command-recording" {:attached-to attached-to}))
  (when-not (and (pos-int? max-rows) (<= max-rows max-max-rows))
    (fail! "max-rows must be a positive integer up to 65536" {:max-rows max-rows}))
  (when-not (and (set? sources) (seq sources) (every? track-sources sources))
    (fail! "Choose at least one signal source: :port, :event or :control" {:sources sources}))
  {:signal-tracks/version version :id id :attached-to attached-to :max-rows max-rows
   ::sources sources ::record-gestures? (and (true? record-gestures?) (contains? sources :control))
   :show nil :tempo [] :tempo-dropped 0 :frames 0 :frames-dropped 0
   :tracks {} :track-order [] :sources-dropped 0
   ::last nil ::sequence 0})

(defn- history-tail
  "Accepted command entries after last-id in the bounded history order."
  [model last-id]
  (let [order (get-in model [:control :history-order] [])
        from (if last-id (inc (.lastIndexOf ^java.util.List order last-id)) 0)]
    (subvec order (max 0 (min from (count order))))))

(defn- baseline
  "What the next fold compares against: each port's capture time, the
  audio event count and the newest command, without making rows."
  [model]
  {:epoch (:epoch model)
   :ports (into {} (map (fn [[id port]] [id (:observed-at-ms port)])) (get-in model [:routing :ports]))
   :event-count (get-in model [:variables :audio :event-count] 0)
   :history-id (peek (get-in model [:control :history-order] []))})

(defn- tempo-segment [model]
  (let [{:keys [beat bpm playing? time-ms]} (:transport model)]
    ;; The owner can commit transport while a render failure holds the previous frame time.
    {:beat (double (or beat 0.0)) :time-ms (double (or time-ms (:time-ms model) 0.0)) :bpm (double (or bpm 120.0))
     :playing? (not (false? playing?)) :epoch (:epoch model 0)}))

(defn- segment-offset [{:keys [time-ms bpm playing?]} t]
  (let [elapsed (- t time-ms)]
    (if playing? (/ (* elapsed bpm) 60000.0) elapsed)))

(defn- continues? [segment next]
  (and (= (:epoch segment) (:epoch next)) (= (:bpm segment) (:bpm next)) (= (:playing? segment) (:playing? next))
       (<= (:time-ms segment) (:time-ms next))
       (let [expected (if (:playing? segment) (+ (:beat segment) (segment-offset segment (:time-ms next))) (:beat segment))]
         (< (Math/abs (double (- expected (:beat next)))) epsilon))))

(defn- note-tempo [recording segment]
  (cond
    (and (::segment recording) (continues? (::segment recording) segment)) recording
    (>= (count (:tempo recording)) max-tempo-segments)
    (-> recording (assoc ::segment segment ::segment-index nil) (update :tempo-dropped inc))
    :else (-> recording
              (assoc ::segment segment ::segment-index (count (:tempo recording)))
              (update :tempo conj segment))))

(defn start
  "Begin recording from the committed model before the first frame to
  record. Its transport opens the first segment; its inputs make no rows."
  [recording model]
  (-> recording
      (assoc ::last (baseline model) :show (select-keys model [:show-id :epoch]))
      (note-tempo (tempo-segment model))))

(defn- append-row [track max-rows row position]
  (if (< (count (:rows track)) max-rows)
    (-> track (update :rows conj row) (update :row-order conj position))
    (-> track (update :dropped inc) (assoc :truncated? true))))

(defn- add-row
  "Append a row and its recording-wide sequence and segment position."
  [recording id meta row]
  (let [position (into [(::sequence recording)] (::position recording))
        recording (update recording ::sequence inc)]
    (cond
      (contains? (:tracks recording) id)
      (update-in recording [:tracks id] append-row (:max-rows recording) row position)
      (>= (count (:tracks recording)) max-tracks)
      (update recording :sources-dropped inc)
      :else
      (-> recording
          (update :track-order conj id)
          (assoc-in [:tracks id] (append-row (assoc meta :id id :rows [] :row-order [] :dropped 0 :truncated? false)
                                             (:max-rows recording) row position))))))

(defn- port-unit [port]
  (or (get-in port [:port :unit]) (if (= :midi (:kind port)) :midi-value :normalized)))

(defn- port-rows [recording model beat last-ports]
  (reduce (fn [recording [id {:keys [observed-at-ms value confidence gate? kind range] :as port}]]
            (if (or (= observed-at-ms (get last-ports id)) (not (finite? value)))
              recording
              (let [track-id (id-name id)
                    index (count (get-in recording [:tracks track-id :rows]))
                    updated (add-row recording track-id
                                     {:source :port :source-id id :kind kind :unit (port-unit port) :range range
                                      :address (dissoc (:port port) :onset-count :run-id)}
                                     [beat observed-at-ms (double value) (double (or confidence 1.0))])]
                ;; Routing retains the last positive Hz for the release envelope.
                (cond-> updated
                  (and (= :bass-pitch-hz (get-in port [:port :signal])) (= :audio kind)
                       (false? gate?) (pos? value) (contains? (get-in updated [:tracks track-id :rows]) index))
                  (update-in [:tracks track-id :closed-pitch-rows] (fnil conj #{}) index)))))
          recording
          (sort-by (comp str key) (get-in model [:routing :ports]))))

(defn- event-template
  "What stays the same across one source's events. :signal-tracks/valued?
  says the event carried a :value, which the row keeps."
  [event]
  (cond-> (dissoc event :time-ms :beat :confidence :value)
    (contains? event :value) (assoc :signal-tracks/valued? true)))

(defn- event-rows [recording model beat last-count]
  (let [{:keys [events event-count]} (get-in model [:variables :audio])
        fresh (- (or event-count 0) (or last-count 0))
        events (vec events)
        fresh-events (if (pos? fresh) (subvec events (max 0 (- (count events) fresh))) [])]
    (reduce (fn [recording event]
              (let [template (event-template event)
                    base (str "event/" (id-name (get-in event [:source :id] :analysis)) "/" (name (:type event :event)))
                    existing (get-in recording [:tracks base :template])
                    id (if (or (nil? existing) (= existing template)) base (str base "#" (subs (content-hash template) 7 15)))]
                (add-row recording id
                         {:source :event :kind :audio-event :unit :event :range [0.0 1.0] :template template}
                         [beat (double (:time-ms event (:time-ms model 0.0)))
                          (double (if (finite? (:value event)) (:value event) 1.0))
                          (double (if (finite? (:confidence event)) (:confidence event) 1.0))
                          (double (if (finite? (:beat event)) (:beat event) beat))])))
            recording fresh-events)))

(defn- control-entries [model last-id gesture-writes]
  (let [history (get-in model [:control :history])
        fresh (history-tail model last-id)]
    (if (seq gesture-writes)
      (sort-by (comp :revision :ack) (into (keep #(when-not (contains? gesture-writes %) (get history %)) fresh)
                                          (vals gesture-writes)))
      (map history fresh))))

(defn- control-rows [recording model beat last-id target-instance gesture-writes]
  (reduce (fn [recording {:keys [command ack operator-id write]}]
            (let [{:keys [op source param control-id gesture-id]} command
                  {recorded-value :value {:keys [schema cue-id]} ::target} write
                  value (if write recorded-value (:value command))
                  instance-id (or (:instance-id command) (:instance-id ack))
                  instance (get-in model [:instances instance-id])
                  cue-id (or cue-id (:cue-id instance) (:cue-id command))
                  schema (or schema (get-in instance [:definition :params param]))
                  gesture (when (and write (subscribers/human-source? source)
                                     (not (#{:live-playback :tolglow-feedback} (:origin source)))
                                     (every? id? [operator-id control-id gesture-id]))
                            [operator-id control-id gesture-id op (:type schema)])]
              (if-not (and (or gesture (and (= :param/set op) (subscribers/human-source? source)))
                           (= :accepted (:status ack))
                           (finite? value) (some? instance-id) (id? param)
                           (or (nil? target-instance) (= target-instance instance-id)))
                recording
                (let [{:keys [adapter session-id]} source
                      track-id (str "control/" (id-name adapter) "/" (id-name cue-id) "/" (id-name param)
                                    (when session-id (str "@" session-id)))
                      rows-path [:tracks track-id :rows]
                      index (count (get-in recording rows-path))
                      recording (add-row recording track-id
                                         {:source :control :kind :control :unit (or (:unit schema) :parameter)
                                          :range (or (:bounds schema) [0.0 1.0])
                                          :address {:adapter adapter :session-id session-id :cue-id cue-id :param param}}
                                         [beat (double (:time-ms model 0.0)) value 1.0 instance-id])]
                  (cond-> recording
                    (and gesture (contains? (get-in recording rows-path) index))
                    (assoc-in [:tracks track-id :gesture-rows index] gesture))))))
          recording (control-entries model last-id gesture-writes)))

(defn observe
  "Fold a committed model. Rows are positioned in the segment the frame
  interval began in. A clock discontinuity opens the next segment after
  the frame. A new show epoch starts with fresh input baselines. When given a
  target instance, keep human parameter writes only for that instance.
  Gesture writes are supplied by the frame owner for this one resolving frame."
  ([recording model] (observe recording model nil nil))
  ([recording model target-instance] (observe recording model target-instance nil))
  ([recording model target-instance gesture-writes]
   (let [last (::last recording)
         segment (tempo-segment model)]
     (cond
       (nil? last) (start recording model)
       (not= (:epoch last) (:epoch model)) (assoc (note-tempo recording segment) ::last (baseline model))
       :else
       (let [index (::segment-index recording)
             sources (::sources recording track-sources)
             beat (:beat segment)
             recording (if (some? index)
                         (cond-> (assoc recording ::position [index (segment-offset (::segment recording) (:time-ms segment))])
                           (sources :event) (event-rows model beat (:event-count last))
                           (sources :port) (port-rows model beat (:ports last))
                           (sources :control) (control-rows model beat (:history-id last) target-instance
                                                            (when (::record-gestures? recording) gesture-writes)))
                         recording)]
         (-> recording
             (update :frames inc)
             (note-tempo segment)
             (assoc ::last (baseline model))))))))

(defn finish
  "The finished bundle: {:recording r :tracks {hash track}}. The recording
  names each track by content hash under :tracks. frames-dropped counts
  committed frames the writer never saw; any dropped frame, source or row
  marks the recording :truncated? true."
  ([recording] (finish recording 0))
  ([recording frames-dropped]
   (let [tracks (mapv #(get-in recording [:tracks %]) (:track-order recording))
         hashed (mapv (juxt content-hash identity) tracks)
         frames-dropped (+ (:frames-dropped recording 0) frames-dropped)]
     {:recording (-> recording
                     (dissoc ::last ::sequence ::position ::segment ::segment-index ::sources ::record-gestures? :track-order)
                     (assoc :frames-dropped frames-dropped
                            :truncated? (boolean (or (pos? frames-dropped) (pos? (:sources-dropped recording))
                                                     (pos? (:tempo-dropped recording)) (some :truncated? tracks)))
                            :tracks (into (sorted-map) (map (fn [[hash track]] [(:id track) hash])) hashed)))
      :tracks (into (sorted-map) hashed)})))

(defn track
  "The track of a bundle with ID id."
  [{:keys [recording tracks]} id]
  (get tracks (get-in recording [:tracks id])))

(def ^:private archived-columns
  {:port (into [:seq :segment :offset] (conj base-columns :gate?))
   :event (into [:seq :segment :offset] (conj base-columns :event-beat :fields))
   :control (into [:seq :segment :offset] (:control columns))})

(defn- archived-row? [source row]
  (and (vector? row) (= (count row) (count (get archived-columns source)))))

(defn- logical-row [source row]
  (if (archived-row? source row) (subvec row 3) row))

(defn row-map
  "A row as a map keyed by its stored columns."
  [{:keys [source]} row]
  (zipmap (if (archived-row? source row) (archived-columns source) (get columns source base-columns)) row))

;; ---------------------------------------------------------------------------
;; Time and summaries

(defn beat->time-ms
  "Show time at beat, using the last tempo segment at or before beat.
  Supply a segment index to identify a particular pass through a beat."
  ([{:keys [tempo] :as recording} beat]
   (when-let [segment (last (keep-indexed (fn [i s] (when (<= (:beat s) (+ beat epsilon)) i)) tempo))]
     (beat->time-ms recording segment beat)))
  ([{:keys [tempo]} index beat]
   (when-let [{:keys [time-ms bpm playing?] :as segment} (get tempo index)]
     (if playing?
       (+ time-ms (/ (* (- beat (:beat segment)) 60000.0) bpm))
       time-ms))))

(defn summary
  "Derive the per-grid summary of a track on demand: one cell per grid step
  from :from to :to (beats, default the track's rows), each with :level (the
  mean value of its rows, or the held value of the last row before it),
  :peak and :onset?. An event track's cell is an onset when it holds an
  event; another track's when a value rises by :onset-rise (default 0.2 of
  its range) over the row before. :grid is a musical duration, default
  {:beats 1/4}."
  ([track] (summary track {}))
  ([{:keys [rows range source] :as track} {:keys [grid from to onset-rise] :or {grid {:beats 1/4} onset-rise 0.2}}]
   (let [rows (sort-by first (map #(logical-row source %) rows))
         step (double (or (:beats grid) (some-> (:bars grid) (* 4)) (fail! "A grid is {:beats n} or {:bars n}" {:grid grid})))
         _ (when-not (pos? step) (fail! "A grid step must be positive" {:grid grid}))
         beats (map first rows)
         from (double (or from (if (seq beats) (* step (Math/floor (/ (apply min beats) step))) 0.0)))
         to (double (or to (if (seq beats) (+ step (apply max beats)) from)))
         [low high] (or range [0.0 1.0])
         rise (* onset-rise (- (double high) (double low)))
         cells (long (Math/ceil (/ (- to from) step)))]
     (loop [i 0 remaining rows held nil out []]
       (if (>= i cells) out
         (let [start (+ from (* i step)) end (+ start step)
               [before remaining] (split-with #(< (first %) start) remaining)
               held (if (seq before) (nth (last before) 2) held)
               [inside remaining] (split-with #(< (first %) end) remaining)
               values (mapv #(nth % 2) inside)
               onset? (if (= :event source)
                        (boolean (seq inside))
                        (boolean (some (fn [[prior value]] (and (some? prior) (>= (- value prior) rise)))
                                       (map vector (cons held values) values))))]
           (recur (inc i) remaining (if (seq values) (peek values) held)
                  (conj out {:beat start
                             :level (if (seq values) (/ (reduce + values) (count values)) held)
                             :peak (if (seq values) (apply max values) held)
                             :onset? onset?}))))))))

;; ---------------------------------------------------------------------------
;; Replay

(defn- track-layout [{:keys [source rows] :as track}]
  (cond (contains? track :row-order) :ordered
        (and (vector? rows) (archived-row? source (first rows))) :archived-order
        :else :beat))

(defn- recording-layout [recording tracks]
  (case (:signal-tracks/version recording)
    2 :ordered
    1 (if (or (some #(= :archived-order (track-layout (get tracks %))) (vals (:tracks recording)))
              ;; Only the archived writer save includes both the row bound and segment epochs.
              (and (contains? recording :max-rows) (vector? (:tempo recording))
                   (every? #(and (map? %) (contains? % :epoch)) (:tempo recording))))
        :archived-order
        :beat)
    nil))

(defn replay-cursor
  "Prepare the rows of a validated bundle. Sequenced layouts replay in
  committed order. Beat-only version 1 ties use source, track ID, row index."
  [{:keys [recording tracks] :as bundle}]
  (let [layout (recording-layout recording tracks)
        source-order {:event 0 :port 1 :control 2}
        rows (for [[id _] (:tracks recording)
                   :let [{:keys [source rows row-order closed-pitch-rows] :as track} (track bundle id)
                         track-data (dissoc track :rows :row-order :closed-pitch-rows)]
                   [index row] (map-indexed vector rows)]
               {:track id :source source :index index :track-data track-data
                :row (cond-> (logical-row source row) (contains? closed-pitch-rows index) (conj false))
                :position (case layout
                            :ordered (nth row-order index)
                            :archived-order (subvec row 0 3)
                            nil)
                :archived-order? (= :archived-order layout)})
        order (if (= :beat layout)
                (fn [{:keys [track source index row]}] [(first row) (source-order source) (str track) (keyword? track) index])
                (comp first :position))]
    {:layout layout :tempo (:tempo recording) :pending (vec (sort-by order rows)) :delivered 0 :skipped 0}))

(defn- skip-rows [cursor n]
  (-> cursor (update :pending subvec n) (update :skipped + n)))

(defn- same-segment-start? [live recorded]
  (and recorded
       (= (:playing? live) (:playing? recorded))
       (== (:bpm live) (:bpm recorded))
       (< (Math/abs (double (- (:beat live) (:beat recorded)))) epsilon)))

(defn replay-start
  "Start replay before its first resolving frame. Ordered rows require a
  matching initial beat, tempo and play state."
  [{:keys [layout tempo pending] :as cursor} model]
  (let [start (tempo-segment model)]
    (cond-> (assoc cursor :segment 0 :start start)
      (and (seq pending) (not= :beat layout) (not (same-segment-start? start (first tempo))))
      (skip-rows (count pending)))))

(defn- matching-segment? [start next previous recorded]
  (and (same-segment-start? next recorded)
       (= (= (:epoch start) (:epoch next)) (= (:epoch previous) (:epoch recorded)))))

(defn replay-observe
  "Observe the committed model after a replay tick. For an ordered
  recording, follow its next segment after a matching discontinuity.
  Count undelivered rows left behind by a discontinuity as skipped."
  [{:keys [layout tempo pending segment start] :as cursor} model]
  (if (empty? pending)
    cursor
    (let [next (tempo-segment model)]
      (cond
        (= :beat layout)
        (if (= (:epoch start) (:epoch next)) cursor (skip-rows cursor (count pending)))
        (continues? start next) cursor
        (matching-segment? start next (get tempo segment) (get tempo (inc segment)))
        (let [skipped (count (take-while #(<= (get-in % [:position 1]) segment) pending))]
          (-> cursor (skip-rows skipped) (assoc :start next) (update :segment inc)))
        :else (skip-rows cursor (count pending))))))

(defn due
  "Split the cursor before the next resolving frame. For a sequenced
  recording pass the next show time in milliseconds, after replay-start.
  For beat-only version 1 pass the next transport beat."
  [{:keys [layout pending segment start] :as cursor} next-position]
  (let [due? (if (= :beat layout)
               #(<= (first (:row %)) (+ next-position epsilon))
               (let [offset (+ (segment-offset start next-position) epsilon)]
                 (fn [{[_ row-segment row-offset] :position}]
                   (and (= segment row-segment) (<= row-offset offset)))))
        now (into [] (take-while due?) pending)]
    [now (-> cursor
             (assoc :pending (subvec pending (count now)))
             (update :delivered + (count now)))]))

(defn replay-command
  "Rebuild a controller row as a shared show command."
  [{:keys [track index row track-data]}]
  (let [{:keys [adapter session-id param]} (:address track-data)
        [_ _ value _ instance-id] row]
    {:op :param/set :param param :value value :instance-id instance-id
     :source (cond-> {:adapter adapter} session-id (assoc :session-id session-id))
     :command-id (str "signal-replay:" track ":" index)}))

;; ---------------------------------------------------------------------------
;; Validation

(defn- position? [position]
  (and (vector? position) (= 3 (count position))
       (let [[sequence segment offset] position]
         (and (nat-int? sequence) (nat-int? segment) (finite? offset) (not (neg? offset))))))

(defn- valid-row? [source row archived-order?]
  (let [layout (if archived-order? archived-columns columns)
        payload (logical-row source row)]
    (and (vector? row) (= (count row) (count (layout source)))
         (or (not archived-order?) (position? (subvec row 0 3)))
         (every? finite? (take 4 payload))
         (case source
           :event (and (finite? (nth payload 4))
                       (or (not archived-order?)
                           (let [fields (nth payload 5)]
                             (and (map? fields) (<= (count fields) 16)
                                  (every? keyword? (keys fields)) (every? finite? (vals fields))))))
           :control (id? (nth payload 4))
           :port (or (not archived-order?) (boolean? (nth payload 4)))))))

(defn- portable-data? [value depth mode]
  (and (< depth 128)
       (cond
         (or (nil? value) (string? value) (keyword? value) (boolean? value) (char? value) (uuid? value)) true
         (instance? Date value) (#{:archive :attachment} mode)
         (bytes? value) (= :archive mode)
         (number? value) (finite? value)
         (and (map? value) (or (not (record? value)) (and (= :archive mode) (wire/color-value? value))))
         (every? (fn [[key child]] (and (portable-data? key (inc depth) mode)
                                       (portable-data? child (inc depth) mode))) value)
         (or (vector? value) (set? value) (list? value)) (every? #(portable-data? % (inc depth) mode) value)
         :else false)))

(defn- copy-attachment [value]
  (cond
    (instance? Date value) (.clone ^Date value)
    (map? value) (reduce-kv (fn [copied k v] (assoc copied (copy-attachment k) (copy-attachment v)))
                            (if (record? value) value (empty value)) value)
    (vector? value) (mapv copy-attachment value)
    (instance? clojure.lang.PersistentQueue value) (into (empty value) (map copy-attachment) value)
    (list? value) (apply list (map copy-attachment value))
    (set? value) (into (empty value) (map copy-attachment) value)
    :else value))

(defn copy-recording-attachment
  "Detach the attachment's legacy Date values from a signal-store boundary."
  [recording]
  (update recording :attached-to copy-attachment))

(defn- valid-pitch-closures? [{:keys [source kind address rows closed-pitch-rows] :as track} layout]
  (or (not (contains? track :closed-pitch-rows))
      (and (= :ordered layout) (= :port source) (= :audio kind) (= :bass-pitch-hz (:signal address))
           (set? closed-pitch-rows) (<= (count closed-pitch-rows) (count rows))
           (every? #(and (nat-int? %) (< % (count rows)) (pos? (get-in rows [% 2]))) closed-pitch-rows))))

(defn- valid-gesture-rows? [{:keys [source rows gesture-rows] :as track} layout]
  (or (not (contains? track :gesture-rows))
      (and (= source :control) (= layout :ordered) (map? gesture-rows) (<= (count gesture-rows) (count rows))
           (every? (fn [[index metadata]]
                     (when (and (nat-int? index) (< index (count rows))
                                (vector? metadata) (= 5 (count metadata)))
                       (let [[actor control id op type] metadata]
                         (and (every? id? [actor control id]) (#{:gesture/sample :gesture/cancel} op)
                              (case type :number true :integer (integer? (get-in rows [index 2])) false)))))
                   gesture-rows))))

(defn- valid-track-data? [track layout archived?]
  (boolean
   (and (map? track) (id? (:id track)) (#{:port :event :control} (:source track))
        (id? (:kind track)) (id? (:unit track))
        (vector? (:rows track)) (<= (count (:rows track)) max-max-rows)
        (case layout
          :ordered (let [positions (:row-order track)]
                     (and (vector? positions) (= (count positions) (count (:rows track)))
                          (every? position? positions)))
          (not (contains? track :row-order)))
        (every? #(valid-row? (:source track) % (= :archived-order layout)) (:rows track))
        (valid-pitch-closures? track layout)
        (valid-gesture-rows? track layout)
        (nat-int? (:dropped track)) (boolean? (:truncated? track))
        (vector? (:range track)) (= 2 (count (:range track)))
        (let [[low high] (:range track)] (and (finite? low) (finite? high) (<= low high)))
        (case (:source track)
          :control (let [{:keys [adapter param]} (:address track)] (and (id? adapter) (id? param)))
          :event (and (map? (:template track)) (keyword? (get-in track [:template :type])))
          :port (or (nil? (:address track)) (map? (:address track))))
        (portable-data? (dissoc track :rows :row-order) 0 (if archived? :archive :put)))))

(defn valid-track? [track]
  (and (map? track) (valid-track-data? track (track-layout track) true)))

(defn- tempo-segment? [segment]
  (and (map? segment) (finite? (:beat segment)) (finite? (:time-ms segment))
       (finite? (:bpm segment)) (pos? (:bpm segment)) (boolean? (:playing? segment))))

(defn- track-hash? [hash]
  (and (string? hash) (re-matches #"sha256:[0-9a-f]{64}" hash)))

(defn- check-recording! [recording tracks archived?]
  (let [{:keys [id tempo max-rows] refs :tracks} recording
        mode (if archived? :archive :put)]
    (when-not (and (map? recording) (#{1 version} (:signal-tracks/version recording))
                   (recording-id? id) (attachment? (:attached-to recording))
                   (every? #(nat-int? (get recording %)) [:frames :frames-dropped :tempo-dropped :sources-dropped])
                   (boolean? (:truncated? recording))
                   (portable-data? (dissoc recording :tracks :tempo :attached-to) 0 mode)
                   (portable-data? (:attached-to recording) 1 (if archived? :archive :attachment)))
      (fail! "Expected a supported signal recording version" {:id id}))
    (when-not (and (map? refs) (<= (count refs) max-tracks))
      (fail! "A recording holds at most 256 tracks" {:id id}))
    (doseq [[track-id hash] refs
            :let [track (get tracks hash)]]
      (when-not (and (id? track-id) (track-hash? hash) (map? track) (= track-id (:id track)))
        (fail! "A recording names a track the bundle does not hold" {:track track-id :hash hash})))
    (let [layout (recording-layout recording tracks)]
      (when-not (and (vector? tempo) (<= (count tempo) max-tempo-segments)
                     (every? tempo-segment? tempo) (portable-data? tempo 0 mode)
                     (or (= :beat layout)
                         (and (pos-int? max-rows) (<= max-rows max-max-rows)
                              (or (seq tempo) (empty? refs))
                              (every? #(nat-int? (:epoch %)) tempo))))
        (fail! "Invalid signal recording tempo segments or row bound" {:id id}))
      (doseq [hash (vals refs)
              :let [track (get tracks hash)]]
        (when-not (and (vector? (:rows track))
                       (or (= layout (track-layout track))
                           (and (= :archived-order layout) (empty? (:rows track)) (not (contains? track :row-order))))
                       (or (= :beat layout) (<= (count (:rows track)) max-rows)))
          (fail! "Track layout or row bound does not match its recording" {:id id :hash hash}))))))

(defn- check-tracks! [recordings tracks archived?]
  (when-not (= (set (keys tracks)) (into #{} (mapcat (comp vals :tracks)) recordings))
    (fail! "A signal bundle contains unreferenced tracks" {}))
  (doseq [[hash track] tracks]
    (when-not (valid-track-data? track (track-layout track) archived?)
      (fail! "Invalid signal track" {:hash hash :track (:id track)}))))

(defn- increasing-position? [[sequence segment offset] [next-sequence next-segment next-offset]]
  (and (< sequence next-sequence)
       (or (< segment next-segment)
           (and (= segment next-segment) (<= offset next-offset)))))

(defn- check-order! [recording tracks]
  (let [layout (recording-layout recording tracks)
        segments (count (:tempo recording))]
    (when (#{:ordered :archived-order} layout)
      (let [positions (mapv (fn [hash]
                              (let [{:keys [rows row-order]} (get tracks hash)]
                                (if (= :ordered layout) row-order (map #(subvec % 0 3) rows))))
                            (vals (:tracks recording)))
            all (sort-by first (mapcat identity positions))]
        (when-not (and (every? (fn [[_ segment]] (< segment segments)) all)
                       (every? #(every? (partial apply increasing-position?) (partition 2 1 %)) positions)
                       (every? (partial apply increasing-position?) (partition 2 1 all)))
          (fail! "Invalid signal row sequence or tempo position" {:id (:id recording)}))))))

(defn- verify-hashes! [tracks]
  (doseq [[hash track] tracks]
    (when-not (= hash (content-hash track))
      (fail! "A signal track does not match its content hash" {:hash hash}))))

(defn- check-bundle! [{:keys [recording tracks] :as bundle} archived?]
  (when-not (and (map? bundle) (map? tracks) (<= (count tracks) max-tracks))
    (fail! "Expected a signal track bundle with at most 256 tracks" {}))
  (check-recording! recording tracks archived?)
  (check-tracks! [recording] tracks archived?))

(defn validate-bundle
  "Check and return a bundle without changing its rows or content hashes."
  [{:keys [recording tracks] :as bundle}]
  (check-bundle! bundle true)
  (check-order! recording tracks)
  (verify-hashes! tracks)
  bundle)

;; ---------------------------------------------------------------------------
;; The show store (full backups) and sharing export

(defn stored
  "The show's stored signal tracks: {:recordings {id recording} :tracks {hash track}}."
  [model]
  (get-in model [:extensions state-key] {:recordings {} :tracks {}}))

(defn stored-bundle
  "The bundle of a stored recording, or nil."
  [model id]
  (let [{:keys [recordings tracks]} (stored model)]
    (when-let [recording (get recordings id)]
      {:recording (copy-recording-attachment recording)
       :tracks (select-keys tracks (vals (:tracks recording)))})))

(defn- check-saved-state! [{:keys [recordings tracks] :as state}]
  (when-not (and (map? state) (every? #{:recordings :tracks} (keys state))
                 (map? recordings) (map? tracks)
                 (<= (count recordings) max-stored-recordings) (<= (count tracks) max-stored-tracks))
    (fail! "Invalid signal track store" {}))
  (doseq [[id recording] recordings]
    (when-not (= id (:id recording)) (fail! "Signal recording ID does not match its store entry" {:id id}))
    (check-recording! recording tracks true))
  (check-tracks! (vals recordings) tracks true)
  (doseq [recording (vals recordings)] (check-order! recording tracks))
  (verify-hashes! tracks))

(defn valid-saved-state? [state]
  (try (check-saved-state! state) true
       (catch clojure.lang.ExceptionInfo _ false)))

(def ^:private store-overhead-bytes 128)

(defn- check-bytes! [bytes]
  (when (> bytes max-stored-bytes)
    (fail! "Stored signal tracks exceed the show file's 8 MiB signal budget"
           {:bytes bytes :limit max-stored-bytes})))

(defn- measure-store [{:keys [recordings tracks]} check-budget?]
  (let [total (volatile! store-overhead-bytes)
        measure (fn [entries]
                  (into {} (map (fn [[id value]]
                                  ;; The uncached bound includes the widest
                                  ;; reference cost in the complete show.
                                  (let [bytes (wire/encoded-size-upper-bound [id value])]
                                    (when check-budget? (check-bytes! (vswap! total + bytes)))
                                    [id bytes])))
                        entries))]
    {:recordings (measure recordings) :tracks (measure tracks)}))

(defn- check-size! [{:keys [recordings tracks]}]
  ;; Include the containing extension and map delimiters. Only the counted
  ;; scalar sizes are traversed on commit, including for large recordings.
  (check-bytes! (+ store-overhead-bytes (reduce + (vals recordings)) (reduce + (vals tracks)))))

(defn prepare-stored-model
  "Validate saved signal data and rebuild its transient byte index before
  starting or replacing the owner model. A full backup already accepted by
  the show file limit can be restored even if it exceeds the new put budget."
  [model]
  (if (contains? (:extensions model) state-key)
    (update-in model [:extensions state-key]
               (fn [state]
                 (check-saved-state! state)
                 (let [state (update state :recordings update-vals copy-recording-attachment)]
                   (with-meta state {::entry-sizes (measure-store state false)}))))
    model))

(defn put-operation? [operation]
  (#{:put "put"} (:op operation)))

(defn prepare-operation
  "Validate an operation and prepare its immutable data off the show owner."
  [{:keys [op bundle id] :as operation}]
  (when-not (map? operation) (fail! "A signal track operation is a map with an :op" {}))
  (case op
    (:put "put") (do (check-bundle! bundle false)
                     (let [{:keys [recording tracks]} bundle
                           recording (copy-recording-attachment recording)
                           sizes (measure-store {:recordings {(:id recording) recording} :tracks tracks} true)]
                       (check-order! recording tracks)
                       (verify-hashes! tracks)
                       {:op :put :bundle {:recording recording :tracks tracks} :sizes sizes}))
    (:remove "remove") (do (when-not (recording-id? id) (fail! "Invalid signal recording ID" {:id id}))
                           {:op :remove :id id})
    (fail! "Unknown signal track operation" {:op op})))

(defn- collect [{:keys [recordings] :as state}]
  (update state :tracks select-keys (set (mapcat (comp vals :tracks) (vals recordings)))))

(defn- tidy [model state sizes]
  (if (empty? (:recordings state))
    (update model :extensions dissoc state-key)
    (assoc-in model [:extensions state-key] (with-meta state {::entry-sizes sizes}))))

(defn- collect-sizes [state sizes]
  {:recordings (select-keys (:recordings sizes) (keys (:recordings state)))
   :tracks (select-keys (:tracks sizes) (keys (:tracks state)))})

(defn apply-prepared-operation
  "Commit an internally prepared operation against the current owner store."
  [model {:keys [op bundle id sizes]}]
  (let [current (stored model)
        current-sizes (::entry-sizes (meta current))]
    (when (and (seq (:recordings current)) (nil? current-sizes))
      (fail! "The stored signal tracks have not been prepared" {}))
    (case op
      :put (let [{:keys [recording tracks]} bundle
                 state (-> current (assoc-in [:recordings (:id recording)] recording) (update :tracks merge tracks) collect)
                 totals (collect-sizes state (merge-with merge current-sizes sizes))]
             (when (> (count (:recordings state)) max-stored-recordings)
               (fail! "A show keeps at most 64 signal recordings" {}))
             (when (> (count (:tracks state)) max-stored-tracks)
               (fail! "A show keeps at most 1024 signal tracks" {}))
             (check-size! totals)
             {:model (tidy model state totals)
              :ack {:status :accepted :id (:id recording) :tracks (count (:tracks recording))}})
      :remove (do
                (when-not (contains? (:recordings current) id) (fail! "Unknown signal recording" {:id id}))
                (let [state (collect (update current :recordings dissoc id))]
                  {:model (tidy model state (collect-sizes state current-sizes))
                   :ack {:status :accepted :id id}})))))

(defn apply-operation
  "Apply one operation offline and return {:model :ack}:
  {:op :put :bundle b} stores a finished bundle (replacing a recording with
  the same ID), {:op :remove :id id} removes one and the tracks no other
  recording names. Tracks shared by content hash are kept once."
  [model operation]
  (apply-prepared-operation (if (::entry-sizes (meta (stored model))) model (prepare-stored-model model))
                            (prepare-operation operation)))

(defn audio-derived?
  "True for a track whose values come from audio analysis: it can identify
  the piece of music it was recorded from."
  [track]
  (or (#{:audio :audio-event} (:kind track))
      (= :audio (get-in track [:address :transport]))))

(defn export-package
  "Build a sharing package for recording id from an explicit selection.
  Without :tracks it carries the recording's description (attachment, tempo
  segments, counts) and no track. :tracks is a vector of track IDs to
  include. Each included audio-derived track is listed under :privacy
  because it can identify the music it was recorded from."
  ([model id] (export-package model id {}))
  ([model id {:keys [tracks]}]
   (let [{:keys [recording] :as bundle} (or (stored-bundle model id) (fail! "Unknown signal recording" {:id id}))
         selected (vec (distinct tracks))]
     (when-not (every? #(contains? (:tracks recording) %) selected)
       (fail! "Select tracks the recording holds" {:tracks selected}))
     (let [chosen (select-keys (:tracks recording) selected)
           data (into (sorted-map) (map (fn [[_ hash]] [hash (get (:tracks bundle) hash)])) chosen)]
       {:type :tolglow/signal-tracks :version (:signal-tracks/version recording)
        :recording (assoc recording :tracks (into (sorted-map) chosen)
                          :omitted (vec (sort (remove (set selected) (keys (:tracks recording))))))
        :tracks data
        :privacy (vec (for [[track-id hash] (sort chosen) :when (audio-derived? (get data hash))]
                        {:track track-id :identifies-music? true}))}))))

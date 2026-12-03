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
    keeping the instance it addressed.

  Every row is `[beat time-ms value confidence & extra]`: the transport beat
  of the frame that resolved the value, the capture (show) time in
  milliseconds, the value and its confidence. The tempo segments the
  recording was made under turn beats back into time (`beat->time-ms`).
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

(def version 1)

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

(defn new-recording
  "An empty recording. Options:
    :id           recording ID (string, required)
    :attached-to  what the tracks belong to: {:kind :rehearsal-take ...},
                  {:kind :run-take :take-id ...} or {:kind :command-recording ...}
    :max-rows     bound on rows kept per track (default 4096)."
  [{:keys [id attached-to max-rows] :or {max-rows default-max-rows}}]
  (when-not (recording-id? id)
    (fail! "A recording ID is 1-128 letters, digits or :._-" {:id id}))
  (when-not (attachment? attached-to)
    (fail! "A recording is attached to a :rehearsal-take, :run-take or :command-recording" {:attached-to attached-to}))
  (when-not (and (pos-int? max-rows) (<= max-rows max-max-rows))
    (fail! "max-rows must be a positive integer up to 65536" {:max-rows max-rows}))
  {:signal-tracks/version version :id id :attached-to attached-to :max-rows max-rows
   :show nil :tempo [] :tempo-dropped 0 :frames 0 :frames-dropped 0
   :tracks {} :track-order [] :sources-dropped 0
   ::last nil})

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

(defn start
  "Begin recording from model, the committed model before the first frame
  to record. Inputs it already holds make no rows."
  [recording model]
  (assoc recording ::last (baseline model)
         :show (select-keys model [:show-id :epoch])))

(defn- append-row [track max-rows row]
  (if (< (count (:rows track)) max-rows)
    (update track :rows conj row)
    (-> track (update :dropped inc) (assoc :truncated? true))))

(defn- add-row
  "Append row to track id, creating it from meta. A source past max-tracks
  keeps no track; its rows are counted under :sources-dropped."
  [recording id meta row]
  (cond
    (contains? (:tracks recording) id)
    (update-in recording [:tracks id] append-row (:max-rows recording) row)
    (>= (count (:tracks recording)) max-tracks)
    (update recording :sources-dropped inc)
    :else
    (-> recording
        (update :track-order conj id)
        (assoc-in [:tracks id] (append-row (assoc meta :id id :rows [] :dropped 0 :truncated? false)
                                           (:max-rows recording) row)))))

(defn- port-unit [port]
  (or (get-in port [:port :unit]) (if (= :midi (:kind port)) :midi-value :normalized)))

(defn- port-rows [recording model beat last-ports]
  (reduce (fn [recording [id {:keys [observed-at-ms value confidence kind range] :as port}]]
            (if (or (= observed-at-ms (get last-ports id)) (not (finite? value)))
              recording
              (add-row recording (id-name id)
                       {:source :port :source-id id :kind kind :unit (port-unit port) :range range
                        :address (dissoc (:port port) :onset-count :run-id)}
                       [beat observed-at-ms (double value) (double (or confidence 1.0))])))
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

(defn- control-rows [recording model beat last-id]
  (reduce (fn [recording id]
            (let [{:keys [command ack]} (get-in model [:control :history id])
                  {:keys [op source param value instance-id]} command
                  instance-id (or instance-id (:instance-id ack))
                  instance (get-in model [:instances instance-id])
                  cue-id (or (:cue-id instance) (:cue-id command))]
              (if-not (and (= :param/set op) (= :accepted (:status ack)) (subscribers/human-source? source)
                           (finite? value) (some? instance-id) (id? param))
                recording
                (let [schema (get-in instance [:definition :params param])
                      source (select-keys source [:adapter :session-id])]
                  (add-row recording (str "control/" (id-name (:adapter source)) "/" (id-name cue-id) "/" (id-name param)
                                          (when-let [session (:session-id source)] (str "@" session)))
                           {:source :control :kind :control :unit (or (:unit schema) :parameter)
                            :range (or (:bounds schema) [0.0 1.0])
                            :address {:adapter (:adapter source) :session-id (:session-id source) :cue-id cue-id :param param}}
                           [beat (double (:time-ms model 0.0)) value 1.0 instance-id])))))
          recording (history-tail model last-id)))

(defn- tempo-segment [model]
  (let [{:keys [beat bpm playing?]} (:transport model)]
    {:beat (double (or beat 0.0)) :time-ms (double (:time-ms model 0.0)) :bpm (double (or bpm 120.0))
     :playing? (not (false? playing?))}))

(defn- continues? [segment next]
  (and (= (:bpm segment) (:bpm next)) (= (:playing? segment) (:playing? next))
       (let [expected (if (:playing? segment)
                        (+ (:beat segment) (/ (* (- (:time-ms next) (:time-ms segment)) (:bpm segment)) 60000.0))
                        (:beat segment))]
         (< (Math/abs (double (- expected (:beat next)))) epsilon))))

(defn- note-tempo [recording model]
  (let [segment (tempo-segment model)
        last-segment (peek (:tempo recording))]
    (cond (and last-segment (continues? last-segment segment)) recording
          (>= (count (:tempo recording)) max-tempo-segments) (update recording :tempo-dropped inc)
          :else (update recording :tempo conj segment))))

(defn observe
  "Fold one committed model into the recording. Models must arrive in commit
  order; a model from another show epoch starts a new baseline. Reads only
  what the frame already resolved."
  [recording model]
  (let [last (::last recording)]
    (cond
      (nil? last) (start recording model)
      (not= (:epoch last) (:epoch model)) (assoc (note-tempo recording model) ::last (baseline model))
      :else
      (let [beat (double (get-in model [:transport :beat] 0.0))]
        (-> recording
            (note-tempo model)
            (update :frames inc)
            (event-rows model beat (:event-count last))
            (port-rows model beat (:ports last))
            (control-rows model beat (:history-id last))
            (assoc ::last (baseline model)))))))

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
                     (dissoc ::last :track-order :max-rows)
                     (assoc :frames-dropped frames-dropped
                            :truncated? (boolean (or (pos? frames-dropped) (pos? (:sources-dropped recording))
                                                     (pos? (:tempo-dropped recording)) (some :truncated? tracks)))
                            :tracks (into (sorted-map) (map (fn [[hash track]] [(:id track) hash])) hashed)))
      :tracks (into (sorted-map) hashed)})))

(defn track
  "The track of a bundle with ID id."
  [{:keys [recording tracks]} id]
  (get tracks (get-in recording [:tracks id])))

(defn row-map
  "A row as a map keyed by its track's columns."
  [track row]
  (zipmap (get columns (:source track) base-columns) row))

;; ---------------------------------------------------------------------------
;; Time and summaries

(defn beat->time-ms
  "The show time at beat under the recording's tempo segments: the last
  playing segment at or before beat, extended at its tempo. A beat inside a
  stop maps to the time the stop began."
  [{:keys [tempo]} beat]
  (when-let [segment (last (filter #(<= (:beat %) (+ beat epsilon)) tempo))]
    (if (:playing? segment)
      (+ (:time-ms segment) (/ (* (- beat (:beat segment)) 60000.0) (:bpm segment)))
      (:time-ms segment))))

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
   (let [step (double (or (:beats grid) (some-> (:bars grid) (* 4)) (fail! "A grid is {:beats n} or {:bars n}" {:grid grid})))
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

(defn replay-cursor
  "A cursor over a bundle's rows for replay: every row, in beat order, then
  events, ports and controls, then track ID and row order."
  [{:keys [recording] :as bundle}]
  (let [order {:event 0 :port 1 :control 2}
        rows (for [[id _] (:tracks recording)
                   :let [track (track bundle id)]
                   [index row] (map-indexed vector (:rows track))]
               {:track id :source (:source track) :index index :row row})]
    {:pending (vec (sort-by (fn [{:keys [track source index row]}] [(first row) (order source) track index]) rows))
     :delivered 0}))

(defn due
  "Split the cursor at beat: [rows due at or before beat, the advanced
  cursor]. Replay asks with the beat of the frame about to be resolved, so
  each row is resolved by the frame whose beat it was recorded at."
  [{:keys [pending] :as cursor} beat]
  (let [[now later] (split-with #(<= (first (:row %)) (+ beat epsilon)) pending)
        now (vec now)]
    [now (-> cursor (assoc :pending (vec later)) (update :delivered + (count now)))]))

;; ---------------------------------------------------------------------------
;; Validation

(defn- valid-row? [track row]
  (let [n (count (get columns (:source track) base-columns))]
    (and (vector? row) (= n (count row))
         (every? finite? (take 4 row))
         (case (:source track)
           :event (finite? (nth row 4))
           :control (id? (nth row 4))
           true))))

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

(defn- valid-track-data? [track archived?]
  (boolean
   (and (map? track) (id? (:id track)) (#{:port :event :control} (:source track))
        (id? (:kind track)) (id? (:unit track))
        (vector? (:rows track)) (<= (count (:rows track)) max-max-rows)
        (every? #(valid-row? track %) (:rows track))
        (nat-int? (:dropped track)) (boolean? (:truncated? track))
        (vector? (:range track)) (= 2 (count (:range track)))
        (let [[low high] (:range track)] (and (finite? low) (finite? high) (<= low high)))
        (case (:source track)
          :control (let [{:keys [adapter param]} (:address track)] (and (id? adapter) (id? param)))
          :event (and (map? (:template track)) (keyword? (get-in track [:template :type])))
          :port (or (nil? (:address track)) (map? (:address track))))
        (portable-data? (dissoc track :rows) 0 (if archived? :archive :put)))))

(defn valid-track? [track] (valid-track-data? track true))

(defn- tempo-segment? [segment]
  (and (map? segment) (finite? (:beat segment)) (finite? (:time-ms segment))
       (finite? (:bpm segment)) (pos? (:bpm segment)) (boolean? (:playing? segment))))

(defn- track-hash? [hash]
  (and (string? hash) (re-matches #"sha256:[0-9a-f]{64}" hash)))

(defn- check-recording! [recording tracks archived?]
  (let [id (:id recording)
        refs (:tracks recording)
        tempo (:tempo recording)
        mode (if archived? :archive :put)]
    (when-not (and (map? recording) (= version (:signal-tracks/version recording))
                   (recording-id? id) (attachment? (:attached-to recording))
                   (every? #(nat-int? (get recording %)) [:frames :frames-dropped :tempo-dropped :sources-dropped])
                   (boolean? (:truncated? recording))
                   (portable-data? (dissoc recording :tracks :tempo :attached-to) 0 mode)
                   (portable-data? (:attached-to recording) 1 (if archived? :archive :attachment)))
      (fail! "Expected a version 1 signal recording" {:id id}))
    (when-not (and (vector? tempo) (<= (count tempo) max-tempo-segments)
                   (every? tempo-segment? tempo) (portable-data? tempo 0 mode))
      (fail! "Invalid signal recording tempo segments" {:id id}))
    (when-not (and (map? refs) (<= (count refs) max-tracks))
      (fail! "A recording holds at most 256 tracks" {:id id}))
    (doseq [[track-id hash] refs
            :let [track (get tracks hash)]]
      (when-not (and (id? track-id) (track-hash? hash) track (= track-id (:id track)))
        (fail! "A recording names a track the bundle does not hold" {:track track-id :hash hash})))))

(defn- check-tracks! [recordings tracks archived?]
  (when-not (= (set (keys tracks)) (into #{} (mapcat (comp vals :tracks)) recordings))
    (fail! "A signal bundle contains unreferenced tracks" {}))
  (doseq [[hash track] tracks]
    (when-not (valid-track-data? track archived?) (fail! "Invalid signal track" {:hash hash :track (:id track)}))))

(defn- verify-hashes! [tracks]
  (doseq [[hash track] tracks]
    (when-not (= hash (content-hash track))
      (fail! "A signal track does not match its content hash" {:hash hash}))))

(defn- check-bundle! [{:keys [recording tracks] :as bundle} archived?]
  (when-not (and (map? bundle) (map? tracks) (<= (count tracks) max-tracks))
    (fail! "Expected a version 1 signal track bundle with at most 256 tracks" {}))
  (check-recording! recording tracks archived?)
  (check-tracks! [recording] tracks archived?))

(defn validate-bundle
  "Check and return a version 1 bundle, including its track content hashes."
  [{:keys [tracks] :as bundle}]
  (check-bundle! bundle true)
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
       {:type :tolglow/signal-tracks :version version
        :recording (assoc recording :tracks (into (sorted-map) chosen)
                          :omitted (vec (sort (remove (set selected) (keys (:tracks recording))))))
        :tracks data
        :privacy (vec (for [[track-id hash] (sort chosen) :when (audio-derived? (get data hash))]
                        {:track track-id :identifies-music? true}))}))))

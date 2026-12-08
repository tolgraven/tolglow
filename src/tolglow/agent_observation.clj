(ns tolglow.agent-observation
  "What a show-control agent reads: `tolglow-agent-obs/1` (#849).

  A pure projection of one committed show state into a JSON-shaped document,
  sent as a snapshot and then as deltas against a base token the consumer
  acknowledged. Slow sections (rig, catalogue, goals) are content-addressed
  blocks; the others are projected every time. Tables are {legend, rows} with
  rows keyed by the show's own IDs, so a delta can address one cell. Deltas
  use the set/remove operations of the state stream (docs/state-stream.md).

  The projection reads only values the frame owner already committed: the
  model, the delivered output and the meters published on it. It evaluates no
  effect, signal, waveform or random source, and it never writes show state.
  Call it from a reader thread (the REPL, an HTTP request) with the committed
  state reference; never from the frame owner.

  Only IDs, numbers and enumerations are projected. An ID that is not a short
  identifier (letters, digits and `_.:/+-`, at most 64 characters) is sent as
  `~` and a digest of it. Labels, names, notes, provider configuration,
  credentials, integration settings and session IDs are never read; the
  consumer's own session is marked `self`.

      (require '[tolglow.show :as show])
      (def snap (show/agent-observation runtime {:profile :compact :session \"planner\"}))
      (show/agent-observation runtime {:profile :compact :session \"planner\" :base (get snap \"token\")})

  Schema: resources/agent/observation.schema.json (the one copy; the
  research links to it).
  Guide: docs/agent-observation.md."
  (:require [clojure.string :as str]
            [tolglow.show.look :as look]
            [tolglow.agent-goals :as goals]
            [tolglow.agent-launch-budget :as launch-budget]
            [tolglow.event-subscribers :as subscribers]
            [tolglow.human-holds :as holds]
            [tolglow.registry :as registry]
            [tolglow.rig.geometry :as geometry]
            [tolglow.rig.reference :as reference]
            [tolglow.rig.roles :as roles])
  (:import [java.math BigDecimal RoundingMode]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.text Normalizer Normalizer$Form]
           [java.util UUID]))

(def schema "tolglow-agent-obs/1")

(def look-version look/version)

(def rig-signature-version 1)

(def ^:private canonical-rig-signature-version 2)

(def profiles #{:tick :compact :full})

(def slow-sections ["rig" "catalog" "goals"])

(def dynamic-sections
  ["clock" "run" "sched" "audio" "signals" "look" "budgets" "humans" "agents" "feedback"])

(def section-order (into slow-sections dynamic-sections))

(def caps
  "Token caps per profile, enforced on every envelope: a `tick` observation,
  a `compact` or `full` snapshot, and any delta. Tokens are estimated as UTF-8
  bytes / 3 (number-heavy JSON). Tick snapshot paging also weights digits."
  {:tick 800 :compact 4000 :full 12000})

(def ^:private compact-budgets
  "Per-section token budgets of the compact profile: 3,550 in all, leaving
  room for the envelope under the 4,000 cap. `full` triples them."
  {"rig" 800 "catalog" 1000 "goals" 200 "clock" 90 "run" 300 "sched" 250 "audio" 120
   "signals" 40 "look" 400 "budgets" 150 "humans" 60 "agents" 40 "feedback" 100})

(defn section-budget
  ([profile section] (section-budget profile section 1.0))
  ([profile section scale]
   (long (* scale (get compact-budgets section 40) (if (= :full profile) 3 1)))))

(def max-changes 4096)

;; Identifiers ---------------------------------------------------------------------

(defn- sha256-hex [^String text]
  (let [bytes (.digest (MessageDigest/getInstance "SHA-256") (.getBytes text StandardCharsets/UTF_8))]
    (apply str (map #(format "%02x" (bit-and 0xff %)) bytes))))

(defn- wire-name
  "A key or enumeration as text. Only strings, keywords and integers are
  names; anything else is refused rather than turned into its toString."
  [k]
  (cond (string? k) k
        (keyword? k) (subs (str k) 1)
        (integer? k) (str k)
        :else (throw (ex-info "Not an observation name" {:type (str (type k))}))))

(def ^:private id-pattern #"[A-Za-z0-9][A-Za-z0-9_.:/+-]{0,63}")

(def digest-id-pattern
  "The form of an ID the observation replaced by its digest."
  #"~[0-9a-f]{12}")

(defn- nameable? [x] (or (string? x) (keyword? x) (integer? x)))

(defn- short-digest [^String text] (str "~" (subs (sha256-hex text) 0 12)))

(defn- type-tag [x]
  (cond (keyword? x) "keyword" (string? x) "string" (integer? x) "integer" :else (.getName (class x))))

(defn wire-id
  "An ID as the observation sends it: unchanged when it is a short identifier,
  otherwise `~` and twelve hex digits of its digest. Free text in an ID never
  reaches a consumer, and the replacement is stable across frames. A value
  that is not a string, keyword or integer is sent as the digest of its type
  and printed form, never as that text."
  [x]
  (when (some? x)
    (if (nameable? x)
      (let [s (wire-name x)]
        (if (re-matches id-pattern s) s (short-digest s)))
      (short-digest (str (type-tag x) ":" (pr-str x))))))

(defn- sort-name [x] (if (nameable? x) (wire-name x) (pr-str x)))

(defn- type-rank [x] (cond (keyword? x) 0 (string? x) 1 (integer? x) 2 :else 3))

(defn tagged-id
  "The wire ID of `x` when `wire-id` alone would collide: `~` and the digest
  of its type and name. Stable whatever other IDs exist."
  [x]
  (short-digest (str (type-tag x) ":" (sort-name x))))

(defn wire-names
  "Wire IDs for one kind of ID (all cues, all instances, the keys of one
  parameter map) where `wire-id` alone would collide: a keyword and a string
  with the same name, say, or two long IDs whose digests agree. Every member
  of a colliding set is sent as its `tagged-id`, so no plain name ever means
  one of several IDs. Returns only those overrides, {real-id wire}, usually
  empty. The result depends only on the set of IDs."
  [ids]
  (into {}
        (mapcat (fn [[_ group]] (when (next group) (for [x group] [x (tagged-id x)]))))
        (group-by wire-id (distinct (remove nil? ids)))))

(defn- wid
  "The wire ID of `x` among the IDs of `kind` in `names` (see `id-names`)."
  [names kind x]
  (when (some? x) (or (get-in names [kind x]) (wire-id x))))

(defn- keyed
  "A sorted row map from [wire-id value] pairs. The wire IDs come from one
  kind's `wire-names`, so two rows never share one; a repeat would be a
  projection fault and is refused instead of merged."
  [pairs]
  (reduce (fn [m [k v]]
            (when (contains? m k) (throw (ex-info "Duplicate observation key" {:key k})))
            (assoc m k v))
          (sorted-map) pairs))

(defn- keyed-local
  "A sorted row map from [real-id value] pairs whose keys are one small kind
  of their own (the parameters of one definition or instance)."
  [pairs]
  (let [names {:local (wire-names (map first pairs))}]
    (keyed (map (fn [[k v]] [(wid names :local k) v]) pairs))))

;; Canonical JSON --------------------------------------------------------------

(defn- finite? [x] (and (number? x) (not (Double/isNaN (double x))) (not (Double/isInfinite (double x)))))

(defn format-number
  "A number as canonical JSON text. Every value is rounded to at most six
  decimals and written without exponent or trailing zeros, which is how
  ECMAScript's Number#toString (and so RFC 8785) writes such values:
  2.0 -> \"2\", 0.0001 -> \"0.0001\", -0.0 -> \"0\". Non-finite numbers and
  magnitudes of 1e21 or more are written as null.

  The text equals JavaScript's `String(Number(text))`, so a JavaScript
  consumer re-serialising a value gets the same bytes, for integers of
  magnitude up to 2^53 (9007199254740992) and for every other value of
  magnitude below 1e9: at most 15 significant digits, which a double always
  round-trips. Outside that range the text is still canonical here, but a
  JavaScript re-serialisation may write other digits. Projected numbers
  (beats, metres, normalised levels, frame numbers) stay inside it."
  [x]
  (cond
    (integer? x) (if (< (abs (double x)) 1e21) (str x) "null")
    (not (finite? x)) "null"
    (>= (abs (double x)) 1e21) "null"
    (and (== (double x) (Math/rint (double x))) (< (abs (double x)) 1e15)) (str (long x))
    :else (let [bd (.stripTrailingZeros (.setScale (BigDecimal. (double x)) 6 RoundingMode/HALF_EVEN))]
            (if (zero? (.signum bd)) "0" (.toPlainString bd)))))

(defn- write-string! [^StringBuilder sb ^String s]
  (.append sb \")
  (dotimes [i (.length s)]
    (let [c (.charAt s i)]
      (case c
        \" (.append sb "\\\"")
        \\ (.append sb "\\\\")
        \newline (.append sb "\\n")
        \return (.append sb "\\r")
        \tab (.append sb "\\t")
        (if (< (int c) 0x20)
          (.append sb (format "\\u%04x" (int c)))
          (.append sb c)))))
  (.append sb \"))

(defn- write-json! [^StringBuilder sb x]
  (cond
    (nil? x) (.append sb "null")
    (boolean? x) (.append sb (if x "true" "false"))
    (string? x) (write-string! sb x)
    (keyword? x) (write-string! sb (wire-name x))
    (number? x) (.append sb (format-number x))
    (map? x) (let [entries (sort-by first (map (fn [[k v]] [(wire-name k) v]) x))]
               (when-not (= (count entries) (count (distinct (map first entries))))
                 (throw (ex-info "Duplicate key in observation map" {:keys (map first entries)})))
               (.append sb \{)
               (loop [entries entries first? true]
                 (when-let [[k v] (first entries)]
                   (when-not first? (.append sb \,))
                   (write-string! sb k) (.append sb \:) (write-json! sb v)
                   (recur (next entries) false)))
               (.append sb \}))
    (sequential? x)
    (do (.append sb \[)
        (loop [items x first? true]
          (when (seq items)
            (when-not first? (.append sb \,))
            (write-json! sb (first items))
            (recur (next items) false)))
        (.append sb \]))
    :else (throw (ex-info "Not JSON observation data" {:type (str (type x))}))))

(defn canonical-json
  "JSON text with object keys sorted by UTF-16 code units at every level and
  numbers in `format-number` form, so equal values give equal bytes in any
  language. The observation envelope keeps its own section order through
  `encode`."
  [x]
  (let [sb (StringBuilder.)] (write-json! sb x) (.toString sb)))

(def ^:private envelope-order
  (into ["schema" "kind" "profile" "token" "base" "digest" "id" "blocks" "wake" "changes"] section-order))

(defn encode
  "The wire text of an envelope: fields in envelope order (slow sections
  before volatile ones, so a prompt cache keeps its prefix), canonical below."
  [envelope]
  (let [sb (StringBuilder.)
        present (filter #(contains? envelope %) envelope-order)
        extra (sort (remove (set envelope-order) (keys envelope)))]
    (.append sb \{)
    (loop [ks (concat present extra) first? true]
      (when-let [k (first ks)]
        (when-not first? (.append sb \,))
        (write-string! sb k) (.append sb \:) (write-json! sb (get envelope k))
        (recur (next ks) false)))
    (.append sb \})
    (.toString sb)))

(defn- text-digest [^String text]
  (str "sha256:" (subs (sha256-hex text) 0 16)))

(defn digest
  "Content digest of a JSON value: `sha256:` and the first 16 hex digits of
  the SHA-256 of its canonical JSON."
  [value]
  (text-digest (canonical-json value)))

(defn utf8-size [^String text] (alength (.getBytes text StandardCharsets/UTF_8)))

(defn estimate-tokens
  "Estimated tokens for JSON text: UTF-8 bytes / 3, the research estimate for
  number-heavy JSON. Not a tokenizer measurement."
  [text]
  (long (Math/ceil (/ (utf8-size (if (string? text) text (canonical-json text))) 3.0))))

(defn- tick-snapshot-size
  "UTF-8 bytes with each ASCII digit charged three bytes (one estimated
  token). In the runtime ID and observation token, reserve a digit for
  each hexadecimal character so random IDs cannot change the page sizes."
  [envelope]
  (let [reserve-digits #(str/replace % #"[0-9A-Fa-f]" "0")
        ^String text (encode (-> envelope
                                 (update-in ["id" "runtime"] reserve-digits)
                                 (update "token" reserve-digits)))]
    (loop [i 0 size (utf8-size text)]
      (if (= i (.length text))
        size
        (let [character (int (.charAt text i))]
          (recur (inc i)
                 (if (and (<= (int \0) character) (<= character (int \9))) (+ size 2) size)))))))

(defn- normalized-byte-bound
  "Upper bound on the byte symbols available to the pinned Qwen tokenizers.
  They apply NFC, split the text, and merge UTF-8 byte symbols. Canonical
  decomposition counts the bytes before any recomposition, independent of
  where the tokenizer splits around an added token. See agent-observation.md."
  [^String text]
  (reduce (fn [total code-point]
            (let [cp (int code-point)]
              (+ total
                 (cond
                   (< cp 128) 1
                   ;; The pinned normalizer's largest scalar decomposition is
                   ;; 12 bytes. Use it when this JVM lacks the scalar's data.
                   (= Character/UNASSIGNED (Character/getType cp)) 12
                   :else (let [scalar (String. (Character/toChars cp))]
                           (max (utf8-size scalar)
                                (utf8-size (Normalizer/normalize scalar Normalizer$Form/NFD))))))))
          0 (.toArray (.codePoints text))))

;; Quantisation ------------------------------------------------------------------

(defn- q [digits x]
  (when (finite? x)
    (if (integer? x) x
      (let [scale (Math/pow 10.0 digits)]
        (+ 0.0 (/ (Math/round (* (double x) scale)) scale))))))

(def ^:private qn (partial q 3)) ; normalised values

(def ^:private qm (partial q 2)) ; metres, colours

(def ^:private qb (partial q 3)) ; beats

(defn- qv [f v] (when (sequential? v) (mapv f v)))

(defn- quantise-value
  "A parameter value in its wire form: numbers to three decimals, colours to
  two, gradients as [position [r g b]] stops, enumerations as IDs. Anything
  else is dropped (nil), never turned into text."
  [schema-type value]
  (cond
    (nil? value) nil
    (boolean? value) value
    (and (= :color schema-type) (sequential? value)) (mapv qm value)
    (and (= :gradient schema-type) (sequential? value))
    (mapv (fn [stop] (when (map? stop) [(qn (:position stop)) (qv qm (:color stop))])) value)
    (number? value) (qn value)
    (or (keyword? value) (string? value)) (wire-id value)
    (and (sequential? value) (every? number? value)) (mapv qn value)
    (map? value) (keyed-local (keep (fn [[k v]] (when (or (keyword? k) (string? k)) [k (quantise-value nil v)])) value))
    (sequential? value) (mapv #(quantise-value nil %) value)
    :else nil))

(defn- param-values [schemas params]
  (keyed-local (keep (fn [[k v]] (when (or (keyword? k) (string? k)) [k (quantise-value (get-in schemas [k :type]) v)]))
                     params)))

;; Rig ------------------------------------------------------------------------------

(defn- channel-keys [fixture] (set (keys (:channels fixture))))

(defn fixture-kind
  "A coarse class from the patched channels: mover, wash, pixel, dimmer, fog
  or other."
  [fixture]
  (let [ch (channel-keys fixture)
        rgb? (every? ch [:red :green :blue])]
    (cond
      (and (ch :pan) (ch :tilt)) "mover"
      (or (ch :fog) (ch :haze) (:fogger fixture)) "fog"
      (and rgb? (ch :dimmer)) "wash"
      rgb? "pixel"
      (ch :dimmer) "dimmer"
      :else "other")))

(def ^:private capability-channels
  [[:red "rgb"] [:white "w"] [:amber "amber"] [:uv "uv"] [:dimmer "dim"] [:pan "pan"] [:tilt "tilt"]
   [:zoom "zoom"] [:focus "focus"] [:strobe "strobe"] [:shutter "shutter"] [:fog "fog"]])

(defn- capabilities [fixture]
  (let [ch (channel-keys fixture)]
    (into [] (keep (fn [[k cap]] (when (ch k) cap))) capability-channels)))

(defn- type-id [fixture] (wire-id (or (:fixture-type-id fixture) (fixture-kind fixture))))

(defn- rig-group-ids [rig role-groups]
  (concat (mapcat :groups (:fixtures rig)) (keys role-groups)))

(defn rig-names
  "Disambiguated wire IDs of the rig's fixtures, patch groups and declared roles."
  ([rig] (rig-names rig (roles/groups rig)))
  ([rig role-groups]
   {:fixture (wire-names (map :id (:fixtures rig)))
    :group (wire-names (rig-group-ids rig role-groups))}))

(defn- group-ids [names fixture]
  (mapv #(wid names :group %) (:groups fixture)))

(defn- height-layers [positions]
  (count (distinct (map #(Math/round (/ (double (second %)) 0.5)) positions))))

(defn- clamp01 [x] (max 0.0 (min 1.0 (double x))))

(defn rig-signature
  "Build the original observation v1 descriptor from projected metrics.
  Retained for callers that compare or produce historical observations."
  [{:keys [counts extent density symmetry caps]}]
  (let [n (max 1 (get counts "fixtures" 0))
        share #(/ (get counts % 0) (double n))
        [w h d] extent]
    {"v" rig-signature-version
     "x" (mapv (comp qn clamp01)
               [(share "mover") (share "wash") (share "pixel") (share "dimmer") (share "fog")
                (/ (Math/log10 (inc n)) 4.0) (/ w 20.0) (/ h 10.0) (/ d 20.0)
                (/ (get density "per_m2" 0.0) 2.0) (/ (get density "height_layers" 0) 8.0) symmetry
                (/ (get caps "rgb" 0) (double n)) (/ (get caps "dim" 0) (double n))
                (/ (get caps "strobe" 0) (double n)) (/ (get caps "zoom" 0) (double n))])}))

(defn- canonical-rig-signature [rig]
  (let [sig (reference/signature rig)]
    {"v" canonical-rig-signature-version
     "x" (mapv qn (:x sig))
     "class" (name (:class (reference/classify-signature sig)))}))

(defn- fixture-groups
  "Patched groups, with a fixture kind or ungrouped fallback."
  [patch-ids fixtures]
  (let [patched? (some seq (vals patch-ids))]
    (reduce (fn [m f]
              (let [ids (or (seq (patch-ids (:id f)))
                            [(if patched? "ungrouped" (fixture-kind f))])]
                (reduce #(update %1 %2 (fnil conj []) f) m ids)))
            (sorted-map) fixtures)))

(defn rig-section
  "Geometry in raw metres (the scene contract's right-handed, Y-up rig space)
  and normalised to the rig's bounding box (-1..1 per axis), fixture types,
  patch groups and declared roles, counts, density and the canonical descriptor. Unpaged."
  [rig fixture-types]
  (let [fixtures (vec (:fixtures rig))
        role-groups (roles/groups rig)
        names (rig-names rig role-groups)
        positions (keep geometry/fixture-position fixtures)
        [lo hi] (geometry/bounds positions)
        box {:min lo :max hi}
        origin [0.0 0.0 0.0]
        extent (mapv - hi lo)
        room (:room rig)
        floor (if (and (finite? (:width room)) (finite? (:depth room)))
                (* (double (:width room)) (double (:depth room)))
                (* (max 1.0 (first extent)) (max 1.0 (nth extent 2))))
        kinds (frequencies (map fixture-kind fixtures))
        universes (count (distinct (keep :universe fixtures)))
        counts (into (sorted-map "fixtures" (count fixtures) "universes" universes) kinds)
        nn (geometry/nearest-neighbour-median positions)
        density (cond-> {"per_m2" (qm (/ (count fixtures) (max 1.0 floor)))
                         "height_layers" (height-layers positions)}
                  nn (assoc "nn_median_m" (qm nn)))
        by-id (into {} (map (juxt :id identity)) fixtures)
        patch-ids (into {} (map (fn [{:keys [id groups]}]
                                 ;; The selector gives an exact role key priority
                                 ;; when reading an older patch with a collision.
                                 [id (into [] (comp (remove role-groups) (map #(wid names :group %)) (distinct)) groups)]))
                        fixtures)
        members-by-role (into (sorted-map) (map (fn [[role heads]] [(wid names :group role) (mapv by-id heads)])) role-groups)
        roles-by-fixture (reduce-kv (fn [m wire members]
                                     (reduce #(update %1 (:id %2) (fnil conj []) wire) m members))
                                   {} members-by-role)
        groups (into (fixture-groups patch-ids fixtures) members-by-role)
        npos (fn [p] (if p (roles/npos box p) origin))
        type-row (fn [f]
                   (let [t (get fixture-types (:fixture-type-id f))
                         beam (or (:beam-angle f) (:beam-angle t))
                         watts (or (:max-watts f) (:max-watts t))]
                     (cond-> {"kind" (fixture-kind f) "caps" (capabilities f)}
                       (finite? beam) (assoc "beam_deg" (qm beam))
                       (finite? watts) (assoc "watts" (qm watts)))))]
    (cond->
     {"units" {"pos" "m" "axes" "x=width y=up z=depth" "angle" "deg"}
     "bounds" {"min" (mapv qm lo) "max" (mapv qm hi)}
     "counts" counts
     "density" density
     "sig" (canonical-rig-signature rig)
     "types" (into (sorted-map) (map (fn [f] [(type-id f) (type-row f)])) fixtures)
     "fixtures" {"legend" ["type" "groups" "pos" "npos"]
                 "rows" (keyed (for [{:keys [id] :as f} fixtures
                                     :let [p (geometry/fixture-position f)]]
                                 [(wid names :fixture id)
                                  [(type-id f) (into (patch-ids id) (get roles-by-fixture id))
                                   (mapv qm (or p origin)) (mapv qm (npos p))]]))}
     "groups" {"legend" (cond-> ["n" "ncentroid" "nextent"] (seq role-groups) (conj "role"))
               "rows" (into (sorted-map)
                            (map (fn [[id members]]
                                   (let [ps (mapv (comp npos geometry/fixture-position) members)
                                         [glo ghi] (geometry/bounds ps)]
                                     [id (cond-> [(count members)
                                                   (mapv qm (apply mapv (fn [& xs] (/ (reduce + xs) (count xs))) ps))
                                                   (mapv qm (mapv - ghi glo))]
                                           (seq role-groups) (conj (contains? members-by-role id)))])))
                            groups)}}
      (map? room) (assoc "room" {"size" [(qm (:width room)) (qm (:height room)) (qm (:depth room))]}))))

;; Catalogue ---------------------------------------------------------------------------

(def ^:private type-names
  {:number "num" :integer "int" :boolean "bool" :enum "enum" :color "color" :gradient "grad"
   :vector "vec" :range "range"})

(def ^:private normalised-attributes
  #{:dimmer :zoom :focus :strobe :pan :tilt :shutter :iris :frost :fog :speed})

(defn- direct-attributes
  "Output attribute fed directly by each parameter: {param #{attribute}}."
  [definition]
  (reduce (fn [m {:keys [attribute value]}]
            (if (and (map? value) (= :param (:op value)) (:key value))
              (update m (:key value) (fnil conj #{}) attribute) m))
          {} (registry/output-entries (:outputs definition))))

(defn parameter-unit
  "A declared `:unit` when the schema has one; otherwise inferred: `rgb` for
  colours and gradients, `norm` for a parameter that drives a 0..1 output
  attribute directly, `m` for one that drives world-space aim. nil when no
  rule applies; never guessed past these (research decision D7)."
  [schema attributes]
  (let [declared (:unit schema)]
    (cond
      (or (keyword? declared) (string? declared)) (wire-id declared)
      (#{:color :gradient} (:type schema)) "rgb"
      (and (#{:number :integer} (:type schema)) (seq attributes) (every? normalised-attributes attributes)) "norm"
      (and (= :vector (:type schema)) (contains? attributes :aim)) "m"
      :else nil)))

(defn- parameter-row [schema attributes]
  (let [t (:type schema)]
    [(if (= :vector t) (str "vec" (:size schema)) (get type-names t (wire-id t)))
     (quantise-value t (:default schema))
     (qv qn (:bounds schema))
     (parameter-unit schema attributes)
     (qv qn (:recommended schema))]))

(defn- musical? [entry] (subscribers/musical-definition? entry))

(defn registry-names
  "Disambiguated wire IDs of every cue and effect (`wire-names`), from the
  registry alone, so a cue left out of the catalogue still keeps its name."
  [registry]
  {:cue (wire-names (keys (:cues registry)))
   :effect (wire-names (keys (:effects registry)))})

(defn catalog-section
  "Effects and cues an agent may launch or edit. Scene-owner, show-control and
  code-cue definitions are left out: the scheduler refuses them to an agent.
  Unpaged."
  [registry]
  (let [names (registry-names registry)
        effects (filter musical? (vals (:effects registry)))
        cues (filter #(and (musical? %) (musical? (registry/cue-effect registry %))) (vals (:cues registry)))]
    {"param_legend" ["type" "default" "bounds" "unit" "recommended"]
     "effects" {"legend" ["ver" "cats" "params"]
                "rows" (keyed (map (fn [e]
                                     (let [direct (direct-attributes e)]
                                       [(wid names :effect (:id e))
                                        [(:version e) (mapv wire-id (registry/definition-categories e))
                                         (keyed-local (keep (fn [[k s]] (when (map? s) [k (parameter-row s (get direct k))]))
                                                      (:params e)))]]))
                                   effects))}
     "cues" {"legend" ["effect" "prio" "params"]
             "rows" (keyed (map (fn [c]
                                  (let [effect (registry/cue-effect registry c)]
                                    [(wid names :cue (:id c))
                                     [(wid names :effect (:effect-id c)) (or (:priority c) 0) (param-values (:params effect) (:params c))]]))
                                cues))}}))

;; Clock ----------------------------------------------------------------------------------

(defn- meter-of [model]
  (let [{:keys [beats-per-bar bars-per-phrase]} (or (get-in model [:transport :meter]) {})]
    {:beats-per-bar (if (pos-int? beats-per-bar) beats-per-bar 4)
     :bars-per-phrase (if (pos-int? bars-per-phrase) bars-per-phrase 4)}))

(defn clock-section
  "Fixed size: never paged."
  [model]
  (let [{:keys [beat bpm playing? source]} (:transport model)
        {:keys [beats-per-bar bars-per-phrase]} (meter-of model)
        beat (double (or beat 0.0))
        bar (long (Math/floor (/ beat beats-per-bar)))
        phrase (long (Math/floor (/ bar bars-per-phrase)))
        phrase-beats (* beats-per-bar bars-per-phrase)]
    {"beat" (qb beat)
     "pos" {"phrase" phrase "bar" bar "beat" (qb (- beat (* bar beats-per-bar)))}
     "bpm" (qm (or bpm 120.0))
     "meter" {"beats_per_bar" beats-per-bar "bars_per_phrase" bars-per-phrase}
     "playing" (boolean playing?)
     "source" (wire-id (or source :manual))
     "next" {"bar" (double (* (inc bar) beats-per-bar)) "phrase" (double (* (inc phrase) phrase-beats))}
     "tempo_map" [{"from_beat" 0.0 "bpm" (qm (or bpm 120.0))}]}))

;; Running instances ---------------------------------------------------------------------

(defn owner-alias
  "The opaque alias of an agent session: `a` and six hex digits of the
  SHA-256 of the store's random salt and the session ID. Stable for one
  runtime's store, different in another, and not reversible to the
  conversation ID."
  [salt session-id]
  (str "a" (subs (sha256-hex (str salt "\u0000" session-id)) 0 6)))

(defn- owner
  "The adapter that launched or posted something, as an ID. A source whose
  session is the consumer's own is marked `<adapter>:self`. Another agent
  session is `agent:` and its opaque alias, so agents can tell each other's
  work apart; human surfaces are named by adapter only. No session or
  conversation ID is ever projected."
  [source {:keys [session salt]}]
  (let [adapter (or (wire-id (:adapter source)) "unknown")
        session-id (:session-id source)]
    (cond
      (and (string? session) (= session session-id)) (str adapter ":self")
      (and (= "agent" adapter) (some? session-id)) (str adapter ":" (owner-alias salt session-id))
      :else adapter)))

(defn- viewer
  "Who reads a section: {:session (the consumer, or nil) :salt (the store's
  owner alias salt, required)}."
  [reader]
  (when-not (and (map? reader) (string? (:salt reader)))
    (throw (ex-info "A section reader names its session and the store's alias salt" {:reader-keys (when (map? reader) (keys reader))})))
  reader)

(defn instance-names
  "Disambiguated wire IDs of the running instances (`wire-names`)."
  [model]
  {:instance (wire-names (keys (:instances model)))})

(defn- param-names
  "Parameter wire IDs of one running instance or definition: its schema keys
  and its current parameter keys, each set disambiguated on its own as the
  catalogue and the run table send them."
  [schemas params]
  (merge (wire-names (keys params)) (wire-names (keys schemas))))

(defn- end-beat [instance]
  (let [{:keys [duration started-at]} (:duration-timer instance)]
    (when (and (= :beats (:unit duration)) (finite? started-at) (finite? (:value duration)))
      (qb (+ (double started-at) (double (:value duration)))))))

(defn- operator-held?
  "A scene-owner, show-control or code-cue instance: it stays with the
  operator and the scheduler refuses it to an agent."
  [model instance]
  (let [cue (get-in model [:registry :cues (:cue-id instance)])]
    (not (and (musical? (:definition instance)) (or (nil? cue) (musical? cue))))))

(defn run-section
  "Running instances by ID. `reader` is {:session :salt}: the consumer
  session and the store's owner alias salt (`create-store` makes it)."
  [model reader]
  (let [reader (viewer reader)
        names (merge (registry-names (:registry model)) (instance-names model))]
    {"legend" ["cue" "effect" "ver" "phase" "prio" "opacity" "start_beat" "end_beat" "owner" "params" "operator"]
     "rows" (keyed (map (fn [[k i]]
                          [(wid names :instance k)
                           [(wid names :cue (:cue-id i)) (wid names :effect (:effect-id i)) (:effect-version i)
                            (wire-id (or (:phase i) :running)) (or (:priority i) 0)
                            (qn (get-in i [:system :opacity] 1.0)) (qb (:started-at-beat i)) (end-beat i)
                            (owner (:source i) reader)
                            (param-values (get-in i [:definition :params]) (:params i))
                            (operator-held? model i)]])
                        (:instances model)))}))

;; Schedule --------------------------------------------------------------------------------

(defn- destination [model names {:keys [target instance-id param variable]}]
  (case target
    :param (let [i (get-in model [:instances instance-id])]
             (str (wid names :instance instance-id) "/"
                  (wid {:param (param-names (get-in i [:definition :params]) (:params i))} :param param)))
    :opacity (str (wid names :instance instance-id) "/opacity")
    :variable (str "var/" (wire-id variable))
    (wire-id target)))

(defn- schedule-event-ids
  "Every event ID the schedule shows: pending, ramping and recent."
  [model view]
  (concat (map :event-id (:upcoming view)) (map :event-id (get-in model [:event-subscribers :ramps]))
          (map :event-id (:recent view))))

(defn event-names
  "Disambiguated wire IDs of the schedule's events (`wire-names`)."
  ([model] (event-names model (subscribers/schedule-view model)))
  ([model view] {:event (wire-names (schedule-event-ids model view))}))

(defn sched-section
  "Upcoming events and ramps by ID with their owners, and recent outcomes.
  Event labels are free text and are not projected. Unpaged. `reader` is
  {:session :salt}, as for `run-section`."
  [model reader]
  (let [reader (viewer reader)
        {:keys [upcoming recent] :as view} (subscribers/schedule-view model)
        names (merge (event-names model view) (instance-names model))]
    {"legend" {"upcoming" ["due_beat" "id" "op" "owner"]
               "ramps" ["id" "dest" "progress" "value" "to" "end_beat" "owner" "end_ms"]
               "recent" ["id" "status" "reason" "code"]}
     "upcoming" (mapv (fn [{:keys [due-beat event-id op source]}]
                        [(qb due-beat) (wid names :event event-id) (wire-id op) (owner source reader)])
                      upcoming)
     "ramps" (mapv (fn [r]
                     (let [[progress value] (subscribers/ramp-progress model r)]
                       [(wid names :event (:event-id r)) (destination model names (:destination r)) (qn progress)
                        (quantise-value nil value) (quantise-value nil (:to r))
                        (when (= :beats (:unit r)) (qb (:end r)))
                        (owner (:source r) reader)
                        (when (= :ms (:unit r)) (qn (:end r)))]))
                   (get-in model [:event-subscribers :ramps]))
     "recent" (mapv (fn [{:keys [event-id status reason code]}]
                      (let [reason (when (keyword? reason) reason)
                            code (when (keyword? code) code)]
                        (cond-> [(wid names :event event-id) (wire-id status) (wire-id (or reason code))]
                          (and reason code) (conj (wire-id code)))))
                    (take-last 8 recent))}))

(defn feedback-section
  "This session's recent outcomes, newest last, each joined to the decision
  that posted it (#853): `decision` names the posting decision, also when a
  later one moved or cancelled the event; an event posted outside a decision
  has none. The newest that fit the section budget are sent.
  Other sessions' outcomes and every session ID stay out. `reader` is
  {:session :salt}."
  [model reader]
  (let [{:keys [session]} (viewer reader)
        {:keys [recent] :as view} (subscribers/schedule-view model)
        names (event-names model view)
        own? (fn [{:keys [source]}]
               (and (= :agent (:adapter source))
                    (= session (let [id (:session-id source)] (if (keyword? id) (name id) (some-> id str))))))]
    (if-not (string? session)
      []
      (mapv (fn [{:keys [event-id status reason code decision-id at-beat]}]
              (let [decision (when (string? decision-id) decision-id)
                    why (or (when (keyword? reason) reason) (when (keyword? code) code))]
                (cond-> {"event" (wid names :event event-id) "status" (wire-id status)}
                  decision (assoc "decision" decision)
                  why (assoc "reason" (wire-id why))
                  (finite? at-beat) (assoc "at_beat" (qb at-beat)))))
            (take-last 8 (filter own? recent))))))

;; Audio -----------------------------------------------------------------------------------

(def ^:private stale-audio-ms 2000.0)

(defn audio-section
  "The public energy signal and the analyser's features from the committed
  model. Features older than two seconds are reported unavailable. A fixed
  set of fields: never paged."
  [model]
  (let [features (get-in model [:variables :audio :features])
        age-ms (when (finite? (:time-ms features)) (- (double (:time-ms model 0)) (double (:time-ms features))))
        fresh? (and age-ms (<= age-ms stale-audio-ms))
        bpm (double (or (get-in model [:transport :bpm]) 120.0))
        energy (get-in model [:variables :audio/energy])]
    (if-not fresh?
      {"ok" false}
      (cond-> {"ok" true "age_beats" (qb (max 0.0 (/ (* age-ms bpm) 60000.0)))}
        (finite? energy) (assoc "energy" (qn energy))
        (finite? (:rms features)) (assoc "rms" (qn (:rms features)))
        (finite? (:relative-energy features)) (assoc "relative" (qn (:relative-energy features)))
        (some? (:breakdown? features)) (assoc "breakdown" (boolean (:breakdown? features)))
        (keyword? (:energy-class features)) (assoc "class" (wire-id (:energy-class features)))
        (some finite? (map features [:low-rms :mid-rms :high-rms]))
        (assoc "bands" {"low" (qn (:low-rms features)) "mid" (qn (:mid-rms features)) "high" (qn (:high-rms features))})))))

;; Look ------------------------------------------------------------------------------------

(defn rig-index
  "The read-side meter and fixture membership, shared by committed-look readers."
  [rig]
  (delay
    (let [fixtures (:fixtures rig)
          names (rig-names rig)
          memberships (when (some #(seq (:groups %)) fixtures)
                        (into {}
                              (map (fn [{:keys [id groups]}]
                                     [id (if (seq groups)
                                           (mapv #(vector (wid names :group %) %) (distinct groups))
                                           [["ungrouped" nil]])]))
                              fixtures))]
      (look/prepare fixtures memberships #(wid names :fixture %)))))

(defn look-section
  "The versioned measured look. A full observation includes fixture rows."
  ([model output profile] (look-section model output profile (rig-index (:rig model))))
  ([model output profile index]
   (look-section model output profile index nil))
  ([model output profile index movement]
   (look/project (get model :frame-number 0) output index (= :full profile) movement)))

;; Budgets and humans -------------------------------------------------------------------------

(defn budgets-section
  "The frame, schedule and lighting budget summary."
  [model output frame-rate]
  (let [schedule (get model :event-subscribers)
        budget (get-in output [:lighting-budget :global])]
    (cond-> {"frame" {"deadline_ms" (qm (/ 1000.0 (double (or frame-rate 40))))
                      "instances" (count (:instances model))}
             "sched" {"events" [(count (:runs schedule)) 256] "ramps" [(count (:ramps schedule)) 256] "batch" 64
                      "agent_launches_per_beat" (launch-budget/configured-limit model)}}
      (map? budget)
      (assoc "light" (cond-> {}
                       (finite? (:limit-watts budget)) (assoc "limit_w" (qm (:limit-watts budget)))
                       (finite? (:used-watts budget)) (assoc "use_w" (qm (:used-watts budget)))
                       (integer? (:max-lit budget)) (assoc "max_lit" (:max-lit budget))
                       (integer? (:lit budget)) (assoc "lit" (:lit budget)))))))

(defn- human-levels [model]
  {"master" (qn (clamp01 (or (:master model) 1.0)))
   "blackout" (boolean (:blackout? model))})

(defn humans-section
  "Master, blackout, and the unpaged current performer holds. `dest` shares
  the schedule's wire spelling; `target` distinguishes system opacity from
  a parameter named opacity. A slash in an instance ID needs the explicit
  instance component to mark where its parameter ID starts."
  [model]
  (let [current (holds/projection model)
        names (when (seq current) (instance-names model))]
    (assoc (human-levels model) "holds"
           (->> current
                (map (fn [{:keys [source touched-beat released-beat until-beat] d :destination}]
                       (let [target (:target d)
                             instance (when (= :param target) (wid names :instance (:instance-id d)))]
                         (cond-> {"dest" (destination model names d)
                                  "target" (wire-name target)
                                  "by" (owner (select-keys source [:adapter]) nil)
                                  "since_beat" touched-beat}
                           (and instance (str/includes? instance "/")) (assoc "instance" instance)
                           (some? released-beat) (assoc "released_beat" released-beat)
                           (some? until-beat) (assoc "until_beat" until-beat)))))
                (sort-by (juxt #(get % "dest") #(get % "target") #(get % "instance")))
                vec))))

;; Paging -----------------------------------------------------------------------------------------

(defn- table-paths
  "What pages when a section exceeds its budget, largest first. A path to a
  {legend, rows} table keeps its first rows in ID order; a path to an array
  keeps its first items (the schedule is in due order)."
  [section]
  (case section
    "rig" [["fixtures"] ["groups"]]
    "catalog" [["cues"] ["effects"]]
    "run" [[]]
    "sched" [["upcoming"] ["ramps"]]
    "look" [["fixtures"] ["groups"]]
    "humans" [["holds"]]
    []))

(defn- raw-rows [target path]
  (if (or (vector? target) (= path ["types"])) target (get target "rows")))

(defn- page-at
  "`value` with the table at `path` cut to its first `keep-n` rows and marked
  `more` with its total. Unmarked (`mark?` false), only the rows are cut: the
  bytes the unpaged value has besides its rows."
  ([value path keep-n] (page-at value path keep-n true))
  ([value path keep-n mark?]
   (let [target (get-in value path)
         rows (raw-rows target path)
         total (count rows)]
     (cond
       (and mark? (>= keep-n total)) value

       (vector? target)
       (let [k (last path) parent (butlast path)
             paged (cond-> (assoc (get-in value parent) k (subvec target 0 (min keep-n total)))
                     mark? (assoc "more" true (str k "_total") total))]
         (if (seq parent) (assoc-in value parent paged) paged))

       (= path ["types"])
       (cond-> (assoc value "types" (into (sorted-map) (take keep-n rows)))
         mark? (assoc "more" true "types_total" total))

       :else
       (let [paged (cond-> (assoc target "rows" (into (sorted-map) (take keep-n rows)))
                     mark? (assoc "more" true "total" total))]
         (if (seq path) (assoc-in value path paged) paged))))))

(defn- page-size [value path]
  (count (raw-rows (get-in value path) path)))

(defn- item-sizes
  "Size of each keyed row or array item as canonical JSON, in page
  order, each encoded once."
  [rows text-size]
  (if (vector? rows)
    (mapv #(text-size (canonical-json %)) rows)
    (mapv (fn [[k v]]
            (let [sb (StringBuilder.)]
              (write-string! sb (wire-name k)) (.append sb \:) (write-json! sb v)
              (text-size (.toString sb))))
          rows)))

(defn- largest-page
  "nil when `value` is within `limit` bytes with every row of the table at
  `path`; otherwise the most leading rows that keep it within, found in one
  pass. A table of k rows encodes to its value without rows (marked `more`
  when paged) plus the first k rows' bytes and k-1 commas, exactly, because
  canonical JSON is context free and a page keeps its rows' order."
  ([value path limit text-size]
   (largest-page value path limit text-size (item-sizes (raw-rows (get-in value path) path) text-size)))
  ([value path limit text-size items]
   (let [commas (max 0 (dec (count items)))
         whole (+ (text-size (canonical-json (page-at value path 0 false))) (reduce + 0 items) commas)
         empty-bytes (text-size (canonical-json (page-at value path 0)))]
     (when (> whole limit)
       (loop [k 0 bytes empty-bytes [b & more] items]
         (let [next-bytes (when b (+ bytes (long b) (if (pos? k) 1 0)))]
           (if (and next-bytes (<= next-bytes limit)) (recur (inc k) next-bytes more) k)))))))

(defn- fit-tables [value paths limit]
  (reduce (fn [v path]
            (if (zero? (page-size v path)) v
              (if-let [k (largest-page v path limit utf8-size)]
                (page-at v path k)
                (reduced v))))
          value paths))

(defn- fit-section
  "Page a section to its budget. A paged table keeps its first rows in ID
  order and carries `more` and `total` (`<array>_total` for an array);
  nothing is cut without saying so. `inspect` reads the remaining rows. Each
  row of a pageable table is encoded once; whether it fits and the page
  size are found by summing. A section without pageable tables is a fixed
  set of fields and is returned as it is."
  [profile section scale value]
  (fit-tables value (table-paths section) (* 3 (section-budget profile section scale))))

(defn- prepare-humans [value]
  (let [rows (get value "holds")]
    {:value value
     :size (delay (utf8-size (canonical-json value)))
     :paged (delay (let [items (mapv canonical-json rows)
                         source (text-digest (str "[" (str/join "," items) "]"))]
                     [(assoc value "holds_source" source) (mapv utf8-size items)]))}))

(defn- fit-humans [profile scale {:keys [value size paged]}]
  (let [rows (get value "holds")
        limit (* 3 (section-budget profile "humans" scale))
        max-inline 64]
    (if (or (empty? rows)
            (and (<= (count rows) max-inline) (<= @size limit)))
      value
      (let [[value sizes] @paged
            path ["holds"]
            n (or (largest-page value path limit utf8-size sizes) (count rows))]
        (page-at value path (min max-inline n))))))

(defn- fit-slow-section [profile section scale unpaged source-digest]
  (let [limit (* 3 (section-budget profile section scale))]
    (if (<= (utf8-size (canonical-json unpaged)) limit)
      unpaged
      (fit-tables (assoc unpaged "source" source-digest) (table-paths section) limit))))

(defn- fit-compact-rig [scale unpaged source-digest]
  ;; Rig identifiers are ASCII wire IDs and its other strings are literals.
  ;; The pinned tokenizers' NFC leaves the canonical JSON bytes unchanged.
  (let [limit (section-budget :compact "rig" scale)
        size (comp utf8-size canonical-json)]
    (if (<= (size unpaged) limit)
      unpaged
      (let [paged (fit-tables (assoc unpaged "source" source-digest)
                              [["fixtures"] ["types"] ["groups"]] limit)]
        ;; When even the fixed metadata cannot fit, send the rig by digest.
        (when (<= (size paged) (section-budget :compact "rig")) paged)))))

;; Document ----------------------------------------------------------------------------------------

(defn- identity-of [{:keys [runtime-id state]}]
  (let [model (:model state)]
    {"runtime" (or (wire-id runtime-id) "runtime")
     "show" (or (wire-id (:show-id model)) "show")
     "epoch" (or (:epoch model) 0)
     "rev" (or (:revision model) 0)
     "frame" (get model :frame-number 0)
     "gen" (long (or (:transport-generation state) 0))}))

(defn- memo
  "Memoise `compute` in `cache` under `slot`, by the identity of `inputs`."
  [cache slot inputs compute]
  (let [cached (get @cache slot)]
    (if (and cached (= (count inputs) (count (:inputs cached))) (every? true? (map identical? inputs (:inputs cached))))
      (:value cached)
      (let [value (compute)]
        (swap! cache assoc slot {:inputs inputs :value value})
        value))))

(defn- wire-forecast-cost [value]
  ;; The canonical number format has six decimal places and a magnitude cap.
  ;; A positive value outside that range has no numeric wire estimate.
  (when (finite? value)
    (let [encoded (format-number value)]
      (when-not (or (= "null" encoded) (and (= "0" encoded) (pos? value)))
        value))))

(defn- launch-forecast-section [cache model unit-cost]
  (let [runs (get-in model [:event-subscribers :runs])
        empty-forecast {"legend" ["due_beat" "launch_count" "unestimated_event_count" "estimated_cost"]
                        "scope" "scheduled_agent_launches" "calibration" nil "beats" []}]
    (if (or (seq runs) unit-cost)
      ;; The scheduler can commit a new vector with the same pending runs.
      (let [cached-runs (get-in @cache [:launch-forecast :inputs 0])
            runs-key (if (= runs cached-runs) cached-runs runs)]
        (memo cache :launch-forecast [runs-key (:registry model) (:pages model) (get-in model [:rig :fixtures]) unit-cost]
              #(let [{:keys [beats unit-cost]} (subscribers/launch-forecast model unit-cost)
                     cost (wire-forecast-cost (:value unit-cost))
                     beats (mapv (fn [{:keys [due-beat launch-count unestimated-event-count estimated-cost]}]
                                   [(if (< (abs due-beat) 1e21) due-beat (str due-beat))
                                    launch-count unestimated-event-count (when cost (wire-forecast-cost estimated-cost))])
                                 beats)]
                 (cond-> (assoc empty-forecast "beats" beats)
                   cost (assoc "calibration" {"value" cost "unit" (wire-name (:unit unit-cost))})
                   (seq beats) (assoc "beats_source" (digest beats))))))
      empty-forecast)))

(defn- unpaged-slow
  "A slow section before paging, computed once per input identity for every
  profile and for `inspect`."
  [cache section model]
  (case section
    "rig" (memo cache [:unpaged "rig"] [(:rig model) (get-in model [:registry :fixtures])]
                #(rig-section (:rig model) (get-in model [:registry :fixtures])))
    "catalog" (memo cache [:unpaged "catalog"] [(:registry model)] #(catalog-section (:registry model)))
    "goals" (memo cache [:unpaged "goals"] [(goals/stored model)] #(goals/observation model))))

(defn- page-source-digest [cache section unpaged]
  (memo cache [:page-source section] [unpaged] #(digest unpaged)))

(defn- fit-goals [profile scale unpaged source-digest]
  (let [limit (section-budget profile "goals" scale)]
    (if (or (empty? unpaged) (<= (normalized-byte-bound (canonical-json unpaged)) limit))
      unpaged
      ;; Include the source digest so changing even an off-page goal invalidates
      ;; the block digest, wake reason, and any retained page basis.
      (let [value {"items" unpaged "source" source-digest}
            path ["items"]]
        (page-at value path (largest-page value path limit normalized-byte-bound))))))

(defn- slow-block [cache section model profile scale]
  (let [unpaged (unpaged-slow cache section model)]
    (memo cache [:block section profile scale] [unpaged]
          #(let [source-digest (page-source-digest cache section unpaged)
                 value (cond
                         (= section "goals") (fit-goals profile scale unpaged source-digest)
                         (and (= section "rig") (= profile :compact)) (fit-compact-rig scale unpaged source-digest)
                         :else (fit-slow-section profile section scale unpaged source-digest))]
             {:value value :digest (if (or (nil? value) (identical? value unpaged)) source-digest (digest value))
              :source-digest source-digest}))))

(defn- look-plan [cache rig]
  (memo cache [:look-rig-plan look-version] [rig] #(rig-index rig)))

(defn- state-look [cache {:keys [model output status lighting-history]} profile]
  ;; A failed owner cycle can accept a rig edit while retaining its last
  ;; packet. The old addresses and poses cannot be read through the new rig.
  (if (:error status)
    (look/unavailable (get model :frame-number 0) (= :full profile))
    (look-section model output profile (look-plan cache (:rig model))
                  (get-in lighting-history [:activity :samples :movement]))))

(defn committed-look
  "Project unpaged L0 and L1 from the same read path as a Studio observation."
  [store state]
  (state-look (:cache store) state :compact))

(defn- document-source
  "Scale-independent projections for one read of one committed state."
  [cache {:keys [state frame-rate launch-unit-cost] :as input} profile {:keys [session salt]}]
  (when-not (profiles profile) (throw (ex-info "Unknown observation profile" {:profile profile})))
  (let [model (:model state)
        ;; Without the store's salt, aliases are salted once per cache.
        salt (or salt (::salt (swap! cache update ::salt #(or % (str (UUID/randomUUID))))))
        reader {:session session :salt salt}
        budgets (budgets-section model (:output state) frame-rate)]
    {:id (identity-of input)
     :model model
     :holds (prepare-humans (humans-section model))
     :sections {"clock" (clock-section model)
                "run" (run-section model reader)
                "sched" (sched-section model reader)
                "audio" (audio-section model)
                "signals" {}
                "look" (state-look cache state profile)
                "budgets" (cond-> budgets
                            (not= :tick profile) (assoc "forecast" (launch-forecast-section cache model launch-unit-cost)))
                "agents" {}
                "feedback" (feedback-section model reader)}}))

(defn- fit-feedback
  "The newest outcomes that fit limit bytes: feedback is a recent window, so
  the oldest go first."
  [entries limit]
  (loop [entries (vec entries)]
    (if (and (seq entries) (> (utf8-size (canonical-json entries)) limit))
      (recur (subvec entries 1))
      entries)))

(defn- fit-document [cache {:keys [id model sections holds]} profile scale]
  (let [slow (into {} (map (fn [s] [s (slow-block cache s model profile scale)])) slow-sections)
        fit (fn [value section] (fit-section profile section scale value))
        dynamic (-> sections
                    (update "run" fit "run")
                    (update "sched" fit "sched")
                    (update "look" fit "look")
                    (update "budgets" fit-tables [["forecast" "beats"]]
                            (* 3 (section-budget profile "budgets" scale)))
                    (assoc "humans" (fit-humans profile scale holds))
                    (update "feedback" fit-feedback (* 3 (section-budget profile "feedback" scale))))
        blocks (into (sorted-map) (map (fn [[s b]] [s (:digest b)])) slow)
        content (digest {"blocks" blocks "sections" dynamic})]
    {:profile profile :id id :blocks blocks
     :slow (into {} (map (fn [[s b]] [s (:value b)])) slow)
     :page-sources (into {} (map (fn [[s b]] [s (:source-digest b)])) slow)
     :sections dynamic
     :digest content
     :token (str "o-" (subs (digest {"id" id "content" content "profile" (name profile)}) 7))}))

(defn document
  "Project one committed state into the logical observation: identity, block
  digests and every section for `profile`. `input` is {:runtime-id
  :frame-rate :state}, where :state is the committed state reference. `cache`
  (an atom) memoises slow sections by input identity; pass (atom {}) for a
  one-off projection. Options: :session (the consumer, for `self` owners),
  :salt (the store's owner alias salt; a random one kept in `cache` when
  absent) and :scale (section budgets are
  multiplied by it; default 1)."
  ([cache input profile] (document cache input profile {}))
  ([cache input profile {:keys [scale] :or {scale 1.0} :as options}]
   (fit-document cache (document-source cache input profile options) profile scale)))

(defn- bar-of [doc] (get-in doc [:sections "clock" "pos" "bar"]))

(defn- phrase-of [doc] (get-in doc [:sections "clock" "pos" "phrase"]))

(def wake-reasons
  "Every wake reason the projection emits. Snapshots: start, resync, epoch,
  overflow. Deltas: the rest."
  ["start" "resync" "epoch" "overflow"
   "grid:phrase" "grid:bar" "block:rig" "block:catalog" "block:goals" "run" "sched" "human"
   "event:audio/section-change" "event:lighting/flash-guard" "event:transport/set"])

(defn stream-marker
  "Cheap source values for musical cadence and structural wakes. Schedule
  structure can wake immediately, while ramp progress rides the musical grid.
  Retain the hold inputs by value without projecting the hold list."
  [{:keys [model transport-generation]}]
  (let [clock (clock-section model)
        transport (:transport model)
        ;; The projection, not the raw records, which outlive their grace (#645).
        held (not-empty (holds/projection model))]
    {:frame (:frame-number model 0)
     :values {"grid:bar" (get-in clock ["pos" "bar"])
              "grid:phrase" (get-in clock ["pos" "phrase"])
              "block:rig" [(:rig model) (get-in model [:registry :fixtures])]
              "block:catalog" (:registry model)
              "block:goals" (goals/stored model)
              "run" (count (:instances model))
              "sched" (assoc (select-keys (:event-subscribers model) [:runs :ramps :recent])
                             :agent-launches-per-beat (launch-budget/configured-limit model))
              "human" [(human-levels model) held (when held [(holds/grace-bars model) (:meter transport)])]
              "event:transport/set" [transport-generation (select-keys transport [:playing? :source :meter])]}}))

(defn stream-wakes
  "Return wake reasons between two stream markers and the event frames after
  the first marker."
  [previous current event-frames]
  (if-not previous
    #{}
    (let [before (:values previous)
          structural (keep (fn [[reason value]] (when (not= (get before reason) value) reason))
                           (:values current))]
      (into (set structural) (keep (fn [[reason frame]] (when (< (:frame previous) frame) reason)))
            event-frames))))

(defn- delta-wake [base doc]
  (cond-> []
    (not= (phrase-of base) (phrase-of doc)) (conj "grid:phrase")
    (not= (bar-of base) (bar-of doc)) (conj "grid:bar")
    (not= (get-in base [:blocks "rig"]) (get-in doc [:blocks "rig"])) (conj "block:rig")
    (not= (get-in base [:blocks "catalog"]) (get-in doc [:blocks "catalog"])) (conj "block:catalog")
    (not= (get-in base [:blocks "goals"]) (get-in doc [:blocks "goals"])) (conj "block:goals")
    (not= (set (keys (get-in base [:sections "run" "rows"]))) (set (keys (get-in doc [:sections "run" "rows"])))) (conj "run")
    (or (not= (get-in base [:sections "sched"]) (get-in doc [:sections "sched"]))
        (not= (get-in base [:sections "budgets" "sched" "agent_launches_per_beat"])
              (get-in doc [:sections "budgets" "sched" "agent_launches_per_beat"]))) (conj "sched")
    (not= (get-in base [:sections "humans"]) (get-in doc [:sections "humans"])) (conj "human")))

(defn- same-show? [a b]
  (= (select-keys (:id a) ["runtime" "show" "epoch"]) (select-keys (:id b) ["runtime" "show" "epoch"])))

(defn- atomic?
  "Numeric vectors (colours, positions, bounds) and scalars change as a whole."
  [v]
  (not (or (map? v) (and (vector? v) (some coll? v)))))

(defn- diff!
  [path old new emit!]
  (when-not (= old new)
    (cond
      (and (map? old) (map? new))
      (do (doseq [k (sort (remove #(contains? new %) (keys old)))] (emit! ["remove" (conj path k)]))
          (doseq [k (sort (keys new))]
            (if (contains? old k)
              (diff! (conj path k) (get old k) (get new k) emit!)
              (emit! ["set" (conj path k) (get new k)]))))
      (and (vector? old) (vector? new) (= (count old) (count new)) (not (atomic? old)) (not (atomic? new)))
      (dotimes [i (count new)] (diff! (conj path i) (nth old i) (nth new i) emit!))
      :else (emit! ["set" path new]))))

(defn changes
  "Set/remove operations taking `base`'s sections to `doc`'s, or nil when they
  exceed the operation bound. Map entries and the cells of table rows are
  addressed one by one; a numeric vector, a row or array whose length changed
  and a changed slow block are replaced whole. `tick` never inlines a slow
  block: its new digest in `blocks` is the notice."
  [base doc]
  (let [ops (volatile! [])
        emit! (fn [op]
                (when (>= (count @ops) max-changes) (throw (ex-info "Too many changes" {::overflow true})))
                (vswap! ops conj op))]
    (try
      (doseq [s slow-sections
              :when (and (not= :tick (:profile doc))
                         (not= (get-in base [:blocks s]) (get-in doc [:blocks s])))]
        (if-some [value (get-in doc [:slow s])]
          (emit! ["set" [s] value])
          (when (some? (get-in base [:slow s]))
            (emit! ["remove" [s]]))))
      (diff! [] (:sections base) (:sections doc) emit!)
      @ops
      (catch clojure.lang.ExceptionInfo e
        (if (::overflow (ex-data e)) nil (throw e))))))

(def ^:private max-look-preview-bytes (* 128 1024))

(defn look-preview
  "Compare the captured and candidate packets through one versioned look plan."
  [store {:keys [state] :as input} {:keys [forecast reason]}]
  (let [receipt {"schema" "tolglow-look-preview/1" "id" (identity-of input) "v" look-version}
        unavailable #(assoc receipt "status" "unavailable" "reason" (wire-name %))]
    (if reason
      (unavailable reason)
      (let [{:keys [model output]} state
            plan (look-plan (:cache store) (:rig model))
            measure #(look-section model (select-keys % [:universes]) :compact plan)
            baseline (measure output)
            candidate (measure forecast)
            ops (changes {:sections {"look" baseline}} {:sections {"look" candidate}})
            preview (assoc receipt "status" "ok" "baseline" baseline "candidate" candidate
                           "changes" (or ops [["set" ["look"] candidate]]))]
        (if (<= (utf8-size (canonical-json preview)) max-look-preview-bytes)
          preview
          (unavailable :look-preview-too-large))))))

(defn snapshot-envelope
  "A complete observation. Slow sections whose digest the consumer already
  holds (`have`) are sent as the digest alone. The `tick` profile never
  inlines slow sections."
  [doc wake have]
  (let [have (set have)]
    (merge {"schema" schema "kind" "snapshot" "profile" (name (:profile doc))
            "token" (:token doc) "base" nil "digest" (:digest doc)
            "id" (:id doc) "blocks" (:blocks doc)
            "wake" (if (and (= :compact (:profile doc))
                            (nil? (get-in doc [:slow "rig"])))
                     (vec (distinct (conj wake "overflow")))
                     wake)}
           (when-not (= :tick (:profile doc))
             (into {} (keep (fn [s]
                              (when-some [value (get-in doc [:slow s])]
                                (when-not (contains? have (get-in doc [:blocks s])) [s value]))))
                   slow-sections))
           (:sections doc))))

(defn delta-envelope [base doc operations]
  {"schema" schema "kind" "delta" "profile" (name (:profile doc))
   "token" (:token doc) "base" (:token base) "digest" (:digest doc)
   "id" (:id doc) "blocks" (:blocks doc) "wake" (delta-wake base doc)
   "changes" operations})

;; Applying a delta (consumers and tests) ----------------------------------------------------------

(defn- set-in [value [k & more] v]
  (if (nil? k) v
    (let [child (get value k)
          next (set-in child more v)]
      (if (and (vector? value) (integer? k)) (assoc value k next) (assoc (or value {}) k next)))))

(defn- remove-in [value path]
  (let [parent (butlast path) k (last path)]
    (if (empty? parent)
      (if (vector? value) (into (subvec value 0 k) (subvec value (inc k))) (dissoc value k))
      (set-in value parent (let [p (get-in value parent)]
                             (if (vector? p) (into (subvec p 0 k) (subvec p (inc k))) (dissoc p k)))))))

(defn apply-delta
  "Apply a delta envelope's changes to the sections of an earlier snapshot or
  reconstruction (a map of section name to value). Returns the new sections."
  [sections envelope]
  (reduce (fn [acc [op path value]]
            (case op
              "set" (set-in acc path value)
              "remove" (remove-in acc path)))
          sections (get envelope "changes")))

(defn sections-of
  "The section map of a snapshot envelope (slow sections included when sent)."
  [envelope]
  (select-keys envelope section-order))

(defn content-digest
  "Recompute an observation digest from a full section map, so a consumer can
  check a reconstruction against the envelope's `digest`."
  [sections]
  (digest {"blocks" (into (sorted-map) (map (fn [s] [s (digest (get sections s))])) slow-sections)
           "sections" (select-keys sections dynamic-sections)}))

;; Session store ------------------------------------------------------------------------------------

(defn create-store
  "An inert, bounded store owned by the runtime and used only on reader
  threads. Each consumer session keeps its last `per-session` observations
  per profile; a base is refreshed when it is used, so a slow consumer keeps
  receiving deltas however often others read. At most `max-sessions`
  sessions are kept, least recently used first out. There is no consumer
  queue: a delta always describes the newest committed state. A reader that
  names no session gets snapshots and nothing is kept for it.

  `:salt` keys the opaque owner aliases of agent sessions (`owner-alias`);
  by default it is random, so aliases differ between runtimes."
  ([] (create-store {}))
  ([{:keys [max-sessions per-session salt] :or {max-sessions 64 per-session 4}}]
   {:sessions (atom {:tick 0 :entries {}}) :max-sessions max-sessions :per-session per-session
    :cache (atom {}) :salt (or salt (str (UUID/randomUUID)))}))

(defn- remember
  "Retain `doc` (and refresh `base`) in the session's ring for its profile,
  then evict the least recently used sessions over the cap."
  [state session profile doc base-token per-session max-sessions]
  (let [tick (inc (:tick state))
        k [session profile]
        {:keys [docs order]} (get-in state [:entries k] {:docs {} :order []})
        token (:token doc)
        order (into [] (comp (filter #(contains? docs %))
                             (remove (hash-set token base-token))
                             (distinct))
                    order)
        order (cond-> order
                (and (not= token base-token) (contains? docs base-token)) (conj base-token)
                true (conj token))
        docs (assoc docs token doc)
        dropped (take (max 0 (- (count order) per-session)) order)
        entry {:docs (apply dissoc docs dropped) :order (vec (drop (count dropped) order)) :used tick}
        entries (assoc (:entries state) k entry)
        last-use (reduce (fn [m [[s _] e]] (update m s (fnil max 0) (:used e))) {} entries)
        evict (set (take (max 0 (- (count last-use) max-sessions)) (map key (sort-by val last-use))))]
    {:tick tick :entries (into {} (remove (fn [[[s _] _]] (contains? evict s))) entries)}))

(defn- parse-profile [profile]
  (let [p (cond (keyword? profile) profile
                (string? profile) (keyword profile)
                (nil? profile) :compact)]
    (when-not (profiles p) (throw (ex-info "Unknown observation profile" {:profile profile :profiles (sort profiles)})))
    p))

(defn- parse-session [session]
  (cond (nil? session) nil
        (and (string? session) (re-matches id-pattern session)) session
        :else (throw (ex-info "A session is a short identifier" {}))))

(defn- find-basis [store session profile base]
  (when (some? base)
    (when-not session
      (throw (ex-info "Name a session to continue from a base" {:base base})))
    (get-in @(:sessions store) [:entries [session profile] :docs base])))

(defn- refresh-basis [state session profile token per-session max-sessions]
  (if-let [doc (get-in state [:entries [session profile] :docs token])]
    (remember state session profile doc token per-session max-sessions)
    state))

(defn- smaller-observation-scale [scale]
  ;; Below a fifth of the budgets, every pageable table is cut to nothing.
  (if (< scale 0.2) 0.0 (* scale 0.7)))

(defn- delivery-envelope
  "Choose a byte-bounded delta or snapshot for one layout. Return nil to
  retry with smaller section budgets if the layout is above the floor."
  [doc tick-snapshot {:keys [base prior have wake]} cap floor?]
  (let [same-basis? (and prior (same-show? prior doc))
        operations (when same-basis? (changes prior doc))
        delta (when operations
                (cond-> (delta-envelope prior doc operations)
                  (seq wake) (update "wake" #(vec (distinct (concat % wake))))))]
    (if (and delta (<= (estimate-tokens (encode delta)) cap))
      delta
      (let [reason (cond (nil? base) "start"
                         (nil? prior) "resync"
                         (not same-basis?) "epoch"
                         :else "overflow")
            envelope (if tick-snapshot (assoc tick-snapshot "wake" [reason]) (snapshot-envelope doc [reason] have))
            tokens (estimate-tokens (encode envelope))]
        (cond
          (<= tokens cap) envelope
          floor?
          ;; At the floor, send slow blocks by digest. The tick snapshot
          ;; already carries only the digests of slow blocks.
          (let [lean (if tick-snapshot envelope
                       (snapshot-envelope doc (vec (distinct [reason "overflow"])) (vals (:blocks doc))))
                tokens (if tick-snapshot tokens (estimate-tokens (encode lean)))]
            (when (> tokens cap)
              (throw (ex-info "Observation exceeds its profile cap with every table paged and every block by digest"
                              {:profile (:profile doc) :cap cap :tokens tokens})))
            lean))))))

(defn- fit-observation [{:keys [cache salt]} input {:keys [profile session] :as options}]
  (let [cap (caps profile)
        tick? (= :tick profile)
        source (document-source cache input profile {:session session :salt salt})]
    (loop [scale 1.0]
      (let [doc (fit-document cache source profile scale)
            ;; Reserve the longest snapshot wake for a shared page layout,
            ;; independent of the basis or why this observation was requested.
            tick-snapshot (when tick? (snapshot-envelope doc ["overflow"] nil))
            floor? (zero? scale)
            layout-fits? (or floor? (not tick?) (<= (tick-snapshot-size tick-snapshot) (* 3 cap)))]
        (if-let [envelope (when layout-fits? (delivery-envelope doc tick-snapshot options cap floor?))]
          [doc envelope]
          (recur (smaller-observation-scale scale)))))))

(defn observe
  "Project `input` (see `document`) and return the envelope for a consumer
  session whose acknowledged base is `base`: a delta when that session still
  holds the base for the same profile, show and epoch, otherwise a snapshot.
  Every snapshot and delta is held under its profile's byte estimate cap.
  An oversized delta can yield a snapshot (wake `overflow`). Snapshots over
  their sizing target page harder, down to every pageable table cut to
  nothing. Tick uses a digit-weighted snapshot estimate to select a common
  layout for snapshots and deltas, and the regular byte cap at the floor.
  Compact and full snapshots can also
  send their slow blocks by digest, as for `have` (wake gains `overflow`).
  Consumers read paged tables with `inspect`. Options: :session
  (a short identifier; without one the reader gets snapshots, nothing is
  kept for it and a :base is refused), :profile (:tick, :compact or :full;
  default :compact), :base (token), :have (block digests the consumer
  holds), :wake (additional committed wake reasons for a live delta)."
  [store input {:keys [profile base have session wake]}]
  (let [profile (parse-profile profile)
        session (parse-session session)
        prior (find-basis store session profile base)
        have (when (sequential? have) have)
        [doc envelope] (fit-observation store input
                                        {:profile profile :session session :base base :prior prior :have have
                                         :wake (filterv (set wake) wake-reasons)})]
    (when session
      (swap! (:sessions store) remember session profile doc (when prior base)
             (:per-session store) (:max-sessions store)))
    envelope))

(defn- page-basis-current? [cache input doc section value]
  (let [id (identity-of input)]
    (or (= (:id doc) id)
        (and (same-show? doc {:id id})
             (if (= "humans" section)
               (let [rows (get @value "holds")
                     prior (get-in doc [:sections "humans"])]
                 (= (or (get prior "holds_source") (digest (get prior "holds"))) (digest rows)))
               (when-let [expected (get-in doc [:page-sources section])]
                 (= expected (page-source-digest cache section @value))))))))

(defn inspect
  "Rows `offset`..`offset+limit` of one table or ordered array, read from the
  unpaged projection of `input`: how a consumer reads past a page marked
  `more`. `path` is a section name and table keys, e.g. [\"rig\" \"fixtures\"].
  The page identifies the fitted snapshot of that state. Pass its `:base`
  token with the same session and profile to continue a particular
  observation. A slow block or the holds list may be continued while its
  unpaged content is unchanged. Other sections require the original frame."
  [store input path {:keys [offset limit profile session base] :or {offset 0 limit 64}}]
  (let [path (when (sequential? path) (vec path))
        [section & table-path] path
        _ (when-not (or (some #{(vec table-path)} (table-paths section))
                        (#{["rig"] ["rig" "types"] ["sched" "recent"] ["goals"]} path))
            (throw (ex-info "No such table" {:path path})))
        profile (parse-profile profile)
        session (parse-session session)
        prior (find-basis store session profile base)
        model (get-in input [:state :model])
        cache (:cache store)
        unpaged (delay (case section
                         ("rig" "catalog" "goals") (unpaged-slow cache section model)
                         "run" (run-section model {:session session :salt (:salt store)})
                         "sched" (sched-section model {:session session :salt (:salt store)})
                         "look" (state-look cache (:state input) :full)
                         "humans" (humans-section model)))
        _ (when (and (some? base) (not (page-basis-current? cache input prior section unpaged)))
            (throw (ex-info "Observation page base is no longer available"
                            {:code :observation-page-stale :http/status 409})))
        value @unpaged
        values (case path
                 ["rig"] (into (sorted-map) (dissoc value "fixtures" "groups" "types"))
                 ["rig" "types"] (get value "types")
                 nil)
        table (get-in value table-path)
        rows (or values (if (vector? table) table (get table "rows")))]
    (when-not (or (map? rows) (and (vector? table) (#{"sched" "goals" "humans"} section)))
      (throw (ex-info "No such table" {:path path})))
    (when-not (and (nat-int? offset) (pos-int? limit) (<= limit 256))
      (throw (ex-info "Inspect needs a nonnegative offset and a limit of 1 to 256" {:offset offset :limit limit})))
    (let [doc (or prior (first (fit-observation store input {:profile profile :session session})))
          selected (take limit (drop offset rows))
          page {"schema" schema "kind" "page" "path" path "id" (:id doc)
                "token" (:token doc) "digest" (:digest doc) "blocks" (:blocks doc)
                "legend" (cond values ["value"]
                               (#{"goals" "humans"} section) []
                               (vector? table) (get-in value ["legend" (last path)])
                               :else (get table "legend"))
                "offset" offset "total" (count rows)
                "rows" (cond
                         values (into (sorted-map) (map (fn [[key v]] [key [v]])) selected)
                         (vector? rows) (vec selected)
                         :else (into (sorted-map) selected))}]
      (when prior
        (swap! (:sessions store) refresh-basis session profile base (:per-session store) (:max-sessions store)))
      page)))

;; Resolving observed IDs ---------------------------------------------------------------------------

(defn id-names
  "Every kind's disambiguated wire IDs in one committed model: {kind {real
  wire}} for :fixture, :group, :cue, :effect, :instance and :event, holding
  only the IDs `wire-id` alone would send ambiguously. The projection names
  each ID this way and `resolve-id` inverts it."
  [model]
  (merge (rig-names (:rig model)) (registry-names (:registry model)) (instance-names model) (event-names model)))

(defn- param-scopes
  "[schemas params] pairs whose keys a parameter name may mean: the named
  instance's, else the named cue's, else the named effect's, else every
  effect's and every running instance's."
  [model {:keys [instance-id cue-id effect-id]}]
  (let [registry (:registry model)
        instance (get-in model [:instances instance-id])
        cue (get-in registry [:cues cue-id])
        effect (get-in registry [:effects (or effect-id (:effect-id cue))])]
    (cond
      instance [[(get-in instance [:definition :params]) (:params instance)]]
      cue [[(:params effect) (:params cue)]]
      effect [[(:params effect) nil]]
      :else (concat (map (fn [e] [(:params e) nil]) (vals (:effects registry)))
                    (map (fn [i] [(get-in i [:definition :params]) (:params i)]) (vals (:instances model)))))))

(defn- wire-forms
  "[real wire] for every ID of `kind` in `model`."
  [model kind context]
  (if (= :param kind)
    (distinct (mapcat (fn [[schemas params]]
                        (let [names {:param (param-names schemas params)}]
                          (map (fn [k] [k (wid names :param k)]) (distinct (concat (keys schemas) (keys params))))))
                      (param-scopes model context)))
    (let [fixtures (get-in model [:rig :fixtures])
          ids (case kind
                :cue (keys (get-in model [:registry :cues]))
                :effect (keys (get-in model [:registry :effects]))
                :instance (keys (:instances model))
                :fixture (map :id fixtures)
                :group (rig-group-ids (:rig model) (roles/groups (:rig model)))
                :event (schedule-event-ids model (subscribers/schedule-view model)))
          names {kind (wire-names ids)}]
      (map (fn [k] [k (wid names kind k)]) (sort-by type-rank (distinct (remove nil? ids)))))))

(defn observed-id?
  "Whether `value` has the form of an ID the observation replaced by its
  digest (`~` and twelve hex digits), as a string or a keyword."
  [value]
  (boolean (and (or (string? value) (keyword? value)) (re-matches digest-id-pattern (wire-name value)))))

;; A plain selector ID on an instance action names a running instance, cue or
;; effect the owner otherwise matches only when the event is due.
(def ^:private instance-ops #{"instance/end" "instance/kill" "instance/opacity" "param/set" "param/ramp"})

(defn- op-name [op] (when (or (string? op) (keyword? op)) (str/lower-case (wire-name op))))

(defn- resolve-id-from [forms-for kind value context]
  (let [text (when (nameable? value) (wire-name value))
        forms (when text
                (if (= :selector kind)
                  (mapcat #(forms-for % context) [:instance :cue :effect])
                  (forms-for kind context)))
        by-wire (distinct (keep (fn [[real wire]] (when (or (= wire text) (and (observed-id? text) (= text (tagged-id real)))) real))
                                forms))
        by-name (distinct (keep (fn [[real]] (when (= text (sort-name real)) real)) forms))]
    (cond
      (nil? text) {:id value}
      (= 1 (count by-wire)) {:id (first by-wire)}
      (seq by-wire) {:reason :ambiguous-id}
      ;; The show's own name for an ID (also a real ID that looks like a digest).
      (= 1 (count by-name)) {:id (first by-name)}
      (seq by-name) {:reason :ambiguous-id}
      (observed-id? value) {:reason :unknown-id}
      (and (= :selector kind) (instance-ops (op-name (:op context)))) {:reason :unknown-id}
      :else {:id value})))

(defn resolve-id
  "The real ID that the wire ID `value` names among the IDs of `kind` (:cue,
  :effect, :instance, :selector, :fixture, :group, :event or :param) in the
  committed `model`, inverting exactly the naming the projection used.
  `context` names the :instance-id, :cue-id or :effect-id a :param belongs
  to, and the :op of the event a :selector belongs to.

  A digest names the one ID whose wire form, or whose `tagged-id`, it is (so
  a tagged ID stays valid after its collision is gone). A plain ID names the
  ID whose wire form it is, else the ID whose own name it is (the show's ID
  as `inspect_show` gives it), so the text `\"wash\"` names the cue
  `:wash`. Returns {:id real}; {:reason :unknown-id} for a digest that names
  nothing (it ended, was removed or renamed, or was never shown) and for a
  plain selector ID on an instance action that names nothing; {:reason
  :ambiguous-id} when two different IDs answer: a keyword and a string with
  that name, a shared digest, or a selector naming both an instance and a
  cue. Any other plain value that names nothing is returned unchanged for
  the command's own validation."
  ([model kind value] (resolve-id model kind value {}))
  ([model kind value context]
   (resolve-id-from (partial wire-forms model) kind value context)))

(defn- reference-resolver
  "Reuse each kind's candidate pairs in one reference walk over `model`.
  Parameter candidates still come from the context of the current item."
  [model]
  (let [by-kind (volatile! {})]
    (partial resolve-id-from
             (fn [kind context]
               (if (= :param kind)
                 (wire-forms model kind context)
                 (or (get @by-kind kind)
                     (let [forms (vec (wire-forms model kind context))]
                       (vswap! by-kind assoc kind forms)
                       forms)))))))

;; Declared reference paths ---------------------------------------------------------------------------
;;
;; A spec is [[item-path fields] ...]. An item path leads from the command to
;; the maps that carry references (`:*` steps into every element of a
;; vector); each field is [path kind], resolved in order inside one item, so
;; the context fields come first. A field path ending in `:keys` resolves the
;; keys of the map there (parameter maps). Keys match by name, keyword or string.

(def ^:private event-fields
  [[[:cue-id] :cue] [[:effect-id] :effect] [[:instance-id] :instance] [[:select :ids :*] :selector]
   [[:param] :param] [[:launch :params :keys] :param] [[:request :scope :cue-ids :*] :cue]
   [[:request :sections :* :config :scope :cue-ids :*] :cue]])

(def ^:private destination-fields [[[:instance-id] :instance] [[:param] :param]])

(def tool-references
  "Where each studio tool carries references to show IDs."
  {"launch_cue" [[[] [[[:cue-id] :cue] [[:launch :params :keys] :param]]]]
   "preview_look" [[[] [[[:cue-id] :cue] [[:params :keys] :param]]]]
   "stop_instance" [[[] [[[:instance-id] :instance]]]]
   "set_parameter" [[[] [[[:instance-id] :instance] [[:param] :param]]]]
   "schedule_events" [[[:events :*] event-fields]]
   "cancel_scheduled" [[[] [[[:event-ids :*] :event]]] [[:destination] destination-fields]]
   "knob_candidate" [[[] [[[:cue-ids :*] :cue]]]]
   "put_cue" [[[:cue] [[[:effect-id] :effect] [[:params :keys] :param]]]]
   "set_lighting_scene" [[[] [[[:group-id] :group] [[:fixture-ids :*] :fixture] [[:effect-ids :*] :effect]
                              [[:params :keys] :param]]]]
   "set_lighting_budget" [[[] [[[:group-id] :group] [[:fixture-order :*] :fixture]]]]
   "configure_energy_autopilot" [[[] [[[:group-id] :group]]]]
   "configure_energy_scene" [[[] [[[:group-id] :group]]]]
   "inspect_lighting" [[[] [[[:group-id] :group]]]]
   "configure_auto" [[[:configuration] [[[:scope :cue-ids :*] :cue]]]
                     [[:configuration :sections :* :config] [[[:scope :cue-ids :*] :cue]]]]})

(defn- field-name [k] (cond (keyword? k) (name k) (string? k) k :else nil))

(defn- inspect-kind [item]
  (case (some-> (some (fn [[k v]] (when (= "what" (field-name k)) v)) item) wire-name)
    "cue" :cue "effect" :effect "instance" :instance "fixtures" :fixture "lighting" :group nil))

(def decision-references
  "Where a `tolglow-agent-act/1` decision carries references to show IDs."
  [[[:post :* :events :*] event-fields]
   [[:post :* :guard :* :human_idle] [[[:dest] :dest]]]
   [[:cancel :*] [[[:ids :*] :event]]]
   [[:cancel :* :destination] destination-fields]
   [[:move :*] [[[:id] :event]]]
   [[:configure :*] [[[:configuration :scope :cue-ids :*] :cue]
                     [[:configuration :sections :* :config :scope :cue-ids :*] :cue]]]
   [[:author :* :cue] [[[:effect-id] :effect] [[:params :keys] :param]]]
   [[:inspect :*] [[[:id] inspect-kind]]]])

(defn- entry
  "The [key value] of the entry of map `m` named `step`, keyword or string."
  [m step]
  (when (map? m) (first (filter #(= (name step) (field-name (key %))) m))))

(defn- item-context
  "What a parameter or selector in this item belongs to: its (resolved)
  instance, cue or effect, else the first ID its selector names, and its op."
  [model item]
  (let [v #(some-> (entry item %) val)
        selected (first (some-> (entry item :select) val (entry :ids) val))]
    (cond-> {:op (v :op)}
      (v :instance-id) (assoc :instance-id (v :instance-id))
      (v :cue-id) (assoc :cue-id (v :cue-id))
      (v :effect-id) (assoc :effect-id (v :effect-id))
      (and selected (not (or (v :instance-id) (v :cue-id) (v :effect-id))))
      (merge (cond (contains? (:instances model) selected) {:instance-id selected}
                   (contains? (get-in model [:registry :cues]) selected) {:cue-id selected}
                   :else {:effect-id selected})))))

(defn- observed-digests
  "Every digest-form ID an observation document showed."
  [doc]
  (let [seen (volatile! #{})]
    (letfn [(walk [x]
              (cond (map? x) (doseq [[k v] x] (walk k) (walk v))
                    (sequential? x) (run! walk x)
                    (and (string? x) (re-matches digest-id-pattern x)) (vswap! seen conj x)))]
      (walk (:sections doc)) (walk (:slow doc)))
    @seen))

(defn- kind-label [kind]
  (case kind :selector "running instance, cue or effect" :instance "running instance"
        :dest "destination" (name kind)))

(defn- id-error [path kind text reason]
  {:path path :kind kind :id text :reason reason
   :message (case reason
              :stale-id (str text " was in the basis observation but names no " (kind-label kind)
                             " in the show now: it ended, was removed or was renamed")
              :unknown-id (str text " names no " (kind-label kind) " in the committed show: it ended, was removed or renamed,"
                               " or no observation showed it")
              :ambiguous-id (str text " names more than one " (kind-label kind) "; inspect the show for the full ID"))})

(defn- check-basis
  "A resolution `result` judged against the basis: an unknown digest the
  basis observation showed is :stale-id."
  [{:keys [seen]} text result]
  (if (and (= :unknown-id (:reason result)) (contains? seen text)) {:reason :stale-id} result))

(defn- resolve-dest
  "An `<instance>/<param>` destination string with each part resolved."
  [resolve-reference text]
  (if-let [[_ inst param] (and (string? text) (re-matches #"(.+)/([^/]+)" text))]
    (if (= "var" inst) {:id text}
      (let [i (resolve-reference :instance inst {})]
        (if (:reason i) i
          (let [p (if (= "opacity" param) {:id param} (resolve-reference :param param {:instance-id (:id i)}))]
            (if (:reason p) p {:id (str (:id i) "/" (sort-name (:id p)))})))))
    {:id text}))

(defn- resolve-field
  "Resolve `field` [path kind] inside `item`. Returns [item errors]."
  [model resolve-reference basis item item-path [path kind]]
  (let [kind (if (fn? kind) (kind item) kind)
        one (fn [x p context]
              (let [text (when (or (string? x) (keyword? x) (integer? x)) (wire-name x))
                    result (if (= :dest kind) (resolve-dest resolve-reference x) (resolve-reference kind x context))
                    result (if (and basis text) (check-basis basis text result) result)]
                (if (:reason result) [x [(id-error p kind text (:reason result))]] [(:id result) []])))
        walk (fn walk [node [step & more] p]
               (cond
                 (nil? step) (one node p (item-context model item))
                 (= :* step) (if (vector? node)
                               (let [rs (map-indexed (fn [i x] (walk x more (conj p i))) node)]
                                 [(mapv first rs) (vec (mapcat second rs))])
                               [node []])
                 (= :keys step) (if (map? node)
                                  (let [context (item-context model item)
                                        rs (map (fn [[k v]] (let [[k' errs] (one k (conj p k) context)] [[k' v] errs])) node)]
                                    [(into (empty node) (map first rs)) (vec (mapcat second rs))])
                                  [node []])
                 :else (if-let [[k v] (entry node step)]
                         (let [[v' errs] (walk v more (conj p k))] [(assoc node k v') errs])
                         [node []])))]
    (if kind (walk item path item-path) [item []])))

(defn- resolve-items
  "Resolve `fields` in every item `item-path` leads to from `data`."
  [model resolve-reference basis data item-path fields]
  (letfn [(walk [node [step & more] p]
            (cond
              (nil? step) (reduce (fn [[item errors] field]
                                    (let [[item' errs] (resolve-field model resolve-reference basis item p field)]
                                      [item' (into errors errs)]))
                                  [node []] fields)
              (= :* step) (if (vector? node)
                            (let [rs (map-indexed (fn [i x] (walk x more (conj p i))) node)]
                              [(mapv first rs) (vec (mapcat second rs))])
                            [node []])
              :else (if-let [[k v] (entry node step)]
                      (let [[v' errs] (walk v more (conj p k))] [(assoc node k v') errs])
                      [node []])))]
    (walk data item-path [])))

(defn- held-doc
  "The observation `token` a session holds in `store`, in any profile."
  [store session token]
  (when (and store (string? session) (string? token))
    (some (fn [[[s _] entry]] (when (= s session) (get-in entry [:docs token])))
          (:entries @(:sessions store)))))

(defn- resolve-with-basis [model spec data {:keys [store session basis]} basis-path]
  (let [doc (held-doc store session basis)
        stale (when (some? basis)
                (cond (not (and store session)) "cannot be checked: name the observing session"
                      (nil? doc) "names no observation this session holds"
                      (not= (select-keys (:id doc) ["show" "epoch"])
                            (select-keys (identity-of {:state {:model model}}) ["show" "epoch"]))
                      "belongs to an earlier show or epoch"))]
    (if stale
      {:value data :errors [{:path basis-path :kind :observation :reason :stale-basis :id basis
                             :message (str "The observation basis " basis " " stale)}]}
      (let [basis (when (and doc (seq spec)) {:seen (observed-digests doc)})
            resolve-reference (reference-resolver model)]
        (reduce (fn [{:keys [value errors]} [item-path fields]]
                  (let [[v errs] (resolve-items model resolve-reference basis value item-path fields)]
                    {:value v :errors (into errors errs)}))
                {:value data :errors []} spec)))))

(defn resolve-references
  "Resolve the show IDs `spec` declares in `data` (`tool-references` for a
  tool's arguments, `decision-references` for a decision) against the
  committed `model`. Returns {:value resolved-data :errors [{:path :kind :id
  :reason :message}]}; the whole command should be refused when there are
  any. Reasons: :unknown-id, :ambiguous-id, and with a basis :stale-id (the
  basis showed it, the show no longer has it). Options: :store, :session and :basis (an observation
  token that session holds). A supplied basis must belong to that session
  and the current show and epoch, or the result is :stale-basis before
  references are read. Pure: it reads `model` and the store and changes neither."
  ([model spec data] (resolve-references model spec data {}))
  ([model spec data options]
   (resolve-with-basis model spec data options [:basis])))

(defn resolve-tool
  "The ID resolution step of a studio tool call: `resolve-references` with
  the tool's declared reference paths. A tool without references passes."
  ([model tool arguments] (resolve-tool model tool arguments {}))
  ([model tool arguments options]
   (resolve-references model (get tool-references tool []) arguments options)))

(defn- part [decision k] (if (contains? decision k) [k (get decision k)] (let [s (name k)] (when (contains? decision s) [s (get decision s)]))))

(defn resolve-decision
  "The ID resolution step of lowering one `tolglow-agent-act/1` decision
  (#853): resolve its `decision-references` (post events and guards, cancel
  selectors, move, configure scopes, authored cues and inspect requests),
  keys as keywords or strings, against the committed `model`. A decision
  naming `basis.obs` needs :store and :session, and the basis must be an
  observation that session still holds, for the same show and epoch;
  otherwise it is refused with :stale-basis at [basis obs]. Scopes, quotas
  and the rest of lowering belong to the caller. Returns {:value decision
  :errors [...]} as `resolve-references`."
  [model decision options]
  (let [[basis-key basis] (part decision :basis)
        [obs-key token] (when (map? basis) (part basis :obs))]
    (resolve-with-basis model decision-references decision (assoc options :basis token) [basis-key obs-key])))

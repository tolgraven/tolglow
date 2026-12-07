(ns tolglow.integrations.fixtures
  "Data-only fixture import. Supports ordinary and matrix (pixel) OFL modes and
  QLC+ QXF modes. GDTF/MVR, calibration inference and remote search are separate.
  Unsupported fields and the original source remain available to the editor."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [tolglow.registry :as registry])
  (:import [java.io StringReader]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [javax.xml.parsers DocumentBuilderFactory]
           [org.w3c.dom Element Node]
           [org.xml.sax ErrorHandler InputSource]))

(defn- field [m k]
  (let [m (if (sorted? m) (into {} m) m)]
    (if (contains? m k) (get m k) (get m (name k)))))

(defn- label [x] (if (keyword? x) (name x) (str x)))

(defn- diagnostic [severity code path message]
  {:severity severity :code code :path path :message message})

(defn- sha256 [text]
  (apply str (map #(format "%02x" (bit-and % 255))
                  (.digest (MessageDigest/getInstance "SHA-256")
                           (.getBytes ^String text StandardCharsets/UTF_8)))))

(defn- canonical [x]
  (cond
    (map? x) (into (sorted-map) (map (fn [[k v]] [(label k) (canonical v)])) x)
    (sequential? x) (mapv canonical x)
    :else x))

(defn- slug [x]
  (-> (str/lower-case (str x)) (str/replace #"[^a-z0-9]+" "-")
      (str/replace #"^-|-$" "")))

(defn- select-mode [modes requested get-name]
  (cond
    requested (or (first (filter #(= (str requested) (str (get-name %))) modes))
                  (throw (ex-info "Requested fixture mode is absent"
                                  {:requested requested :available (mapv get-name modes)})))
    (= 1 (count modes)) (first modes)
    :else (throw (ex-info "Select an explicit fixture mode"
                         {:available (mapv get-name modes)}))))

(defn- channel-map
  "attribute -> offset or [coarse fine] for one head's channel records, plus
  diagnostics for attributes that are not exactly one coarse and at most one fine."
  [channels path]
  (let [groups (group-by :attribute (filter :attribute channels))]
    {:channels (into {} (for [[attribute xs] groups
                              :let [coarse (first (remove :fine? xs))
                                    fine (first (filter :fine? xs))]
                              :when coarse]
                          [attribute (if fine [(:offset coarse) (:offset fine)] (:offset coarse))]))
     :diagnostics (for [[attribute xs] groups
                        :when (or (not= 1 (count (remove :fine? xs)))
                                  (> (count (filter :fine? xs)) 1))]
                    (diagnostic :error :ambiguous-channel (conj path attribute)
                                "Attribute needs exactly one coarse and at most one fine channel; pixel/matrix modes need explicit heads"))}))

(defn- finish
  "Channels with a :pixel-key become one head per pixel, in the order the mode
  first addresses them; pixel-positions maps a pixel key to its local [x y z]."
  ([metadata channels diagnostics source-text source-data opts]
   (finish metadata channels diagnostics source-text source-data opts {}))
  ([metadata channels diagnostics source-text source-data opts pixel-positions]
  (let [{base false pixels true} (group-by (comp some? :pixel-key) channels)
        {normalized :channels base-problems :diagnostics} (channel-map base [:channels])
        pixel-order (distinct (keep :pixel-key channels))
        by-pixel (group-by :pixel-key pixels)
        heads (mapv (fn [pixel-key]
                      (let [{head-channels :channels problems :diagnostics}
                            (channel-map (get by-pixel pixel-key) [:heads pixel-key])
                            [x y z] (get pixel-positions pixel-key [0.0 0.0 0.0])]
                        {:pixel-key pixel-key :x x :y y :z z :pixel? true
                         :channels head-channels :diagnostics problems}))
                    pixel-order)
        empty-heads (for [{:keys [pixel-key channels]} heads :when (empty? channels)]
                      (diagnostic :error :empty-head [:heads pixel-key]
                                  (str "Pixel " pixel-key " has no channel with a renderer attribute")))
        diagnostics (-> (vec diagnostics) (into base-problems) (into (mapcat :diagnostics heads)) (into empty-heads))
        provenance {:format (:format metadata) :source (:source opts)
                    :sha256 (sha256 source-text) :license (:license opts)
                    :checksum-kind (get opts :checksum-kind (if (string? source-data) :source-text :canonical-json))}
        definition (-> metadata
                       (dissoc :format)
                       (assoc :id (or (:id opts) (slug (str (:manufacturer metadata) "-" (:name metadata) "-" (:mode metadata))))
                              :version (get opts :version 1) :channels normalized
                              :channel-definitions (vec channels)
                              :provenance provenance
                              :source-data source-data
                              :geometry-status :unverified
                              :calibration-status :unverified)
                       (cond-> (seq heads) (assoc :heads (mapv #(dissoc % :diagnostics) heads))))
        diagnostics (into diagnostics
                          (map #(diagnostic :error :invalid-definition (:path %) (:message %)))
                          (registry/validate-definition :fixtures definition))]
    {:valid? (not-any? #(= :error (:severity %)) diagnostics)
     :definition (when-not (some #(= :error (:severity %)) diagnostics) definition)
     :candidate definition :diagnostics diagnostics :provenance provenance})))

(defn- ofl-attribute [definition]
  (let [cap (field definition :capability)
        kind (field cap :type)]
    (case kind
      "ColorIntensity" (get {"Red" :red "Green" :green "Blue" :blue "White" :white
                              "Amber" :amber "UV" :uv "Warm White" :warm-white "Cold White" :cold-white}
                             (field cap :color))
      "Intensity" :dimmer "Pan" :pan "Tilt" :tilt "Focus" :focus "Zoom" :zoom
      "Iris" :iris "Fog" :fog nil)))

(defn- ofl-capabilities [definition]
  (mapv (fn [cap]
          (let [[start end] (or (field cap :dmxRange) [0 255])]
            {:start start :end end :type (field cap :type)
             :label (or (field cap :comment) (field cap :type)) :source-data cap}))
        (or (field definition :capabilities)
            (when-let [cap (field definition :capability)] [cap]) [])))

(defn- ofl-optics [fixture mode]
  ;; A mode can override only some of the type's physical specifications.
  (let [physical (field fixture :physical)
        override (field mode :physical)
        power (or (field override :power) (field physical :power))
        angles (or (field (field override :lens) :degreesMinMax)
                   (field (field physical :lens) :degreesMinMax))]
    (cond-> {}
      (and (number? power) (pos? power)) (assoc :max-watts power)
      (and (vector? angles) (= 2 (count angles))
           (every? #(and (number? %) (< 0 % 180)) angles))
      (merge (if (= (first angles) (second angles))
               {:beam-angle (first angles)}
               {:zoom-range-deg angles})))))

(defn- compare-natural
  "OFL's pixel key order: case-insensitive, digit runs compared as numbers."
  [a b]
  (let [parts (fn [text] (map (fn [part] (if (re-matches #"\d+" part) (bigint part) (str/lower-case part)))
                              (re-seq #"\d+|\D+" (str text))))]
    (loop [[x & xs :as left] (parts a) [y & ys :as right] (parts b)]
      (cond (and (empty? left) (empty? right)) (compare (str a) (str b))
            (empty? left) -1
            (empty? right) 1
            (and (number? x) (string? y)) -1
            (and (string? x) (number? y)) 1
            (not= x y) (compare x y)
            :else (recur xs ys)))))

(defn- default-pixel-key [[cx cy cz] [x y z]]
  ;; Positions are one-based, as in OFL's Matrix model.
  (let [axes (keep identity [(when (> cx 1) :x) (when (> cy 1) :y) (when (> cz 1) :z)])]
    (case (count axes)
      0 "1"
      1 (str (max x y z))
      2 (str "(" (if (some #{:x} axes) x y) ", " (if (some #{:y} axes) y z) ")")
      3 (str "(" x ", " y ", " z ")"))))

(defn- ofl-matrix
  "{:counts [x y z] :positions {pixel-key [x y z]}} with zero-based positions,
  or nil when the fixture has no matrix."
  [matrix]
  (when (map? matrix)
    (let [counts (field matrix :pixelCount) structure (field matrix :pixelKeys)]
      (cond
        (and (sequential? counts) (= 3 (count counts)) (every? pos-int? counts))
        (let [[cx cy cz] counts]
          {:counts (vec counts)
           :positions (into {} (for [z (range cz) y (range cy) x (range cx)]
                                 [(default-pixel-key counts [(inc x) (inc y) (inc z)]) [x y z]]))})
        (and (sequential? structure) (every? sequential? structure) (every? #(every? sequential? %) structure))
        (let [cells (for [[z rows] (map-indexed vector structure)
                          [y row] (map-indexed vector rows)
                          [x key] (map-indexed vector row) :when (some? key)]
                      [(str key) [x y z]])]
          (when (and (seq cells) (apply distinct? (map first cells)))
            {:counts [(apply max 1 (for [rows structure row rows] (count row)))
                      (apply max 1 (map count structure))
                      (count structure)]
             :positions (into {} cells)}))))))

(defn- pixel-order [{:keys [positions]} repeat-for]
  (let [abc (vec (sort compare-natural (keys positions)))]
    (cond
      (= "eachPixelABC" repeat-for) abc
      (and (string? repeat-for) (re-matches #"eachPixel[XYZ]{3}" repeat-for)
           (= #{\X \Y \Z} (set (subs repeat-for 9))))
      (let [[first-axis second-axis third-axis] (map {\X 0 \Y 1 \Z 2} (subs repeat-for 9))]
        (vec (sort-by (fn [key] (let [p (get positions key)] [(p third-axis) (p second-axis) (p first-axis)])) abc)))
      (and (sequential? repeat-for) (seq repeat-for) (every? #(contains? positions (str %)) repeat-for))
      (mapv str repeat-for))))

(defn- expand-insert
  "Resolved [channel-name pixel-key] pairs for one matrixChannels insert block,
  or a diagnostic."
  [matrix block index]
  (let [templates (field block :templateChannels)
        order (field block :channelOrder)
        pixels (when matrix (pixel-order matrix (field block :repeatFor)))
        path [:mode :channels index]]
    (cond
      (not= "matrixChannels" (field block :insert))
      {:diagnostic (diagnostic :error :matrix-mode path "Only matrixChannels insert blocks are supported")}
      (nil? matrix)
      {:diagnostic (diagnostic :error :matrix-mode path "Insert block needs the fixture's matrix with pixelCount or pixelKeys")}
      (not (and (sequential? templates) (seq templates)
                (every? #(and (string? %) (str/includes? % "$pixelKey")) templates)))
      {:diagnostic (diagnostic :error :matrix-mode path "Insert block needs template channel names containing $pixelKey")}
      (nil? pixels)
      {:diagnostic (diagnostic :error :pixel-groups path
                               "repeatFor must be eachPixelABC, an eachPixelXYZ order or a list of pixel keys; pixel groups are not supported yet")}
      (not (#{"perPixel" "perChannel"} order))
      {:diagnostic (diagnostic :error :matrix-mode path "channelOrder must be perPixel or perChannel")}
      :else
      {:channels (vec (if (= "perPixel" order)
                        (for [pixel pixels template templates] [(str/replace template "$pixelKey" pixel) pixel])
                        (for [template templates pixel pixels] [(str/replace template "$pixelKey" pixel) pixel])))})))

(defn- matrix-pitch-m
  "Distance between neighbouring pixel centres per axis in metres, and whether it
  was known."
  [physical counts]
  (let [pixels (field physical :matrixPixels)
        size (field pixels :dimensions) spacing (field pixels :spacing)
        dimensions (field physical :dimensions)
        mm? (fn [v] (and (sequential? v) (= 3 (count v)) (every? #(and (number? %) (not (neg? %))) v)))]
    (cond
      (mm? size) [(mapv #(/ (+ %1 %2) 1000.0) size (if (mm? spacing) spacing [0 0 0])) true]
      (mm? dimensions) [(mapv #(/ (double %1) 1000.0 %2) dimensions counts) true]
      :else [[0.0 0.0 0.0] false])))

(defn- pixel-positions-m
  "Local head positions in metres, centred on the fixture. OFL X runs left to
  right, Y top to bottom and Z front to back; Tolglow's Y is up, so Y and Z flip."
  [{:keys [counts positions]} pitch]
  (let [round #(/ (Math/round (* % 1e6)) 1e6)]
    (update-vals positions
                 (fn [position]
                   (mapv (fn [axis sign]
                           (round (* sign (nth pitch axis) (- (nth position axis) (/ (dec (nth counts axis)) 2.0)))))
                         [0 1 2] [1.0 -1.0 -1.0])))))

(defn import-ofl
  "Import an OFL JSON string or parsed map. opts accepts :mode, :id, :version,
  :manufacturer, :source, :license. Multi-mode files require :mode. Matrix
  channels become :heads, one positioned pixel head per OFL pixel key. Pixel
  groups and >16-bit fine channels return invalid candidates, never silently
  patchable definitions. All unsupported source fields are retained in :source-data."
  ([data] (import-ofl data {}))
  ([data opts]
   (let [raw (if (string? data) (json/read-str data) data)
         _ (when-not (map? raw) (throw (ex-info "OFL input must be a JSON object" {})))
         available (into {} (map (fn [[k v]] [(label k) v])) (field raw :availableChannels))
         modes (field raw :modes)
         _ (when-not (and (string? (field raw :name)) (not (str/blank? (field raw :name)))
                          (map? (field raw :availableChannels)) (sequential? modes) (seq modes))
             (throw (ex-info "OFL needs a name, availableChannels and nonempty modes" {})))
         mode (select-mode modes (:mode opts) #(field % :name))
         _ (when-not (and (string? (field mode :name)) (vector? (field mode :channels)) (seq (field mode :channels)))
             (throw (ex-info "OFL mode needs a name and nonempty channel vector" {})))
         matrix (ofl-matrix (field raw :matrix))
         matrix-problem (when (and (map? (field raw :matrix)) (nil? matrix))
                          (diagnostic :error :invalid-matrix [:matrix]
                                      "Matrix needs pixelCount [x y z] of positive integers or non-empty, unique pixelKeys"))
         templates (into {} (map (fn [[k v]] [(label k) v])) (field raw :templateChannels))
         ;; Resolved template names; an available channel of the same name overrides
         ;; the template's definition but stays that pixel's channel.
         resolved (into {} (for [pixel (keys (:positions matrix)) [template definition] templates
                                 :when (str/includes? template "$pixelKey")]
                             [(str/replace template "$pixelKey" pixel) {:definition definition :pixel pixel}]))
         resolved-aliases (into {} (for [pixel (keys (:positions matrix)) [template definition] templates
                                         :when (str/includes? template "$pixelKey")
                                         [index alias] (map-indexed vector (field definition :fineChannelAliases))]
                                     [(str/replace (label alias) "$pixelKey" pixel)
                                      {:coarse (str/replace template "$pixelKey" pixel) :byte (inc index) :pixel pixel}]))
         aliases (merge resolved-aliases
                        (into {} (for [[name definition] available
                                       [index alias] (map-indexed vector (field definition :fineChannelAliases))]
                                   [(label alias) {:coarse name :byte (inc index)}])))
         expanded (reduce (fn [acc [index channel]]
                            (if (map? channel)
                              (let [{:keys [channels diagnostic]} (expand-insert matrix channel index)]
                                (if diagnostic
                                  (-> acc (update :slots conj {:key channel}) (update :diagnostics conj diagnostic))
                                  (update acc :slots into (map (fn [[name pixel]] {:key name :pixel pixel}) channels))))
                              (update acc :slots conj {:key (some-> channel label)})))
                          {:slots [] :diagnostics []}
                          (map-indexed vector (field mode :channels)))
         entries (mapv (fn [index {channel-name :key insert-pixel :pixel}]
                         (let [alias (when (string? channel-name) (get aliases channel-name))
                               coarse-name (or (:coarse alias) channel-name)
                               template (get resolved coarse-name)
                               definition (when (string? coarse-name) (or (get available coarse-name) (:definition template)))
                               pixel (or insert-pixel (:pixel alias) (:pixel template))]
                           (cond-> {:offset (inc index) :key channel-name
                                    :attribute (when definition (ofl-attribute definition))
                                    :fine? (boolean alias) :fine-byte (:byte alias)
                                    :coarse-key (:coarse alias)
                                    :capabilities (if definition (ofl-capabilities definition) [])
                                    :source-data definition}
                             pixel (assoc :pixel-key pixel))))
                       (range) (:slots expanded))
         ;; OFL merges a mode's physical block over the fixture's, key by key.
         physical (let [fixture (field raw :physical) override (field mode :physical)]
                    (if (and (map? fixture) (map? override))
                      (merge (into {} (map (fn [[k v]] [(label k) v])) fixture)
                             (into {} (map (fn [[k v]] [(label k) v])) override))
                      (or override fixture)))
         [pitch pitch-known?] (when matrix (matrix-pitch-m physical (:counts matrix)))
         diagnostics (-> (cond-> (:diagnostics expanded) matrix-problem (conj matrix-problem))
                         (into (mapcat (fn [{:keys [key offset attribute fine-byte source-data]}]
                                         (cond
                                           (nil? key) []
                                           (map? key) []
                                           (nil? source-data) [(diagnostic :error :missing-channel [:mode :channels (dec offset)]
                                                                           "Mode references an undefined channel")]
                                           (and fine-byte (> fine-byte 1)) [(diagnostic :error :fine-resolution [:channels key]
                                                                                                      "Only coarse plus one fine byte is supported")]
                                           (nil? attribute) [(diagnostic :warning :unmapped-channel [:channels key]
                                                                        "Channel preserved as data; no generic renderer attribute inferred")]
                                           :else []))
                                       entries))
                         (cond-> (and (some :pixel-key entries) (not pitch-known?))
                           (conj (diagnostic :warning :pixel-spacing-unknown [:physical :matrixPixels]
                                             "No matrixPixels or fixture dimensions; every pixel head sits at the fixture origin"))))]
     (finish (merge (ofl-optics raw mode)
                    {:format :ofl :name (field raw :name)
              :manufacturer (or (:manufacturer opts) (field raw :manufacturer))
              :mode (field mode :name) :footprint (count entries)
              :physical physical})
             entries diagnostics (if (string? data) data (json/write-str (canonical data)))
             raw (assoc opts :checksum-kind (if (string? data) :source-text :canonical-json))
             (if matrix (pixel-positions-m matrix pitch) {})))))

(defn- children [^Node node]
  (let [nodes (.getChildNodes node)]
    (filterv #(= Node/ELEMENT_NODE (.getNodeType ^Node %))
             (mapv #(.item nodes %) (range (.getLength nodes))))))

(defn- tag [^Node node] (or (.getLocalName node) (.getNodeName node)))

(defn- elements [node name] (filterv #(= name (tag %)) (children node)))

(defn- text-at [node name] (some-> (first (elements node name)) (.getTextContent) str/trim))

(defn- attr [^Element node name] (.getAttribute node name))

(defn- parse-xml [text]
  (let [factory (DocumentBuilderFactory/newInstance)]
    (.setNamespaceAware factory true)
    (.setXIncludeAware factory false)
    (.setExpandEntityReferences factory false)
    (.setFeature factory "http://apache.org/xml/features/disallow-doctype-decl" true)
    (.setFeature factory "http://xml.org/sax/features/external-general-entities" false)
    (.setFeature factory "http://xml.org/sax/features/external-parameter-entities" false)
    (let [builder (.newDocumentBuilder factory)]
      (.setErrorHandler builder (reify ErrorHandler
                                  (warning [_ _])
                                  (error [_ exception] (throw exception))
                                  (fatalError [_ exception] (throw exception))))
      (.getDocumentElement (.parse builder (InputSource. (StringReader. text)))))))

(defn- qxf-attribute [node]
  (let [group (text-at node "Group") color (text-at node "Colour")]
    (if (= group "Colour")
      (get {"Red" :red "Green" :green "Blue" :blue "White" :white "Amber" :amber "UV" :uv} color)
      (get {"Intensity" :dimmer "Pan" :pan "Tilt" :tilt "Focus" :focus "Zoom" :zoom
            "Iris" :iris} group))))

(defn import-qxf
  "Import a QLC+ QXF XML string using a parser that rejects DTDs/entities.
  opts accepts :mode, :id, :version, :source and :license. QXF channel numbers
  are zero-based; canonical offsets are one-based. Missing geometry/calibration
  remain explicitly unverified. Capability presets are preserved, not executed."
  ([xml] (import-qxf xml {}))
  ([xml opts]
   (let [root (parse-xml xml)
         _ (when-not (= "FixtureDefinition" (tag root))
             (throw (ex-info "Expected QXF FixtureDefinition" {})))
         available (into {} (map (fn [node] [(attr node "Name") node])) (elements root "Channel"))
         mode (select-mode (elements root "Mode") (:mode opts) #(attr % "Name"))
         entries (mapv
                  (fn [entry]
                    (let [key (str/trim (.getTextContent ^Node entry))
                          definition (get available key)
                          group (when definition (first (elements definition "Group")))
                          fine-byte (if group (Long/parseLong (let [b (attr group "Byte")] (if (empty? b) "0" b))) 0)]
                      {:key key :offset (inc (Long/parseLong (attr entry "Number")))
                       :attribute (when definition (qxf-attribute definition))
                       :fine? (pos? fine-byte) :fine-byte fine-byte
                       :capabilities (mapv (fn [cap]
                                             {:start (Long/parseLong (attr cap "Min"))
                                              :end (Long/parseLong (attr cap "Max"))
                                              :label (str/trim (.getTextContent ^Node cap))
                                              :preset (attr cap "Preset")})
                                           (if definition (elements definition "Capability") []))
                       :defined? (boolean definition)}))
                  (elements mode "Channel"))
         offsets (mapv :offset entries)
         diagnostics (vec
                      (concat
                       (when (or (some #(not (pos? %)) offsets)
                                 (not= (count offsets) (count (distinct offsets))))
                         [(diagnostic :error :invalid-offsets [:mode] "Mode channel offsets must be distinct and nonnegative in QXF")])
                       (mapcat (fn [{:keys [key attribute defined? fine-byte capabilities]}]
                                 (concat
                                  (when-not defined? [(diagnostic :error :missing-channel [:channels key] "Mode references an undefined channel")])
                                  (when (and defined? (nil? attribute)) [(diagnostic :warning :unmapped-channel [:channels key]
                                                                                                  "Channel preserved without inferring renderer semantics")])
                                  (when (> fine-byte 1) [(diagnostic :error :fine-resolution [:channels key] "Only 16-bit coarse/fine pairs supported")])
                                  (when (some #(not (<= 0 (:start %) (:end %) 255)) capabilities)
                                    [(diagnostic :error :invalid-capability [:channels key] "Capability ranges must fit 0..255")])) ) entries)))]
     (finish {:format :qxf :name (text-at root "Model") :manufacturer (text-at root "Manufacturer")
              :mode (attr mode "Name") :footprint (reduce max 0 offsets)}
             (mapv #(dissoc % :defined?) entries) diagnostics xml xml opts))))

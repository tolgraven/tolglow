(ns tolglow.audio.stem-routes
  "What each named stem drives (#675), shared by the REPL and Studio. Onsets
  route through event subscribers that match {:type :audio/onset :emitter-id
  :stem/<id>}; levels and onset gates route through the signal patch from the
  stem/<id>/level and stem/<id>/onset ports. These functions only build and
  read that existing data: there is no separate stem routing store."
  (:require [clojure.string :as str]))

(def presets
  "Preset names offered by Studio, in display order. tolglow.audio.stems owns
  their detector settings."
  [:kick :snare :hats :bass :guitar :vocals :keys :full])

(defn- text [x] (if (keyword? x) (if-let [ns (namespace x)] (str ns "/" (name x)) (name x)) (str x)))

(defn emitter-id [stem] (keyword "stem" (text stem)))

(defn port-id [stem feature] (str "stem/" (text stem) "/" (text feature)))

(defn- stem-of-emitter [id]
  (let [t (text id)] (when-let [[_ stem] (re-matches #"stem/([a-z][a-z0-9-]*)" t)] (keyword stem))))

(defn- stem-of-port [id]
  (when-let [[_ stem feature] (re-matches #"stem/([a-z][a-z0-9-]*)/(level|onset)" (text id))]
    [(keyword stem) (keyword feature)]))

(defn onset-subscriber
  "An event subscriber that launches cue-id on every onset of stem. Optional
  :grid quantizes the launch, e.g. {:beats 1/4}; :id overrides the default
  :stem-<stem>-<cue> identity."
  ([stem cue-id] (onset-subscriber stem cue-id {}))
  ([stem cue-id {:keys [id grid]}]
   {:id (or id (keyword (str "stem-" (text stem) "-" (text cue-id))))
    :match {:type :audio/onset :emitter-id (emitter-id stem)}
    :actions [(cond-> {:op :cue/launch :select {:ids [(keyword (text cue-id))] :pick :first}}
                grid (assoc :grid grid))]}))

(defn destination-key
  "Identity of a patch destination independent of its saved graph ID."
  [{:keys [knob-id cue-id param]}]
  (if (some? knob-id) [:knob knob-id] [:cue-parameter (text cue-id) (text param)]))

(defn available-id
  "Keep a preferred graph ID free of unrelated entries."
  [used preferred]
  (let [preferred (if (and (string? preferred) (> (count preferred) 128)) (subs preferred 0 124) preferred)]
    (if-not (contains? used preferred)
      preferred
      (first (remove used
                     (map (fn [n]
                            (if (keyword? preferred)
                              (keyword (namespace preferred) (str (name preferred) "-" n))
                              (str (subs preferred 0 (min 124 (count preferred))) "-" n)))
                          (iterate inc 2)))))))

(defn- with-stem-route [spec source target destination-id route-id options]
  (let [{:keys [range combine timeout envelope]} (merge {:range [0.0 1.0] :combine :max :timeout {:beats 16}} options)
        spec (or spec {:version 1 :id :stems :revision 0 :sources {} :destinations {} :routes []})
        destinations (:destinations spec)
        target-key (destination-key target)
        matches? #(= target-key (destination-key (get destinations %)))
        existing (some #(when (and (= source (text (:source %))) (matches? (:destination %))) %) (:routes spec))
        source (or (:source existing) source)
        destination (or (:destination existing)
                        (when (matches? destination-id) destination-id)
                        (->> (keys destinations) (filter matches?) (sort-by pr-str) first)
                        (available-id destinations destination-id))
        route-id (or (:id existing) (available-id (set (map :id (:routes spec))) route-id))
        source-settings (get-in spec [:sources source])
        route (cond-> (assoc existing :id route-id :source source :destination destination)
                (contains? options :envelope) (dissoc :envelope)
                envelope (assoc :envelope envelope))]
    (cond-> (-> spec
                (update :revision inc)
                (update :destinations #(merge {destination (assoc target :range range :base (first range) :combine combine)} %))
                (update :routes (fn [routes]
                                  (if existing
                                    (mapv #(if (= route-id (:id %)) route %) routes)
                                    (conj (vec routes) route)))))
      (or (nil? source-settings) (contains? options :timeout))
      (assoc-in [:sources source] (assoc (merge {:kind :audio :range [0.0 1.0]} source-settings) :timeout timeout)))))

(defn with-level-route
  "Return patch spec (or a new one) with a route from stem's level (or
  :feature :onset) to a numeric cue parameter. The source, destination and
  route are added or replaced by identity and the revision advances, so the
  result saves through the ordinary patch save. A destination that already
  exists keeps its settings, so routes can share it. Options: :range output
  bounds [0 1], :combine :max, :timeout {:beats 16}, :envelope ADSR map."
  [spec stem cue-id param options]
  (let [feature (:feature options :level)
        target (str (text cue-id) "-" (text param))]
    (with-stem-route spec (port-id stem feature) {:cue-id cue-id :param param} (keyword target)
                     (keyword (str "stem-" (text stem) "-" (text feature) "-" target)) options)))

(defn- knob-id-part [knob-id]
  (let [id (text knob-id)]
    (if (re-matches #"[A-Za-z0-9._-]+" id)
      id
      (str "id?" (str/join "-" #?(:clj (map int id)
                                 :cljs (map #(.charCodeAt id %) (range (count id)))))))))

(defn with-knob-route
  "Return patch spec (or a new one) with a route from stem's level (or
  :feature :onset) to a linked knob (#675), which fans the value out to every
  link of the knob: cue parameters, waveform fields, show variables or an
  audio LFO's band and morph time. Options as with-level-route; :range is a
  part of the knob's 0–1 travel."
  [spec stem knob-id options]
  (let [feature (:feature options :level)
        knob-part (knob-id-part knob-id)]
    (with-stem-route spec (port-id stem feature) {:knob-id knob-id}
                     (keyword "stem-knob" knob-part)
                     (keyword "stem-knob-route" (str (text stem) "-" (text feature) "-" knob-part)) options)))

(defn routes
  "Group what drives each stem: {stem {:onsets [{:subscriber-id :enabled?
  :actions}] :ports [{:route-id :feature :cue-id :param} or {:route-id :feature
  :knob-id}]}} from event
  subscriber definitions and a patch spec. Ids may arrive as keywords or
  text (Studio's JSON view)."
  [subscribers spec]
  (let [destinations (:destinations spec)
        lookup (fn [m k] (or (get m k) (get m (keyword (text k))) (get m (text k))))
        onsets (for [{:keys [id match actions enabled?]} subscribers
                     :let [stem (when (= "audio/onset" (text (:type match))) (stem-of-emitter (:emitter-id match)))]
                     :when stem]
                 [stem :onsets {:subscriber-id id :enabled? (not (false? enabled?))
                                :actions (mapv #(select-keys % [:op :select :grid :delay]) actions)}])
        ports (for [{:keys [id source destination]} (:routes spec)
                    :let [[stem feature] (stem-of-port source) target (lookup destinations destination)]
                    :when stem]
                [stem :ports (if (contains? target :knob-id)
                               {:route-id id :feature feature :knob-id (:knob-id target)}
                               {:route-id id :feature feature :cue-id (:cue-id target) :param (:param target)})])]
    (reduce (fn [m [stem kind entry]] (update-in m [stem kind] (fnil conj []) entry)) {} (concat onsets ports))))

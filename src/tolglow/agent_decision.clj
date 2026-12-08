(ns tolglow.agent-decision
  "Accept one agent decision (#853) as a single owner command.

  A decision is {:id :configure :cancel :move :events} in domain form:
  :configure is a vector of {:kind :request :at}, where kind is :auto,
  :autopilot, :budget, :lighting-scene or :energy-scene and request is what
  that kind's agent tool takes (only :auto may wait for a line with :at);
  :cancel is a vector of selections ({:event-ids [..]} or {:label ..}),
  :move a vector of {:event-id .. :at|:in|:grid ..}, :events schedule_events
  events. The owner applies them in that order against one model and refuses
  the whole decision when any part fails (show/configure-decision, then
  event-subscribers/decide). This namespace
  checks what only the host knows first: the session's scopes, musical
  timing, and whether the decision's basis still holds.

      (agent-decision/decide! runtime
                              {:id \"d1\" :events [{:id \"lift\" :op :cue/launch :cue-id :wash :at {:bar 4}}]}
                              {:session \"chat-1\" :scopes #{:control}})

  The command ID is <session>/<decision id>, so the owner answers a repeated
  delivery with its first receipt and applies nothing twice."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [tolglow.event-subscribers :as events]
            [tolglow.integrations.agent-wire :as wire]
            [tolglow.show :as show]))

(def scopes
  "Capability scopes a session may hold. :control posts, moves and cancels
  with musical timing; :immediate also allows events with no timing key."
  #{:control :immediate :configure :author-data :author-code})

(def ^:private timing-keys [:at :in :grid :delay])

(def ^:private correction-ops
  "Ops that may go without a timing key and without the immediate scope:
  sets and ends, which correct rather than start something."
  #{"param/set" "variable/set" "instance/opacity" "instance/end" "instance/kill" "macro/stop"})

(def configure-kinds #{:auto :autopilot :budget :lighting-scene :energy-scene})

(def ^:private timing-fields
  "Where an event or part gives a duration or position."
  #{:at :in :grid :delay :over :duration})

(defn- ms-paths
  "Paths in a decision whose timing (a position, length or launch duration)
  is in milliseconds. Free-form values such as a variable's are not timing."
  [decision]
  (for [part [:move :events]
        [i item] (map-indexed vector (get decision part))
        :when (map? item)
        [k v] (concat (select-keys item timing-fields)
                      (map (fn [[k v]] [[:launch k] v]) (select-keys (:launch item) [:duration])))
        :when (and (map? v) (contains? v :ms))]
    (into [part i] (if (vector? k) k [k]))))

(defn- ms-leaves
  "Paths under value to millisecond timing: a {:ms ..} duration or a key
  named ..-ms (auto's :interval-ms, a launch's :duration-ms)."
  [path value]
  (cond
    (map? value) (concat (when (contains? value :ms) [path])
                         (mapcat (fn [[k v]]
                                   (if (and (keyword? k) (str/ends-with? (name k) "-ms"))
                                     [(conj path k)]
                                     (ms-leaves (conj path k) v)))
                                 (dissoc value :ms)))
    (sequential? value) (mapcat (fn [[i v]] (ms-leaves (conj path i) v)) (map-indexed vector value))
    :else nil))

(defn- configure-ms-paths [decision]
  (for [[i part] (map-indexed vector (when (sequential? (:configure decision)) (:configure decision)))
        :when (map? part)
        path (concat (ms-leaves [:configure i :at] (:at part))
                     (when (map? (:request part)) (ms-leaves [:configure i :request] (:request part))))]
    path))

(def author-kinds #{:effect :cue})

(def ^:private author-limit
  "The most definitions one decision publishes."
  4)

(defn- author-refusals [author scopes]
  (concat
   (when (and (some? author) (not (sequential? author)))
     [{:path [:author] :code :invalid-author :message "Author parts are a vector"}])
   (when (and (sequential? author) (> (count author) author-limit))
     [{:path [:author] :code :invalid-author :message (str "A decision publishes at most " author-limit " definitions")}])
   (when (and (seq author) (not (contains? scopes :author-data)))
     [{:path [:author] :code :out-of-scope :message "This session does not hold the author-data scope"}])
   (for [[i part] (map-indexed vector (when (sequential? author) author))
         :let [kind (when (map? part) (some-> (:kind part) keyword))
               body (when (map? part) (if (= :cue kind) (:cue part) (:definition part)))]
         refusal [(cond
                    (not (map? part)) {:code :invalid-author :message "An author part is a map {:kind :effect|:cue ..}"}
                    (not (author-kinds kind)) {:code :invalid-author :message "An author part is an effect or a cue"}
                    (and (some? (:tier part)) (not= :dsl (keyword (:tier part))))
                    {:code :out-of-scope :message "Only data (dsl) definitions can be authored in a decision"}
                    (not (and (map? body) (some? (:id body))))
                    {:code :invalid-author :message (if (= :cue kind) "A cue part carries :cue with an :id" "An effect part carries :definition with an :id")})]
         :when refusal]
     (assoc refusal :path [:author i]))))

(def ^:private configure-limit
  "The most configure parts one decision carries (show's own cap)."
  8)

(defn refusals
  "Host checks for decision from session with scope set, against the model,
  before the owner sees it: each is {:path :code :message}. record, when
  given, is the agent-wire request record the decision answers; its basis is
  checked with agent-wire/check-basis."
  [model decision {:keys [scopes record]}]
  (let [scopes (set scopes)
        {:keys [id events configure author]} decision]
    (vec
     (concat
      (when-not (and (string? id) (re-matches #"[A-Za-z0-9_.:-]{1,64}" id))
        [{:path [:id] :code :invalid-decision
          :message "A decision ID is 1 to 64 letters, digits, '.', ':', '_' or '-'"}])
      (when-not (contains? scopes :control)
        [{:path [] :code :out-of-scope :message "This session does not hold the control scope"}])
      (when-not (contains? scopes :immediate)
        ;; Sets and ends may apply now: they are corrections. A launch or a
        ;; ramp keeps a musical line unless the session may act immediately.
        (for [[i e] (map-indexed vector events)
              :when (and (map? e) (not (correction-ops (let [op (:op e)] (if (keyword? op) (subs (str op) 1) op))))
                         (not-any? #(contains? e %) timing-keys))]
          {:path [:events i] :code :out-of-scope
           :message "Only a set or an end may go without :at, :in, :grid or :delay; anything else needs the immediate scope"}))
      (author-refusals author scopes)
      (when (and (some? configure) (not (sequential? configure)))
        [{:path [:configure] :code :invalid-configure :message "Configure parts are a vector"}])
      (when (and (sequential? configure) (> (count configure) configure-limit))
        [{:path [:configure] :code :invalid-configure
          :message (str "A decision configures at most " configure-limit " things")}])
      (when (and (seq configure) (not (contains? scopes :configure)))
        [{:path [:configure] :code :out-of-scope :message "This session does not hold the configure scope"}])
      (for [[i part] (map-indexed vector (when (sequential? configure) configure))
            :let [kind (when (map? part) (some-> (:kind part) keyword))]
            refusal [(cond
                       (not (map? part))
                       {:code :invalid-configure :message "A configure part is a map {:kind :request :at}"}
                       (not (configure-kinds kind))
                       {:code :invalid-configure :message "A configure part is auto, autopilot, budget, lighting-scene or energy-scene"}
                       (and (:at part) (not= :auto kind))
                       {:code :timed-configure-unsupported :message "Only auto can wait for a musical line; other configure parts apply now"}
                       (not (or (nil? (:request part)) (map? (:request part))))
                       {:code :invalid-configure :message "A configure part's request is a map"})]
            :when refusal]
        (assoc refusal :path [:configure i]))
      (for [path (concat (configure-ms-paths decision) (ms-paths decision))]
        {:path path :code :milliseconds :message "Decisions use musical time (beats, bars, phrases), not milliseconds"})
      (when record
        (for [e (wire/check-basis record model)] (update e :code #(or % :stale-basis))))))))

(def act-schema "tolglow-agent-act/1")


(def ^:private cancel-extension-fields [:after :before])

(def ^:private inspect-views #{:fixtures :effect :cue :instance :schedule :lighting})

(def ^:private inspect-limit 4)

(defn- present? [v] (not (or (nil? v) (false? v) (and (coll? v) (empty? v)))))

(defn- field [m k] (if (contains? m k) (get m k) (get m (name k))))

(defn- extension-refusals [path m fields]
  (for [k fields :when (present? (field m k))]
    {:path (conj path k) :code :needs-scheduler-extension
     :message (str (name k) " waits on the scheduler's groups, intents and guards (#645)")}))

(defn- tag-text [t] (if (keyword? t) (subs (str t) 1) t))

(defn- idle-dest
  "A human_idle dest, spelled as the schedule and holds views spell
  destinations: \"var/<name>\" for a show variable, \"<instance>/opacity\"
  or \"<instance>/<param>\", as the scheduler's destination map; nil when it
  is none of those."
  [dest]
  (when (string? dest)
    (if-let [[_ v] (re-matches #"var/(.+)" dest)]
      {:target :variable :variable (keyword v)}
      (when-let [[_ instance param] (re-matches #"(.+)/([^/]+)" dest)]
        (if (= "opacity" param)
          {:target :opacity :instance-id instance}
          {:target :param :instance-id instance :param (keyword param)})))))

(def ^:private duration-units {:bar :bars :bars :bars :beat :beats :beats :beats :phrase :phrases :phrases :phrases})

(defn- idle-for
  "A human_idle for, singular or plural units, as the scheduler's musical
  duration; nil when it is not one positive length."
  [for]
  (when (and (map? for) (= 1 (count for)))
    (let [[unit n] (first for)]
      (when (and (duration-units (keyword unit)) (number? n) (pos? n))
        {(duration-units (keyword unit)) n}))))

(defn- group-header-refusals
  "A post group's intent is a list of one to four tags, refused at its own
  path; an event in a group that sets group or intent may not set its own,
  since the header's would silently replace it."
  [i g]
  (let [intent (field g :intent)
        events (field g :events)]
    (concat
     (let [f (field g :on_failure)]
       (when-not (contains? #{nil "continue" "cancel-rest" :continue :cancel-rest} f)
         [{:path [:post i :on_failure] :code :invalid-decision :message "on_failure is continue or cancel-rest"}]))
     (let [rank (field g :rank) optional (field g :optional)]
       (concat
        (when-not (or (nil? rank) (and (integer? rank) (<= -8 rank 8)))
          [{:path [:post i :rank] :code :invalid-decision :message "rank is a whole number from -8 to 8"}])
        (when-not (or (nil? optional) (boolean? optional))
          [{:path [:post i :optional] :code :invalid-decision :message "optional is true or false"}])))
     (let [check (field g :check)]
       (cond
         (and (contains? #{"continuous" :continuous} check) (not (present? (field g :guard))))
         [{:path [:post i :check] :code :invalid-decision :message "check continuous needs a guard"}]
         (and (present? check) (not (contains? #{"due" :due "continuous" :continuous} check)))
         [{:path [:post i :check] :code :invalid-decision :message "check is due or continuous"}]))
     (let [guard (field g :guard)]
       (if (and (present? guard) (not (and (sequential? guard) (<= (count guard) 4))))
         [{:path [:post i :guard] :code :invalid-decision :message "guard is one to four predicates"}]
         (for [[j p] (map-indexed vector (when (sequential? guard) guard))
               r (if-not (map? p)
                   [{:path [:post i :guard j] :code :invalid-decision :message "A guard predicate is a map"}]
                   (concat
                    (let [t (field p :no_event)]
                      (cond
                        (nil? t) nil
                        (not (or (string? t) (keyword? t)))
                        [{:path [:post i :guard j :no_event] :code :invalid-decision :message "no_event names an event type"}]
                        (not (contains? #{"audio/section-change" "audio/breakdown-start" "audio/breakdown-end"} (tag-text t)))
                        [{:path [:post i :guard j :no_event] :code :needs-scheduler-extension
                          :message "no_event watches audio/section-change, audio/breakdown-start and audio/breakdown-end so far (#645)"}]
                        (some #(some? (field p %)) [:var :op :value])
                        [{:path [:post i :guard j] :code :invalid-decision
                          :message "A predicate is either no_event or var, op and value; give two predicates"}]))
                    (cond
                      (nil? (field p :since)) nil
                      (nil? (field p :no_event))
                      [{:path [:post i :guard j :since] :code :invalid-decision :message "since goes with no_event"}]
                      (not (contains? #{"post" :post} (field p :since)))
                      [{:path [:post i :guard j :since] :code :invalid-decision :message "since is post"}])
                    (when-let [idle (field p :human_idle)]
                      (cond
                        (not (and (map? idle) (idle-dest (field idle :dest))))
                        [{:path [:post i :guard j :human_idle :dest] :code :invalid-decision
                          :message "dest is var/<name>, <instance>/opacity or <instance>/<param>"}]
                        (not (idle-for (field idle :for)))
                        [{:path [:post i :guard j :human_idle :for] :code :invalid-decision
                          :message "for is one positive length in beats, bars or phrases (at most 16 bars)"}]
                        (some #(some? (field p %)) [:var :op :value :no_event])
                        [{:path [:post i :guard j] :code :invalid-decision :message "A predicate holds one kind; give two predicates"}]))
                    (when (some? (field p :budget))
                      (let [b (field p :budget) n (when (map? b) (field b :max_lit))]
                        (cond
                          (not (and (map? b) (= 1 (count b)) (integer? n) (<= 0 n 4096)))
                          [{:path [:post i :guard j :budget] :code :invalid-decision
                            :message "budget is {max_lit n}: at most n fixtures lit with the launch"}]
                          (some #(some? (field p %)) [:var :op :value :no_event :human_idle])
                          [{:path [:post i :guard j] :code :invalid-decision :message "A predicate holds one kind; give two predicates"}])))
                    (for [k [:section :for_bars] :when (some? (field p k))]
                      {:path [:post i :guard j k] :code :needs-scheduler-extension
                       :message (str (name k) " guards wait on owner state the scheduler does not keep yet (#645); var guards work")})
                    (for [k (keys p)
                          :when (not (#{:var :op :value :no_event :since :budget :section :human_idle :for_bars} k))]
                      {:path [:post i :guard j k] :code :invalid-decision :message (str (name k) " is not a guard field")})
                    (when-not (and (some? (field p :var)) (some? (field p :op)) (contains? p :value))
                      (when-not (some #(some? (field p %)) [:no_event :budget :section :human_idle])
                        [{:path [:post i :guard j] :code :invalid-decision :message "A var guard is {var, op, value}"}]))))]
           r)))
     (let [until (field g :until)]
       (when-not (or (nil? until)
                     (and (map? until) (seq until) (every? #{:beat :bar :phrase} (keys until))
                          (every? #(and (number? %) (Double/isFinite (double %)) (not (neg? %))) (vals until))))
         [{:path [:post i :until] :code :invalid-decision :message "until is a position such as {bar 40}"}]))
     (when (and (some? intent)
                (not (and (sequential? intent) (<= (count intent) 4)
                          (every? (comp events/intent-tag? tag-text) intent))))
       [{:path [:post i :intent] :code :invalid-decision
         :message "intent is a list of up to four lowercase tags, such as build or section:c"}])
     (for [[j e] (map-indexed vector (when (sequential? events) events))
           k [:group :intent :on_failure :until :guard :rank :optional :check]
           :when (and (map? e) (some? (field e k)) (or (present? (field g k)) (and (= :optional k) (some? (field g k))) (#{:guard :check} k)))]
       {:path [:post i :events j k] :code :invalid-decision
        :message (if (present? (field g k))
                   (str "This event's group sets " (name k) "; give it on the group, not the event")
                   (str "A " (name k) " goes on the group, not the event"))}))))

(defn- lower-event
  "An act/1 event in the schedule_events vocabulary: now drops its timing,
  and the group header's ID, intent tags, failure policy, expiry, guard, rank
  and optional go on each of its events."
  [group intent on-failure until guard rank optional check e]
  (if (map? e)
    (cond-> (dissoc e :now)
      (integer? rank) (assoc :rank rank)
      (contains? #{"continuous" :continuous} check) (assoc :check :continuous)
      (true? optional) (assoc :optional true)
      (and (sequential? guard) (seq guard))
      (assoc :guard (mapv #(cond (not (map? %)) %
                                 (map? (:human_idle %)) {:human-idle (idle-dest (:dest (:human_idle %))) :for (idle-for (:for (:human_idle %)))}
                                 (some? (:no_event %)) {:no-event (:no_event %)}
                                 (map? (:budget %)) {:budget {:max-lit (:max_lit (:budget %))}}
                                 :else (select-keys % [:var :op :value]))
                          guard))
      (present? group) (assoc :group group)
      (contains? #{"cancel-rest" :cancel-rest} on-failure) (assoc :on-failure :cancel-rest)
      (map? until) (assoc :until until)
      (and (sequential? intent) (seq intent)) (assoc :intent (mapv tag-text intent)))
    e))

(defn lower-act
  "Lower one `tolglow-agent-act/1` decision (domain form, keyword or string
  keys) to the form decide! takes. Parts map one to one: post groups' events
  become :events, each carrying the group's ID, intent tags, on_failure
  (:on-failure :cancel-rest) and until (#645); a cancel-rest group without an
  ID gets <decision>/<index>, default-id standing in for a missing :id. Cancel
  selectors {ids|group|intent|label|destination|mine} become {:event-ids|
  :group|:intent|:label|:destination|:mine?}, move {id at|in|grid} becomes
  {:event-id ..}, configure
  {kind configuration at|at_line} becomes {:kind :request :at}, author
  passes through. What lowers to nothing today is refused by name rather than
  dropped: guard kinds the scheduler cannot evaluate
  (section, for_bars, no_event types it keeps no history for), and
  cancel by position, wait on #645 (:needs-scheduler-extension); look-views,
  transient definitions and atomic false are :unsupported-part. inspect
  {what id offset limit} passes as :inspect, and audition true on an effect or
  cue part as :audition [{:part :cue-id|:effect-id}], for decide-act! to answer. Returns
  {:decision .. :errors [{:path :code :message}]}, paths in the act form."
  ([act] (lower-act act nil))
  ([act default-id]
  ;; Keyword keys throughout, so the host checks read events as the owner will.
  (let [act (if (map? act) (walk/keywordize-keys act) {})
        decision-id (let [id (or (field act :id) default-id)] (if (keyword? id) (subs (str id) 1) id))
        schema (field act :schema)
        posts (field act :post)
        cancels (field act :cancel)
        moves (field act :move)
        configures (field act :configure)
        authors (field act :author)
        unsupported (fn [path what] {:path path :code :unsupported-part :message (str what " is not supported in a decision yet")})
        vec-of (fn [k v] (when (and (some? v) (not (sequential? v)))
                           [{:path [k] :code :invalid-decision :message (str (name k) " is a list")}]))
        errors (concat
                (when-not (or (nil? schema) (= act-schema schema))
                  [{:path [:schema] :code :invalid-decision :message (str "A decision's schema is " act-schema)}])
                (mapcat vec-of [:post :cancel :move :configure :author :inspect]
                        [posts cancels moves configures authors (field act :inspect)])
                (when (false? (field act :atomic)) [(unsupported [:atomic] "A non-atomic decision")])
                (when (and (sequential? (field act :inspect)) (> (count (field act :inspect)) inspect-limit))
                  [{:path [:inspect] :code :invalid-decision :message (str "A decision inspects at most " inspect-limit " things")}])
                (for [[i part] (map-indexed vector (when (sequential? (field act :inspect)) (field act :inspect)))
                      :let [what (when (map? part) (some-> (:what part) keyword))
                            {:keys [offset limit]} (when (map? part) part)]
                      refusal [(cond
                                 (not (map? part)) {:code :invalid-decision :message "An inspect part is a map {what id offset limit}"}
                                 (= :look-views what) {:code :unsupported-part :message "look-views is not supported in a decision yet"}
                                 (not (inspect-views what))
                                 {:code :invalid-decision :message "inspect what is fixtures, effect, cue, instance, schedule or lighting"}
                                 (and (#{:cue :effect :instance} what) (nil? (:id part)))
                                 {:code :invalid-decision :message (str "Inspecting a " (name what) " needs its id")}
                                 (and (= :schedule what) (some? (:id part)))
                                 {:code :invalid-decision :message "The schedule view takes no id"}
                                 (not (or (nil? offset) (and (integer? offset) (<= 0 offset Integer/MAX_VALUE))))
                                 {:code :invalid-decision :message "offset is a whole number from 0"}
                                 (not (or (nil? limit) (and (integer? limit) (<= 1 limit 64))))
                                 {:code :invalid-decision :message "limit is 1 to 64"})]
                      :when refusal]
                  (assoc refusal :path [:inspect i]))
                (for [[i g] (map-indexed vector (when (sequential? posts) posts))
                      e (if (map? g)
                          (concat
                                  (group-header-refusals i g)
                                  (when (and (nil? decision-id) (nil? (field g :group))
                                             (contains? #{"cancel-rest" :cancel-rest} (field g :on_failure)))
                                    [{:path [:post i :group] :code :invalid-decision
                                      :message "on_failure cancel-rest needs a group ID or a decision ID"}])
                                  (when-not (and (sequential? (field g :events)) (seq (field g :events)))
                                    [{:path [:post i :events] :code :invalid-decision :message "A post group lists its events"}]))
                          [{:path [:post i] :code :invalid-decision :message "A post group is a map with events"}])]
                  e)
                (for [[i c] (map-indexed vector (when (sequential? cancels) cancels))
                      e (if (map? c)
                          (concat (extension-refusals [:cancel i] c cancel-extension-fields)
                                  (when (and (some? (:ids c)) (not (sequential? (:ids c))))
                                    [{:path [:cancel i :ids] :code :invalid-decision :message "ids is a list"}]))
                          [{:path [:cancel i] :code :invalid-decision :message "A cancel selector is a map"}])]
                  e)
                (for [[i a] (map-indexed vector (when (sequential? authors) authors))
                      :when (and (map? a) (present? (field a :transient)))]
                  (unsupported [:author i :transient] "A transient definition"))
                (for [[i a] (map-indexed vector (when (sequential? authors) authors))
                      :let [audition (when (map? a) (field a :audition))]
                      :let [kind (when (map? a) (field a :kind))
                            id (if (#{"cue" :cue} kind) (get-in a [:cue :id]) (get-in a [:definition :id]))]
                      :when (and (some? audition)
                                 (not (and (boolean? audition)
                                           (or (not audition) (and (#{"cue" "effect" :cue :effect} kind) (some? id))))))]
                  {:path [:author i :audition] :code :invalid-decision :message "audition is true on an effect or cue part with an id"})
                (for [[i c] (map-indexed vector (when (sequential? configures) configures))
                      :when (and (map? c) (some? (field c :at)) (some? (field c :at_line)))]
                  {:path [:configure i] :code :invalid-configure :message "A configure part waits for at or at_line, not both"}))
        ;; A group with a failure policy needs an ID; it defaults to <decision>/<index>.
        group-id (fn [i g] (or (field g :group)
                               (when (and decision-id (contains? #{"cancel-rest" :cancel-rest} (field g :on_failure)))
                                 (str decision-id "/" i))))
        group-events (fn [[i g]] (mapv #(lower-event (group-id i g) (field g :intent) (field g :on_failure) (field g :until) (field g :guard)
                                                    (field g :rank) (field g :optional) (field g :check) %)
                                       (field g :events)))
        decision (cond-> {}
                   ;; JSON normalization makes an :id a keyword; a decision ID is text.
                   (some? (field act :id)) (assoc :id (let [id (field act :id)] (if (keyword? id) (subs (str id) 1) id)))
                   (some? (field act :note)) (assoc :note (field act :note))
                   (sequential? posts) (assoc :events (into [] (comp (map-indexed vector) (filter (comp map? second)) (mapcat group-events)) posts))
                   (sequential? cancels)
                   (assoc :cancel (mapv (fn [c]
                                          (if (map? c)
                                            (cond-> {}
                                              (sequential? (field c :ids)) (assoc :event-ids (vec (field c :ids)))
                                              (some? (field c :label)) (assoc :label (field c :label))
                                              (some? (field c :group)) (assoc :group (field c :group))
                                              (some? (field c :intent)) (assoc :intent (field c :intent))
                                              (some? (field c :destination)) (assoc :destination (field c :destination))
                                              (true? (field c :mine)) (assoc :mine? true))
                                            c))
                                        cancels))
                   (sequential? moves)
                   (assoc :move (mapv (fn [m]
                                        (if (map? m)
                                          (into {:event-id (field m :id)}
                                                (for [k [:at :in :grid] :when (some? (field m k))] [k (field m k)]))
                                          m))
                                      moves))
                   (sequential? configures)
                   (assoc :configure (mapv (fn [c]
                                             (if (map? c)
                                               (cond-> {:kind (some-> (field c :kind) keyword)}
                                                 (some? (field c :configuration)) (assoc :request (field c :configuration))
                                                 (some? (field c :at)) (assoc :at (field c :at))
                                                 (some? (field c :at_line)) (assoc :at (field c :at_line)))
                                               c))
                                           configures))
                   (sequential? (field act :inspect))
                   (assoc :inspect (mapv #(if (map? %) (-> (select-keys % [:what :id :offset :limit]) (update :what keyword)) %)
                                         (field act :inspect)))
                   (sequential? authors)
                   (assoc :author (mapv (fn [a] (if (map? a) (dissoc a :audition :transient) a))
                                        authors))
                   ;; An auditioned effect is heard through a cue that launches it:
                   ;; one this decision authors, else show/decision-audition finds one.
                   (sequential? authors)
                   (assoc :audition (vec (for [[i a] (map-indexed vector authors)
                                               :when (and (map? a) (true? (field a :audition)))
                                               :let [kind (keyword (tag-text (field a :kind)))
                                                     id (if (= :cue kind) (get-in a [:cue :id]) (get-in a [:definition :id]))
                                                     cue (if (= :cue kind) id
                                                             (some #(when (and (map? %) (= :cue (keyword (tag-text (field % :kind))))
                                                                               (= (tag-text id) (tag-text (get-in % [:cue :effect-id]))))
                                                                      (get-in % [:cue :id]))
                                                                   authors))]]
                                           (cond-> {:part i}
                                             cue (assoc :cue-id cue)
                                             (nil? cue) (assoc :effect-id id))))))]
    {:decision (into {} (remove (fn [[k v]] (and (#{:events :cancel :move :configure :author :inspect :audition} k) (empty? v)))) decision)
     :errors (vec errors)})))

(defn record!
  "List decision's outcome (result, a receipt) for Studio (#853), as
  show/record-agent-decision! keeps it: who, what it did, and what became of
  it. decide! and decide-act! call it for every outcome but an inspect-only
  decision; show calls it for a decide tool call whose IDs did not resolve."
  [runtime session decision result]
  (let [session (if (keyword? session) (name session) (str session))
        model (:model @(:state runtime))]
    (show/record-agent-decision!
     runtime
     (cond-> {:command-id (str session "/" (:id decision)) :decision-id (:id decision) :session session
              :parts (into {} (for [[k part] [[:author :author] [:configure :configure] [:cancel :cancel]
                                              [:move :move] [:post :events]]
                                    :let [n (count (when (sequential? (get decision part)) (get decision part)))]
                                    :when (pos? n)]
                                [k n]))
              :status (:status result)
              :epoch (:epoch model)
              :at-beat (get-in model [:transport :beat])}
       (string? (:note decision)) (assoc :note (subs (:note decision) 0 (min 280 (count (:note decision)))))
       (:code result) (assoc :code (:code result))
       (:message result) (assoc :message (:message result))
       (seq (:event-ids result)) (assoc :event-ids (mapv str (:event-ids result)))
       (seq (:authored result)) (assoc :authored (mapv #(select-keys % [:kind :id :version]) (:authored result)))
       (seq (:configured result)) (assoc :configured (count (:configured result)))
       (:path (first (:errors result))) (assoc :path (:path (first (:errors result))))
       (get-in result [:details :path]) (assoc :path (get-in result [:details :path]))))))

(defn decide!
  "Check decision for session and submit it as one :schedule/decide owner
  command. Returns the owner's receipt, or {:status :rejected :code ..
  :errors [..]} when a host check refuses it (nothing reaches the owner).

  :author parts ({:kind :effect :definition ..} or {:kind :cue :cue ..},
  data only, the author-data scope) publish first, each as publish_effect
  or put_cue would, because a definition is checked on the compile worker
  before it commits. Only when all are accepted is the rest submitted; a
  refused author part, or a later refusal, leaves the definitions already
  published in place, launched by nothing. The receipt lists them under
  :authored.
  opts: :session (required), :scopes, :record (the request record it answers),
  :expected-revision (the show revision its IDs were resolved against: any
  commit since, other than its own publications, refuses it as stale),
  :expected-epoch, :timeout-ms (default 2000, for the whole call; past it the
  answer is :pending, the decision still queued)."
  [runtime decision {:keys [session timeout-ms] :or {timeout-ms 2000} :as opts}]
  (when (or (nil? session) (and (string? session) (str/blank? session)))
    (throw (ex-info "agent-decision/decide! needs a :session" {})))
  (let [model (:model @(:state runtime))
        session (if (keyword? session) (name session) (str session))
        command-id (str session "/" (:id decision))
        command (cond-> {:op :schedule/decide :command-id command-id :decision-id (:id decision)
                         :source {:adapter :agent :session-id session}}
                  (seq (:author decision))
                  ;; Each part's body hash, so a redelivery that changes a definition is a conflict.
                  (assoc :authored (if (sequential? (:author decision))
                                     (mapv #(when (map? %)
                                              (let [kind (some-> (:kind %) keyword)
                                                    body (if (= :cue kind) (:cue %) (:definition %))]
                                                [kind (:id body) (hash body)]))
                                           (:author decision))
                                     []))
                  (seq (:configure decision))
                  (assoc :configure (if (sequential? (:configure decision))
                                      (mapv #(cond-> % (and (map? %) (some? (:kind %))) (update :kind keyword))
                                            (:configure decision))
                                      (:configure decision)))
                  (some? (:note decision)) (assoc :note (:note decision))
                  (:expected-epoch opts) (assoc :expected-epoch (:expected-epoch opts))
                  ;; mine? names this session's own work, the only work an agent reaches anyway.
                  (seq (:cancel decision)) (assoc :cancel (mapv #(if (and (map? %) (:mine? %))
                                                                   (-> % (dissoc :mine?) (assoc :posted-by {:adapter :agent :session-id session}))
                                                                   %)
                                                                (:cancel decision)))
                  (seq (:move decision)) (assoc :move (vec (:move decision)))
                  (seq (:events decision)) (assoc :events (vec (:events decision))))
        cached (get-in model [:control :history command-id])
        refused (when-not cached (refusals model decision opts))
        result
        (try
        (cond
      ;; A repeated delivery: its basis has moved on because of the decision
      ;; itself, so answer from the owner's history before any host check.
      cached
      (if (= (select-keys command [:op :source :authored :configure :cancel :move :events])
             (select-keys (:command cached) [:op :source :authored :configure :cancel :move :events]))
        (cond-> (:ack cached)
          (seq (:authored command))
          (assoc :authored (vec (keep-indexed (fn [i [kind]]
                                                (when-let [ack (get-in model [:control :history (str command-id "/author/" i) :ack])]
                                                  (assoc (select-keys ack [:id :version :command-id]) :kind kind)))
                                              (:authored command)))))
        {:status :rejected :code :command-id-conflict :command-id command-id
         :message "Decision ID reused with different parts"})
      (seq refused)
      {:status :rejected :code (:code (first refused)) :errors refused :message (:message (first refused))}
      :else
      (let [deadline (+ (System/currentTimeMillis) timeout-ms)
            ;; Still queued, so not refused: the same decision ID gets its receipt later.
            timeout {:status :pending :code :timeout :command-id command-id
                     :message "The show owner has not answered yet; the decision remains queued"}
            wait #(deref % (max 0 (- deadline (System/currentTimeMillis))) timeout)
            source (:source command)
            epoch (select-keys command [:expected-epoch])
            before (or (:expected-revision opts) (:revision model))
            ;; Publish each authored definition, stopping at the first refusal.
            ;; A part already published under its ID (a retry) is not sent again.
            authored (reduce (fn [done [i part]]
                               (let [kind (keyword (:kind part))
                                     sub-id (str command-id "/author/" i)
                                     prior (get-in @(:state runtime) [:model :control :history sub-id :ack])
                                     ack (or (when (= :accepted (:status prior)) prior)
                                             (wait (if (= :cue kind)
                                                     (show/submit! runtime :agent-cue (merge {:cue (:cue part) :source source :command-id sub-id} epoch))
                                                     (show/submit! runtime :definition (merge {:kind :effects :definition (:definition part)
                                                                                               :source source :decision-part-id sub-id}
                                                                                              epoch)))))]
                                 (if (= :rejected (:status ack))
                                   (reduced (assoc done :refused (assoc ack :path [:author i])))
                                   (update done :acks conj (assoc ack :kind kind)))))
                             {:acks []} (map-indexed vector (:author decision)))
            receipts (mapv #(select-keys % [:kind :id :version :command-id]) (:acks authored))]
        (if-let [refused (:refused authored)]
          {:status :rejected :code (or (:code refused) :invalid-author) :command-id command-id
           :message (str "author " (last (:path refused)) ": " (:message refused "refused"))
           :details (merge (:details refused) (select-keys refused [:errors])
                           {:path (:path refused) :authored receipts})}
          ;; With a basis (a record, or the revision IDs were resolved against),
          ;; every commit since must be one of
          ;; this decision's own publications; the decide then expects the
          ;; revision they left. Anyone else's commit makes it stale.
          (let [fresh (into #{} (comp (keep :revision) (filter #(> % before))) (:acks authored))
                now (:revision (:model @(:state runtime)))
                revision (if (and (seq fresh) (= (count fresh) (- now before)) (= now (apply max fresh))) now before)
                reply (show/submit! runtime :command
                                    (cond-> command (or (:record opts) (:expected-revision opts)) (assoc :expected-revision revision)))
                ack (wait reply)]
            (cond-> ack (seq receipts) (assoc :authored receipts))))))
          (catch Exception error
            (record! runtime session decision {:status :rejected :code :failed :message (ex-message error)})
            (throw error)))]
    ;; Studio lists each decision as its latest outcome: a repeat records
    ;; only what changed (a queued decision the owner has since answered) or
    ;; a conflict.
    (when (or (not cached)
              (= :command-id-conflict (:code result))
              (let [prior (some #(when (= command-id (:command-id %)) %) (some-> (:agent-decisions runtime) deref))]
                (and prior (not= (:status prior) (:status result)))))
      (record! runtime session decision result))
    result))

(def chat-scopes
  "What a chat session's decide tool holds: what its other tools already
  give it (schedule_events, launch_cue, the configure tools, publish_effect
  and put_cue), so a decision gains no authority the tools lack. Generator
  code (:author-code) is not among them."
  #{:control :immediate :configure :author-data})

(defn decide-act!
  "Lower act (a `tolglow-agent-act/1` decision) with lower-act and apply it
  with decide!. A lowering refusal reaches nothing: {:status :rejected :code
  :errors} with paths in the act form. opts as decide!, plus :decision-id,
  used when act names no :id."
  [runtime act {:keys [decision-id] :as opts}]
  (let [{:keys [decision errors]} (lower-act act decision-id)
        decision (cond-> decision (and (nil? (:id decision)) decision-id) (assoc :id decision-id))
        inspect (:inspect decision)
        audition (:audition decision)
        acts? (some #(seq (get decision %)) [:author :configure :cancel :move :events])]
    (cond
      (seq errors)
      (let [refused {:status :rejected :code (:code (first errors)) :message (:message (first errors)) :errors errors}]
        (when (and (:session opts) (:id decision)) (record! runtime (:session opts) decision refused))
        refused)
      ;; Only asks: nothing reaches the owner, so no scope beyond reading and
      ;; no ID record (an inspect-only decision's id means nothing). Views
      ;; are read live; a :pending decision carries none.
      (not acts?)
      (if (seq inspect)
        {:status :accepted :inspect (show/decision-inspection runtime inspect)}
        (let [refused {:status :rejected :code :invalid-decision
                       :message "A decision needs an author, configure, cancel, move, post or inspect part"}]
          (when (and (:session opts) (:id decision)) (record! runtime (:session opts) decision refused))
          refused))
      :else
      (let [ack (decide! runtime (dissoc decision :inspect :audition) (dissoc opts :decision-id))]
        ;; The views and auditions read the show as the decision left it.
        (cond-> ack
          (and (seq inspect) (= :accepted (:status ack))) (assoc :inspect (show/decision-inspection runtime inspect))
          (and (seq audition) (= :accepted (:status ack))) (assoc :audition (show/decision-audition runtime audition)))))))


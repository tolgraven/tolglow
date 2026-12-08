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
            [tolglow.integrations.agent-wire :as wire]
            [tolglow.show :as show]))

(def scopes
  "Capability scopes a session may hold. :control posts, moves and cancels
  with musical timing; :immediate also allows events with no timing key."
  #{:control :immediate :configure :author-data :author-code})

(def ^:private timing-keys [:at :in :grid :delay])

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
        (for [[i e] (map-indexed vector events) :when (not-any? #(contains? e %) timing-keys)]
          {:path [:events i] :code :out-of-scope
           :message "An event without :at, :in, :grid or :delay needs the immediate scope"}))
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
  :timeout-ms (default 2000, for the whole call)."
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
                  (seq (:cancel decision)) (assoc :cancel (vec (:cancel decision)))
                  (seq (:move decision)) (assoc :move (vec (:move decision)))
                  (seq (:events decision)) (assoc :events (vec (:events decision))))
        cached (get-in model [:control :history command-id])
        refused (when-not cached (refusals model decision opts))]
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
            timeout {:status :rejected :code :timeout :message "The show owner did not answer in time"}
            wait #(deref % (max 0 (- deadline (System/currentTimeMillis))) timeout)
            source (:source command)
            before (:revision model)
            ;; Publish each authored definition, stopping at the first refusal.
            ;; A part already published under its ID (a retry) is not sent again.
            authored (reduce (fn [done [i part]]
                               (let [kind (keyword (:kind part))
                                     sub-id (str command-id "/author/" i)
                                     prior (get-in @(:state runtime) [:model :control :history sub-id :ack])
                                     ack (or (when (= :accepted (:status prior)) prior)
                                             (wait (if (= :cue kind)
                                                     (show/submit! runtime :agent-cue {:cue (:cue part) :source source :command-id sub-id})
                                                     (show/submit! runtime :definition {:kind :effects :definition (:definition part)
                                                                                        :source source :decision-part-id sub-id}))))]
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
          ;; With a basis, every commit since the host checks must be one of
          ;; this decision's own publications; the decide then expects the
          ;; revision they left. Anyone else's commit makes it stale.
          (let [fresh (into #{} (comp (keep :revision) (filter #(> % before))) (:acks authored))
                now (:revision (:model @(:state runtime)))
                revision (if (and (seq fresh) (= (count fresh) (- now before)) (= now (apply max fresh))) now before)
                reply (show/submit! runtime :command
                                    (cond-> command (:record opts) (assoc :expected-revision revision)))
                ack (wait reply)]
            (cond-> ack (seq receipts) (assoc :authored receipts))))))))

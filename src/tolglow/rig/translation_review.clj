(ns tolglow.rig.translation-review
  "Review a cross-rig translation before it is used (#889, spec
  docs/research/native-agent/cross-rig.md section 3).

  The REPL and Studio share one entry point, `operate!`, and one read,
  `projection`. Operations are plain maps:

  - `{:op :translation/plan :target <reference rig ID or show model>}` reads
    the committed show and translates it on the review worker, never on the
    frame owner. The reply carries the review ID at once; the review is
    `:planning` until the worker finishes, then `:ready` (or `:failed`).
  - `{:op :translation/decide :review-id … :decision <id> :edit {…}}`
    records an operator's edit of one decision. An edit is `{:choice :pin}`
    (keep the rule's answer through later plans), `{:choice :lost}` (drop
    that cue or effect on purpose), `{:choice :confirm}` (accept an open or
    blocked answer) or `{:choice :candidate :value v}` (pick another of the
    decision's candidates, through `tolglow.rig.xrig/choose` and `refresh`,
    so its dependants are derived again). The edit is logged as a decision
    by a human actor and shown as feedback on the decision it replaced.

  The review is a tolglow-xrig/1 record (`tolglow.rig.xrig`); a decision is
  named by its record ID.
  Reviews live beside the show runtime, not in the show document, so a
  backup never carries a half-reviewed translation. Each runtime keeps its
  newest `max-reviews`.

    (require '[tolglow.rig.translation-review :as review])
    (def reply (review/operate! runtime {:op :translation/plan :target :pars-strip}))
    (review/await-ready runtime (:review-id reply) 5000)
    (review/projection runtime (:review-id reply))"
  (:require [tolglow.rig.xrig :as xrig])
  (:import (java.util Collections Map UUID WeakHashMap)
           (java.util.concurrent ExecutorService Executors Future ThreadFactory TimeUnit TimeoutException)))

(def max-reviews 4)

(def edit-choices #{:pin :lost :confirm :candidate})

(def decide-timeout-ms
  "How long a decide waits for the review worker before replying :queued."
  10000)

(defonce ^:private ^Map stores
  ;; Keyed by the runtime's state atom, held weakly: a stopped and dropped
  ;; runtime's reviews go with it.
  (Collections/synchronizedMap (WeakHashMap.)))

(defonce ^:private order (atom 0))

(defn- held
  "The atom of runtime's reviews."
  [runtime]
  (locking stores
    (or (.get stores (:state runtime))
        (let [a (atom {})] (.put stores (:state runtime) a) a))))

(defonce ^:private ^ExecutorService worker
  (Executors/newSingleThreadExecutor
   (reify ThreadFactory
     (newThread [_ runnable]
       (doto (Thread. runnable "tolglow-translation-review")
         (.setDaemon true)
         (.setPriority Thread/MIN_PRIORITY))))))

(defn- rejected [code message & [details]]
  (merge {:status :rejected :code code :message message} details))

(defn- flags
  "What the review always shows, whatever the class: stand-ins, stretched
  moves and unreachable aims."
  [{:strs [rule reason]}]
  (cond-> #{}
    (= "stand-in" reason) (conj :stand-in)
    (and (= "XR13" rule) (= "solved-on-target" reason)) (conj :stretched)
    (#{"aim-path-refused" "unreachable"} reason) (conj :unreachable)))

(defn- group-of [{:strs [subject]}]
  (vec (take 2 subject)))

(defn- item [edits log decision]
  (let [id (get decision "id")
        edit (get edits id)
        rules-actor {:type :rules}
        actor (cond edit (:actor edit)
                    (= "rule" (get decision "by")) rules-actor
                    :else {:type (keyword (get decision "by"))})]
    (cond-> {:key id :group (group-of decision)
             :kind (get decision "kind") :subject (get decision "subject") :rule (get decision "rule")
             :class (get decision "class") :reason (get decision "reason") :choice (get decision "chosen")
             :actor actor
             :alternatives (into [] (comp (map #(get % "id")) (remove #{(get decision "chosen")}))
                                 (get decision "candidates"))
             :flags (flags decision)
             :stale? (true? (get decision "stale"))}
      edit (assoc :edit (:edit edit) :replaced (:replaced edit))
      (seq (filter #(= id (:replaces %)) log))
      (assoc :feedback (filterv #(= id (:replaces %)) log)))))

(defn projection
  "The review as both surfaces show it: one item per decision, grouped by cue
  or subject, everything lost, counts of what must stay visible, and the
  edit log. nil for an unknown review."
  [runtime review-id]
  (when-let [{:keys [status record edits log error] :as review} (get @(held runtime) review-id)]
    (let [items (mapv #(item edits log %) (get record "decisions"))
          lost (vec (get-in record ["report" "lost"]))]
      (cond-> (merge (select-keys review [:review-id :target :source :requested-at-ms :planned-at-ms])
                     {:status status :log log})
        error (assoc :error error)
        record (assoc :record-id (get record "id")
                      :digest (get-in record ["result" "digest"])
                      :items items
                      :lost lost
                      :groups (vec (distinct (map :group items)))
                      ;; An item an operator has edited is no longer open or blocked.
                      :counts {:open (count (filter #(and (= "judgement" (:class %)) (not (:edit %))) items))
                               :blocked (count (filter #(and (= "operator" (:class %)) (not (:edit %))) items))
                               :lost (count lost)
                               :stand-in (count (filter #(contains? (:flags %) :stand-in) items))
                               :stretched (count (filter #(contains? (:flags %) :stretched) items))
                               :unreachable (count (filter #(contains? (:flags %) :unreachable) items))
                               :edited (count edits)})))))

(defn- projection-summary [runtime review-id]
  (select-keys (projection runtime review-id) [:review-id :status :target :counts :requested-at-ms]))

(defn reviews-of
  "Review IDs held for runtime, oldest first."
  [runtime]
  (mapv key (sort-by (comp :order val) @(held runtime))))

(defn- store!
  "Hold review, evicting the oldest past max-reviews and cancelling any
  planning still queued for it."
  [runtime review]
  (let [[before after] (swap-vals! (held runtime)
                                   (fn [reviews]
                                     (let [reviews (assoc reviews (:review-id review) review)]
                                       (into {} (take-last max-reviews (sort-by (comp :order val) reviews))))))]
    (doseq [[id gone] before :when (not (contains? after id))]
      (some-> ^Future (:future gone) (.cancel true)))))

(defn- finish! [runtime review-id f]
  (swap! (held runtime) (fn [reviews] (if (contains? reviews review-id) (update reviews review-id f) reviews))))

(defn- plan! [runtime {:keys [target]} now-ms]
  (if-not (or (keyword? target) (map? target))
    (rejected :invalid-target "A translation needs a reference rig ID or a target show model")
    (let [model (:model @(:state runtime))
          review-id (str (UUID/randomUUID))
          review {:review-id review-id :status :planning :requested-at-ms now-ms :order (swap! order inc)
                  :target (if (keyword? target) target {:show-id (:show-id target)})
                  :source (select-keys model [:show-id :epoch :revision])
                  :edits {} :log []}]
      (store! runtime review)
      ;; The committed model is an immutable snapshot: the worker reads it
      ;; while the owner keeps committing frames.
      (let [future
            (.submit worker ^Runnable
               (fn []
                 (let [outcome (try {:result (xrig/derive-record model target {})}
                                    (catch Throwable error {:error (or (ex-message error) (str (class error)))}))]
                   (finish! runtime review-id
                            #(if-let [result (:result outcome)]
                               (assoc % :status :ready :record (:record result) :source-model model
                                      :target-spec target :planned-at-ms (System/currentTimeMillis))
                               (assoc % :status :failed :error (:error outcome)))))))]
        (finish! runtime review-id #(assoc % :future future)))
      {:status :accepted :review-id review-id :review-status :planning})))

(defn- decide-now
  "Validate and apply one edit against the review as it stands. Runs on the
  review worker, so edits to one review never overlap and a candidate's
  re-derivation stays off the caller's thread."
  [runtime {:keys [review-id decision edit actor]} now-ms]
  (let [review (get @(held runtime) review-id)
        {:strs [decisions]} (:record review)
        current (first (filter #(= decision (get % "id")) decisions))]
    (cond
      (nil? review) (rejected :unknown-review "No translation review with this ID")
      (not= :ready (:status review)) (rejected :review-not-ready "The translation is still being planned"
                                               {:review-status (:status review)})
      (nil? current) (rejected :unknown-decision "The translation made no such decision")
      (not (and (map? edit) (edit-choices (:choice edit))
                (or (not= :candidate (:choice edit)) (contains? edit :value))))
      (rejected :invalid-edit "An edit is :pin, :lost, :confirm or :candidate with a :value")
      (and (= :candidate (:choice edit))
           (not (some #(= (:value edit) (get % "id")) (get current "candidates"))))
      (rejected :not-a-candidate "Pick one of the decision's candidates"
                {:candidates (mapv #(get % "id") (get current "candidates"))})
      :else
      (let [actor (merge {:type :human} actor)
            replaced {:class (get current "class") :reason (get current "reason") :choice (get current "chosen")
                      :by (get current "by")}
            entry {:replaces decision :edit edit :actor actor :at-ms now-ms}
            record (when (= :candidate (:choice edit))
                     ;; The choice re-derives its dependants and the result.
                     (try (-> (:record review)
                              (xrig/choose decision (:value edit))
                              (xrig/refresh (:source-model review) (:target-spec review)))
                          (catch Throwable error error)))]
        (if (instance? Throwable record)
          (rejected :refresh-failed (or (ex-message record) (str (class record))))
          (let [after (finish! runtime review-id
                               #(cond-> (-> %
                                            (assoc-in [:edits decision] (assoc entry :replaced replaced))
                                            (update :log conj entry))
                                  record (assoc :record record)))]
            (if (contains? after review-id)
              {:status :accepted :review-id review-id :decision decision}
              (rejected :unknown-review "The review was replaced by a newer one"))))))))

(defn- decide! [runtime operation now-ms]
  (let [^Future future (.submit worker ^java.util.concurrent.Callable #(decide-now runtime operation now-ms))]
    (try (.get future decide-timeout-ms TimeUnit/MILLISECONDS)
         (catch TimeoutException _
           {:status :queued :review-id (:review-id operation) :decision (:decision operation)}))))

(defn operate!
  "Run one shared review operation. The same map comes from the REPL or a
  Studio request; :actor names who asked (an adapter and session)."
  ([runtime operation] (operate! runtime operation (System/currentTimeMillis)))
  ([runtime {:keys [op] :as operation} now-ms]
   (case op
     :translation/plan (plan! runtime operation now-ms)
     :translation/decide (decide! runtime operation now-ms)
     (rejected :unknown-operation "Supported: :translation/plan and :translation/decide" {:op op}))))

(defn await-ready
  "Wait up to timeout-ms for a review to leave :planning, for the REPL and
  tests. Returns its projection."
  [runtime review-id timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
    (loop []
      (let [p (projection runtime review-id)]
        (if (and (= :planning (:status p)) (< (System/currentTimeMillis) deadline))
          (do (Thread/sleep 10) (recur))
          p)))))

(defn request
  "One Studio request: a review operation, or `{:op :translation/projection
  :review-id …}` to read a review (`{:op :translation/reviews}` lists the
  held ones, newest last). Every edit is the Studio operator's: a client
  cannot name another actor. Studio plans onto named reference rigs only."
  [runtime {:keys [op review-id target] :as operation}]
  (case op
    :translation/projection (or (projection runtime review-id)
                                (rejected :unknown-review "No translation review with this ID"))
    :translation/reviews {:reviews (mapv #(projection-summary runtime %) (reviews-of runtime))}
    (if (and (= :translation/plan op) (not (keyword? target)))
      (rejected :invalid-target "Studio plans onto a named reference rig")
      (operate! runtime (assoc operation :actor {:adapter :studio})))))

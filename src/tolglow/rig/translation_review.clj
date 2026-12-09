(ns tolglow.rig.translation-review
  "Review a cross-rig translation before it is used (#889, spec
  docs/research/native-agent/cross-rig.md section 3).

  The REPL and Studio share one entry point, `operate!`, and one read,
  `projection`. Operations are plain maps:

  - `{:op :translation/plan :target <reference rig ID or show model>
    :signals [\"audio/low-rms\" …]}` reads
    the committed show and translates it on the review worker, never on the
    frame owner. The reply carries the review ID at once; the review is
    `:planning` until the worker finishes, then `:ready` (or `:failed`).
    Optional `:signals` asserts which signals the venue will have (XO3);
    each live signal the show depends on becomes a `signal` decision
    (tolglow.rig.signal-plan).
  - `{:op :translation/decide :review-id … :decision <id> :edit {…}}`
    records an operator's edit of one decision. An edit is `{:choice :pin}`
    (keep the current answer through later refreshes: a decision with
    candidates records it as a human choice; others are only logged), `{:choice :lost}` (drop
    that cue, or every cue of that effect, on purpose: an XO2 operator
    decision in the record, so audition and apply leave them out),
    `{:choice :confirm}` (accept an open or
    blocked answer, recorded the same way as a pin) or `{:choice :candidate :value v}` (pick another of the
    decision's candidates, through `tolglow.rig.xrig/choose` and `refresh`,
    so its dependants are derived again). The edit is logged as a decision
    by a human actor and shown as feedback on the decision it replaced.
  - `{:op :translation/audition :review-id … :cue-ids [...]}` stages the
    translated show as an audition-only Room draft on the target rig, with
    those cues (default: the cues running when it was planned) launched in
    it. Live output keeps the committed frame. `:discard? true` ends it.
    `:passage {:from-beat b :to-beat e}` replays instead the takes of the
    show's run record launched in that beat range, translated as the record
    says, looping on the audition's private timeline from the current beat
    (tolglow.rig.passage-audition).
  - `{:op :translation/apply :review-id … :path <file>}` writes the translated
    show, with its record, as a new show document (REPL only: `:path`; Studio
    downloads it). The running show is never replaced by apply.

  The review is a tolglow-xrig/1 record (`tolglow.rig.xrig`); a decision is
  named by its record ID.
  Reviews live beside the show runtime, not in the show document, so a
  backup never carries a half-reviewed translation. Each runtime keeps its
  newest `max-reviews`.

    (require '[tolglow.rig.translation-review :as review])
    (def reply (review/operate! runtime {:op :translation/plan :target :pars-strip}))
    (review/await-ready runtime (:review-id reply) 5000)
    (review/projection runtime (:review-id reply))"
  (:require [tolglow.persistence :as persistence]
            [tolglow.rig.passage-audition :as passage-audition]
            [tolglow.rig.translate :as translate]
            [tolglow.rig.xrig :as xrig]
            [tolglow.show :as show]
            [tolglow.show.recovery :as recovery])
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

;; A delay keeps the executor out of the embedded host's Native Image heap.
(defonce ^:private worker
  (delay
    (Executors/newSingleThreadExecutor
     (reify ThreadFactory
       (newThread [_ runnable]
         (doto (Thread. runnable "tolglow-translation-review")
           (.setDaemon true)
           (.setPriority Thread/MIN_PRIORITY)))))))

(defn- rejected [code message & [details]]
  (merge {:status :rejected :code code :message message} details))

(defn- flags
  "What the review always shows, whatever the class: stand-ins, stretched
  moves and unreachable aims."
  [{:strs [rule reason kind chosen]}]
  (cond-> #{}
    (or (= "stand-in" reason)
        (and (= "signal" kind) (string? chosen) (.startsWith ^String chosen "stand-in"))) (conj :stand-in)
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
                     {:status status :log log}
                     (select-keys review [:applied]))
        ;; The Room draft is the show's: another draft, a discard or a new
        ;; show session ends the audition whatever the review last did.
        ;; A staging that outlived its wait still shows: the live draft names its review.
        true
        (as-> p (let [live (show/scene-draft runtime)
                      preview (get-in live [:draft :preview])]
                  (cond-> p
                    (and (= :translation (:kind preview)) (= review-id (:review-id preview)))
                    (assoc :audition (merge {:cue-ids (:cue-ids preview)} (:audition review)
                                            {:status (:status live) :digest (:digest preview)})))))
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

(defn- signal-id? [x] (or (keyword? x) (and (string? x) (<= 1 (count x) 128))))

(defn- valid-signals?
  "An operator's signal inventory (XO3): nil, or at most 128 signal IDs as a
  collection or a map of ID to kind (keyword or text, as JSON sends it)."
  [signals]
  (or (nil? signals)
      (and (map? signals) (<= (count signals) 128) (every? signal-id? (keys signals))
           (every? #(or (nil? %) (keyword? %) (and (string? %) (<= 1 (count %) 32))) (vals signals)))
      (and (coll? signals) (not (map? signals)) (<= (count signals) 128) (every? signal-id? signals))))

(defn- plan! [runtime {:keys [target signals]} now-ms]
  (cond
    (not (or (keyword? target) (map? target)))
    (rejected :invalid-target "A translation needs a reference rig ID or a target show model")
    (not (valid-signals? signals))
    (rejected :invalid-signals "Signals are at most 128 signal IDs, or a map of ID to kind" {})
    :else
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
            (.submit ^ExecutorService @worker ^Runnable
               (fn []
                 (let [outcome (try {:result (xrig/derive-record model target (cond-> {} (some? signals) (assoc :signals signals)))}
                                    (catch Throwable error {:error (or (ex-message error) (str (class error)))}))]
                   (finish! runtime review-id
                            #(if-let [result (:result outcome)]
                               (assoc % :status :ready :record (:record result) :source-model model
                                      :target-spec target :planned-at-ms (System/currentTimeMillis))
                               (assoc % :status :failed :error (:error outcome)))))))]
        (finish! runtime review-id #(assoc % :future future)))
      {:status :accepted :review-id review-id :review-status :planning})))

(defn- dropped-cue-ids
  "The source cues a :lost edit of decision drops: the cue itself, or every
  cue of an effect. nil when the decision is about neither."
  [source-model decision]
  (let [[kind id] (get decision "subject")
        text (fn [x] (if (keyword? x) (subs (str x) 1) (str x)))
        named (fn [cues] (seq (sort-by str (keep (fn [[cue-id cue]] (when (cues cue-id cue) cue-id))
                                                 (get-in source-model [:registry :cues])))))]
    (when-not (= "drop" (get decision "kind"))
      (case kind
        "cue" (named (fn [cue-id _] (= (str id) (text cue-id))))
        "effect" (named (fn [_ cue] (= (str id) (text (:effect-id cue)))))
        nil))))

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
      (and (= :lost (:choice edit)) (not (dropped-cue-ids (:source-model review) current)))
      (rejected :cannot-drop "Only a cue or an effect's cues can be dropped")
      :else
      (let [actor (merge {:type :human} actor)
            replaced {:class (get current "class") :reason (get current "reason") :choice (get current "chosen")
                      :by (get current "by")}
            entry {:replaces decision :edit edit :actor actor :at-ms now-ms}
            record (case (:choice edit)
                     ;; The choice re-derives its dependants and the result.
                     :candidate (try (-> (:record review)
                                         (xrig/choose decision (:value edit))
                                         (xrig/refresh (:source-model review) (:target-spec review)))
                                     (catch Throwable error error))
                     ;; A drop is an operator decision (XO2) in the record, so
                     ;; audition, apply and a later refresh leave the cues out.
                     :lost (try (-> (reduce #(xrig/drop-cue %1 %2) (:record review)
                                            (dropped-cue-ids (:source-model review) current))
                                    (xrig/refresh (:source-model review) (:target-spec review)))
                                (catch Throwable error error))
                     ;; Pin and confirm hold the current answer as a human
                     ;; choice, so a refresh (a moved fixture, say) keeps it
                     ;; while it stays a candidate.
                     (:pin :confirm) (when (and (seq (get current "candidates")) (contains? current "chosen"))
                                       (try (-> (:record review)
                                                (xrig/choose decision (get current "chosen"))
                                                (xrig/refresh (:source-model review) (:target-spec review)))
                                            (catch Throwable error error)))
                     nil)]
        (if (instance? Throwable record)
          (rejected :refresh-failed (or (ex-message record) (str (class record))))
          (let [after (finish! runtime review-id
                               #(cond-> (-> %
                                            (assoc-in [:edits decision] (assoc entry :replaced replaced))
                                            (update :log conj entry)
                                            ;; An applied document predates this edit.
                                            (dissoc :applied :document))
                                  record (assoc :record record)))]
            (if (contains? after review-id)
              {:status :accepted :review-id review-id :decision decision}
              (rejected :unknown-review "The review was replaced by a newer one"))))))))

(defn- ready-review
  "The review, or a refusal when it is unknown or not planned yet."
  [runtime review-id]
  (let [review (get @(held runtime) review-id)]
    (cond
      (nil? review) (rejected :unknown-review "No translation review with this ID")
      (not= :ready (:status review)) (rejected :review-not-ready "The translation is still being planned"
                                               {:review-status (:status review)})
      :else review)))

(defn- translated-show
  "The show the review's record describes, with the record saved beside it."
  [{:keys [source-model target-spec record]}]
  (assoc-in (:model (xrig/apply-record source-model target-spec record))
            [:extensions translate/record-key] record))

(defn- running-cues
  "Cues running in the source show when it was planned that the translated
  show still defines, in launch order."
  [{:keys [source-model]} translated]
  (->> (vals (:instances source-model))
       (sort-by :order)
       (keep :cue-id)
       (filter #(contains? (get-in translated [:registry :cues]) %))
       distinct vec))

(def audition-timeout-ms
  "How long an audition waits for the show owner to stage it."
  5000)

(defn- audition-now
  "Stage or discard the translated show as an audition-only Room draft. The
  translation runs here, on the review worker; the show owner only stages
  the finished show on its audition worker."
  [runtime {:keys [review-id cue-ids discard? actor passage]} now-ms]
  (let [review (ready-review runtime review-id)
        {:keys [from-beat to-beat]} passage]
    (cond
      (= :rejected (:status review)) review

      (not (or (nil? cue-ids) (and (vector? cue-ids) (<= (count cue-ids) 32) (every? keyword? cue-ids))))
      (rejected :invalid-cues "Cue IDs are a vector of at most 32 keywords")

      (and (some? passage) (not discard?) (not (and (map? passage) (passage-audition/valid-range? from-beat to-beat))))
      (rejected :invalid-passage (str "A passage runs from a start beat to an end beat, " passage-audition/min-length-beats
                                      " to " passage-audition/max-length-beats " beats long"))

      :else
      (let [translated (when-not discard? (translated-show review))
            ;; The run record is read now, so a passage played after planning can be auditioned.
            takes (when (and passage (not discard?))
                    (let [{:keys [source-model target-spec record]} review
                          run (passage-audition/within (show/live-runs-record runtime) from-beat to-beat)]
                      (xrig/translate-run-record source-model target-spec record run)))
            schedule (when takes (passage-audition/schedule (:run-record takes) from-beat to-beat))]
        (if (and schedule (empty? (:take-ids schedule)))
          (rejected :empty-passage "No take of the run record was launched in that beat range, or every one was lost"
                    {:lost (vec (:lost takes))})
        (let [cue-ids (cond discard? [] passage (vec cue-ids) :else (vec (or (seq cue-ids) (running-cues review translated))))
              passage-view (when schedule
                             {:from-beat from-beat :to-beat to-beat :take-ids (:take-ids schedule)
                              :lost-takes (vec (:lost takes))
                              :skipped-take-ids (:skipped-take-ids schedule)})
              payload (if discard?
                        {:op :discard :review-id review-id}
                        (cond-> {:op :stage :model translated :cue-ids cue-ids :review-id review-id
                                 ;; The show refuses it once its session has moved on.
                                 :expected-epoch (get-in review [:source :epoch])
                                 :source (merge {:adapter :repl} (select-keys actor [:adapter :session-id]))
                                 :preview (cond-> {:kind :translation :review-id review-id :target (:target review)
                                                   :digest (get-in review [:record "result" "digest"]) :cue-ids cue-ids}
                                            passage-view (assoc :passage (select-keys passage-view [:from-beat :to-beat :take-ids])))}
                          schedule (assoc :passage schedule)))
              ack (deref (show/submit! runtime :translation-audition payload) audition-timeout-ms
                         {:status :rejected :code :audition-timeout :message "The show did not stage the audition in time"})]
          (when (= :accepted (:status ack))
            (finish! runtime review-id
                     #(if discard?
                        (dissoc % :audition)
                        (assoc % :audition (cond-> {:cue-ids cue-ids :draft-id (:draft-id ack)
                                                    :draft-revision (:draft-revision ack) :at-ms now-ms
                                                    :actor (merge {:type :human} actor)}
                                             passage-view (assoc :passage passage-view))))))
          (merge (select-keys ack [:status :code :message :draft-id :draft-revision :discarded?])
                 {:review-id review-id} (when-not discard? {:cue-ids cue-ids})
                 (when passage-view {:passage passage-view}))))))))

(defn- apply-now
  "Write the translated show as a new show document: Transit, with the record
  in its extensions. A :path writes it there; the document is also kept for
  Studio to download. The running show is not touched: opening the document
  is the ordinary show restore, which asks the operator first."
  [runtime {:keys [review-id path actor]} now-ms]
  (let [review (ready-review runtime review-id)]
    (if (= :rejected (:status review))
      review
      (try
        (let [translated (translated-show review)
              document (persistence/write-string translated)
              saved (when path (str (recovery/write-source! path document)))
              applied {:digest (get-in review [:record "result" "digest"]) :bytes (count document)
                       :at-ms now-ms :actor (merge {:type :human} actor) :path saved}]
          (finish! runtime review-id #(assoc % :applied applied :document document))
          (merge {:status :accepted :review-id review-id} (dissoc applied :actor)))
        (catch Exception error
          (rejected :apply-failed (or (ex-message error) (str (class error)))))))))

(defn document
  "The show document the review's last apply wrote, or nil."
  [runtime review-id]
  (get-in @(held runtime) [review-id :document]))

(defn- on-worker
  "Run f on the review worker and wait for it, or reply :queued."
  [f queued]
  (let [^Future future (.submit ^ExecutorService @worker ^java.util.concurrent.Callable f)]
    (try (.get future (+ decide-timeout-ms audition-timeout-ms) TimeUnit/MILLISECONDS)
         (catch TimeoutException _ queued)
         (catch java.util.concurrent.ExecutionException error
           (let [cause (or (.getCause error) error)]
             (rejected :failed (or (ex-message cause) (str (class cause)))))))))

(defn- decide! [runtime operation now-ms]
  (let [^Future future (.submit ^ExecutorService @worker ^java.util.concurrent.Callable #(decide-now runtime operation now-ms))]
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
     :translation/audition (on-worker #(audition-now runtime operation now-ms)
                                      {:status :queued :review-id (:review-id operation)})
     :translation/apply (on-worker #(apply-now runtime operation now-ms)
                                   {:status :queued :review-id (:review-id operation)})
     (rejected :unknown-operation "Supported: :translation/plan, :decide, :audition and :apply" {:op op}))))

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
  held ones, newest last). Every operation is the Studio operator's: a client
  cannot name another actor. Studio plans onto named reference rigs only."
  [runtime {:keys [op review-id target] :as operation}]
  (case op
    :translation/projection (or (projection runtime review-id)
                                (rejected :unknown-review "No translation review with this ID"))
    :translation/reviews {:reviews (mapv #(projection-summary runtime %) (reviews-of runtime))}
    ;; The audition's newest frame on the target rig, for the side-by-side look.
    :translation/look (let [look (show/translation-look runtime)]
                        {:status :ok :look (when (= review-id (:review-id look)) look)})
    (if (and (= :translation/plan op) (not (keyword? target)))
      (rejected :invalid-target "Studio plans onto a named reference rig")
      ;; A Studio apply keeps the document for download; only the REPL writes files.
      (operate! runtime (-> operation (dissoc :path) (assoc :actor {:adapter :studio}))))))

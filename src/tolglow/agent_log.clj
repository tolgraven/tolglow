(ns tolglow.agent-log
  "The per-decision agent record tolglow-agent-log/1 and decision replay (#856).

  A decision is one provider round of tolglow.integrations.agent/run!: what
  the policy received, what was sent, the backend's raw reply, the tool calls
  validated from it with their command IDs and receipts, immediate outcomes
  and timing. decision-record turns the map run! hands its :on-decision
  option into a bounded record plus content-addressed blobs. Everything here
  is pure; tolglow.agent-log.writer owns the files and its thread.

  Decision replay never calls a model. It feeds the logged raw reply through
  the same decoder and validation a live round uses, checks that the show is
  in the record's epoch and on its basis, and reproduces the commands;
  replay! re-applies them through a dispatcher with their logged command IDs.

    (require '[tolglow.agent-log :as log] '[tolglow.agent-log.writer :as writer])
    (def w (writer/open! \"target/agent-log/night-1.jsonl\"))
    (agent/run! config credential messages tools dispatch! emit!
                {:on-decision (log/decision-hook w {:session {:runtime \"studio-1\"}})
                 :decision-basis #(log/model-context (:model @(:state rt)) {})})
    (log/replay! (first (writer/read-records \"target/agent-log/night-1.jsonl\"))
                 {:blob (writer/blob-loader \"target/agent-log/night-1.jsonl\")
                  :basis (log/model-basis current-model)}
                 dispatch!)"
  (:require [afterglow.runtime.replay :as replay]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [tolglow.integrations.agent :as agent])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]))

(def schema-id "tolglow-agent-log/1")

(def limits
  "Bounds on one record. :record-bytes is the whole UTF-8 JSON line; a value that
  would push it past the bound goes to a blob or the record is refused.
  :blob-bytes bounds one UTF-8 blob; a larger value is left out and named in
  :omitted."
  {:record-bytes 65536
   :blob-bytes 4194304
   :inline-arguments-bytes 1024
   :errors 16
   :message-chars 240
   :receipt-items 64
   :commands 128})

(defn json-data
  "value as plain JSON data with keyword keys, exactly as a log line reads back."
  [value]
  (json/read-str (json/write-str value) :key-fn keyword))

(defn digest
  "Canonical digest of value as JSON data: afterglow.runtime.replay/digest,
  which sorts keys itself, over the value with string keys, so keyword and
  string keys digest alike."
  [value]
  (str "sha256:" (replay/digest (json/read-str (json/write-str value)))))

(defn text-digest
  "SHA-256 of text's exact UTF-8 bytes."
  [^String text]
  (let [bytes (.digest (MessageDigest/getInstance "SHA-256") (.getBytes text StandardCharsets/UTF_8))]
    (str "sha256:" (apply str (map #(format "%02x" (bit-and 255 %)) bytes)))))

(defn utf8-size
  "The byte count when written as UTF-8."
  [^String text]
  (alength (.getBytes text StandardCharsets/UTF_8)))

(defn blob-ref
  "The content address of text: blob:sha256:<hex>."
  [text]
  (str "blob:" (text-digest text)))

;; Private data -----------------------------------------------------------------

(def ^:private secret-key-suffixes
  "A map key whose letters, without separators and case, end with one of these
  names a secret: api_key, openai_api_key, x-api-key, auth_token,
  secret_key, aws_secret_access_key, client_secret, password and so on."
  ["authorization" "apikey" "apitoken" "secret" "secretkey" "secretaccesskey" "password" "passwd"
   "credential" "credentials" "authtoken" "accesstoken" "refreshtoken" "bearertoken" "idtoken"
   "sessiontoken" "privatekey"])

(defn- key-text [k] (str/lower-case (str/replace (if (keyword? k) (name k) (str k)) #"[-_ .]" "")))

(defn- secret-key? [k]
  (let [text (key-text k)] (some #(str/ends-with? text %) secret-key-suffixes)))

(def ^:private secret-patterns
  "Provider-key and token shapes. A key starts at a word boundary (an
  underscore may precede it), so a cue named dusk-fade-to-blue-wash is not a
  key. Bearer tokens may be URL-encoded."
  [#"(?<![A-Za-z0-9\-])sk-ant-[A-Za-z0-9_\-]{8,}"
   #"(?<![A-Za-z0-9\-])sk-(?:proj-|or-v1-)?[A-Za-z0-9_\-]{16,}"
   #"(?i)(?<![A-Za-z0-9_\-])bearer(?:\s+|%20)[A-Za-z0-9._~+/\-]{8,}=*"
   #"(?<![A-Za-z0-9\-])AIza[0-9A-Za-z_\-]{35}"
   #"(?<![A-Za-z0-9\-])gh[pousr]_[A-Za-z0-9]{20,}"
   #"(?<![A-Za-z0-9\-])xox[abprs]-[A-Za-z0-9\-]{10,}"])

(def redacted "[REDACTED]")

(def ^:private secret-name
  "authorization|api[-_]?key|api[-_]?token|secret(?:[-_]?access)?(?:[-_]?key)?|password|passwd|credentials?|auth[-_]?token|access[-_]?token|refresh[-_]?token|bearer[-_]?token|id[-_]?token|session[-_]?token|private[-_]?key")

(def ^:private secret-fields
  "Text forms whose value names a secret, each with the part to keep as $1:
  a JSON field, a JSON field escaped inside another JSON string (values may
  hold escaped quotes), a query or form parameter, and an Authorization
  header with its scheme."
  [(re-pattern (str "(?i)(\"[A-Za-z0-9_\\-]*?(?:" secret-name ")\"\\s*:\\s*\")((?:[^\"\\\\]|\\\\.)*+)"))
   (re-pattern (str "(?i)(\\\\\"[A-Za-z0-9_\\-]*?(?:" secret-name ")\\\\\"\\s*:\\s*\\\\\")"
                    "((?:\\\\\\\\\\\\\"|\\\\\\\\\\\\\\\\|\\\\[^\"\\\\]|[^\"\\\\])*+)"))
   (re-pattern (str "(?i)((?<![A-Za-z0-9])[A-Za-z0-9_\\-]*?(?:" secret-name "|token)=)[^&\\s\"'\\\\]+"))
   #"(?i)(authorization\s*:\s*)[^\s\",}\\]+(?:\s+[^\s\",}\\]+)?"])

(defn scrub-text
  "Replace secret-shaped text (provider keys, bearer tokens) and the value of
  every secret-named field, parameter or header written in the text with
  [REDACTED]. It needs contiguous text: decision-record also checks every
  streamed channel of a reply, and leaves out a raw reply that needed it."
  [^String text]
  (let [fields (reduce (fn [t pattern] (str/replace t pattern (str "$1" redacted))) text secret-fields)]
    (reduce (fn [t pattern] (str/replace t pattern redacted)) fields secret-patterns)))

(defn- scrub-item [x]
  (cond
    (string? x) (scrub-text x)
    (keyword? x) (let [text (subs (str x) 1)
                       scrubbed (scrub-text text)]
                   (if (= text scrubbed) x (keyword scrubbed)))
    :else x))

(defn scrub
  "value with secret-named entries replaced, and secret-shaped text replaced
  in strings and keywords, including map keys. Observation tokens and other plain IDs are
  kept."
  [value]
  (walk/prewalk (fn [x] (if (and (map-entry? x) (secret-key? (key x)))
                         [(key x) redacted]
                         (scrub-item x)))
                value))

(defn- needs-redaction?
  "True when value needed scrubbing, or already carries the redaction marker
  (run! replaced the credential)."
  [value]
  (or (not= (scrub value) value) (str/includes? (json/write-str value) redacted)))

;; Record ------------------------------------------------------------------------

(defn- clip [s n] (if (and (string? s) (> (count s) n)) (subs s 0 n) s))

(defn- label [x] (cond (keyword? x) (subs (str x) 1) (nil? x) nil :else (str x)))

(defn decision-id
  "<run>/<round>, or a digest of the run when that would pass 64 characters."
  [run round]
  (let [id (str run "/" round)]
    (if (<= (count id) 64) id (str "d-" (subs (text-digest (str run)) 7 31) "/" round))))

(defn tools-digest
  "Digest of tool declarations as declared, order included."
  [tools]
  (digest (mapv #(select-keys % [:name :description :parameters]) tools)))

(defn- portable-item? [x] (or (nil? x) (string? x) (keyword? x) (boolean? x) (number? x)))

(def ^:private receipt-keys
  [:status :ok? :error :code :message :revision :event-ids :due-beats :late? :late-beats :instance-id :replayed?])

(defn- receipt-revision [receipt]
  (let [revision (or (:revision receipt)
                     (when (= "tolglow-look-preview/1" (get receipt "schema"))
                       (get-in receipt ["id" "rev"])))]
    (when (integer? revision) revision)))

(defn- bounded-receipt
  "The receipt fields a reader needs, each a scalar or a short list of
  scalars, and the digest of the whole result. Report redaction separately
  so it also marks records that spill the receipt to a blob."
  [result]
  (let [{:keys [message-chars receipt-items]} limits
        selected (when (map? result)
                   (into {}
                         (keep (fn [[k v]]
                                 (cond
                                   (and (some? v) (portable-item? v)) [k v]
                                   (sequential? v) (let [items (vec (take receipt-items v))]
                                                     (when (every? portable-item? items) [k items])))))
                         (select-keys result receipt-keys)))
        selected (if-let [revision (receipt-revision result)] (assoc selected :revision revision) selected)
        safe (scrub selected)]
    {:value (assoc (walk/postwalk #(clip % message-chars) (or safe {})) :digest (digest result))
     :redacted? (not= selected safe)}))

(defn- rejected? [result]
  (and (map? result) (or (= :rejected (:status result)) (= "rejected" (:status result)) (false? (:ok? result)))))

(defn- command
  "One call as a logged command. Stage 0 keeps small argument objects and the
  bounded receipt inline. Other JSON argument values start in blobs. Stage 1
  moves all arguments to blobs. Stage 2 also spills receipts, keeping their
  status, code and digest inline."
  [run stage i {:keys [name arguments command-id problems result dispatched? replayed?]}]
  (let [scrubbed (scrub arguments)
        text (json/write-str scrubbed)
        text-bytes (utf8-size text)
        inline? (and (zero? stage) (map? scrubbed) (<= text-bytes (:inline-arguments-bytes limits)))
        valid? (empty? problems)
        projection (when (and valid? (some? result)) (bounded-receipt result))
        receipt (some-> projection :value json-data)
        receipt-text (when (and receipt (= 2 stage)) (json/write-str receipt))
        id (or command-id (str run "/invalid-" i))
        safe-id (scrub-text id)
        op (str name)
        safe-op (scrub-text op)
        reason (cond (not valid?) "invalid-tool-call"
                     (rejected? result) (or (label (:code result)) (label (:error result)) "rejected"))
        safe-reason (some-> reason scrub-text)
        redacted-arguments? (or (not= arguments scrubbed) (str/includes? text redacted))
        arguments-omitted? (and (not inline?) (> text-bytes (:blob-bytes limits)))
        receipt-omitted? (and receipt-text (> (utf8-size receipt-text) (:blob-bytes limits)))
        arguments-ref (when-not inline? (blob-ref text))
        receipt-ref (when receipt-text (blob-ref receipt-text))]
    {:entry (cond-> {:command-id (clip safe-id 256)
                     :type "tool" :op (clip safe-op 128) :valid valid?
                     :arguments_digest (digest scrubbed)}
              (some? dispatched?) (assoc :dispatched dispatched?)
              replayed? (assoc :replayed true)
              redacted-arguments? (assoc :redacted true)
              inline? (assoc :arguments scrubbed)
              arguments-ref (assoc :arguments_ref arguments-ref)
              (and receipt (not receipt-text)) (assoc :receipt receipt)
              receipt-ref (assoc :receipt (assoc (select-keys receipt [:status :code :digest]) :ref receipt-ref)))
     :blobs (cond-> []
              (and arguments-ref (not arguments-omitted?)) (conj [arguments-ref text])
              (and receipt-ref (not receipt-omitted?)) (conj [receipt-ref receipt-text]))
     :arguments-omitted? arguments-omitted?
     :receipt-omitted? receipt-omitted?
     :redacted? (or redacted-arguments? (:redacted? projection) (not= id safe-id) (not= op safe-op) (not= reason safe-reason))
     :outcome (when safe-reason
                {:event (clip safe-id 256) :status "rejected" :reason (clip safe-reason (:message-chars limits))})}))

(defn- add-blob
  "Assoc text under its ref unless it passes the blob bound. Returns
  [blobs ref omitted?]."
  [blobs text]
  (let [ref (blob-ref text)]
    (if (> (utf8-size text) (:blob-bytes limits))
      [blobs ref true]
      [(assoc blobs ref text) ref false])))

(defn- drop-nils [m] (into {} (remove (comp nil? val)) m))

(defn- deep-merge [& maps]
  (apply merge-with (fn [a b] (if (and (map? a) (map? b)) (deep-merge a b) b)) maps))

(defn- live-shape-errors [record]
  (if (true? (get-in record [:session :offline]))
    (cond-> [] (not (contains? record :outcome)) (conj {:path [:outcome] :message "An offline record has an outcome"})
            (some #(contains? record %) [:clock :commands]) (conj {:path [] :message "An offline record has no clock or commands"}))
    (cond-> [] (not (contains? record :clock)) (conj {:path [:clock] :message "A live record has a clock"})
            (not (contains? record :commands)) (conj {:path [:commands] :message "A live record has commands"}))))

(def schema
  "The implemented record schema, resources/schemas/agent-log-1.schema.json."
  (delay (-> (io/resource "schemas/agent-log-1.schema.json") slurp json/read-str (dissoc "$schema" "$id"))))

(defn- oversize [record]
  (let [bytes (inc (utf8-size (json/write-str record)))]
    (when (> bytes (:record-bytes limits))
      {:path [] :message (str "The record is " bytes " bytes, over the bound of " (:record-bytes limits))})))

(defn validate-record
  "Path errors for record against the schema, the live and offline rule and
  the record-size bound. Empty when the record may be written."
  [record]
  (let [problems (into (agent/validate-arguments @schema record) (live-shape-errors record))]
    (if-let [problem (oversize record)] (conj problems problem) problems)))

(defn- reply-needs-redaction?
  "True when any streamed channel of the reply (agent/reply-channels: text,
  thinking, reasoning, tool argument fragments and the rest), its decoded field
  names, text or tool arguments needed scrubbing, or the reply does not decode.
  Secret text split across stream events is only whole once joined, so the
  raw bytes cannot be scrubbed in place."
  [provider raw]
  (or (not= (scrub-text raw) raw)
      (let [channels (agent/reply-channels raw)]
        (or (some #(or (secret-key? %) (not= (scrub-text %) %))
                  (::agent/field-names (meta channels)))
            (some #(not= (scrub-text %) %) (vals channels))))
      (try (let [{:keys [errors text tools]} (agent/decode-reply (keyword provider) raw)]
             (or (seq errors) (needs-redaction? text)
                 (needs-redaction? (mapv #(or (:input %) {}) tools))))
           (catch Exception _ true))))

(defn decision-record
  "Build the record and its blobs for decision, the map run! hands
  :on-decision. context is the host's view: {:session {:id :show :epoch
  :runtime :conversation} :actor :policy :observation {:token :kind :base
  :digest :snapshot_ref} :clock {:observed_beat :frame :rev} :window}. The
  decision's :basis, which run! captured before the round's request
  (:decision-basis), overrides it. clock.basis is \"round\" only when that
  basis carries a revision; a clock from the fixed context alone is \"run\".
  Without an observation from a resolver, the request messages are the
  observation: their digest, their blob as snapshot_ref. A raw reply whose
  decoded content needed redaction is left out (omitted \"raw-redacted\").
  Large values spill to blobs before a record is refused. Returns {:record
  :blobs {ref text}} or throws :agent-log/invalid-record."
  [context decision]
  (let [{:keys [run-id round conversation-id provider model messages tools raw text results error timing basis]} decision
        context (deep-merge context basis)
        run (str run-id)
        request (scrub {:messages messages})
        request-text (json/write-str request)
        raw (some-> raw str)
        raw-state (cond (:reply-redacted? decision) :redacted
                        (nil? raw) :missing
                        (> (utf8-size raw) (:blob-bytes limits)) :too-large
                        (reply-needs-redaction? (label provider) raw) :redacted
                        :else :kept)
        reply-redacted? (= :redacted raw-state)
        parsed {:text text :tool-calls (mapv #(select-keys % [:id :name :arguments]) results)}
        safe-parsed (scrub parsed)
        parsed-text (json/write-str safe-parsed)
        [blobs request-ref request-omitted?] (add-blob {} request-text)
        [blobs raw-ref raw-omitted?] (case raw-state
                                       :kept (let [ref (blob-ref raw)] [(assoc blobs ref raw) ref false])
                                       :redacted [blobs "omitted:raw-redacted" false]
                                       :too-large [blobs "omitted:raw" true]
                                       :missing [blobs "omitted:raw" true])
        [blobs parsed-ref parsed-omitted?] (add-blob blobs parsed-text)
        errors (vec (take (:errors limits)
                          (concat (when error [{:path [] :message (str "The reply was rejected before dispatch: " (label error))}])
                                  (mapcat (fn [{:keys [id problems]}]
                                            (for [{:keys [path message]} problems]
                                              {:call (str id) :path (mapv label path) :message (str message)}))
                                          results))))
        safe-errors (scrub errors)
        validation {:status (if (or error (seq errors)) "rejected" "accepted")
                    :errors (mapv #(update % :message clip (:message-chars limits)) safe-errors)}
        observation (merge {:token (or (get-in context [:observation :token]) (decision-id run round))
                            :kind "snapshot"
                            :digest (digest request)
                            :snapshot_ref request-ref}
                           (drop-nils (:observation context)))
        session (drop-nils (merge {:id (or conversation-id run) :show "" :epoch 0 :runtime ""}
                                  (:session context)
                                  {:run run :conversation conversation-id}))
        offline? (true? (:offline session))
        omitted (cond-> [] request-omitted? (conj "request") raw-omitted? (conj "raw")
                        reply-redacted? (conj "raw-redacted") parsed-omitted? (conj "parsed")
                        (and (not offline?) (not error) (< (:commands limits) (bounded-count (inc (:commands limits)) results)))
                        (conj "commands"))
        base (cond-> {:schema schema-id
                      :decision (decision-id run round)
                      :round round
                      :session session
                      :actor (merge {:role "orchestrator" :profile "default"}
                                    (:actor context)
                                    (drop-nils {:backend (label provider) :model (some-> model str)}))
                      :observation observation
                      :request (drop-nils {:digest (digest {:provider (label provider) :model model :messages (:messages request)})
                                           :ref request-ref :tools (tools-digest tools) :chars (count request-text)})
                      :output {:raw raw-ref :parsed parsed-ref :chars (count (str raw))}}
               (:policy context) (assoc :policy (:policy context))
               (:window context) (assoc :window (:window context))
               (not offline?) (assoc :clock (merge {:observed_beat 0.0 :frame 0 :rev 0}
                                                   (select-keys (:clock context) [:observed_beat :frame :rev :decided_beat
                                                                                  :admitted_beat :admitted_frame])
                                                   {:basis (if (integer? (get-in basis [:clock :rev])) "round" "run")
                                                    :latency_ms (drop-nils {:policy (:policy-ms timing) :admit (:admit-ms timing)})}))
               (seq omitted) (assoc :omitted omitted))
        safe-base (scrub base)
        redacted? (or reply-redacted? (:redacted? decision) (not= messages (:messages request))
                      (str/includes? request-text redacted) (not= base safe-base)
                      (not= parsed safe-parsed) (not= errors safe-errors))
        attempt (fn [stage]
                  (let [built (if error [] (vec (take (:commands limits) (map-indexed #(command run stage %1 %2) results))))
                        record (json-data (cond-> (assoc safe-base :validation validation)
                                            (some :arguments-omitted? built) (update :omitted (fnil conj []) "arguments")
                                            (some :receipt-omitted? built) (update :omitted (fnil conj []) "receipts")
                                            (or redacted? (some :redacted? built)) (assoc :redacted true)
                                            (not offline?) (assoc :commands (mapv :entry built))
                                            (and (not offline?) (seq (keep :outcome built)))
                                            (assoc :outcomes (vec (keep :outcome built)))))]
                    {:record record
                     :blobs (into blobs (mapcat :blobs) built)}))
        {:keys [record] :as result} (or (some #(let [r (attempt %)] (when-not (oversize (:record r)) r)) [0 1 2])
                                        (attempt 2))
        problems (validate-record record)]
    (when (seq problems)
      (throw (ex-info "The agent decision does not make a valid bounded record"
                      {:agent-log/error :invalid-record :errors problems})))
    result))

(defn model-context
  "Context for decision-record from a committed show model. extra merges in
  (:runtime, :actor, :policy, :observation and so on). As run!'s
  :decision-basis, #(model-context (:model @(:state rt)) {}) captures each
  round's basis before its request."
  [model extra]
  (deep-merge {:session {:show (str (or (:show-id model) "")) :epoch (or (:epoch model) 0)}
               :clock {:observed_beat (double (get-in model [:transport :beat] 0.0))
                       :frame (long (get model :frame-number 0)) :rev (long (get model :revision 0))}}
              (update extra :session #(merge (select-keys extra [:runtime]) %))))

(defn model-basis
  "The destination show identity, epoch and revision for replay, plus an
  observation :digest or :token when the caller has one."
  ([model] (model-basis model {}))
  ([model observation]
   (merge {:epoch (or (:epoch model) 0) :rev (long (get model :revision 0))}
          (select-keys model [:show-id])
          (select-keys observation [:digest :token]))))

(defn decision-hook
  "An :on-decision function for run! that builds each record on the run's
  thread and hands it to writer with writer/log!, which never blocks.
  context is a map, or a function of the decision returning one. Pass run!
  :decision-basis too, so each round records the basis it was requested on.
  A decision that makes no record, for any reason, is counted by the writer
  as refused, never thrown into the run."
  [writer context]
  (let [log! (requiring-resolve 'tolglow.agent-log.writer/log!)
        refuse! (requiring-resolve 'tolglow.agent-log.writer/refuse!)]
    (fn [decision]
      (try (log! writer (decision-record (if (fn? context) (context decision) context) decision))
           (catch Throwable t
             (refuse! writer (or (ex-data t) {:agent-log/error :failed :message (.getMessage t)})))))))

;; Replay ------------------------------------------------------------------------

(defn- rederived-commands [record raw tools]
  (let [provider (keyword (get-in record [:actor :backend]))
        {:keys [errors] :as reply} (agent/decode-reply provider raw)
        calls (:tools reply)
        definitions (into {} (map (juxt :name identity)) tools)
        run (get-in record [:session :run])]
    {:errors errors
     :text (:text reply)
     :commands (if (some #(or (:error %) (not (and (string? (:id %)) (not (str/blank? (:id %)))))) calls)
                 []
                 (mapv (fn [{:keys [id name input] :as call}]
                         {:command-id (str run "/" id) :op (str name)
                          :valid (empty? (agent/call-problems definitions call))
                          :arguments input
                          :arguments_digest (digest (scrub input))
                          :redacted (needs-redaction? input)})
                       calls))}))

(defn- comparable [commands] (mapv #(select-keys % [:command-id :op :valid :arguments_digest]) commands))

(def ^:private tool-id-conflict-digest (digest {:ok? false :error :tool-id-conflict}))

(defn- tool-id-conflict-receipt? [command]
  ;; The bounded receipt retains this digest even if its other fields spill.
  (= tool-id-conflict-digest (get-in command [:receipt :digest])))

(defn- dispatchable? [{:keys [valid replayed dispatched]}]
  (and valid (not replayed) (not (false? dispatched))))

(defn- restore-legacy-disposition [{:keys [dispatched] :as command}]
  (cond-> command
    (and (nil? dispatched) (dispatchable? command) (tool-id-conflict-receipt? command))
    (assoc :dispatched false)))

(defn- consistent-disposition? [{:keys [valid replayed dispatched] :as command}]
  (case dispatched
    true (and valid (not replayed))
    false (or (not valid) replayed (tool-id-conflict-receipt? command))
    true))

(defn- refuse [code message & [data]]
  (merge {:ok? false :code code :message message} data))

(defn replay-decision
  "Reproduce record's commands without a model. options: :blob (ref to text,
  e.g. writer/blob-loader), :tools (the declarations, default
  agent/default-tools) and :basis {:show-id :epoch :rev :digest :token} of the
  destination; :epoch and :rev are required. model-basis includes :show-id.
  Explicit legacy bases may omit it. Refuses, in this order: an invalid
  record (:invalid-record), an offline record (:offline), another show
  (:show-mismatch) or epoch (:epoch-mismatch), a basis without a revision or a record whose
  clock is the run's rather than the round's (:basis-missing), a revision,
  observation digest or token that differs (:basis-mismatch), other tool
  declarations (:tools-mismatch), a reply left out because it needed redaction
  (:redacted-reply), a reply that was left out, missing or altered
  (:missing-reply), an undecodable reply (:reply-unreadable), commands that
  differ from the logged ones (:commands-differ), and any command to be sent
  whose arguments were redacted (:redacted-arguments), because a replay must
  never write [REDACTED] into a show. Otherwise {:ok? true :commands :text}."
  [record {:keys [blob tools basis] :or {tools agent/default-tools}}]
  (let [record (json-data record)
        problems (validate-record record)
        show (get-in record [:session :show])
        epoch (get-in record [:session :epoch])
        recorded {:rev (get-in record [:clock :rev]) :digest (get-in record [:observation :digest])
                  :token (get-in record [:observation :token])}
        compared (filter #(contains? basis %) [:rev :digest :token])
        differing (vec (filter #(not= (get basis %) (get recorded %)) compared))
        omitted (set (:omitted record))
        raw-ref (get-in record [:output :raw])
        raw (when (and blob (not (omitted "raw")) (not (omitted "raw-redacted")))
              (try (blob raw-ref) (catch Exception _ nil)))]
    (cond
      (seq problems) (refuse :invalid-record "The record is not a valid tolglow-agent-log/1 record" {:errors problems})
      (true? (get-in record [:session :offline])) (refuse :offline "An offline record has no commands to replay")
      (and (contains? basis :show-id) (not= show (str (or (:show-id basis) ""))))
      (refuse :show-mismatch "The record belongs to a different show" {:expected show :actual (:show-id basis)})
      (not= epoch (:epoch basis))
      (refuse :epoch-mismatch (str "The record belongs to show epoch " epoch ", not " (pr-str (:epoch basis))))
      (not (integer? (:rev basis))) (refuse :basis-missing "The basis needs the show revision to compare")
      (not= "round" (get-in record [:clock :basis]))
      (refuse :basis-missing "The record's clock was taken before the run, not before this round's request")
      (seq differing)
      (refuse :basis-mismatch (str "The show is not on the record's basis: " (str/join ", " (map name differing)) " differ")
              {:expected (select-keys recorded differing) :actual (select-keys basis differing)})
      (not= (tools-digest tools) (get-in record [:request :tools]))
      (refuse :tools-mismatch "The tool declarations differ from those the decision was made with")
      (omitted "raw-redacted")
      (refuse :redacted-reply "The reply needed redaction and was not kept; a replay never asks a model")
      (not (and (string? raw) (<= (utf8-size raw) (:blob-bytes limits)) (= raw-ref (blob-ref raw))))
      (refuse :missing-reply "The logged reply is missing, altered or incomplete; a replay never asks a model")
      :else
      (let [{:keys [errors commands text]} (try (rederived-commands record raw tools)
                                                (catch Exception e {:errors [{:message (.getMessage e)}]}))
            logged (mapv restore-legacy-disposition (:commands record))
            with-disposition (mapv #(merge %1 (select-keys %2 [:dispatched :replayed])) commands logged)
            redacted-ids (into [] (comp (filter dispatchable?) (filter :redacted) (map :command-id) (distinct))
                               (concat logged with-disposition))]
        (cond
          (seq errors) (refuse :reply-unreadable "The logged reply does not decode" {:errors errors})
          (not= (comparable commands) (comparable logged))
          (refuse :commands-differ "The logged reply no longer yields the logged commands"
                  {:expected (comparable logged) :actual (comparable commands)})
          (not-every? consistent-disposition? logged)
          (refuse :commands-differ "A logged dispatch disposition conflicts with its validation or receipt")
          (seq redacted-ids)
          (refuse :redacted-arguments "Commands with redacted arguments cannot be re-applied" {:command-ids redacted-ids})
          :else {:ok? true :text text :commands (mapv #(dissoc % :redacted) with-disposition)})))))

(def ^:private guarded-tools
  "Tools that reach the owner as :command messages, where Afterglow's control
  model refuses a command whose :expected-revision is not the current one."
  #{"launch_cue" "stop_instance" "set_parameter" "knob_candidate" "schedule_events" "cancel_scheduled" "run_action"})

(def ^:private read-only-tools #{"inspect_show" "inspect_schedule" "inspect_lighting" "inspect_connections" "preview_look"})

(defn- tool-class [op]
  (cond (guarded-tools op) :guarded (read-only-tools op) :read-only :else :unguarded))

(defn- stale-receipt?
  "True when receipt shows the show moved off expected: the owner refused
  the revision, or a receipt that does not commit reports another revision."
  [class expected receipt]
  (let [revision (receipt-revision receipt)]
    (or (= :stale-revision (when (map? receipt) (keyword (:code receipt))))
        (and revision (integer? expected)
             (case class
               :guarded (and (rejected? receipt) (not= revision expected))
               :read-only (not= revision expected)
               :unguarded false)))))

(defn- next-expected
  "The revision the next guarded command expects after receipt. A read-only
  tool carries it unchanged; a refused command leaves it; an accepted
  command moves it to its receipt's revision, or to unknown without one."
  [class expected receipt]
  (let [revision (receipt-revision receipt)]
    (case class
      :read-only expected
      :guarded (cond (nil? revision) nil (rejected? receipt) expected :else revision)
      :unguarded revision)))

(defn- recorded-receipts
  "Verify the receipt projections in dispatch order before the first write."
  [commands load-blob]
  (reduce (fn [verified {:keys [command-id logged-receipt]}]
            (if-let [ref (:ref logged-receipt)]
              (let [projection (try
                                 (when (and (string? ref) (re-matches #"blob:sha256:[0-9a-f]{64}" ref))
                                   (let [text (load-blob ref)]
                                     (when (and (string? text) (<= (utf8-size text) (:blob-bytes limits))
                                                (= ref (blob-ref text)))
                                       (json/read-str text :key-fn keyword))))
                                 (catch Exception _ nil))
                    summary-keys [:status :code :digest]]
                (if (and (map? projection) (= (select-keys logged-receipt summary-keys)
                                              (select-keys projection summary-keys)))
                  (conj verified projection)
                  (reduced (refuse :invalid-receipt-blob "A recorded receipt blob could not be verified"
                                   {:command-id command-id}))))
              (conj verified logged-receipt)))
          [] commands))

(defn replay!
  "Re-apply record's decision through dispatch! [tool arguments metadata]
  (show/dispatch-tool! on a runtime) after replay-decision passes. Each valid
  command that the live round dispatched is sent again with its logged
  command ID, run, conversation and :expected-epoch. The destination
  :show-id is carried when the basis supplies it.

  The revision is guarded from the basis on. A tool the owner applies as a
  :command also carries :expected-revision, which the owner checks
  atomically. Read-only tools carry the expected revision unchanged, a
  refused command leaves it, and an accepted one moves it to its receipt's
  revision. Replay stops with :stale-revision when the owner refuses the
  revision or a receipt reports another one, and with :revision-unknown
  when a mutating command leaves no revision and commands remain.

  Mutating tools the owner cannot guard (publish_effect, put_cue,
  configure_auto, configure_connections, scene, budget and autopilot
  settings) are refused before anything is sent (:unguarded-tools) unless
  options has :allow-unguarded? true; then they are sent without an atomic
  revision check.

  Spilled receipt projections must pass content and format checks before
  anything is sent; otherwise replay returns :invalid-receipt-blob.
  Returns a refusal or {:ok? true :commands :receipts :receipts-match?},
  comparing the bounded receipts with the recorded projections."
  [record options dispatch!]
  (let [checked (replay-decision record options)]
    (if-not (:ok? checked)
      checked
      (let [record (json-data record)
            {:keys [run conversation epoch]} (:session record)
            show-id (get-in options [:basis :show-id])
            sent (filterv dispatchable?
                          (map #(assoc %1 :logged-receipt (:receipt %2)) (:commands checked) (:commands record)))
            unguarded (filterv #(= :unguarded (tool-class (:op %))) sent)
            unguarded? (and (seq unguarded) (not (true? (:allow-unguarded? options))))
            verified (when-not unguarded? (recorded-receipts sent (:blob options)))]
        (cond
          unguarded?
          (refuse :unguarded-tools "These tools cannot be guarded by the show revision; pass :allow-unguarded? to send them"
                  {:command-ids (mapv :command-id unguarded)})
          (map? verified) verified
          :else
          (let [{:keys [receipts stop]}
                (loop [remaining sent expected (get-in options [:basis :rev]) receipts []]
                  (if-let [{:keys [command-id op arguments]} (first remaining)]
                    (let [class (tool-class op)
                          receipt (dispatch! op arguments
                                             (cond-> {:run-id run :round (:round record) :command-id command-id
                                                      :tool-call-id (subs command-id (inc (count run)))
                                                      :expected-epoch epoch :epoch epoch}
                                               (and (= :guarded class) (integer? expected)) (assoc :expected-revision expected)
                                               (some? show-id) (assoc :show-id show-id)
                                               conversation (assoc :conversation-id conversation)))
                          receipts (conj receipts receipt)
                          expected' (next-expected class expected receipt)]
                      (cond
                        (stale-receipt? class expected receipt) {:receipts receipts :stop :stale-revision}
                        (and (nil? expected') (next remaining)) {:receipts receipts :stop :revision-unknown}
                        :else (recur (next remaining) expected' receipts)))
                    {:receipts receipts}))
                strip #(dissoc % :digest)]
            (case stop
              :stale-revision (refuse :stale-revision "The show revision moved during the replay; the rest was not sent"
                                      {:receipts receipts})
              :revision-unknown (refuse :revision-unknown "A command left no show revision to guard the rest by; the rest was not sent"
                                        {:receipts receipts})
              (assoc checked :receipts receipts
                     :receipts-match? (= (mapv strip verified)
                                         (mapv (comp strip json-data :value bounded-receipt) receipts))))))))))

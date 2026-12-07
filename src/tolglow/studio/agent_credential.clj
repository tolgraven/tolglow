(ns tolglow.studio.agent-credential
  "The listener's HTTP agent credential (#903) as owned, revocable state (#930).

  The token is read once when the listener starts and never leaves this
  namespace. Studio and the REPL read the same `status`: whether a credential
  is configured, whether it was revoked, and the HTTP agent sessions that
  called the agent tool route with it. `revoke!` takes effect for the next
  request without a restart; a call already admitted finishes. A revoked
  credential stays revoked for the life of the listener. Restart the listener
  with a new environment value to bind agents again."
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]))

(def ^:private session-limit
  "Sessions kept in the status, most recent first. Older ones drop off."
  64)

(defn- equal-text? [^String a ^String b]
  (MessageDigest/isEqual (.getBytes a StandardCharsets/UTF_8) (.getBytes b StandardCharsets/UTF_8)))

(deftype Secret [value]
  Object
  (toString [_] "#<agent token>"))

(defmethod print-method Secret [_ ^java.io.Writer w] (.write w "#<agent token>"))

(defn create
  "A credential for `token`, or an unconfigured one for nil. `now-ms` reads the
  wall clock for the status timestamps. The token prints as #<agent token>, so
  a listener map or module value printed at the REPL never shows it."
  ([token] (create token {}))
  ([token {:keys [now-ms] :or {now-ms #(System/currentTimeMillis)}}]
   {::token (when (some? token) (->Secret token)) ::now-ms now-ms
    ::state (atom {:revoked-at-ms nil :sessions {}})}))

(defn token
  "The token itself, for the listener's admission check only."
  [credential]
  (some-> ^Secret (::token credential) .value))

(defn configured? [credential] (string? (token credential)))

(defn revoked? [credential] (some? (:revoked-at-ms @(::state credential))))

(defn presented?
  "Whether `header` is a Bearer header carrying this credential, revoked or
  not. A revoked token is still recognised so the listener can say so instead
  of asking for an operator sign-in."
  [credential header]
  (let [secret (token credential)]
    (boolean
     (and (string? secret) (string? header) (< (count header) 8192)
          (let [[scheme param] (.split ^String header " " 2)]
            (and param (.equalsIgnoreCase "bearer" scheme) (equal-text? secret param)))))))

(defn admits?
  "Whether `header` presents this credential and it has not been revoked."
  [credential header]
  (and (presented? credential header) (not (revoked? credential))))

(defn record-call!
  "Note one agent tool call by `session` (the listener-assigned session ID)."
  [credential session]
  (let [now ((::now-ms credential))]
    (swap! (::state credential)
           (fn [{:keys [sessions] :as s}]
             (let [sessions (update sessions session
                                    (fn [entry] {:calls (inc (:calls entry 0)) :first-ms (:first-ms entry now) :last-ms now}))]
               ;; Evict the least recent other session; the caller always stays.
               (assoc s :sessions
                      (if (<= (count sessions) session-limit) sessions
                          (dissoc sessions (key (apply min-key (comp :last-ms val) (dissoc sessions session)))))))))
    nil))

(defn status
  "The credential as Studio and the REPL show it. Never contains the token.

    {:configured? true :revoked? false :revoked-at-ms nil
     :sessions [{:session-id \"http-agent/claude\" :calls 3 :first-ms … :last-ms …}]}"
  [credential]
  (let [{:keys [revoked-at-ms sessions]} @(::state credential)]
    {:configured? (configured? credential)
     :revoked? (some? revoked-at-ms)
     :revoked-at-ms revoked-at-ms
     :sessions (->> sessions
                    (map (fn [[session-id entry]] (assoc entry :session-id session-id)))
                    (sort-by (juxt (comp - :last-ms) :session-id))
                    vec)}))

(defn revoke!
  "Refuse this credential from the next request on. Idempotent: the first
  revocation time is kept. Returns the status. Revoking an unconfigured
  credential changes nothing."
  [credential]
  (when (configured? credential)
    (let [now ((::now-ms credential))]
      (swap! (::state credential) update :revoked-at-ms #(or % now))))
  (status credential))

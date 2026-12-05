(ns tolglow.agent-launch-budget
  "Operator configuration for scheduled agent launches per beat.")

(def settings-scope :agent-launch-budget)

(def ^:private default-limit 8)

(def ^:private max-wire-integer 9007199254740991)

(defn setting-value
  "The configured setting including the explicit :unlimited value."
  [model]
  (get-in model [:settings settings-scope :launches-per-beat] default-limit))

(defn configured-limit
  "The configured count or nil for unlimited. Older shows use the default."
  [model]
  (let [limit (setting-value model)]
    (when-not (= :unlimited limit) limit)))

(defn valid-limit? [limit]
  (or (= :unlimited limit) (and (integer? limit) (<= 0 limit max-wire-integer))))

(defn validate-settings!
  "Validate portable operator settings and return them. Zero allows no launches."
  [settings]
  (let [limit (:launches-per-beat settings default-limit)]
    (when-not (and (map? settings)
                   (every? #{:launches-per-beat} (keys settings))
                   (valid-limit? limit))
      (throw (ex-info "Agent launch budget requires :launches-per-beat from 0 to 9007199254740991 or :unlimited"
                      {:code :invalid-agent-launch-budget :settings settings}))))
  settings)

(ns tolglow.studio.agent-limit-form
  "Drafts for operator limits, confirmed against the installed show projection."
  (:require [tolglow.studio.projection :as projection]))

(def view-path [:server-projection :view])

(def conflict "The configured limit changed. Edit your value again or use the configured limit.")

(defn paths [{:keys [limit-path form-key]}]
  [limit-path (conj view-path :runtime-id) (conj view-path :show-id) (conj view-path :epoch)
   [form-key] [:connection :connected?] [:awaiting-full?]])

(defn owner [db] (projection/identity-of (get-in db view-path)))

(defn configured [db {:keys [limit-path]}] (get-in db limit-path))

(defn editable? [db setting]
  (and (some? (configured db setting)) (get-in db [:connection :connected?]) (not (:awaiting-full? db))))

(defn draft [db {:keys [form-key]}]
  (let [edit (get db form-key)]
    (when (= (:owner edit) (owner db)) edit)))

(defn parse-limit [text]
  (when (and (string? text) (re-matches #"[0-9]+" text))
    (let [limit (js/Number text)]
      (when (js/Number.isSafeInteger limit) limit))))

(defn busy? [pending] (and pending (not (:uncertain? pending))))

(defn edit [db {:keys [form-key] :as setting} identity baseline fields]
  (if (and (= identity (owner db)) (editable? db setting) (not (busy? (:pending (draft db setting)))))
    (assoc db form-key (assoc fields :owner identity :baseline baseline))
    db))

(defn reset-draft [db {:keys [form-key] :as setting} identity]
  (if (and (= identity (owner db)) (not (busy? (:pending (draft db setting)))))
    (dissoc db form-key)
    db))

(defn settle [db {:keys [form-key] :as setting}]
  (if-let [{:keys [pending] :as edit} (get db form-key)]
    (let [{:keys [value submitted-revision accepted-revision uncertain?]} pending
          revision (get-in db (conj view-path :revision))
          applied? (= value (configured db setting))]
      (cond
        (not= (:owner edit) (owner db)) (dissoc db form-key)
        (and accepted-revision (<= accepted-revision revision))
        (if applied? (dissoc db form-key) (assoc db form-key (-> edit (dissoc :pending) (assoc :error conflict))))
        (and uncertain? (< submitted-revision revision) applied?) (dissoc db form-key)
        :else db))
    db))

(defn begin-save [db {:keys [form-key] :as setting} identity value invalid-message]
  (let [{:keys [baseline pending] :as edit} (draft db setting)
        current (configured db setting)]
    (when (and edit (= identity (owner db)) (editable? db setting) (not (busy? pending)))
      (cond
        (= value current) {:db (dissoc db form-key)}
        (not= baseline current) {:db (assoc-in db [form-key :error] conflict)}
        (nil? value) {:db (assoc-in db [form-key :error] invalid-message)}
        :else
        (let [id (str (random-uuid))
              pending {:id id :value value :submitted-revision (get-in db (conj view-path :revision))}]
          {:db (assoc db form-key (-> edit (dissoc :error) (assoc :pending pending))) :id id})))))

(defn- matches? [db setting identity id]
  (and (some? id) (= identity (owner db)) (= id (get-in (draft db setting) [:pending :id]))))

(defn- mark-uncertain [db {:keys [form-key] :as setting}]
  (settle (assoc-in db [form-key :pending :uncertain?] true) setting))

(defn- reject [db {:keys [form-key]} message]
  (update db form-key #(-> % (dissoc :pending) (assoc :error message))))

(defn received [db {:keys [form-key] :as setting} identity id {:keys [status revision message]} fallback]
  (if (matches? db setting identity id)
    (case status
      :accepted (if (integer? revision)
                  (settle (assoc-in db [form-key :pending :accepted-revision] revision) setting)
                  (mark-uncertain db setting))
      :rejected (reject db setting (or message fallback))
      (mark-uncertain db setting))
    db))

(defn uncertain [db setting identity id]
  (if (matches? db setting identity id) (mark-uncertain db setting) db))

(defn failed [db setting identity id message]
  (if (matches? db setting identity id) (reject db setting message) db))

(ns tolglow.studio.audio-lfo-drafts
  "Audio LFO edits follow the show projection that owns them."
  (:require [tolglow.studio.projection :as projection]))

(def path [:ui :audio-lfo :forms])

(def link-path [:ui :audio-lfo :knob-forms])

(defn owner [db] (projection/identity-of (get-in db [:server-projection :view])))

(defn connected? [db]
  (and (get-in db [:connection :connected?]) (not (:awaiting-full? db))))

(defn current? [db identity id]
  (and (= identity (owner db))
       (some #(= id (:id %)) (get-in db [:server-projection :view :audio-lfos]))))

(defn pending? [{:keys [pending]}]
  (and pending (not (:uncertain? pending))))

(defn settle [db]
  (let [db (if-let [links (not-empty (get-in db link-path))]
             (let [current (into {} (filter (fn [[id form]] (current? db (:owner form) id))) links)]
               (if (= links current) db (assoc-in db link-path current)))
             db)]
    (if-let [forms (not-empty (get-in db path))]
      (let [{:keys [audio-lfos revision] :as view} (get-in db [:server-projection :view])
            identity (projection/identity-of view)
            ids (into #{} (map :id) audio-lfos)
            settled (into {}
                          (keep (fn [[id {:keys [owner edits pending] :as form}]]
                                  (when (and (= identity owner) (contains? ids id))
                                    (let [{:keys [accepted-revision edited-after]} pending
                                          current (if (and (integer? accepted-revision) (>= revision accepted-revision))
                                                    (-> form (dissoc :pending) (assoc :edits (select-keys edits edited-after)))
                                                    form)]
                                      (when (or (seq (:edits current)) (:pending current) (:error current))
                                        [id current]))))) forms)]
        (if (= forms settled) db (assoc-in db path settled)))
      db)))

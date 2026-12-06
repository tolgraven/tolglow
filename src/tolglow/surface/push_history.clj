(ns tolglow.surface.push-history
  "Shared Undo and unambiguous Redo for the Push surface button adapters."
  (:require [tolglow.operator-history :as history]
            [tolglow.surface.push :as push]
            [tolglow.surface.push-staging :as staging]))

(def ^:private notice-ms 1500)

(defn- travel [model redo?]
  (let [{:keys [current-id position nodes]} (history/project nil model)
        candidates (filterv #(= current-id (:parent-id %)) nodes)
        current (some #(when (= current-id (:id %)) %) nodes)
        target (if redo? (first candidates) current)
        scope (assoc (select-keys model [:show-id :epoch])
                     :expected-cursor current-id :expected-history-position position)]
    (cond
      (and redo? (> (count candidates) 1)) {:notice "Choose a redo branch in Studio"}
      (or (nil? target) (:target-unavailable-reason target)) nil
      (and redo? (some? current-id))
      {:command (assoc scope :op :history/redo :node-id (:id target))}
      (and (not redo?) (some? (:parent-id current)))
      {:command (assoc scope :op :history/undo)})))

(defn- available? [state model]
  (and (staging/cue-surface? state) (not (staging/owns-history? state model))))

(defn- handle-input [input translate shared-button? state event model envelope]
  (let [{:keys [down? redo? ready?]} (translate state event)]
    (cond
      (nil? down?) (input state event model envelope)
      (::held? state) {:state (cond-> state (not down?) (dissoc ::held?))}
      (and shared-button? (staging/owns-history? state model)) (input state event model envelope)
      (or (not down?) (false? ready?)) (input state event model envelope)
      :else
      (let [{:keys [command notice]} (when (available? state model) (travel model redo?))]
        (cond-> {:state (-> state (dissoc ::notice) (assoc ::held? true))}
          command (assoc :commands [command])
          notice (assoc-in [:state ::notice] {:message notice :until (+ (:time-ms envelope) notice-ms)}))))))

(defn- navigation-feedback [underlying button-led state model envelope]
  (let [base (or (when underlying (underlying state model envelope)) {:state state})
        local (:state base state)
        view (or (:display base) (::base-display local))
        {:keys [until message]} (::notice local)
        notice (when (and until (< (:time-ms envelope) until) (available? local model)) message)
        lit? (some? notice)
        old-lit? (boolean (::lit? state))
        local (cond-> (assoc local ::lit? lit? ::base-display view)
                (not notice) (dissoc ::notice))]
    (cond-> (assoc base :state local)
      (not= lit? old-lit?) (update :midi (fnil conj []) (button-led lit?))
      (and view notice (or (:display base) (not old-lit?))) (assoc :display (assoc view :title notice))
      (and view old-lit? (not lit?)) (assoc :display view))))

(defn with-navigation
  "Own a translated Undo button. A staged mapping can reuse that address
  while keeping its own press and lift. A fork asks the operator to choose in Studio."
  [{:keys [input feedback stop reset-model stale-input] :as profile} translate button-led shared-button?]
  (let [reset #(dissoc % ::held? ::notice ::lit? ::base-display)]
    (-> profile
        (assoc :input (partial handle-input input translate shared-button?)
               :feedback (partial navigation-feedback feedback button-led)
               :fence-captured-commands? true
               :unique-command-prefix? true
               :reset-model (fn [state]
                              (let [next (if reset-model (reset-model state) state)]
                                (merge (reset next) (select-keys state [::held? ::lit?]))))
               :stale-input (fn [state event envelope]
                              (let [next (if stale-input (stale-input state event envelope) state)]
                                (cond-> next (false? (:down? (translate state event))) (dissoc ::held?))))
               :stop (push/guarded-stop
                      stop
                      (fn [state result disconnected?]
                        (cond-> (update result :state reset)
                          (and (::lit? state) (not disconnected?))
                          (update :midi (fnil conj []) (button-led false))))
                      reset)))))

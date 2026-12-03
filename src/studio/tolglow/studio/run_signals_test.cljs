(ns tolglow.studio.run-signals-test
  (:require [cljs.test :refer-macros [deftest is]]
            [re-frame.db :as db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.run-signals :as signals]))

(def show-identity {:runtime-id "run-signal-test" :epoch 4})

(def base {:show show-identity :connection {:connected? true}})

(defn- transition [state event]
  (let [previous @db/app-db]
    (try
      (reset! db/app-db state)
      (:effects (interceptor/execute event (remove #(= :do-fx (:id %))
                                                   (registrar/get-handler :event (first event)))))
      (finally (reset! db/app-db previous)))))

(defn- update-capture [db capture]
  (transition db [::signals/capture {:value {:identity show-identity :capture capture}}]))

(defn- recordings-revision [state]
  (let [previous @db/app-db
        handler (registrar/get-handler :sub ::signals/recordings-revision)]
    (try
      (reset! db/app-db state)
      @(handler db/app-db [::signals/recordings-revision])
      (finally (reset! db/app-db previous)))))

(deftest a-save-changes-the-recordings-revision-without-requesting-the-list
  (let [saving {:id "first-recording" :phase :saving}
        saved (assoc saving :phase :saved)
        saving-state (update-capture base saving)
        first-save (update-capture (:db saving-state) saved)
        repeated (update-capture (:db first-save) (assoc saved :frames-dropped 1))
        rearmed (update-capture (:db repeated) {:id "next-recording" :phase :armed})
        next-save (update-capture (:db rearmed) (assoc saved :id "next-recording"))
        different-epoch (assoc-in (:db next-save) [:show :epoch] 5)
        stale (update-capture different-epoch saved)]
    (is (= {:identity show-identity} (recordings-revision (:db saving-state))))
    (is (= saved (get-in first-save [:db :run-signals :capture])))
    (is (nil? (:studio/http first-save)))
    (is (= {:identity show-identity :last-saved-id "first-recording"} (recordings-revision (:db first-save))))
    (is (= (recordings-revision (:db first-save))
           (recordings-revision (:db repeated))
           (recordings-revision (:db rearmed))))
    (is (= "next-recording" (:last-saved-id (recordings-revision (:db next-save)))))
    (is (= {:identity (assoc show-identity :epoch 5)} (recordings-revision different-epoch)))
    (is (nil? (recordings-revision (assoc-in (:db next-save) [:connection :connected?] false))))
    (is (nil? (:db stale)))))

(deftest a-new-recordings-request-supersedes-a-pending-list
  (let [before (transition base [::signals/request :recordings nil])
        saved (transition (:db before) [::signals/request :recordings nil])
        record {:id "recording" :attached-to {:take-id "show.3"}}
        receive (fn [model request reply]
                  (transition model (conj (get-in request [:studio/http :on-success]) reply)))
        stale-first (receive (:db saved) before {:recordings []})
        current (receive (:db stale-first) saved {:recordings [record]})
        stale-last (receive (:db current) before {:recordings []})]
    (is (not= (get-in before [:studio/http :on-success]) (get-in saved [:studio/http :on-success])))
    (is (= (:db saved) (:db stale-first)))
    (is (= [record] (get-in current [:db :run-signals :recordings])))
    (is (= (:db current) (:db stale-last)))))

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

(defn- update-capture [db capture inspect?]
  (transition db [::signals/capture {:value {:identity show-identity :capture capture}} inspect?]))

(deftest an-open-recordings-inspector-refreshes-once-when-a-capture-is-saved
  (let [saving {:id "first-recording" :phase :saving}
        saved (assoc saving :phase :saved)
        saving-state (update-capture base saving true)
        open (update-capture (:db saving-state) saved true)
        repeated (update-capture (:db open) (assoc saved :frames-dropped 1) true)
        next-save (update-capture (:db repeated) (assoc saved :id "next-recording") true)
        closed (update-capture (:db saving-state) saved false)
        opened-later (update-capture (:db closed) saved true)
        different-epoch (assoc-in base [:show :epoch] 5)
        stale (update-capture different-epoch saved true)]
    (is (nil? (:studio/http saving-state)))
    (is (= saved (get-in open [:db :run-signals :capture])))
    (is (= "/api/run-signals/recordings" (get-in open [:studio/http :path])))
    (is (nil? (get-in open [:studio/http :body])))
    (is (nil? (:studio/http repeated)))
    (is (= "/api/run-signals/recordings" (get-in next-save [:studio/http :path])))
    (is (nil? (:studio/http closed)))
    (is (nil? (:studio/http opened-later)))
    (is (nil? (:studio/http stale)))
    (is (nil? (:db stale)))))

(deftest the-save-refresh-supersedes-a-pending-pre-save-list
  (let [before (transition base [::signals/request :recordings nil])
        saved (update-capture (:db before) {:id "recording" :phase :saved} true)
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

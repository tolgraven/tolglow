(ns tolglow.controllers.content-browser-registration-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.controllers.content-browser-display :as catalog]
            [tolglow.show :as show]))

(def ^:private controls
  {:toggle {:channel 0 :controller 56}
   [:select 0] {:channel 0 :controller 20}
   [:checkpoint :named] {:channel 0 :controller 102}
   :confirm {:channel 0 :controller 104}})

(defn- catalog-session [runtime device submissions]
  (let [receive (atom nil)
        projection-hooks (atom nil)
        confirmation {:token :expected}
        source {:source-kind :named :handle :checkpoint/named :revision 2}
        receipt (promise)
        {:keys [midi display]}
        (catalog/transports
          {:controls controls
           :midi {:open! #(reset! receive %) :close! (fn [_])}
           :display! (fn [hooks]
                       (reset! projection-hooks hooks)
                       {:open! (constantly :display) :close! (fn [_])})
           :project! (fn [_] {:kind :show :page 0 :items [{:name "Saved" :selection {:key [:show :saved]}}]})
           :preview! (fn [request]
                       (if (:source request) {:confirmation confirmation}
                           {:entry {:name "Saved" :sources {:named source}}}))
           :restore-registered? #(show/device-restore-registered? runtime device)
           :confirm! (fn [confirmed _]
                       (swap! submissions conj [(:lease device) confirmed])
                       {:status :submitted :receipt receipt})})
        midi-handle ((:open! midi) (fn [_]))
        display-handle ((:open! display))
        frame! (fn []
                 (let [{:keys [pre-project! presented!]} @projection-hooks
                       frame (pre-project! {:display-mode :parameters})]
                   (presented! frame)
                   (get-in frame [:saved-show-catalog :checkpoint :status])))
        press! (fn [cc]
                 (@receive [0xb0 cc 127])
                 (@receive [0xb0 cc 0])
                 (frame!))]
    {:frame! frame! :press! press! :receipt receipt
     :close! (fn [] ((:close! display) display-handle) ((:close! midi) midi-handle))}))

(defn- confirm! [press!]
  (doseq [cc [56 20 102]] (press! cc))
  (press! 104))

(deftest presented-confirmation-waits-for-its-specific-owner-registration
  (let [runtime {:devices (atom {})}
        id "captured"
        lease (Object.)
        next-lease (Object.)
        submissions (atom [])
        {:keys [press! frame! close! receipt]} (catalog-session runtime {:session-id id :lease lease} submissions)]
    (try
      (is (= :pending (confirm! press!)))
      (is (= :pending (frame!)) "the display worker keeps presenting while the owner opens the device")
      (is (empty? @submissions))
      (testing "another opening with the same ID does not release this request"
        (swap! (:devices runtime) assoc id {::show/restore-lease next-lease})
        (is (= :pending (frame!)))
        (is (empty? @submissions)))
      (testing "the exact lease releases the already presented request once"
        (swap! (:devices runtime) assoc id {::show/restore-lease lease})
        (is (= :pending (frame!)))
        (is (= :pending (frame!)))
        (is (= [[lease {:token :expected}]] @submissions))
        (deliver receipt {:status :rejected :reason :stale-save-source})
        (is (= :changed (frame!)) "the owner's receipt still decides the outcome"))
      (finally (close!)))))

(deftest closing-an-unregistered-session-discards-its-pending-confirmation
  (let [runtime {:devices (atom {})}
        id "captured"
        lease (Object.)
        next-lease (Object.)
        submissions (atom [])
        opening (catalog-session runtime {:session-id id :lease lease} submissions)]
    (try
      (is (= :pending (confirm! (:press! opening))))
      (finally ((:close! opening))))
    (swap! (:devices runtime) assoc id {::show/restore-lease next-lease})
    (let [replacement (catalog-session runtime {:session-id id :lease next-lease} submissions)]
      (try
        (is (nil? ((:frame! opening))))
        (is (nil? ((:frame! replacement))))
        (is (empty? @submissions))
        (is (= :pending (confirm! (:press! replacement))))
        (is (= :pending ((:frame! replacement))))
        (is (= [[next-lease {:token :expected}]] @submissions))
        (finally ((:close! replacement)))))))

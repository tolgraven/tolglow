(ns tolglow.studio.device-retirement-test
  (:require [cljs.test :refer-macros [deftest is]]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as db]
            [reagent.core :as r]
            [tolglow.studio.device-retirement :as retirement]
            [tolglow.studio.events]
            [tolglow.studio.projection :as projection]))

;; The status as the state stream installs it: show/snapshot's map through
;; Studio's presentation, so keywords read as strings and sets as vectors.
(def status
  (projection/presentation
   {:pending 1 :retired 3 :failed 0 :reopen-failed 0 :abandoned 0 :late 0 :refused 1
    :closing #{"direct-push"}
    :last-error {:stage :reopen :message "Display process exited" :class "clojure.lang.ExceptionInfo"}
    :last-refusal {:session-id "direct-push" :code :device/closing :message "Previous device session is still closing"}}))

(defn- html [db-value]
  (reset! db/app-db db-value)
  (renderToStaticMarkup (r/as-element [retirement/panel])))

(deftest closing-ids-are-listed-sorted
  (is (= ["a-push" "b-midi"] (retirement/closing-ids {:closing ["b-midi" "a-push"]})))
  (is (= [] (retirement/closing-ids nil))))

(deftest a-refusal-reads-as-the-repl-prints-it
  (is (= {:message "Previous device session is still closing" :code "device/closing" :session-id "direct-push"}
         (retirement/refusal (:last-refusal status))))
  (is (= ":device/closing" (retirement/code-text "device/closing")))
  (is (= ":device/closing" (retirement/code-text :device/closing))))

(deftest the-panel-shows-counts-closing-ids-errors-and-the-last-refusal
  (let [page (html {:show {:runtime-id "server-a" :status {:device-retirement status}}})]
    (is (re-find #"1 still closing" page))
    (is (re-find #"Closed</dt><dd>3" page))
    (is (re-find #"retirement-id\">direct-push" page))
    (is (re-find #"Last reopen failed: Display process exited" page))
    (is (re-find #"Last refused connect" page))
    (is (re-find #"Previous device session is still closing" page))
    (is (re-find #":device/closing" page))
    (is (not (re-find #"<button" page)) "Read-only: Studio does not open devices")))

(deftest a-closing-session-the-retired-list-shows-is-listed-once
  (let [page (html {:show {:runtime-id "server-a"
                           :status {:device-retirement (dissoc status :last-refusal)
                                    :device-reconnect {:sessions [{:session-id "direct-push" :kind "push-2" :state "closing"}]}}}})]
    (is (re-find #"1 still closing" page) "the chip still counts it")
    (is (= 1 (count (re-seq #"retirement-id\">direct-push" page))))
    (is (re-find #":push-2" page) "listed with its kind")))

(deftest a-session-restoring-while-it-closes-keeps-its-closing-row
  (let [page (html {:show {:runtime-id "server-a"
                           :status {:device-retirement (dissoc status :last-refusal)
                                    :device-reconnect {:sessions [{:session-id "direct-push" :kind "push-2" :state "restoring"}]}}}})]
    (is (re-find #"Reopening after restore" page))
    (is (re-find #"retirement-state\">Closing" page) "it still holds its port")))

(deftest a-cleared-refusal-and-closed-sessions-leave-the-panel-quiet
  (let [page (html {:show {:status {:device-retirement (-> status (assoc :closing [] :pending 0)
                                                           (dissoc :last-refusal :last-error))}}})]
    (is (re-find #"None closing" page))
    (is (not (re-find #"retirement-session" page)))
    (is (not (re-find #"Last refused" page)))))

(deftest a-lost-midi-lease-is-counted-and-named
  (let [page (html {:show {:status {:device-retirement
                                    (projection/presentation
                                     {:pending 0 :retired 1 :lease-lost 1 :closing #{}
                                      :last-lease-loss {:session-id "xt-ext" :reason :midi/endpoint-removed}})}}})]
    (is (re-find #"MIDI lease lost</dt><dd>1" page))
    (is (re-find #"Last MIDI lease lost" page))
    (is (re-find #":midi/endpoint-removed" page))
    (is (re-find #"retirement-id\">xt-ext" page))))

(deftest retired-midi-controllers-offer-reconnect-and-others-point-to-the-repl
  (let [reconnect (projection/presentation
                   {:sessions [{:session-id "xt-ext" :kind :x-touch :state :reconnectable}
                               {:session-id "osc-in" :kind :osc :state :repl-only}
                               {:session-id "push" :kind :push-3 :state :closing}]
                    :last-result {:session-id "seaboard" :status :rejected :code :device/open-failed
                                  :message "Selected CoreMIDI endpoint is unavailable"}})
        page (html {:show {:status {:device-retirement status :device-reconnect reconnect}}
                    :device-reconnect {:errors {"xt-ext" "Reconnect belongs to a previous show session"}}})]
    (is (= 1 (count (re-seq #"<button" page))) "Only the reconnectable MIDI session gets a button")
    (is (re-find #"Reconnect at the REPL" page))
    (is (re-find #"Closing" page))
    (is (re-find #"Reconnect belongs to a previous show session" page))
    (is (re-find #"Last reconnect" page))
    (is (re-find #":device/open-failed" page))))

(deftest a-reconnect-sends-only-the-session-and-show-identity
  (is (= {:session-id "xt-ext" :runtime-id "host-a" :expected-epoch 4}
         (retirement/reconnect-request {:show {:runtime-id "host-a" :epoch 4 :cues []}} "xt-ext"))))

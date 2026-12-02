(ns tolglow.studio.stage-lifecycle-review
  (:require [cljs.test :refer-macros [deftest is]]
            [clojure.string :as str]
            ["react-dom/server" :refer [renderToStaticMarkup]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [reagent.core :as r]
            [tolglow.studio.cue-staging :as staging]
            [tolglow.studio.db-slice :as slice]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.views :as views]))

(defn show-view [cue revision]
  (projection/presentation
   {:runtime-id "stage-runtime" :show-id :stage-show :epoch 3 :revision revision
    :staged-cues [{:stage-id "warm" :cue-id cue :cue-label cue :effect-label cue :status :staged
                   :params {:level 0.25 :aim [0 0 0]}
                   :schema {:level {:type :number :bounds [0 1]}
                            :aim {:type :vector :size 3 :bounds [0 1]}}}]}))

(defn start! []
  (reset! rf-db/app-db {:show (show-view :old 7) :connection {:connected? true} :session "studio"}))

(defn step! [event]
  (let [chain (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event)))
        effects (:effects (interceptor/execute event chain))]
    (when-let [db (:db effects)] (reset! rf-db/app-db db))
    effects))

(defn request [effects] (second (first (:fx effects))))

(deftest the-mounted-slice-retains-the-submitting-owner-and-launch-state
  (start!)
  (step! [::staging/set "warm" :aim [0.6 0.7 0.8]])
  (step! [::staging/launch "warm" nil])
  (let [full @rf-db/app-db
        mounted (slice/slice full views/cue-staging-paths)
        html #(renderToStaticMarkup (r/as-element [staging/panel %]))]
    (is (str/includes? (html full) "Applying edits…"))
    (is (str/includes? (html mounted) "Applying edits…") "pending launch must reach the mounted control")
    (is (= [0.6 0.7 0.8] (staging/shown-value mounted "warm" :aim [0 0 0])))))

(deftest cancel-fences-new-clicks-before-the-server-projects-removal
  (start!)
  (is (= "cue-stage/cancel" (:op (request (step! [::staging/cancel "warm"])))))
  (is (nil? (request (step! [::staging/launch "warm" nil])))))

(deftest launch-ack-keeps-the-card-fenced-before-the-stage-projection
  (start!)
  (let [launch (request (step! [::staging/launch "warm" nil]))]
    (is (= "cue-stage/launch" (:op launch)))
    (step! (conj (:on-success launch) {:status "accepted" :revision 8}))
    (is (nil? (request (step! [::staging/launch "warm" nil]))))))

(deftest old-edit-ack-cannot-launch-a-replacement-stage-in-the-same-show
  (start!)
  (let [edit (request (step! [::staging/edit "warm" :level 0.7]))]
    (is (= "cue-stage/edit" (:op edit)))
    (is (nil? (request (step! [::staging/launch "warm" nil]))))
    (swap! rf-db/app-db assoc :show (show-view :replacement 10))
    (is (nil? (request (step! (conj (:on-success edit) {:status "accepted" :revision 8})))))))

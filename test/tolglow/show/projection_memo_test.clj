(ns tolglow.show.projection-memo-test
  "Studio's slow projection sections keep their identity across frames that
  only advance the engine's per-instance clock, and rebuild on an edit
  (tolglow#298)."
  (:require [afterglow.control.model :as control]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]))

(def ^:private model
  (assoc (control/new-show {:registry {:effects {:wash {:id :wash :name "Wash" :version 1
                                                        :targets [:par] :params {} :outputs {:dimmer 1}}}
                                       :cues {:go {:id :go :name "Go" :version 1 :effect-id :wash}}}})
         :rig {:fixtures [{:id :par :universe 1 :address 1 :channels {:dimmer 1}}]}))

(def ^:private memoized [:groups :effect-group-channels :effects :cues :pages :fixture-types])

(defn- command! [runtime command time-ms]
  (let [reply (show/submit! runtime command)] (show/tick! runtime time-ms) @reply))

(deftest clock-only-frames-reuse-sections-and-edits-rebuild-them
  (let [runtime (show/create-runtime {:model model})]
    (try
      (let [id (:instance-id (command! runtime {:op :cue/launch :cue-id :go} 0))
            _ (show/tick! runtime 25)
            before (show/snapshot runtime)]
        (show/tick! runtime 50)
        (show/tick! runtime 75)
        (let [after (show/snapshot runtime)]
          (is (not= (:frame-number before) (:frame-number after)))
          (doseq [section memoized]
            (testing section (is (identical? (get before section) (get after section))))))
        (is (= :accepted (:status (command! runtime {:op :instance/pause :instance-id id} 100))))
        (let [paused (show/snapshot runtime)]
          (is (not (identical? (:groups before) (:groups paused))))
          (is (every? :paused? (:groups paused)))
          (is (identical? (:effects before) (:effects paused)))))
      (finally (show/stop! runtime)))))

(ns tolglow.studio.aim-paths-host-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [afterglow.control.model :as control]
            [afterglow.render.frame :as frame]
            [tolglow.aim-paths-test :as paths]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.transit :as wire])
  (:import [java.io ByteArrayInputStream]))

(def path-spec
  {:id "drawn-path" :name "Across the room" :targets ["head-1"]
   :points [[-2 0 0] [2 0 0]] :duration {:beats 4} :mode "once" :curve "linear"})

(defn- submit-at! [runtime type payload t]
  (let [reply (show/submit! runtime type payload)]
    (show/tick! runtime t)
    (deref reply 1000 ::missing)))

(defn- post-encoded! [runtime path {:keys [headers body decode]} t]
  ;; Run the actual Ring request while the explicit host owner drains its queue.
  (let [result (future ((studio/handler runtime)
                       {:request-method :post :uri path :headers (assoc headers "host" "localhost")
                        :body (ByteArrayInputStream. (.getBytes ^String body "UTF-8"))}))
        deadline (+ (System/nanoTime) 3000000000)]
    (try
      (loop []
        (cond
          (realized? result) (let [response @result]
                              (assoc response :data (decode (:body response))))
          (> (System/nanoTime) deadline) (throw (ex-info "Ring path request timed out" {}))
          :else (do (show/tick! runtime t) (Thread/sleep 5) (recur))))
      (finally (future-cancel result)))))

(defn- post! [runtime path payload t]
  (post-encoded! runtime path {:body (json/write-str payload)
                               :decode #(json/read-str % :key-fn keyword)} t))

(defn- save-rig! [runtime rig t]
  (let [epoch (get-in @(:state runtime) [:model :epoch])
        payload (assoc rig :runtime-id (:id runtime) :expected-epoch epoch :receipt-id (str "motor-rates-" t))]
    (post-encoded! runtime "/api/rig" {:headers {"accept" "application/transit+json" "content-type" "application/transit+json"
                                                 "x-tolglow-form" "studio-v1"}
                                       :body (wire/encode payload) :decode wire/decode} t)))

(deftest ring-publication-is-atomic-and-only-explicit-launch-moves-a-head
  (let [runtime (show/create-runtime {:workspace-options nil})]
    (try
      (let [result (post! runtime "/api/aim-path" (assoc path-spec :runtime-id (:id runtime) :expected-epoch 0) 0)
            model (:model @(:state runtime))
            definition (get-in model [:registry :effects :drawn-path])]
        (is (= 200 (:status result)))
        (is (= "accepted" (get-in result [:data :status])))
        (is (= 1 (get-in result [:data :version])))
        (is (= :aim-path (get-in definition [:editor :type])))
        (is (empty? (:instances model)))
        (is (some #{:drawn-path} (vals (get-in model [:pages :paths :cells]))))
        (let [launch (submit-at! runtime :command {:op :cue/launch :cue-id :drawn-path :launch {:mode :one-shot}} 0)
              id (:instance-id launch)
              first-values (get-in (show/snapshot runtime) [:output :values])]
          (is (= :accepted (:status launch)))
          (show/tick! runtime 500)
          (is (nil? (get-in (show/snapshot runtime) [:status :error])))
          (is (contains? (get-in @(:state runtime) [:model :instances]) id))
          (is (not= (get-in first-values [:head-1 :pan])
                    (get-in (show/snapshot runtime) [:output :values :head-1 :pan])))
          (is (= (:head-2 first-values) (get-in (show/snapshot runtime) [:output :values :head-2])))
          (let [saved (show/export-show runtime)]
            (is (= definition (get-in saved [:model :registry :effects :drawn-path])))
            (is (= :accepted (:status (submit-at! runtime :import {:source (pr-str saved)} 500))))
            (is (= definition (get-in @(:state runtime) [:model :registry :effects :drawn-path]))))
          (show/tick! runtime 2500)
          (is (empty? (:instances (:model @(:state runtime)))))))
      (finally (show/stop! runtime)))))

(deftest stale-versions-sessions-and-cue-collisions-cannot-partially-publish
  (let [runtime (show/create-runtime {:workspace-options nil})]
    (try
      (post! runtime "/api/aim-path" path-spec 0)
      (doseq [payload [(assoc path-spec :expected-version 0)
                       (assoc path-spec :id "collision" :cue-id "ember")
                       (assoc path-spec :expected-epoch 99)
                       (assoc path-spec :runtime-id "retired-runtime")]]
        (let [registry (get-in @(:state runtime) [:model :registry])
              result (post! runtime "/api/aim-path" payload 0)]
          (is (= "rejected" (get-in result [:data :status])))
          (is (= registry (get-in @(:state runtime) [:model :registry])))))
      (is (= 2 (get-in (post! runtime "/api/aim-path" (assoc path-spec :expected-version 1 :mode "ping-pong") 0)
                       [:data :version])))
      (is (empty? (:instances (:model @(:state runtime)))))
      (finally (show/stop! runtime)))))

(deftest deleted-path-cue-can-be-recreated-with-original-id
  (let [runtime (show/create-runtime {:workspace-options nil})]
    (try
      (is (= "accepted" (get-in (post! runtime "/api/aim-path" path-spec 0) [:data :status])))
      (is (= :accepted (:status (submit-at! runtime :command {:op :cue/delete :cue-id :drawn-path} 0))))
      (is (= "accepted" (get-in (post! runtime "/api/aim-path" path-spec 0) [:data :status])))
      (is (= 2 (get-in @(:state runtime) [:model :registry :cues :drawn-path :version])))
      (finally (show/stop! runtime)))))

(deftest tapped-surface-controls-use-the-current-patch-and-normal-frame-packing
  (let [runtime (show/create-runtime {:workspace-options nil})
        aim {:targets ["head-1" "head-2"] :surface-id "floor" :point [2 0 1] :mode "together"}
        post #(post! runtime "/api/surface-aim" % 100)]
    (try
      (is (= #{:stage :floor :back :left :right} (set (map :id (:receiver-surfaces (show/snapshot runtime))))))
      (is (= "accepted" (get-in (post aim) [:data :status])))
      (let [view (show/snapshot runtime)]
        (is (= {:head-1 [2 0 1] :head-2 [2 0 1]} (:surface-aim view)))
        (is (= [2.0 0.0 1.0] (get-in view [:output :values :head-1 :aim])))
        (is (= [2.0 0.0 1.0] (get-in view [:output :values :head-2 :aim])))
        (is (pos? (get-in view [:output :values :head-1 :pan])))
        (doseq [invalid [(assoc aim :expected-epoch 99) (assoc aim :point [2 3 1]) (assoc aim :targets ["missing"])
                         (assoc aim :point [2000 0 0]) (assoc aim :mode "edge-to-edge" :along "other")]]
          (is (= "rejected" (get-in (post invalid) [:data :status])))
          (is (= (:surface-aim view) (:surface-aim (show/snapshot runtime))))))
      (is (= "accepted" (get-in (post (assoc aim :point [-1 1.5 2] :surface-id nil)) [:data :status])))
      (is (= [-1 1.5 2] (get-in (show/snapshot runtime) [:surface-aim :head-1])))
      (is (= "accepted" (get-in (post (assoc aim :mode "edge-to-edge" :along "negative-u")) [:data :status])))
      (let [view (show/snapshot runtime) link {:leader :head-1 :follower :head-2 :surface-id :floor :along [-1.0 0.0 0.0]}]
        (is (= [link] (get-in view [:rig :edge-tracking])))
        (is (= {:head-1 [2 0 1]} (:surface-aim view)))
        (is (= [link] (get-in (show/export-show runtime) [:model :rig :edge-tracking])))
        (is (= "accepted" (get-in (post (assoc aim :mode "follow" :point nil)) [:data :status])))
        (is (empty? (:surface-aim (show/snapshot runtime))))
        (is (= "accepted" (get-in (post (assoc aim :mode "release" :targets ["head-1"])) [:data :status])))
        (is (empty? (get-in (show/snapshot runtime) [:rig :edge-tracking]))))
      (post aim)
      (let [saved (show/export-show runtime)]
        (is (= (:surface-aim (show/snapshot runtime)) (get-in saved [:model :variables :surface-aim])))
        (submit-at! runtime :command {:op :show/restart} 101)
        (is (empty? (:surface-aim (show/snapshot runtime)))))
      (finally (show/stop! runtime)))))

(defn- word [packet [coarse-universe coarse-index] [fine-universe fine-index]]
  (+ (* 256 (get-in packet [coarse-universe coarse-index]))
     (get-in packet [fine-universe fine-index])))

(deftest calibrated-heads-reach-their-commanded-endpoints-on-the-same-captured-frame
  (let [captured (atom nil)
        parked {:id :parked :position [0 1 -1] :universe 2 :address 10 :channels {:pan [1 2] :tilt [3 4]}}
        runtime (show/create-runtime
                 {:workspace-options nil
                  :model (control/new-show {:rig {:fixtures (conj paths/paired-heads parked)}})
                  :sink {:send! (fn [universes _]
                                  (reset! captured (update-vals universes #(mapv (partial bit-and 255) %))))}})
        pan-words #(vector (word @captured [1 510] [2 0]) (word @captured [2 4] [2 5]))
        angle-code #(Math/round (* 65535.0 (/ (+ % 180.0) 360.0)))
        start (mapv angle-code [-45.0 -42.5])
        end (mapv angle-code [45.0 2.5])]
    (try
      (let [spec (assoc paths/synchronized-spec :targets ["far-travel" "slow-motor"])
            response (post! runtime "/api/aim-path" spec 0)
            published (get-in @(:state runtime) [:model :registry])
            baseline @captured]
        (is (= "accepted" (get-in response [:data :status])))
        (is (< (abs (- 2000.0 (get-in response [:data :arrival-duration-ms]))) 1.0e-9))
        (is (empty? (get-in @(:state runtime) [:model :instances])))
        (is (= [0 0] (pan-words)))
        (is (= "rejected" (get-in (post! runtime "/api/aim-path" (assoc spec :targets ["parked"]) 0) [:data :status])))
        (is (= published (get-in @(:state runtime) [:model :registry])))
        (is (= baseline @captured))
        (let [launch (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 0)]
          (is (= :accepted (:status launch)))
          (is (= :pinned (get-in @(:state runtime) [:model :instances (:instance-id launch) :reload-policy])))
          (is (= start (pan-words)))
          (show/tick! runtime 1000)
          (is (= (mapv angle-code [0.0 -20.0]) (pan-words)))
          (show/tick! runtime 1975)
          (is (every? true? (map < (pan-words) end)))
          (show/tick! runtime 2000)
          (is (= end (pan-words)))
          (is (= (subvec (get baseline 2) 9 13) (subvec (get @captured 2) 9 13)))
          (show/tick! runtime 2500)
          (is (= end (pan-words)))
          (is (nil? (get-in (show/snapshot runtime) [:status :error])))))
      (finally (show/stop! runtime)))))

(deftest synchronized-launch-refuses-stale-calibration-and-runs-in-a-timed-slot
  (let [runtime (show/create-runtime
                 {:workspace-options nil
                  :model (control/new-show {:rig {:fixtures paths/paired-heads}})
                  :sink {:send! (fn [_ _])}})
        spec (assoc paths/synchronized-spec :duration {:bars 2})]
    (try
      (let [response (post! runtime "/api/aim-path" spec 0)]
        (is (= "accepted" (get-in response [:data :status])))
        (is (< (abs (- 4000.0 (get-in response [:data :arrival-duration-ms]))) 1.0e-9))
        (let [one-shot (submit-at! runtime :command {:op :cue/launch :cue-id :paired :launch {:mode :one-shot}} 10)]
          (is (= :accepted (:status one-shot)))
          (is (= {:bars 2} (get-in @(:state runtime) [:model :instances (:instance-id one-shot) :duration]))))
        (let [rig (get-in @(:state runtime) [:model :rig])
              faster (assoc-in rig [:fixtures 1 :calibration :motor-rate-deg-per-sec :pan] 60)]
          (is (= :accepted (:status (submit-at! runtime :rig faster 20))))
          (let [before (get-in @(:state runtime) [:model :instances])
                refused (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 30)]
            (is (= :rejected (:status refused)))
            (is (= :stale-calibration (:code refused)))
            (is (= (keys before) (keys (get-in @(:state runtime) [:model :instances])))))
          (is (= "accepted" (get-in (post! runtime "/api/aim-path" spec 40) [:data :status])))
          (is (= :accepted (:status (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 50)))))
        (is (nil? (get-in (show/snapshot runtime) [:status :error]))))
      (finally (show/stop! runtime)))))

(deftest malformed-motor-rates-leave-the-committed-rig-intact
  (let [rig {:fixtures paths/paired-heads}
        path [:fixtures 1 :calibration :motor-rate-deg-per-sec]
        runtime (show/create-runtime {:workspace-options nil :model (control/new-show {:rig rig})
                                      :sink {:send! (fn [_ _])}})]
    (try
      (doseq [[index [rates axis]] (map-indexed vector [[{:pan 0 :tilt 45} :pan]
                                                      [{:pan 90 :tilt -5} :tilt]
                                                      [{:pan "fast"} :pan]
                                                      [[90 45] nil]])]
        (testing (pr-str rates)
          (let [replacement (assoc-in rig path rates)
                t (* 25 (inc index))
                repl (submit-at! runtime :rig replacement t)
                form (save-rig! runtime (assoc-in replacement [:fixtures 1 :id] "slow-motor") t)
                problem (first (get-in repl [:details :errors]))]
            (is (= [:rejected 422 repl] [(:status repl) (:status form) (:data form)]))
            (is (= [(cond-> path axis (conj axis)) :slow-motor :invalid-motor-rate]
                   ((juxt :path :fixture-id :code) problem)))
            (is (= (:message problem) (:message repl)))
            (is (re-find #"slow-motor.*degrees per second" (str (:message repl))))
            (is (= rig (get-in @(:state runtime) [:model :rig]))))))
      (finally (show/stop! runtime)))))

(deftest valid-rig-saves-feed-paired-arrival-and-survive-full-restore
  (let [calibrated {:fixtures paths/paired-heads}
        path [:fixtures 0 :calibration :motor-rate-deg-per-sec]
        without-rates (update calibrated :fixtures (partial mapv #(update % :calibration dissoc :motor-rate-deg-per-sec)))
        partial-rig (assoc-in without-rates path {:pan 90})
        runtime (show/create-runtime {:workspace-options nil :model (control/new-show {:rig without-rates})
                                      :sink {:send! (fn [_ _])}})]
    (try
      (let [saved (save-rig! runtime partial-rig 25)
            arrival (submit-at! runtime :aim-path paths/synchronized-spec 50)]
        (is (= [200 :accepted] [(:status saved) (get-in saved [:data :status])]))
        (is (= partial-rig (get-in @(:state runtime) [:model :rig])))
        (is (= :rejected (:status arrival)))
        (is (re-find #"needs positive calibrated pan and tilt rates" (str (:message arrival)))))
      (let [saved (show/export-show-source runtime)]
        (is (= :accepted (:status (submit-at! runtime :rig calibrated 75))))
        (is (= :accepted (:status (submit-at! runtime :import {:source saved} 100))))
        (is (= partial-rig (get-in @(:state runtime) [:model :rig]))))
      (let [saved (save-rig! runtime calibrated 125)
            arrival (submit-at! runtime :aim-path paths/synchronized-spec 150)]
        (is (= [200 :accepted] [(:status saved) (get-in saved [:data :status])]))
        (is (= :accepted (:status arrival)))
        (is (< (abs (- 2000.0 (get arrival :arrival-duration-ms 0))) 1.0e-9)))
      (let [source (show/export-show-source runtime)
            broken (assoc-in (wire/decode source) (into [:model :rig] (conj path :pan)) 0)]
        (is (= :accepted (:status (submit-at! runtime :rig without-rates 175))))
        (let [epoch (get-in @(:state runtime) [:model :epoch])
              refused (submit-at! runtime :import {:source (wire/encode broken)} 200)]
          (is (= :rejected (:status refused)))
          (is (= [(into [:rig] (conj path :pan)) :far-travel :invalid-motor-rate]
                 ((juxt :path :fixture-id :code) (first (get-in refused [:details :errors])))))
          (is (= [epoch without-rates] ((juxt :epoch :rig) (:model @(:state runtime))))))
        (is (= :accepted (:status (submit-at! runtime :import {:source source} 225))))
        (is (= calibrated (get-in @(:state runtime) [:model :rig])))
        (is (= :accepted (:status (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 250)))))
      (finally (show/stop! runtime)))))

(def ^:private head-words
  "Captured [coarse fine] slots of each paired head's pan and tilt."
  {:far-travel {:pan [[1 510] [2 0]] :tilt [[1 511] [2 1]]}
   :slow-motor {:pan [[2 4] [2 5]] :tilt [[2 6] [2 7]]}})

(defn- capturing-runtime [captured]
  (show/create-runtime
   {:workspace-options nil
    :model (control/new-show {:rig {:fixtures paths/paired-heads}})
    :sink {:send! (fn [universes _] (reset! captured (update-vals universes #(mapv (partial bit-and 255) %))))}}))

(defn- frame-words [packet]
  (into {} (for [[id axes] head-words [axis [coarse fine]] axes] [[id axis] (word packet coarse fine)])))

(defn- run-frames!
  "Tick the real owner at each time and return [time words] for every frame."
  [runtime captured times]
  (mapv (fn [t] (show/tick! runtime t) [t (frame-words @captured)]) times))

(defn- arrival-frame [frames]
  (let [final (second (peek frames))]
    (into {} (for [k (keys final)
                   :let [moved? (not= (get (second (first frames)) k) (get final k))]
                   :when moved?]
               [k (some (fn [[t words]] (when (= (get final k) (get words k)) t)) frames)]))))

(defn- degrees [fixture axis word]
  (let [pose (frame/fixture-pose fixture (assoc {:pan 0.5 :tilt 0.5} axis (/ word 65535.0)))]
    (get pose (if (= axis :pan) :pan-deg :tilt-deg))))

(defn- worst-rate-excess
  "Largest per-frame angular step beyond each head's calibrated rate, in 16-bit steps."
  [frames]
  (reduce max 0.0
          (for [[[t0 a] [t1 b]] (partition 2 1 frames)
                fixture paths/paired-heads
                axis [:pan :tilt]
                :let [k [(:id fixture) axis]
                      step (abs (- (degrees fixture axis 1) (degrees fixture axis 0)))
                      moved (abs (- (degrees fixture axis (get b k)) (degrees fixture axis (get a k))))
                      allowed (* (get-in fixture [:calibration :motor-rate-deg-per-sec axis]) (/ (- t1 t0) 1000.0))]]
            (/ (- moved allowed) step))))

(deftest arrive-together-published-at-120-bpm-stretches-at-170-and-heads-arrive-on-one-frame
  (let [captured (atom nil)
        runtime (capturing-runtime captured)
        spec (assoc paths/synchronized-spec :targets ["far-travel" "slow-motor"] :duration {:beats 5})]
    (try
      (let [response (post! runtime "/api/aim-path" spec 0)]
        (is (= "accepted" (get-in response [:data :status])))
        (is (= {:beats 5} (get-in response [:data :arrival-duration])) "Five beats at 120 BPM need no publish stretch")
        (is (= :accepted (:status (submit-at! runtime :command {:op :transport/set :transport {:bpm 170}} 0))))
        (let [launch (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 0)
              report (:arrival-stretch launch)
              frames (run-frames! runtime captured (range 0 2201 25))]
          (is (= :accepted (:status launch)) "No tempo refusal and no republish")
          (is (< (abs (- 2000.0 (:duration-ms report))) 1.0e-6))
          (is (< (abs (- (- 2000.0 (/ 300000.0 170)) (:stretched-by-ms report))) 1.0e-6))
          (is (= report (get-in @(:state runtime) [:model :instances (:instance-id launch) :arrival-stretch])))
          (let [arrivals (arrival-frame frames)]
            (is (= #{[:far-travel :pan] [:slow-motor :pan]} (set (keys arrivals))))
            (is (= #{2000} (set (vals arrivals))) "Both heads reach their end words on the same captured frame"))
          (is (<= (worst-rate-excess frames) 1.0) "No frame outruns a calibrated rate by more than one 16-bit step")
          (is (nil? (get-in (show/snapshot runtime) [:status :error])))))
      (finally (show/stop! runtime)))))

(deftest arrive-together-needing-no-stretch-runs-the-published-move
  (let [captured (atom nil)
        runtime (capturing-runtime captured)
        spec (assoc paths/synchronized-spec :targets ["far-travel" "slow-motor"] :duration {:beats 5})]
    (try
      (post! runtime "/api/aim-path" spec 0)
      (let [launch (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 0)
            instance (get-in @(:state runtime) [:model :instances (:instance-id launch)])
            frames (run-frames! runtime captured (range 0 2701 25))]
        (is (= :accepted (:status launch)))
        (is (not (contains? launch :arrival-stretch)))
        (is (not (contains? instance :arrival-stretch)))
        (is (= (get-in @(:state runtime) [:model :registry :effects :paired]) (:definition instance)))
        (is (= #{2500} (set (vals (arrival-frame frames)))) "Five beats at 120 BPM arrive at 2.5 s"))
      (finally (show/stop! runtime)))))

(deftest stretched-arrival-pauses-on-transport-stop-and-resumes-on-play
  (let [captured (atom nil)
        runtime (capturing-runtime captured)
        spec (assoc paths/synchronized-spec :targets ["far-travel" "slow-motor"] :duration {:beats 5})]
    (try
      (post! runtime "/api/aim-path" spec 0)
      (submit-at! runtime :command {:op :transport/set :transport {:bpm 170}} 0)
      (is (some? (:arrival-stretch (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 0))))
      (let [moving (run-frames! runtime captured (range 0 1001 25))
            _ (is (= :accepted (:status (submit-at! runtime :command {:op :transport/set :transport {:playing? false}} 1000))))
            stopped (run-frames! runtime captured (range 1000 1501 25))
            _ (is (= :accepted (:status (submit-at! runtime :command {:op :transport/set :transport {:playing? true}} 1500))))
            resumed (run-frames! runtime captured (range 1500 2701 25))]
        (is (not= (second (first moving)) (second (peek moving))) "The heads were mid-move at the stop")
        (is (= 1 (count (distinct (map second stopped)))) "Every head holds its pose while stopped")
        (is (= (second (peek moving)) (second (first stopped))))
        (is (= #{2500} (set (vals (arrival-frame (into moving resumed)))))
            "The move resumes from where it stopped and arrives 500 ms later, together")
        (is (<= (worst-rate-excess (into moving resumed)) 1.0)))
      (finally (show/stop! runtime)))))

(deftest show-saved-during-a-stretched-arrival-restores-and-still-arrives-together
  (let [captured (atom nil)
        runtime (capturing-runtime captured)
        spec (assoc paths/synchronized-spec :targets ["far-travel" "slow-motor"] :duration {:beats 5})]
    (try
      (post! runtime "/api/aim-path" spec 0)
      (submit-at! runtime :command {:op :transport/set :transport {:bpm 170}} 0)
      (is (some? (:arrival-stretch (submit-at! runtime :command {:op :cue/launch :cue-id :paired} 0))))
      (let [moving (run-frames! runtime captured (range 0 1001 25))
            saved (show/export-show runtime)
            published (get-in @(:state runtime) [:model :registry :effects :paired])]
        (is (= published (get-in saved [:model :registry :effects :paired])) "The save keeps the published move")
        (is (= :accepted (:status (submit-at! runtime :import {:source (pr-str saved)} 1000))))
        (let [restored (vals (get-in @(:state runtime) [:model :instances]))
              resumed (run-frames! runtime captured (range 1000 2201 25))]
          (is (= 1 (count restored)))
          (is (some? (:arrival-stretch (first restored))) "The restored instance still reports its stretch")
          (is (= #{2000} (set (vals (arrival-frame (into moving (rest resumed))))))
              "The restored move keeps its stretched arrival and the heads arrive together")))
      (finally (show/stop! runtime)))))

(defn- committed-pan-deg [runtime fixture]
  (let [{:keys [values compact]} (:output @(:state runtime))
        row (or (get values (:id fixture))
                (some #(when (= (:id fixture) (:id %)) %) (frame/project-compact compact)))]
    (:pan-deg (frame/fixture-pose fixture row))))

(deftest synchronized-start-wrap-follows-the-committed-pose
  (let [head (-> (first paths/paired-heads)
                 (assoc :position [0 0 0])
                 (assoc-in [:calibration :pan] {:min-deg -270 :max-deg 270}))
        runtime (show/create-runtime
                 {:workspace-options nil
                  :model (control/new-show {:rig {:fixtures [head]}})
                  :sink {:send! (fn [_ _])}})
        point (fn [yaw] (let [r (Math/toRadians yaw)] [(Math/sin r) 0 (Math/cos r)]))
        sync-spec {:id :wrapped :targets [:far-travel] :points [(point -170) (point -150)] :sync-arrival? true}]
    (try
      ;; Published before prepositioning, the start resolves to the neutral -170 degree wrap.
      (is (= "accepted" (get-in (post! runtime "/api/aim-path" sync-spec 0) [:data :status])))
      ;; An ordinary once path sweeps continuously from -90 to +190 degrees and holds there.
      (is (= "accepted" (get-in (post! runtime "/api/aim-path" {:id :preposition :targets [:far-travel] :mode "once"
                                                                :duration {:ms 1000}
                                                                :points (mapv point [-90 0 90 150 190])} 0)
                                [:data :status])))
      (let [preposition (submit-at! runtime :command {:op :cue/launch :cue-id :preposition} 0)]
        (doseq [t (range 50 1101 50)] (show/tick! runtime t))
        (is (< (abs (- 190.0 (committed-pan-deg runtime head))) 1.0e-3))
        (let [before @(:state runtime)
              forecast (try (show/hypothetical-frame runtime [{:id :wrapped}]) nil
                            (catch clojure.lang.ExceptionInfo error (ex-data error)))]
          (is (= [:rejected :start-wrap-mismatch] ((juxt :status :code) (:ack forecast))))
          (is (identical? before @(:state runtime))))
        (let [refused (submit-at! runtime :command {:op :cue/launch :cue-id :wrapped} 1150)]
          (is (= :rejected (:status refused)))
          (is (= :start-wrap-mismatch (:code refused))))
        (is (= "accepted" (get-in (post! runtime "/api/aim-path" sync-spec 1200) [:data :status])))
        (let [effect (get-in @(:state runtime) [:model :registry :effects :wrapped])
              start (get-in (first (:outputs effect)) [:value :spec :keyframes 0 :value])]
          (is (< (abs (- 190.0 (:pan-deg (frame/fixture-pose head {:pan start :tilt 0.5})))) 1.0e-6)))
        (is (= :accepted (:status preposition)))
        (is (= :accepted (:status (submit-at! runtime :command {:op :cue/launch :cue-id :wrapped} 1300))))
        (is (< (abs (- 190.0 (committed-pan-deg runtime head))) 1.0e-3)
            "Frame 0 commands the prepositioned wrap, not a full-turn jump"))
      (finally (show/stop! runtime)))))

(ns tolglow.qa.observation-tokenizer-trace
  "Emit exact wire JSON and section encodings for #849 from the committed show."
  (:require [clojure.java.io :as io]
            [tolglow.agent-observation :as observation]
            [tolglow.automation.red-show :as red-show]
            [tolglow.show :as show]))

(def ^:private frame-ms 125.0)

(defn- accept! [runtime frame command payload]
  (let [reply (show/submit! runtime command payload)]
    (show/tick! runtime (* frame frame-ms))
    (let [result (deref reply 2000 nil)]
      (when-not (= :accepted (:status result))
        (throw (ex-info "Owner did not accept trace command" {:frame frame :command command :result result}))))))

(defn- sample [envelope sections]
  (let [profile (keyword (get envelope "profile"))
        changes (get envelope "changes")]
    {:wire (observation/encode envelope)
     :cap (when-not (= "page" (get envelope "kind")) (observation/caps profile))
     :sections (into {}
                     (for [section observation/section-order
                           :when (contains? sections section)]
                       [section {:text (observation/canonical-json (get sections section))
                                 :budget (observation/section-budget profile section)}]))
     :changes (when changes
                (into {}
                      (for [[section operations] (group-by (comp first second) changes)]
                        [section (observation/canonical-json operations)])))
     :rows (when (contains? envelope "rows")
             (observation/canonical-json (get envelope "rows")))}))

(defn- with-red-show [f]
  (let [runtime (show/create-runtime {:model (red-show/model)
                                      :workspace-options nil
                                      :workers 1
                                      :sink {:send! (fn [_ _])}})
        ;; Fix only the random observation identity for byte-for-byte replay.
        ;; Every owner command and tick still uses the original runtime.
        reader (assoc runtime :id "00000000-0000-4000-8000-000000000849")]
    (try
      (show/tick! runtime 0.0)
      (f runtime reader)
      (finally (show/stop! runtime)))))

(defn- red-show-trace []
  (with-red-show
    (fn [runtime reader]
      (accept! runtime 1 :auto (red-show/auto-config 217))
      (doseq [frame (range 2 32)]
        (show/tick! runtime (* frame frame-ms)))
      (let [options {:profile :compact :session "red-show"}
            snapshot (show/agent-observation reader options)
            initial (observation/sections-of snapshot)]
        (loop [frame 32, previous snapshot, sections initial]
          (when (= 80 frame)
            (throw (ex-info "No bar crossing within trace" {:frame frame})))
          (show/tick! runtime (* frame frame-ms))
          (let [delta (show/agent-observation reader (assoc options :base (get previous "token")))
                rebuilt (observation/apply-delta sections delta)]
            (when-not (= "delta" (get delta "kind"))
              (throw (ex-info "Expected a delta" {:frame frame :kind (get delta "kind")})))
            (if (some #{"grid:bar"} (get delta "wake"))
              (let [fresh (show/agent-observation reader {:profile :compact})]
                (when-not (= (observation/sections-of fresh) rebuilt)
                  (throw (ex-info "Bar delta did not reconstruct snapshot" {:frame frame})))
                {:red-compact (sample snapshot initial)
                 :red-bar-compact (sample delta rebuilt)})
              (recur (inc frame) delta rebuilt))))))))

(defn- unicode-goals-trace []
  (with-red-show
    (fn [runtime reader]
      (let [options {:profile :compact :session "goal-reader"}
            tick-options {:profile :tick :session "goal-tick"}
            text (apply str (repeat 600 "é"))
            changed-text (apply str (repeat 600 "ç"))]
        (doseq [[frame id content] [[1 "first" "Warm"] [2 "long" text] [3 "last" "Cool"]]]
          (accept! runtime frame :agent-goal {:op :put :goal {:id id :scope :night :text content}}))
        (let [compact (show/agent-observation reader options)
              full (show/agent-observation reader {:profile :full})
              tick (show/agent-observation reader tick-options)
              page (show/agent-observation-page reader ["goals"]
                                               (assoc options :base (get compact "token") :offset 1 :limit 1))]
          (when-not (= [true 3 ["first"] text]
                       [(get-in compact ["goals" "more"])
                        (get-in compact ["goals" "items_total"])
                        (mapv #(get % "id") (get-in compact ["goals" "items"]))
                        (get-in page ["rows" 0 "text"])])
            (throw (ex-info "Expected a first page and the full long row" {})))
          (show/tick! runtime (* 4 frame-ms))
          (accept! runtime 5 :agent-goal {:op :edit :id "long" :changes {:text changed-text}})
          (let [compact-sections (observation/sections-of compact)
                delta (show/agent-observation reader (assoc options :base (get compact "token")))
                tick-delta (show/agent-observation reader (assoc tick-options :base (get tick "token")))
                rebuilt (observation/apply-delta compact-sections delta)]
            (when-not (and (some #{"block:goals"} (get delta "wake"))
                           (some #{"block:goals"} (get tick-delta "wake"))
                           (not= (get-in compact ["goals" "source"]) (get-in rebuilt ["goals" "source"])))
              (throw (ex-info "Expected a hidden goal edit to wake both profiles" {})))
            {:goals-compact (sample compact compact-sections)
             :goals-full (sample full (observation/sections-of full))
             :goals-page (sample page {})
             :goals-compact-edit (sample delta rebuilt)
             :goals-tick-edit (sample tick-delta {})}))))))

(defn -main [output]
  (spit (io/file output) (observation/canonical-json (merge (red-show-trace) (unicode-goals-trace))) :encoding "UTF-8"))

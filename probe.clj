(require '[clojure.string :as str]
         '[tolglow.automation.configure-at-test]
         '[tolglow.automation.red-show :as red-show]
         '[tolglow.perf.pixel-modifiers :as pixels]
         '[tolglow.show :as show])
(import '(java.security MessageDigest) '(java.util HexFormat))

(def operator {:adapter :repl :session-id "operator"})

(defn fixture [function & args]
  (apply @(ns-resolve 'tolglow.automation.configure-at-test function) args))

(defn post! [runtime time-ms source]
  (case source
    :operator
    (fixture 'submit! runtime time-ms :auto
             (assoc (fixture 'mood :wash-color)
                    :at :next-bar :event-id "operator-mood"
                    :command-id "operator/post" :source operator))

    :agent
    (fixture 'dispatch! runtime time-ms "configure_auto"
             {:configuration (fixture 'mood :accent) :at "next-bar"}
             "agent-turn" "mood" "agent-session")))

(defn hex [bytes]
  (.formatHex (HexFormat/of) ^bytes bytes))

(defn sha256 [bytes]
  (hex (.digest (MessageDigest/getInstance "SHA-256") ^bytes bytes)))

(defn measured-tick! [runtime sink universes time-ms]
  (vreset! (:latest sink) nil)
  (show/tick! runtime time-ms)
  (let [{:keys [model status]} @(:state runtime)
        frame (:frame-number model)
        packets (pixels/captured-packets! sink frame universes)
        records (into (sorted-map)
                      (map (fn [[universe payload]]
                             [universe {:bytes (alength ^bytes payload)
                                        :sha256 (sha256 payload)
                                        :artdmx-hex (hex payload)}])) packets)]
    (assert (nil? (:error status)) status)
    {:model model :capture {:time-ms time-ms :beat (get-in model [:transport :beat])
                            :frame frame :universes records}}))

(defn transition-summary [{:keys [capture]}]
  (update capture :universes
          (fn [universes]
            (into (sorted-map) (map (fn [[universe data]] [universe (dissoc data :artdmx-hex)])) universes))))

(defn owner-history [model]
  (into []
        (keep (fn [id]
                (let [{:keys [op source] :as command} (get-in model [:control :history id :command])]
                  (when (and (= :auto (:adapter source)) (#{:cue/launch :instance/end} op))
                    (select-keys command [:op :time-ms :source :cue-id :instance-id])))))
        (get-in model [:control :history-order])))

(defn auto-instances [model]
  (into []
        (comp (filter #(= :auto (get-in % [:source :adapter])))
              (map #(select-keys % [:id :cue-id :phase :source])))
        (sort-by :id (vals (:instances model)))))

(defn replay [order]
  (let [model (red-show/model)
        universes (set (map :universe (get-in model [:rig :fixtures])))
        sink (pixels/capture-sink)
        runtime (show/create-runtime {:model model :workspace-options nil :sink sink})]
    (try
      (show/tick! runtime 0)
      (show/tick! runtime 125)
      (let [receipts (mapv #(post! runtime %1 %2) [375 500] order)
            ids (set (mapcat :event-ids receipts))
            queued (filterv (comp ids :event-id) (:upcoming (show/schedule runtime)))
            before (measured-tick! runtime sink universes 1975)
            boundary (measured-tick! runtime sink universes 2000)
            {:keys [model]} boundary
            fires (filterv (comp ids :event-id) (:recent (show/schedule runtime)))
            expected (case (last order) :operator :wash-color :agent :accent)
            result {:order order
                    :posted (mapv #(select-keys % [:status :event-ids :due-beats]) receipts)
                    :fired (mapv #(select-keys % [:event-id :status :source :at-beat :scheduled-due-beat]) fires)
                    :pre-auto-enabled (boolean (get-in before [:model :auto :enabled?]))
                    :final-config (select-keys (get-in model [:auto :config])
                                              [:scope :seed :interval :count :launch :sections :randomize])
                    :auto-history (owner-history model)
                    :instances-after (auto-instances model)
                    :before (transition-summary before)
                    :boundary (transition-summary boundary)}]
        (prn result)
        (assert (= (repeat 2 {:status :accepted :due-beats [4.0]})
                   (map #(select-keys % [:status :due-beats]) receipts)) result)
        (assert (= 2 (count queued)) result)
        (assert (not (:pre-auto-enabled result)) result)
        (assert (= [:fired :fired] (mapv :status fires)) result)
        (assert (every? #(== 4.0 (:at-beat %)) fires) result)
        (assert (= [expected] (get-in result [:final-config :scope :cue-ids])) result)
        (assert (= [expected] (mapv :cue-id (:instances-after result))) result)
        {:order order :before (:capture before) :boundary (:capture boundary)})
      (finally (show/stop! runtime)))))

(try
  (let [receipts (mapv replay [[:operator :agent] [:agent :operator]])]
    (when-let [path (first *command-line-args*)]
      (spit path (str (str/join "\n" (map pr-str receipts)) "\n"))))
  (finally (shutdown-agents)))

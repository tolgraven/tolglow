(require '[afterglow.control.model :as model]
         '[afterglow.control.devices.push-2 :as low-level]
         '[tolglow.surface.push-2 :as push-2])

(def show (assoc-in (model/new-show {:show-id "push-2-allowlist-capture"}) [:instances "0:1"]
                    {:id "0:1" :phase :running}))
(defn replay [profile]
  (loop [state (assoc (:initial-state profile) :ready? true :selected-instance "0:1")
         packets [[0xb0 60 127] [0xb0 60 0] [0xb0 61 127] [0xb0 61 0] [0xb0 14 1]]
         events []]
    (if-let [packet (first packets)]
      (let [event ((:decode profile) packet)
            result ((:input profile) state event show {:time-ms (count events) :command-id (str "midi-" (count events))})]
        (recur (:state result state) (next packets)
               (conj events {:midi packet :decoded event :commands (vec (:commands result))})))
      events)))
(def scenarios
  [[:defaults {}]
   [:explicit-nil {:effect-selection-buttons nil}]
   [:solo-only {:effect-selection-buttons #{61}}]
   [:empty {:effect-selection-buttons #{}}]
   [:zoom-reservation {:effect-selection-buttons #{60 61} :timeline-zoom-encoder 60}]
   [:disabled {:effect-selection-buttons #{60 61} :effect-selection? false}]
   [:unknown {:effect-selection-buttons [100 61]}]
   [:false {:effect-selection-buttons false :effect-selection? true}]
   [:scalar {:effect-selection-buttons 61}]
   [:scalar-disabled {:effect-selection-buttons 61 :effect-selection? false}]])
(doseq [[profile-name build] [[:tolglow push-2/profile] [:afterglow low-level/profile]]
        [scenario options] scenarios]
  (let [result (try {:events (replay (build options))}
                    (catch Exception e {:exception (.getName (class e)) :message (.getMessage e)}))]
    (prn (merge {:revision (first *command-line-args*) :mode :push-2 :profile profile-name :scenario scenario :options options} result))))

(require '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase])

(def stop-at-ms 925)

(def timeline
  {:id :trace :bpm 128 :meter showcase/meter :length {:bar 3}
   :events [{:at {:bar 0} :op :cue/launch :cue-id :beam-shafts :launch {:params {:level 0.55}}}
            {:at {:bar 0} :op :param/ramp :cue-id :haze :param :level :to 0.95 :over {:beats 6}}
            {:at {:bar 2} :op :master/set :value 0.5}]})

(defn active? [snapshot cue]
  (some #(and (= cue (:cue-id %)) (not= :releasing (:phase %))) (:instances snapshot)))

(defn level [sample id]
  (some #(when (= id (:instance-id %)) (get-in % [:params :level])) (:instances sample)))

(let [[directory] *command-line-args*
      model (showcase/model)
      fogger (some #(when (= :hazer-1 (:id %)) %) (get-in model [:rig :fixtures]))
      offset (- (+ (:address fogger) (get-in fogger [:channels :fog])) 2)
      captured (atom nil)
      sink {:description {:type :capture :network false}
            :send! (fn [universes frame-number]
                     (reset! captured {:frame frame-number
                                       :fog-byte (Byte/toUnsignedInt (aget ^bytes (get universes (:universe fogger)) offset))}))
            :close! (fn [])}
      runtime (show/create-runtime {:model model :workspace-options nil :worker-timeout-ms 60000 :sink sink})
      operator {:adapter :repl :session-id "trace-operator"}]
  (try
    (let [operator-haze (show/submit! runtime {:op :cue/launch :cue-id :haze :launch {:params {:level 0.16}} :source operator})
          operator-wash (show/submit! runtime {:op :cue/launch :cue-id :wash-tide :launch {:params {:level 0.14}} :source operator})
          operator-macro (show/submit! runtime :composition-run {:id :mixed-movement :source operator})
          operator-ramp (show/post-events! runtime [{:id "operator-ramp" :op :param/ramp :cue-id :wash-tide
                                                     :param :level :to 0.84 :over {:beats 6} :at {:bar 0}}]
                                           {:source operator})
          player (showcase/play! runtime {:timeline timeline :origin 0.0})
          stopped (atom nil)
          rows (mapv (fn [time-ms]
                       (when (= stop-at-ms time-ms) (reset! stopped (showcase/stop! runtime player)))
                       (show/tick! runtime time-ms)
                       (let [sample (show/parameter-sample runtime)
                             snapshot (show/snapshot runtime)
                             model (:model @(:state runtime))
                             ramps (:ramps (show/schedule runtime))]
                         [time-ms (:frame @captured) (:fog-byte @captured)
                          (level sample (:instance-id @operator-haze))
                          (level sample (:instance-id @operator-wash))
                          (boolean (active? snapshot :beam-shafts))
                          (= operator (get-in model [:composition-runs :mixed-movement :requested-by]))
                          (boolean (some #(= "operator-ramp" (:event-id %)) ramps))
                          (boolean (some #(= :timeline (get-in % [:source :adapter])) ramps))]))
                     (range 0 3401 25))
          {:keys [recent upcoming]} (show/schedule runtime)
          stop (some #(when (and (= :param/ramp (:op %)) (= :cancelled (:status %))
                                 (= :timeline (get-in % [:source :adapter]))) %) recent)]
      (assert (every? #(= :accepted (:status @%)) [operator-haze operator-wash operator-macro operator-ramp]))
      (assert (and (number? (:value stop)) (= :operator-cancel (:reason stop))))
      (assert (empty? upcoming))
      (assert (every? #(true? (nth % 6)) rows) "The operator's macro ran through the entire capture")
      (assert (not (nth (peek rows) 5)) "The player cue ended")
      (assert (every? #(= (:value stop) (nth % 3)) (drop-while #(< (first %) stop-at-ms) rows)))
      (assert (empty? (:rejected (showcase/status player))))
      (io/make-parents (io/file directory "frames.csv"))
      (spit (io/file directory "frames.csv")
            (str "time_ms,frame,fog_byte,haze_level,wash_level,player_beams,operator_macro,operator_ramp,player_ramp\n"
                 (str/join "\n" (map #(str/join "," %) rows)) "\n"))
      (spit (io/file directory "receipt.edn")
            (prn-str {:stop-at-ms stop-at-ms :frame-count (count rows) :held-haze (:value stop)
                      :first-frame (first rows) :last-frame (peek rows) :stop stop
                      :returns-while-pending (:pending @stopped) :output :capture-only})))
    (finally (show/stop! runtime) (shutdown-agents))))

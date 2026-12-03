(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.effects :as fx]
         '[tolglow.registry :as registry]
         '[tolglow.rig.block-assignment :as assignment]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase]
         '[tolglow.studio :as studio]
         '[tolglow.venues.gig-2023 :as gig])
(import '[java.nio.file Files StandardCopyOption])

(def ids [:wash-5 :wash-6 :wash-7])
(def layouts [:tube-5 :tube-6 :tube-7])
(def destinations (zipmap ids layouts))
(def demo? (= "1" (System/getenv "TOL883_DEMO_LABELS")))
(def source-fixture-name (if demo? "demo-head-assignment-source.transit" "2023-gig-wash-steps.transit"))

(def steps
  (apply fx/effect :wash-step-effect {:targets ids :name "Wash step effect"}
         (fx/color [1.0 0.0 0.0] {:targets ids})
         (map-indexed (fn [i id]
                        (fx/intensity (fx/pulse {:period {:beats 4} :duty 0.25 :phase (- (/ i 4.0)) :high 0.6})
                                      {:targets [id]})) ids)))

(def cue
  {:id :wash-steps :name "Wash steps" :version 1 :effect-id :wash-step-effect :effect-version 1
   :selector {:fixture-ids ids}})

(def fixture-relative-effect
  (-> steps (assoc :id :position-wash-effect :name "Position wash effect")
      (assoc-in [:outputs 1 :value] (fx/position :x))))

(def refused-cue (assoc cue :id :position-wash :name "Position wash" :effect-id :position-wash-effect))

(defn write! [directory name content]
  (let [temp (io/file directory (str name ".tmp"))]
    (spit temp content)
    (Files/move (.toPath temp) (.toPath (io/file directory name))
                (into-array StandardCopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))))

(defn source-export []
  (let [runtime (show/create-runtime
                 {:model (-> (gig/model)
                             (cond-> demo? (assoc :show-id :demo-source)
                                     demo? (update-in [:rig :fixtures]
                                                      (fn [fixtures]
                                                        (mapv #(if (some #{(:id %)} ids)
                                                                 (assoc % :name (str "Demo " (name (:id %)))) %)
                                                              fixtures))))
                             (update :registry registry/publish :effects steps)
                             (update :registry registry/publish :effects
                                     (-> steps (assoc :version 2) (assoc-in [:outputs 1 :value] (fx/expression 0.5))))
                             (update :registry registry/publish :effects fixture-relative-effect)
                             (update :registry registry/publish :cues cue)
                             (update :registry registry/publish :cues refused-cue))
                  :recovery false})]
    (try (show/export-show-source runtime)
         (finally (show/stop! runtime)))))

(def preserved-keys [:rig :registry :epoch :revision :instances :settings :control])

(def repatch-id :tube-5-head-1)

(def repatch-address 401)

(defn repatch! [runtime address]
  (let [before (show/snapshot runtime)
        rig (:rig before)
        proposed (update rig :fixtures #(mapv (fn [fixture]
                                                 (cond-> fixture (= repatch-id (:id fixture)) (assoc :address address))) %))
        ack (deref (show/submit! runtime :rig proposed) 8000 ::pending)
        after (show/snapshot runtime)]
    (assert (= :accepted (:status ack)) (pr-str ack))
    (assert (= (:epoch before) (:epoch after)))
    (assert (= (:pixel-layouts rig) (get-in after [:rig :pixel-layouts])))
    (assert (= address (:address (some #(when (= repatch-id (:id %)) %) (get-in after [:rig :fixtures])))))
    (prn :repl-repatch {:head repatch-id :address address :epoch (:epoch after) :same-layouts true})))

(let [[path] *command-line-args*
      directory (io/file path)
      source (source-export)
      _ (write! directory source-fixture-name source)
      model (cond-> (assoc-in (showcase/model) [:transport :playing?] false)
              demo? (assoc :show-id :demo-target))
      estimate (assignment/query (assoc model :runtime-id "preflight")
                                {:source source :cue-id (:id cue) :target-layouts destinations :limit 6})
      refusal (assignment/query (assoc model :runtime-id "preflight")
                                 {:source source :cue-id (:id refused-cue) :target-layouts destinations :limit 6})
      expected-spans (into {} (map (fn [{:keys [id pixels universe address color-layout]}]
                                     (assert (= :rgbw color-layout))
                                     [id [{:universe universe :start address :end (+ address (* 4 pixels) -1)}]]))
                           (filter #(contains? (set layouts) (:id %)) (get-in model [:rig :pixel-layouts])))
      report (get-in estimate [:result :candidates 0 :report])
      _ (assert (= 1 (get-in estimate [:source :cue :effect-version])))
      _ (assert (= :blocks (get-in estimate [:result :default])))
      _ (assert (= :blocks-need-fixture-independent-outputs (get-in refusal [:result :reason])))
      _ (assert (= expected-spans (into {} (map (juxt :target-layout-id :dmx-spans)) report))
                (pr-str {:reference expected-spans :report report}))
      _ (write! directory "expected-spans.json" (json/write-str {:spans expected-spans :report report}))
      runtime (show/start! {:model model :frame-rate 10 :workspace-options nil :recovery false})
      web (studio/listen! runtime {:host "127.0.0.1" :port 0})
      durable-state #(select-keys (:model (show/export-show runtime)) preserved-keys)
      before (durable-state)
      original-address (:address (some #(when (= repatch-id (:id %)) %) (get-in before [:rig :fixtures])))
      expected-state (atom before)
      actions {"repatch" #(repatch! runtime repatch-address)
               "restore" #(repatch! runtime original-address)}
      verify-unchanged! (fn []
                          (let [after (durable-state)
                                unchanged (= @expected-state after)]
                            (prn :target {:unchanged-since-last-repl-edit unchanged :capture-only true
                                          :show-id (:show-id model) :revision (:revision after)})
                            (assert unchanged (pr-str {:changed (filterv #(not= (get @expected-state %) (get after %)) preserved-keys)}))))]
  (try
    (prn :source {:type :show-export :cue (get-in estimate [:source :cue]) :bytes (count source)})
    (prn :reference {:head-assignments destinations :spans expected-spans :refusal (get-in refusal [:result :reason])})
    (write! directory "ready" (str (:port web)))
    (loop [last-step nil]
      (when-not (.exists (io/file directory "stop"))
        (let [action (io/file directory "request")
              step (when (.exists action) (slurp action))]
          (if (and step (not= step last-step))
            (do (try (verify-unchanged!)
                     ((get actions step))
                     (reset! expected-state (durable-state))
                     (write! directory "receipt" (str step " ok"))
                     (catch Throwable error
                       (write! directory "receipt" (str step " failed " (ex-message error)))
                       (throw error)))
                (recur step))
            (do (Thread/sleep 25) (recur last-step))))))
    (verify-unchanged!)
    (finally ((:stop! web)) (show/stop! runtime) (shutdown-agents))))

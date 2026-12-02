(ns tolglow.perf.weighted-membership-jfr
  "Count inclusive weighted-show sites in scheduler render stacks."
  (:import [jdk.jfr.consumer RecordingFile RecordedEvent RecordedFrame]))

(defn- stack-names [^RecordedEvent event]
  (when-let [stack (.getStackTrace event)]
    (mapv (fn [^RecordedFrame f] (.getName (.getType (.getMethod f)))) (.getFrames stack))))

(defn- in-stack? [names pattern] (boolean (some #(re-find pattern %) names)))

(defn- tally [path]
  (let [sites {:spatial-advance #"tolglow\.spatial\$advance$"
               :physical-observe #"afterglow\.spatial\$observe$"
               :origin-membership #"afterglow\.spatial\.geometry\$fixtures_in$"
               :origin-events #"afterglow\.spatial\$append_transitions$"
               :weighted-field #"afterglow\.spatial\.field\$sample_volume$"
               :weighted-positions #"afterglow\.spatial\.field\$position_weights$"
               :radial-beam #"afterglow\.spatial\.beam\$radial_beam$"
               :beam-reader #"afterglow\.spatial\.beam\$compact_observer"
               :render-frame #"afterglow\.render\.frame\$resolve_contributions"}]
    (with-open [file (RecordingFile. (.toPath (java.io.File. ^String path)))]
      (loop [counts {}]
        (if-not (.hasMoreEvents file)
          counts
          (let [event (.readEvent file)
                event-type (.getName (.getEventType event))]
            (recur
             (if (#{"jdk.ExecutionSample" "jdk.ObjectAllocationSample"} event-type)
               (let [names (stack-names event)]
                 (if (in-stack? names #"afterglow\.output\.scheduler\$render_slot_BANG_$")
                   (reduce-kv (fn [counts site pattern]
                                (if (in-stack? names pattern) (update-in counts [event-type site] (fnil inc 0)) counts))
                              (update-in counts [event-type :scheduled-render] (fnil inc 0)) sites)
                   counts))
               counts))))))))

(defn -main [path]
  (prn (tally path)))

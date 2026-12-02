(require '[clojure.data.json :as json]
         '[tolglow.cue-timing :as cue-timing]
         '[tolglow.launch-prep-test :as fixtures]
         '[tolglow.show :as show]
         '[tolglow.show.launch-prep :as prep]
         '[tolglow.spatial :as spatial])

(defn verify! [expected observed description]
  (when-not (= expected observed)
    (throw (ex-info description {:expected expected :observed observed}))))

(def make-model @#'fixtures/show-model)

(def launches @#'fixtures/launches)

(defn queue-receipt [context tasks]
  (let [{:keys [requests submitted prepared batch]} @(:state context)]
    {:worker-tasks-waiting (count @tasks)
     :coalesced-batches-waiting (if batch 1 0)
     :launches-in-pending-batch (count (:commands batch))
     :launches-waiting-for-preparation (count (or requests submitted))
     :ready-results (count prepared)
     :counts (prep/counts context)}))

(defn sha256 [value]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (format "%064x" (java.math.BigInteger. 1 (.digest digest (.getBytes (pr-str value) "UTF-8"))))))

(defn replay [mode]
  (let [prepared? (not= :inline mode)
        repaired? (= :repaired mode)
        tasks (atom [])
        entered-old (promise) release-old (promise)
        entered-new (promise) release-new (promise)
        worker (atom nil)
        preparation-bases (atom [])
        checkpoints (atom {})
        edits (atom [])
        packet (atom nil)
        frames (atom [])
        near (launches "near" {:beats 1})
        far (launches "far" {:bars 1})
        make-preparation spatial/prepare-launch
        rt (show/create-runtime
            {:model (make-model) :workspace-options nil :workers 2
             :effect-log! (fn [_])
             :prepare-launches (when prepared? #(swap! tasks conj %))
             :sink {:send! (fn [universes _]
                             (reset! packet
                                     (into (sorted-map)
                                           (map (fn [[universe bytes]]
                                                  [universe (mapv #(bit-and % 255) bytes)]))
                                           universes)))}})
        context (:launch-prep rt)
        model #(-> rt :state deref :model)
        step! (fn [t]
                (show/tick! rt t)
                (swap! frames conj {:time-ms t :beat (get-in (model) [:transport :beat])
                                    :output @packet
                                    :instances (vec (sort-by :order (vals (:instances (model)))))}))
        tick-range! (fn [from to] (doseq [t (range from (inc to) 25)] (step! t)))
        mark! (fn [id] (when context (swap! checkpoints assoc id (queue-receipt context tasks))))
        instrument! (fn [model command index]
                      (when (= "far-0" (:command-id command))
                        (let [basis (get-in model [:registry :cues :pair :selector :fixture-ids])]
                          (case (count (swap! preparation-bases conj basis))
                            1 (do (deliver entered-old true)
                                  (verify! true (deref release-old 15000 false) "Release the original batch"))
                            2 (when repaired?
                                (deliver entered-new true)
                                (verify! true (deref release-new 15000 false) "Release the newest batch"))
                            nil)))
                      (make-preparation model command index))]
    (try
      (with-redefs [spatial/prepare-launch instrument!]
        (step! 0)
        (doseq [command (into far near)] (show/submit! rt command))
        (step! 25)
        (mark! :scheduled)
        (when prepared?
          (let [[scheduled] (reset-vals! tasks [])
                thread (Thread. ^Runnable (first scheduled))]
            (verify! 1 (count scheduled) "One initial worker task")
            (reset! worker thread)
            (.setDaemon thread true)
            (.start thread)
            (verify! true (deref entered-old 5000 false) "Worker enters the first preparation")
            (mark! :worker-blocked)))
        (doseq [[t fixture] (map vector (range 50 250 25) (cycle [:rgb-1 :rgb-6]))]
          (let [receipt (show/submit! rt {:op :cue/put :cue {:id :pair :effect-id :dim
                                                           :selector {:fixture-ids [fixture]}}})]
            (step! t)
            (let [ack (:status (deref receipt 1000 nil))]
              (verify! :accepted ack "Each cue edit is accepted")
              (swap! edits conj {:time-ms t :fixture fixture :status ack}))))
        (mark! :after-eight-edits)
        (tick-range! 250 500)
        (mark! :after-near-boundary)
        (when prepared?
          (deliver release-old true)
          (if repaired?
            (do (verify! true (deref entered-new 5000 false) "Newest work reaches the worker")
                (mark! :old-completion-observed)
                (deliver release-new true))
            (do (.join ^Thread @worker 10000)
                (verify! false (.isAlive ^Thread @worker) "Original worker returns")
                (mark! :old-completion-observed)
                (let [[scheduled] (reset-vals! tasks [])]
                  (doseq [task scheduled] (task)))))
          (.join ^Thread @worker 10000)
          (verify! false (.isAlive ^Thread @worker) "Preparation finishes before the far boundary")
          (mark! :before-far-boundary))
        (tick-range! 525 2100)
        (mark! :after-far-boundary)
        (let [receipts (fn [commands] (mapv #(cue-timing/receipt (model) (:command-id %)) commands))
              landed (fn [commands]
                       (let [receipts (receipts commands)
                             ids (into #{} (keep :instance-id) receipts)
                             frame (first (filter #(some (comp ids :id) (:instances %)) @frames))
                             target (first (filter #(and (= :pair (:cue-id %)) (ids (:id %))) (:instances frame)))]
                         {:frame-ms (:time-ms frame) :beat (:beat frame)
                          :instance-ids (into [] (keep :instance-id) receipts)
                          :finalized-statuses (frequencies (map :status receipts))
                          :pair-targets (:targets target)
                          :receipts receipts}))]
          {:edit-receipts @edits :checkpoints @checkpoints :worker-bases @preparation-bases
           :near (landed near) :far (landed far)
           :counts (when context (prep/counts context)) :frames @frames}))
      (finally
        (deliver release-old true)
        (deliver release-new true)
        (when @worker (.join ^Thread @worker 10000))
        (show/stop! rt)))))

(defn report [mode tolglow afterglow]
  (let [inline (replay :inline)
        work (replay mode)
        repaired? (= :repaired mode)
        after-edits (get-in work [:checkpoints :after-eight-edits])
        after-old (get-in work [:checkpoints :old-completion-observed])
        packets (mapv :output (:frames work))
        inline-packets (mapv :output (:frames inline))]
    (verify! (:frames inline) (:frames work) "Every capture frame and instance matches inline")
    (verify! (select-keys inline [:near :far]) (select-keys work [:near :far]) "Grid receipts match inline")
    (verify! 11 (get-in work [:checkpoints :after-near-boundary :counts :not-ready]) "The blocked worker leaves the near burst inline")
    (verify! 11 (get-in work [:counts :installed]) "The far burst uses preparation")
    (verify! [:rgb-6] (get-in work [:far :pair-targets]) "The final cue basis is used")
    (verify! (if repaired? [0 1 0] [8 0 11])
             [(:worker-tasks-waiting after-edits) (:coalesced-batches-waiting after-edits)
              (:ready-results after-old)]
             "The queue and obsolete publication match the exercised revision")
    (verify! (if repaired? 2 9) (count (:worker-bases work)) "Number of bases actually prepared")
    {:mode mode :tolglow tolglow :afterglow afterglow :java (System/getProperty "java.version")
     :work (dissoc work :frames)
     :comparison {:frames (count packets)
                  :dmx-bytes (reduce + (for [packet packets [_ bytes] packet] (count bytes)))
                  :inline-sha256 (sha256 inline-packets) :prepared-sha256 (sha256 packets)
                  :dmx-equal (= inline-packets packets)
                  :receipts-and-instances-equal true}}))

(let [status (try
               (let [[mode tolglow afterglow] *command-line-args*]
                 (json/pprint (report (keyword mode) tolglow afterglow))
                 (flush)
                 0)
               (catch Throwable error
                 (.printStackTrace error System/err)
                 1)
               (finally (shutdown-agents)))]
  (System/exit status))

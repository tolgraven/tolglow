(require '[tolglow.connections :as connections]
         '[tolglow.demo :as demo]
         '[tolglow.persistence :as persistence]
         '[tolglow.rehearsal.passage :as passage]
         '[tolglow.repl.sessions :as repl-sessions]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as signals]
         '[tolglow.signal-tracks.recorder :as recorder])

(def mib (* 1024 1024))

(defn check! [condition description]
  (when-not condition (throw (ex-info description {}))))

(defn await! [result description]
  (let [value (deref result 15000 ::timeout)]
    (check! (not= value ::timeout) description)
    value))

(defn count-bytes [source]
  (alength (.getBytes ^String source java.nio.charset.StandardCharsets/UTF_8)))

(defn bundle [id notes rows]
  (let [track {:id "audio/rms" :source :port :kind :audio :unit :normalized
               :range [0.0 1.0] :address {:signal :rms :transport :audio}
               :rows (mapv (fn [index] [(* index 0.25) (* index 125.0) 0.5 1.0]) (range rows))
               :dropped 0 :truncated? false}
        hash (signals/content-hash track)
        recording (:recording (signals/finish
                                (signals/new-recording {:id id :attached-to {:kind :rehearsal-take :notes notes}})))]
    {:recording (assoc-in recording [:tracks "audio/rms"] hash)
     :tracks {hash track}}))

(defn near-limit-race []
  (let [runtime (show/create-runtime {:model (assoc-in (demo/model) [:extensions ::padding]
                                                     (.repeat "λ" (quot (* 15 mib) 2)))
                                      :workspace-options nil})
        first-bundle (bundle "first" (.repeat "a" (- mib 32768)) 1)
        second-bundle (bundle "second" (.repeat "b" (- mib 28672)) 1)]
    (try
      (let [before (count-bytes (show/export-show-source runtime))
            first-submit (future (recorder/store! runtime first-bundle))
            second-submit (future (show/submit! runtime :signal-tracks {:op "put" :bundle second-bundle}))
            first-receipt (await! first-submit "First submission did not return")
            second-receipt (await! second-submit "Second submission did not return")]
        (show/tick! runtime 0.0)
        (let [receipts (mapv #(await! % "Admission receipt did not return") [first-receipt second-receipt])
              [accepted] (filter #(= :accepted (:status %)) receipts)
              [rejected] (filter #(= :rejected (:status %)) receipts)
              source (show/export-show-source runtime)
              after (count-bytes source)
              stored (recorder/bundle runtime (:id accepted))
              restored (show/create-runtime {:workspace-options nil})]
          (check! (= {:accepted 1 :rejected 1} (frequencies (map :status receipts))) "Expected exactly one accepted write")
          (check! (re-find #"16 MiB UTF-8" (:message rejected "")) "Expected a full save size error")
          (check! (<= (- (* 16 mib) 32768) after (* 16 mib)) "Expected a near-limit backup that fits")
          (try
            (let [receipt (show/submit! restored :import {:source source})]
              (show/tick! restored 0.0)
              (let [restore (await! receipt "Restore did not finish")
                    matches? (= stored (recorder/bundle restored (:id accepted)))]
                (check! (and (= :accepted (:status restore)) matches?) "Restored recording differed")
                {:before-utf8-bytes before :after-utf8-bytes after :receipts receipts
                 :restore-status (:status restore) :restored-bundle-matches? matches?}))
            (finally (show/stop! restored)))))
      (finally (show/stop! runtime)))))

(defn concurrent-edit []
  (let [runtime (show/create-runtime {:model (assoc-in (demo/model) [:extensions ::padding] (.repeat "x" (* 14 mib)))
                                      :workspace-options nil})
        original persistence/check-prepared-signal-save!
        entered (promise)
        release (promise)
        attempts (atom [])]
    (try
      (with-redefs [persistence/check-prepared-signal-save!
                    (fn [model output cache]
                      (let [counted (count (swap! attempts conj {:owner-lock? (Thread/holdsLock (:lock runtime))
                                                                :thread (.getName (Thread/currentThread))}))]
                        (original model output cache)
                        (when (= 1 counted)
                          (deliver entered true)
                          (await! release "First check was never released"))))]
        (let [receipt (recorder/store! runtime (bundle "edit-race" (.repeat "x" mib) 1))]
          (show/tick! runtime 0.0)
          (await! entered "First full save check did not finish")
          (let [edit (show/submit! runtime :settings {:scope ::edit :values {:notes (.repeat "é" (* 768 1024))}})]
            (show/tick! runtime 25.0)
            (let [edit-ack (await! edit "Edit did not commit")]
              (deliver release true)
              (let [import-ack (await! receipt "Import did not finish")
                    present? (some? (recorder/bundle runtime "edit-race"))]
                (check! (= :accepted (:status edit-ack)) "The edit did not commit")
                (check! (re-find #"16 MiB UTF-8" (:message import-ack "")) "The pre-edit size check was reused")
                (check! (and (not present?) (= [false false] (mapv :owner-lock? @attempts))) "Size work held the owner or changed the store")
                {:edit-receipt edit-ack :put-receipt import-ack :size-checks @attempts
                 :recording-present? present? :show-utf8-bytes (count-bytes (show/export-show-source runtime))})))))
      (finally (deliver release true) (show/stop! runtime)))))

(defn scheduled-check []
  (let [entered (promise)
        release (promise)
        publishing (promise)
        packets (atom #{})
        checks (atom [])
        original persistence/check-prepared-signal-save!
        runtime (show/start! {:model (passage/model 120) :workspace-options nil :recovery false :frame-rate 40}
                             (constantly {:send! (fn [_ frame]
                                                   (when (realized? entered)
                                                     (when (>= (count (swap! packets conj frame)) 3)
                                                       (deliver publishing true))))}))
        bundle (bundle "scheduled" "rehearsal" 4096)]
    (try
      (with-redefs [persistence/check-prepared-signal-save!
                    (fn [model output cache]
                      (let [counted (count (swap! checks conj {:owner-lock? (Thread/holdsLock (:lock runtime))
                                                              :frame (:frame-number model)}))]
                        (original model output cache)
                        (when (= 1 counted)
                          (deliver entered true)
                          (await! release "Scheduled check was never released"))))]
        (let [receipt (recorder/store! runtime bundle)]
          (await! entered "Scheduled worker did not size the save")
          (await! publishing "The sink did not see three distinct frames while sizing was held")
          (let [published-before-release (vec (sort @packets))
                pending? (not (realized? receipt))]
            (deliver release true)
            (let [ack (await! receipt "Scheduled put did not finish")
                  stored (recorder/bundle runtime "scheduled")]
              (check! pending? "Receipt resolved before the check completed")
              (check! (and (= :accepted (:status ack)) (= bundle stored)) "Scheduled recording was not admitted")
              (check! (every? (comp false? :owner-lock?) @checks) "A size check held the lighting owner")
              {:put-receipt ack :rows (count (:rows (signals/track stored "audio/rms")))
               :checked-frames @checks :pending-before-release? pending?
               :published-before-release published-before-release}))))
      (finally (deliver release true) (show/stop! runtime)))))

(defn concurrent-save-resource-edit []
  (let [runtime (show/create-runtime {:workspace-options nil})
        initial (count-bytes (show/export-show-source runtime))
        limit (+ initial 10000)
        checked (promise)
        edited (promise)
        original connections/save-basis
        samples (atom 0)
        editor (future
                 (try
                   (await! checked "Admission never reached the final resource read")
                   (let [scratch (repl-sessions/set-scratch! (show/repls runtime) "main" "saved" (.repeat "x" 8000))]
                     (deliver edited (count (:source scratch))))
                   (catch Exception failure (deliver edited failure))))]
    (try
      (with-redefs [persistence/max-document-characters limit
                    connections/save-basis
                    (fn [owner]
                      (let [sample (original owner)]
                        (when (= 2 (swap! samples inc))
                          (deliver checked true)
                          (check! (= 8000 (await! edited "Scratch writer did not return")) "Scratch edit did not apply"))
                        sample))]
        (let [receipt (recorder/store! runtime (bundle "scratch-edit" (.repeat "y" 4000) 1))]
          (show/tick! runtime 0.0)
          (let [ack (await! receipt "Signal write did not return")
                present? (some? (recorder/bundle runtime "scratch-edit"))
                after (count-bytes (show/export-show-source runtime))]
            (check! (and (= :rejected (:status ack)) (not present?) (<= after limit)) "Stale resource size proof was reused")
            {:before-utf8-bytes initial :test-limit-bytes limit :scratch-bytes @edited
             :put-receipt ack :recording-present? present? :after-utf8-bytes after :basis-samples @samples})))
      (finally (future-cancel editor) (show/stop! runtime)))))

(try
  (prn :near-limit-race (near-limit-race))
  (prn :concurrent-edit (concurrent-edit))
  (prn :scheduled (scheduled-check))
  (prn :concurrent-save-resource-edit (concurrent-save-resource-edit))
  (finally (shutdown-agents)))

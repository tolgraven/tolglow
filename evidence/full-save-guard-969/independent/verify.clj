(require '[tolglow.connections :as connections]
         '[tolglow.demo :as demo]
         '[tolglow.persistence :as persistence]
         '[tolglow.repl.sessions :as repl]
         '[tolglow.show :as show]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder])

(defn byte-count [source] (alength (.getBytes ^String source java.nio.charset.StandardCharsets/UTF_8)))

(let [rt (show/create-runtime {:model (demo/model) :workspace-options nil})
      base (byte-count (show/export-show-source rt))
      limit (+ base 10000)
      recording (:recording (tracks/finish (tracks/new-recording {:id "probe" :attached-to {:kind :rehearsal-take :notes (.repeat "a" 4000)}})))
      bundle {:recording recording :tracks {}}
      original connections/save-basis
      captures (atom 0)
      compare-captured (promise)
      owner-edited (promise)
      editor (future
               (deref compare-captured 10000 nil)
               (let [result (repl/set-scratch! (show/repls rt) "main" "owner-change" (.repeat "b" 8000))]
                 (deliver owner-edited (count (:source result)))))]
  (try
    (with-redefs [persistence/max-document-characters limit
                  connections/save-basis
                  (fn [connections]
                    (let [sample (original connections)]
                      (when (= 2 (swap! captures inc))
                        (deliver compare-captured true)
                        (assert (= 8000 (deref owner-edited 10000 nil))))
                      sample))]
      (let [reply (recorder/store! rt bundle)
            _ (show/tick! rt 0.0)
            ack (deref reply 10000 :timeout)
            save-error (try (show/export-show-source rt) nil
                            (catch Exception e (ex-message e)))]
        (println {:before-bytes base :limit limit :basis-samples @captures :scratch-bytes @owner-edited
                  :put-receipt ack :present? (boolean (recorder/bundle rt "probe"))
                  :next-save-error save-error})
        (assert (= :rejected (:status ack)))
        (assert (nil? save-error))
        (assert (re-find #"16 MiB UTF-8" (:message ack "")))
        (assert (nil? (recorder/bundle rt "probe")))))
    (println {:actual-after-bytes (byte-count (show/export-show-source rt))})
    (finally (future-cancel editor) (show/stop! rt))))

(defn bundle [id]
  {:recording (:recording (tracks/finish (tracks/new-recording {:id id :attached-to {:kind :rehearsal-take}})))
   :tracks {}})

(let [rt (show/create-runtime {:model (demo/model) :workspace-options nil})
      original persistence/check-prepared-signal-save!
      attempts (atom 0)]
  (try
    (with-redefs [persistence/check-prepared-signal-save!
                  (fn [model output cache]
                    (original model output cache)
                    (show/tick! rt (double (swap! attempts + 25))))]
      (let [reply (recorder/store! rt (bundle "frame-only-churn"))
            _ (show/tick! rt 0.0)
            ack (deref reply 10000 :timeout)]
        (println :frame-only-churn {:frames (quot @attempts 25) :receipt ack
                                    :present? (boolean (recorder/bundle rt "frame-only-churn"))})
        (assert (= :stale-save-basis (get-in ack [:details :signal-tracks/error])))
        (assert (= 8 (quot @attempts 25)))))
    (finally (show/stop! rt))))

(let [rt (show/create-runtime {:model (demo/model) :workspace-options nil})
      other (show/create-runtime {:model (assoc (demo/model) :show-id "new") :workspace-options nil})
      original persistence/check-prepared-signal-save!
      entered (promise)
      resume (promise)]
  (try
    (let [backup (show/export-show-source other)]
      (with-redefs [persistence/check-prepared-signal-save!
                    (fn [model output cache]
                      (original model output cache)
                      (when (deliver entered true) (deref resume 10000 nil)))]
        (let [old-reply (recorder/store! rt (bundle "old-epoch"))]
          (show/tick! rt 0.0)
          (assert (true? (deref entered 10000 false)))
          (let [restore (show/submit! rt :import {:source backup})]
            (show/tick! rt 25.0)
            (assert (= :accepted (:status (deref restore 10000 :timeout))))
            (let [new-reply (recorder/store! rt (bundle "new-epoch"))]
              (show/tick! rt 50.0)
              (let [old-waited (not (realized? old-reply)) new-waited (not (realized? new-reply))]
                (deliver resume true)
                (let [old (deref old-reply 10000 :timeout) new (deref new-reply 10000 :timeout)]
                  (println :restore-lane {:old-waited old-waited :new-waited new-waited :old old :new new
                                          :old-present? (boolean (recorder/bundle rt "old-epoch"))
                                          :new-present? (boolean (recorder/bundle rt "new-epoch"))})
                  (assert (= :rejected (:status old)))
                  (assert (= :accepted (:status new))))))))))
    (finally (deliver resume true) (show/stop! rt) (show/stop! other))))

(shutdown-agents)

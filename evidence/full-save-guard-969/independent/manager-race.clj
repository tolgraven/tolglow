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
        (assert (= :accepted (:status ack)))
        (assert (re-find #"16 MiB UTF-8" save-error))))
    (println {:actual-after-bytes (byte-count (show/export-show-source rt))})
    (finally (future-cancel editor) (show/stop! rt))))
(shutdown-agents)

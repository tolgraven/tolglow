(require '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.show.recovery :as recovery]
         '[tolglow.signal-tracks :as tracks]
         '[tolglow.signal-tracks.recorder :as recorder]
         '[tolglow.transit :as wire])

(defn check-archived-load [file store-dir expected]
  (let [rt (show/create-runtime {:workers 1 :workspace-options nil
                                 :sink {:send! (fn [_ _]) :close! (fn [])}
                                 :signal-tracks {:directory store-dir}})]
    (try
      (let [receipt (show/load-show! rt (str file))]
        (show/tick! rt 125.0)
        (assert (= :accepted (:status (deref receipt 5000 nil)))))
      (let [recordings (recorder/recordings rt)]
        (assert (= (vec (repeat 2 expected)) (mapv :stored? recordings)))
        (assert (= (if expected 2 0) (count (keep #(recorder/bundle rt (:id %)) recordings))))
        (prn :archived-reader (.getName file) :configured-store (boolean store-dir)
             :stored? (mapv :stored? recordings)))
      (finally (show/stop! rt)))))

(let [[fixture-directory input] *command-line-args*
      dir (io/file fixture-directory)
      backup (io/file dir "manual.show")
      configured-store (io/file dir "configured-store")
      auto-directory (io/file dir "auto-work")
      original (wire/decode (slurp input))
      originals [original (assoc-in original [:recording :id] "ordered-second")]
      rt (show/create-runtime {:workers 1 :workspace-options nil
                               :sink {:send! (fn [_ _]) :close! (fn [])}
                               :signal-tracks {:directory configured-store}})
      capture! #(#'show/capture-checkpoint rt)
      publish! (fn [_ replace!] (replace!))
      owner (recovery/start! (recovery/options {:enabled? false :directory auto-directory})
                             true capture! publish!)]
  (try
    (assert (not (.exists backup)) "Write the fixture in a fresh directory")
    (show/tick! rt 0.0)
    (doseq [[index bundle] (map-indexed vector originals)]
      (let [receipt (recorder/store! rt bundle)]
        (show/tick! rt (* 125.0 (inc index)))
        (assert (= :accepted (:status (deref receipt 5000 nil))))))
    (show/save-show! rt (str backup))
    (#'recovery/autosave! owner capture! publish!)
    (let [auto-file (io/file (get-in (recovery/status owner) [:last-saved :path]))
          show-model (:model @(:state rt))
          refs (tracks/references show-model)]
      (assert (.exists auto-file))
      (assert (not (.exists (io/file (str auto-file ".signal-tracks")))))
      (assert (= (count refs) 2))
      (assert (= (set (map (fn [ref] (str (subs (:hash ref) 7) ".edn")) (vals refs)))
                 (set (.list (io/file (str backup ".signal-tracks"))))
                 (set (.list configured-store))))
      (io/copy auto-file (io/file dir "recovery.transit"))
      (prn {:archived-writer :ok
            :manual-file (.length backup)
            :auto-file (.length auto-file)
            :reference-ids (sort (keys refs))
            :reference-sizes (into (sorted-map) (map (fn [[id ref]] [id (:bytes ref)])) refs)
            :manual-sidecars (sort (.list (io/file (str backup ".signal-tracks"))))
            :auto-sidecars []})
      (check-archived-load backup nil true)
      (check-archived-load auto-file nil false)
      (check-archived-load auto-file configured-store true))
    (finally (recovery/close! owner) (show/stop! rt))))
(shutdown-agents)

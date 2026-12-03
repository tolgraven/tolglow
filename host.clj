(require '[clojure.java.io :as io]
         '[clojure.data.json :as json]
         '[tolglow.audio-lfo :as lfo]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])

(defn marker [filename] (io/file (System/getenv "CONTROL") filename))

(defn write-result [name result]
  (let [temp (marker (str name ".tmp"))]
    (spit temp (json/write-str result))
    (assert (.renameTo temp (marker name)))))

(def config {:lfo-id :wash :name "Wash envelope"
             :config {:curve :linear :window {:bars 3} :morph {:beats 4/3} :band :low-mid}})
(def lfo-path [:audio-lfos :lfos :wash])

(let [model (lfo/configure (demo/model) config)
      model (update-in model lfo-path lfo/commit
                       {:status :ok :seq 1 :shape [0.0 0.8 0.9 0.2]} 0.0 (get-in model [:transport :meter]))
      original (get-in model lfo-path)
      original-shape (lfo/shape-at original 0.5)
      runtime (show/create-runtime {:model model :recovery false :workspace-options nil :workers 1
                                    :sink {:description {:type :preview} :send! (fn [_ _])}})
      app (studio/listen! runtime {:host "127.0.0.1" :port 0})
      read-lfo #(get-in @(:state runtime) (into [:model] lfo-path))]
  (try
    (assert (and (not= (:to original) original-shape) (not= (:from original) original-shape)))
    (show/tick! runtime 0)
    (write-result "ready.json" {:port (:port app)})
    (loop [repl-edited? false]
      (when-not (.exists (marker "stop"))
        (let [edit? (and (not repl-edited?) (.exists (marker "update-repl")))]
          (when edit?
            (let [ack (show/submit! runtime :command {:op :audio-lfo/configure :lfo-id :wash
                                                      :config {:on-silence :release}
                                                      :command-id "lfo-period-repl-edit"})]
              (show/tick! runtime 250)
              (assert (= :accepted (:status (deref ack 2000 nil))))
              (write-result "repl.json" {:policy (get-in (read-lfo) [:config :on-silence])})))
          (doseq [[flag beats] [["near-unit" {:beats 9007199254740993/9007199254740992}]
                                ["replace-morph" {:bars 4}]]
                  :when (and (.exists (marker flag)) (not (.exists (marker (str flag ".json")))))]
            (let [ack (show/submit! runtime :command {:op :audio-lfo/configure :lfo-id :wash
                                                      :config {:morph beats} :command-id flag})]
              (show/tick! runtime 250)
              (assert (= :accepted (:status (deref ack 2000 nil))))
              (write-result (str flag ".json") {:morph (pr-str (get-in (read-lfo) [:config :morph]))})))
          (show/tick! runtime 250)
          (let [result (read-lfo)
                cfg (:config result)]
            (when (and (= 0.4 (:smoothing cfg)) (not (.exists (marker "applied.json"))))
              (write-result "applied.json"
                {:smoothing (:smoothing cfg) :policy (:on-silence cfg)
                 :morph (pr-str (:morph cfg)) :window (pr-str (:window cfg))
                 :exactRatio (ratio? (get-in cfg [:morph :beats]))
                 :sameMorph (= (select-keys original [:from :to :morph-start-beat :morph-beats])
                               (select-keys result [:from :to :morph-start-beat :morph-beats]))
                 :sameShape (= original-shape (lfo/shape-at result 0.5))}))
            (when (and (= 0.45 (:smoothing cfg)) (not (.exists (marker "followed.json"))))
              (write-result "followed.json" {:morph (pr-str (:morph cfg)) :window (pr-str (:window cfg))
                                            :smoothing (:smoothing cfg)}))
            (when (and (= {:bars 2} (:morph cfg)) (not (.exists (marker "preset.json"))))
              (write-result "preset.json" {:morph (pr-str (:morph cfg)) :window (pr-str (:window cfg))
                                           :policy (:on-silence cfg)})))
          (Thread/sleep 50)
          (recur (or repl-edited? edit?)))))
    (finally ((:stop! app)) (show/stop! runtime) (shutdown-agents))))

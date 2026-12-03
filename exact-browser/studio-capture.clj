(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[clojure.java.shell :as shell]
         '[tolglow.show :as show]
         '[tolglow.show.look-test]
         '[tolglow.studio :as studio])

(let [archive (io/file (.getParentFile (io/file *file*)) ".studio-release.tar")]
  (when-not (.exists archive)
    (let [copy (shell/sh "tar" "-C" "resources/studio" "-cf" (str archive)
                         "js" "compute/runtime" "preview.js" "preview-worker.js" "airplay.js")]
      (assert (zero? (:exit copy)) (:err copy)))))

(defn emit! [data]
  (println (str "LOOK-PREVIEW-QA " (json/write-str data)))
  (flush))

(defn submit! [runtime time payload]
  (let [reply (show/submit! runtime :command payload)]
    (show/tick! runtime time)
    (assert (= :accepted (:status (deref reply 2000 nil))))))

(let [packets (atom [])
      model (-> ((ns-resolve 'tolglow.show.look-test 'capture-model))
                (assoc-in [:settings :lighting-activity :enabled?] false)
                (assoc-in [:settings :lighting-budget :enabled?] false))
      runtime (show/create-runtime {:model model :workers 2 :recovery false :workspace-options nil
                                    :sink {:description {:type :preview}
                                           :send! (fn [universes _]
                                                    (swap! packets conj
                                                           (into (sorted-map)
                                                                 (map (fn [[u data]] [u (mapv #(bit-and 255 %) data)]))
                                                                 universes)))}})
      web (studio/listen! runtime {:host "127.0.0.1" :port 0})
      input (java.io.BufferedReader. *in*)]
  (try
    (submit! runtime 0 {:op :cue/launch :cue-id :movers :command-id "launch-moving-baseline"})
    (show/tick! runtime 125)
    (let [state @(:state runtime)
          sent @packets
          forecast (show/hypothetical-look runtime [{:id :wash}] {:offsets [{:bars 1}]})
          bytes (show/hypothetical-frame runtime [{:id :wash}] {:offsets [{:bars 1}]})
          predicted (mapv #(bit-and 255 %) (get-in bytes [:universes 1]))]
      (assert (= "ok" (get forecast "status")))
      (assert (identical? state @(:state runtime)))
      (assert (= (show/look runtime) (get forecast "baseline")))
      (emit! {:port (:port web) :forecast forecast :baselinePacket (get (peek sent) 1)
              :candidatePacket predicted})
      (assert (= "launch" (.readLine input)))
      (assert (identical? state @(:state runtime)))
      (assert (= sent @packets))
      (submit! runtime 125 {:op :cue/launch :cue-id :wash :command-id "launch-measured-wash"})
      (show/tick! runtime 2125)
      (let [committed (show/look runtime)
            actual (get (peek @packets) 1)]
        (assert (= predicted actual))
        (assert (= (dissoc committed "frame") (dissoc (get forecast "candidate") "frame")))
        (emit! {:committed committed :actualPacket actual :previewPackets 0}))
      (assert (= "pause" (.readLine input)))
      (submit! runtime 2125 {:op :transport/set :transport {:playing? false} :command-id "pause-preview-clock"})
      (emit! {:refusal (show/hypothetical-look runtime [{:id :wash}] {:offsets [{:bars 1}]})})
      (.readLine input))
    (finally ((:stop! web)) (show/stop! runtime) (shutdown-agents))))

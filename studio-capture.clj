(require '[clojure.data.json :as json]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.studio.web :as web])
(import '[java.util.concurrent LinkedBlockingQueue])

(defn fixture [name & args]
  (apply (requiring-resolve (symbol "tol958-fixture" name)) args))

(defn wait-for-stop-ingress! [runtime]
  (let [queue ^LinkedBlockingQueue (:queue runtime)
        deadline (+ (System/nanoTime) 10000000000)]
    (loop []
      (when-not (some #(= :schedule/cancel (get-in % [:payload :op])) (seq (.toArray queue)))
        (when (> (System/nanoTime) deadline)
          (throw (ex-info "Browser stop never entered the owner queue" {})))
        (Thread/sleep 5)
        (recur)))))

(defn save-status! [control runtime captures]
  (let [view (show/timeline runtime)
        [frame packet] (peek @captures)
        word (+ (* 256 (bit-and 255 (aget ^bytes packet 18)))
                (bit-and 255 (aget ^bytes packet 19)))]
    (spit (io/file control "status.json")
          (json/write-str (web/json-data {:time-ms (:time-ms view)
                                        :beat (:beat view)
                                        :ramps (:ramps view)
                                        :owner-frame frame
                                        :dmx-u16 word})))))

(defn record! [control case-map]
  (assert case-map "Choose a curve from the owner capture fixture")
  (let [captures (atom [])
        runtime (show/create-runtime {:model (fixture "model" (:id case-map) (:from case-map))
                                      :sink (fixture "sink" captures)
                                      :workspace-options nil})
        stop-file (io/file control "shutdown")
        step-file (io/file control "step.edn")]
    (try
      (let [instance-id (fixture "start-cue!" runtime)
            server (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (spit (io/file control "port") (:port server))
          (loop [last-ms 0]
            (when-not (.isFile stop-file)
              (if (.isFile step-file)
                (let [{:keys [at pending-stop?]} (edn/read-string (slurp step-file))]
                  (assert (and (>= at last-ms) (zero? (mod at 25))))
                  (when pending-stop? (wait-for-stop-ingress! runtime))
                  (doseq [ms (range (+ last-ms 25) (inc at) 25)]
                    (if (= ms 2000)
                      (fixture "start-ramp!" runtime instance-id case-map)
                      (show/tick! runtime ms)))
                  (save-status! control runtime captures)
                  (io/delete-file step-file)
                  (recur at))
                (do (Thread/sleep 10) (recur last-ms)))))
          (finally ((:stop! server)))))
      (finally (show/stop! runtime)))))

(let [[fixture-file & cases] *command-line-args*]
  (load-file fixture-file)
  (try
    (doseq [[control-path id] (partition 2 cases)]
      (let [directory (io/file control-path)
            case-map (some #(when (= id (:id %)) %) @(resolve 'tol958-fixture/cases))]
        (.mkdirs directory)
        (record! directory case-map)))
    (finally (shutdown-agents))))

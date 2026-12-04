(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.output :as output]
         '[tolglow.persistence :as persistence]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.studio.web :as web])

(import '[java.security MessageDigest])

(defn sha [file]
  (format "%064x" (BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256")
                                           (java.nio.file.Files/readAllBytes (.toPath (io/file file)))))))

(defn request [port path payload]
  (let [url (.toURL (java.net.URI. (str "http://127.0.0.1:" port path)))
        connection (.openConnection url)]
    (.setConnectTimeout connection 3000)
    (.setReadTimeout connection 10000)
    (.setRequestProperty connection "Accept" "application/json")
    (when payload
      (.setRequestMethod connection "POST")
      (.setDoOutput connection true)
      (.setRequestProperty connection "Content-Type" "application/json")
      (with-open [writer (io/writer (.getOutputStream connection))]
        (json/write payload writer)))
    (try
      (assert (= 200 (.getResponseCode connection)))
      (with-open [reader (io/reader (.getInputStream connection))]
        (json/read reader :key-fn keyword))
      (finally (.disconnect connection)))))

(let [out (io/file (first *command-line-args*))
      checkpoint (io/file out "saved.transit")
      runtime (show/start! {:workspace-options nil :frame-rate 15
                            :recovery {:directory (io/file out "recovery") :enabled? false}}
                           (constantly nil))
      listener (studio/listen! runtime {:host "127.0.0.1" :port 0})
      port (:port listener)
      get-state #(request port "/api/state" nil)
      identity [:runtime-id :show-id :epoch]]
  (try
    (show/save-show! runtime checkpoint)
    (let [first-state (get-state)
          saved (persistence/read-string (slurp checkpoint))
          digest (sha checkpoint)
          reply (request port "/api/show/checkpoints/restore"
                         (assoc (select-keys first-state identity) :kind "named"))
          reloaded (get-state)]
      (assert (= "accepted" (:status reply)))
      (assert (= (select-keys first-state [:runtime-id :show-id :rig])
                 (select-keys reloaded [:runtime-id :show-id :rig])))
      (assert (= (inc (:epoch first-state)) (:epoch reloaded) (:epoch reply)))
      (assert (= digest (sha checkpoint)))
      (assert (= :main (get-in saved [:model :show-id])))
      (assert (nil? (:room-shader-plan saved)))
      (println (json/write-str (web/json-data
        {:first (select-keys first-state identity) :reloaded (select-keys reloaded identity)
         :checkpoint-bytes (.length checkpoint) :checkpoint-sha256 digest
         :fixtures (count (get-in reloaded [:rig :fixtures])) :checkpoint-keys (sort (keys saved))
         :reply (select-keys reply [:status :epoch]) :sink "capture, no device opener"}))))
    (finally
      ((:stop! listener))
      (show/stop! runtime))))

(require '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.show.recovery :as recovery]
         '[tolglow.studio :as studio]
         '[tolglow.video.source :as source])

(defn run-preview! [directory ready-path opens-path]
  (let [config {:kind :feed :file "saved-feed.tgvf"}
        archived (show/create-runtime {:workspace-options nil :model (assoc-in (demo/model) [:settings :video :sources :saved-feed] config)})
        open-source source/open
        show-id (:show-id (show/snapshot archived))
        id (str (System/currentTimeMillis) "-" (random-uuid))
        file (io/file (recovery/show-directory directory show-id) (str "timeline-" id ".transit"))]
    (try (recovery/write-source! file (show/export-show-source archived))
         (finally (show/stop! archived)))
    (spit opens-path "")
    (with-redefs [source/open (fn [id config roots]
                                (if (:file config)
                                  (do (spit opens-path (str (name id) "\n") :append true)
                                      (source/test-pattern id {:width 320 :height 180}))
                                  (open-source id config roots)))]
      (let [runtime (show/start! {:workspace-options nil :workers 1
                                  :recovery {:directory directory :enabled? false}})
            listener (studio/listen! runtime {:port 0})]
        (try
          (spit ready-path (json/write-str {:origin (str "http://127.0.0.1:" (:port listener)) :checkpoint id}))
          @(promise)
          (finally ((:stop! listener)) (show/stop! runtime)))))))

(apply run-preview! *command-line-args*)

(require '[clojure.test :as t]
         '[ring.adapter.jetty :as jetty]
         '[tolglow.demo :as demo]
         '[tolglow.persistence :as persistence]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.timeline :as timeline]
         '[tolglow.timeline-test :as timeline-test]
         '[tolglow.timeline.zoom :as zoom])

(def source {:adapter :repl :session-id "long-window-proof"})
(def meter {:beats-per-bar 7/2 :bars-per-phrase 1})

(defn old-show [transport]
  (let [model (demo/model)]
    (pr-str {:schema-version 2
             :model (cond-> (update model :transport transport)
                      (contains? model :extensions) (update :extensions dissoc (peek timeline/window-path)))})))

(defn step! [rt payload]
  (let [receipt (show/submit! rt (assoc payload :source source))]
    (show/tick! rt 0)
    (deref receipt 10000 ::timeout)))

(defn open! [rt source]
  (let [receipt (show/submit! rt :import {:source source})]
    (show/tick! rt 0)
    (deref receipt 10000 ::timeout)))

(defn sample [rt]
  (let [{:keys [meter request window epoch]} (show/timeline rt)]
    {:meter meter :request request :window (select-keys window [:bars :phrases :past-beats :future-beats])
     :epoch epoch :wider-enabled (some? (zoom/zoom request meter :out))}))

(defn check-studio! [rt]
  (let [server (jetty/run-jetty (studio/handler rt) {:host "127.0.0.1" :port 0 :join? false})
        requests [[timeline/query-id timeline/follow-options] [timeline/query-id {:bars 400}] [timeline/query-id {:phrases 256}]]]
    (try
      (let [client (#'timeline-test/connect server "long-window-proof&view=queries")]
        (try
          (let [before (#'timeline-test/await-view client nil :baseline (constantly true))]
            (#'timeline-test/send-control client {:op :queries :queries requests})
            (let [after (#'timeline-test/await-view client before :custom-meter-queries
                          (fn [view] (every? #(get-in view [:subscriptions % :value :window]) requests)))]
              (doseq [[_ request :as query] requests]
                (let [studio (get-in after [:subscriptions query :value])
                      repl (show/timeline rt request)]
                  (t/is (= repl studio))
                  (prn :studio-window request :meter (:meter studio)
                       :window (select-keys (:window studio) [:bars :phrases :past-beats :future-beats]))))))
          (finally (.abort ^java.net.http.WebSocket (:socket client)))))
      (finally (.stop server)))))

(t/deftest legacy-shows-and-long-custom-meter-windows
  (let [rt (show/create-runtime {:model (demo/model) :workspace-options nil :serial-effects? true})
        at-400 (show/create-runtime {:model (demo/model) :timeline-window {:bars 400}
                                    :workspace-options nil :serial-effects? true})
        old-default (old-show #(dissoc % :meter))
        old-custom (old-show #(assoc % :meter meter))]
    (try
      (t/is (nil? (get-in (persistence/read-string old-default) [:model :transport :meter])))
      (t/is (= meter (get-in (persistence/read-string old-custom) [:model :transport :meter])))
      (let [opened (open! rt old-default)]
        (t/is (= :accepted (:status opened)) (pr-str opened))
        (t/is (= {:beats-per-bar 4 :bars-per-phrase 4} (:meter (sample rt))))
        (t/is (= {:phrases 256} (:request (step! rt {:op :timeline/zoom :steps -99}))))
        (t/is (= 1024 (get-in (sample rt) [:window :bars])))
        (prn :older-no-meter (sample rt)))
      (let [restored (open! rt old-custom)]
        (t/is (= :accepted (:status restored)) (pr-str restored))
        (t/is (= meter (:meter (sample rt))))
        (t/is (= {:phrases 256} (:request (sample rt))))
        (t/is (= 256 (get-in (sample rt) [:window :bars])))
        (t/is (= {:phrases 256} (:request (step! rt {:op :timeline/zoom :steps -99}))))
        (t/is (false? (:wider-enabled (sample rt))))
        (let [direct (:window (show/timeline rt {:bars 400}))]
          (t/is (= 400 (:bars direct)))
          (t/is (== 1400 (:future-beats direct)))
          (t/is (= {:phrases 256} (:request (sample rt))))
          (prn :older-custom-meter (sample rt) :explicit-read (select-keys direct [:bars :past-beats :future-beats]))))
      (check-studio! rt)
      (t/is (= :accepted (:status (open! at-400 old-custom))))
      (t/is (= {:bars 400} (:request (sample at-400))))
      (check-studio! at-400)
      (let [before (sample at-400)
            closer (step! at-400 {:op :timeline/zoom :steps 1})
            wider (step! at-400 {:op :timeline/zoom :steps -1})]
        (t/is (= {:phrases 256} (:request closer) (:request wider)))
        (prn :startup-override-before before :after-zoom-in-and-out (sample at-400)))
      (finally (show/stop! rt) (show/stop! at-400)))))

(let [result (t/run-tests 'user)]
  (shutdown-agents)
  (System/exit (if (t/successful? result) 0 1)))

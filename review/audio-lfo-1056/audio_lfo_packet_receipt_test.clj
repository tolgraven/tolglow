(ns tolglow.audio-lfo-packet-receipt-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.audio-lfo-test]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.modulation-host-test]))

(deftest emit-dimmer-packet-receipt
  (let [replay (ns-resolve 'tolglow.audio-lfo-test 'retune-replay)]
    (doseq [[arm delayed?] [["control" false] ["delayed" true]]]
      (let [{:keys [held resumed received fresh-start fresh]} (replay delayed?)]
        (println "TOL1056_PACKET" arm held resumed (name (:status received)) (:commits received)
                 fresh-start (get-in fresh [:last :seq]))))))

(deftest studio-and-repl-share-the-extraction-fence
  (let [runtime (ns-resolve 'tolglow.audio-lfo-test 'capture-runtime)
        at! (ns-resolve 'tolglow.audio-lfo-test 'at!)
        extracted-shape (ns-resolve 'tolglow.audio-lfo-test 'extracted-shape)
        post! (ns-resolve 'tolglow.studio.modulation-host-test 'post-history!)
        request! (ns-resolve 'tolglow.studio.modulation-host-test 'history-request)
        rt (runtime)
        app (studio/handler rt)
        configure (fn [band] {:op :audio-lfo/configure :lfo-id :bass :config {:band band :points 8}})
        view #(first (get-in (request! app :get nil {}) [:body :audio-lfos]))
        table [0.0 0.25 0.5 0.75 1.0 0.75 0.5 0.25]]
    (try
      (at! rt 0.0 :command (configure :full))
      (is (= :full (get-in (view) [:config :band])))
      (let [{:keys [shape-specs! shapes!]} (show/audio-callbacks rt)
            original (:bass (shape-specs!))
            post-band! (fn [ms band]
                         (let [response (post! rt app (configure band) {} ms)]
                           (is (= [200 :accepted] [(:status response) (get-in response [:body :status])]))
                           (is (= band (get-in (view) [:config :band])))))]
        (post-band! 10.0 :bass)
        (post-band! 20.0 :full)
        (shapes! {:bass (extracted-shape original table 2 {:end-beat 8.0})})
        (show/tick! rt 30.0)
        (is (= {:status :waiting :commits 0} (select-keys (view) [:status :commits])))
        (shapes! {:bass (extracted-shape (:bass (shape-specs!)) table 1 {:end-beat 8.0})})
        (show/tick! rt 40.0)
        (is (= {:status :ok :commits 1 :to table} (select-keys (view) [:status :commits :to])))
        (println "TOL1056_STUDIO" :waiting :ok))
      (finally (show/stop! rt)))))

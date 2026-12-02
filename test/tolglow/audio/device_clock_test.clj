(ns tolglow.audio.device-clock-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.audio-lfo :as lfo]
            [tolglow.audio.capture :as capture]
            [tolglow.audio.fixtures :as fixtures]))

(defn- run-source [config source-clock total-frames pcm delay window-specs]
  (let [now (volatile! 0.0)
        frames (volatile! 0)
        reads (volatile! [])
        opened (volatile! nil)
        blocks (volatile! [])
        windows (atom [])
        rate (:sample-rate config)
        clock (fn [] {:time-ms @now :beat (/ @now 500.0) :bpm 120.0
                      :meter {:beats-per-bar 4} :playing? true :source :manual})
        manager (capture/create-manager
                 {:now-ms #(deref now)
                  :open-source! (fn [settings]
                                  (vreset! opened settings)
                                  {:started-at-ms 0.0 :sample-clock source-clock
                                   :read! (fn [^bytes out offset length]
                                            (let [start @frames
                                                  n (min (quot length 2) (- total-frames start))]
                                              (if (pos? n)
                                                (do
                                                  (when pcm
                                                    (System/arraycopy ^bytes pcm (int (mod (* start 2) (alength ^bytes pcm)))
                                                                      out offset (* n 2)))
                                                  (vswap! reads conj (quot length 2))
                                                  (vswap! frames + n)
                                                  (vreset! now (+ (* 1000.0 (/ @frames rate)) (delay (count @reads))))
                                                  (* n 2))
                                                -1)))
                                   :close! (fn [])})})
        observe (fn [_]
                  (let [{:keys [waveform timing-valid?]} (capture/status manager)]
                    (vswap! blocks conj [(:generation waveform) timing-valid?])))]
    (try
      (let [started (capture/start! manager config {:events! (constantly true) :clock! clock :features! observe
                                                     :shape-specs! (constantly window-specs)
                                                     :shapes! #(swap! windows conj (:cycle %))})
            result (deref (:result started) 20000 {:status :timeout})]
        {:result result :status (capture/status manager) :opened @opened
         :reads @reads :blocks @blocks :windows @windows})
      (finally (capture/close! manager)))))

(deftest existing-configured-block-sizes-still-start-and-complete
  (doseq [[rate limit] [[8000.0 400] [48000.0 1024]]
          requested [1 480 1024 16384] source-clock [:device :host]]
    (testing (str source-clock " with " requested " frames requested at " rate " Hz")
      (let [config {:default? true :sample-rate rate :channels 1 :block-frames requested}
            effective (if (= :device source-clock) (min requested limit) requested)
            frames (+ requested 37)
            {:keys [status result opened reads]} (run-source config source-clock frames nil (constantly 0.05) nil)]
        (is (= :completed (:status result)))
        (is (= requested (:block-frames opened) (get-in status [:config :block-frames])))
        (is (= frames (:sample-counter status) (get-in status [:metrics :frames])))
        (is (= effective (first reads)))
        (is (every? #(<= % effective) reads))
        (when (= :device source-clock)
          (is (= effective (get-in status [:metrics :clock-drift :block-frames]))))))))

(deftest a-clock-clamp-cannot-stop-the-capture-or-shape-an-interrupted-window
  (let [rate 48000.0
        config {:default? true :sample-rate rate :channels 1 :block-frames 480}
        pcm (fixtures/pcm16-bytes (fixtures/passage :dry-sine {:bpm 120.0 :bars 1}))
        specs (lfo/extractor-specs (lfo/configure {:transport {:beat 0.0 :bpm 120.0 :playing? true}}
                                                  {:lfo-id :cycle :config {:extract :cycle :band :full}}))
        {:keys [result status blocks windows]}
        (run-source config :device (* 1100 480) pcm #(if (= 638 %) 0.05 4.0) specs)
        by-index (into {} (map (juxt #(get-in % [:window :index]) identity)) windows)]
    (is (= :completed (:status result)))
    (is (= [[1 true] [2 false] [2 true]] (subvec blocks 636 639)))
    (is (= 1 (get-in status [:metrics :clock-drift :clamps])))
    (is (nil? (get by-index 3)) "the interrupted window was discarded")
    (is (= :ok (get-in by-index [4 :status])) "the next whole window was shaped")))

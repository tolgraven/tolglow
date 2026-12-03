(ns tolglow.audio.capture-overflow-independent-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.audio.capture :as audio]
            [tolglow.audio.capture-test :refer [pcm]]))

(def ^:private config {:default? true :sample-rate 8000.0 :channels 2 :block-frames 8})

(defn- frames [n level]
  (pcm (repeat (* 2 n) level) false))

(defn- capture [reads]
  (let [pending (atom (seq reads)) trace (atom []) events (atom []) features (atom [])
        clocks (atom 0) closed (atom 0)
        manager (audio/create-manager
                 {:now-ms (constantly 20.0)
                  :open-source!
                  (fn [_]
                    {:started-at-ms 0.0
                     :read! (fn [buffer offset length]
                              (let [[next-read] (swap-vals! pending next)
                                    {:keys [^bytes data] :as report} (first next-read)
                                    n (if data (alength data) (:bytes report -1))]
                                (swap! trace conj [offset length n])
                                (when data
                                  (when (> n length)
                                    (throw (ex-info "Fixture exceeded remaining read size" {:size n :length length})))
                                  (System/arraycopy data 0 buffer offset n))
                                (assoc (dissoc report :data) :bytes n)))
                     :close! #(swap! closed inc)})})]
    (try
      (let [handle (audio/start! manager config
                                 {:events! #(swap! events into %)
                                  :features! #(swap! features conj %)
                                  :clock! #(do (swap! clocks inc) {:beat 0.0 :bpm 120.0 :time-ms 0.0})})
            result (deref (:result handle) 3000 {:status :timeout})]
        {:result (select-keys result [:status :error])
         :status (audio/status manager) :waveform (audio/waveform manager)
         :read-offsets (mapv first @trace) :clock-calls @clocks :close-count @closed
         :events @events :features @features})
      (finally (audio/close! manager)))))

(defn- receipt [{:keys [result status read-offsets] :as probe}]
  (merge (select-keys status [:timing-valid? :sample-counter])
         (select-keys (:metrics status) [:frames :blocks :possible-overflows :dropped-input-frames :discarded-input-frames])
         {:outcome (:status result) :error (get-in result [:error :code]) :read-offsets read-offsets
          :start-time-ms (get-in probe [:waveform :start-time-ms])
          :rms (mapv :rms (get-in probe [:waveform :bins]))}))

(deftest repeated-unknown-warnings-discard-each-prefix-including-a-zero-read
  (let [probe (capture [{:data (frames 2 16384)}
                        {:bytes 0 :possible-overflow? true}
                        {:data (frames 3 24576) :possible-overflow? true}
                        {:data (frames 1 8192) :possible-overflow? true}
                        {:data (frames 7 8192)}])
        actual (receipt probe)]
    (println "TOL1060 repeated" (pr-str actual))
    (is (= {:outcome :completed :error nil :timing-valid? false :sample-counter 13
            :frames 8 :blocks 1 :possible-overflows 1 :dropped-input-frames 0 :discarded-input-frames 5
            :start-time-ms 0.625 :rms [0.25] :read-offsets [0 8 0 12 4 0]} actual))
    (is (= [0 1] ((juxt :clock-calls :close-count) probe)))
    (is (false? (get-in probe [:waveform :timing-valid?])))))

(deftest known-and-unknown-loss-count-frames-once-and-keep-their-own-metrics
  (let [probe (capture [{:data (frames 2 16384)}
                        {:data (frames 2 16384) :dropped-frames 5 :possible-overflow? true}
                        {:data (frames 3 -24576) :possible-overflow? true}
                        {:data (frames 1 -8192) :dropped-frames 7}
                        {:data (frames 7 -8192)}])
        actual (receipt probe)]
    (println "TOL1060 mixed" (pr-str actual))
    (is (= {:outcome :completed :error nil :timing-valid? false :sample-counter 27
            :frames 8 :blocks 1 :possible-overflows 1 :dropped-input-frames 12 :discarded-input-frames 7
            :start-time-ms 2.375 :rms [0.25] :read-offsets [0 8 8 12 4 0]} actual))
    (is (= [0 1] ((juxt :clock-calls :close-count) probe)))
    (is (false? (get-in probe [:waveform :timing-valid?])))))

(deftest eof-still-rejects-a-truncated-interleaved-frame-after-an-aligned-warning
  (let [probe (capture [{:data (frames 2 16384)}
                        {:data (pcm [8192] false) :possible-overflow? true}])
        actual (receipt probe)]
    (println "TOL1060 truncated" (pr-str actual))
    (is (= [:error :truncated-pcm [0 8 2]] ((juxt :outcome :error :read-offsets) actual)))
    (is (= [0 0] ((juxt :frames :blocks) actual)))
    (is (empty? (:rms actual)))
    (is (empty? (:features probe)))
    (is (empty? (:events probe)))
    (is (= 1 (:close-count probe)))))

(deftest a-zero-byte-warning-cannot-split-an-interleaved-frame
  (let [probe (capture [{:data (pcm [8192] false)}
                        {:bytes 0 :possible-overflow? true}])
        actual (receipt probe)]
    (println "TOL1060 unaligned" (pr-str actual))
    (is (= [:error :unaligned-gap [0 2]] ((juxt :outcome :error :read-offsets) actual)))
    (is (= [0 0] ((juxt :frames :blocks) actual)))
    (is (empty? (:rms actual)))
    (is (= 1 (:close-count probe)))))

(deftest a-zero-byte-warning-before-eof-never-publishes-the-discarded-prefix
  (let [probe (capture [{:data (frames 2 16384)}
                        {:bytes 0 :possible-overflow? true}])
        actual (receipt probe)]
    (println "TOL1060 warning-then-eof" (pr-str actual))
    (is (= [:completed nil [0 8 0]] ((juxt :outcome :error :read-offsets) actual)))
    (is (= [0 0 0 2 1 2 false] ((juxt :frames :blocks :dropped-input-frames :discarded-input-frames
                                      :possible-overflows :sample-counter :timing-valid?) actual)))
    (is (empty? (:rms actual)))
    (is (= [0 1] ((juxt :clock-calls :close-count) probe)))))

(ns tolglow.integrations.phrase-capture-host-test
  "The show runtime owns the capture buffer: every owner cycle folds the
  committed model in, Capture reads the last bars, and Studio's HTTP routes
  run the same operation."
  (:require [afterglow.control.model :as control]
            [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [tolglow.integrations.phrase-clip :as clip]
            [tolglow.show :as show]
            [tolglow.studio :as studio])
  (:import [java.io ByteArrayInputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [javax.sound.midi MidiSystem]))

(def registry
  {:effects {:wash {:id :wash :version 1 :category :light
                    :params {:level {:type :number :default 0.0 :bounds [0.0 1.0]}}
                    :outputs {:dimmer {:op :param :key :level}}}}
   :cues {:wash {:id :wash :effect-id :wash :version 1}
          :second-wash {:id :second-wash :effect-id :wash :version 1}}})

(defn- runtime [options]
  (show/create-runtime
   (merge {:model (control/new-show {:show-id :capture-host :transport {:playing? true :beat 0.0 :bpm 120.0}
                                     :registry registry
                                     :rig {:fixtures [{:id :left :universe 1 :address 1 :channels {:dimmer 1}}]}})
           :sink {:send! (fn [_ _])} :workspace-options nil}
          options)))

(def performer {:adapter :repl :session-id "capture"})

(defn- at! [rt beat payload]
  (let [reply (show/submit! rt :command (assoc payload :source performer))]
    (show/tick! rt (long (* 500 beat)))
    (deref reply 1000 ::missing)))

(defn- perform! [rt]
  (show/tick! rt 0)
  (let [id (:instance-id (at! rt 1 {:op :cue/launch :cue-id :wash :launch {:mode :persistent :params {:level 0.25}}}))]
    (at! rt 2 {:op :param/set :instance-id id :param :level :value 0.5})
    (at! rt 3 {:op :instance/end :instance-id id})
    (doseq [b (range 3 8)] (show/tick! rt (* 500 b)))))

(deftest the-runtime-folds-each-cycle-and-captures-the-last-bars
  (let [rt (runtime {:phrase-capture {:bars 2}})]
    (try
      (perform! rt)
      (let [status (show/capture-action! rt :status {})]
        (is (= 2 (:bars status)))
        (is (= 3 (:retained-events status)))
        (is (pos? (get-in status [:cost :cycles])))
        (is (number? (get-in status [:cost :mean-us])) "the per-cycle cost is measured"))
      (let [{:keys [status phrase notes cues bars capture-id]} (show/capture-phrase! rt)]
        (is (= [:captured 1 2 1 [:wash]] [status capture-id bars notes cues]))
        (is (= {:length-beats 8
                :notes [{:id "n0" :cue-id :wash :start 1 :length 2 :params {:level 0.25}}]
                :lanes [{:cue-id :wash :param :level :points [{:beat 2 :value 0.5 :note "n0"}]}]}
               (clip/comparable phrase))))
      (testing "the Standard MIDI File of the last capture holds its note"
        (let [{:keys [filename bytes]} (show/capture-action! rt :smf {})
              clip (clip/smf->clip bytes {:channel 1 :length-beats 8})]
          (is (= "tolglow-capture-1.mid" filename))
          (is (= [[36 1 2]] (mapv (juxt :pitch :start :duration) (:notes clip))))
          (is (pos? (.getTickLength (MidiSystem/getSequence (ByteArrayInputStream. bytes)))))))
      (testing "capturing silence keeps the previous capture"
        (doseq [b (range 8 20)] (show/tick! rt (* 500 b)))
        (is (= :empty (:status (show/capture-phrase! rt))))
        (is (= 1 (get-in (show/capture-action! rt :status {}) [:last :capture-id]))))
      (finally (show/stop! rt)))))

(deftest capture-can-be-disabled
  (let [rt (runtime {:phrase-capture false})]
    (try
      (show/tick! rt 0)
      (is (thrown? clojure.lang.ExceptionInfo (show/capture-action! rt :status {})))
      (finally (show/stop! rt)))))

(defn- request
  ([app method uri] (request app method uri "{}"))
  ([app method uri body]
   (app (cond-> {:request-method method :uri uri :headers {"host" "localhost"}}
          (= :post method) (assoc :body (ByteArrayInputStream. (.getBytes ^String body "UTF-8")))))))

(defn- data [response] (json/read-str (:body response) :key-fn keyword))

(defn- capture-session [rt]
  {:runtime-id (:id rt) :expected-epoch (get-in @(:state rt) [:model :epoch])})

(defn- post-capture [app payload]
  (request app :post "/api/capture/capture" (json/write-str payload)))

(deftest studio-runs-the-same-capture
  (let [rt (runtime {})
        app (studio/handler rt)]
    (try
      (perform! rt)
      (let [captured (post-capture app (capture-session rt))
            status (request app :get "/api/capture")
            midi (request app :get "/api/capture/last.mid")]
        (is (= 200 (:status captured)) (pr-str captured))
        (is (= {:status "captured" :capture-id 1 :notes 1 :cues ["wash"]}
               (select-keys (data captured) [:status :capture-id :notes :cues])))
        (is (not (contains? (data captured) :phrase)) "the browser gets a summary; the phrase stays on the host")
        (is (= 1 (get-in (data status) [:last :capture-id])))
        (is (= 200 (:status midi)))
        (is (= "audio/midi" (get-in midi [:headers "Content-Type"])))
        (is (java.util.Arrays/equals ^bytes (:bytes (show/capture-action! rt :smf {})) ^bytes (:body midi))))
      (testing "bars beyond the buffer and malformed options are refused, and the last capture is kept"
        (doseq [options [{:bars 1000000} {:bars 0} {:bars "x"} {:end-beat -1} {:end-beat "q"}]]
          (is (= 400 (:status (post-capture app (merge (capture-session rt) options)))) options))
        (is (= 1 (get-in (data (request app :get "/api/capture")) [:last :capture-id]))))
      (finally (show/stop! rt)))))

(defn- with-checkpoint [exercise]
  (let [directory (.toFile (Files/createTempDirectory "studio-capture" (make-array FileAttribute 0)))
        checkpoint (io/file directory "initial.transit")
        rt (runtime {})]
    (try
      (show/tick! rt 0)
      (show/save-show! rt checkpoint)
      (exercise rt checkpoint)
      (finally
        (show/stop! rt)
        (doseq [file (reverse (file-seq directory))] (io/delete-file file))))))

(defn- restore! [rt checkpoint time-ms]
  (let [reply (show/load-show! rt checkpoint)]
    (show/tick! rt time-ms)
    (is (= :accepted (:status (deref reply 1000 ::missing))))))

(deftest studio-capture-rejects-a-post-from-before-restore
  (with-checkpoint
    (fn [rt checkpoint]
      (let [app (studio/handler rt)
            retired (capture-session rt)
            delayed-post #(post-capture app retired)]
        (restore! rt checkpoint 1)
        (let [current (capture-session rt)]
          (is (= (inc (:expected-epoch retired)) (:expected-epoch current)))
          (perform! rt)
          (let [before (data (request app :get "/api/capture"))
                delayed (delayed-post)
                wrong-runtime (post-capture app (assoc current :runtime-id "retired-runtime"))]
            (is (nil? (:last before)))
            (doseq [refused [delayed wrong-runtime]]
              (is (= [409 "stale-show-session"]
                     [(:status refused) (get-in (data refused) [:details :code])])))
            (doseq [unscoped [{} (dissoc current :runtime-id) (dissoc current :expected-epoch)
                              (assoc current :expected-epoch "1")]]
              (let [refused (post-capture app unscoped)]
                (is (= [400 "invalid-capture-session"]
                       [(:status refused) (get-in (data refused) [:details :code])]))))
            (is (= before (data (request app :get "/api/capture"))))
            (let [fresh (post-capture app current)]
              (is (= 200 (:status fresh)))
              (is (= ["captured" 1 1 ["wash"]]
                     ((juxt :status :capture-id :notes :cues) (data fresh))))
              (is (= 1 (get-in (data (request app :get "/api/capture")) [:last :capture-id])))
              (is (= 409 (:status (delayed-post))))
              (is (= 1 (get-in (data (request app :get "/api/capture")) [:last :capture-id]))))))))))

(deftest studio-capture-layout-allocation-does-not-block-the-show
  (with-checkpoint
    (fn [rt checkpoint]
      (let [app (studio/handler rt)
            session (capture-session rt)
            allocate clip/allocate-layout
            allocating (promise)
            release (promise)]
        (perform! rt)
        (with-redefs [clip/allocate-layout (fn [layout registry targets]
                                           (deliver allocating true)
                                           (when-not (deref release 5000 false)
                                             (throw (ex-info "Timed out waiting for restore" {})))
                                           (allocate layout registry targets))]
          (let [pending (future (post-capture app session))]
            (try
              (is (true? (deref allocating 5000 false)))
              (let [tick (future (show/tick! rt 3501) :ticked)]
                (is (= :ticked (deref tick 1000 ::missing))))
              (let [restore (future (restore! rt checkpoint 3502) :restored)]
                (is (= :restored (deref restore 1000 ::missing))))
              (finally (deliver release true)))
            (is (= 409 (:status (deref pending 5000 ::missing))))))
        (testing "the new epoch has no events before its first observer fold"
          (let [fresh (post-capture app (capture-session rt))]
            (is (= 200 (:status fresh)))
            (is (= "empty" (:status (data fresh))))
            (is (= [0 nil] ((juxt :captures :last) (data (request app :get "/api/capture")))))))))))

(deftest concurrent-studio-captures-extend-the-current-midi-layout
  (let [rt (runtime {})
        app (studio/handler rt)
        capture-at (fn [beat] (data (post-capture app (assoc (capture-session rt) :bars 1 :end-beat beat))))
        allocate clip/allocate-layout
        block-first? (atom true)
        allocating (promise)
        release (promise)]
    (try
      (show/tick! rt 0)
      (doseq [[beat cue-id] [[1 :wash] [5 :second-wash]]]
        (let [id (:instance-id (at! rt beat {:op :cue/launch :cue-id cue-id :launch {:mode :persistent}}))]
          (at! rt (+ beat 2) {:op :instance/end :instance-id id})))
      (with-redefs [clip/allocate-layout (fn [layout registry targets]
                                         (when (and (= [:wash] (:cues targets))
                                                    (compare-and-set! block-first? true false))
                                           (deliver allocating true)
                                           (when-not (deref release 5000 false)
                                             (throw (ex-info "Timed out waiting for second Capture" {}))))
                                         (allocate layout registry targets))]
        (let [first-take (future (capture-at 4))]
          (try
            (is (true? (deref allocating 5000 false)))
            (is (= [1 ["second-wash"]] ((juxt :capture-id :cues) (capture-at 8))))
            (finally (deliver release true)))
          (is (= [2 ["wash"]] ((juxt :capture-id :cues) (deref first-take 5000 ::missing))))
          (let [bytes (:bytes (show/capture-action! rt :smf {}))
                notes (:notes (clip/smf->clip bytes {:channel 1 :length-beats 4}))]
            (is (= [37] (mapv :pitch notes)) "the first cue must keep off the second cue's existing pitch"))))
      (finally (show/stop! rt)))))

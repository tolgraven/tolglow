(ns tolglow.show.recovery-test
  (:require [clojure.java.io :as io]
            [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [tolglow.application :as app]
            [tolglow.connections :as connections]
            [tolglow.demo :as demo]
            [tolglow.persistence :as persistence]
            [tolglow.show :as show]
            [tolglow.show.recovery :as recovery]
            [tolglow.studio :as studio]
            [tolglow.transit :as wire]
            [tolglow.video.hub :as video-hub]
            [tolglow.video.source :as video-source])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ScheduledThreadPoolExecutor TimeUnit]))

(defn- with-directory [f]
  (let [directory (.toFile (Files/createTempDirectory "tolglow-recovery-test-" (make-array FileAttribute 0)))]
    (try (f directory)
         (finally (doseq [file (reverse (file-seq directory))] (io/delete-file file))))))

(defn- await-result [predicate]
  (let [deadline (+ (System/nanoTime) 5000000000)]
    (loop []
      (or (predicate)
          (when (< (System/nanoTime) deadline)
            (Thread/sleep 10)
            (recur))))))

(deftest defaults-and-ineligible-write-preserve-the-last-good-file
  (is (= {:enabled? true :interval-ms 10000}
         (select-keys (recovery/options nil) [:enabled? :interval-ms])))
  (is (false? (:enabled? (recovery/options false))))
  (is (nil? (:timeline (recovery/options nil))))
  (is (= {:interval-ms 60000 :retain 20} (:timeline (recovery/options {:timeline {}}))))
  (doseq [timeline [true {:retain 65} {:interval-ms 0}]]
    (is (thrown? clojure.lang.ExceptionInfo (recovery/options {:timeline timeline}))))
  (with-directory
    (fn [directory]
      (let [file (io/file directory "show.transit")]
        (is (= (.getAbsolutePath file) (recovery/write-source! file "last-good")))
        (is (nil? (recovery/write-source! file "retired-generation" (constantly nil))))
        (is (= "last-good" (slurp file)))
        (is (= ["show.transit"] (mapv #(.getName %) (.listFiles directory))))))))

(deftest working-recovery-and-the-bookmarked-manual-save-load-independently
  (with-directory
    (fn [directory]
      (let [entered (promise) finish (promise) first-write? (atom true)
            manual (io/file directory "named.transit")
            write! recovery/write-source!]
        (with-redefs [recovery/write-source!
                      (fn [path source & [publish!]]
                        (when (and (= "recovery.transit" (.getName (io/file path)))
                                   (compare-and-set! first-write? true false))
                          (deliver entered true)
                          (deref finish 5000 nil))
                        (if publish! (write! path source publish!) (write! path source)))]
          (let [runtime (show/start! {:workspace-options nil :recovery {:directory directory :interval-ms 35}}
                                     (constantly nil))
                owner @(:recovery runtime)
                model #(-> @(:state runtime) :model)
                frame-number #(get (model) :frame-number 0)]
            (try
              (is (true? (deref entered 5000 false)))
              (let [frame (frame-number)]
                (show/save-show! runtime manual)
                (is (= :accepted (:status (deref (show/submit! runtime {:op :master/set :value 0.25}) 5000 {}))))
                (is (await-result #(> (frame-number) frame)))
                (is (nil? (:last-saved (show/recovery-status runtime)))))
              (deliver finish true)
              (let [id (:show-id (model))
                    recovery-file #(recovery/latest-file owner id :recovery)
                    stored-master #(some-> (recovery-file) slurp persistence/read-string :model :master)]
                (is (await-result #(= 0.25 (stored-master))))
                (recovery/close! owner)
                (is (= manual (recovery/latest-file owner id :named)))
                (is (thrown-with-msg? clojure.lang.ExceptionInfo #"reserved for show recovery"
                                      (show/save-show! runtime (recovery-file))))
                (is (nil? (recovery/latest-file owner :another-show :recovery)))
                (is (= :accepted (:status (deref (show/load-latest-show! runtime :named) 5000 {}))))
                (is (= 1.0 (:master (model))))
                (is (= :accepted (:status (deref (show/load-latest-show! runtime :recovery) 5000 {}))))
                (is (= 0.25 (:master (model)))))
              (finally (deliver finish true) (show/stop! runtime)))))))))

(deftest configured-startup-finds-checkpoints-after-reopening
  (with-directory
    (fn [directory]
      (let [named (io/file directory "named.transit")
            config (assoc (app/default-config) :web-server false
                          :show {:workspace-options nil :recovery {:directory directory :interval-ms 35}}
                          :show-state {})
            runtime (app/start! config)]
        (try
          (show/save-show! runtime named)
          (is (= :accepted (:status (deref (show/submit! runtime {:op :master/set :value 0.4}) 5000 {}))))
          (let [owner @(:recovery runtime)
                captured-master #(some-> (recovery/latest-file owner :main :recovery) slurp
                                          persistence/read-string :model :master)]
            (is (await-result #(= 0.4 (captured-master)))))
          (finally (app/stop! runtime)))
        (let [config (assoc-in config [:show :recovery :enabled?] false)
              reopened (app/start! (assoc-in config [:show-state :restore] :recovery))]
          (try
            (is (nil? (:executor @(:recovery reopened))))
            (is (= #{:recovery :named :prior} (:available (show/recovery-status reopened))))
            (is (= 0.4 (:master (show/snapshot reopened))))
            (let [working (recovery/latest-file @(:recovery reopened) :main :recovery)
                  different (show/create-runtime {:workspace-options nil :model (assoc (demo/model) :show-id :other)})]
              (try (show/save-show! different named) (finally (show/stop! different)))
              (is (= :rejected (:status @(show/load-latest-show! reopened :named))))
              (spit working "[\"~#cmap\"")
              (is (= :rejected (:status @(show/load-latest-show! reopened :recovery))))
              (is (= 0.4 (:master (show/snapshot reopened)))))
            (finally (app/stop! reopened))))))))

(deftest startup-restore-precedes-background-writes
  (with-directory
    (fn [directory]
      (let [show-options {:workspace-options nil :recovery {:directory directory :interval-ms 20}}
            runtime (show/start! show-options (constantly nil))]
        (try
          (is (= :accepted (:status @(show/submit! runtime {:op :master/set :value 0.3}))))
          (let [working #(recovery/latest-file @(:recovery runtime) :main :recovery)]
            (is (await-result #(= 0.3 (some-> (working) slurp persistence/read-string :model :master)))))
          (finally (show/stop! runtime)))
        (let [config {:init {:components [:show] :modules [:slow-init :show-state]}
                      :show show-options :slow-init true :show-state {:restore :recovery}}
              registry (assoc app/registry :slow-init
                              (fn [context _]
                                (let [starting (get-in context [:modules :show])]
                                  (Thread/sleep 150)
                                  (is (nil? (:last-saved (show/recovery-status starting)))))
                                {:value :ready}))
              reopened (app/start! config registry)]
          (try
            (is (= 0.3 (:master (show/snapshot reopened))))
            (is (await-result #(:last-saved (show/recovery-status reopened))))
            (finally (app/stop! reopened))))))))

(defn- checkpoint-master [runtime kind]
  (some-> (recovery/latest-file @(:recovery runtime) (:show-id (show/snapshot runtime)) kind)
          slurp persistence/read-string :model :master))

(defn- set-master! [runtime value]
  (is (= :accepted (:status (deref (show/submit! runtime {:op :master/set :value value}) 5000 {})))))

(deftest manual-save-protects-recovery-slots-through-symbolic-links
  (with-directory
    (fn [directory]
      (let [storage (io/file directory "storage")
            recovery-dir (io/file directory "recovery")
            relocated (io/file directory "prior.checkpoint")
            alias (io/file directory "alias-to-working.transit")
            attributes (make-array FileAttribute 0)]
        (.mkdir storage)
        (Files/createSymbolicLink (.toPath recovery-dir) (.toPath storage) attributes)
        (try
          (let [runtime (show/start! {:workspace-options nil :recovery {:directory recovery-dir :enabled? false}}
                                     (constantly nil))
                prior (#'recovery/checkpoint-file recovery-dir :main "prior.checkpoint")
                working (#'recovery/checkpoint-file recovery-dir :main "recovery.transit")
                ordinary (io/file (.getParentFile prior) "show.transit")]
            (try
              (set-master! runtime 0.3)
              (show/save-show! runtime relocated)
              (recovery/write-source! working (show/export-show-source runtime))
              (Files/createSymbolicLink (.toPath prior) (.toPath relocated) attributes)
              (Files/createSymbolicLink (.toPath alias) (.toPath working) attributes)
              (set-master! runtime 0.8)
              (doseq [path [prior alias]]
                (is (thrown-with-msg? clojure.lang.ExceptionInfo #"reserved for show recovery"
                                      (show/save-show! runtime path))))
              (is (Files/isSymbolicLink (.toPath prior)))
              (is (Files/isSymbolicLink (.toPath alias)))
              (is (= [0.3 0.3] (mapv #(checkpoint-master runtime %) [:prior :recovery])))
              (is (= (.getAbsolutePath ordinary) (show/save-show! runtime ordinary)))
              (is (= 0.8 (checkpoint-master runtime :named)))
              (finally (show/stop! runtime))))
          (finally (Files/deleteIfExists (.toPath recovery-dir))))))))

(deftest unresolved-prior-survives-new-autosaves-and-another-restart
  (with-directory
    (fn [directory]
      (let [options {:workspace-options nil :recovery {:directory directory :interval-ms 25}}
            config {:init {:components [:show] :modules [:inspect :show-state]}
                    :show options :inspect true :show-state {}}
            named (io/file directory "named.transit")
            before-autosave (atom [])
            before-modified (atom [])
            registry (assoc app/registry :inspect
                            (fn [context _]
                              (let [runtime (get-in context [:modules :show])]
                                (swap! before-autosave conj (mapv #(checkpoint-master runtime %) [:prior :recovery]))
                                (swap! before-modified conj (get-in (show/recovery-status runtime) [:checkpoints :prior :modified-at-ms])))
                              {:value :ready}))]
        (let [first-show (show/start! options (constantly nil))]
          (try
            (set-master! first-show 0.5)
            (show/save-show! first-show named)
            (set-master! first-show 0.3)
            (is (await-result #(= 0.3 (checkpoint-master first-show :recovery))))
            (is (nil? (checkpoint-master first-show :prior)))
            (finally (show/stop! first-show))))
        (let [second-show (app/start! config registry)]
          (try
            (is (= [[0.3 0.3]] @before-autosave))
            (is (= 1.0 (:master (show/snapshot second-show))))
            (is (await-result #(= 1.0 (checkpoint-master second-show :recovery))))
            (is (= 0.3 (checkpoint-master second-show :prior)))
            (is (= (first @before-modified) (get-in (show/recovery-status second-show) [:checkpoints :prior :modified-at-ms])))
            (is (= 0.5 (checkpoint-master second-show :named)))
            (let [owner @(:recovery second-show) prior (recovery/latest-file owner :main :prior)]
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"reserved for show recovery"
                                    (show/save-show! second-show prior))))
            (set-master! second-show 0.6)
            (is (await-result #(= 0.6 (checkpoint-master second-show :recovery))))
            (finally (app/stop! second-show))))
        (let [other (show/start! (assoc options :model (assoc (demo/model) :show-id :other)) (constantly nil))]
          (try
            (set-master! other 0.8)
            (is (await-result #(= 0.8 (checkpoint-master other :recovery))))
            (is (= #{:recovery} (:available (show/recovery-status other))))
            (is (false? (show/discard-prior-recovery! other)))
            (finally (show/stop! other))))
        (let [third-show (app/start! (assoc-in config [:show-state :restore] :prior) registry)]
          (try
            (is (= [[0.3 0.3] [0.3 0.6]] @before-autosave))
            (is (= 0.3 (:master (show/snapshot third-show))))
            (is (= 0.3 (checkpoint-master third-show :prior)))
            (is (true? (show/discard-prior-recovery! third-show)))
            (is (false? (show/discard-prior-recovery! third-show)))
            (is (nil? (checkpoint-master third-show :prior)))
            (is (= 0.5 (checkpoint-master third-show :named)))
            (is (await-result #(= 0.3 (checkpoint-master third-show :recovery))))
            (finally (app/stop! third-show))))))))

(deftest discard-before-the-first-write-survives-restart-and-allows-a-new-candidate
  (with-directory
    (fn [directory]
      (let [options {:workspace-options nil :recovery {:directory directory :interval-ms 25}}
            inspect (assoc-in options [:recovery :enabled?] false)]
        (let [runtime (show/start! options (constantly nil))]
          (try
            (set-master! runtime 0.3)
            (is (await-result #(= 0.3 (checkpoint-master runtime :recovery))))
            (finally (show/stop! runtime))))
        (let [runtime (show/start! inspect (constantly nil))]
          (try
            (is (= 0.3 (checkpoint-master runtime :prior)))
            (is (true? (show/discard-prior-recovery! runtime)))
            (is (nil? (checkpoint-master runtime :prior)))
            (is (= 0.3 (checkpoint-master runtime :recovery)))
            (finally (show/stop! runtime))))
        (let [runtime (show/start! (assoc options :defer-recovery? true) (constantly nil))]
          (try
            (is (nil? (checkpoint-master runtime :prior)))
            (is (= :accepted (:status (deref (show/load-latest-show! runtime :recovery) 5000 {}))))
            (is (= 0.3 (:master (show/snapshot runtime))))
            (set-master! runtime 0.7)
            (show/activate-recovery! runtime)
            (is (await-result #(= 0.7 (checkpoint-master runtime :recovery))))
            (is (nil? (checkpoint-master runtime :prior)))
            (finally (show/stop! runtime))))
        (let [runtime (show/start! inspect (constantly nil))]
          (try
            (is (= 0.7 (checkpoint-master runtime :prior)))
            (finally (show/stop! runtime))))))))

(deftest checkpoint-wire-format-preserves-the-current-show-id
  (with-directory
    (fn [directory]
      (doseq [id ["venue/east" :venue/east]]
        (let [runtime (show/start! {:model (assoc (demo/model) :show-id id) :workspace-options nil
                                    :recovery {:directory directory :enabled? false}} (constantly nil))]
          (try
            (show/save-show! runtime (io/file directory "named.transit"))
            (set-master! runtime 0.3)
            (let [handler (studio/handler runtime)
                  view (json/read-str (:body (handler {:request-method :get :uri "/api/show/checkpoints"}))
                                      :key-fn keyword)
                  identity (select-keys view [:runtime-id :show-id :epoch])
                  request {:request-method :post :uri "/api/show/checkpoints/restore"}
                  alternate (if (keyword? id) "venue/east" :venue/east)]
              (is (= "venue/east" (:show-id identity)))
              (is (= 400 (:status (handler (assoc request :headers {"content-type" "application/transit+json"
                                                                    "x-tolglow-form" "studio-v1"}
                                                          :body (java.io.StringReader.
                                                                 (wire/encode (assoc identity :kind :named :show-id alternate))))))))
              (is (= 200 (:status (handler (assoc request :headers {"content-type" "application/json"}
                                                          :body (java.io.StringReader.
                                                                 (json/write-str (assoc identity :kind "named"))))))))
              (is (= 1.0 (:master (show/snapshot runtime)))))
            (finally (show/stop! runtime))))))))

(deftest prior-restore-read-survives-the-first-working-file-replacement
  (with-directory
    (fn [directory]
      (let [options (recovery/options {:directory directory :interval-ms 20})
            commit! (fn [_ replace!] (replace!))
            before (recovery/start! options true (constantly {:show-id :test :source "previous"}) commit!)]
        (try
          (is (await-result #(:last-saved (recovery/status before))))
          (finally (recovery/close! before)))
        (let [after (recovery/start! options false (constantly {:show-id :test :source "working"}) commit!)
              reads (atom [])]
          (try
            (is (= "previous"
                   (recovery/read-prior after :test
                     (fn [file]
                       (swap! reads conj (.getName file))
                       (when (= 1 (count @reads))
                         (recovery/activate! after)
                         (is (await-result #(:last-saved (recovery/status after)))))
                       (slurp file)))))
            (is (= ["recovery.transit" "prior.checkpoint"] @reads))
            (is (= "working" (slurp (recovery/latest-file after :test :recovery))))
            (finally (recovery/close! after))))))))

(deftest closing-recovery-finishes-staged-file-cleanup-before-reopening
  (with-directory
    (fn [directory]
      (let [options (recovery/options {:directory directory :interval-ms 20})
            publish! (fn [_ replace!] (replace!))
            prior (recovery/start! options true (constantly {:show-id :test :source "previous"}) publish!)]
        (try
          (is (await-result #(:last-saved (recovery/status prior))))
          (finally (recovery/close! prior)))
        (let [source (atom "last-good")
              owner-ready (promise) staged (promise) interrupted (promise) resume (promise)
              write! recovery/write-source!
              staging-files #(filter (fn [file] (re-matches #"\.tolglow-show-.*\.tmp" (.getName file)))
                                     (file-seq directory))]
          (with-redefs [recovery/write-source!
                        (fn [path source publish!]
                          (write! path source
                            (if (= "retired" source)
                              (fn [replace!]
                                (deliver staged true)
                                (try
                                  (deref resume 5000 nil)
                                  (catch InterruptedException _
                                    ;; Keep the staged file live after cancellation, then exercise worker reentry.
                                    (deliver interrupted true)
                                    (deref resume 5000 nil)
                                    (recovery/close! @owner-ready)
                                    (.interrupt (Thread/currentThread))))
                                (publish! replace!))
                              publish!)))]
            (let [owner (recovery/start! options true #(hash-map :show-id :test :source @source) publish!)]
              (deliver owner-ready owner)
              (try
                (is (await-result #(:last-saved (recovery/status owner))))
                (reset! source "retired")
                (is (true? (deref staged 5000 false)))
                (is (= 1 (count (staging-files))))
                (let [closing (future (recovery/close! owner))]
                  (is (true? (deref interrupted 5000 false)))
                  (is (= :closing (deref closing 100 :closing)))
                  (let [closing-again (future (recovery/close! owner))]
                    (is (= :closing (deref closing-again 100 :closing)))
                    (is (try
                          (.interrupt (Thread/currentThread))
                          (recovery/close! owner)
                          (.isInterrupted (Thread/currentThread))
                          (finally (Thread/interrupted))))
                    (deliver resume true)
                    (is (nil? (deref closing 5000 :closing)))
                    (is (nil? (deref closing-again 5000 :closing)))))
                (is (empty? (staging-files)))
                (let [reopened (recovery/start! (assoc options :enabled? false) false nil nil)]
                  (try
                    (is (= "previous" (slurp (recovery/latest-file reopened :test :prior))))
                    (is (= "last-good" (slurp (recovery/latest-file reopened :test :recovery))))
                    (finally (recovery/close! reopened))))
                (finally
                  (deliver resume true)
                  (recovery/close! owner)
                  (is (.awaitTermination ^ScheduledThreadPoolExecutor (:executor owner) 5 TimeUnit/SECONDS)))))))))))

(deftest restoring-a-named-checkpoint-retires-a-staged-recovery-write
  (with-directory
    (fn [directory]
      (let [named (io/file directory "manual.transit")
            staged (promise) resume (promise) publication (promise)
            write! recovery/write-source!]
        (with-redefs [recovery/write-source!
                      (fn [path source & [publish!]]
                        (if (and publish! (= "recovery.transit" (.getName (io/file path)))
                                 (= 0.6 (-> source persistence/read-string :model :master)))
                          (write! path source
                                  (fn [replace!]
                                    (deliver staged true)
                                    (deref resume 5000 nil)
                                    (let [result (publish! replace!)]
                                      (deliver publication result)
                                      result)))
                          (if publish! (write! path source publish!) (write! path source))))]
          (let [runtime (show/start! {:workspace-options nil :recovery {:directory directory :interval-ms 35}}
                                     (constantly nil))
                owner @(:recovery runtime)
                stored-master #(some-> (recovery/latest-file owner :main :recovery) slurp
                                       persistence/read-string :model :master)]
            (try
              (show/save-show! runtime named)
              (is (await-result #(= 1.0 (stored-master))))
              (is (= :accepted (:status @(show/submit! runtime {:op :master/set :value 0.6}))))
              (is (true? (deref staged 5000 false)))
              (is (= :accepted (:status @(show/load-latest-show! runtime :named))))
              (deliver resume true)
              (is (nil? (deref publication 5000 :pending)))
              (is (= 1.0 (stored-master)))
              (finally (deliver resume true) (show/stop! runtime)))))))))

(deftest studio-checkpoint-actions-are-bound-to-the-show-that-listed-them
  (with-directory
    (fn [directory]
      (let [options {:workspace-options nil :recovery {:directory directory :interval-ms 25}}
            first-show (show/start! options (constantly nil))]
        (try
          (set-master! first-show 0.5)
          (show/save-show! first-show (io/file directory "named.transit"))
          (set-master! first-show 0.3)
          (is (await-result #(= 0.3 (checkpoint-master first-show :recovery))))
          (finally (show/stop! first-show)))
        (let [runtime (show/start! (assoc-in options [:recovery :enabled?] false) (constantly nil))]
          (try
            (let [handler (studio/handler runtime)
                  headers {"accept" "application/transit+json" "content-type" "application/transit+json"}
                  status #(wire/decode (:body (handler {:request-method :get :uri "/api/show/checkpoints"
                                                        :headers headers})))
                  post (fn [route identity origin]
                         (let [response (handler {:request-method :post
                                                  :uri (str "/api/show/checkpoints/" route)
                                                  :headers (cond-> headers origin (assoc "origin" origin "host" "localhost"))
                                                  :body (java.io.StringReader. (wire/encode identity))})]
                           [(:status response) (wire/decode (:body response))]))
                  identity #(select-keys (status) [:runtime-id :show-id :epoch])
                  initial (identity)]
              (is (= #{:recovery :named :prior} (set (keys (:checkpoints (status))))))
              (is (every? #(= #{:modified-at-ms} (set (keys %))) (vals (:checkpoints (status)))))
              (is (= 403 (first (post "restore" (assoc initial :kind :named) "http://elsewhere.test"))))
              (is (= 400 (first (post "restore" (assoc initial :kind :named :runtime-id "old-runtime") nil))))
              (is (= :accepted (:status (second (post "restore" (assoc initial :kind :named) nil)))))
              (is (= 0.5 (:master (show/snapshot runtime))))
              (let [[http rejection] (post "restore" (assoc initial :kind :recovery) nil)]
                (is (= 400 http))
                (is (= :stale-checkpoint-session (get-in rejection [:details :code]))))
              (is (= 0.5 (:master (show/snapshot runtime))))
              (is (= :accepted (:status (second (post "restore" (assoc (identity) :kind :recovery) nil)))))
              (is (= 0.3 (:master (show/snapshot runtime))))
              (is (= [200 {:status :accepted}] (post "discard-prior" (identity) nil)))
              (is (= #{:recovery :named} (set (keys (:checkpoints (status)))))))
            (finally (show/stop! runtime))))))))


(deftest timeline-restores-exact-offline-state-and-retains-later-checkpoints
  (with-directory
    (fn [directory]
      (let [input-opens (atom [])
            model (-> (demo/model)
                      (assoc-in [:registry :effects :ember :targets] [:head-1])
                      (assoc-in [:registry :effects :ember :envelope :attack] {:beats 0})
                      (assoc-in [:registry :effects :ice :targets] [:head-2])
                      (assoc-in [:registry :effects :ice :envelope :attack] {:beats 0}))
            options {:workspace-options nil :workers 1 :defer-recovery? true
                     :model (assoc model :integrations
                                   {:audio-capture {:version 1 :config {:default? true} :capture-wanted? true}
                                    :sync {:version 1 :wanted? true :config {:selected-source :midi-clock
                                                                         :midi {:enabled? true :input-index 0
                                                                                :expected-input-name "Injected MIDI"}}}})
                     :audio-options {:open-source! (fn [_] (swap! input-opens conj :audio) nil)}
                     :sync-options {:midi-factory (fn [& _] (swap! input-opens conj :sync) nil)}
                     :recovery {:directory directory :enabled? false :timeline {:interval-ms 450 :retain 3}}}
            runtime (show/start! options (constantly nil))
            identity #(select-keys (show/recovery-status runtime) [:runtime-id :show-id :epoch])
            entries #(get-in (show/recovery-status runtime) [:timeline :entries])
            submit (fn [payload & [authority]]
                     (deref (show/submit! runtime :command payload authority) 5000 {}))
            choose (fn [op]
                     (let [{:keys [current-id position]} (show/operator-history runtime)]
                       (submit (merge {:runtime-id (:id runtime) :expected-epoch (:epoch (identity))
                                       :expected-cursor current-id :expected-history-position position} op)
                               {:operator-id "timeline-test"})))
            level (fn [cue]
                    (some (fn [[_ instance]] (when (= cue (:cue-id instance)) (get-in instance [:params :level])))
                          (get-in @(:state runtime) [:model :instances])))
            later-ids (atom nil)]
        (try
          (let [ember (:instance-id (submit {:op :cue/launch :cue-id :ember :launch {:mode :persistent :params {:level 0.2}}}))
                ice (:instance-id (submit {:op :cue/launch :cue-id :ice :launch {:mode :persistent :params {:level 0.25}}}))
                turn (fn [id value]
                       (let [gesture {:instance-id ember :param :level :control-id "level" :gesture-id id}
                             phase (fn [payload] (:status (submit (merge gesture payload) {:operator-id "timeline-test"})))]
                         (is (= :accepted (phase {:op :gesture/begin})))
                         (is (= :accepted (phase {:op :gesture/sample :sequence 1 :value value})))
                         (is (= :accepted (phase {:op :gesture/end :last-sequence 1})))))
                history #(select-keys (show/operator-history runtime) [:current-id :position])]
            (turn "first" 0.4)
            (is (= :accepted (:status (choose {:op :history/undo}))))
            (turn "second" 0.6)
            (let [before (history) initial (identity)]
              (is (= [nil 0 0] (mapv :parent-id (:nodes (show/operator-history runtime)))))
              (is (= [0.6 0.25] [(level :ember) (level :ice)]))
              (is (empty? (entries)))
              (show/activate-recovery! runtime)
              (is (await-result #(seq (entries))))
              (let [first-id (:id (first (entries)))
                    file (recovery/timeline-file @(:recovery runtime) (:show-id initial) first-id)]
                (is (thrown-with-msg? clojure.lang.ExceptionInfo #"reserved" (show/save-show! runtime file)))
                (is (= :accepted (:status (submit {:op :param/set :instance-id ice :param :level :value 0.8
                                                  :source {:adapter :sequencer :session-id "sequence"}}))))
                (is (= before (history)))
                (is (await-result #(and (> (count (entries)) 1)
                                        (let [file (recovery/timeline-file @(:recovery runtime) (:show-id initial)
                                                                           (:id (first (entries))))
                                              model (some-> file recovery/read-source persistence/read-string :model)]
                                          (= 0.8 (get-in model [:instances ice :params :level]))))))
                (reset! (:active? @(:recovery runtime)) false)
                (let [later-id (:id (first (entries)))
                      handler (studio/handler runtime)
                      headers {"accept" "application/transit+json" "content-type" "application/transit+json"}
                      catalog #(wire/decode (:body (handler {:request-method :get :uri "/api/show/checkpoints" :headers headers})))
                      restore (fn [owner id]
                                (let [response (handler {:request-method :post :uri "/api/show/checkpoints/restore" :headers headers
                                                         :body (java.io.StringReader. (wire/encode (assoc owner :kind :timeline :checkpoint-id id)))})]
                                  [(:status response) (wire/decode (:body response))]))]
                  (is (= {:enabled? true :interval-ms 450 :retain 3}
                         (dissoc (:timeline (catalog)) :entries)))
                  (is (empty? (:checkpoints (catalog))))
                  (is (= [0.6 0.8] [(level :ember) (level :ice)]))
                  (is (= :timeline-unavailable (:code (second (restore initial "../recovery")))))
                  (is (= :accepted (:status (second (restore initial first-id)))))
                  (is (= [0.6 0.25] [(level :ember) (level :ice)]))
                  (is (= before (history)))
                  (is (= [nil 0 0] (mapv :parent-id (:nodes (show/operator-history runtime)))))
                  (is (= :stale-checkpoint-session (get-in (second (restore initial later-id)) [:details :code])))
                  (is (= :accepted (:status (deref (show/load-timeline-checkpoint! runtime later-id) 5000 {}))))
                  (is (= [0.6 0.8] [(level :ember) (level :ice)]))
                  (is (connections/restart-requested? (:connections runtime) :audio))
                  (is (connections/restart-requested? (:connections runtime) :sync))
                  (is (empty? @input-opens))
                  (show/activate-recovery! runtime)
                  (is (await-result #(and (= 3 (count (entries))) (not (.exists ^java.io.File file)))))
                  (is (apply >= (map :captured-at-ms (entries))))
                  (reset! later-ids (set (map :id (entries))))))))
          (finally (show/stop! runtime)))
        (let [options (-> options (assoc-in [:recovery :timeline] nil) (dissoc :model))
              packets (atom [])
              runtime (show/start! options
                                   (constantly {:send! (fn [universes _]
                                                         (when-let [^bytes packet (get universes 1)]
                                                           (swap! packets conj (bit-and 255 (aget packet 0)))))
                                                :close! (fn [])}))]
          (try
            (let [{:keys [timeline show-id]} (show/recovery-status runtime)
                  {:keys [enabled? entries]} timeline
                  id (:id (first entries))
                  file (recovery/timeline-file @(:recovery runtime) show-id id)
                  {:keys [model frame-output]} (persistence/read-string (recovery/read-source file))
                  saved-dimmer (get-in frame-output [:universes 1 0])]
              (is (false? enabled?))
              (is (= 3 (count entries)))
              (is (some @later-ids (map :id entries)))
              ;; Mark the archived packet to distinguish it from a fresh render.
              (recovery/write-source! file (persistence/write-string model (assoc-in frame-output [:universes 1 0] 253)))
              (is (= :accepted (:status (deref (show/load-timeline-checkpoint! runtime id) 5000 {}))))
              (is (await-result #(some #{saved-dimmer} @packets)))
              (is (pos? saved-dimmer))
              (is (not-any? #{253} @packets))
              (is (empty? @input-opens)))
            (finally (show/stop! runtime))))))))

(deftest timeline-never-scans-or-prunes-a-symlinked-show-directory
  (with-directory
    (fn [root]
      (let [directory (io/file root "recovery")
            show-id :timeline-test
            slot (recovery/show-directory directory show-id)
            outside (io/file root "outside")
            id "1700000000000-c8e35707-2d38-4f2c-a01f-e1c03df9ca54"
            archived (io/file outside (str "timeline-" id ".transit"))
            options (recovery/options {:enabled? false :directory directory :timeline {:interval-ms 25 :retain 1}})]
        (io/make-parents archived)
        (io/make-parents slot)
        (spit archived "keep these bytes")
        (Files/createSymbolicLink (.toPath slot) (.toPath outside) (make-array FileAttribute 0))
        (let [owner (recovery/start! options true (constantly {:show-id show-id :source "new snapshot"})
                                     (fn [_ publish!] (publish!)))]
          (try
            (is (await-result #(:last-error (recovery/timeline-status owner show-id))))
            (is (empty? (:entries (recovery/timeline-status owner show-id))))
            (is (nil? (recovery/timeline-file owner show-id id)))
            (is (= [(.getName archived)] (vec (.list outside))))
            (is (= "keep these bytes" (slurp archived)))
            (finally
              (recovery/close! owner)
              (io/delete-file slot))))))))


(deftest timeline-holds-restored-external-video-until-an-explicit-connection
  (with-directory
    (fn [directory]
      (let [kept {:kind :feed :file "current.tgvf"}
            deck {:kind :feed :file "recorded.tgvf"}
            syphon {:kind :syphon :app "Capture only" :name "Preview feed"}
            still {:kind :image :file "still.png"}
            configs {:kept kept :deck deck :syphon syphon :still still :grid {:kind :test-pattern}}
            archived (show/create-runtime {:workspace-options nil :model (assoc-in (demo/model) [:settings :video :sources] configs)})
            show-id (:show-id (show/snapshot archived))
            id (str (System/currentTimeMillis) "-" (random-uuid))
            file (io/file (recovery/show-directory directory show-id) (str "timeline-" id ".transit"))
            opens (atom [])
            spawn (fn [_] (swap! opens conj :syphon) (throw (ex-info "Captured helper start" {})))
            open-source video-source/open]
        (try (recovery/write-source! file (show/export-show-source archived))
             (finally (show/stop! archived)))
        (with-redefs [video-source/open (fn [id config roots]
                                         (if (:file config)
                                           (do (swap! opens conj id) (video-source/test-pattern id {:width 8 :height 4}))
                                           (open-source id config roots)))]
          (let [runtime (show/start! {:workspace-options nil
                                     :model (assoc-in (demo/model) [:settings :video :sources] {:kept kept})
                                     :recovery {:directory directory :enabled? false}
                                     :video-options {:show-directory directory :bridge "/bin/sh" :spawn spawn}} (constantly nil))
                handler (studio/handler runtime)
                headers {"accept" "application/transit+json" "content-type" "application/transit+json"}
                read! (fn [path] (wire/decode (:body (handler {:request-method :get :uri path :headers headers}))))
                post! (fn [path payload]
                        (wire/decode (:body (handler {:request-method :post :uri path :headers headers
                                                     :body (java.io.StringReader. (wire/encode payload))}))))
                status #(show/video-action! runtime :status {})
                owner #(select-keys (read! "/api/show/checkpoints") [:runtime-id :show-id :epoch])]
            (try
              (is (await-result #(some? (video-hub/source-of (:video runtime) :kept))))
              (let [current (video-hub/source-of (:video runtime) :kept)
                    listed (read! "/api/show/checkpoints")
                    initial (owner)]
                (is (= [id] (mapv :id (get-in listed [:timeline :entries]))))
                (is (= [:kept] @opens))
                (is (= :accepted (:status (post! "/api/show/checkpoints/restore"
                                                (assoc initial :kind :timeline :checkpoint-id id)))))
                (let [frame (get-in @(:state runtime) [:model :frame-number] 0)]
                  (is (await-result #(>= (get-in @(:state runtime) [:model :frame-number] 0) (+ frame 5)))))
                (is (= [:kept] @opens))
                (is (= configs (get-in @(:state runtime) [:model :settings :video :sources])))
                (is (= #{:deck :syphon :still} (:held-sources (status)) (:held-sources (read! "/api/video"))))
                (is (identical? current (video-hub/source-of (:video runtime) :kept)))
                (is (await-result #(some? (video-hub/source-of (:video runtime) :grid))))
                (is (= :rejected (:status (deref (show/video-action! runtime :edit
                                                    {:op :activate-source :id :deck :expected-epoch (:epoch initial)}) 5000 {}))))
                (let [{:keys [runtime-id epoch]} (owner)]
                  (is (= :accepted (:status (post! "/api/video-mapping" {:op :activate-source :id :deck
                                                                      :runtime-id runtime-id :expected-epoch epoch})))))
                (is (await-result #(= [:kept :deck] @opens)))
                (is (= #{:syphon :still} (:held-sources (status))))
                (is (= :accepted (:status (deref (show/video-action! runtime :edit {:op :put-source :id :syphon :source syphon}) 5000 {}))))
                (is (await-result #(= [:kept :deck :syphon] @opens)))
                (is (= #{:still} (:held-sources (status))))
                (is (= :accepted (:status (deref (show/load-show! runtime file) 5000 {}))))
                (is (await-result #(= [:kept :deck :syphon :still] @opens)))
                (is (empty? (:held-sources (status)))))
              (finally (show/stop! runtime)))))))))

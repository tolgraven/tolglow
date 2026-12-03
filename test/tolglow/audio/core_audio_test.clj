(ns tolglow.audio.core-audio-test
  (:require [afterglow.control.model :as model]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.audio.capture :as capture]
            [tolglow.audio.core-audio :as core-audio]
            [tolglow.connections :as connections]
            [tolglow.show :as show])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent CountDownLatch TimeUnit]))

(defn- with-helper [run!]
  (let [dir (.toFile (Files/createTempDirectory "tolglow-core-audio-" (make-array FileAttribute 0)))
        binary (io/file dir "audio bridge")
        inventory (io/file dir "inventory.json")
        exit-marker (io/file dir "closed")]
    (try
      (spit binary (str "#!/bin/sh\n"
                        "case \"$1\" in\n"
                        "  list) cat \"${0%/*}/inventory.json\" ;;\n"
                        "  capture)\n"
                        "    case \"$2\" in uid-2|uid-namesake) ;; *) exit 3 ;; esac\n"
                        "    printf 'TGA1\\n'\n"
                        "    go=$(dd bs=1 count=1 2>/dev/null)\n"
                        "    [ \"$go\" = g ] || exit 0\n"
                        "    printf '%s\\n' \"$2\" >> \"${0%/*}/capture-starts\"\n"
                        "    [ \"$6\" != be ] || exit 6\n"
                        "    printf '\\001\\002\\003\\004'\n"
                        "    IFS= read -r stop || :\n"
                        "    touch \"${0%/*}/closed\" ;;\n"
                        "  *) exit 2 ;;\n"
                        "esac\n"))
      (assert (.setExecutable binary true))
      (run! (.getPath binary) inventory exit-marker)
      (finally (doseq [file (reverse (file-seq dir))] (io/delete-file file true))))))

(defn- core-error [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo error (:audio/error (ex-data error)))))

(defn- input [uid name default?]
  {:uid uid :name name :vendor "Fixture" :channels 2 :sampleRate 48000.0 :defaultInput default?})

(def ^:private pcm {:sample-rate 48000.0 :channels 2 :buffer-blocks 8})

(deftest native-provider-selects-exact-devices-and-retires-its-source
  (with-helper
    (fn [binary inventory closed]
      (let [persist! #(spit inventory (json/write-str {:protocol 1 :inputs %}))
            stereo (input "uid-2" "Loopback" true)
            line (input "uid-1" "Line" false)
            fallback (fn [config now!] [(:file config) (now!)])
            {:keys [list-inputs! open-source!]} (core-audio/provider binary (constantly 123.0) fallback)]
        (persist! [stereo line])
        (let [original (list-inputs!)
              id (:device-id (some #(when (:current-system-default? %) %) original))
              inspect! (fn [selection]
                         (let [{:keys [start! read! close!]} (open-source! (merge pcm selection))
                               buffer (byte-array 4)]
                           (try
                             (start!)
                             (is (= 4 (read! buffer 0 4)))
                             (is (= [1 2 3 4] (vec buffer)))
                             (finally (close!) (close!)))))]
          (is (= ["Line" "Loopback"] (mapv :name original)))
          (is (every? #(not (contains? % :uid)) original))
          (persist! [line stereo])
          (is (= original (list-inputs!)))
          (testing "an opaque stable choice, a legacy name and the current default reach the same native UID"
            (inspect! {:device-id id})
            (is (.isFile closed))
            (inspect! {:mixer-index 7 :mixer-name "Loopback"})
            (inspect! {:default? true}))
          (testing "file replay stays on the existing file boundary"
            (is (= ["recording.wav" 123.0] (open-source! {:file "recording.wav"}))))
          (testing "discontinuity reports an error instead of a normal EOF"
            (let [{:keys [start! read! close!]} (open-source! (merge pcm {:device-id id :big-endian? true}))]
              (try (start!)
                   (is (= :capture-discontinuity (core-error #(read! (byte-array 4) 0 4))))
                   (finally (close!)))))
          (testing "unsupported, ordinal-only, ambiguous and missing choices fail before capture"
            (is (= :unsupported-format (core-error #(open-source! (merge pcm {:sample-rate 44100.0 :device-id id})))))
            (is (= :legacy-reselect-required (core-error #(open-source! (assoc pcm :mixer-index 7)))))
            (persist! [stereo (assoc line :name "Loopback")])
            (is (= :ambiguous-input (core-error #(open-source! (merge pcm {:mixer-index 7 :mixer-name "Loopback"})))))
            (persist! [line])
            (is (= :missing-input (core-error #(open-source! (assoc pcm :device-id id)))))))))))

(deftest configured-provider-is-idle-and-unavailable-helpers-never-fall-back
  (with-helper
    (fn [binary inventory _]
      (let [manager (capture/create-manager {:core-audio-bridge binary})
            missing (capture/create-manager {:core-audio-bridge (str binary " missing")})]
        (try
          (is (= :idle (:state (capture/status manager))))
          (is (= :native-inventory-failed (core-error #(capture/list-inputs manager))))
          (spit inventory "{\"protocol\":999,\"inputs\":[]}")
          (is (= :native-helper-protocol (core-error #(capture/list-inputs manager))))
          (spit inventory "{\"protocol\":1,\"inputs\":[]}")
          (is (= [] (capture/list-inputs manager)))
          (is (= :native-helper-unavailable (core-error #(capture/list-inputs missing))))
          (finally (capture/close! manager) (capture/close! missing)))))))

(deftest legacy-repl-start-saves-the-resolved-input-on-restore
  (with-helper
    (fn [binary inventory _]
      (let [journal (io/file (.getParentFile inventory) "capture-starts")
            persist! #(spit inventory (json/write-str {:protocol 1 :inputs %}))
            original (input "uid-2" "Loopback" true)
            runtime (show/create-runtime {:audio-options {:core-audio-bridge binary}
                                          :workspace-options nil :recovery false})
            status! #(show/audio-action! runtime :status {})
            started! (fn [n]
                       (let [deadline (+ (System/nanoTime) 3000000000)]
                         (loop []
                           (let [state (status!)
                                 capture-starts (when (.isFile journal) (str/split-lines (slurp journal)))]
                             (cond
                               (and (= :running (:state state)) (>= (count capture-starts) n)) capture-starts
                               (or (= :error (:state state)) (> (System/nanoTime) deadline))
                               (throw (ex-info "Expected the Core Audio source to start" (select-keys state [:state :error])))
                               :else (do (Thread/sleep 15) (recur)))))))]
        (try
          (persist! [original])
          (let [id (:device-id (first (show/audio-action! runtime :inputs {})))]
            (show/audio-action! runtime :start (merge pcm {:mixer-index 7 :mixer-name "Loopback"}))
            (is (= ["uid-2"] (started! 1)))
            (let [saved (show/export-show runtime)
                  saved-config (get-in saved [:model :integrations :audio-capture :config])
                  epoch (:epoch (show/snapshot runtime))]
              (is (= id (:device-id saved-config)))
              (is (not (contains? saved-config :mixer-index)))
              (persist! [(assoc original :name "Renamed input") (input "uid-namesake" "Loopback" false)])
              (let [reply (show/submit! runtime :import {:source (pr-str saved)})]
                (show/tick! runtime 0)
                (is (= :accepted (:status (deref reply 3000 nil))))
                (is (> (:epoch (show/snapshot runtime)) epoch))
                (is (= ["uid-2" "uid-2"] (started! 2)))
                (is (= id (get-in (status!) [:config :device-id])))
                (is (:stopped? (show/audio-action! runtime :stop {})))
                (let [stopped (get-in (show/export-show runtime) [:model :integrations :audio-capture])]
                  (is (false? (:capture-wanted? stopped)))
                  (is (= id (get-in stopped [:config :device-id])))))))
          (finally (show/stop! runtime)))))))

(defn- held-clock [^CountDownLatch ready ^CountDownLatch released]
  (fn []
    (.countDown ready)
    ;; Let the worker return from the clock even after Stop interrupts it.
    (loop []
      (when-not (try (.await released) true (catch InterruptedException _ false)) (recur)))
    1000.0))

(deftest stop-before-the-native-start-byte-closes-the-prepared-source
  (with-helper
    (fn [binary inventory _]
      (spit inventory (json/write-str {:protocol 1 :inputs [(input "uid-2" "Loopback" true)]}))
      (let [ready (CountDownLatch. 1) released (CountDownLatch. 1)
            manager (capture/create-manager {:core-audio-bridge binary :now-ms (held-clock ready released)})
            run (capture/start! manager (merge pcm {:default? true}) {:events! identity})]
        (try
          (is (.await ready 3 TimeUnit/SECONDS))
          (capture/stop! manager 0)
          (.countDown released)
          (is (= :stopped (:status (deref (:result run) 3000 ::timeout))))
          (is (not (.exists (io/file (.getParentFile inventory) "capture-starts"))))
          (is (= {:default? true} (select-keys (:config (capture/status manager)) [:default? :device-id])))
          (finally (.countDown released) (capture/close! manager)))))))

(deftest host-stop-disarms-the-source-at-admission-before-cleanup
  (with-helper
    (fn [binary inventory _]
      (spit inventory (json/write-str {:protocol 1 :inputs [(input "uid-2" "Loopback" true)]}))
      (let [ready (CountDownLatch. 1) released (CountDownLatch. 1)
            owner (connections/create (model/new-show {:show-id :prepared-stop})
                                      {:audio-options {:core-audio-bridge binary :now-ms (held-clock ready released)}})
            run (connections/start-audio! owner (merge pcm {:default? true}) {:events! identity})]
        (try
          (is (.await ready 3 TimeUnit/SECONDS))
          (let [stop! (connections/admit-audio-stop! owner)]
            (is (false? (connections/restart-requested? owner :audio)))
            (.countDown released)
            (is (= :stopped (:status (deref (:result run) 3000 ::timeout))))
            (is (not (.exists (io/file (.getParentFile inventory) "capture-starts"))))
            (is (:stopped? (stop!))))
          (finally (.countDown released) (connections/close! owner)))))))

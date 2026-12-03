(ns tolglow.audio.core-audio-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.audio.capture :as capture]
            [tolglow.audio.core-audio :as core-audio])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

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
                        "    [ \"$2\" = uid-2 ] || exit 3\n"
                        "    printf 'TGA1\\n'\n"
                        "    go=$(dd bs=1 count=1 2>/dev/null)\n"
                        "    [ \"$go\" = g ] || exit 0\n"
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
                         (let [{:keys [started-at-ms read! close!]} (open-source! (merge pcm selection))
                               buffer (byte-array 4)]
                           (try
                             (is (= 123.0 started-at-ms))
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
            (let [{:keys [read! close!]} (open-source! (merge pcm {:device-id id :big-endian? true}))]
              (try (is (= :capture-discontinuity (core-error #(read! (byte-array 4) 0 4))))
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

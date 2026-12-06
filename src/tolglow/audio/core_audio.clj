(ns tolglow.audio.core-audio
  "Opt-in Core Audio inventory and PCM owned by a macOS child process."
  (:require [clojure.data.json :as json]
            [clojure.string :as str])
  (:import [java.io IOException InputStream OutputStream]
           [java.lang ProcessBuilder$Redirect]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]
           [java.util.concurrent Callable ExecutionException FutureTask TimeUnit TimeoutException]))

(def ^:private startup-ms 5000)

(def ^:private inventory-limit (* 256 1024))

(defn- failure [code message] (ex-info message {:audio/error code}))

(defn- launch! ^Process [argv]
  (try
    (-> (ProcessBuilder. ^java.util.List argv)
        (.redirectError ProcessBuilder$Redirect/DISCARD)
        .start)
    (catch IOException _
      (throw (failure :native-helper-unavailable "Cannot start the configured Core Audio bridge")))))

(defn- stop-child! [^Process process]
  (try
    (.close (.getOutputStream process))
    (when-not (.waitFor process 500 TimeUnit/MILLISECONDS)
      (.destroyForcibly process)
      (when-not (.waitFor process 250 TimeUnit/MILLISECONDS)
        (throw (failure :native-helper-timeout "The Core Audio bridge did not exit"))))
    (catch InterruptedException error
      (.destroyForcibly process)
      (.interrupt (Thread/currentThread))
      (throw error))
    (finally
      (.close (.getInputStream process)))))

(defn- read-startup! [read!]
  (let [task (FutureTask. ^Callable (reify Callable (call [_] (read!))))]
    (doto (Thread. task "tolglow-core-audio-startup") (.setDaemon true) .start)
    (try
      (.get task startup-ms TimeUnit/MILLISECONDS)
      (catch TimeoutException _
        (throw (failure :native-helper-timeout "The Core Audio bridge did not answer")))
      (catch ExecutionException error
        (throw (.getCause error))))))

(defn- device-id [^String uid]
  (str "coreaudio:" (.formatHex (HexFormat/of)
                               (.digest (MessageDigest/getInstance "SHA-256")
                                        (.getBytes uid StandardCharsets/UTF_8)))))

(defn- input-row? [{:keys [uid name vendor channels sampleRate defaultInput]}]
  (and (string? uid) (not (str/blank? uid)) (not (str/includes? uid "\u0000"))
       (string? name) (not (str/blank? name))
       (or (nil? vendor) (string? vendor))
       (pos-int? channels)
       (number? sampleRate) (Double/isFinite (double sampleRate)) (not (neg? sampleRate))
       (boolean? defaultInput)))

(defn- inputs! [executable]
  (let [process (launch! [executable "list"])]
    (try
      (let [^InputStream stream (.getInputStream process)
            ^bytes bytes (read-startup! #(.readNBytes stream (inc inventory-limit)))
            _ (when (or (> (alength bytes) inventory-limit)
                        (not (.waitFor process 250 TimeUnit/MILLISECONDS))
                        (not (zero? (.exitValue process))))
                (throw (failure :native-inventory-failed "Core Audio input inventory is unavailable")))
            {:keys [protocol inputs]} (try (json/read-str (String. bytes StandardCharsets/UTF_8) :key-fn keyword)
                                           (catch Exception _ nil))]
        (when-not (and (= 1 protocol) (vector? inputs) (every? input-row? inputs)
                       (= (count inputs) (count (set (map :uid inputs))))
                       (<= (count (filter :defaultInput inputs)) 1))
          (throw (failure :native-helper-protocol "Invalid Core Audio inventory response")))
        (mapv (fn [row] (assoc row :device-id (device-id (:uid row))))
              (sort-by (juxt :name :uid) inputs)))
      (finally (stop-child! process)))))

(defn- public-input [{:keys [device-id name vendor channels sampleRate defaultInput]}]
  {:device-id device-id :name name :vendor vendor :input-channels channels
   :nominal-sample-rate sampleRate :current-system-default? defaultInput})

(defn- selected-input [inputs {:keys [device-id mixer-index mixer-name default?]}]
  (let [matches (cond
                  device-id (filterv #(= device-id (:device-id %)) inputs)
                  default? (filterv :defaultInput inputs)
                  (and (some? mixer-index) (not (str/blank? mixer-name)))
                  (filterv #(= mixer-name (:name %)) inputs)
                  :else (throw (failure :legacy-reselect-required "Select this saved audio input again in Core Audio")))]
    (case (count matches)
      0 (throw (failure :missing-input "Selected Core Audio input is no longer available"))
      1 (first matches)
      (throw (failure :ambiguous-input "Multiple Core Audio inputs have the saved name. Select one again")))))

(defn- capture-failure [^Process process]
  (case (when (.waitFor process 250 TimeUnit/MILLISECONDS) (.exitValue process))
    3 (failure :missing-input "Selected Core Audio input is no longer available")
    4 (failure :unsupported-format "Use the device's current sample rate and a supported channel count")
    6 (failure :capture-discontinuity "Core Audio lost sample continuity. Start capture again")
    (failure :native-capture-failed "The Core Audio capture process stopped")))

(defn- prepare-capture! [executable device {:keys [sample-rate channels buffer-blocks big-endian?]}]
  (when (or (> channels (:channels device))
            (and (pos? (:sampleRate device)) (> (abs (- sample-rate (:sampleRate device))) 0.001)))
    (throw (failure :unsupported-format "Use the device's current sample rate and a supported channel count")))
  (let [process (launch! [executable "capture" (:uid device) (str (double sample-rate)) (str channels)
                          (str buffer-blocks) (if big-endian? "be" "le")])
        ^InputStream pcm (.getInputStream process)
        ^OutputStream control (.getOutputStream process)
        closed? (atom false)
        close! #(when (compare-and-set! closed? false true) (stop-child! process))]
    (try
      (let [^bytes ready (read-startup! #(.readNBytes pcm 5))]
        (when-not (= "TGA1\n" (String. ready StandardCharsets/US_ASCII))
          (if (zero? (alength ready))
            (throw (capture-failure process))
            (throw (failure :native-helper-protocol "Invalid Core Audio capture response")))))
      {:description {:name (:name device) :format :signed-16-pcm :transport :core-audio-helper
                     :timestamp-method :sample-counter-start-estimate}
       ;; The capture owner serializes this one-byte handoff with source closure.
       :start! (fn [] (.write control (int \g)) (.flush control))
       :read! (fn [^bytes bytes offset length]
                (let [n (.read pcm bytes (int offset) (int length))]
                  (when (and (neg? n) (not @closed?)) (throw (capture-failure process)))
                  n))
       :close! close!}
      (catch Throwable error
        (try (close!) (catch Exception cleanup (.addSuppressed error cleanup)))
        (throw error)))))

(defn provider
  "Create read-only inventory and capture operations for an explicitly selected
  executable. Capture waits for the owner to send the start byte."
  [executable now-ms open-file!]
  {:list-inputs! #(mapv public-input (inputs! executable))
   :open-source! (fn [config]
                   (if (:file config)
                     (open-file! config now-ms)
                     (let [device (selected-input (inputs! executable) config)]
                       (cond-> (prepare-capture! executable device config)
                         (some? (:mixer-index config)) (assoc :resolved-device-id (:device-id device))))))})

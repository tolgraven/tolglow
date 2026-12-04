(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[afterglow.control.devices.transports :as real-midi]
         '[tolglow.qa.naut-hardware :as kit])

(def cli-mode (first *command-line-args*))
(def state (atom {:opens [] :closes [] :writes [] :active #{} :unexpected []}))
(def firmware (kit/mcu-version-request 0x15))
(def firmware-reply [0xf0 0 0 0x66 0x15 0x14 0x56 0x31 0x2e 0x32 0x32 0xf7])

(defn unexpectedly-called! [operation]
  (swap! state update :unexpected conj operation)
  (throw (ex-info "Real I/O or user input attempted in fake fixture" {:operation operation})))

(defn fail! [message stage]
  (throw (ex-info message {:fixture-stage stage})))

(defn fake-transport [role]
  (when-not (= :x-touch-ext role) (unexpectedly-called! [:unit role]))
  (when (= "lookup" cli-mode) (fail! "fixture device lookup failed" :lookup))
  {:open! (fn [receive!]
            (let [id (inc (count (:opens @state)))]
              (when (seq (:active @state)) (unexpectedly-called! :overlapping-open))
              (swap! state #(-> % (update :opens conj id) (update :active conj id)))
              {:id id :receive! receive!}))
   :send! (fn [{:keys [id receive!]} messages]
            (let [batch (mapv vec messages)]
              (when-not (contains? (:active @state) id)
                (unexpectedly-called! [:send-after-close id]))
              (swap! state update :writes conj [id batch])
              (when (and (#{ "send-and-cleanup" "send-and-close" } cli-mode) (= 2 id))
                (fail! "fixture display send failed" :burst-send))
              (when (and (= "send-and-cleanup" cli-mode) (= 3 id))
                (fail! "fixture cleanup send failed" :cleanup-send))
              (doseq [bytes batch :when (= firmware bytes)] (receive! firmware-reply))))
   :close! (fn [{:keys [id]}]
             (when-not (contains? (:active @state) id)
               (unexpectedly-called! [:duplicate-close id]))
             (swap! state #(-> % (update :closes conj id) (update :active disj id)))
             (when (and (= "send-and-close" cli-mode) (= 2 id))
               (fail! "fixture receiver close failed" :receiver-close)))})

(defn record! []
  (let [files (filter #(.isFile %) (file-seq (io/file kit/receipt-root)))
        receipts (mapv #(edn/read-string (slurp %)) files)
        activity (update @state :writes
                         (fn [batches]
                           (mapv (fn [[id bytes]] [id (mapv #(nth % 5) bytes)]) batches)))
        allowed? (every? (fn [[_ batch]]
                           (every? (fn [bytes]
                                     (and (= [0xf0 0 0 0x66 0x15] (subvec bytes 0 5))
                                          (contains? #{0x12 0x13 0x72} (nth bytes 5))
                                          (or (not= 0x12 (nth bytes 5)) (= 0 (nth bytes 6)))
                                          (= 0xf7 (peek bytes))))
                                   batch))
                         (:writes @state))
        receipt-text (pr-str receipts)
        expected-messages (case cli-mode
                            "lookup" ["fixture device lookup failed"]
                            "send-and-cleanup" ["fixture display send failed" "fixture cleanup send failed"]
                            "send-and-close" ["fixture display send failed" "fixture receiver close failed"])
        cleanup-attempt (second (peek (:writes @state)))
        blank-row (vec (concat [0xf0 0 0 0x66 0x15 0x12 0] (repeat 56 32) [0xf7]))
        steady-white (vec (concat [0xf0 0 0 0x66 0x15 0x72] (repeat 8 7) [0xf7]))
        checks {:correct-cleanup-payload (if (= "lookup" cli-mode)
                                           (empty? (:writes @state))
                                           (= [blank-row steady-white] cleanup-attempt))
                :one-receipt (= 1 (count receipts))
                :invalid-verdict (false? (some-> receipts first kit/receipt-ok? boolean))
                :correct-unit (= :x-touch-ext/rate (get-in receipts [0 :check]))
                :cleanup-selection (= (if (= "lookup" cli-mode) :not-attempted :display-only)
                                      (get-in receipts [0 :cleanup]))
                :correct-stage (= (if (= "lookup" cli-mode) :discovery :text)
                                  (get-in receipts [0 :error :stage]))
                :primary-error-preserved (= (first expected-messages) (get-in receipts [0 :error :message]))
                :secondary-errors-in-position (case cli-mode
                                                "lookup" (nil? (get-in receipts [0 :cleanup-error]))
                                                "send-and-close" (= "fixture receiver close failed"
                                                                    (get-in receipts [0 :error :suppressed 0 :message]))
                                                "send-and-cleanup" (= "fixture cleanup send failed"
                                                                      (get-in receipts [0 :cleanup-error :message])))
                :expected-close-count (= (if (= "lookup" cli-mode) 0 3) (count (:closes activity)))
                :all-failures-retained (every? #(str/includes? receipt-text %) expected-messages)
                :all-handles-closed (and (= (:opens activity) (:closes activity))
                                         (empty? (:active activity)))
                :only-selected-display-output allowed?
                :did-not-touch-hardware (empty? (:unexpected activity))}]
    (println "INDEPENDENT_RESULTS" (pr-str {:mode cli-mode :checks checks :activity activity :receipts receipts}))
    (spit "independent-result.edn" (pr-str checks))))

(.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable record!))

(with-redefs [kit/midi-transport fake-transport
              kit/port (fn [role direction]
                         (if (= [:x-touch-ext :output] [role direction])
                           {:name "independent-fake-extender"}
                           (unexpectedly-called! [:port role direction])))
              kit/ports (fn [& _] (unexpectedly-called! :kit-ports))
              kit/input-transport (fn [& _] (unexpectedly-called! :input-transport))
              kit/console-operator (fn [] {:confirm! (fn [& _] (unexpectedly-called! :operator-prompt))})
              real-midi/midi-transport (fn [& _] (unexpectedly-called! :real-midi-transport))
              real-midi/midi-ports (fn [& _] (unexpectedly-called! :real-midi-ports))]
  (kit/-main "rate" "x-touch-ext" "--unattended" "--display-only"))

(ns tolglow.studio.observation-stream
  "On-demand delivery of committed, acknowledged agent observations."
  (:require [clojure.data.json :as json]
            [ring.websocket :as ws]
            [tolglow.agent-observation :as observation]
            [tolglow.studio.origin :as origin])
  (:import [java.lang System$Logger System$Logger$Level]
           [java.util.concurrent Semaphore]))

(def ^:private max-clients 16)

(def ^:private event-reasons
  {:instance/launched "run"
   :instance/released "run"
   :instance/removed "run"
   :instance/finished "run"
   :audio/section-change "event:audio/section-change"
   :lighting/flash-guard "event:lighting/flash-guard"})

(def ^:private ^System$Logger logger (System/getLogger "tolglow.studio.observation-stream"))

(defn- wake! [{:keys [^Semaphore wake]}]
  (when (zero? (.availablePermits wake)) (.release wake)))

(defn committed!
  "Publish the completed frame together with the event stamps from events!.
  The slot is replaced even when idle so a new lease can sample immediately."
  [hub state]
  (vreset! (:committed hub) [state @(:events hub)])
  (when (seq @(:clients hub)) (wake! hub)))

(defn events!
  "Enqueue only the latest committed stamp for each observed event type.
  Stamps survive a blocked worker without retaining event bodies or frames."
  [hub events]
  (when (and (seq events) (seq @(:clients hub)))
    (let [stamps (into {} (keep (fn [{:keys [type data time]}]
                                  (when-let [reason (or (event-reasons type)
                                                        (when (and (= :command/accepted type)
                                                                   (= :transport/set (:operation data)))
                                                          "event:transport/set"))]
                                    [reason time]))) events)]
      (when (seq stamps) (swap! (:events hub) merge stamps)))))

(defn- show-key [{:keys [show-id epoch]}] [show-id epoch])

(defn- installed-frame? [hub state]
  (let [fields [:show-id :epoch :frame-number]]
    (= (select-keys (:model state) fields)
       (select-keys (:model ((:installed! hub))) fields))))

(defn- event-frames [events key frame]
  (into {} (keep (fn [[reason time]]
                   (let [at (:frame-number time)]
                     (when (and (= key (show-key time)) (<= at frame)) [reason at]))))
        events))

(defn- forget! [hub socket]
  (get (first (swap-vals! (:clients hub) dissoc socket)) socket))

(defn- retire! [hub socket code message]
  (when (forget! hub socket)
    (try (ws/close socket code message) (catch Exception _))))

(defn- send-next! [hub socket client]
  (let [{:keys [base pending sending? marker options] :as before} @client]
    (when (and (nil? pending) (not sending?))
      ;; Read after observing this client's ACK, even if another projection
      ;; occupied the worker while the owner committed more frames.
      (let [[state events] @(:committed hub)
            key (show-key (:model state))
            current (assoc (observation/stream-marker state) :show-key key)
            same-show? (= key (:show-key marker))
            wake (when same-show?
                   (observation/stream-wakes marker current (event-frames events key (:frame current))))]
        ;; A REPL resume token can already name a frame whose event handoff
        ;; has not completed. Let its frame signal wake this lease before
        ;; projecting a first envelope so the resumed observation cannot regress.
        (when (and (or (not same-show?) (seq wake))
                   (or marker (nil? base) (installed-frame? hub state)))
          (let [envelope ((:read! hub) state (assoc options :base base :wake wake))
                token (get envelope "token")]
            (cond
              ;; A show can be replaced while a projection runs. Resample
              ;; before publishing anything from the previous show.
              (not= key (show-key (:model (first @(:committed hub))))) (wake! hub)
              (and marker (= token base)) (compare-and-set! client before (assoc before :marker current))
              (and (identical? client (get @(:clients hub) socket))
                   (compare-and-set! client before (assoc before :marker current :pending token :sending? true)))
              (ws/send socket (observation/encode envelope)
                       (fn [] (swap! client dissoc :sending?) (wake! hub))
                       (fn [_] (retire! hub socket 1011 "Observation delivery failed"))))))))))

(defn- run-worker [hub]
  (let [^Semaphore wake (:wake hub)]
    (try
      (while (not @(:closed? hub))
        (.acquire wake)
        (.drainPermits wake)
        (doseq [[socket client] @(:clients hub)]
          (when (and (not @(:closed? hub)) (identical? client (get @(:clients hub) socket)))
            (try (send-next! hub socket client)
                 (catch InterruptedException error (throw error))
                 (catch Exception error
                   (.log logger System$Logger$Level/WARNING "Observation projection failed" error)
                   (retire! hub socket 1011 "Observation projection failed"))))))
      (catch InterruptedException _))))

(defn create
  "An inert hub. installed! reads the reference used by manual and REPL reads.
  read! projects a committed frame with the same options as the REPL."
  [installed! read!]
  (let [hub {:committed (volatile! [(installed!) nil]) :installed! installed! :read! read!
             :clients (atom {}) :closed? (atom false)
             :events (atom {}) :wake (Semaphore. 0)}]
    (assoc hub :worker (delay (doto (Thread. #(run-worker hub) "tolglow-agent-observations")
                                (.setDaemon true) (.start))))))

(defn close! [hub]
  (locking (:closed? hub)
    (reset! (:closed? hub) true)
    (when (realized? (:worker hub)) (.interrupt ^Thread @(:worker hub))))
  (doseq [socket (keys @(:clients hub))] (retire! hub socket 1001 "Studio stopped"))
  (reset! (:events hub) {}))

(defn- acknowledge! [hub socket text]
  (when-let [client (get @(:clients hub) socket)]
    (try
      (when-not (and (string? text) (<= (count text) 256))
        (throw (ex-info "Expected a bounded acknowledgement" {})))
      (let [{:strs [op token]} (json/read-str text)]
        (when-not (and (= "ack" op) (string? token) (re-matches #"[A-Za-z0-9-]{1,64}" token))
          (throw (ex-info "Invalid acknowledgement" {})))
        (let [[before after] (swap-vals! client
                                        (fn [state]
                                          (if (= token (:pending state))
                                            (-> state (assoc :base token) (dissoc :pending))
                                            state)))]
          (when-not (identical? before after) (wake! hub))))
      (catch Exception _ (retire! hub socket 1008 "Invalid observation acknowledgement")))))

(defn response [hub request options!]
  (cond
    @(:closed? hub) {:status 503 :body "Studio stopped"}
    (not (origin/same-origin? request)) {:status 403 :body "Cross-origin observation stream"}
    (not (ws/upgrade-request? request)) {:status 426 :headers {"Upgrade" "websocket"} :body "WebSocket required"}
    :else
    (let [{:keys [session base] :as options} (options! (:query-params request))]
      (if-not session
        {:status 400 :body "Missing observation session"}
        {::ws/listener
         {:on-open (fn [socket]
                     (let [accepted? (locking (:closed? hub)
                                       (when (and (not @(:closed? hub)) (< (count @(:clients hub)) max-clients))
                                         (swap! (:clients hub) assoc socket (atom {:options options :base base}))
                                         (force (:worker hub))
                                         true))]
                       (if accepted? (wake! hub) (ws/close socket 1013 "Observation stream unavailable"))))
          :on-message #(acknowledge! hub %1 %2)
          :on-close (fn [socket _ _] (forget! hub socket))
          :on-error (fn [socket _] (retire! hub socket 1011 "Observation stream closed"))}}))))

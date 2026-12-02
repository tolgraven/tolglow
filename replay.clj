(require '[afterglow.control.devices.push-3.display :as push3-display]
         '[afterglow.control.devices.session :as session]
         '[afterglow.control.devices.push-3.screen :as screen]
         '[afterglow.control.devices.encoder-gesture :as encoder-gesture]
         '[clojure.data.json :as json]
         '[clojure.java.io :as io]
         '[clojure.pprint :as pprint]
         '[clojure.string :as str]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.studio.display :as display])
(import '[java.nio.file Files]
        '[java.security MessageDigest]
        '[java.util Collections WeakHashMap]
        '[javax.imageio ImageIO])

(def layout
  {:pads (into {} (for [y (range 8) x (range 8)] [[x y] {:channel 0 :note (+ 36 x (* 8 y))}]))
   :encoder-touches (into {:master {:channel 0 :note 8}}
                          (for [i (range 1 9)] [(keyword (str "encoder-" i)) {:channel 0 :note (dec i)}]))
   :encoders (into {:master {:channel 0 :controller 79}}
                   (for [i (range 1 9)] [(keyword (str "encoder-" i)) {:channel 0 :controller (+ 70 i)}]))
   :buttons {:left {:channel 0 :controller 44} :right {:channel 0 :controller 45}
             :up {:channel 0 :controller 46} :down {:channel 0 :controller 47}
             :mute {:channel 0 :controller 60} :select {:channel 0 :controller 48}}
   :touch-strip {:channel 0}})

;; Subset of the draft #693 QA kit's synthetic MIDI transport and byte encoding.
(defn virtual-peer []
  (let [receive (atom nil) sent (atom [])]
    {:transport {:open! (fn [callback] (reset! receive callback) :virtual)
                 :send! (fn [_ messages] (swap! sent into (mapv vec messages)))
                 :close! (fn [_] (reset! receive nil))}
     :emit! (fn [bytes] (if-let [callback @receive] (callback (vec bytes))
                        (throw (ex-info "Virtual input is disconnected" {:bytes bytes}))))
     :sent sent}))

(def session-id "room-overlay-replay")

(defn settings! [runtime mode preference]
  (let [config (cond-> {:mode mode} (some? preference) (assoc :room-parameter-overlay? preference))
        result (deref (show/submit! runtime :settings {:scope :controllers :values {:push-display config}}) 3000 nil)]
    (assert (= :accepted (:status result)) (pr-str result))
    (assert (= config (get-in @(:state runtime) [:model :settings :controllers :push-display])))
    (select-keys result [:status :revision])))

(defn sample-model []
  (let [cues {:ember {:level 0.4 :name "Ember Level" :targets [:head-1 :head-2 :head-3 :head-4]}
              :merlot {:level 0.6 :name "Merlot Level" :targets [:head-5 :head-6 :head-7 :head-8]}}]
    (reduce-kv (fn [model id {:keys [level name targets]}]
                 (-> model
                     (assoc-in [:registry :effects id :params :level] (assoc demo/level :default level :name name))
                     (assoc-in [:registry :effects id :targets] targets)
                     (assoc-in [:registry :cues id :duration] {:bars 1024})
                     (assoc-in [:registry :effects id :duration] {:bars 1024})))
               (demo/model) cues)))

(defn touch-targets [view]
  (mapv #(select-keys % [:instance-id :param :component]) (:touched-parameters view)))

(defn view-summary [view]
  {:mode (:display-mode view) :instance-id (:instance-id view)
   :overlay? (:room-parameter-overlay? view)
   :targets (touch-targets view)
   :scene (select-keys (:scene view) [:runtime-id :epoch :revision :frame-number :time-ms :show-id :fixture-count :camera])
   :parameters (mapv #(select-keys % [:param :name :value :effective-value]) (:parameters view))})

(defn cue-states [runtime ids]
  (let [instances (get-in @(:state runtime) [:model :instances])]
    (into {} (map (fn [[cue id]]
                    (let [instance (get instances id)]
                      [cue {:instance-id id :phase (:phase instance) :value (get-in instance [:params :level])}])) ids))))

(def ^:dynamic *presentation* nil)

(defn observed-sink [sink frames]
  (update sink :render-with-receipt!
          (fn [send!]
            (fn [handle image callback]
              (let [frame (.get frames image)]
                (send! handle image
                       #(binding [*presentation* (assoc frame :image image
                                                         :completed-ns (System/nanoTime))]
                          (callback))))))))

(defn ready-frame! [presented start instance touch? revision]
  (let [deadline (+ (System/nanoTime) 35000000000)]
    (loop []
      (when (> (System/nanoTime) deadline)
        (throw (ex-info "Display never presented the requested state"
                        {:instance instance :touch? touch? :revision revision
                         :last (dissoc @presented :image)})))
      (let [frame @presented]
        (if (and (> (:capture-ns frame 0) start)
                 (= :simulator (get-in frame [:view :mode]))
                 (= instance (get-in frame [:view :instance-id]))
                 (= touch? (boolean (seq (:raw-targets frame))))
                 (>= (get-in frame [:view :scene :revision] -1) revision))
          frame
          (do (Thread/sleep 15) (recur)))))))

(defn device-state [device]
  (let [{:keys [local errors last-ack]} (session/snapshot device)
        controls (or (:controls local) local)]
    {:controls (vec (sort (:touches controls))) :selected (:selected-instance controls)
     :gesture (select-keys (encoder-gesture/active controls :master) [:instance-id :param :encoder])
     :ack (select-keys last-ack [:status :reason :code]) :errors errors}))

(def select-down [0xb0 0x30 0x7f])
(def select-up [0xb0 0x30 0x00])
(def touch-down [0x90 0x08 0x7f])
(def touch-up [0x80 0x08 0x00])
(def clockwise [0xb0 0x4f 0x01])
(def merlot-down [0x90 0x25 0x7f])
(def merlot-up [0x80 0x25 0x00])
(def ember-down [0x90 0x24 0x7f])
(def ember-up [0x80 0x24 0x00])

(def scenarios
  [{:label :merlot-selected :cue :merlot :midi [select-down merlot-down merlot-up] :touch? false}
   {:label :merlot-held :cue :merlot :midi [touch-down] :touch? true}
   {:label :ember-selected-while-held :cue :ember :midi [ember-down] :touch? true}
   {:label :held-detent :cue :ember :midi [clockwise] :touch? true :updated? true}
   {:label :released :cue :ember :midi [touch-up ember-up select-up] :touch? false}
   {:label :ember-retouched :cue :ember :midi [touch-down] :touch? true}
   {:label :retouched-detent :cue :ember :midi [clockwise] :touch? true :updated? true}
   {:label :finished :cue :ember :midi [touch-up] :touch? false}])

(defn state! [out runtime peer device presented ids {:keys [label midi touch? cue updated?]}]
  (let [start (System/nanoTime)
        before (get-in @(:state runtime) [:model :revision])
        _ (doseq [message midi] ((:emit! peer) message) (Thread/sleep 6))
        revision (max (get-in @(:state runtime) [:model :revision])
                      (if updated? (inc before) before))
        {:keys [image] :as frame} (ready-frame! presented start (ids cue) touch? revision)
        file (io/file out (str (name label) ".png"))
        controls (device-state device)
        instances (cue-states runtime ids)]
    (assert (some? image) (pr-str (dissoc frame :image)))
    (assert (ImageIO/write image "png" file))
    (println label :capture (:id frame) :selection cue :model (update-vals instances :value)
             :touches (:raw-targets frame) :gesture (:gesture controls))
    (-> frame
        (dissoc :image)
        (assoc :name label :midi midi :selected cue :device controls :cues instances
               :png (.getName file) :png-bytes (.length file)
               :sha256 (format "%064x" (BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256")
                                                              (Files/readAllBytes (.toPath file)))))))))

(defn launch! [runtime cue]
  (let [{:keys [status instance-id] :as result} (deref (show/submit! runtime {:op :cue/launch :cue-id cue}) 3000 nil)]
    (assert (and (= :accepted status) instance-id) (pr-str result)) instance-id))

(defn replay! [out]
  (let [out (io/file out)
        runtime (show/create-runtime {:model (sample-model) :workspace-options nil :workers 1})
        ticking (atom true)
        tick-error (atom nil)
        ticker (doto (Thread. (fn []
                               (try
                                 (while @ticking (show/tick! runtime) (Thread/sleep 10))
                                 (catch Throwable error (reset! tick-error error))))
                              "room-overlay-replay-ticker") (.setDaemon true) (.start))
        counters (atom {:opens 0 :closes 0 :header 0 :payload 0 :bytes 0})
        backend {:open! (fn [_] (swap! counters update :opens inc) :memory)
                 :write! (fn [_ ^bytes wire]
                           (let [n (alength wire)]
                             (assert (contains? #{16 screen/payload-length} n) (str "Unexpected transfer size " n))
                             (swap! counters #(-> % (update (if (= n 16) :header :payload) inc) (update :bytes + n)))))
                 :close! (fn [_] (swap! counters update :closes inc))}
        frames (Collections/synchronizedMap (WeakHashMap.))
        sink (observed-sink (push3-display/sink {:bus 0 :address 0 :backend backend}) frames)
        presented (atom nil)
        raw-view (volatile! nil)
        original-capture display/process-capture
        capture-wrapper (fn [options]
                          (update (original-capture options) :capture!
                                  (fn [capture!]
                                    (fn [handle view]
                                      (let [capture-ns (System/nanoTime)
                                            image (capture! handle view)
                                            raw @raw-view]
                                        (.put frames image {:id @(:counter handle) :capture-ns capture-ns
                                                            :raw-selected (:instance-id raw) :raw-targets (touch-targets raw)
                                                            :view (view-summary view)})
                                        image)))))
        peer (virtual-peer)]
    (try
      (settings! runtime :simulator nil)
      (let [ids {:ember (launch! runtime :ember) :merlot (launch! runtime :merlot)}]
        (let [{:keys [port stop!]} (studio/listen! runtime {:host "127.0.0.1" :port 0})]
          (try
            (let [device (with-redefs [display/process-capture capture-wrapper]
                           (show/connect-device!
                            runtime :push-3
                            {:session-id session-id :user-mode? true :expression-mode :poly-aftertouch
                             :layout layout :midi (:transport peer)
                             :encoder-bindings {:master {:param :level}}
                             :cue-gestures? true :button-bindings {:select :cue-gesture}
                             :display (show/push-browser-display
                                       runtime {:device :push-3 :sink sink :presentation-receipts? true
                                                :max-fps 12 :no-sandbox? true
                                                :worker-script (System/getenv "TOL530_OBSERVER")
                                                :browser-executable "/usr/bin/chromium"
                                                :startup-timeout-ms 20000 :scene-startup-timeout-ms 55000
                                                :shutdown-timeout-ms 4000
                                                :pre-project! #(do (vreset! raw-view %) %)
                                                :presented! (fn [_] (reset! presented *presentation*))
                                                :url (str "http://127.0.0.1:" port "/push-display")})}))
                  rows (try
                         (mapv #(state! out runtime peer device presented ids %) scenarios)
                         (finally (show/disconnect-device! runtime session-id)))]
              (when-let [error @tick-error] (throw error))
              (loop [tries 200]
                (when (and (pos? tries) (zero? (:closes @counters))) (Thread/sleep 10) (recur (dec tries))))
              (let [{:keys [opens closes header payload] :as details} @counters
                    browser (->> (line-seq (io/reader (System/getenv "TOL530_BROWSER_METADATA")))
                                 (map #(json/read-str % :key-fn keyword)) (map (juxt :id identity)) (into {}))
                    results {:product (System/getenv "TOL530_PRODUCT_SHA")
                             :afterglow (System/getenv "TOL530_AFTERGLOW_SHA")
                             :mode :virtual-midi-in-memory-usb
                             :instances ids
                             :transfers details :virtual-midi-out-messages (count @(:sent peer))
                             :states (mapv #(assoc % :browser (browser (:id %))) rows)}]
                (assert (= 1 opens closes))
                (assert (= header payload))
                (assert (>= payload (count rows)))
                (spit (io/file out "receipt.edn") (with-out-str (pprint/pprint results)))
                (spit (io/file out "receipt.json") (json/write-str results :escape-slash false))
                (println :complete (:product results) details)))
            (finally (stop!)))))
      (finally (reset! ticking false) (.join ticker 1500) (show/stop! runtime)))))

(try
  (replay! (first *command-line-args*))
  (shutdown-agents)
  (System/exit 0)
  (catch Throwable error
    (.printStackTrace error)
    (shutdown-agents)
    (System/exit 1)))

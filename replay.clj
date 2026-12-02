(require '[afterglow.control.devices.push-3.display :as push3-display]
         '[afterglow.control.devices.session :as session]
         '[afterglow.control.devices.push-3.screen :as screen]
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

(defn input! [peer action id]
  (let [note (get-in layout [:encoder-touches id :note])
        cc (get-in layout [:encoders id :controller])
        message (case action :touch [0x90 note 127] :release [0x80 note 0] :turn [0xb0 cc 10])]
    ((:emit! peer) message)
    {:action action :encoder id :midi message}))

(def session-id "room-overlay-replay")

(defn settings! [runtime mode preference]
  (let [config (cond-> {:mode mode} (some? preference) (assoc :room-parameter-overlay? preference))
        result (deref (show/submit! runtime :settings {:scope :controllers :values {:push-display config}}) 3000 nil)]
    (assert (= :accepted (:status result)) (pr-str result))
    (assert (= config (get-in @(:state runtime) [:model :settings :controllers :push-display])))
    (select-keys result [:status :revision])))

(defn sample-model []
  (-> (demo/model)
      (assoc-in [:registry :effects :ember :params :period]
                {:name "Period" :type :number :default 3/4 :bounds [1/4 4] :semantic/type :beat-ratio :unit :beats
                 :ratio-components {:numerator [1 9] :denominator [1 11]}})
      (assoc-in [:registry :effects :ember :params :level :name] "Level")
      (assoc-in [:registry :effects :ember :params :tint]
                {:name "Tint" :type :color :default [0.9 0.4 0.15]})
      (assoc-in [:registry :effects :ember :param-order] [:period :level :tint])
      (assoc-in [:registry :cues :ember :duration] {:bars 1024})
      (assoc-in [:registry :effects :ember :duration] {:bars 1024})))

(defn touch-ids [view]
  (into [] (comp (keep :param) (distinct)) (cons (:touched-parameter view) (:touched-parameters view))))

(defn view-summary [view]
  (select-keys
   (-> view
       (update :scene select-keys [:runtime-id :epoch :revision :frame-number :time-ms :show-id :fixture-count :camera])
       (assoc :touches (touch-ids view))
       (update :parameters #(mapv (fn [p] (select-keys p [:id :param :name :value :effective-value :component :component-label])) %)))
   [:display-mode :scene :touches :parameters :touched-parameters :room-parameter-overlay? :instance-id :parameter-bank]))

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

(defn ready-frame! [presented start desired-mode desired-touch revision]
  (let [deadline (+ (System/nanoTime) 35000000000)]
    (loop []
      (when (> (System/nanoTime) deadline)
        (throw (ex-info "Display never presented the requested state"
                        {:mode desired-mode :touches desired-touch :revision revision
                         :last (dissoc @presented :image)})))
      (let [frame @presented]
        (if (and (> (:capture-ns frame 0) start)
                 (= desired-mode (get-in frame [:view :display-mode]))
                 (= desired-touch (:raw-touches frame))
                 (>= (get-in frame [:view :scene :revision] -1) revision))
          frame
          (do (Thread/sleep 15) (recur)))))))

(defn actual-touches [device]
  (let [local (:local (session/snapshot device))]
    (vec (sort (or (get-in local [:controls :touches]) (:touches local))))))

(defn state! [out runtime peer device presented {:keys [label actions raw mode preference change-settings?]
                                                :or {mode :simulator} :as scenario}]
  (let [start (System/nanoTime)
        before (get-in @(:state runtime) [:model :revision])
        messages (mapv #(apply input! peer %) actions)
        ack (when change-settings? (settings! runtime mode preference))
        revision (max (get-in @(:state runtime) [:model :revision])
                      (if (= label :adjusted) (inc before) before))
        {:keys [image] :as frame} (ready-frame! presented start mode raw revision)
        file (io/file out (str (name label) ".png"))
        touch (actual-touches device)]
    (assert (some? image) (pr-str (dissoc frame :image)))
    (assert (ImageIO/write image "png" file))
    (println label :capture (:id frame) :physical-touch touch :projected-touch (get-in frame [:view :touches]))
    (-> frame
        (dissoc :image :raw-view)
        (assoc :name label :actions messages :preference preference :ack ack :device-touches touch
               :png (.getName file) :png-bytes (.length file)
               :sha256 (format "%064x" (BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256")
                                                              (Files/readAllBytes (.toPath file)))))))))

(def scenarios
  [{:label :untouched :raw []}
   {:label :one-touch :actions [[:touch :encoder-2]] :raw [:level]}
   {:label :adjusted :actions [[:turn :encoder-2]] :raw [:level]}
   {:label :two-touches :actions [[:touch :encoder-3]] :raw [:level :tint]}
   {:label :release-one :actions [[:release :encoder-2]] :raw [:tint]}
   {:label :released :actions [[:release :encoder-3]] :raw []}
   {:label :held-again :actions [[:touch :encoder-2] [:touch :encoder-3]] :raw [:level :tint]}
   {:label :disabled :preference false :change-settings? true :raw [:level :tint]}
   {:label :disabled-released :actions [[:release :encoder-2] [:release :encoder-3]] :raw []}
   {:label :reenabled :preference true :change-settings? true :raw []}
   {:label :rig :actions [[:touch :encoder-2]] :mode :rig :preference true :change-settings? true :raw [:level]}])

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
                                                            :raw-view raw :raw-touches (touch-ids raw)
                                                            :view (view-summary view)})
                                        image)))))
        peer (virtual-peer)]
    (try
      (settings! runtime :simulator nil)
      (let [{:keys [status instance-id] :as launch} (deref (show/submit! runtime {:op :cue/launch :cue-id :ember}) 3000 nil)]
        (assert (and (= :accepted status) instance-id) (pr-str launch))
        (let [{:keys [port stop!]} (studio/listen! runtime {:host "127.0.0.1" :port 0})]
          (try
            (let [device (with-redefs [display/process-capture capture-wrapper]
                           (show/connect-device!
                            runtime :push-3
                            {:session-id session-id :user-mode? true :expression-mode :poly-aftertouch
                             :layout layout :midi (:transport peer)
                             :encoder-bindings {:encoder-1 {:param :period} :encoder-2 {:param :level} :encoder-3 {:param :tint}}
                             :display (show/push-browser-display
                                       runtime {:device :push-3 :sink sink :presentation-receipts? true
                                                :max-fps 12 :no-sandbox? true
                                                :worker-script "/tmp/tol530-room-replay/observe-worker.cjs"
                                                :browser-executable "/usr/bin/chromium"
                                                :startup-timeout-ms 20000 :scene-startup-timeout-ms 55000
                                                :shutdown-timeout-ms 4000
                                                :pre-project! #(do (vreset! raw-view %) %)
                                                :presented! (fn [_] (reset! presented *presentation*))
                                                :url (str "http://127.0.0.1:" port "/push-display")})}))
                  rows (try
                         (mapv #(state! out runtime peer device presented %) scenarios)
                         (finally (show/disconnect-device! runtime session-id)))]
              (when-let [error @tick-error] (throw error))
              (loop [tries 200]
                (when (and (pos? tries) (zero? (:closes @counters))) (Thread/sleep 10) (recur (dec tries))))
              (let [{:keys [opens closes header payload] :as details} @counters
                    browser (->> (line-seq (io/reader (System/getenv "TOL530_BROWSER_METADATA")))
                                 (map #(json/read-str % :key-fn keyword)) (map (juxt :id identity)) (into {}))
                    results {:product (System/getenv "TOL530_PRODUCT_SHA")
                             :afterglow "b2acbb233d49b96a896822bfc029a57a8dba2fdf"
                             :mode :virtual-midi-in-memory-usb
                             :instance-id instance-id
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

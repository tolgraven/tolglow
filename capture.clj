(require '[afterglow.control.devices.push-3.display :as screen]
         '[afterglow.control.devices.session :as session]
         '[clojure.java.io :as io]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio]
         '[tolglow.studio.access :as access]
         '[tolglow.transit :as transit])
(import '[java.io ByteArrayInputStream]
        '[javax.imageio ImageIO])

(def ^:dynamic *transferred-image* nil)

(defn await! [f]
  (let [deadline (+ (System/nanoTime) 20000000000)]
    (loop []
      (or (f) (do (when (> (System/nanoTime) deadline)
                    (throw (ex-info "Display or show receipt did not arrive" {})))
                  (Thread/sleep 8)
                  (recur))))))

(defn while-ticking [runtime operation]
  (let [job (future (operation))]
    (try
      (await! #(if (realized? job) [@job] (do (show/tick! runtime 0) nil)))
      @job
      (finally (future-cancel job)))))

(defn studio-undo! [runtime]
  (let [handler (access/listener-handler (studio/handler runtime) {})
        request {:headers {"host" "localhost" "accept" "application/transit+json"}}
        {:keys [identity current-id position]} (-> (handler (assoc request :request-method :get :uri "/api/state"))
                                                    :body transit/decode :operator-history)
        payload {:op :history/undo :runtime-id (first identity) :expected-epoch (peek identity)
                 :expected-cursor current-id :expected-history-position position}
        response (while-ticking runtime
                   #(handler (-> request
                                 (assoc :request-method :post :uri "/api/command"
                                        :body (ByteArrayInputStream. (.getBytes (transit/encode payload) "UTF-8")))
                                 (update :headers assoc "content-type" "application/transit+json"
                                         "x-tolglow-form" "studio-v1"))))]
    {:status (:status response) :command (transit/decode (:body response))}))

(defn capture! [dir]
  (let [original [{:position 0.1 :color [1 0 0]} {:position 0.4 :color [0 1 0]} {:position 0.9 :color [0 0 1]}]
        model (assoc-in (demo/model) [:registry :effects :ember :params :gradient]
                        {:type :gradient :default original})
        runtime (show/create-runtime {:workspace-options nil :workers 1 :model model})
        counts (atom {:headers 0 :payloads 0})
        presented (atom nil)
        receive (atom nil)
        bytes (atom [])
        wire (screen/sink {:backend {:open! (constantly :memory)
                                     :write! (fn [_ data]
                                               (swap! counts update (if (< (alength ^bytes data) 1000) :headers :payloads) inc))
                                     :close! (constantly nil)}})
        sink (assoc wire :render-with-receipt!
                    (fn [handle image done]
                      ((:render-with-receipt! wire) handle image
                       #(binding [*transferred-image* image] (done)))))
        shown-draft #(get-in % [:pad-overlay :draft])]
    (try
      (let [web (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (let [reply (show/submit! runtime {:op :cue/launch :cue-id :ember})
                _ (show/tick! runtime 0)
                launch @reply
                id (:instance-id launch)
                live-model #(:model @(:state runtime))
                value #(get-in (live-model) [:instances id :params :gradient])
                incoming (fn [packet]
                           (swap! bytes conj packet)
                           (while-ticking runtime #(@receive packet)))
                device (show/connect-device! runtime :push-3
                         {:session-id "virtual-mpe-palette" :user-mode? true :expression-mode :mpe
                          :cue-variation-pads? true :schedule! nil
                          :zone {:manager-channel 0 :member-channels [1 2 3]}
                          :mpe-note-cells (into {} (for [y (range 8) x (range 8)] [(+ 36 x (* y 8)) [x y]]))
                          :layout {:encoder-touches {:gradient {:channel 8 :note 9}}
                                   :encoders {:gradient {:channel 8 :controller 19}}
                                   :buttons {:cycle {:channel 4 :controller 28}}}
                          :encoder-bindings {:gradient {:param :gradient}}
                          :button-bindings {:cycle :variation/cycle}
                          :midi {:open! #(do (reset! receive %) :capture) :close! (constantly nil) :send! (fn [_ _])}
                          :display (show/push-browser-display runtime
                                     {:device :push-3 :presentation-receipts? true :sink sink
                                      :url (str "http://127.0.0.1:" (:port web) "/push-display")
                                      :browser-executable "/usr/bin/chromium"
                                      :capture-timeout-ms 8000 :startup-timeout-ms 30000
                                      :presented! #(reset! presented {:view % :image *transferred-image*})})})
                local-draft #(get-in (session/snapshot device) [:local :controls :pad-overlay :draft])
                view (fn [file match?]
                       (let [{:keys [view image]} (await! #(when (match? (:view @presented)) @presented))]
                         (ImageIO/write image "png" (io/file dir (str file ".png")))
                         (session/refresh! device)
                         (shown-draft view)))
                frame (fn [file] (let [draft (local-draft)] (view file #(= draft (shown-draft %)))))
                grid? #(and (= id (:instance-id %)) (nil? (:pad-overlay %)))]
            (assert (= :accepted (:status launch)))
            (view "01-cue-grid" grid?)
            (incoming [0x98 9 127])
            (view "02-palette-open" #(= original (shown-draft %)))
            (incoming [0x91 65 96])
            (incoming [0x92 61 96])
            (let [initial (frame "03-hold-two-pads")
                  _ (assert (= 2 (count initial)))
                  _ (incoming [0xe1 127 127])
                  _ (incoming [0xb1 74 28])
                  first-moving (frame "04-move-first-pad")
                  _ (incoming [0xe2 0 0])
                  _ (incoming [0xb2 74 94])
                  second-moving (frame "05-move-second-pad")]
              (assert (= (second initial) (second first-moving)))
              (assert (not= (first initial) (first first-moving)))
              (assert (= (first first-moving) (first second-moving)))
              (assert (not= (second first-moving) (second second-moving)))
              (incoming [0x81 65 0])
              (incoming [0x93 65 96])
              (incoming [0xe1 0 0])
              (assert (= second-moving (local-draft)))
              (incoming [0xb3 74 64])
              (let [rotated (frame "06-reassign-first-pad")]
                (assert (= (second second-moving) (second rotated)))
                (assert (not= (first second-moving) (first rotated)))
                (assert (= original (value)))
                (assert (= #{id} (set (keys (:instances (live-model))))))
                (incoming [0x88 9 0])
                (view "07-cue-grid-return" grid?)
                (assert (= rotated (value)))
                (incoming [0xe3 0 0])
                (incoming [0xb2 74 0])
                (incoming [0x83 65 0])
                (incoming [0x82 61 0])
                (assert (= rotated (value)))
                (assert (= 2 (count (get-in (live-model) [:control :edit-history :nodes]))))
                (assert (= #{id} (set (keys (:instances (live-model))))))
                (let [undo (studio-undo! runtime)]
                  (assert (= [200 :accepted] [(:status undo) (get-in undo [:command :status])]))
                  (assert (= original (value)))
                  (incoming [0x91 37 96])
                  (assert (some #(= :merlot (:cue-id %)) (vals (:instances (live-model)))))
                  (incoming [0x81 37 0])
                  (assert (empty? (:errors (session/snapshot device))))
                  (spit (io/file dir "receipt.edn")
                        (pr-str {:input :synthetic-mpe-midi :midi @bytes :usb-transfers @counts
                                 :held-stops initial :first-motion first-moving :second-motion second-moving
                                 :rotated-voice-draft rotated :committed rotated :after-undo (value)
                                 :studio-undo undo :fresh-pad-launch :merlot}))))))
          (finally ((:stop! web)))))
      (finally (show/stop! runtime)))))

(capture! (first *command-line-args*))
(shutdown-agents)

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
        initial-tint [0.9 0.4 0.15]
        model (-> (demo/model)
                  (assoc-in [:registry :effects :ember :params :gradient] {:type :gradient :default original})
                  (assoc-in [:registry :effects :ember :params :tint] {:type :color :default initial-tint}))
        runtime (show/create-runtime {:workspace-options nil :workers 1 :model model})
        counts (atom {:headers 0 :payloads 0})
        gate (atom false)
        presented (atom nil)
        receive (atom nil)
        leds (atom [])
        wire (screen/sink {:backend {:open! (constantly :memory)
                                     :write! (fn [_ bytes]
                                               (swap! counts update (if (< (alength ^bytes bytes) 1000) :headers :payloads) inc))
                                     :close! (constantly nil)}})
        sink (assoc wire :render-with-receipt!
                    (fn [handle image done]
                      (when-not @gate
                        ((:render-with-receipt! wire) handle image
                         #(binding [*transferred-image* image] (done))))))]
    (try
      (let [web (studio/listen! runtime {:host "127.0.0.1" :port 0})]
        (try
          (let [reply (show/submit! runtime {:op :cue/launch :cue-id :ember})
                _ (show/tick! runtime 0)
                launch @reply
                id (:instance-id launch)
                live-model #(get-in @(:state runtime) [:model])
                param #(get-in (live-model) [:instances id :params %])
                incoming #(while-ticking runtime (fn [] (@receive %)))
                device (show/connect-device! runtime :push-3
                         {:session-id "virtual-color-pad-capture" :user-mode? true :expression-mode :poly-aftertouch
                          :cue-variation-pads? true :schedule! nil
                          :layout {:pads (into {} (for [y (range 8) x (range 8)]
                                                   [[x y] {:channel 3 :note (+ 36 x (* y 8))}]))
                                   :encoder-touches {:gradient {:channel 2 :note 9} :tint {:channel 2 :note 10}}
                                   :encoders {:gradient {:channel 2 :controller 19} :tint {:channel 2 :controller 20}}
                                   :buttons {:cycle {:channel 4 :controller 28}}}
                          :encoder-bindings {:gradient {:param :gradient} :tint {:param :tint}}
                          :button-bindings {:cycle :variation/cycle}
                          :pad-leds {:palette {21 [0 0.25 1] 22 [1 0.75 0] 23 [1 0.87 0.48]
                                               24 [0.14 0.14 0.14] 25 [0.5 0.5 0.5] 26 [1 1 1]}}
                          :midi {:open! #(do (reset! receive %) :capture) :close! (constantly nil)
                                 :send! (fn [_ batch] (swap! leds into batch))}
                          :display (show/push-browser-display runtime
                                     {:device :push-3 :presentation-receipts? true :sink sink
                                      :url (str "http://127.0.0.1:" (:port web) "/push-display")
                                      :browser-executable "/usr/bin/chromium"
                                      :capture-timeout-ms 8000 :startup-timeout-ms 30000
                                      :presented! #(reset! presented {:view % :image *transferred-image*})})})
                local #(:local (session/snapshot device))
                view (fn [file match?]
                       (let [{:keys [view image]} (await! #(when (match? (:view @presented)) @presented))]
                         (when file (ImageIO/write image "png" (io/file dir (str file ".png"))))
                         (session/refresh! device)
                         (:pad-overlay view)))
                grid? #(and (= id (:instance-id %)) (nil? (:pad-overlay %)))
                kind? #(fn [snapshot] (= % (get-in snapshot [:pad-overlay :kind])))
                stops? #(fn [snapshot] (= % (count (get-in snapshot [:pad-overlay :draft]))))
                both? #(and ((kind? :gradient) %) ((stops? 2) %))]
            (assert (= :accepted (:status launch)))
            (view "01-cue-grid" grid?)
            (incoming [0x92 10 127])
            (view nil (kind? :color))
            (incoming [0x93 77 96])
            (let [color (view "02-color-palette" #(and ((kind? :color) %)
                                                       (some :order (get-in % [:pad-overlay :cells]))))]
              (assert (= initial-tint (param :tint)))
              (incoming [0x82 10 0])
              (incoming [0x83 77 0])
              (view nil grid?)
              (assert (= (:draft color) (param :tint)))
              (reset! gate true)
              (incoming [0x92 9 127])
              (incoming [0x93 37 96])
              (assert (nil? (:pad-overlay-presented (local))))
              (assert (= original (get-in (local) [:pad-overlay :draft])))
              (reset! gate false)
              (view "03-gradient-open" (kind? :gradient))
              (assert (some #{[0x90 65 21]} @leds))
              (assert (some #{[0x90 61 22]} @leds))
              (incoming [0x93 37 96])
              (assert (= original (get-in (local) [:pad-overlay :draft])))
              (incoming [0x83 37 0])
              (let [painted (count @leds)
                    _ (incoming [0x93 65 96])
                    one (view "04-gradient-first-stop" (stops? 1))]
                (incoming [0x93 61 96])
                (let [draft (:draft (view "05-gradient-two-stops" both?))]
                  (assert (= painted (count @leds)))
                  (assert (= (:color (first (:draft one))) (:color (first draft))))
                  (assert (= original (param :gradient)))
                  (assert (= #{id} (set (keys (:instances (live-model))))))
                  (incoming [0x82 9 0])
                  (view "06-cue-grid-return" grid?)
                  (assert (= 64 (- (count @leds) painted)))
                  (assert (every? #(= 0x80 (first %)) (drop painted @leds)))
                  (let [history (get-in (live-model) [:control :edit-history])
                        node (get-in history [:nodes (:cursor history)])]
                    (assert (= draft (param :gradient)))
                    (assert (= [original draft] ((juxt :before :after) node)))
                    (assert (= 3 (count (:nodes history))))
                    (incoming [0x83 65 0])
                    (incoming [0x83 61 0])
                    (assert (= history (get-in (live-model) [:control :edit-history])))
                    (let [undo (studio-undo! runtime)]
                      (assert (= [200 :accepted] [(:status undo) (get-in undo [:command :status])]))
                      (assert (= original (param :gradient)))
                      (incoming [0x93 37 96])
                      (incoming [0x83 37 0])
                      (assert (some #(= :merlot (:cue-id %)) (vals (:instances (live-model)))))
                      (spit (io/file dir "receipt.edn")
                            (pr-str {:input :synthetic-poly-aftertouch-midi :display :chromium-with-in-memory-usb
                                     :color-committed (:draft color) :gradient-after-lift draft :gradient-after-undo original
                                     :held-pads [65 61] :pressed-before-receipt 37 :grid-launch :merlot
                                     :led-on-for-stops [[0x90 65 21] [0x90 61 22]]
                                     :led-clears (count (drop painted @leds)) :led-redraw-writes 0
                                     :history-node (select-keys node [:before :after :target]) :packets @counts
                                     :studio-undo undo :session-errors (:errors (session/snapshot device))})))))
              (assert (empty? (:errors (session/snapshot device)))))))
          (finally ((:stop! web)))))
      (finally (show/stop! runtime)))))

(capture! (first *command-line-args*))
(shutdown-agents)

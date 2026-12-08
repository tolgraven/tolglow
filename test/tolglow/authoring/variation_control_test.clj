(ns tolglow.authoring.variation-control-test
  (:require [afterglow.control.codecs.push-2 :as codec]
            [afterglow.control.display :as presentation]
            [afterglow.control.devices.push-3.display :as push-3-display]
            [afterglow.control.devices.session :as session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.authoring.variation-control :as variations]
            [tolglow.controllers.push-variations :as push-variations]
            [tolglow.controllers.push-xyz :as push-xyz]
            [tolglow.demo :as demo]
            [tolglow.persistence :as persistence]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.access :as access]
            [tolglow.studio.display :as display]
            [tolglow.surface.push-2 :as push-2-surface]
            [tolglow.surface.push-2-display :as push-2-display]
            [tolglow.transit :as transit]
            [tolglow.visualization.parameter-views :as colors])
  (:import [java.awt.image BufferedImage]
           [java.io ByteArrayInputStream]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]))

(defn- fixture-model []
  (-> (demo/model)
      (assoc-in [:registry :effects :ember :params :period]
                {:type :number :default 1 :bounds [1/4 4] :semantic/type :beat-ratio
                 :ratio-components {:numerator [1 9] :denominator [1 11]}})
      (assoc-in [:registry :effects :ember :params :tint]
                {:type :color :default [0.9 0.4 0.15]})
      (assoc-in [:registry :effects :ember :param-order] [:period :level :tint])))

(defn- model [runtime]
  (:model @(:state runtime)))

(defn- submit! [runtime payload]
  (let [reply (show/submit! runtime payload)]
    (show/tick! runtime 0)
    @reply))

(defn- while-ticking
  ([runtime f] (while-ticking runtime 0 f))
  ([runtime time f]
   (let [operation (future (f))
         deadline (+ (System/nanoTime) (long 6000000000))]
     (try
       (loop []
         (cond (realized? operation) @operation
               (> (System/nanoTime) deadline) (throw (ex-info "Owner command did not settle" {}))
               :else (do (show/tick! runtime time) (Thread/sleep 2) (recur))))
       (finally (future-cancel operation))))))

(defn- post [runtime handler uri payload]
  (let [response (while-ticking runtime
                   #(handler {:request-method :post :uri uri
                              :headers {"host" "localhost" "content-type" "application/transit+json"
                                        "x-tolglow-form" "studio-v1"
                                        "accept" "application/transit+json"}
                              :body (ByteArrayInputStream. (.getBytes (transit/encode payload) "UTF-8"))}))]
    [(:status response) (transit/decode (:body response))]))

(defn- studio-history [handler]
  (-> (handler {:request-method :get :uri "/api/state"
                :headers {"host" "localhost" "accept" "application/transit+json"}})
      :body transit/decode :operator-history))

(defn- capture []
  (let [receive (atom nil) sent (atom []) views (atom []) awaiting? (atom false)
        ack (codec/sysex 0 [0x09])]
    {:midi {:open! #(do (reset! receive %) :capture)
            :send! (fn [_ batch] (swap! sent into batch)
                     (when (= ack (peek batch)) (reset! awaiting? true)))
            :close! (fn [_])}
     :display {:open! (constantly :capture) :render! (fn [_ view] (swap! views conj view)) :close! (fn [_])}
     :receive! #(@receive %)
     :messages sent :views views
     :setup! (fn [] (doseq [index (range 128)]
                      (@receive (assoc (codec/palette-write 0 index [0 0 0 73]) 6 4))))
     :settle! (fn []
                (loop [count 0]
                  (when (compare-and-set! awaiting? true false)
                    (when (>= count 9) (throw (ex-info "Push feedback did not settle" {})))
                    (@receive ack)
                    (recur (inc count)))))}))

(defn- pad-led?
  "A Push 3 pad LED message the cue variation overlay sends: note-off, or
  note-on on the static, pulse or blink channel."
  [[status]]
  (contains? #{0x80 0x90 0x99 0x9e} status))

(defn- choice [projection op position]
  (assoc (select-keys projection [:basis :layout :seed :row-page :instance-id]) :op op :position position))

(deftest cue-variations-use-one-owner-from-push-midi-and-studio-ring
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})
        {:keys [receive! setup! settle! messages views] :as sink} (capture)]
    (try
      (let [handler (studio/handler runtime)
            device (show/connect-device! runtime :push-2
                     (merge {:session-id "variations-capture" :schedule! nil :timeout-ms 60000
                             :active-cue-grid? true :cue-variations? true}
                            (select-keys sink [:midi :display])))
            raw! #(while-ticking runtime (fn [] (receive! %)))
            current #(get-in (model runtime) [:instances (:selected-instance (:local (session/snapshot device)))])
            button! (fn [controller] (raw! [0xb0 controller 127]) (receive! [0xb0 controller 0]))
            pad! (fn [[x y]] (let [note (codec/pad-note x y)] (raw! [0x90 note 100]) (receive! [0x80 note 0])))
            envelope #(select-keys (model runtime) [:show-id :epoch])]
        (setup!)
        (settle!)
        (is (true? (get-in (session/snapshot device) [:local :ready?]))
            (pr-str (select-keys (session/snapshot device) [:errors :failure])))
        (pad! [0 0])
        (settle!)
        (is (some? (current))
            (pr-str (select-keys (session/snapshot device) [:last-ack :errors :failure])))
        (let [{instance-id :id before :params} (current)
              other (:instance-id (submit! runtime {:op :cue/launch :cue-id :ice}))
              _ (submit! runtime {:op :instance/opacity-set :instance-id instance-id :value 0.31})
              binding {:type :lfo :waveform :saw :period {:beats 1} :from 0.0 :to 1.0}
              bound (show/submit! runtime :modulation-bind {:instance-id instance-id :param :level :binding binding})]
          (show/tick! runtime 0)
          (is (= :accepted (:status @bound)))
          (is (string? instance-id))
          (is (not= instance-id other))
          (let [project! (fn [layout] (show/cue-variation-preview runtime {:instance-id instance-id :layout layout}))
                full (project! :full)
                [status preview] (post runtime handler "/api/cue-variations/preview"
                                       (assoc (envelope) :instance-id instance-id :layout :full))
                [position params] ((juxt :position :params) (first (:cells full)))
                bindings-before (:parameter-bindings (current))]
            (is (= [200 full] [status preview]))
            (is (= #{:level :period :tint} (set (keys params))))
            (button! 50)
            (is (= :full (get-in (peek @views) [:pad-overlay :layout])))
            (pad! position)
            (is (= before (:params (current))) "Unacknowledged paints cannot audition")
            (settle!)
            (is (some #{(codec/palette-write 0 (apply codec/pad-note position) [220 110 32 73])} @messages))
            (pad! position)
            (is (= params (:params (current)))
                "The MIDI cell commits the same full prospective state returned to Studio")
            (is (= 0.31 (get-in (current) [:system :opacity])))
            (is (= bindings-before (:parameter-bindings (current))))
            (is (nil? (get-in (model runtime) [:modulation :holds instance-id :level])))
            (is (= 0.7 (get-in (model runtime) [:instances other :params :level])))
            (is (= 422 (first (post runtime handler "/api/command"
                               (merge (envelope) (choice full :cue-variation/apply position))))))
            (settle!)
            (receive! [0xb0 86 127])
            (button! 50)
            (receive! [0xb0 86 0])
            (settle!)
            (is (= [{:position [0 0] :kind :saved}]
                   (filterv #(= :saved (:kind %)) (get-in (peek @views) [:pad-overlay :cells]))))
            (is (some #{(codec/palette-write 0 36 [25 155 200 73])} @messages))
            (button! 50)
            (settle!)
            (is (= :rows (get-in (peek @views) [:pad-overlay :layout])))
            (let [rows (project! :rows)
                  cell (first (filter #(= :level (:param %)) (:cells rows)))
                  other-params (dissoc (:params (current)) :level)]
              (is (= [:period :level :tint] (mapv :param (:rows rows))))
              (is (= 200 (first (post runtime handler "/api/command"
                                 (merge (envelope) (choice rows :cue-variation/apply (:position cell)))))))
              (is (= other-params (dissoc (:params (current)) :level)))
              (is (= (:value cell) (get-in (current) [:params :level]))))
            (session/refresh! device)
            (settle!)
            (button! 48)
            (is (nil? (get-in (session/snapshot device) [:local :active-grid :mode])))
            (is (nil? (:mode (push-2-surface/grid-state device))) "Select does not open the grid over the overlay")
            (let [saved-position [0 0] note (apply codec/pad-note saved-position)]
              (raw! [0x90 note 100])
              (is (= params (:params (current))))
              (button! 50)
              (settle!)
              (receive! [0xa0 note 127])
              (receive! [0x80 note 0])
              (is (= 2 (count (:instances (model runtime))))))
            (let [base {:op :cue-variation/ratio-set :instance-id instance-id :param :period
                        :numerator 1 :denominator 1}]
              (is (= :accepted (:status (submit! runtime base))))
              (raw! [0xb0 71 1])
              (let [ratio (get-in (current) [:params :period])]
                (is (and (ratio? ratio) (< 1 ratio)))
                (is (= :accepted (:status (submit! runtime base))))
                (receive! [0xb0 49 127])
                (raw! [0xb0 71 1])
                (receive! [0xb0 49 0])
                (is (= ratio (get-in (current) [:params :period])))
                (is (= :accepted (:status (submit! runtime base))))
                (raw! [0x90 0 127])
                (raw! [0xb0 71 1])
                (raw! [0x80 0 0])
                (let [{:keys [cursor nodes open position]} (get-in (model runtime) [:control :edit-history])
                      {:keys [target before after actor]} (get nodes cursor)
                      undo (show/submit! runtime :command
                             {:op :history/undo :expected-cursor cursor :expected-history-position position}
                             {:operator-id "variation-capture-repl"})]
                  (is (= [:instance-param instance-id :period] target))
                  (is (= [1 ratio] [before after]))
                  (is (re-find #"^push-2/variations-capture/" actor))
                  (is (empty? open))
                  (show/tick! runtime 0)
                  (is (= :accepted (:status @undo)))
                  (is (= 1 (get-in (current) [:params :period]))))))
            (testing "a captured temporary turn also uses the exact editor and restores its starting ratio"
              (let [history #(get-in (model runtime) [:control :edit-history])
                    position (select-keys (history) [:cursor :position :nodes])]
                (is (= :accepted (:status (submit! runtime {:op :cue-variation/ratio-mode
                                                           :instance-id instance-id :mode :free}))))
                (is (= :accepted (:status (submit! runtime {:op :cue-variation/ratio-set :instance-id instance-id
                                                           :param :period :numerator 5 :denominator 11}))))
                (receive! [0xb0 57 127])
                (raw! [0x90 0 127])
                (receive! [0xb0 57 0])
                (raw! [0xb0 71 1])
                (let [audition (get-in (current) [:params :period])]
                  (is (or (ratio? audition) (integer? audition)))
                  (is (not= 5/11 audition)))
                (raw! [0x80 0 0])
                (is (= 5/11 (get-in (current) [:params :period])))
                (is (= position (select-keys (history) [:cursor :position :nodes])))
                (is (empty? (:open (history))))))
            (is (empty? (:errors (session/snapshot device)))))))
      (finally (show/stop! runtime)))))

(deftest push-3-encoder-uses-the-same-exact-ratio-editor
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})
        receive (atom nil)
        options {:session-id "push3-ratio-capture" :user-mode? true :factory-buttons? false :expression-mode :poly-aftertouch
                 :cue-variations? true :schedule! nil
                 :layout {:encoder-touches {:period {:channel 2 :note 9}}
                          :encoders {:period {:channel 2 :controller 19}}}
                 :encoder-bindings {:period {:param :period}}
                 :display {:device :push-3 :input :view :open! (constantly :capture-display)
                           :render! (fn [_ _]) :close! (fn [_])}
                 :midi {:open! (fn [callback] (reset! receive callback) :capture)
                        :send! (fn [_ _] (throw (ex-info "Unexpected Push 3 MIDI output" {})))
                        :close! (fn [_])}}]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            free-mode {:op :cue-variation/ratio-mode :instance-id id :mode :free}
            set-ratio {:op :cue-variation/ratio-set :instance-id id :param :period :numerator 5 :denominator 11}
            _ (is (= :accepted (:status (submit! runtime free-mode))))
            _ (is (= :accepted (:status (submit! runtime set-ratio))))
            device (show/connect-device! runtime :push-3 options)
            current #(get-in (model runtime) [:instances id])
            ratio #(get-in (current) [:params :period])
            expected (:value (variations/edit-parameter (model runtime) (current) :period 1 {:mode :relative}))
            input! (fn [time bytes]
                       (while-ticking runtime time #(@receive bytes))
                       (show/tick! runtime time))]
        (is (= id (get-in (session/snapshot device) [:local :selected-instance])))
        (is (= 5/11 (ratio)))
        (is (and (ratio? expected) (not= 5/11 expected)))
        (input! 20 [0xb2 19 1])
        (is (= expected (ratio)))
        (let [reply (show/submit! runtime set-ratio)]
          (show/tick! runtime 30)
          (is (= :accepted (:status @reply))))
        (input! 40 [0xb0 49 127])
        (input! 50 [0xb0 57 127])
        (input! 60 [0x92 9 127])
        (input! 70 [0xb2 19 1])
        (is (= expected (ratio)))
        (input! 80 [0xb0 57 0])
        (input! 90 [0x82 9 0])
        (is (= 5/11 (ratio)))
        (input! 100 [0xb0 49 0])
        (is (empty? (get-in (model runtime) [:control :edit-history :open])))
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(deftest push-3-pad-selection-waits-for-transfer-and-compares-the-presented-owner-basis
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})
        receive (atom nil)
        transfer (atom nil)
        display-handle (atom nil)
        first-presentation (promise)
        staged (LinkedBlockingQueue.)
        image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)
        sink (push-3-display/sink {:backend {:open! (constantly :captured)
                                            :write! (fn [_ _]) :close! (fn [_])}
                                  :schedule! #(do (reset! transfer %) (fn []))})
        transport (display/transport
                    {:presentation-receipts? true :max-fps 60
                     :presented! #(deliver first-presentation %)
                     :capture {:open! (constantly :capture) :capture! (fn [_ view] view) :close! (fn [_])}
                     :sink (assoc sink :render-with-receipt!
                                       (fn [handle view receipt]
                                         ((:render-with-receipt! sink) handle image receipt)
                                         (when-let [overlay (:pad-overlay view)]
                                           (.add staged
                                                 (assoc overlay :captured-level
                                                        (some #(when (= :level (:param %)) (:value %))
                                                              (:parameters view)))))))})
        screen (assoc transport :device :push-3 :input :view
                      :open! #(reset! display-handle ((:open! transport))))
        options {:session-id "push3-variation-capture" :user-mode? true :factory-buttons? false :expression-mode :poly-aftertouch
                 :cue-variation-pads? true :schedule! nil :display screen
                 :layout {:pads {[0 0] {:channel 3 :note 12} [0 1] {:channel 3 :note 13}}
                          :encoder-touches {:period {:channel 2 :note 9}}
                          :encoders {:period {:channel 2 :controller 19}}
                          :buttons {:cycle {:channel 4 :controller 28} :record {:channel 4 :controller 29}
                                    :ratio {:channel 4 :controller 30}}}
                 :encoder-bindings {:period {:param :period}}
                 :button-bindings {:cycle :variation/cycle :record :variation/record
                                   :ratio :variation/ratio-mode}
                 :midi {:open! #(do (reset! receive %) :captured)
                        ;; The overlay lights its pads (tolglow.surface.push-3, #547); nothing else is sent.
                        :send! (fn [_ batch] (when-not (every? pad-led? batch)
                                               (throw (ex-info "Unexpected Push 3 MIDI output" {:batch batch}))))
                        :close! (fn [_])}}
        worker-status #(when-let [handle @display-handle]
                         (select-keys ((:status! transport) handle)
                                      [:status :submitted :captured :dropped :error]))
        next-frame! (fn [expected?]
                      (loop [attempt 0]
                        (let [started (System/nanoTime)
                              frame (.poll staged 2 TimeUnit/SECONDS)]
                          (cond
                            (and frame (expected? frame)) frame
                            (or (nil? frame) (= 15 attempt))
                            (throw (ex-info "Expected captured display projection"
                                            {:frame frame :poll-attempt (inc attempt)
                                             :poll-elapsed-ms (/ (- (System/nanoTime) started) 1.0e6)
                                             :display-worker (worker-status)}))
                            :else (recur (inc attempt))))))]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            device (show/connect-device! runtime :push-3 options)
            current #(get-in (model runtime) [:instances id :params])
            projection (fn [layout] (show/cue-variation-preview runtime {:instance-id id :layout layout}))
            before (current)
            packet! #(while-ticking runtime (fn [] (@receive %)))
            cc! (fn [button value] (packet! [0xb4 button value]))
            button! (fn [button] (cc! button 127) (cc! button 0))
            pad! (fn [note] (packet! [0x93 note 100]) (packet! [0x93 note 0]))
            saved? #(some (fn [cell] (= :saved (:kind cell))) (:cells %))]
        ;; The sink transfers its first frame immediately. Establish the live
        ;; presentation before opening the overlay, whose transfer we control.
        (let [started (System/nanoTime)
              live (deref first-presentation 6000 nil)]
          (when-not (and live (nil? (:pad-overlay live)))
            (throw (ex-info "Expected initial live Push 3 display presentation"
                            {:frame live :startup-elapsed-ms (/ (- (System/nanoTime) started) 1.0e6)
                             :display-worker (worker-status)}))))
        (button! 28)
        (let [full (next-frame! #(= :full (:layout %)))]
          (is (= [[0 1]] (mapv :position (:cells full)))))
        (pad! 13)
        (is (= before (current)))
        (@transfer)
        (cc! 29 127)
        (button! 28)
        (cc! 29 0)
        (let [frame (next-frame! saved?)]
          (is (= [[:saved [0 0]] [:generated [0 1]]]
                 (mapv (juxt :kind :position) (:cells frame)))))
        (@transfer)
        (is (= :accepted (:status (submit! runtime {:op :param/set :instance-id id
                                                   :param :level :value 0.77}))))
        (packet! [0x93 13 100])
        (is (= :stale-variation (get-in (session/snapshot device) [:last-ack :code])))
        (is (= 0.77 (:level (current))))
        (next-frame! #(and (saved? %) (= 0.77 (:captured-level %))))
        (@transfer)
        (packet! [0x93 13 100])
        (is (= 0.77 (:level (current))) "A rejected pad remains overlay-owned until lift")
        (packet! [0x93 13 0])
        (let [choice (some #(when (= [0 1] (:position %)) %) (:cells (projection :full)))]
          (pad! 13)
          (is (= (:params choice) (select-keys (current) (keys (:params choice))))))
        (next-frame! #(and (saved? %) (= (:level (current)) (:captured-level %))))
        (@transfer)
        (pad! 12)
        (is (= before (current)))
        (button! 28)
        (let [rows (next-frame! #(= :rows (:layout %)))]
          (is (= :period (get-in rows [:rows 0 :param]))))
        (button! 30)
        (is (= :preferred (:ratio-mode (projection :rows))))
        (@transfer)
        (button! 30)
        (is (= :free (:ratio-mode (projection :rows))))
        (next-frame! #(= :free (:ratio-mode %)))
        (@transfer)
        (is (= :accepted (:status (submit! runtime {:op :param/set :instance-id id
                                                   :param :level :value 0.61}))))
        (session/refresh! device)
        (next-frame! #(and (saved? %) (= 0.61 (:captured-level %))))
        (@transfer)
        (cc! 29 127)
        (pad! 12)
        (cc! 29 0)
        (is (= :accepted (get-in (session/snapshot device) [:last-ack :status])))
        (let [saved (filter #(= :saved (:kind %)) (:cells (projection :rows)))]
          (is (= [0.61] (mapv #(get-in % [:params :level]) saved))))
        (let [period (:period (current))
              encoder! (fn [time bytes] (while-ticking runtime time #(@receive bytes)) (show/tick! runtime time))]
          (encoder! 10 [0xb0 49 127])
          (encoder! 20 [0xb0 57 127])
          (encoder! 30 [0x92 9 127])
          (encoder! 40 [0xb2 19 1])
          (is (and (ratio? (:period (current))) (not= period (:period (current)))))
          (encoder! 50 [0x82 9 0])
          (is (= period (:period (current))))
          (encoder! 60 [0xb0 57 0])
          (encoder! 70 [0xb0 49 0]))
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(defn- ratio-pad-session [runtime mode pads options]
  (let [callback (atom nil) surface (atom nil) midi-packets (atom [])
        captured {:session-id "push3-encoder-chooser" :user-mode? true :factory-buttons? false :schedule! nil :expression-mode mode
                  :cue-variation-pads? true
                  :layout {:pads (update-vals pads #(hash-map :channel 3 :note %))
                           :encoder-touches {:period {:channel 2 :note 9} :level {:channel 2 :note 10}}
                           :encoders {:period {:channel 2 :controller 19} :level {:channel 2 :controller 20}}
                           :buttons {:cycle {:channel 4 :controller 28}}}
                  :encoder-bindings {:period {:param :period} :level {:param :level}}
                  :button-bindings {:cycle :variation/cycle}
                  :display {:device :push-3 :input :view :presentation-receipts? true
                            :open! (constantly :capture) :render! (fn [_ view] (reset! surface view))
                            :close! (fn [_])}
                  :midi {:open! #(do (reset! callback %) :capture) :close! (fn [_])
                         :send! (fn [_ batch]
                                  (when-not (every? pad-led? batch)
                                    (throw (ex-info "Unexpected Push 3 MIDI output" {:batch batch})))
                                  (swap! midi-packets into batch))}}
        device (show/connect-device! runtime :push-3 (merge captured options))
        receive! #(@callback %)
        packet! #(while-ticking runtime (fn [] (receive! %)))
        overlay #(:pad-overlay @surface)]
    {:device device :receive! receive! :packet! packet! :view #(deref surface) :midi-packets midi-packets
     :press! #(packet! [0x93 % 100]) :lift! #(packet! [0x83 % 0])
     :present! #(presentation/presented! @surface) :overlay overlay
     :cell (fn [position] (some #(when (= position (:position %)) %) (:cells (overlay))))}))

(defn- exercise-ratio-pads [mode]
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            {:keys [device packet! press! lift! present! overlay cell]}
            (ratio-pad-session runtime mode {[0 7] 13 [1 6] 14 [3 7] 15 [0 6] 16} {})
            instance #(get-in (model runtime) [:instances id])
            param #(get-in (instance) [:params %])
            history #(get-in (model runtime) [:control :edit-history])]
        (packet! [0x92 9 127])
        (is (= :beat-ratios (:layout (overlay))))
        (is (= {:position [1 6] :label "4/3" :selected? false} (cell [1 6])))
        (is (nil? (cell [0 7])))
        (is (true? (:selected? (cell [0 6]))))
        (press! 14)
        (present!)
        (press! 14)
        (is (= 1 (param :period)))
        (lift! 14)
        (packet! [0x92 10 127])
        (let [level (param :level)]
          (packet! [0xb2 20 1])
          (is (> (param :level) level)))
        (packet! [0x82 10 0])
        (is (= :beat-ratios (:layout (overlay))))
        (press! 13)
        (lift! 13)
        (is (= 1 (param :period)))
        (present!)
        (press! 14)
        (is (= 4/3 (param :period)))
        (is (= "4/3" (:current-ratio (overlay))))
        (is (true? (:selected? (cell [1 6]))))
        (is (= #{id} (set (keys (:instances (model runtime))))))
        (let [expected (:value (variations/edit-parameter (model runtime) (instance) :period 1 {:mode :relative}))]
          (packet! [0xb2 19 1])
          (is (= expected (param :period)))
          (is (not= 4/3 expected)))
        (packet! [0x82 9 0])
        (is (nil? (overlay)))
        (present!)
        (lift! 14)
        (is (empty? (:open (history))))
        (let [last-change (get-in (history) [:nodes (:cursor (history))])]
          (is (= [:instance-param id :period] (:target last-change)))
          (is (= 1 (:before last-change)))
          (is (= (param :period) (:after last-change))))
        (doseq [[approximate exact position note] [[0.3333333333333333 1/3 [3 7] 15]
                                                   [1.0 1 [0 6] 16]]]
          (is (= :accepted (:status (submit! runtime {:op :param/set :instance-id id
                                                      :param :period :value approximate}))))
          (is (= approximate (param :period)))
          (packet! [0x92 9 127])
          (is (false? (:selected? (cell position))))
          (present!)
          (press! note)
          (is (= exact (param :period)))
          (is (= (str exact) (:current-ratio (overlay))))
          (is (true? (:selected? (cell position))))
          (lift! note)
          (packet! [0x82 9 0])
          (present!))
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(deftest push-3-ratio-pads-share-the-encoder-gesture-and-exact-owner-value
  (doseq [mode [:poly-aftertouch :mono-aftertouch]]
    (testing (name mode)
      (exercise-ratio-pads mode))))

(def ^:private initial-gradient
  [{:position 0.1 :color [1 0 0]} {:position 0.4 :color [0 1 0]} {:position 0.9 :color [0 0 1]}])

(defn- color-pad-model []
  (assoc-in (fixture-model) [:registry :effects :ember :params :gradient]
            {:type :gradient :default initial-gradient}))

(deftest push-3-gradient-pads-share-one-presented-palette-and-one-studio-undo
  (doseq [mode [:poly-aftertouch :mono-aftertouch]]
    (testing (name mode)
      (let [runtime (show/create-runtime {:model (color-pad-model) :workspace-options nil})]
        (try
          (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
                {:keys [device packet! press! lift! present! overlay cell midi-packets]}
                (ratio-pad-session runtime mode {[5 3] 13 [1 0] 14 [2 6] 15}
                                   {:encoder-bindings {:period {:param :gradient} :level {:param :level}}
                                    :pad-leds {:palette {21 [0.14 0.14 0.14] 22 [0.86 1 0.72] 23 [0 0.25 1]}}})
                value #(get-in (model runtime) [:instances id :params :gradient])
                instance-ids #(set (keys (:instances (model runtime))))
                history #(get-in (model runtime) [:control :edit-history])
                before-cursor (:cursor (history))]
            (packet! [0x92 9 127])
            (is (= [:color-pads :gradient initial-gradient]
                   ((juxt :layout :kind :draft) (overlay))))
            (is (= [[0x90 14 21] [0x90 15 22] [0x90 13 23]] @midi-packets))
            (press! 13)
            (present!)
            (press! 13)
            (is (= initial-gradient (:draft (overlay))) "Early presses stay consumed until pad lift")
            (lift! 13)
            (let [first-color (:color (cell [5 3]))
                  second-color (:color (cell [1 0]))
                  draft [{:position 0.0 :color first-color} {:position 1.0 :color second-color}]]
              (is (not= first-color second-color))
              (press! 13)
              (is (= [{:position 0.0 :color first-color}] (:draft (overlay))))
              (press! 14)
              (is (= draft (:draft (overlay))) "The second pad can arrive before the first redraw receives a receipt")
              (is (= [1 2] (mapv #(-> % cell :order) [[5 3] [1 0]])))
              (is (= 3 (count @midi-packets)) "A draft redraw keeps already sent pad colors")
              (packet! (if (= mode :mono-aftertouch) [0xd3 127] [0xa3 13 127]))
              (is (= draft (:draft (overlay))))
              (lift! 13)
              (press! 13)
              (is (= draft (:draft (overlay))) "Re-picking a pad leaves its stop in place")
              (is (= initial-gradient (value)))
              (is (= before-cursor (:cursor (history))))
              (is (= #{id} (instance-ids)))
              (packet! [0x82 9 0])
              (is (= draft (value)) (pr-str (:last-ack (session/snapshot device))))
              (is (nil? (overlay)))
              (is (= [[0x80 14 0] [0x80 15 0] [0x80 13 0]] (take-last 3 @midi-packets)))
              (press! 15)
              (present!)
              (lift! 15)
              (lift! 13)
              (lift! 14)
              (packet! [0x82 9 0])
              (is (= #{id} (instance-ids)))
              (let [{:keys [cursor nodes open]} (history)
                    node (get nodes cursor)
                    listener (access/listener-handler (studio/handler runtime) {})
                    {:keys [identity current-id position] :as projected} (studio-history listener)
                    saved (persistence/freeze (model runtime))
                    [http-status undo] (post runtime listener "/api/command"
                                             {:op :history/undo :runtime-id (first identity)
                                              :expected-epoch (peek identity) :expected-cursor current-id
                                              :expected-history-position position})]
                (is (= [(or before-cursor 0) [:instance-param id :gradient] initial-gradient draft]
                       ((juxt :parent :target :before :after) node)))
                (is (empty? open))
                (is (map? saved))
                (is (every? #(nil? (:unavailable-reason %)) (:nodes projected)))
                (is (= [200 :accepted (or before-cursor 0)] [http-status (:status undo) (:history-cursor undo)]))
                (is (= initial-gradient (value))))
              (press! 14)
              (lift! 14)
              (is (some #(= :merlot (:cue-id %)) (vals (:instances (model runtime)))))
              (is (empty? (:errors (session/snapshot device))))))
          (finally (show/stop! runtime)))))))

(deftest push-3-color-pads-commit-the-last-choice-and-respect-a-queued-write
  (let [runtime (show/create-runtime {:model (color-pad-model) :workspace-options nil})]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            {:keys [device packet! press! lift! present! overlay cell]}
            (ratio-pad-session runtime :poly-aftertouch {[5 3] 13 [1 0] 14}
                               {:encoder-bindings {:period {:param :tint}}})
            value #(get-in (model runtime) [:instances id :params :tint])
            original (value)
            touch! #(packet! [0x92 9 127])
            release! #(packet! [0x82 9 0])]
        (touch!)
        (is (= [:color-pads :color original] ((juxt :layout :kind :draft) (overlay))))
        (release!)
        (present!)
        (is (nil? (get-in (model runtime) [:control :edit-history :cursor])))
        (touch!)
        (present!)
        (press! 13)
        (let [choice (:color (cell [1 0]))]
          (press! 14)
          (is (= original (value)))
          (is (= choice (:draft (overlay))))
          (release!)
          (is (= choice (value))))
        (lift! 13)
        (lift! 14)
        (present!)
        (touch!)
        (present!)
        (press! 13)
        (let [cursor (get-in (model runtime) [:control :edit-history :cursor])
              other [0.2 0.3 0.4]
              reply (show/submit! runtime {:op :param/set :instance-id id :param :tint :value other})]
          (release!)
          (is (= :accepted (:status @reply)))
          (is (= :stale-color-pad (get-in (session/snapshot device) [:last-ack :code])))
          (is (= other (value)))
          (is (= cursor (get-in (model runtime) [:control :edit-history :cursor])))))
      (finally (show/stop! runtime)))))

(deftest push-3-mpe-gradient-owns-rotating-pad-voices-until-their-release
  (doseq [cue-gestures? [false true]]
    (testing (if cue-gestures? "cue gesture routing" "standard MPE routing")
      (let [runtime (show/create-runtime {:model (color-pad-model) :workspace-options nil})]
        (try
          (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
                {:keys [device packet! present! overlay]}
                (ratio-pad-session runtime :mpe {}
                                   {:zone {:manager-channel 0 :member-channels [1 2 3]}
                                    :mpe-note-cells {13 [5 3] 14 [1 3] 15 [1 0]}
                                    :cue-gestures? cue-gestures?
                                    :layout {:encoder-touches {:gradient {:channel 8 :note 9}}
                                             :encoders {:gradient {:channel 8 :controller 19}
                                                        :tempo {:channel 8 :controller 74}}
                                             :buttons {:cycle {:channel 4 :controller 28}}}
                                    :encoder-bindings {:gradient {:param :gradient}}})
                value #(get-in (model runtime) [:instances id :params :gradient])
                preview #(:draft (overlay))
                stop-colors #(mapv :color (preview))
                colors-close? (fn [a b] (every? true? (map #(< (Math/abs (- %1 %2)) 1e-9) a b)))
                history #(get-in (model runtime) [:control :edit-history])]
            (packet! [0x98 9 127])
            (is (= :gradient (:kind (overlay))))
            (packet! [0x91 13 96])
            (present!)
            (packet! [0xe1 127 127])
            (is (= initial-gradient (preview)))
            (packet! [0x81 13 0])
            (packet! [0x91 13 96])
            (packet! [0x92 14 96])
            (let [[first-pick second-pick] (stop-colors)]
              (is (= [0.0 1.0] (mapv :position (preview))))
              (testing "the free fixed-channel knob zooms while both stops stay held"
                (is (= {:bars 8} (:request (show/timeline runtime))))
                (packet! [0xb8 74 1])
                (is (= {:bars 4} (:request (show/timeline runtime))))
                (is (= [first-pick second-pick] (stop-colors)))
                (is (= initial-gradient (value))))
              (testing "unassigned pad pressure preserves both colors"
                (packet! [0xd1 86])
                (packet! [0xd2 42])
                (is (= [first-pick second-pick] (stop-colors))))
              (packet! [0xe1 127 127])
              (is (colors-close? (first (stop-colors)) (colors/hsl->rgb [11/16 1 0.5])))
              (is (= second-pick (second (stop-colors))))
              (packet! [0xb1 74 32])
              (is (colors-close? (first (stop-colors)) (colors/hsl->rgb [11/16 1 (/ 32.0 127)])))
              (is (= second-pick (second (stop-colors))))
              (is (not= first-pick (first (stop-colors))))
              (let [first-moving (first (stop-colors))]
                (packet! [0xe2 0 0])
                (is (colors-close? (second (stop-colors)) (colors/hsl->rgb [1/16 1 0.5])))
                (packet! [0xb2 74 96])
                (is (colors-close? (second (stop-colors)) (colors/hsl->rgb [1/16 1 (/ 96.0 127)])))
                (is (= first-moving (first (stop-colors)))))
              (packet! [0x81 13 0])
              (let [released (preview)]
                (packet! [0xb1 74 14])
                (packet! [0x93 13 96])
                (packet! [0xe1 0 0])
                (is (= released (preview)) "Release and reassignment leave the stop intact")
                (packet! [0xb3 74 64])
                (is (colors-close? (first (stop-colors)) (colors/hsl->rgb [11/16 1 (/ 64.0 127)])))
                (is (= (second released) (second (preview))))))
            (let [draft (preview)]
              (is (= initial-gradient (value)))
              (is (nil? (:cursor (history))))
              (packet! [0x88 9 0])
              (is (nil? (overlay)))
              (is (= draft (value)))
              (present!)
              (packet! [0xb2 74 10])
              (packet! [0xe3 0 0])
              (packet! [0x82 14 0])
              (packet! [0x83 13 0])
              (is (= draft (value)))
              (is (= #{id} (set (keys (:instances (model runtime))))))
              (let [{:keys [cursor nodes]} (history)
                    listener (access/listener-handler (studio/handler runtime) {})
                    {:keys [identity current-id position]} (studio-history listener)
                    [http-status undo] (post runtime listener "/api/command"
                                             {:op :history/undo :runtime-id (first identity)
                                              :expected-epoch (peek identity) :expected-cursor current-id
                                              :expected-history-position position})]
                (is (= 2 (count nodes)))
                (is (= [initial-gradient draft] ((juxt :before :after) (get nodes cursor))))
                (is (= [200 :accepted 0] [http-status (:status undo) (:history-cursor undo)]))
                (is (= initial-gradient (value)))
                (is (= {:bars 4} (:request (show/timeline runtime)))
                    "Undoing the gradient preserves the knob’s separate timeline zoom"))
              (packet! [0x91 15 96])
              (is (some #(= :merlot (:cue-id %)) (vals (:instances (model runtime)))))
              (packet! [0x81 15 0])
              (is (empty? (:errors (session/snapshot device))))))
          (finally (show/stop! runtime)))))))

(defn- xyz-model []
  (assoc-in (fixture-model) [:registry :effects :ember :params :xyz]
            {:type :vector :size 3 :default [0 1 2] :bounds [-20 20]
             :component-schemas [{:bounds [-14 7]} {:bounds [-6 15]} {:bounds [0 7] :step 1}]}))

(deftest push-3-xyz-keeps-one-draft-until-lift-and-records-one-undoable-edit
  (doseq [mode [:poly-aftertouch :mono-aftertouch]]
    (testing (name mode)
      (let [runtime (show/create-runtime {:model (xyz-model) :workspace-options nil})]
        (try
          (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
                {:keys [device packet! press! lift! present! overlay]}
                (ratio-pad-session runtime mode {[0 7] 13 [7 0] 14 [0 0] 15}
                                   {:encoder-bindings {:period {:param :xyz} :level {:param :level}}})
                parameter #(get-in (model runtime) [:instances id :params %])
                xyz #(parameter :xyz)
                history #(get-in (model runtime) [:control :edit-history])]
            (packet! [0x92 9 127])
            (is (= :xyz-pads (:layout (overlay))))
            (is (= [0 1 2] (:coordinates (overlay))))
            (press! 13)
            (present!)
            (press! 13)
            (is (= [0 1 2] (:coordinates (overlay))))
            (lift! 13)
            (packet! [0x92 10 127])
            (let [level (parameter :level)]
              (packet! [0xb2 20 1])
              (is (> (parameter :level) level)))
            (packet! [0x82 10 0])
            (is (= :xyz-pads (:layout (overlay))))
            (let [prior-cursor (:cursor (history))]
              (press! 13)
              (is (= [-14 15 2] (:coordinates (overlay))))
              (packet! [0xb2 19 63])
              (is (= [-14 15 7] (:coordinates (overlay))))
              (packet! [0xb2 19 127])
              (is (== 6 (peek (:coordinates (overlay)))))
              (press! 14)
              (is (= [-14 15 6.0] (:coordinates (overlay))))
              (lift! 14)
              (present!)
              (press! 14)
              (is (= [7 -6 6.0] (:coordinates (overlay))))
              (is (= [0 1 2] (xyz)))
              (is (= prior-cursor (:cursor (history))))
              (packet! [0x82 9 0])
              (is (nil? (overlay)))
              (is (= [7 -6 6.0] (xyz)))
              (is (= #{id} (set (keys (:instances (model runtime))))))
              (present!)
              (press! 14)
              (lift! 14)
              (lift! 13)
              (is (nil? (get-in (session/snapshot device) [:local :pad-overlay-generation])))
              (let [{:keys [cursor nodes open]} (history)
                    {before :before after :after parent :parent :keys [target]} (get nodes cursor)
                    listener (access/listener-handler (studio/handler runtime) {})
                    {:keys [current-id position] :as view} (studio-history listener)
                    by-id (into {} (map (juxt :id identity) (:nodes view)))
                    [runtime-id _ epoch] (:identity view)
                    [http-status undo] (post runtime listener "/api/command"
                                            {:op :history/undo :runtime-id runtime-id :expected-epoch epoch
                                             :expected-cursor current-id :expected-history-position position})]
                (is (= [:instance-param id :xyz] target))
                (is (= prior-cursor parent))
                (is (= [[0 1 2] [7 -6 6.0]] [before after]))
                (is (empty? open))
                (is (map? (persistence/freeze (model runtime))))
                (is (nil? (:target-unavailable-reason (by-id cursor))))
                (is (nil? (:unavailable-reason (by-id prior-cursor))))
                (is (= [200 :accepted prior-cursor] [http-status (:status undo) (:history-cursor undo)]))
                (is (= [0 1 2] (xyz)))))
            (is (empty? (:errors (session/snapshot device)))))
          (finally (show/stop! runtime)))))))

(deftest push-3-xyz-honors-integer-components-on-pads-and-turns
  (doseq [[authored-step step increment] [[nil nil 1] [2 nil 2] [2 3 3]]]
    (let [schema-path [:registry :effects :ember :params :xyz :component-schemas]
          axes [{:type :integer :bounds [0 10]}
                {:type :integer :bounds [-3 4]}
                (cond-> {:type :integer :bounds [0.2 10.8]} authored-step (assoc :step authored-step))]
          runtime (show/create-runtime {:model (assoc-in (xyz-model) schema-path axes) :workspace-options nil})]
      (try
        (let [id (:instance-id (submit! runtime {:op :cue/launch :cue-id :ember}))
              {:keys [device packet! present! press! lift! overlay]}
              (ratio-pad-session runtime :poly-aftertouch {[2 5] 13}
                                 {:encoder-bindings {:period (cond-> {:param :xyz} step (assoc :step step))}})
              coords #(:coordinates (overlay))
              selection (push-xyz/open-encoder (model runtime) id :xyz [[2 5]])
              command {:instance-id id :param :xyz :expected-value [0 1 2] :xyz-basis (:basis selection)}]
          (doseq [delta [Double/NaN Double/POSITIVE_INFINITY Double/NEGATIVE_INFINITY]]
            (is (= selection (:state (push-xyz/edit-encoder selection {:type :encoder :delta delta})))))
          (is (= (update selection :draft assoc 2 (+ 2 increment))
                 (:state (push-xyz/edit-encoder selection {:type :encoder :delta 1 :step step :fine? true}))))
          (is (push-xyz/admissible? (model runtime) (assoc command :value [3 2 1])))
          (is (not (push-xyz/admissible? (model runtime) (assoc command :value [3.5 2 1]))))
          (packet! [0x92 9 127])
          (present!)
          (press! 13)
          (lift! 13)
          (is (= [3 2 2] (coords)))
          (packet! [0xb2 19 1])
          (is (= [3 2 (+ 2 increment)] (coords)))
          (packet! [0xb2 19 63])
          (is (= [3 2 10] (coords)))
          (packet! [0xb2 19 127])
          (is (= [3 2 (- 10 increment)] (coords)))
          (packet! [0xb2 19 65])
          (is (= [3 2 1] (coords)))
          (packet! [0x82 9 0])
          (is (= [3 2 1] (get-in (model runtime) [:instances id :params :xyz])))
          (is (empty? (:errors (session/snapshot device)))))
        (finally (show/stop! runtime))))))

(deftest push-3-xyz-lift-refuses-to-overwrite-a-queued-edit
  (let [runtime (show/create-runtime {:model (xyz-model) :workspace-options nil})]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            {:keys [device packet! press! lift! present!]}
            (ratio-pad-session runtime :poly-aftertouch {[7 0] 14}
                               {:encoder-bindings {:period {:param :xyz}}})
            value [1 2 3]]
        (packet! [0x92 9 127])
        (present!)
        (press! 14)
        (lift! 14)
        (let [other (show/submit! runtime {:op :param/set :instance-id id :param :xyz :value value})]
          (packet! [0x82 9 0])
          (is (= :accepted (:status @other)))
          (is (= value (get-in (model runtime) [:instances id :params :xyz])))
          (is (nil? (get-in (model runtime) [:control :edit-history :cursor])))
          (is (every? #(not= :history/set-vector (:op %))
                      (map :command (vals (get-in (model runtime) [:control :history])))))
          (is (empty? (:errors (session/snapshot device))))))
      (finally (show/stop! runtime)))))

(deftest push-3-browser-receipt-restores-the-cue-grid-after-xyz-lift
  (let [runtime (show/create-runtime {:model (xyz-model) :workspace-options nil})
        captures {:open! (constantly :browser) :capture! (fn [_ view] view) :close! (constantly nil)}
        sink {:open! (constantly :display) :render! (fn [_ _]) :close! (constantly nil)}
        await (fn [device predicate]
                (let [deadline (+ (System/nanoTime) 3000000000)]
                  (loop []
                    ;; The asynchronous display writes a mailbox. With the test
                    ;; scheduler disabled, an explicit refresh consumes it.
                    (session/refresh! device)
                    (cond (predicate) true
                          (< (System/nanoTime) deadline) (do (Thread/sleep 5) (recur))
                          :else false))))]
    (try
      (submit! runtime {:op :cue/launch :cue-id :ember})
      (with-redefs [display/process-capture (constantly captures)]
        (let [transport (show/push-browser-display runtime {:device :push-3 :sink sink :presentation-receipts? true})
              {:keys [device packet! press! lift!]}
              (ratio-pad-session runtime :poly-aftertouch {[1 0] 14}
                                 {:encoder-bindings {:period {:param :xyz}} :display transport})
              local #(:local (session/snapshot device))]
          (packet! [0x92 9 127])
          (is (await device #(= :xyz-pads (get-in (local) [:pad-overlay-presented :layout]))))
          (packet! [0x82 9 0])
          (is (await device #(nil? (:pad-overlay-generation (local)))))
          (press! 14)
          (lift! 14)
          (is (some #(= :merlot (:cue-id %)) (vals (:instances (model runtime)))))))
      (finally (show/stop! runtime)))))

(deftest push-3-free-ratios-include-the-current-value-at-a-bounded-grid-position
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            {:keys [packet! overlay cell]} (ratio-pad-session runtime :poly-aftertouch
                                             {[0 6] 16 [1 6] 14} {})]
        (is (= :accepted (:status (submit! runtime {:op :cue-variation/ratio-mode :instance-id id :mode :free}))))
        (is (= :accepted (:status (submit! runtime {:op :cue-variation/ratio-set :instance-id id
                                                    :param :period :numerator 5 :denominator 11}))))
        (packet! [0x92 9 127])
        (is (= :free (:ratio-mode (overlay))))
        (is (= "4/3" (:label (cell [1 6]))))
        (is (= "5/11" (:label (cell [0 6]))))
        (is (= "5/11" (:current-ratio (overlay))))
        (is (= ["5/11"] (mapv :label (filter :selected? (:cells (overlay))))))
        (is (= 2 (count (:cells (overlay)))))
        (packet! [0x82 9 0]))
      (finally (show/stop! runtime)))))

(deftest push-3-free-mode-reserves-the-only-captured-pad-for-an-actionable-ratio
  (doseq [[position current] [[[0 6] 1/3] [[1 6] 4/3]]]
    (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
      (try
        (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
              {:keys [packet! press! lift! present! overlay cell]}
              (ratio-pad-session runtime :poly-aftertouch {position 14} {})
              period #(get-in (model runtime) [:instances id :params :period])]
          (is (= :accepted (:status (submit! runtime {:op :cue-variation/ratio-mode :instance-id id :mode :free}))))
          (is (= :accepted (:status (submit! runtime {:op :param/set :instance-id id :param :period :value current}))))
          (packet! [0x92 9 127])
          (is (= :free (:ratio-mode (overlay))))
          (let [{:keys [label selected?]} (cell position)]
            (is (string? label))
            (is (false? selected?))
            (present!)
            (press! 14)
            (is (not= current (period)))
            (is (= label (str (period)))))
          (lift! 14)
          (packet! [0x82 9 0]))
        (finally (show/stop! runtime))))))

(deftest push-3-ratio-chooser-names-its-cue-through-a-scheduled-selection-change
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
    (try
      (let [{ember :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            {:keys [device receive! packet! press! lift! present! view overlay]}
            (ratio-pad-session runtime :poly-aftertouch {[1 0] 13 [1 6] 14} {:launch-grid {:beats 1}})]
        (show/tick! runtime 100)
        (receive! [0x93 13 100])
        (show/tick! runtime 100)
        (let [pending (:pending-cue-launches (show/snapshot runtime))]
          (is (= [:merlot] (mapv :cue-id pending))))
        (packet! [0x92 9 127])
        (is (= "Ember · period" (:title (overlay))))
        (show/tick! runtime 510)
        (session/refresh! device)
        (is (= :merlot (get-in (view) [:cue :id])))
        (is (= "Ember · period" (:title (overlay))))
        (present!)
        (press! 14)
        (is (= 4/3 (get-in (model runtime) [:instances ember :params :period])))
        (is (= #{:ember :merlot} (set (map :cue-id (vals (:instances (model runtime)))))))
        (lift! 14)
        (packet! [0x82 9 0])
        (is (nil? (overlay)))
        (lift! 13)
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(defn- queue-captured-pad! [runtime receive! note]
  (let [before @(:ingress-order runtime)
        result (future (receive! [0x93 note 100]))
        deadline (+ (System/nanoTime) 3000000000)]
    (try
      (loop []
        (when (= before @(:ingress-order runtime))
          (when (> (System/nanoTime) deadline)
            (throw (ex-info "Captured pad did not enqueue its sample" {})))
          (Thread/sleep 2)
          (recur)))
      (show/tick! runtime 0)
      (when (= ::timeout (deref result 6000 ::timeout))
        (throw (ex-info "Captured sample did not receive an owner receipt" {})))
      (finally (future-cancel result)))))

(deftest push-3-free-only-schema-and-stale-queued-pad-samples
  (let [schema {:type :number :default 5/4 :bounds [1 2] :semantic/type :beat-ratio
                :ratio-components {:numerator [5 5] :denominator [4 4]}}
        configured (assoc-in (fixture-model) [:registry :effects :ember :params :period] schema)
        runtime (show/create-runtime {:model configured :workspace-options nil})]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            {:keys [device receive! packet! press! lift! present! overlay cell]}
            (ratio-pad-session runtime :mono-aftertouch {[1 6] 14} {})
            period #(get-in (model runtime) [:instances id :params :period])
            set-mode {:op :cue-variation/ratio-mode :instance-id id}
            write-approximation {:op :param/set :instance-id id :param :period :value 1.25}
            touch! #(packet! [0x92 9 127])
            release! #(do (packet! [0x82 9 0]) (present!))]
        (touch!)
        (is (nil? (overlay)))
        (release!)
        (is (= :accepted (:status (submit! runtime (assoc set-mode :mode :free)))))
        (is (= :accepted (:status (submit! runtime write-approximation))))
        (touch!)
        (is (= [{:position [1 6] :label "5/4" :selected? false}] (:cells (overlay))))
        (present!)
        (press! 14)
        (is (= 5/4 (period)))
        (is (true? (:selected? (cell [1 6]))))
        (lift! 14)
        (release!)
        (doseq [earlier [(assoc set-mode :mode :preferred) {:op :cue/delete :cue-id :ember}]]
          (is (= :accepted (:status (submit! runtime write-approximation))))
          (is (= :accepted (:status (submit! runtime (assoc set-mode :mode :free)))))
          (touch!)
          (is (= :free (:ratio-mode (overlay))))
          (present!)
          (let [prior (show/submit! runtime earlier)]
            (is (not (realized? prior)))
            (queue-captured-pad! runtime receive! 14)
            (is (= :accepted (:status @prior))))
          (is (= :stale-ratio-pad (get-in (session/snapshot device) [:last-ack :code])))
          (is (= 1.25 (period)))
          (is (nil? (overlay)))
          (lift! 14)
          (release!)
          (is (empty? (get-in (model runtime) [:control :edit-history :open]))))
        (let [forged (submit! runtime {:op :gesture/sample :instance-id id :param :period :value 5/4
                                       :source {:adapter :push-3 :session-id "push3-encoder-chooser"}
                                       :sample-context {}})]
          (is (= :operator-required (:code forged)))
          (is (= 1.25 (period))))
        (is (empty? (:errors (session/snapshot device)))))
      (finally (show/stop! runtime)))))

(deftest exact-ratios-and-banked-states-survive-the-owned-save-restore
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
    (try
      (let [{id :instance-id} (submit! runtime {:op :cue/launch :cue-id :ember})
            ratio {:op :cue-variation/ratio-set :instance-id id :param :period :numerator 5 :denominator 11}
            generation (:epoch (model runtime))
            projection #(show/cue-variation-preview runtime {:instance-id % :layout :rows})]
        (is (= :invalid-beat-ratio (:code (submit! runtime ratio))))
        (is (= :accepted (:status (submit! runtime {:op :cue-variation/ratio-mode :instance-id id :mode :free}))))
        (is (= :accepted (:status (submit! runtime ratio))))
        (is (= 5/11 (get-in (model runtime) [:instances id :params :period])))
        (is (= :invalid-beat-ratio (:code (submit! runtime (assoc ratio :denominator 11.0)))))
        (is (= :invalid-beat-ratio (:code (submit! runtime (assoc ratio :numerator 10 :denominator 22)))))
        (let [advance (fn [fine?] (:value (variations/edit-parameter (model runtime)
                                                (get-in (model runtime) [:instances id]) :period 1
                                                {:mode :relative :fine? fine?})))]
          (is (= (advance false) (advance true)))
          (is (not= 5/11 (advance true)))
          (is (or (integer? (advance true)) (ratio? (advance true)))))
        (let [p (projection id) command (assoc (choice p :cue-variation/append nil) :command-id "append-once")]
          (is (= (submit! runtime command) (submit! runtime command))))
        (let [source (show/export-show-source runtime)
              restore (show/submit! runtime :import {:source source})]
          (show/tick! runtime 0)
          (is (= :accepted (:status @restore)))
          (let [restored-id (:id (first (vals (:instances (model runtime)))))
                p (projection restored-id)
                old (assoc (choice p :cue-variation/apply [0 0]) :epoch generation)]
            (is (= :free (:ratio-mode p)))
            (is (= :stale-epoch (:code (submit! runtime old))))
            (is (= :accepted (:status (submit! runtime (assoc ratio :instance-id restored-id :numerator 1 :denominator 1)))))
            (is (= 1 (get-in (model runtime) [:instances restored-id :params :period])))
            (is (= :accepted (:status (submit! runtime (choice (projection restored-id) :cue-variation/apply [0 0])))))
            (is (= 5/11 (get-in (model runtime) [:instances restored-id :params :period]))))))
      (finally (show/stop! runtime)))))

(deftest push-browser-projection-keeps-the-presentation-receipt
  ;; Waveform and Room projections build new maps. Without the device view's
  ;; metadata the session never sees a closed overlay presented, so encoder
  ;; touch could not open the ratio chooser after the variation overlay.
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
    (try
      (let [{project! :project!} (with-redefs [display/browser-display
                                               (fn [options] {:project! (:project! options)
                                                              :open! (fn []) :close! (fn [_])})]
                                   (show/push-browser-display runtime {}))
            receipt (fn [_])]
        (doseq [view [{:display-mode :parameters} {:display-mode :simulator}
                      {:pad-overlay {:layout :full} :display-mode :parameters}]]
          (is (identical? receipt (::presentation/receipt
                                   (meta (project! (with-meta view {::presentation/receipt receipt})))))
              (pr-str view))))
      (finally (show/stop! runtime)))))

(defn- at! [runtime time payload & [authority]]
  (let [reply (show/submit! runtime :command payload authority)]
    (show/tick! runtime time)
    (deref reply 2000 ::missing)))

(deftest human-edits-auto-save-recent-cue-states-that-restore-atomically
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})]
    (try
      (let [{id :instance-id} (at! runtime 0 {:op :cue/launch :cue-id :ember})
            level! (fn [time value & [source]]
                     (at! runtime time (cond-> {:op :param/set :instance-id id :param :level :value value}
                                         source (assoc :source source))))
            recent #(get-in (model runtime) [:extensions variations/state-key :ember :recent])
            levels #(mapv :level (recent))
            states #(first (filter (comp #{:ember} :cue-id) (show/cue-recent-states runtime)))]
        (testing "the launch's default state is not remembered"
          (is (empty? (recent))))
        (testing "three separate tweaks give three newest-first states"
          (level! 1000 0.2) (level! 4000 0.4) (level! 8000 0.6)
          (is (= [0.6 0.4 0.2] (levels))))
        (testing "one Studio drag (writes within the window) stays one state"
          (level! 12000 0.72) (level! 12500 0.75) (level! 13200 0.8)
          (is (= [0.8 0.6 0.4 0.2] (levels))))
        (testing "agent and automation writes never auto-save"
          (level! 20000 0.33 {:adapter :agent :session-id "a"})
          (is (= [0.8 0.6 0.4 0.2] (levels))))
        (testing "a completed operator gesture is one tweak"
          (let [gesture {:instance-id id :param :level :control-id :encoder-1 :gesture-id :g1
                         :source {:adapter :push-3 :session-id "push"}}
                operator {:operator-id :front-of-house}]
            (is (= :accepted (:status (at! runtime 30000 (assoc gesture :op :gesture/begin) operator))))
            (at! runtime 30100 (assoc gesture :op :gesture/sample :sequence 1 :value 0.9) operator)
            (is (= [0.8 0.6 0.4 0.2] (levels)) "a sample is not yet a tweak")
            (is (= :accepted (:status (at! runtime 30200 (assoc gesture :op :gesture/end :last-sequence 1) operator))))
            (is (= [0.9 0.8 0.6 0.4 0.2] (levels)))))
        (testing "the projection lists the running cue first with digests"
          (let [{:keys [running? instance-id slots swatch]} (states)]
            (is (true? running?))
            (is (= id instance-id))
            (is (string? swatch))
            (is (= [0 1 2 3 4] (mapv :slot slots)))
            (is (= (recent) (mapv :params slots)))
            (is (= (mapv :params slots)
                   (mapv :params (:recent (show/cue-variation-preview runtime {:instance-id id :layout :rows})))))))
        (testing "a slot restores its whole state in one revision"
          (let [{:keys [params digest]} (get-in (states) [:slots 3])
                revision (:revision (model runtime))
                ack (at! runtime 40000 {:op :cue-variation/recall-recent :instance-id id :slot 3 :digest digest})]
            (is (= :accepted (:status ack)) (pr-str ack))
            (is (= params (select-keys (get-in (model runtime) [:instances id :params]) (keys params))))
            (is (= (inc revision) (:revision (model runtime))))
            (is (= 0.4 (get-in (model runtime) [:instances id :params :level])))
            (is (= [0.9 0.8 0.6 0.4 0.2] (levels)) "restoring is not a tweak, the ring keeps its order")))
        (testing "touching an encoder without turning it is not a tweak"
          (let [gesture {:instance-id id :param :level :control-id :encoder-1 :gesture-id :touch
                         :source {:adapter :push-3 :session-id "push"}}
                operator {:operator-id :front-of-house}]
            (at! runtime 40500 (assoc gesture :op :gesture/begin) operator)
            (at! runtime 40600 (assoc gesture :op :gesture/end :last-sequence 0) operator)
            (is (= [0.9 0.8 0.6 0.4 0.2] (levels)))))
        (testing "sensor streams never auto-save"
          (level! 40700 0.55 {:adapter :sensor :device-id "watch"})
          (is (= [0.9 0.8 0.6 0.4 0.2] (levels))))
        (testing "the digest names the state; the slot is only a hint"
          (let [{:keys [digest params]} (get-in (states) [:slots 1])]
            (is (= :accepted (:status (at! runtime 40800 {:op :cue-variation/recall-recent :instance-id id
                                                          :slot 4 :digest digest}))))
            (is (= (:level params) (get-in (model runtime) [:instances id :params :level])))
            (is (= :stale-variation (:code (at! runtime 41000 {:op :cue-variation/recall-recent :instance-id id
                                                               :slot 1 :digest "gone"}))))))
        (testing "Shift pins a recent state into the manual bank"
          (let [{:keys [params digest]} (get-in (states) [:slots 2])]
            (is (= :accepted (:status (at! runtime 42000 {:op :cue-variation/pin-recent :instance-id id
                                                          :slot 2 :digest digest}))))
            (is (= [params] (get-in (model runtime) [:extensions variations/state-key :ember :bank])))))
        (testing "returning to the defaults saves nothing and ends the drag"
          (level! 45000 0.7)
          (level! 45500 0.71)
          (is (= [0.71 0.9 0.8] (take 3 (levels))) "0.71 did not replace the completed 0.9 tweak"))
        (testing "a drag passing through a saved state keeps that state"
          (level! 48000 0.8)
          (is (= [0.8 0.71 0.9] (take 3 (levels))) "0.8 moved to the front")
          (level! 48300 0.81)
          (is (= [0.81 0.8 0.71 0.9] (take 4 (levels)))))
        (testing "a Studio save leaves out the write run marker"
          (is (some? (get-in (model runtime) [:extensions variations/recent-edit-key :ember])))
          (is (not (re-find #"recent-edit" (show/export-show-source runtime)))))
        (testing "the ring keeps eight and survives save and restore"
          (doseq [k (range 10)] (level! (+ 50000 (* 2000 k)) (+ 0.05 (* 0.01 k))))
          (is (= 8 (count (recent))))
          (let [saved (recent)
                restore (show/submit! runtime :import {:source (show/export-show-source runtime)})]
            (show/tick! runtime 80000)
            (is (= :accepted (:status @restore)))
            (is (= saved (recent)))
            (is (= saved (mapv :params (:slots (states))))))))
      (finally (show/stop! runtime)))))

(deftest push-recent-states-overlay-pages-cues-by-column-and-restores-or-launches
  (let [runtime (show/create-runtime {:model (fixture-model) :workspace-options nil})
        {:keys [project input]} push-variations/pad-overlay
        cycle {:type :control-change :controller 50 :raw-value 127}
        next-page {:type :control-change :controller 63 :raw-value 127}]
    (try
      (let [{id :instance-id} (at! runtime 0 {:op :cue/launch :cue-id :ember})
            _ (doseq [[t v] [[1000 0.2] [4000 0.4] [8000 0.6]]]
                (at! runtime t {:op :param/set :instance-id id :param :level :value v}))
            ember-cue (get-in (model runtime) [:registry :cues :ember])
            extra (map #(keyword (str "copy-" %)) (range 11))
            saved {:level 0.5 :period 1 :tint [0.2 0.4 1.0]}]
        ;; Eleven stopped copies of Ember, each with one saved state: 12 cues.
        (swap! (:state runtime) update :model
               (fn [m] (reduce (fn [m cue-id]
                                 (-> m (assoc-in [:registry :cues cue-id] (assoc ember-cue :id cue-id :name (name cue-id)))
                                     (assoc-in [:extensions variations/state-key cue-id :recent] [saved])))
                               m extra)))
        (let [m (model runtime)
              opened (:state (input {:layout :knob-presets} cycle m {}))
              p0 (project opened m nil)
              display (:display p0)]
          (is (= {:layout :recent-states :page 0} opened))
          (testing "twelve cues give two pages; the running cue is first"
            (is (= 2 (:pages display)))
            (is (= 8 (count (:columns display))))
            (is (= [:ember true 3] ((juxt :cue-id :running? :count) (first (:columns display)))))
            (is (= "#f45232" (:swatch (first (:columns display))))))
          (testing "column x holds the cue's slots, newest at the bottom, in the colour each restores"
            (is (= #{[0 0] [0 1] [0 2]} (set (keep #(when (= 0 (first (:position %))) (:position %)) (:cells (:view p0))))))
            (is (= [230 102 38] (get (:colors p0) [0 0])) "Ember's tint at slot 0")
            (is (= [15 31 77] (get (:colors p0) [1 0])) "a stopped cue's tint, dimmed"))
          (let [p1 (project (:state (input opened next-page m {:presented (:display p0)})) m p0)]
            (testing "paging follows the display names"
              (is (= 1 (get-in p1 [:display :page])))
              (is (= ["copy-6" "copy-7" "copy-8" "copy-9"] (mapv :name (get-in p1 [:display :columns]))))))
          (let [press (fn [position record?] (:commands (input opened {:type :note-on} m
                                                                 {:position position :presented (:view p0)
                                                                  :record? record?})))
                [recall] (press [0 1] false)
                [pin] (press [0 1] true)
                [launch] (press [1 0] false)]
            (testing "a running cue's pad restores, Record + pad pins"
              (is (= :cue-variation/recall-recent (:op recall)))
              (is (= :accepted (:status (at! runtime 9000 recall))))
              (is (= 0.4 (get-in (model runtime) [:instances id :params :level])))
              (is (= :cue-variation/pin-recent (:op pin))))
            (testing "a stopped cue's pad launches it with that state"
              (is (= {:op :cue/launch :cue-id :copy-0 :launch {:params saved}} launch))
              (let [{launched :instance-id :as ack} (at! runtime 9100 launch)]
                (is (= :accepted (:status ack)) (pr-str ack))
                (is (= saved (select-keys (get-in (model runtime) [:instances launched :params]) (keys saved))))))
            (testing "a second page press waits until the first page is presented"
              (is (= opened (:state (input opened next-page m {:presented nil})))))
            (testing "a stopped cue's state that no longer fits its effect is pink and inert"
              (let [m (assoc-in m [:extensions variations/state-key :copy-0 :recent] [{:level 0.5}])
                    p (project opened m nil)
                    cell (some #(when (= [1 0] (:position %)) %) (:cells (:view p)))]
                (is (true? (:stale? cell)))
                (is (= [100 20 55] (get (:colors p) [1 0])))
                (is (empty? (:commands (input opened {:type :note-on} m {:position [1 0] :presented (:view p)}))))))
            (testing "Cycle closes the overlay"
              (is (nil? (:state (input opened cycle m {})))))))
        (testing "the Push 2 display names each column's cue in its colour"
          (let [panel (push-2-display/recent-states-panel
                       {:pad-overlay (:display (project {:layout :recent-states :page 0} (model runtime) nil))})]
            (is (= "Recent states  1/2" (:title panel)))
            (is (= {:label "Ember" :text "3 saved" :rgb [244 82 50] :dim? false :value 1.0} (first (:columns panel)))))))
      (finally (show/stop! runtime)))))

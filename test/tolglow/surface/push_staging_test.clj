(ns tolglow.surface.push-staging-test
  "Virtual MIDI enters the real codecs and owner. Only the MIDI transport
  and display are captures. Push 3 uses an explicit synthetic layout."
  (:require [afterglow.control.codecs.push-2 :as push-2-midi]
            [afterglow.control.devices.session :as session]
            [afterglow.control.model :as control]
            [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.access :as access]
            [tolglow.transit :as transit])
  (:import [java.io ByteArrayInputStream]))

(defn- model []
  (control/new-show
   {:show-id :push-stage :transport {:playing? true :beat 0.0 :bpm 120.0}
    :registry {:effects {:wash {:id :wash :name "Wash" :version 1
                                :params {:level {:type :number :name "Level" :default 0.25
                                                 :bounds [0 1] :step 0.125}}
                                :outputs {:dimmer {:op :param :key :level}}}}
               :cues {:ember {:id :ember :version 1 :name "Ember" :effect-id :wash :color [1.0 0.25 0.0]}}}
    :pages {:main {:id :main :name "Main" :rows 8 :columns 8 :cells {[0 0] :ember}}}
    :rig {:fixtures []}}))

(defn- options [kind grid]
  (merge {:session-id "staging" :schedule! nil :launch-grid grid}
         (case kind
           :push-2 {:staged-cue-launch true :timeout-ms 60000}
           :push-3 {:user-mode? true :expression-mode :poly-aftertouch
                    :encoder-bindings {:encoder-1 {:param :level :step 0.125}}
                    :staged-cue-launch {:cancel-button :delete :undo-button :undo}
                    :layout {:pads {[0 0] {:channel 0 :note 36}}
                             :buttons {:shift {:channel 0 :controller 49}
                                       :delete {:channel 0 :controller 118}
                                       :undo {:channel 0 :controller 119}}
                             :encoders {:encoder-1 {:channel 0 :controller 71}}
                             :encoder-touches {:encoder-1 {:channel 0 :note 0}}}})))

(defn- with-capture
  ([kind grid run] (with-capture kind grid {} run))
  ([kind grid overrides run]
   (let [runtime (show/create-runtime (merge {:model (model) :workers 1 :workspace-options nil}
                                             (:runtime-options overrides)))
         time (atom 0)
         receive! (atom nil)
         views (atom [])
         midi-sent (atom [])
         commands (atom [])
         delay-next (atom nil)
         refuse-next (atom nil)
         midi {:open! (fn [receive] (reset! receive! receive) :capture)
               :send! (fn [_ messages] (swap! midi-sent into messages))
               :close! (fn [_])}
         display (cond-> {:open! (constantly :capture)
                          :render! (fn [_ view] (swap! views conj view))
                          :close! (fn [_])}
                   (= :push-3 kind) (assoc :device :push-3 :input :view))
         submit! show/submit!]
     (try
       (with-redefs [show/now-ms (fn [_] (if (:capture-clock? overrides) @time 0))
                     show/submit! (fn submit-and-tick
                                    ([owner command] (submit-and-tick owner :command command nil))
                                    ([owner type command] (submit-and-tick owner type command nil))
                                    ([owner type command authority]
                                     (let [op (:op command)
                                           refuse? (and op (compare-and-set! refuse-next op nil))
                                           delay? (and op (compare-and-set! delay-next op nil))
                                           receipt (if refuse?
                                                     (doto (promise) (deliver {:status :rejected :code :queue-full}))
                                                     (submit! owner type command authority))]
                                       (when-not delay? (show/tick! owner (swap! time inc)))
                                       (swap! commands conj {:command command :authority authority
                                                             :ack (deref receipt 0 {:status :pending})})
                                       receipt)))]
         (let [connect! (fn []
                          (let [device (show/connect-device! runtime kind
                                                             (merge (options kind grid)
                                                                    (dissoc overrides :runtime-options :capture-clock?)
                                                                    {:midi midi :display display}))]
                            (when (= :push-2 kind)
                              (doseq [index (range 128)]
                                (@receive! (assoc (push-2-midi/palette-write 0 index [0 0 0 0]) 6 4))))
                            device))]
           (run {:runtime runtime :device (connect!) :receive! receive! :time time
                 :commands commands :views views :midi-sent midi-sent :delay-next delay-next :refuse-next refuse-next
                 :enqueue! #(submit! runtime %1 %2 nil)
                 :reconnect! (fn [] (show/disconnect-device! runtime "staging") (connect!))})))
       (finally (show/stop! runtime))))))

(defn- send! [{:keys [receive!]} & messages]
  (doseq [bytes messages] (@receive! bytes)))

(def ^:private shift-down [0xb0 49 127])

(def ^:private shift-up [0xb0 49 0])

(def ^:private pad-down [0x90 36 100])

(def ^:private pad-up [0x80 36 0])

(def ^:private right-pad-down [0x90 37 100])

(def ^:private right-pad-up [0x80 37 0])

(def ^:private touch-down [0x90 0 127])

(def ^:private touch-up [0x80 0 0])

(def ^:private detent [0xb0 71 1])

(def ^:private undo-down [0xb0 119 127])

(def ^:private undo-up [0xb0 119 0])

(def ^:private delete-down [0xb0 118 127])

(def ^:private delete-up [0xb0 118 0])

(defn- open-stage! [{:keys [runtime] :as capture}]
  (send! capture shift-down pad-down shift-up)
  (first (show/staged-cues runtime)))

(defn- stage-level [runtime] (get-in (first (show/staged-cues runtime)) [:params :level]))

(defn- instances [runtime] (vec (vals (get-in @(:state runtime) [:model :instances]))))

(defn- owner-ops [commands] (mapv (comp :op :command) @commands))

(defn- studio-history!
  ([runtime choice]
   (let [{:keys [current-id nodes]} (show/operator-history runtime)
         node-id (:id (last (filter #(= current-id (:parent-id %)) nodes)))]
     (studio-history! runtime choice node-id)))
  ([runtime choice node-id]
   (let [{:keys [current-id position]} (show/operator-history runtime)
        request (cond-> {:op choice :runtime-id (:id runtime) :expected-epoch 0
                         :expected-cursor current-id :expected-history-position position
                         :command-id (str "studio-" choice "-" position)}
                  (#{"history/redo" "history/select"} choice) (assoc :node-id node-id))
        app (access/listener-handler (studio/handler runtime) {})
        response (app {:request-method :post :uri "/api/command"
                       :headers {"host" "localhost" "content-type" "application/json"
                                 "x-tolglow-form" "studio-v1" "accept" "application/transit+json"}
                       :body (ByteArrayInputStream. (.getBytes ^String (json/write-str request) "UTF-8"))})]
     [(:status response) (transit/decode (:body response))])))

(defn- with-dimmer-capture [kind overrides run]
  (let [packets (atom [])
        fixture {:id :left :universe 1 :address 1 :channels {:dimmer 1}}
        model (assoc-in (model) [:rig :fixtures] [fixture])
        sink {:send! (fn [universes _]
                       (when-let [^bytes packet (get universes 1)]
                         (swap! packets conj (bit-and 255 (aget packet 0)))))}]
    (with-capture kind :off (assoc overrides :capture-clock? true :runtime-options {:model model :sink sink})
      #(run (assoc % :packets packets)))))

(defn- live-level [runtime] (get-in (first (instances runtime)) [:params :level]))

(deftest both-pushes-travel-running-history-and-defer-a-redo-fork-to-studio
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-dimmer-capture kind {:staged-cue-launch nil}
        (fn [{:keys [runtime device time commands views midi-sent packets] :as capture}]
          (send! capture pad-down pad-up touch-down detent touch-up)
          (is (= [0.375 96] [(live-level runtime) (peek @packets)]))
          (send! capture undo-down undo-down undo-up)
          (is (= [0.25 64] [(live-level runtime) (peek @packets)]))
          (let [undos (filter #(= :history/undo (get-in % [:command :op])) @commands)]
            (is (= 1 (count undos)))
            (is (= [1 1 :accepted] (let [{:keys [command ack]} (first undos)]
                                    [(:expected-cursor command) (:expected-history-position command) (:status ack)])))
            (is (str/starts-with? (get-in (first undos) [:authority :operator-id]) (name kind))))
          (send! capture shift-down undo-down undo-up shift-up)
          (is (= [0.375 96] [(live-level runtime) (peek @packets)]))
          (send! capture undo-down undo-up touch-down detent detent touch-up)
          (is (= [0.5 128] [(live-level runtime) (peek @packets)]))
          (send! capture undo-down undo-up)
          (let [count-before (count @commands)
                tree (show/operator-history runtime)]
            (send! capture shift-down undo-down undo-up shift-up)
            (is (= count-before (count @commands)))
            (is (= tree (show/operator-history runtime)))
            (is (= [0.25 64] [(live-level runtime) (peek @packets)]))
            (is (= "Choose a redo branch in Studio" (:title (peek @views))))
            (is (some #{[0xb0 119 127]} @midi-sent))
            (is (= 200 (first (studio-history! runtime "history/select" 1))))
            (is (= [0.375 96] [(live-level runtime) (peek @packets)])))
          (show/tick! runtime (swap! time + 1600))
          (session/refresh! device)
          (is (not= "Choose a redo branch in Studio" (:title (peek @views))))
          (is (= [[0xb0 119 127] [0xb0 119 0]]
                 (into [] (filter #(= [0xb0 119] (vec (take 2 %)))) @midi-sent)))
          (is (empty? (:errors (session/snapshot device)))))))))

(deftest staged-undo-keeps-its-lift-and-general-navigation-resumes-afterward
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off
        (fn [{:keys [runtime commands] :as capture}]
          (send! capture pad-down pad-up touch-down detent touch-up undo-down)
          (is (= 0.25 (live-level runtime)))
          (is (:stage-id (open-stage! capture)))
          ;; The lift is still owned by the earlier general press.
          (send! capture undo-up touch-down detent touch-up undo-down)
          (is (= 0.25 (stage-level runtime)))
          (send! capture delete-down delete-up undo-down undo-up pad-up)
          (is (empty? (show/staged-cues runtime)))
          (is (= 2 (count (filter #{:history/undo} (owner-ops commands)))))
          (send! capture shift-down undo-down undo-up shift-up)
          (is (= 0.375 (live-level runtime)))
          (is (= :history/redo (peek (owner-ops commands)))))))))

(defn- cancel-from-repl! [{:keys [runtime time enqueue!]} {:keys [stage-id sequence]}]
  (let [receipt (enqueue! :command (merge (select-keys (show/snapshot runtime) [:show-id :epoch])
                                          {:op :cue-stage/cancel :stage-id stage-id :stage-sequence sequence
                                           :command-id (str "other-operator-cancel/" stage-id)
                                           :source {:adapter :repl :session-id "history-fixture"}}))]
    (show/tick! runtime (swap! time inc))
    (deref receipt 1000 nil)))

(deftest external-stage-cancellation-releases-fresh-undo-but-keeps-a-held-lift
  (doseq [kind [:push-2 :push-3] held? [false true]]
    (testing (str (name kind) (if held? " held Undo" " fresh Undo"))
      (with-capture kind :off
        (fn [{:keys [runtime commands] :as capture}]
          (send! capture pad-down pad-up touch-down detent touch-up)
          (let [stage (open-stage! capture)]
            (when held? (send! capture undo-down))
            (is (= :accepted (:status (cancel-from-repl! capture stage))))
            (is (empty? (show/staged-cues runtime)))
            (when held?
              (send! capture undo-down undo-up)
              (is (not-any? #{:history/undo} (owner-ops commands)))
              (is (= 0.375 (live-level runtime))))
            (send! capture undo-down undo-up)
            (is (= 0.25 (live-level runtime)))
            (is (= :history/undo (peek (owner-ops commands))))))))))

(deftest a-pending-stage-open-still-owns-a-new-undo-press
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off
        (fn [{:keys [runtime device time delay-next commands] :as capture}]
          (send! capture pad-down pad-up touch-down detent touch-up)
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture undo-down undo-up)
              (is (not-any? #{:history/undo} (owner-ops commands)))
              (is (= 0.375 (live-level runtime)))
              (show/tick! runtime (swap! time inc))
              (session/refresh! device)
              (is (= :staged (:status (first (show/staged-cues runtime)))))
              (send! capture delete-down delete-up pad-up))))))))

(deftest custom-history-bindings-preserve-existing-undo-address-owners
  (with-capture :push-2 :off {:staged-cue-launch nil :history-button 120 :temporary-encoder-modifier 119}
    (fn [{:keys [runtime commands] :as capture}]
      (send! capture pad-down pad-up touch-down detent touch-up undo-down touch-down detent)
      (is (= 0.5 (live-level runtime)))
      (send! capture touch-up undo-up)
      (is (= 0.375 (live-level runtime)))
      (is (= :gesture/cancel (peek (owner-ops commands))))
      (is (not-any? #{:history/undo} (owner-ops commands)))
      (send! capture [0xb0 120 127] [0xb0 120 0])
      (is (= 0.25 (live-level runtime)))
      (is (= :history/undo (peek (owner-ops commands))))))
  (let [layout (-> (:layout (options :push-3 :off))
                   (assoc-in [:buttons :custom-undo] {:channel 3 :controller 110})
                   (assoc-in [:buttons :fine] {:channel 0 :controller 75}))
        overrides {:staged-cue-launch nil :layout layout :history-button :custom-undo
                   :button-bindings {:undo :transport :fine :shift}}]
    (with-capture :push-3 :off overrides
      (fn [{:keys [runtime commands] :as capture}]
        (send! capture pad-down pad-up touch-down detent touch-up undo-down undo-up)
        (is (= :transport/set (peek (owner-ops commands))))
        (is (= 0.375 (live-level runtime)))
        (send! capture [0xb3 110 127] [0xb3 110 0])
        (is (= 0.25 (live-level runtime)))
        (send! capture [0xb0 75 127] [0xb3 110 127] [0xb3 110 0] [0xb0 75 0])
        (is (= 0.375 (live-level runtime)))
        (is (= [:history/undo :history/redo] (vec (take-last 2 (owner-ops commands)))))))))

(deftest occupied-defaults-and-opt-out-do-not-claim-a-history-button
  (doseq [[kind overrides] [[:push-2 {:capture-button 119}]
                             [:push-3 {:button-bindings {:undo :transport}}]
                             [:push-2 {:history-button false}]
                             [:push-3 {:history-button false}]]]
    (with-capture kind :off (assoc overrides :staged-cue-launch nil)
      (fn [{:keys [runtime commands] :as capture}]
        (send! capture pad-down pad-up touch-down detent touch-up undo-down undo-up)
        (is (= 0.375 (live-level runtime)))
        (is (not-any? #{:history/undo} (owner-ops commands)))
        (when (:button-bindings overrides)
          (is (= :transport/set (peek (owner-ops commands)))))))))

(deftest both-pushes-edit-and-travel-the-same-stage-as-studio
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off
        (fn [{:keys [runtime device commands views] :as capture}]
          (let [{:keys [stage-id sequence]} (open-stage! capture)]
            (is (string? stage-id))
            (is (= [:cue-stage/open] (owner-ops commands)))
            (is (empty? (instances runtime)))
            (send! capture touch-down detent detent touch-up)
            (is (= [:cue-stage/open :gesture/begin :gesture/sample :gesture/sample :gesture/end]
                   (owner-ops commands)))
            (let [[begin a b end] (map :command (rest @commands))
                  step (last (:nodes (show/operator-history runtime)))
                  shown (peek @views)]
              (is (every? #(= [stage-id sequence] ((juxt :stage-id :stage-sequence) %)) [begin a b end]))
              (is (every? #(not (contains? % :instance-id)) [begin a b end]))
              (is (not (contains? end :last-sequence)) "owner supplies the accepted sample sequence")
              (is (= {:id 1 :stage-id stage-id :actor (if (= :push-2 kind) "Push 2" "Push 3")
                      :before 0.25 :after 0.5}
                     (select-keys step [:id :stage-id :actor :before :after])))
              (is (= [(name kind) "staging"]
                     (take 2 (str/split (get-in (last @commands) [:authority :operator-id]) #"/"))))
              (is (= :accepted (:status (:ack (last @commands)))))
              (is (= [stage-id 0.5] [(:stage-id shown) (get-in shown [:parameters 0 :value])]))
              (is (nil? (:instance-id shown))))
            (send! capture undo-down undo-up)
            (is (= 0.25 (stage-level runtime)))
            (is (= 200 (first (studio-history! runtime "history/redo"))))
            (is (= 0.5 (stage-level runtime)))
            (is (= 200 (first (studio-history! runtime "history/undo"))))
            (send! capture shift-down undo-down undo-up shift-up)
            (is (= 0.5 (stage-level runtime)))
            (is (= 2 (count (:nodes (show/operator-history runtime)))))
            (is (empty? (instances runtime)))

            (send! capture touch-down detent)
            (is (= 0.625 (stage-level runtime)))
            (is (= 2 (count (:nodes (show/operator-history runtime)))) "encoder still held")
            (send! capture pad-up pad-up detent touch-up)
            (is (= 1 (count (filter #{:cue-stage/launch} (owner-ops commands)))))
            (is (= :cue-stage/launch (peek (owner-ops commands))) "owner settles the remaining gesture")
            (is (= [0.625] (mapv #(get-in % [:params :level]) (instances runtime))))
            (is (= 3 (count (:nodes (show/operator-history runtime)))))
            (is (empty? (show/staged-cues runtime)))
            (is (nil? (:failure (session/snapshot device))))))))))

(deftest both-pushes-cancel-held-and-queued-stages
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind {:bars 1}
        (fn [{:keys [runtime device time commands views] :as capture}]
          (open-stage! capture)
          (send! capture touch-down detent delete-down delete-up pad-up touch-up)
          (is (= :cue-stage/cancel (peek (owner-ops commands))))
          (is (empty? (show/staged-cues runtime)))
          (is (empty? (instances runtime)))
          (is (= 1 (count (:nodes (show/operator-history runtime)))))

          (let [{:keys [stage-id]} (open-stage! capture)]
            (send! capture touch-down detent pad-up touch-up)
            (let [{:keys [command ack]} (peek @commands)]
              (is (= [:cue-stage/launch stage-id {:bars 1}]
                     ((juxt :op :stage-id :grid) command)))
              (is (number? (get-in command [:raw :time-ms])))
              (is (= [:pending 4] ((juxt :status :due-beat) ack))))
            (is (= :scheduled (:stage-status (peek @views))))
            (is (= 0.375 (stage-level runtime)))
            (is (empty? (instances runtime)))
            (send! capture delete-down delete-up)
            (is (= :cue-stage/cancel (peek (owner-ops commands)))))
          (reset! time 2001)
          (show/tick! runtime @time)
          (is (empty? (show/staged-cues runtime)))
          (is (empty? (instances runtime)))

          (open-stage! capture)
          (send! capture touch-down detent pad-up touch-up)
          (is (empty? (instances runtime)))
          (reset! time 4002)
          (show/tick! runtime @time)
          (is (= [0.375] (mapv #(get-in % [:params :level]) (instances runtime))))
          (is (empty? (show/staged-cues runtime)))
          (is (= 2 (count (filter #{:cue-stage/launch} (owner-ops commands)))))
          (is (nil? (:failure (session/snapshot device)))))))))

(deftest disconnect-discards-a-stage-whose-pad-is-still-held
  (doseq [kind [:push-2 :push-3]]
    (with-capture kind :off
      (fn [{:keys [runtime commands] :as capture}]
        (open-stage! capture)
        (send! capture touch-down detent)
        (show/disconnect-device! runtime "staging")
        (is (some #{:cue-stage/cancel} (owner-ops commands)))
        (is (empty? (show/staged-cues runtime)))
        (is (empty? (instances runtime)))
        (is (= 1 (count (:nodes (show/operator-history runtime)))))))))

(deftest reconnecting-with-the-same-device-id-starts-a-new-stage
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off
        (fn [{:keys [runtime reconnect! commands] :as capture}]
          (let [old (:stage-id (open-stage! capture))]
            (send! capture delete-down delete-up pad-up)
            (is (empty? (show/staged-cues runtime)))
            (reconnect!)
            (let [new (:stage-id (open-stage! capture))
                  opens (filter #(= :cue-stage/open (get-in % [:command :op])) @commands)]
              (is (string? new))
              (is (not= old new))
              (is (= [:accepted :accepted] (mapv #(get-in % [:ack :status]) opens)))
              (is (= ["staging" "staging"] (mapv #(get-in % [:command :source :session-id]) opens)))
              (is (empty? (instances runtime))))
            (send! capture delete-down delete-up pad-up)))))))

(deftest late-owner-admission-keeps-an-early-pad-release
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off
        (fn [{:keys [runtime device time delay-next commands] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture pad-up)
              (is (= [:cue-stage/open] (owner-ops commands)))
              (is (empty? (instances runtime)))
              (show/tick! runtime (swap! time inc))
              (session/refresh! device)
              (is (= [:cue-stage/open :cue-stage/launch] (owner-ops commands)))
              (is (= [0.25] (mapv #(get-in % [:params :level]) (instances runtime))))
              (is (empty? (show/staged-cues runtime)))
              (is (nil? (:failure (session/snapshot device)))))))))))

(deftest a-refused-launch-can-be-rearmed-and-a-refused-cancel-is-retried
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind {:bars 1}
        (fn [{:keys [runtime device time refuse-next commands views] :as capture}]
          (let [{:keys [stage-id]} (open-stage! capture)]
            (reset! refuse-next :cue-stage/launch)
            (send! capture pad-up)
            (is (= :staged (:status (first (show/staged-cues runtime)))))
            (is (str/includes? (:title (peek @views)) "Launch refused"))
            (is (= stage-id (:stage-id (open-stage! capture))) "same pad rearms the existing stage")
            (send! capture pad-up)
            (is (= :scheduled (:status (first (show/staged-cues runtime)))))
            (is (= 1 (count (filter #{:cue-stage/open} (owner-ops commands)))))

            (reset! refuse-next :cue-stage/cancel)
            (send! capture delete-down delete-up)
            (session/refresh! device)
            (is (= [:rejected :accepted]
                   (into [] (comp (filter #(= :cue-stage/cancel (get-in % [:command :op])))
                                  (map #(get-in % [:ack :status]))) @commands)))
            (show/tick! runtime (reset! time 2010))
            (is (empty? (show/staged-cues runtime)))
            (is (empty? (instances runtime)))))))))

(deftest push-3-respects-remapped-shift-and-empty-encoder-columns
  (let [layout (-> (:layout (options :push-3 :off))
                   (assoc-in [:buttons :fine] {:channel 0 :controller 75})
                   (assoc :encoders {:unbound {:channel 0 :controller 71}
                                     :encoder-1 {:channel 0 :controller 72}}
                          :encoder-touches {:unbound {:channel 0 :note 0}
                                            :encoder-1 {:channel 0 :note 1}}))]
    (with-capture :push-3 :off {:layout layout :button-bindings {:shift :blackout :fine :shift}}
      (fn [{:keys [runtime commands views] :as capture}]
        (send! capture shift-down pad-down shift-up pad-up)
        (is (empty? (show/staged-cues runtime)))
        (is (some #{:cue/launch} (owner-ops commands)))
        (send! capture [0xb0 75 127] pad-down [0xb0 75 0] [0x90 1 127] [0xb0 72 1])
        (let [shown (peek @views)]
          (is (= :staged (:stage-status shown)))
          (is (= [nil :level] (mapv :param (:parameters shown))))
          (is (= 0.375 (get-in shown [:parameters 1 :value]))))
        (send! capture delete-down delete-up pad-up [0x80 1 0])))))

(deftest deleting-a-queued-stage-bypasses-a-full-publication-hold
  (with-capture :push-2 {:bars 1} {:runtime-options {:background-compile (fn [_])}}
    (fn [{:keys [runtime time enqueue! commands] :as capture}]
      (open-stage! capture)
      (send! capture pad-up)
      (is (= :scheduled (:status (first (show/staged-cues runtime)))))
      (let [definition (assoc (get-in (model) [:registry :effects :wash]) :version 2)
            publication (enqueue! :definition {:kind :effects :definition definition})]
        (doseq [i (range 255)]
          (enqueue! :command {:op :cue/put :cue {:id (str "blocked-" i) :effect-id :wash}}))
        (show/tick! runtime (swap! time inc))
        (is (= 256 (count @(:held-messages runtime))))
        (is (not (realized? publication)) (pr-str (deref publication 0 nil)))
        (send! capture delete-down delete-up)
        (is (= [:cue-stage/cancel :accepted]
               ((juxt (comp :op :command) (comp :status :ack)) (peek @commands))))
        (is (empty? (show/staged-cues runtime)))
        (show/tick! runtime (reset! time 2010))
        (is (empty? (instances runtime)))))))

(deftest a-delayed-sample-and-history-receipt-preserve-the-push-session
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off
        (fn [{:keys [runtime device time delay-next commands] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (open-stage! capture)
              (send! capture touch-down)
              (reset! delay-next :gesture/sample)
              (send! capture detent detent touch-up)
              (is (= 0.5 (stage-level runtime)))
              (is (= 2 (count (:nodes (show/operator-history runtime)))))
              (reset! delay-next :history/undo)
              (send! capture undo-down undo-up)
              (is (= 0.5 (stage-level runtime)))
              (show/tick! runtime (swap! time inc))
              (session/refresh! device)
              (is (= 0.25 (stage-level runtime)))
              (is (= :history/undo (peek (owner-ops commands))))
              (is (nil? (:failure (session/snapshot device))))
              (send! capture delete-down delete-up pad-up))))))))

(deftest deleting-during-a-held-immediate-launch-reaches-the-owner-first
  (doseq [kind [:push-2 :push-3] :let [tasks (atom [])]]
    (testing (name kind)
      (with-capture kind :off {:runtime-options {:background-compile #(swap! tasks conj %)}}
        (fn [{:keys [runtime device time enqueue! delay-next commands] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (open-stage! capture)
              ;; The publication is unrelated to :ember, so its completion
              ;; cannot invalidate the staged launch by changing its versions.
              (let [definition (assoc (get-in (model) [:registry :effects :wash]) :id :unrelated)
                    publication (enqueue! :definition {:kind :effects :definition definition})]
                (reset! delay-next :cue-stage/launch)
                (send! capture pad-up)
                (is (= :pending (get-in (peek @commands) [:ack :status])))
                (is (empty? (instances runtime)))
                (show/tick! runtime (swap! time inc))
                (is (not (realized? publication)))
                (is (some #(= :cue-stage/launch (get-in % [:payload :op])) @(:held-messages runtime)))
                ;; The publication is now ready. A held launch left in
                ;; its old position could start in the very next cycle.
                (doseq [task (first (reset-vals! tasks []))] (task))

                (send! capture delete-down delete-up)
                (is (= [:cue-stage/open :cue-stage/launch :cue-stage/cancel] (owner-ops commands)))
                (is (= :accepted (get-in (peek @commands) [:ack :status])))

                (dotimes [_ 3]
                  (doseq [task (first (reset-vals! tasks []))] (task))
                  (show/tick! runtime (swap! time inc)))
                (session/refresh! device)
                (is (= :accepted (:status @publication)))
                (is (empty? (show/staged-cues runtime)))
                (is (empty? (instances runtime)))
                (is (nil? (:failure (session/snapshot device))))))))))))

(deftest the-next-shifted-pad-press-rearms-after-stage-retirement-before-feedback
  (doseq [kind [:push-2 :push-3] retire-by [:external-cancel :grid-fire]]
    (testing (str (name kind) " " (name retire-by))
      (with-capture kind {:bars 1} {:capture-clock? true}
        (fn [{:keys [runtime time commands views device] :as capture}]
          (send! capture shift-down pad-down pad-up)
          (let [{old-id :stage-id :as queued} (first (show/staged-cues runtime))
                before-view (peek @views)
                prior-count (count @commands)]
            (is (= :scheduled (:status queued)))
            (is (= "Queued Ember" (:title before-view)))
            (case retire-by
              :external-cancel (is (= :accepted (:status (cancel-from-repl! capture queued))))
              :grid-fire (show/tick! runtime (reset! time 2001)))
            (is (empty? (show/staged-cues runtime)))
            (is (= (if (= retire-by :grid-fire) 1 0) (count (instances runtime))))
            (is (= before-view (peek @views)))
            (send! capture pad-down)
            (let [{new-id :stage-id status :status} (first (show/staged-cues runtime))]
              (is (= :staged status))
              (is (and (string? new-id) (not= old-id new-id)))
              (is (= [:cue-stage/open] (subvec (owner-ops commands) prior-count)))
              (is (= "Staged Ember" (:title (peek @views))))
              (when new-id
                (send! capture shift-up touch-down detent pad-up detent touch-up)
                (is (= :scheduled (:status (first (show/staged-cues runtime)))))
                (is (= 1 (count (filter #(= [:cue-stage/launch new-id]
                                           ((juxt :op :stage-id) (:command %))) @commands))))
                (show/tick! runtime (reset! time 4003))
                (is (= (if (= retire-by :grid-fire) [0.25 0.375] [0.375])
                       (sort (map #(get-in % [:params :level]) (instances runtime))))))
              (is (empty? (:errors (session/snapshot device))))
              (send! capture pad-up shift-up))))))))

(deftest a-held-pad-lift-after-outside-cancel-does-not-submit-a-launch
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off {:capture-clock? true}
        (fn [{:keys [runtime commands views device] :as capture}]
          (send! capture shift-down pad-down shift-up touch-down detent)
          (let [stage (first (show/staged-cues runtime))
                shown (peek @views)
                prior-count (count @commands)]
            (is (= :staged (:status stage)))
            (is (= :accepted (:status (cancel-from-repl! capture stage))))
            (is (= shown (peek @views)))
            (send! capture pad-up detent touch-up)
            (is (= [] (subvec (owner-ops commands) prior-count)))
            (is (empty? (instances runtime)))
            (is (empty? (:errors (session/snapshot device))))))))))

(deftest fresh-staged-pad-keeps-ownership-while-the-retired-pad-and-encoder-lift
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (let [show-model (model)
            show-model (-> show-model
                           (assoc-in [:registry :cues :pearl]
                                     (assoc (get-in show-model [:registry :cues :ember]) :id :pearl :name "Pearl"))
                           (assoc-in [:pages :main :cells [1 0]] :pearl))
            overrides (cond-> {:capture-clock? true :runtime-options {:model show-model}}
                        (= :push-3 kind)
                        (assoc :layout (assoc-in (:layout (options kind :off)) [:pads [1 0]] {:channel 0 :note 37})))]
        (with-capture kind :off overrides
          (fn [{:keys [runtime commands views device] :as capture}]
            (send! capture shift-down pad-down touch-down detent)
            (let [{old-id :stage-id :as retired} (first (show/staged-cues runtime))
                  shown (peek @views)]
              (is (= :accepted (:status (cancel-from-repl! capture retired))))
              (is (= shown (peek @views)))
              (send! capture right-pad-down)
              (let [{new-id :stage-id cue-id :cue-id} (first (show/staged-cues runtime))
                    prior-count (count @commands)]
                (is (= :pearl cue-id))
                (is (and (string? new-id) (not= old-id new-id)))
                (send! capture pad-up detent touch-up)
                (is (= [] (subvec (owner-ops commands) prior-count)))
                (is (empty? (instances runtime)))
                (when new-id
                  (is (= new-id (:stage-id (first (show/staged-cues runtime)))))
                  (is (= 0.25 (stage-level runtime)))
                  (send! capture shift-up touch-down detent right-pad-up touch-up right-pad-up)
                  (is (= [[:pearl 0.375]]
                         (mapv (juxt :cue-id #(get-in % [:params :level])) (instances runtime))))
                  (is (= 1 (count (filter #{:cue-stage/launch} (owner-ops commands))))))
                (is (empty? (:errors (session/snapshot device))))))))))))

(deftest a-lift-queued-before-open-admission-does-not-launch-a-retired-stage
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off {:capture-clock? true}
        (fn [{:keys [runtime time delay-next commands device] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture pad-up)
              (is (= [:cue-stage/open] (owner-ops commands)))
              (show/tick! runtime (swap! time inc))
              (let [stage (first (show/staged-cues runtime))]
                (is (= :staged (:status stage)))
                (is (= :accepted (:status (cancel-from-repl! capture stage)))))
              (session/refresh! device)
              (is (= [:cue-stage/open] (owner-ops commands)))
              (is (empty? (instances runtime)))
              (is (empty? (:errors (session/snapshot device)))))))))))

(deftest a-new-open-receipt-waits-for-a-model-that-can-show-the-stage
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off {:capture-clock? true}
        (fn [{:keys [runtime time delay-next commands device] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture pad-up)
              (is (= [:cue-stage/open] (owner-ops commands)))
              (let [model! (get-in device [:options :model!])
                    stale (model!)
                    first-read? (atom true)
                    read! (fn []
                            (if (compare-and-set! first-read? true false)
                              (do (show/tick! runtime (swap! time inc)) stale)
                              (model!)))]
                ;; Deliver the actual owner receipt after the refresh has read
                ;; the older model, while the newly opened stage is still live.
                (session/refresh! (assoc-in device [:options :model!] read!)))
              (is (= [:cue-stage/open :cue-stage/launch] (owner-ops commands)))
              (is (= [0.25] (mapv #(get-in % [:params :level]) (instances runtime))))
              (is (empty? (:errors (session/snapshot device)))))))))))


(deftest a-held-touch-can-edit-after-delayed-stage-admission
  (doseq [kind [:push-2 :push-3] stale-reading? [false true]]
    (testing (str (name kind) ", stale read " stale-reading?)
      (with-capture kind :off {:capture-clock? true}
        (fn [{:keys [runtime time delay-next commands device views] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture touch-down detent)
              (is (= [:cue-stage/open] (owner-ops commands)))
              (let [stale ((get-in device [:options :model!]))]
                (show/tick! runtime (swap! time inc))
                (session/refresh! (cond-> device stale-reading?
                                    (assoc-in [:options :model!] (constantly stale)))))
              (is (= 0.25 (stage-level runtime)))
              (is (empty? (instances runtime)))
              (send! capture detent)
              (is (= 0.375 (stage-level runtime)))
              (is (= 0.375 (get-in (peek @views) [:parameters 0 :value])))
              (send! capture pad-up touch-up)
              (is (= [:cue-stage/open :gesture/begin :gesture/sample :cue-stage/launch]
                     (owner-ops commands)))
              (is (= [0.375] (mapv #(get-in % [:params :level]) (instances runtime))))
              (is (= [{:before 0.25 :after 0.375}]
                     (into [] (comp (filter :parameter) (map #(select-keys % [:before :after])))
                           (:nodes (show/operator-history runtime)))))
              (is (empty? (:errors (session/snapshot device)))))))))))


(deftest a-touch-before-open-cannot-edit-a-released-or-retired-stage
  (doseq [kind [:push-2 :push-3] finish [:pad-release :encoder-release :delete :external-cancel]]
    (testing (str (name kind) " " (name finish))
      (with-capture kind :off {:capture-clock? true}
        (fn [{:keys [runtime time delay-next commands device] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture touch-down detent)
              (case finish
                :pad-release (send! capture pad-up)
                :encoder-release (send! capture touch-up)
                :delete (send! capture delete-down delete-up pad-up)
                :external-cancel nil)
              (is (= [:cue-stage/open] (owner-ops commands)))
              (show/tick! runtime (swap! time inc))
              (when (= :external-cancel finish)
                (is (= :accepted (:status (cancel-from-repl! capture (first (show/staged-cues runtime)))))))
              (session/refresh! device)
              (send! capture detent pad-up touch-up)
              (is (= (case finish
                       (:pad-release :encoder-release) [:cue-stage/open :cue-stage/launch]
                       :delete [:cue-stage/open :cue-stage/cancel]
                       :external-cancel [:cue-stage/open])
                     (owner-ops commands)))
              (is (= (if (#{:pad-release :encoder-release} finish) [0.25] [])
                     (mapv #(get-in % [:params :level]) (instances runtime))))
              (is (empty? (show/staged-cues runtime)))
              (is (empty? (:nodes (show/operator-history runtime))))
              (is (empty? (:errors (session/snapshot device)))))))))))



(deftest stale-cue-cannot-acquire-a-held-touch-or-launch
  (doseq [kind [:push-2 :push-3]]
    (testing (name kind)
      (with-capture kind :off {:capture-clock? true}
        (fn [{:keys [runtime time delay-next device commands enqueue!] :as capture}]
          (with-redefs-fn {#'show/device-command-wait-ms 1}
            (fn []
              (reset! delay-next :cue-stage/open)
              (is (nil? (open-stage! capture)))
              (send! capture touch-down)
              (show/tick! runtime (swap! time inc))
              (let [page (get-in @(:state runtime) [:model :pages :main])
                    envelope (select-keys (show/snapshot runtime) [:show-id :epoch])]
                (doseq [command [{:op :page/put :page (assoc page :cells {}) :command-id "clear-page"}
                                 {:op :cue/delete :cue-id :ember :command-id "delete-ember"}]]
                  (let [receipt (enqueue! :command (merge envelope command {:source {:adapter :repl}}))]
                    (show/tick! runtime (swap! time inc))
                    (is (= :accepted (:status (deref receipt 1000 nil)))))))
              (is (= :stale (:status (first (show/staged-cues runtime)))))
              (session/refresh! device)
              (send! capture detent pad-up touch-up)
              (is (= [:cue-stage/open :cue-stage/launch] (owner-ops commands)))
              (is (= :rejected (get-in (peek @commands) [:ack :status])))
              (is (empty? (instances runtime)))
              (is (empty? (:nodes (show/operator-history runtime))))
              (is (empty? (:errors (session/snapshot device)))))))))))

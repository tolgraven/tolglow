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
                    :encoder-bindings {:encoder-1 {:param :level}}
                    :staged-cue-launch {:cancel-button :delete :undo-button :undo}
                    :layout {:pads {[0 0] {:channel 0 :note 36}}
                             :buttons {:shift {:channel 0 :controller 49}
                                       :delete {:channel 0 :controller 118}
                                       :undo {:channel 0 :controller 119}}
                             :encoders {:encoder-1 {:channel 0 :controller 71}}
                             :encoder-touches {:encoder-1 {:channel 0 :note 0}}}})))

(defn- with-capture [kind grid run]
  (let [runtime (show/create-runtime {:model (model) :workers 1 :workspace-options nil})
        time (atom 0)
        receive! (atom nil)
        views (atom [])
        commands (atom [])
        midi {:open! (fn [receive] (reset! receive! receive) :capture)
              :send! (fn [_ _])
              :close! (fn [_])}
        display (cond-> {:open! (constantly :capture)
                         :render! (fn [_ view] (swap! views conj view))
                         :close! (fn [_])}
                  (= :push-3 kind) (assoc :device :push-3 :input :view))
        submit! show/submit!]
    (try
      (with-redefs [show/now-ms (constantly @time)
                    show/submit! (fn submit-and-tick
                                   ([owner command] (submit-and-tick owner :command command nil))
                                   ([owner type command] (submit-and-tick owner type command nil))
                                   ([owner type command authority]
                                    (let [receipt (submit! owner type command authority)]
                                      (show/tick! owner (swap! time inc))
                                      (swap! commands conj {:command command :authority authority :ack @receipt})
                                      receipt)))]
        (let [device (show/connect-device! runtime kind (assoc (options kind grid) :midi midi :display display))]
          (when (= :push-2 kind)
            (doseq [index (range 128)]
              (@receive! (assoc (push-2-midi/palette-write 0 index [0 0 0 0]) 6 4))))
          (run {:runtime runtime :device device :receive! @receive! :time time
                :commands commands :views views})))
      (finally (show/stop! runtime)))))

(defn- send! [{:keys [receive!]} & messages]
  (doseq [bytes messages] (receive! bytes)))

(def ^:private shift-down [0xb0 49 127])
(def ^:private shift-up [0xb0 49 0])
(def ^:private pad-down [0x90 36 100])
(def ^:private pad-up [0x80 36 0])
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

(defn- studio-history! [runtime choice]
  (let [{:keys [current-id position nodes]} (show/operator-history runtime)
        node-id (:id (last (filter #(= current-id (:parent-id %)) nodes)))
        request (cond-> {:op choice :runtime-id (:id runtime) :expected-epoch 0
                         :expected-cursor current-id :expected-history-position position
                         :command-id (str "studio-" choice "-" position)}
                  (= "history/redo" choice) (assoc :node-id node-id))
        app (access/listener-handler (studio/handler runtime) {})
        response (app {:request-method :post :uri "/api/command"
                       :headers {"host" "localhost" "content-type" "application/json"
                                 "x-tolglow-form" "studio-v1" "accept" "application/transit+json"}
                       :body (ByteArrayInputStream. (.getBytes ^String (json/write-str request) "UTF-8"))})]
    [(:status response) (transit/decode (:body response))]))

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

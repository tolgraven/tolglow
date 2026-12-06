(ns tolglow.surface.push-timeline-zoom-test
  (:require [afterglow.control.codecs.push-2 :as codec]
            [afterglow.control.devices.session :as session]
            [afterglow.control.model :as control]
            [clojure.test :refer [deftest is testing]]
            [tolglow.demo :as demo]
            [tolglow.show :as show]
            [tolglow.surface.push-2 :as push-2]
            [tolglow.surface.push-3 :as push-3]))

(def ^:private push-3-options
  {:user-mode? true :expression-mode :poly-aftertouch
   ;; Explicit fixture addresses exercise the capture contract, including its channel.
   :layout {:encoders {:tempo {:channel 2 :controller 14}
                       :left-aux {:channel 2 :controller 16}
                       :master {:channel 2 :controller 79}}
            :encoder-touches {:tempo {:channel 2 :note 10}}}
   :encoder-bindings {:master {:target :master}}})

(defn- commands [profile ready-state bytes]
  (let [event ((:decode profile) bytes)
        state (merge (:initial-state profile) ready-state)
        model (control/new-show {})]
    (when event
      (vec (:commands ((:input profile) state event model {:time-ms 0 :command-id "turn"}))))))

(deftest push-2-zoom-mapping-preserves-global-and-existing-controls
  (let [profile (push-2/profile {})
        turn (partial commands profile {:ready? true})]
    (is (= [{:op :timeline/zoom :steps 2}] (turn [0xb0 14 2])))
    (is (= [{:op :timeline/zoom :steps -2}] (turn [0xb0 14 126])))
    (is (empty? (turn [0xb0 14 0])))
    (is (empty? (turn [0xb1 14 1])))
    (is (empty? (commands profile {} [0xb0 14 1])) "Before palette readiness")
    (is (= :transport/set (:op (first (turn [0xb0 15 1])))))
    (is (= :master/set (:op (first (turn [0xb0 79 127]))))))
  (is (nil? (:timeline-encoder (push-2/validate-options! {:capture-button 14}))))
  (is (nil? (:timeline-encoder (push-2/validate-options! {:timeline-zoom-encoder false}))))
  (is (= [{:op :timeline/zoom :steps 1}]
         (commands (push-2/profile {:timeline-zoom-encoder 16}) {:ready? true} [0xb0 16 1])))
  (doseq [taken [15 48 71 79 119]]
    (let [options (cond-> {:timeline-zoom-encoder taken}
                    (= taken 48) (assoc :active-cue-grid? true))]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"free relative encoder CC" (push-2/profile options)))))
  (let [custom {:input (fn [_ {:keys [controller]} _ _]
                         (when (= 14 controller) {:commands [{:op :master/set :value 0.3}]}))
                :project (constantly nil)}]
    (is (= [{:op :master/set :value 0.3}]
           (commands (push-2/profile {:encoder-overlay custom}) {:ready? true} [0xb0 14 1])))))

(deftest push-3-zoom-uses-a-free-captured-encoder
  (let [profile (push-3/profile push-3-options)
        turn (partial commands profile {})]
    (is (= [{:op :timeline/zoom :steps 1}] (turn [0xb2 14 1])))
    (is (= [{:op :timeline/zoom :steps -3}] (turn [0xb2 14 125])))
    (is (empty? (turn [0x92 10 127])))
    (is (empty? (turn [0xb2 14 0])))
    (is (= :master/set (:op (first (turn [0xb2 79 127]))))))
  (let [bound (assoc-in push-3-options [:encoder-bindings :tempo] {:target :master})]
    (is (nil? (push-3/timeline-encoder! bound)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"free captured User Mode encoder"
                          (push-3/profile (assoc bound :timeline-zoom-encoder :tempo))))
    (is (= [{:op :timeline/zoom :steps 1}]
           (commands (push-3/profile (assoc bound :timeline-zoom-encoder :left-aux)) {} [0xb2 16 1]))))
  (is (nil? (push-3/timeline-encoder! (assoc push-3-options :timeline-zoom-encoder false))))
  (is (nil? (push-3/timeline-encoder! (update-in push-3-options [:layout :encoders] dissoc :tempo))))
  (is (nil? (push-3/timeline-encoder! (assoc push-3-options :vector-encoders {:encoders [:tempo :left-aux]}))))
  (let [host (-> push-3-options
                 (assoc-in [:encoder-bindings :left-aux] {:target :host :control {:target :custom}})
                 (assoc :host-encoder (fn [control steps _ _] [(assoc control :steps steps)])))
        profile (push-3/profile host)]
    (is (= [{:target :custom :steps 3}] (commands profile {} [0xb2 16 3])))
    (is (= [{:op :timeline/zoom :steps 3}] (commands profile {} [0xb2 14 3])))))

(deftest push-3-mpe-keeps-member-channels-for-expression
  (doseq [gestures? [false true]
          :let [options (assoc push-3-options :expression-mode :mpe :cue-gestures? gestures?
                               :zone {:manager-channel 0 :member-channels [1 2 3]}
                               :mpe-note-cells {36 [0 0]})]]
    (is (nil? (push-3/timeline-encoder! options)))
    (is (empty? (commands (push-3/profile options) {} [0xb2 14 1])))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"outside MPE member channels"
                          (push-3/profile (assoc options :timeline-zoom-encoder :tempo))))
    (let [fixed (-> options
                    (assoc-in [:layout :encoders :tempo :channel] 0)
                    (assoc-in [:layout :encoder-touches :tempo :channel] 0))
          profile (push-3/profile fixed)]
      (is (empty? (commands profile {} [0xb2 14 1])))
      (is (= [{:op :timeline/zoom :steps 1}] (commands profile {} [0xb0 14 1]))))))

(defn- capture-transport [receiver]
  {:open! (fn [receive!] (reset! receiver receive!) :capture)
   :send! (fn [_ _])
   :close! (fn [_])})

(deftest paired-controller-input-updates-one-committed-timeline
  (let [runtime (show/create-runtime {:model (demo/model) :workspace-options nil})
        receiver-2 (atom nil)
        receiver-3 (atom nil)
        time (atom 0)
        submit! show/submit!]
    (try
      (with-redefs [show/now-ms (fn [& _] @time)
                    show/submit! (fn submit-and-tick
                                   ([owner command] (submit-and-tick owner :command command nil))
                                   ([owner type command] (submit-and-tick owner type command nil))
                                   ([owner type command authority]
                                    (let [receipt (submit! owner type command authority)]
                                      (show/tick! owner (swap! time inc))
                                      receipt)))]
        (let [two (show/connect-device! runtime :push-2
                    {:session-id "timeline-push-2" :schedule! nil :history-button false
                     :midi (capture-transport receiver-2)})
              three (show/connect-device! runtime :push-3
                        (merge push-3-options {:session-id "timeline-push-3" :schedule! nil
                                               :transport (capture-transport receiver-3)}))
              request #(:request (show/timeline runtime))]
          (doseq [index (range 128)]
            (@receiver-2 (assoc (codec/palette-write 0 index [0 0 0 0]) 6 4)))
          (is (= {:bars 8} (request)))
          (let [before (select-keys (:model @(:state runtime)) [:master :instances])]
            (@receiver-2 [0xb0 14 2])
            (is (= {:bars 2} (request)))
            (@receiver-3 [0xb2 14 126])
            (is (= {:bars 8} (request)))
            (@receiver-3 [0xb2 14 64])
            (is (= {:phrases 256} (request)))
            (@receiver-2 [0xb0 14 63])
            (is (= {:bars 1} (request)))
            (@receiver-3 [0xb2 14 1])
            (@receiver-2 [0xb0 14 0])
            (is (= {:bars 1} (request)))
            (is (= before (select-keys (:model @(:state runtime)) [:master :instances]))))
          (is (empty? (:errors (session/snapshot two))))
          (is (empty? (:errors (session/snapshot three))))))
      (finally (show/stop! runtime)))))

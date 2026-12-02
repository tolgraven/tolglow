(ns tol958-fixture
  (:require [afterglow.control.model :as control]
            [afterglow.output.artnet :as artnet]
            [tolglow.show :as show]))

(def bpm 120.0)
(def start-ms 2000)
(def cancel-ms 3000)
(def planned-end-ms 6000)
(def capture-end-ms 6250)
(def frame-ms 25)
(def source {:adapter :repl :session-id "cancelled-ramp-capture"})

(def cases
  [{:id "linear" :label "Linear dimmer" :curve :linear :from 0.0 :to 1.0 :over {:beats 8}}
   {:id "ease-in" :label "Ease-in dimmer" :curve :ease-in :from 0.0 :to 1.0 :over {:beats 8}}
   {:id "ease-in-ms" :label "Ease-in dimmer (ms)" :curve :ease-in :from 0.0 :to 1.0 :over {:ms 4000}}
   {:id "ease-in-down" :label "Ease-in dimmer (down)" :curve :ease-in :from 1.0 :to 0.0 :over {:beats 8}}])

(defn model [case-id initial-level]
  (control/new-show
   {:show-id (keyword (str "cancelled-ramp-" case-id))
    :transport {:playing? true :beat 0.0 :bpm bpm}
    :registry {:effects {:wash {:id :wash :version 1 :category :light
                                :params {:level {:type :number :default initial-level :bounds [0.0 1.0]}}
                                :outputs {:dimmer {:op :param :key :level}}}}
               :cues {:wash {:id :wash :effect-id :wash :version 1}}}
    :rig {:fixtures [{:id :fixture-1 :universe 1 :address 1
                      :channels {:dimmer {:offset 1 :fine-offset 2}}}]}}))

(defn check [condition message data]
  (when-not condition
    (throw (ex-info message data))))

(defn submit-at! [rt time-ms payload]
  (let [receipt (show/submit! rt :command (assoc payload :source source))]
    (show/tick! rt time-ms)
    (let [reply (deref receipt 1000 ::missing)]
      (check (= :accepted (:status reply)) "Command was not accepted" {:payload payload :reply reply})
      reply)))

(defn start-cue! [rt]
  (:instance-id (submit-at! rt 0 {:op :cue/launch :cue-id :wash :launch {:mode :persistent}})))

(defn start-ramp! [rt instance-id {:keys [id label curve to over]}]
  (submit-at! rt start-ms {:op :param/ramp :event-id id :label label :instance-id instance-id
                           :param :level :to to :over over :curve curve}))

(defn stop-ramp! [rt {:keys [id]}]
  (submit-at! rt cancel-ms {:op :schedule/cancel :event-ids [id]}))

(defn sink [packets]
  {:send! (fn [universes frame-number]
            (let [sequence-number (inc (mod frame-number 255))
                  packet (artnet/artdmx-packet 1 sequence-number (get universes 1))]
              (swap! packets conj [frame-number packet])))})

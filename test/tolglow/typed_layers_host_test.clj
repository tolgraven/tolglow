(ns tolglow.typed-layers-host-test
  "Colour modifiers through `show/tick!` on Afterglow's typed colour layer path
  send the same DMX as its general path on every frame and preserve the rich
  fixture values and target order (#908)."
  (:require [afterglow.control.model :as control]
            ;; Fails to load against an Afterglow pin without the typed path.
            [afterglow.render.typed-layers :as typed-layers]
            [clojure.test :refer [deftest is testing]]
            [tolglow.effects :as fx]
            [tolglow.perf.pixel-modifiers :as pixels]
            [tolglow.show :as show]))

(def ^:private pixel-count 192)

(def ^:private white-universe 9)

(def ^:private expected-universes #{1 2 white-universe})

(def ^:private rgb-slots {1 510 2 66})

(def ^:private fixtures
  (into (mapv (fn [i]
                (let [offset (* 3 i)]
                  {:id (str "pixel-" i) :universe (inc (quot offset 510)) :address (inc (mod offset 510))
                   :position [(- (* 0.25 (mod i 32)) 4.0) (* 0.5 (quot i 32)) 0.0]
                   :channels {:red 1 :green 2 :blue 3}}))
              (range pixel-count))
        ;; A white-only head inside the modifiers' selection keeps its light.
        [{:id "white" :universe white-universe :address 1 :position [0.0 1.0 0.0] :channels {:white 1}}]))

(def ^:private fixture-ids (mapv :id fixtures))

(def ^:private x (fx/position :x))

(def ^:private y (fx/position :y))

(def ^:private beat {:op :beat :clock :absolute})

(defn- op [operator & args] {:op operator :args (mapv fx/expression args)})

(defn- wave [phase] (fx/add 0.5 (fx/multiply 0.5 (op :sin phase))))

(def ^:private previous-color {:op :previous :attribute :color :default [0.0 0.0 0.0]})

(def ^:private incoming {:op :incoming :attribute :color})

(defn- modifier [id transform outputs]
  (cond-> {:id id :version 1 :targets fixture-ids :priority 50 :params {}
           :layer {:transforms [{:attribute :color :value transform}]}}
    outputs (assoc :outputs {:color outputs})))

(def ^:private effects
  {:wash {:id :wash :version 1 :targets fixture-ids :priority 10 :params {}
          :outputs {:color (fx/clamp (fx/rgb (wave (fx/add (fx/multiply x 0.9) (fx/divide beat 2.0)))
                                             (wave (fx/subtract (fx/multiply y 1.3) beat))
                                             (fx/add 0.2 (fx/multiply 0.5 (wave (fx/add x y))))))
                    :white 0.4}}
   :keyhole (modifier :keyhole {:op :multiply :args [previous-color incoming]}
                      (let [m (fx/clamp (fx/add 0.15 (wave (fx/add (fx/multiply x 1.7) beat))))] (fx/rgb m m m)))
   :hue (modifier :hue {:op :rotate-hue :args [previous-color 1/6]} nil)
   :hue-with-white (assoc (modifier :hue-with-white {:op :rotate-hue :args [previous-color 1/6]} nil)
                         :outputs {:white 0.8})
   :shade (modifier :shade {:op :color-grade :args [previous-color incoming]}
                    (fx/rgb (fx/multiply 0.7 (wave (fx/add x beat))) 0.4 (op :fract (fx/multiply 0.3 y))))
   :guard (modifier :guard {:op :color-guard :args [previous-color incoming]} (fx/rgb 0.55 0.6 0.08))
   :sparkle (assoc (modifier :sparkle {:op :color-grade :args [previous-color incoming]}
                             (fx/rgb (fx/multiply 0.85 (op :floor (fx/clamp (fx/add (wave (fx/multiply 37.0 (fx/add x (fx/multiply 3.1 y) beat))) 0.2) 0.0 1.0)))
                                     0.0 0.0))
                   :priority 60)})

(def ^:private cases
  "Each case's cues, launch options and whether HDR is on."
  {:keyhole {:cues [:wash :keyhole]}
   :hue {:cues [:wash :hue]}
   :shade {:cues [:wash :shade]}
   :guard {:cues [:wash :guard]}
   :guard-sparkle {:cues [:wash :guard :sparkle]}
   ;; Instance opacity becomes member opacity: the modifier mixes over the wash.
   :keyhole-translucent {:cues [:wash :keyhole] :launch {:keyhole {:system {:opacity 0.6}}}}
   :guard-hdr {:cues [:wash :guard] :hdr? true}})

(defn- runtime [{:keys [cues launch hdr?] :or {launch {}}} batch? typed?]
  (let [model (reduce (fn [model id]
                        (let [{:keys [model ack]} (control/apply-command model (cond-> {:op :cue/launch :cue-id id :command-id (name id)
                                                                                        :source :test :time-ms 0
                                                                                        :show-id (:show-id model) :epoch (:epoch model)}
                                                                                 (launch id) (assoc :launch (launch id))))]
                          (is (= :accepted (:status ack)))
                          model))
                      (reduce (fn [model {:keys [id priority] :as effect}]
                                (-> model
                                    (assoc-in [:registry :effects id] (dissoc effect :priority))
                                    (assoc-in [:registry :cues id] {:id id :effect-id id :priority priority :version 1})))
                              (cond-> (control/new-show {:show-id "typed-layers" :rig {:fixtures fixtures}
                                                         :transport {:beat 0 :bpm 120 :playing? true}})
                                hdr? (assoc-in [:settings :hdr] {:enabled? true}))
                              (vals effects))
                      cues)]
    (show/create-runtime {:model model :workers 2 :batch? batch? :typed-layers? typed? :sink (pixels/capture-sink)})))

(defn- tick-capture
  ([rt i cues] (tick-capture rt i cues 102))
  ([rt i cues white-byte]
   (let [sink (:sink rt)
         frame-number (inc i)]
     (vreset! (:latest sink) nil)
     (show/tick! rt (* 25.0 frame-number))
     (let [{:keys [status model]} @(:state rt)]
       (is (nil? (:error status)))
       (is (nil? (:output-error status)))
       (is (= frame-number (:frame-number model)))
       (is (= (frequencies cues) (frequencies (map :cue-id (vals (:instances model))))))
       (is (not-any? :fault (vals (:instances model)))))
     (let [packets (pixels/captured-packets! sink frame-number expected-universes)]
       (is (= white-byte (pixels/dmx-byte packets white-universe 1)) "The selected white-only head sends the expected level")
       packets))))

(defn- composition [rt] (select-keys (meta (get-in @(:state rt) [:output])) [::typed-layers/typed ::typed-layers/fallback]))

(deftest colour-modifiers-send-the-general-path-dmx-every-frame
  (doseq [[case-id spec] cases
          batch? [true false]]
    (testing (str case-id (if batch? " compact" " rich"))
      (let [typed (runtime spec batch? true)
            general (runtime spec batch? false)
            wash (runtime (assoc spec :cues [:wash]) batch? true)
            guard (when (= case-id :guard-sparkle) (runtime (cases :guard) batch? false))]
        (try
          (dotimes [i 40]
            (testing (str "frame " (inc i))
              (let [typed-packets (tick-capture typed i (:cues spec))
                    general-packets (tick-capture general i (:cues spec))
                    wash-packets (tick-capture wash i [:wash])]
                (is (pixels/packets-equal? general-packets typed-packets))
                (is (= {::typed-layers/typed true} (composition typed)))
                (is (= {} (composition general)))
                (is (= :typed (get-in @(:state typed) [:status :composition])))
                (is (= :none (get-in @(:state general) [:status :composition])))
                (when-not batch?
                  (let [general-output (:output @(:state general))
                        typed-output (:output @(:state typed))]
                    (is (= (count fixtures) (count (:values typed-output))))
                    (is (= (:values general-output) (:values typed-output)))
                    (is (= fixture-ids (:target-order general-output) (:target-order typed-output)))))
                (is (pixels/rgb-changed? rgb-slots wash-packets typed-packets) "The modifier changes the wash's RGB")
                (when guard
                  (is (pixels/rgb-changed? rgb-slots (tick-capture guard i [:wash :guard]) general-packets)
                      "The sparkle changes the guard's RGB")))))
          (finally (run! show/stop! (cond-> [typed general wash] guard (conj guard)))))))))

(deftest a-member-with-white-output-falls-back-to-general-composition
  (let [cues [:wash :hue-with-white]
        spec {:cues cues}]
    (doseq [batch? [true false]]
      (testing (if batch? "compact" "rich")
        (let [typed (runtime spec batch? true)
              general (runtime spec batch? false)]
          (try
            (is (pixels/packets-equal? (tick-capture general 0 cues 204)
                                       (tick-capture typed 0 cues 204)))
            (is (= {::typed-layers/fallback :member-writes} (composition typed)))
            (is (= :member-writes (get-in @(:state typed) [:status :composition])))
            (is (= {} (composition general)))
            (finally (run! show/stop! [typed general]))))))))

(deftest artdmx-capture-rejects-stale-missing-short-and-repeated-sends
  (let [{:keys [latest send!] :as sink} (pixels/capture-sink)
        universe (byte-array 512)
        complete {1 universe 2 universe}]
    (send! complete 1)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"current tick"
                          (pixels/captured-packets! sink 2 #{1 2})))
    (vreset! latest nil)
    (send! {1 universe} 2)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"complete ArtDMX capture"
                          (pixels/captured-packets! sink 2 #{1 2})))
    (vreset! latest nil)
    (send! {1 universe 2 (byte-array 2)} 3)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Invalid ArtDMX packet"
                          (pixels/captured-packets! sink 3 #{1 2})))
    (vreset! latest nil)
    (send! complete 4)
    (send! complete 4)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"one complete ArtDMX capture"
                          (pixels/captured-packets! sink 4 #{1 2})))))

(deftest typed-layers-option-is-a-boolean
  (doseq [invalid [nil :sometimes]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Typed layers must be true or false"
                          (show/create-runtime {:typed-layers? invalid})))))

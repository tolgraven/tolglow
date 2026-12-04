(require '[afterglow.control.devices.push-2 :as push]
         '[afterglow.control.parameter-edit :as edit]
         '[afterglow.control.resolution :as resolution]
         '[clojure.test :as test]
         '[tolglow.authoring.parameter-controls :as controls]
         '[tolglow.persistence :as files]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase]
         '[tolglow.studio.parameter-precision :as precision]
         'afterglow.control.resolution-test
         'tolglow.param-nudge-test
         'tolglow.studio.projection-test)

(defn settle! [rt time cmd]
  (let [reply (show/submit! rt cmd)]
    (show/tick! rt time)
    (let [a (deref reply 5000 {:status :timeout})]
      (assert (= :accepted (:status a)) (pr-str a))
      a)))

(defn words [state fixture offsets]
  (let [bytes (get-in state [:output :universes (:universe fixture)])]
    (mapv #(bit-and 255 (aget ^bytes bytes (- (+ (:address fixture) %) 2))) offsets)))

(defn run-cue [cue param fixture-id offsets initial step places target-bits]
  (let [base (assoc-in (showcase/model) [:transport :playing?] false)
        rt (show/create-runtime {:model base :workspace-options nil :recovery false :workers 1})]
    (try
      (let [i (:instance-id (settle! rt 0 {:op :cue/launch :cue-id cue
                                          :launch {:mode :persistent :params {param initial}}}))
            before @(:state rt)
            model (:model before)
            instance (get-in model [:instances i])
            d (:definition instance)
            fs (get-in model [:rig :fixtures])
            f (first (filter #(= fixture-id (:id %)) fs))
            widths (resolution/parameter-bits fs d param (:targets instance))
            p (push/profile {})
            select (assoc (:initial-state p) :ready? true :selected-instance i :selected-cue cue)
            turn (fn [s cc raw] ((:input p) s {:type :control-change :controller cc :raw-value raw} model {}))
            shift (:state (turn select 49 127))
            projection (precision/push-view (atom nil) model (push/display-view shift model))
            slot (first (filter #(= param (:param %)) (:parameters projection)))
            index (.indexOf (vec (edit/ordered-parameters d)) param)
            c (first (:commands (turn shift (+ 71 index) 1)))
            _ (assert (some? f))
            _ (assert (= target-bits widths))
            _ (assert (= places (controls/decimal-places (:schema slot))))
            _ (assert (= param (:param c)) (pr-str {:command c :index index :slots (:parameters projection)}))
            _ (settle! rt 1 c)
            after @(:state rt)
            exact (get-in after [:model :instances i :params param])
            _ (assert (< (Math/abs (- (double exact) (+ initial step))) 1e-13))
            bytes [(words before f offsets) (words after f offsets)]
            value 0.123456789
            _ (settle! rt 2 {:op :param/set :instance-id i :param param :value value})
            _ (settle! rt 3 {:op :cue/save-params :cue-id cue :instance-id i})
            document (files/read-string (files/write-string (:model @(:state rt))))
            restored (files/thaw base document)
            live (->> (:instances restored) vals (filter #(= cue (:cue-id %))) first :params param)
            saved (get-in restored [:registry :cues cue :saved-params param])]
        (assert (= value live saved))
        (prn {:cue cue :param param :fixture fixture-id :bits widths :places places :before initial :after exact
              :bytes bytes :typed value :reopened-live live :reopened-preset saved})
        bytes)
      (finally (show/stop! rt)))))

(require '[tolglow.compiler :as compiler]
         '[tolglow.surface.push-2 :as surface]
         '[tolglow.surface.push-2-display :as native]
         '[tolglow.surface.vector-encoders :as vectors])

(defn input [profile state model event time]
  ((:input profile) state event model {:time-ms time}))

(defn profile-selection [profile id cue]
  (assoc (:initial-state profile) :ready? true :selected-instance id :selected-cue cue))

(defn vector-takeover []
  (let [base (assoc-in (showcase/model) [:transport :playing?] false)
        rt (show/create-runtime {:model base :workspace-options nil :recovery false :workers 1})
        p (surface/profile {:vector-encoders true})]
    (try
      (let [id (:instance-id (settle! rt 0 {:op :cue/launch :cue-id :searchlight-drift :launch {:mode :persistent}}))
            model (:model @(:state rt))
            d (get-in model [:instances id :definition])
            i (.indexOf (vec (edit/ordered-parameters d)) :center)
            start (profile-selection p id :searchlight-drift)
            touched (:state (input p start model {:type :note-on :note i :raw-value 127} 1))
            shift (:state (input p touched model {:type :control-change :controller 49 :raw-value 127} 2))
            vector-state (:tolglow.surface.push/vector shift)
            before (native/vector-panel (vectors/decorate (push/display-view shift model) vector-state model))
            command (first (:commands (input p shift model {:type :control-change :controller (+ 71 i) :raw-value 1} 3)))
            _ (settle! rt 3 command)
            current (:model @(:state rt))
            after (native/vector-panel (vectors/decorate (push/display-view shift current) vector-state current))
            base-value (get-in model [:instances id :params :center 0])
            edited-value (get-in current [:instances id :params :center 0])
            labels [(get-in before [:columns i :text]) (get-in after [:columns i :text])]
            slot (first (filter #(= :center (:param %)) (:parameters (precision/push-view (atom nil) model (push/display-view shift model)))))
            expected-places (controls/decimal-places (:schema slot))]
        (assert (and (:fine? command) (= 0 (:component command))))
        (assert (= 4 expected-places))
        (assert (= (/ 12.0 65535) (- edited-value base-value)))
        (assert (= ["0.000" "0.000"] labels))
        (prn {:gap :native-vector-label :cue :searchlight-drift :param :center :expected-places expected-places
              :expected-edited-label "0.0002" :labels labels :values [base-value edited-value] :command command}))
      (finally (show/stop! rt)))))

(defn indexed-binding []
  (let [base (assoc-in (showcase/model) [:transport :playing?] false)
        param {:op :param :key :level}
        d (-> (get-in base [:registry :effects :haze])
              (assoc :outputs [{:attribute :fog :value {:op :const :value 0.0}}]
                     :blocks {[:outputs 0] {:base param :stages []}}))
        base (-> base (assoc-in [:registry :effects :haze] d)
                 (assoc-in [:registry :versions [:effects :haze (:version d)]] d))
        rt (show/create-runtime {:model base :workspace-options nil :recovery false :workers 1})
        p (push/profile {})]
    (try
      (let [compiled (get-in (compiler/compile-plan d) [:outputs 0 :expression])
            id (:instance-id (settle! rt 0 {:op :cue/launch :cue-id :haze
                                           :launch {:mode :persistent :params {:level (/ 127.0 255)}}}))
            before @(:state rt)
            model (:model before)
            fs (get-in model [:rig :fixtures])
            f (first (filter #(= :hazer-1 (:id %)) fs))
            instance (get-in model [:instances id])
            bits (resolution/parameter-bits fs (:definition instance) :level (:targets instance))
            select (profile-selection p id :haze)
            shift (:state (input p select model {:type :control-change :controller 49 :raw-value 127} 1))
            command (first (:commands (input p shift model {:type :control-change :controller 71 :raw-value 1} 1)))
            _ (settle! rt 1 command)
            actual (:value command)
            bytes [(words before f [1]) (words @(:state rt) f [1])]]
        (assert (= :param (:op compiled)))
        (assert (nil? bits))
        (assert (< (Math/abs (- actual (+ (/ 127.0 255) 0.001))) 1e-13))
        (assert (= [[127] [127]] bytes))
        (prn {:gap :indexed-output-binding :compiled compiled :resolved-bits bits :expected-step (/ 1.0 255)
              :actual-step (- actual (/ 127.0 255)) :bytes bytes}))
      (finally (show/stop! rt)))))

(try (vector-takeover) (indexed-binding) (finally (shutdown-agents)))

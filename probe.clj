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

(try
  (let [result (test/run-tests 'afterglow.control.resolution-test 'tolglow.param-nudge-test 'tolglow.studio.projection-test)]
    (assert (zero? (+ (:fail result) (:error result)))))
  (assert (= [[127] [128]] (run-cue :haze :level :hazer-1 [1] (/ 127.0 255) (/ 1.0 255) 3 8)))
  (run-cue :can-can :pan-min :beam-1 [1 2 3 4] -42.0 (/ 360.0 65535) 3 16)
  (finally (shutdown-agents)))

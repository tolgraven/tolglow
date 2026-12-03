(def stock-launch @#'model/launch-instance)
(def stock-advance @#'timing/advance)
(def stock-fire @#'timing/fire)
(def ^:dynamic *template* nil)
(def ^:dynamic *hits* nil)
(def ignored-launch-fields #{:targets :selector})

(defn static-fields-match? [old-launch launch]
  (and (= (- (count old-launch) (if (contains? old-launch :selector) 1 0))
          (- (count launch) (if (contains? launch :selector) 1 0)))
       (reduce-kv (fn [matched? key value]
                    (if (or (ignored-launch-fields key)
                            (and (contains? launch key) (identical? value (get launch key))))
                      matched?
                      (reduced false)))
                  true old-launch)))

(defn install-instance [model command launch template]
  (let [epoch (:epoch model)
        next-id (loop [candidate (inc (get-in model [:control :next-instance]))]
                  (if (contains? (:instances model) (str epoch ":" candidate))
                    (recur (inc candidate)) candidate))
        id (str epoch ":" next-id)
        instance (cond-> (assoc template :id id :order (get-in model [:control :next-order])
                                :source (:source command) :targets (:targets launch))
                   (:gesture-id command) (assoc :gesture-id (:gesture-id command))
                   (and (:gesture-id template) (not (:gesture-id command))) (dissoc :gesture-id))]
    {:model (-> model (assoc-in [:instances id] instance)
                (assoc-in [:control :next-instance] next-id)
                (update-in [:control :next-order] inc))
     :events [{:type :instance/launched :instance instance}]
     :result {:instance-id id}}))

(defn reuse-launch [model command cue effect]
  (if-let [scope *template*]
    (let [cached @scope]
      (if (= ::disabled cached)
        (stock-launch model command cue effect)
        (let [launch (:launch command)
              targets (:targets launch)
              transport (:transport model)
              time (:time-ms command)
              eligible? (and (map? launch) (vector? targets) (= 1 (count targets))
                             (#'model/identifier? (nth targets 0)))]
          (cond
            (and cached eligible?
                 (identical? transport (:transport cached))
                 (identical? cue (:cue cached))
                 (identical? effect (:effect cached))
                 (identical? time (:time cached))
                 (>= time (:time-ms model))
                 (static-fields-match? (:launch cached) launch))
            (do (when *hits* (vswap! *hits* inc))
                (install-instance model command launch (:instance cached)))

            (and (nil? cached) eligible?)
            (let [{:keys [result] :as launched} (stock-launch model command cue effect)
                  instance (get-in launched [:model :instances (:instance-id result)])]
              (vreset! scope {:transport transport :cue cue :effect effect :time time :launch launch
                              :instance instance})
              launched)

            :else
            (do (vreset! scope ::disabled)
                (stock-launch model command cue effect))))))
    (stock-launch model command cue effect)))

(defn fire-with-template [model state clock decisions apply-command]
  (if (next decisions)
    (binding [*template* (volatile! nil)]
      (stock-fire model state clock decisions apply-command))
    (stock-fire model state clock decisions apply-command)))

(def candidate-defs {#'timing/fire fire-with-template #'model/launch-instance reuse-launch})

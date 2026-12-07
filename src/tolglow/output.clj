(ns tolglow.output
  "Select physical sinks from a Tolglow show's startup options."
  (:require [afterglow.output.artnet :as artnet]
            [afterglow.output.ola :as ola]))

(def output-keys
  "Show option keys that open physical output. Callers that must start a show
  preview-only remove all of them."
  [:ola :artnet :outputs])

(defn without-output
  "Show options with every physical output choice removed."
  [show-options]
  (apply dissoc show-options output-keys))

(def ^:private device-universe-range
  {:ola [0 65535] :artnet [1 32768]})

(defn- driver [route]
  (let [drivers (filter #(contains? route %) [:ola :artnet])]
    (when-not (= 1 (count drivers))
      (throw (ex-info "Each output route needs exactly one of :ola or :artnet" {:route route})))
    (first drivers)))

(defn- universe-map
  "Normalize :universes to a sorted show-universe -> device-universe map. A
  collection routes each universe unchanged; a map renumbers them."
  [{:keys [universes] :as route} kind]
  (let [pairs (cond (map? universes) (seq universes)
                    (and (coll? universes) (seq universes)) (map (juxt identity identity) universes))
        [low high] (device-universe-range kind)]
    (when-not (seq pairs)
      (throw (ex-info "Each output route needs a non-empty :universes collection or map" {:route route})))
    (doseq [[show-universe device-universe] pairs]
      (when-not (and (integer? show-universe) (<= 0 show-universe 65535))
        (throw (ex-info "Show universe must be an integer in 0..65535" {:route route :universe show-universe})))
      (when-not (and (integer? device-universe) (<= low device-universe high))
        (throw (ex-info (str (name kind) " universe must be an integer in " low ".." high)
                        {:route route :universe device-universe}))))
    (let [mapping (into (sorted-map) (map (fn [[s d]] [(long s) (long d)])) pairs)]
      (when-not (= (count mapping) (count pairs))
        (throw (ex-info "A show universe appears twice in one output route" {:route route})))
      (when-not (apply distinct? (vals mapping))
        (throw (ex-info "Two show universes map to the same device universe in one route" {:route route})))
      mapping)))

(defn- parse-routes [routes]
  (when-not (and (sequential? routes) (seq routes) (every? map? routes))
    (throw (ex-info ":outputs must be a non-empty vector of route maps" {})))
  (mapv (fn [route]
          (let [kind (driver route) options (get route kind)]
            (when-not (map? options)
              (throw (ex-info "Output configuration must be a map" {:route route})))
            {:kind kind :options options :universes (universe-map route kind)}))
        routes))

(defn- open-driver! [kind options]
  (case kind :ola (ola/open-ola! options) :artnet (artnet/open-artnet! options)))

(defn- close-all! [sinks error]
  (reduce (fn [error {:keys [sink]}]
            (try ((:close! sink)) error
                 (catch Throwable cleanup
                   (if error (doto ^Throwable error (.addSuppressed cleanup)) cleanup))))
          error (rseq (vec sinks))))

(defn- route-frame
  "The frame one route sends: its universes present in this frame, renumbered."
  [universes mapping]
  (reduce-kv (fn [frame show-universe device-universe]
               (if-let [buffer (get universes show-universe)]
                 (assoc frame device-universe buffer)
                 frame))
             {} mapping))

(defn open-routes!
  "Open one sink per route and return a single owned sink that fans each frame
  out by universe. A route is {:ola {...}} or {:artnet {...}} with :universes,
  a collection of show universes sent unchanged or a map that renumbers show
  universes to the device's universes. A show universe may appear in several
  routes (mirroring); one that appears in none is not sent. All routes are
  validated before any transport opens, and an opening failure closes the
  sinks already opened. A failing route does not stop delivery to the others in
  the same frame; the first error is rethrown afterwards with the rest suppressed."
  [routes]
  (let [parsed (parse-routes routes)
        opened (reduce (fn [opened {:keys [kind options] :as route}]
                         (try (conj opened (assoc route :sink (open-driver! kind options)))
                              (catch Throwable error (throw (close-all! opened error)))))
                       [] parsed)
        closed (atom false)]
    {:send! (fn [universes frame-number]
              (when-not (map? universes)
                (throw (ex-info "Output frame must map universe IDs to DMX buffers" {})))
              (when-let [error (reduce (fn [error {:keys [sink] mapping :universes}]
                                         (let [frame (route-frame universes mapping)]
                                           (if (empty? frame)
                                             error
                                             (try ((:send! sink) frame frame-number) error
                                                  (catch Exception failure
                                                    (if error (doto ^Throwable error (.addSuppressed failure)) failure))))))
                                       nil opened)]
                (throw error)))
     :close! (fn [] (when (compare-and-set! closed false true)
                      (when-let [error (close-all! opened nil)] (throw error))))
     :description {:type :routes
                   :routes (mapv (fn [{:keys [kind universes sink]}]
                                   {:type kind :universes universes
                                    :sink (:description sink)})
                                 opened)}}))

(defn open-sink!
  "Open the explicitly configured physical output; nil means preview. Choose
  one of {:ola {...}}, {:artnet {...}} or {:outputs [route ...]} (see
  `open-routes!`). Conflicting choices are refused before anything opens."
  [{:keys [ola artnet outputs] :as options}]
  (when (< 1 (count (filter #(some? (get options %)) output-keys)))
    (throw (ex-info "Choose one of :ola, :artnet or :outputs" {})))
  (cond
    (some? outputs) (open-routes! outputs)
    (or ola artnet)
    (let [options (or ola artnet)]
      (when-not (map? options)
        (throw (ex-info "Output configuration must be a map" {})))
      (if ola (ola/open-ola! options) (artnet/open-artnet! options)))))

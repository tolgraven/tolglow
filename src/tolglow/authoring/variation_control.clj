(ns tolglow.authoring.variation-control
  "Shared projection and owner commands for active cue parameter variations."
  (:require [afterglow.control.model :as control]
            [afterglow.control.parameter-edit :as parameter-edit]
            [tolglow.authoring.cue-variations :as variations])
  (:import [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def state-key ::cues)

(def operations
  #{:cue-variation/apply :cue-variation/append :cue-variation/overwrite :cue-variation/ratio-mode
    :cue-variation/ratio-set :cue-variation/recall-recent :cue-variation/pin-recent})

(def recent-edit-window-ms
  "Human parameter writes on one instance this close together are one edit,
  so a Studio knob drag (a stream of :param/set) auto-saves once (#1436)."
  1500)

(defn- reject! [code message]
  (throw (ex-info message {:control/error code})))

(defn- active-cue [model instance-id]
  (let [instance (get-in model [:instances instance-id])]
    (when-not (and instance (= :running (:phase instance))
                   (get-in model [:registry :cues (:cue-id instance)]))
      (reject! :unknown-instance "Choose a running cue instance"))
    instance))

(defn- authoring-state [model instance-id]
  (let [{:keys [cue-id definition params] :as instance} (active-cue model instance-id)
        schemas (:params definition {})
        {:keys [bank recent ratio-mode] :or {bank [] recent [] ratio-mode :preferred}}
        (get-in model [:extensions state-key cue-id])]
    {:instance instance :schemas schemas :params (select-keys params (keys schemas))
     :bank bank :recent recent :ratio-mode ratio-mode}))

(defn- digest [data]
  (let [bytes (.digest (MessageDigest/getInstance "SHA-256") (.getBytes (pr-str data) StandardCharsets/UTF_8))]
    (.formatHex (HexFormat/of) bytes)))

(defn state-digest
  "Identify one saved parameter map, so a press on a projected recent slot
  restores exactly the state it showed even after the ring has moved on."
  [params]
  (digest (into (sorted-map) params)))

(defn- basis [{:keys [instance schemas params bank ratio-mode]}]
  (digest [(:id instance) (:cue-id instance) (:effect-version instance) schemas params bank ratio-mode]))

(defn- saved-state [bank schemas slot]
  (try (variations/recall bank schemas slot)
       (catch clojure.lang.ExceptionInfo _ {:kind :saved :slot slot :stale? true})))

(defn- recent-slots
  "Project a recent ring's slots with digests. Without schemas (a cue that is
  not running) nothing can be checked yet; recall revalidates on press."
  [recent schemas]
  (into [] (map-indexed (fn [slot saved]
                          (cond-> {:slot slot :params saved :digest (state-digest saved)}
                            (and schemas (nil? (try (variations/recall-recent recent schemas slot)
                                                    (catch clojure.lang.ExceptionInfo _ nil))))
                            (assoc :stale? true))))
        recent))

(defn project
  "Project eight columns, seven generated rows and a saved row at y=0. A receipt
  applies a pad only while the authored state that produced it is still current."
  [model {:keys [instance-id seed layout row-page] :or {seed 0 layout :full row-page 0}}]
  (when-not (and (integer? seed) (<= Long/MIN_VALUE seed Long/MAX_VALUE)
                 (#{:full :rows} layout) (integer? row-page) (<= 0 row-page Integer/MAX_VALUE))
    (reject! :invalid-variation "Choose a seeded full or parameter-row variation layout"))
  (let [{:keys [instance schemas params bank ratio-mode] :as state} (authoring-state model instance-id)
        ordered (parameter-edit/ordered-parameters (:definition instance))
        visible-params (take 7 (drop (* 7 row-page) ordered))
        options {:ratio-mode ratio-mode}
        {:keys [rows generated]}
        (if (= :full layout)
          {:generated (:variants (variations/full-variants schemas params seed (assoc options :keys ordered :count 56)))}
          {:rows (into [] (map-indexed (fn [y param]
                                        {:y (inc y) :param param
                                         :variants (:variants (variations/parameter-variants schemas params param seed options))}))
                       visible-params)})
        cells (into (into {} (map (fn [slot] [[slot 0] (saved-state bank schemas slot)])) (range (count bank)))
                    (case layout
                      :full (map-indexed (fn [i choice] [[(mod i 8) (inc (quot i 8))] choice]) generated)
                      :rows (for [{:keys [y variants]} rows [x choice] (map-indexed vector variants)] [[x y] choice])))]
    {:basis (basis state) :instance-id instance-id :cue-id (:cue-id instance) :layout layout
     :seed seed :row-page row-page :row-pages (max 1 (quot (+ 6 (count ordered)) 7)) :ratio-mode ratio-mode
     :rows (mapv #(dissoc % :variants) rows)
     :recent (recent-slots (:recent state) schemas)
     :ratio-parameters (into [] (keep (fn [param]
                                       (when (variations/ratio-schema? (get schemas param))
                                         {:param param :value (get params param)}))) ordered)
     :cells (mapv (fn [[xy cell]] (assoc cell :position xy)) (sort-by (comp vec reverse key) cells))}))

(defn edit-parameter
  "Use the cue's exact beat-ratio preference through normal editor admission."
  [model instance param input {:keys [mode]}]
  (let [{:keys [cue-id definition params]} instance
        ratio-mode (get-in model [:extensions state-key cue-id :ratio-mode] :preferred)]
    (variations/edit-beat-ratio (get-in definition [:params param]) (get params param) input mode ratio-mode)))

(defn- write-params [model instance updates]
  (let [id (:id instance)
        changed (remove (fn [[param value]] (= value (get-in instance [:params param]))) updates)
        next-model (update-in model [:instances id :params] into changed)]
    {:model (control/track-parameter-generations model next-model)
     :events (mapv (fn [[param value]] {:type :param/changed :instance-id id :param param :value value})
                   (sort-by key changed))
     :result {:instance-id id :cue-id (:cue-id instance)}}))

(defn- apply-choice [model {:keys [instance schemas bank]} {:keys [position] :as command}]
  (let [choice (if (= 0 (second position))
                 (saved-state bank schemas (first position))
                 (some #(when (= position (:position %)) %) (:cells (project model command))))]
    (when (or (nil? choice) (:stale? choice))
      (reject! :unavailable-variation "This variation is empty or incompatible with the running cue"))
    (write-params model instance (or (:params choice) {(:param choice) (:value choice)}))))

(defn- recent-choice
  "Find the pressed state by its digest; the slot is only where it was shown."
  [{:keys [schemas recent]} {:keys [digest]}]
  (let [slot (first (keep-indexed (fn [i saved] (when (= digest (state-digest saved)) i)) recent))
        choice (when slot (try (variations/recall-recent recent schemas slot)
                               (catch clojure.lang.ExceptionInfo _ nil)))]
    (when-not choice
      (reject! :stale-variation "That recent state is gone or no longer fits the running cue. Refresh the states"))
    choice))

(defn- operation [model {:keys [op instance-id position slot mode param numerator denominator] :as command}]
  (let [{:keys [instance schemas params bank ratio-mode] :as state} (authoring-state model instance-id)
        path [:extensions state-key (:cue-id instance)]
        result {:instance-id instance-id :cue-id (:cue-id instance)}]
    (when (and (#{:cue-variation/apply :cue-variation/append :cue-variation/overwrite} op)
               (not= (:basis command) (basis state)))
      (reject! :stale-variation "Cue parameters or saved slots changed. Refresh the variations"))
    (case op
      :cue-variation/apply
      (do (when-not (and (vector? position) (= 2 (count position))
                         (every? #(and (integer? %) (<= 0 % 7)) position))
            (reject! :invalid-variation "A variation pad must be in the eight-by-eight grid"))
          (apply-choice model state command))

      :cue-variation/append
      {:model (assoc-in model (conj path :bank) (variations/append bank schemas params))
       :result (assoc result :slot (min (count bank) (dec variations/bank-capacity)))}

      :cue-variation/overwrite
      {:model (assoc-in model (conj path :bank) (variations/overwrite bank schemas slot params))
       :result (assoc result :slot slot)}

      :cue-variation/recall-recent
      (write-params model instance (:params (recent-choice state command)))

      :cue-variation/pin-recent
      (let [{saved :params} (recent-choice state command)]
        {:model (assoc-in model (conj path :bank) (variations/append bank schemas saved))
         :result (assoc result :slot (min (count bank) (dec variations/bank-capacity)))})

      :cue-variation/ratio-mode
      (do (when-not (#{:preferred :free} mode)
            (reject! :invalid-ratio-mode "Choose preferred or free beat ratios"))
          {:model (assoc-in model (conj path :ratio-mode) mode) :result result})

      :cue-variation/ratio-set
      (let [schema (get schemas param)]
        (when-not (variations/valid-beat-ratio-components? schema numerator denominator ratio-mode)
          (reject! :invalid-beat-ratio "Enter positive integer beat-ratio components within the cue's limits"))
        (write-params model instance {param (/ numerator denominator)})))))

(defn apply-command [model command]
  (control/apply-domain-command
   model command
   (fn [model command]
     (try (operation model command)
          (catch clojure.lang.ExceptionInfo error
            (if (:control/error (ex-data error)) (throw error)
                (reject! :invalid-variation (.getMessage error))))))))

(defn valid-saved-state?
  "Check portable bank structure. Old schema states stay available for review;
  individual slots are revalidated against the selected instance on recall."
  [cues]
  (and (map? cues)
       (every? (fn [[id {:keys [bank recent ratio-mode] :or {bank [] recent [] ratio-mode :preferred} :as state}]]
                 (and (or (keyword? id) (and (string? id) (seq id))) (map? state)
                      (every? #{:bank :recent :ratio-mode} (keys state))
                      (#{:preferred :free} ratio-mode)
                      (vector? bank) (<= (count bank) variations/bank-capacity)
                      (vector? recent) (<= (count recent) variations/recent-capacity)
                      (every? #(and (map? %) (every? keyword? (keys %))) (concat bank recent))))
               cues)))

(def recent-edit-key
  "Transient marker of the Studio write run in progress, by cue. Never saved."
  ::recent-edit)

(def ^:private non-operator-adapters
  "Human-flagged sources that stream values rather than make edits."
  #{:sensor :repl :agent})

(defn- authored [instance]
  (let [schemas (get-in instance [:definition :params])]
    (select-keys (:params instance) (keys schemas))))

(defn record-recent
  "Auto-save the edited cue's authored state after an accepted human edit
  (#1436). A gesture or vector edit that recorded an undo step is one tweak.
  Human :param/set writes that changed the cue, on the same instance within
  recent-edit-window-ms of each other with nothing else writing in between,
  are one continuing tweak and update the entry that run created. Sensor,
  REPL and agent streams never auto-save; the caller passes only writes it
  counts as human. Driven by commands and their :time-ms only, so replays
  remember the same states."
  [before model {:keys [op instance-id edit-target time-ms source]}]
  (let [instance (when (and (some? instance-id) (nil? edit-target)) (get-in model [:instances instance-id]))
        {:keys [cue-id definition phase]} instance
        schemas (:params definition)
        params (authored instance)
        prior (authored (get-in before [:instances instance-id]))
        edited? (case op
                  (:gesture/end :history/set-vector)
                  (not= (get-in before [:control :edit-history :cursor])
                        (get-in model [:control :edit-history :cursor]))
                  :param/set (not= prior params)
                  false)]
    (if-not (and edited? (= :running phase) (some? cue-id) (seq schemas)
                 (not (non-operator-adapters (:adapter source))))
      model
      (let [path [:extensions state-key cue-id :recent]
            recent (get-in model path [])
            edit (get-in model [:extensions recent-edit-key cue-id])
            continuing? (and (= :param/set op) (number? time-ms) (:created? edit)
                             (= instance-id (:instance-id edit))
                             (number? (:time-ms edit))
                             (<= 0 (- time-ms (:time-ms edit)) recent-edit-window-ms)
                             (= (:params edit) (state-digest prior))
                             (= (:head edit) (some-> (first recent) state-digest)))
            next-recent (try (variations/remember-recent recent schemas params :replace-head? continuing?)
                             (catch clojure.lang.ExceptionInfo _ recent))
            older (if continuing? (rest recent) recent)
            head (first next-recent)
            ;; Only a run that created its entry may keep replacing it. A state
            ;; already in the ring moved to the front and must stay a separate tweak.
            marker (when (and (= :param/set op) (number? time-ms) (not= next-recent recent))
                     {:instance-id instance-id :time-ms time-ms :head (state-digest head)
                      :params (state-digest params) :created? (not-any? #{head} older)})]
        (-> model
            (assoc-in path (vec next-recent))
            (as-> m (cond marker (assoc-in m [:extensions recent-edit-key cue-id] marker)
                          (get-in m [:extensions recent-edit-key cue-id])
                          (update-in m [:extensions recent-edit-key] dissoc cue-id)
                          :else m)))))))

(defn recent-states
  "Project every cue's auto-saved states for the Push States overlay and
  Studio: running cues first (in launch order), then other cues with states.
  Each slot carries its digest for :cue-variation/recall-recent; a state that
  no longer fits the cue's current schema is marked :stale?."
  [model]
  (let [cues (get-in model [:registry :cues])
        states (get-in model [:extensions state-key] {})
        running (into [] (comp (filter #(= :running (:phase %))) (filter #(contains? cues (:cue-id %))))
                      (sort-by (juxt #(or (:started-at-ms %) 0) (comp str :id)) (vals (:instances model))))
        instance-of (reduce (fn [m i] (if (contains? m (:cue-id i)) m (assoc m (:cue-id i) i))) {} running)
        order (distinct (concat (map :cue-id running)
                                (sort-by str (keep (fn [[id s]] (when (and (contains? cues id) (seq (:recent s))) id))
                                                   states))))]
    (mapv (fn [cue-id]
            (let [instance (get instance-of cue-id)
                  ;; A stopped cue is checked against its published effect, as its launch will be.
                  schemas (or (get-in instance [:definition :params])
                              (get-in model [:registry :effects (get-in cues [cue-id :effect-id]) :params]))
                  recent (get-in states [cue-id :recent] [])]
              (cond-> {:cue-id cue-id
                       :name (or (get-in cues [cue-id :name]) (if (keyword? cue-id) (name cue-id) (str cue-id)))
                       :running? (some? instance)
                       :slots (recent-slots recent schemas)}
                (get-in cues [cue-id :swatch]) (assoc :swatch (get-in cues [cue-id :swatch]))
                instance (assoc :instance-id (:id instance)))))
          order)))

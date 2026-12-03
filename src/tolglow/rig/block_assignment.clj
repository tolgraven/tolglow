(ns tolglow.rig.block-assignment
  "Read-only cue assignment from a portable source show to the installed rig."
  (:require [afterglow.render.frame :as render]
            [afterglow.runtime.replay :as replay]
            [clojure.string :as str]
            [tolglow.persistence :as persistence]
            [tolglow.registry :as registry]
            [tolglow.rig.capability-rules :as rules]
            [tolglow.rig.capability-substitution :as fallback]
            [tolglow.rig.pixel-layout :as layouts]))

(def ^:private offset-keys [:offset :layout-offset :head-offset :span-offset])

(def ^:private request-keys
  (into #{:source :cue-id :cue-query :target-layouts :runtime-id :expected-epoch :expected-patch-basis :limit}
        offset-keys))

(defn- offset? [value]
  (and (integer? value) (<= 0 value Integer/MAX_VALUE)))

(defn- check-request!
  [{:keys [source cue-id cue-query target-layouts runtime-id expected-epoch expected-patch-basis limit] :as request}]
  (when-not (and (map? request) (every? request-keys (keys request))
                 (string? source) (not (str/blank? source))
                 (or (not (contains? request :cue-id)) (rules/fixture-type-id? cue-id))
                 (or (not (contains? request :cue-query)) (and (string? cue-query) (<= (count cue-query) 128)))
                 (or (not (contains? request :target-layouts))
                     (and cue-id (map? target-layouts)
                          (every? rules/fixture-type-id? (keys target-layouts))
                          (every? rules/fixture-type-id? (vals target-layouts))))
                 (or (not (contains? request :runtime-id)) (string? runtime-id))
                 (or (not (contains? request :expected-epoch))
                     (and (integer? expected-epoch) (not (neg? expected-epoch))))
                 (or (not (contains? request :expected-patch-basis))
                     (and (string? expected-patch-basis) (re-matches #"[0-9a-f]{64}" expected-patch-basis)))
                 (or (not (contains? request :limit)) (and (integer? limit) (<= 1 limit 128)))
                 (every? #(offset? (get request % 0)) offset-keys))
    (throw (ex-info "Expected a saved source show, typed cue and layout IDs, and bounded page controls"
                    {:code :invalid-block-assignment-query}))))

(defn- source-model [source]
  (try
    (:model (persistence/read-string source))
    (catch Exception _
      (throw (ex-info "The source is not a valid saved show" {:code :invalid-source-show})))))

(defn- page [values offset limit]
  (into [] (comp (drop offset) (take limit)) values))

(defn- cue-summary [cue effect]
  (assoc (select-keys cue [:id :name :version :effect-id]) :effect-version (:version effect)))

(defn- cue-page [registry {:keys [cue-query offset limit]}]
  (let [needle (some-> cue-query str/lower-case str/trim)
        cues (->> (vals (:cues registry))
                  (filter #(or (str/blank? needle)
                               (some (fn [value] (str/includes? (str/lower-case (str value)) needle))
                                     [(:id %) (:name %)])))
                  (sort-by (juxt (comp str :name) (comp pr-str :id))))
        total (count cues)]
    {:cues (mapv #(cue-summary % (registry/cue-effect registry %)) (page cues offset limit))
     :total total :offset offset :truncated? (< (+ offset limit) total)}))

(defn- target-page [target {:keys [layout-offset limit expected-patch-basis]}]
  (let [{:keys [pixel-layouts fixtures]} (:rig target)
        summaries (mapv (fn [spec] {:id (:id spec) :pixels (layouts/pixel-count spec)}) pixel-layouts)
        ;; Layout order controls layout pages; generated head storage order does
        ;; not control the block mapping. Keep the basis independent of it.
        owned (->> fixtures
                   (filter :pixel-layout-id)
                   (sort-by (juxt (comp string? :id) :id))
                   (mapv (juxt :id :pixel-layout-id :pixel-index :universe :address :channels :footprint)))
        basis (replay/digest [summaries owned])]
    (when (and expected-patch-basis (not= expected-patch-basis basis))
      (throw (ex-info "Installed pixel layout patch changed" {:code :stale-patch :http/status 409})))
    (assoc (select-keys target [:runtime-id :show-id :epoch :revision])
           :layouts (page summaries layout-offset limit)
           :layout-total (count summaries) :layout-offset layout-offset :patch-basis basis)))

(defn- source-heads [rig effect cue]
  (let [ids (set (or (:targets effect) (get-in cue [:selector :fixture-ids])
                     (mapcat :targets (registry/output-entries (:outputs effect)))))
        heads (filterv (comp ids :id) (:fixtures rig))]
    (cond
      (empty? ids) {:reason :source-heads-required}
      (not= (count ids) (count heads)) {:reason :source-heads-outside-patch}
      :else {:heads heads})))

(defn- occupied-spans [targets compiled]
  (let [slots (into (sorted-set)
                    (comp (mapcat #(vals (:compiled-channels (get compiled %))))
                          (mapcat (juxt :coarse :fine)) (remove nil?))
                    targets)]
    (reduce (fn [ranges [universe index]]
              (let [address (inc index)
                    previous (peek ranges)]
                (if (and (= universe (:universe previous)) (= index (:end previous)))
                  (conj (pop ranges) (assoc previous :end address))
                  (conj ranges {:universe universe :start address :end address}))))
            [] slots)))

(defn- block-summary [compiled {:keys [limit head-offset span-offset]}
                       {:keys [target-ids] :as block}]
  (let [spans (occupied-spans target-ids compiled)]
    (assoc (select-keys block [:source-id :target-layout-id])
           :target-ids (page target-ids head-offset limit) :target-total (count target-ids) :target-offset head-offset
           :dmx-spans (page spans span-offset limit) :span-total (count spans) :span-offset span-offset)))

(defn- proposal-summary [model {:keys [offset limit] :as request} {:keys [id report]}]
  (let [blocks (page report offset limit)
        target-ids (into #{} (mapcat :target-ids) blocks)
        fixtures (into [] (filter (comp target-ids :id)) (get-in model [:rig :fixtures]))
        compiled (:by-id (render/compile-patch fixtures))]
    {:id id :report-total (count report) :report-offset offset
     :report (mapv (partial block-summary compiled request) blocks)}))

(defn- outcome-summary [outcome]
  (cond-> (select-keys outcome [:id :reason :message :path])
    (:errors outcome) (assoc :errors (into [] (comp (take 16) (map #(select-keys % [:path :message]))) (:errors outcome)))))

(defn- candidate-page [model request heads effect cue]
  (let [result (fallback/prepare-block-assignment model {:source-heads heads :effect effect :cue cue
                                                         :target-layouts (:target-layouts request)})]
    (merge (outcome-summary result) (select-keys result [:schema :attribute :default])
           {:candidates (mapv (partial proposal-summary model request) (:candidates result))
            :rejected (mapv outcome-summary (:rejected result))})))

(defn- selected-cue [base target source request]
  (let [registry (:registry source)
        cue (get-in registry [:cues (:cue-id request)])
        effect (when cue (registry/cue-effect registry cue))]
    (cond
      (nil? cue) (assoc base :reason :source-cue-not-found)
      (nil? effect) (assoc base :reason :source-effect-not-found)
      :else
      (let [{:keys [offset limit]} request
            {:keys [heads reason]} (source-heads (:rig source) effect cue)
            base (update base :source assoc :cue (cue-summary cue effect)
                         :heads (mapv #(select-keys % [:id :name]) (page heads offset limit))
                         :total (count heads) :offset offset)]
        (cond
          reason (assoc base :reason reason)
          (contains? request :target-layouts) (assoc base :result (candidate-page target request heads effect cue))
          :else base)))))

(defn query
  "Inspect a schema-2 source export, optionally select a typed :cue-id and
  derive its :target-layouts assignment on the current target model. Returns
  bounded catalogue/mapping pages and DMX spans for occupied coarse/fine
  channels, using one-based inclusive addresses. :offset pages the source and
  report, :layout-offset pages layouts, :head-offset and :span-offset page
  each returned block. Pass the previous :target :patch-basis as
  :expected-patch-basis to keep pages on the same installed layout patch.
  The result describes structural assignment readiness. Audition, installation
  and publication are separate operations."
  [target request]
  (check-request! request)
  (when (and (:runtime-id request) (not= (:runtime-id request) (:runtime-id target)))
    (throw (ex-info "Target show host changed" {:code :stale-runtime :http/status 409})))
  (when (and (contains? request :expected-epoch) (not= (:expected-epoch request) (:epoch target)))
    (throw (ex-info "Target show session changed" {:code :stale-epoch :http/status 409})))
  (let [request (merge (zipmap offset-keys (repeat 0)) {:limit 32} request)
        target-summary (target-page target request)
        source (source-model (:source request))
        base {:source {:show-id (:show-id source)} :target target-summary}]
    (if (:cue-id request)
      (selected-cue base target source request)
      (update base :source merge (cue-page (:registry source) request)))))

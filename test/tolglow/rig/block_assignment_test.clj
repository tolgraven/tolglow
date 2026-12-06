(ns tolglow.rig.block-assignment-test
  (:require [clojure.test :refer [deftest is]]
            [tolglow.effects :as fx]
            [tolglow.persistence :as persistence]
            [tolglow.registry :as registry]
            [tolglow.rig.block-assignment :as assignment]
            [tolglow.rig.capability-substitution :as fallback]
            [tolglow.rig.pixel-layout :as layouts]
            [tolglow.show :as show]
            [tolglow.showcase :as showcase]
            [tolglow.studio :as studio]
            [tolglow.transit :as transit]
            [tolglow.venues.gig-2023 :as gig])
  (:import [java.io ByteArrayInputStream]))

(def ^:private washes [:wash-5 :wash-6 :wash-7])

(def ^:private layout-assignments (zipmap washes [:tube-5 :tube-6 :tube-7]))

(defn- publish [model kind definition]
  (update model :registry registry/publish kind definition))

(defn- source-export []
  (let [effect-id :wash-step-effect
        definition (apply fx/effect effect-id {:targets washes}
                          (fx/color [1 0 0] {:targets washes})
                          (map-indexed (fn [index id]
                                         (fx/intensity (fx/pulse {:period {:beats 4} :duty 0.25
                                                                  :phase (- (/ index 4.0)) :high 0.6})
                                                       {:targets [id]})) washes))
        cue {:id :wash-steps :effect-id effect-id :name "Wash steps" :version 1
             :effect-version 1 :selector {:fixture-ids washes}}
        newer (assoc (fx/effect effect-id {:targets ["wash-5"]}
                       (fx/color [0 1 0] {:targets ["wash-5"]})) :version 2)
        lookalike {:id "wash-steps" :effect-id effect-id :name "Wash steps" :version 1
                   :selector {:fixture-ids ["wash-5"]}}
        model (-> (gig/model)
                  (assoc-in [:extensions ::unrelated] "Only the source show can see this note")
                  (update-in [:rig :fixtures] conj {:id "wash-5" :name "Wash 5" :universe 11 :address 1
                                                  :channels {:red 1 :green 2 :blue 3}})
                  (publish :effects definition)
                  (publish :cues cue)
                  (publish :effects newer)
                  (publish :cues lookalike))]
    (persistence/write-string model)))

(defn- destination []
  (update-in (showcase/model) [:rig :fixtures]
             (fn [fixtures]
               (mapv (fn [{:keys [id] :as fixture}]
                       (case id
                         :tube-5-head-1 (-> fixture
                                          (assoc :universe 8 :address 511 :footprint 7)
                                          (assoc-in [:channels :blue] [3 7]))
                         :tube-6-head-1 (update fixture :universe bigint)
                         fixture)) fixtures))))

(deftest cue-catalog-and-source-heads-keep-typed-identities-and-the-pinned-effect
  (let [source (source-export)
        target (destination)
        query #(assignment/query target (assoc % :source source))
        catalog (query {:cue-query "wash steps" :limit 1})
        next-page (query {:cue-query "WASH STEPS" :limit 1 :offset 1})
        pinned (query {:cue-id :wash-steps :limit 2 :offset 1})
        unpinned (query {:cue-id "wash-steps"})]
    (is (= 2 (get-in catalog [:source :total])))
    (is (true? (get-in catalog [:source :truncated?])))
    (is (= #{:wash-steps "wash-steps"} (into #{} (map :id) (concat (get-in catalog [:source :cues])
                                                                 (get-in next-page [:source :cues])))))
    (is (= 3 (get-in pinned [:source :total])))
    (is (= [:wash-6 :wash-7] (mapv :id (get-in pinned [:source :heads]))))
    (is (= {:id :wash-steps :name "Wash steps" :version 1 :effect-id :wash-step-effect :effect-version 1}
           (get-in pinned [:source :cue])))
    (is (= ["wash-5"] (mapv :id (get-in unpinned [:source :heads]))))
    (is (= 2 (get-in unpinned [:source :cue :effect-version])))
    (is (= :source-cue-not-found (:reason (query {:cue-id :absent}))))
    (is (= [{:id :tube-5 :pixels 10}] (get-in (query {:limit 1 :layout-offset 4}) [:target :layouts])))
    (is (not (re-find #"Only the source show can see this note" (pr-str [catalog pinned unpinned]))))))

(deftest block-results-page-materialized-heads-and-their-cross-universe-addresses
  (let [source (source-export)
        model (destination)
        query #(assignment/query model (merge {:source source :cue-id :wash-steps
                                               :target-layouts layout-assignments} %))
        result (:result (query {:limit 2}))
        [first-block second-block] (get-in result [:candidates 0 :report])
        last-block (get-in (query {:limit 2 :offset 2}) [:result :candidates 0 :report 0])
        tail (get-in (query {:limit 2 :span-offset 2 :head-offset 9}) [:result :candidates 0 :report 0])]
    (is (= :blocks (:default result)))
    (is (= 3 (get-in result [:candidates 0 :report-total])))
    (is (= [:wash-5 :wash-6 :wash-7] (mapv :source-id [first-block second-block last-block])))
    (is (= [:tube-5 :tube-6 :tube-7] (mapv :target-layout-id [first-block second-block last-block])))
    (is (= [10 10 10] (mapv :target-total [first-block second-block last-block])))
    (is (= [:tube-5-head-1 :tube-5-head-2] (:target-ids first-block)))
    (is (= [{:universe 2 :start 165 :end 200} {:universe 8 :start 511 :end 512}] (:dmx-spans first-block)))
    (is (= 4 (:span-total first-block)))
    (is (= [{:universe 9 :start 1 :end 2} {:universe 9 :start 5 :end 5}] (:dmx-spans tail)))
    (is (= [:tube-5-head-10] (:target-ids tail)))
    (is (= [{:universe 2 :start 201 :end 240}] (:dmx-spans second-block)))
    (is (= [{:universe 2 :start 241 :end 280}] (:dmx-spans last-block)))
    (is (= #{:id :report :report-total :report-offset} (set (keys (first (:candidates result))))))
    (doseq [[mapping reason] [[(assoc layout-assignments :wash-6 :tube-5) :invalid-block-mapping]
                              [(dissoc layout-assignments :wash-7) :invalid-block-mapping]
                              [(assoc layout-assignments :wash-5 "tube-5") :incompatible-pixel-layout]
                              [(assoc layout-assignments :wash-5 :uninstalled) :incompatible-pixel-layout]]]
      (let [decision (:result (query {:target-layouts mapping}))]
        (is (= reason (:reason decision)))
        (is (empty? (:candidates decision)))))))

(deftest block-preparation-matches-structural-parts-of-the-ordinary-audition
  (let [source (source-export)
        imported (:model (persistence/read-string source))
        model (destination)
        cue (get-in imported [:registry :cues :wash-steps])
        effect (registry/cue-effect (:registry imported) cue)
        heads (filterv (comp (set washes) :id) (get-in imported [:rig :fixtures]))]
    (doseq [mapping [layout-assignments
                     (assoc layout-assignments :wash-6 :tube-5)
                     (assoc layout-assignments :wash-7 :missing-layout)]]
      (let [auditioned (fallback/candidates model {:attribute :density :effect effect :cue cue
                                                  :source-heads heads :target-layouts mapping})
            prepared (:result (assignment/query model {:source source :cue-id :wash-steps
                                                        :target-layouts mapping}))]
        (is (= (select-keys auditioned [:default :reason]) (select-keys prepared [:default :reason])))
        (is (= (mapv :id (:candidates auditioned)) (mapv :id (:candidates prepared))))
        (when (= layout-assignments mapping)
          (let [expected (first (:candidates auditioned))
                result (first (:candidates prepared))
                mapping-keys [:source-id :target-layout-id :target-ids]]
            (is (= 30 (count (:predicted-look expected))))
            (is (every? #(not (contains? result %)) [:effect :cue :predicted-look]))
            (is (= (mapv #(select-keys % mapping-keys) (:report expected))
                   (mapv #(select-keys % mapping-keys) (:report result))))))))))

(deftest large-installed-layout-has-bounded-head-and-span-pages
  (let [size 8192
        layout {:id :long-strip :group :long-strip :shape :path :color-layout :rgb
                :points [[0 0 0] [2 0 0]] :pixels size :universe 100 :address 1}
        model (update (showcase/model) :rig #(layouts/materialize (assoc % :pixel-layouts [layout])))
        request {:source (source-export) :cue-id "wash-steps" :target-layouts {"wash-5" :long-strip} :limit 2}
        first-page (assignment/query model request)
        basis (get-in first-page [:target :patch-basis])
        last-page (assignment/query model (assoc request :head-offset (dec size) :span-offset 47
                                                 :expected-patch-basis basis))
        block #(get-in % [:result :candidates 0 :report 0])]
    (is (= :blocks (get-in first-page [:result :default])))
    (is (= size (:target-total (block first-page))))
    (is (= [:long-strip-head-1 :long-strip-head-2] (:target-ids (block first-page))))
    (is (= [:long-strip-head-8192] (:target-ids (block last-page))))
    (is (= 48 (:span-total (block last-page))))
    (is (= [{:universe 147 :start 1 :end 512}] (:dmx-spans (block last-page))))))

(defn- post-query [app data mime]
  (let [headers (if (map? mime) mime {"content-type" mime})
        response (app {:request-method :post :uri "/api/translation/blocks/query"
                       :headers (merge {"host" "localhost" "accept" "application/transit+json"} headers)
                       :body (ByteArrayInputStream. (.getBytes ^String (transit/encode data) "UTF-8"))})]
    (assoc response :data (transit/decode (:body response)))))

(deftest typed-studio-query-matches-the-repl-and-leaves-the-owner-untouched
  (let [packets (atom [])
        adjacent (into [] (comp (filter #(= :tube-4 (:pixel-layout-id %))) (map :id))
                       (get-in (destination) [:rig :fixtures]))
        blue (fx/effect :adjacent-blue {:targets adjacent} (fx/color [0 0 1]) (fx/intensity 0.5))
        model (-> (destination) (publish :effects blue)
                  (publish :cues {:id :adjacent-blue :effect-id :adjacent-blue :version 1}))
        runtime (show/create-runtime {:model model :recovery false :worker-timeout-ms 10000
                                      :sink {:send! (fn [universes _]
                                                      (swap! packets conj (update-vals universes vec)))}})
        app (studio/handler runtime)
        mime "application/transit+json"
        request {:source (source-export) :cue-id :wash-steps :target-layouts layout-assignments
                 :expected-epoch 0 :runtime-id (:id runtime)}]
    (try
      (let [launch (show/submit! runtime :command {:op :cue/launch :cue-id :adjacent-blue})]
        (show/tick! runtime 0)
        (is (= :accepted (:status (deref launch 1000 {})))))
      (let [before @(:state runtime)
            before-output @packets
            before-draft @(:scene-draft runtime)
            repl (show/block-assignment-query runtime request)
            response (post-query app request mime)]
        (is (= 200 (:status response)))
        (is (= repl (:data response)))
        (is (= :blocks (get-in response [:data :result :default])))
        (is (= (:id runtime) (get-in response [:data :target :runtime-id])))
        (let [string-cue (assoc (dissoc request :target-layouts) :cue-id "wash-steps")
              response (post-query app string-cue {"content-type" mime "x-tolglow-form" "studio-v1"})]
          (is (= 200 (:status response)))
          (is (= "wash-steps" (get-in response [:data :source :cue :id])))
          (is (= [{:id "wash-5" :name "Wash 5"}] (get-in response [:data :source :heads]))))
        (doseq [[payload content status code] [[(assoc request :expected-epoch 17) mime 409 :stale-epoch]
                                               [(assoc request :runtime-id "elsewhere") mime 409 :stale-runtime]
                                               [(assoc request :source "/a-source-file.transit") mime 400 :invalid-source-show]
                                               [(assoc request :limit 129) mime 400 :invalid-block-assignment-query]
                                               [request "application/json" 415 :transit-required]]]
          (let [failure (post-query app payload content)]
            (is (= status (:status failure)))
            (is (= code (get-in failure [:data :details :code])))))
        (is (identical? before @(:state runtime)))
        (is (identical? before-draft @(:scene-draft runtime)))
        (is (= before-output @packets))
        (let [frame (peek before-output)]
          (is (= 128 (bit-and 255 (get-in frame [2 122]))))
          (show/tick! runtime 25)
          (is (= frame (peek @packets)))))
      (finally (show/stop! runtime)))))

(deftest a-committed-pixel-repatch-invalidates-old-pages-within-the-same-epoch
  (let [model (destination)
        runtime (show/create-runtime {:model model :recovery false})
        app (studio/handler runtime)
        mime "application/transit+json"
        request {:source (source-export) :cue-id :wash-steps :target-layouts layout-assignments
                 :expected-epoch 0 :runtime-id (:id runtime) :limit 2}
        new-rig (update (:rig model) :fixtures
                        (fn [fixtures]
                          (mapv #(cond-> % (= :tube-5-head-1 (:id %)) (assoc :address 500)) fixtures)))]
    (try
      (let [first-page (show/block-assignment-query runtime request)
            before (get-in first-page [:target :patch-basis])
            paging (assoc request :span-offset 2 :expected-patch-basis before)
            shuffled (-> model
                         (update :revision inc)
                         (update-in [:rig :fixtures]
                                    (fn [fixtures]
                                      (mapv #(update % :channels (comp (partial into (array-map)) reverse))
                                            (reverse fixtures)))))]
        (is (= before (get-in (assignment/query shuffled (dissoc request :runtime-id)) [:target :patch-basis])))
        (is (= 200 (:status (post-query app paging mime))))
        (let [receipt (show/submit! runtime :rig new-rig)]
          (show/tick! runtime 0)
          (is (= :accepted (:status (deref receipt 1000 {})))))
        (is (= (get-in model [:rig :pixel-layouts]) (get-in (show/snapshot runtime) [:rig :pixel-layouts])))
        (let [stale (post-query app paging mime)
              fresh (post-query app request mime)]
          (is (= 409 (:status stale)))
          (is (= :stale-patch (get-in stale [:data :details :code])))
          (is (= 0 (get-in fresh [:data :target :epoch])))
          (is (not= before (get-in fresh [:data :target :patch-basis])))
          (is (= [{:universe 2 :start 165 :end 200} {:universe 8 :start 500 :end 503}]
                 (get-in fresh [:data :result :candidates 0 :report 0 :dmx-spans])))))
      (finally (show/stop! runtime)))))

(ns tolglow.studio.projection-test
  (:require [afterglow.control.devices.push-view :as push-view]
            [afterglow.render.frame :as render]
            [clojure.test :refer [deftest is testing]]
            [clojure.data.json :as json]
            [tolglow.demo :as demo]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.studio.display :as display]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.parameter-precision :as precision]
            [tolglow.studio.web :as web]
            [tolglow.waveforms :as waveforms]))

(def view
  {"runtime-id" "runtime" "show-id" "main" "epoch" 0 "revision" 2 "frame-number" 10
   "library" (vec (repeat 100 {"name" "Unchanged cue" "params" {"level" 0.5}}))
   "instances" [{"id" "0:1" "params" {"rig/aim" [0 1 2] "level" 0.5}}]})

(defn wire [value] (json/read-str (json/write-str (web/json-data value))))

(deftest patches-distinguish-removal-nil-and-vector-identity
  (let [before {"drop" true "nullable" 3 "params" {"rig/aim" [0 1 2]}}
        after {"nullable" nil "new" false "params" {"rig/aim" [0 4 2]}}]
    (is (= [["remove" ["drop"]] ["set" ["new"] false]
            ["set" ["nullable"] nil] ["set" ["params" "rig/aim" 1] 4]]
           (projection/changes before after)))
    (is (nil? (projection/changes before after 2))))
  (let [before [{"id" "a" "value" 1} {"id" "b" "value" 2}]
        after (vec (reverse before))]
    (is (= [["set" ["instances"] after]]
           (projection/changes {"instances" before} {"instances" after})))
    (is (= [["set" ["instances"] [(first before)]]]
           (projection/changes {"instances" before} {"instances" [(first before)]})))))

(deftest full-initial-frame-and-exact-base-json-delta
  (let [cache (projection/create)
        full (projection/project! cache view nil)
        next (-> view (update "frame-number" inc) (assoc-in ["instances" 0 "params" "level"] 0.8))
        patch (projection/project! cache next (:token full))]
    (is (= "full" (:kind full)))
    (is (= view (:view full)))
    (is (= "patch" (:kind patch)))
    (is (= (:token full) (:base-token patch)))
    (is (= [["set" ["frame-number"] 11] ["set" ["instances" 0 "params" "level"] 0.8]]
           (get (wire patch) "changes")))
    (is (= "tolglow-state/1" (get (wire patch) "protocol")))
    (is (= 2 (:entries (projection/status cache))))
    (is (= [] (:changes (projection/project! cache next (:token patch)))))
    (is (= (:token patch) (:token (projection/project! cache next (:token patch)))))))

(deftest stale-missing-evicted-or-replaced-show-bases-receive-full-state
  (let [cache (projection/create {:max-entries 2})
        first (projection/project! cache view nil)
        second (projection/project! cache (update view "frame-number" inc) (:token first))
        third (projection/project! cache (update view "frame-number" + 2) (:token second))]
    (is (instance? clojure.lang.PersistentVector (:order @(:state cache))))
    (is (= "full" (:kind (projection/project! cache view "unknown-token"))))
    (is (= "full" (:kind (projection/project! cache view (:token first)))))
    (is (= "full" (:kind (projection/project! cache (assoc view "epoch" 1) (:token third)))))
    (is (= "full" (:kind (projection/project! cache (assoc view "runtime-id" "replacement") (:token third)))))
    (is (= "full" (:kind (projection/project! cache (assoc view "show-id" "new-show") (:token third)))))
    (is (= 2 (:entries (projection/status cache))))))

(deftest cache-byte-and-patch-bounds-never-create-a-partial-result
  (let [cache (projection/create {:max-bytes 100})
        full (projection/project! cache view nil)]
    (is (= "full" (:kind (projection/project! cache view (:token full)))))
    (is (= 0 (:entries (projection/status cache)))))
  (let [cache (projection/create {:max-operations 1})
        full (projection/project! cache view nil)]
    (is (= "full" (:kind (projection/project! cache (assoc view "revision" 3 "frame-number" 11) (:token full))))))
  (let [cache (projection/create)
        small (select-keys view ["runtime-id" "show-id" "epoch" "revision" "frame-number"])
        first (projection/project! cache small nil)
        expanded (into small (map (fn [i] [(str "field-" i) i]) (range 30)))]
    (is (= "full" (:kind (projection/project! cache expanded (:token first)))))
    (projection/clear! cache)
    (is (= {:entries 0 :bytes 0 :closed? true} (projection/status cache)))
    (is (thrown? clojure.lang.ExceptionInfo (projection/project! cache small nil)))))

(deftest concurrent-http-clients-keep-their-own-exact-base
  (let [cache (projection/create {:max-entries 16})
        first (projection/project! cache view nil)
        jobs (mapv (fn [index]
                     (future (projection/project! cache (assoc view "frame-number" (+ 11 index)) (:token first))))
                   (range 10))
        responses (mapv deref jobs)]
    (is (every? #(= "patch" (:kind %)) responses))
    (is (every? #(= (:token first) (:base-token %)) responses))
    (is (= 10 (count (distinct (map :token responses)))))
    (is (= 11 (:entries (projection/status cache))))))

(deftest incremental-normalization-and-byte-accounting-match-actual-json
  (let [cache (projection/create {:max-entries 1})
        identity {:runtime-id "runtime" :show-id :main :epoch 0 :revision 1}
        sources [{:payload {:rig/aim [0 1 2] :nil nil :set #{:color :dimmer}}}
                 {:payload {:rig/aim [0 1.0 2] :text "åäö \"\n\\"}}
                 {:payload {:rig/aim [0 1.0] :text "åäö \"\n\\" :nil nil}}
                 {:payload {}}
                 {:payload []}
                 {:payload (list :a :b)}
                 {:payload {:a 1 "a" 2}}
                 {:payload {:a 2 "a" 3}}
                 {}]]
    (doseq [source sources]
      (let [source (merge identity source)
            full (projection/project! cache source nil)]
        (is (= (wire source) (get (wire full) "view")))
        (is (= (alength (.getBytes ^String (json/write-str (:view full)) "UTF-8"))
               (:bytes (projection/status cache)))))))
  (let [cache (projection/create)
        first (projection/project! cache view nil)
        second (projection/project! cache (assoc view "frame-number" 11) nil)]
    (is (identical? (get-in first [:view "library"]) (get-in second [:view "library"])))
    (is (thrown? clojure.lang.ExceptionInfo (projection/project! cache nil nil)))))

(deftest actual-ring-state-deltas-follow-commands-and-show-restarts
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil})
        app (studio/handler runtime)
        projections (get-in @(:observers runtime) [:studio :browser-projections])
        request (fn [query]
                  (let [response (app {:request-method :get :uri "/api/state" :query-string query})]
                    (is (= 200 (:status response)))
                    (json/read-str (:body response))))]
    (try
      (let [full (request "projection=delta-v1")
            token (get full "token")
            reply (show/submit! runtime {:op :master/set :value 0.4})]
        (show/tick! runtime 25)
        (is (= :accepted (:status @reply)))
        (let [delta (request (str "projection=delta-v1&base=" token))
              plain (request "")]
          (is (= "patch" (get delta "kind")))
          (is (= token (get delta "base-token")))
          (is (some #{["set" ["master"] 0.4]} (get delta "changes")))
          (is (= 0.4 (get plain "master")))
          (is (nil? (get plain "protocol")))
          (show/submit! runtime {:op :show/restart})
          (show/tick! runtime 50)
          (let [reset (request (str "projection=delta-v1&base=" (get delta "token")))]
            (is (= "full" (get reset "kind")))
            (is (= 1 (get-in reset ["view" "epoch"]))))))
      (finally (show/stop! runtime)))
    (is (= {:entries 0 :bytes 0 :closed? true} (projection/status projections)))))

(deftest snapshot-projects-committed-poses-for-the-selected-heads
  (let [runtime (show/create-runtime)
        state @(:state runtime)
        head {:id :hung :universe 1 :address 1 :rotation-deg [0 0 180]
              :channels {:pan 1 :tilt 2}
              :calibration {:pan {:min-deg -30 :max-deg 30} :tilt {:min-deg -20 :max-deg 20}}}
        pixels (mapv (fn [i] {:id i :universe 2 :address (inc i) :channels {:red 1}}) (range 17))
        fixtures (into [head] pixels)
        move [{:target-id :hung :attribute :direction :value [-1 -1 0]}]]
    (try
      (doseq [options [{} {:include-values? false :compact-values? true}]]
        (let [frame (render/resolve-frame fixtures move options)
              projected (show/project-snapshot runtime (-> state (assoc :output frame)
                                                           (assoc-in [:model :rig :fixtures] fixtures)))
              values (get-in projected [:output :values])
              pose (get-in values [:hung :pose])]
          (is (= 16 (count values)))
          (is (not (contains? (values 0) :pose)))
          (is (= {:pan-deg 30.0 :tilt-deg 20.0} (select-keys pose [:pan-deg :tilt-deg])))
          (is (not= (:direction pose) (get-in values [:hung :direction])))))
      (finally (show/stop! runtime)))))

(deftest fixture-resolution-follows-real-targets-across-studio-and-push
  (let [schema {:type :number :default 0.123456789 :bounds [0 1]}
        param {:op :param :key :movement}
        definition {:id :move :version 1 :params {:movement schema :unmapped schema}
                    :outputs {:pan {:op :multiply :args [param {:op :const :value 0.9}]}}}
        fixtures [{:id :wide :channels {:pan [1 2]}} {:id :coarse :channels {:pan 1}}]
        instance {:id "1:1" :effect-version 1 :definition definition :targets [:coarse]}
        model {:epoch 1 :rig {:fixtures fixtures} :registry {:effects {:move definition}}
               :instances {"1:1" instance}}
        cache (atom nil)
        project #(precision/model-definitions cache %)
        all (project model)
        path [:params :movement :dmx-bits]
        panel {:instance-id "1:1" :epoch 1 :definition-version 1
               :parameters [{:param :movement :schema schema :value 0.123456789}]}
        first-panel (precision/push-view (atom nil) model panel)]
    (is (= 16 (get-in (get all [definition nil]) path)))
    (is (= 8 (get-in (get all [definition [:coarse]]) path)))
    (is (nil? (get-in (get all [definition nil]) [:params :unmapped :dmx-bits])))
    (is (identical? (get all [definition nil]) (get (project model) [definition nil])))
    (is (= 8 (get-in first-panel [:parameters 0 :schema :dmx-bits])))
    (is (= 0.123456789 (get-in first-panel [:parameters 0 :value])))
    (is (= panel (precision/push-view (atom nil) (assoc model :epoch 2) panel)))
    (is (= 8 (get-in (get (project (assoc-in model [:rig :fixtures] [(last fixtures)])) [definition nil]) path)))
    (is (nil? (get-in definition path)))))

(deftest push-parameter-and-audio-surfaces-preserve-the-same-fine-channel
  (let [runtime (show/create-runtime {:workers 1 :workspace-options nil})
        snapshot @(:state runtime)
        schema {:type :number :default 0.5 :bounds [0 1]}
        definition {:id :aim :params {:pan schema} :outputs {:pan {:op :param :key :pan}}}
        instance {:id "1:1" :effect-version 1 :definition definition :targets [:head] :params {:pan 0.5}}
        model (-> (:model snapshot)
                  (assoc :epoch 1 :instances {"1:1" instance})
                  (assoc-in [:rig :fixtures] [{:id :head :channels {:pan [1 2]}}]))
        host (assoc runtime :state (atom (assoc snapshot :model model)))
        panel {:instance-id "1:1" :epoch 1 :definition-version 1
               :parameters [{:param :pan :schema schema :value 0.5}]}]
    (try
      (let [project (:project! (with-redefs [display/browser-display identity] (show/push-browser-display host {})))]
        (doseq [mode [:parameters :audio]]
          (let [view (project (assoc panel :display-mode mode))]
            (is (= 16 (get-in view [:parameters 0 :schema :dmx-bits])) (str mode))
            (is (= (= mode :audio) (contains? view :audio-waveform))))))
      (finally (show/stop! runtime)))))

(deftest push-room-keeps-the-committed-scene-and-selected-encoder-bank
  (let [first-bank (mapv #(keyword (str "channel-" %)) (range 8))
        model (-> (demo/model)
                  (update-in [:registry :effects :breathe :params]
                             merge (zipmap first-bank (repeat demo/level))
                             {:tint {:type :color :name "Tint" :default [0.8 0.1 0.2]}
                              :period {:type :number :default 4/3 :bounds [1/2 32] :unit :beats :semantic/type :beat-ratio}})
                  (assoc-in [:registry :effects :breathe :param-order] (into first-bank [:level :tint :period]))
                  (assoc-in [:registry :effects :breathe :outputs :pan] (demo/param :level)))
        runtime (show/create-runtime {:model model :workers 1 :workspace-options nil})
        submit! (fn [type payload]
                  (let [receipt (show/submit! runtime type payload)]
                    (show/tick! runtime (+ 10 (get-in @(:state runtime) [:model :time-ms])))
                    @receipt))
        unexpected (fn [& _] (throw (ex-info "Room capture must reuse the committed parameter values" {})))]
    (try
      (let [launch (submit! :command {:op :cue/launch :cue-id :breathe})
            id (:instance-id launch)
            settings (fn [enabled?]
                       (submit! :settings {:scope :controllers
                                           :values {:push-display {:mode :simulator :camera :panorama
                                                                   :room-parameter-overlay? enabled?}}}))
            [level tint :as touches] [{:instance-id id :param :level :encoder 0 :component 0}
                                       {:instance-id id :param :tint :encoder 1 :component 0}]
            model (:model @(:state runtime))
            bank (push-view/view {:selected-instance id :selected-cue :breathe
                                  :page-id :main :origin [0 0] :parameter-banks {id 1}
                                  :display-mode :simulator}
                                 model (push-view/cue-index model)
                                 {:touched-parameter tint :touched-parameters touches})
            transport (with-redefs [display/browser-display #(assoc % :open! (constantly {}) :close! identity)]
                        (show/push-browser-display runtime {}))
            handle ((:open! transport))
            project (:project! transport)]
        (try
          (is (= :accepted (:status launch)))
          (is (= :accepted (:status (submit! :command {:op :param/set :instance-id id :param :level :value 0.62}))))
          (with-redefs [waveforms/resolved-inputs unexpected waveforms/cached-preview unexpected]
            (let [shown (project bank)
                  wire-view (wire shown)
                  slots (:parameters shown)]
              (is (= :simulator (:display-mode shown)))
              (is (true? (:room-parameter-overlay? shown)))
              (is (= 8 (count (get-in shown [:scene :output :values]))))
              (is (= {:index 1 :offset 8 :count 2 :total 11} (:parameter-bank shown)))
              (is (= [:level :tint :period] (mapv :param slots)))
              (is (= [0.62 [0.8 0.1 0.2] 4/3] (mapv :value slots)))
              (is (= [:number :color :number] (mapv #(get-in % [:schema :type]) slots)))
              (is (= 16 (get-in slots [0 :schema :dmx-bits])))
              (is (= "4/3" (get-in wire-view ["parameters" 2 "ratio-label"])))
              (is (= touches (:touched-parameters shown)))
              (is (= tint (:touched-parameter shown)))
              (is (= [level] (:touched-parameters (project (assoc bank :touched-parameter level :touched-parameters [level])))))
              (is (= [] (:touched-parameters (project (assoc bank :touched-parameter nil :touched-parameters [])))))
              (is (= 8 (count (:parameters (project (update bank :parameters into (repeat 10 (first slots))))))))
              (is (empty? (:parameters (project (update bank :epoch inc)))))
              (is (not-any? (fn [reader] ((:demanded? reader))) (vals @(:response-sample-readers runtime)))))
            (let [bind (submit! :modulation-bind {:instance-id id :param :level
                                                 :binding {:type :lfo :waveform :saw :period {:beats 1}
                                                           :from 0.8 :to 0.8}})
                  slot (get-in (project bank) [:parameters 0])]
              (is (= :accepted (:status bind)))
              (is (= 0.62 (:base-value slot)))
              (is (= 0.8 (:effective-value slot)))
              (is (= :active (:source-state slot))))
            (is (= :accepted (:status (settings false))))
            (let [hidden (project bank)]
              (is (= :simulator (:display-mode hidden)))
              (is (= :panorama (get-in hidden [:scene :camera])))
              (is (nil? (:parameters hidden)))
              (is (nil? (:touched-parameters hidden))))
            (is (= :rejected (:status (settings "false"))))
            (is (= :accepted (:status (settings true))))
            (let [room (project bank)
                  rig (project (assoc bank :display-mode :rig))
                  picker (project (assoc bank :target-picker {:open? true}))
                  pad (project (assoc bank :pad-overlay {:layout :beat-ratios}))
                  ;; The Push transport forces pad choosers to Parameters before projection.
                  palette (project (assoc bank :display-mode :parameters :pad-overlay {:layout :color-pads}))
                  catalog (project (assoc bank :display-mode :saved-shows :saved-show-catalog {:page 1}))]
              (is (= touches (:touched-parameters room)))
              (is (= [(:id runtime) (:show-id model) (:epoch model)] (:scene-owner room) (:scene-owner palette)))
              (is (= :parameters (:display-mode palette)))
              (is (true? (:room-palette? palette)))
              (is (not-any? #(contains? palette %) [:scene :parameters]))
              (is (map? (get-in rig [:scene :editor])))
              (is (nil? (:parameters rig)))
              (is (:open? (:target-picker picker)))
              (is (nil? (:scene picker)))
              (is (= :parameters (:display-mode pad)))
              (is (= :beat-ratios (get-in pad [:pad-overlay :layout])))
              (is (nil? (:scene pad)))
              (is (nil? (:scene-owner pad)))
              (is (= {:page 1} (:saved-show-catalog catalog)))
              (is (nil? (:scene catalog))))
            (is (= :accepted (:status (submit! :settings {:scope :controllers
                                                          :values {:push-display {:mode :parameters}}}))))
            (let [ordinary (project (assoc bank :display-mode :parameters :pad-overlay {:layout :color-pads}))]
              (is (not-any? #(contains? ordinary %) [:scene-owner :room-palette?]))))
          (finally ((:close! transport) handle))))
      (finally (show/stop! runtime)))))

(require '[afterglow.control.model :as control]
         '[tolglow.agent-observation :as observation])

(defn effect [id & ks]
  {:id id :version 1 :category :light
   :params (zipmap ks (repeat {:type :number :default 0.0 :bounds [0.0 1.0]}))
   :outputs {:dimmer 0.0}})

(defn cue [id effect-id & [params]]
  {:id id :effect-id effect-id :version 1 :params (or params {})})

(defn instance [id cue-id definition params]
  {:id id :cue-id cue-id :effect-id (:id definition) :effect-version 1
   :definition definition :params params})

(def scoped-keyword (keyword "shared amount"))
(def scoped-string "shared amount")
(def shown-cue "cue once shown")
(def shared-wire (observation/wire-id scoped-keyword))
(def shown-wire (observation/wire-id shown-cue))
(def keyword-wire (observation/tagged-id :Wash))
(def string-wire (observation/tagged-id "Wash"))
(def instance-id "instance on left")
(def instance-wire (observation/wire-id instance-id))
(def unknown-wire "~001122334455")
(def effect-a (effect :warm :level scoped-keyword))
(def effect-b (effect "cool" "level" scoped-string))
(def effect-c (effect :split :level "level"))
(def fixture-id "fixture with spaces")
(def fixture-wire (observation/wire-id fixture-id))
(def schedule-id "event with spaces")
(def schedule-wire (observation/wire-id schedule-id))

(def model
  (control/new-show
   {:show-id :differential-oracle :epoch 7
    :registry {:effects (array-map :warm effect-a "cool" effect-b :split effect-c)
               :cues (array-map :Wash (cue :Wash :warm)
                               "Wash" (cue "Wash" "cool")
                               :wash (cue :wash :warm)
                               :shared (cue :shared :split)
                               :over (cue :over :warm)
                               :cue-kw (cue :cue-kw :split {:extra 0.1})
                               :cue-str (cue :cue-str :split {"extra" 0.2})
                               shown-cue (cue shown-cue :split))}
    :instances (array-map instance-id (instance instance-id :wash effect-a {scoped-keyword 0.5})
                          :shared (instance :shared :shared effect-c {})
                          "over" (instance "over" :Wash effect-b {scoped-string 0.4}))
    :rig {:fixtures [{:id fixture-id :universe 1 :address 1
                      :position [1.0 2.0 3.0] :channels {:dimmer 1}}]
          :groups {:Front [fixture-id]}}
    :event-subscribers {:recent [{:event-id schedule-id :status :fired}
                                {:event-id "played" :status :fired}]}}))

(def changed
  (-> model
      (update :revision inc)
      (update-in [:registry :cues] dissoc :Wash shown-cue)))

(def store (observation/create-store {:salt "differential-oracle"}))

(def snapshot
  (observation/observe store {:runtime-id "oracle-runtime" :frame-rate 40
                              :state {:model model :output {}}}
                       {:profile :full :session "oracle-reader"}))

(def basis {:store store :session "oracle-reader" :basis (get snapshot "token")})

(defn post [m events & [options]]
  (observation/resolve-tool m "schedule_events" {:events events} (or options {})))

(def batch
  [{:op "cue/launch" :cue-id "Wash"}
   {"op" "cue/launch" "cue-id" keyword-wire "launch" {"params" {shared-wire 0.2}}}
   {:op "cue/launch" :cue-id string-wire :launch {:params {shared-wire 0.3}}}
   {:op "cue/launch" :cue-id "wash" :launch {:params (array-map "level" 0.1 :level 0.2)}}
   {:op "cue/launch" :cue-id "WASH"}
   {:op "cue/launch" :cue-id nil}
   {:op "cue/launch" :cue-id ["non-scalar"]}
   {:op "cue/launch" :cue-id unknown-wire}
   {:op "cue/launch" :cue-id shown-wire :request {:scope {:cue-ids [shown-wire "WASH"]}}}
   {:op "cue/launch" :cue-id (keyword shown-wire)}
   {:op "cue/launch" :cue-id "later" :request {:sections [{:config {:scope {:cue-ids ["wash" shown-wire]}}}]}}])

(def selectors
  [{:op :cue/launch :select {:ids ["later" "over" "shared" "wash" unknown-wire]}}
   {"op" "PARAM/RAMP" "select" {"ids" ["later" "over" "shared" "wash" unknown-wire]}}
   {:op :param/set :select {:ids [instance-wire "wash"]} :param shared-wire}
   {:op :param/set :select {:ids [string-wire instance-wire]} :param shared-wire}
   {:op "effect/launch" :select {:ids ["later" "cool"]} :launch {:params {shared-wire 0.2}}}
   {:op :param/ramp :select {:ids ["warm" "over"]} :param shared-wire}])

(def param-events
  [{:op :param/set :param shared-wire}
   {:op :param/set :cue-id keyword-wire :param shared-wire}
   {:op :param/set :cue-id string-wire :param shared-wire}
   {:op :param/set :cue-id keyword-wire :param (keyword shared-wire)}
   {:op :param/set :instance-id instance-wire :cue-id string-wire :param shared-wire}
   {:op :param/set :effect-id "cool" :param shared-wire}
   {:op :param/set :cue-id "wash" :effect-id "cool" :param shared-wire}
   {:op :param/set :cue-id "cue-kw" :param "extra"}
   {:op :param/set :cue-id "cue-str" :param "extra"}
   {:op :param/set :cue-id "cue-kw" :param "extra"}
   {:op :cue/launch :cue-id "shared"
    :launch {:params (array-map "level" 0.1 (observation/tagged-id :level) 0.2
                                (observation/tagged-id "level") 0.3 unknown-wire 0.4)}}
   {:op :param/set :cue-id "shared" :param shared-wire}
   {:op :param/set :cue-id "left-scope-missing" :param shared-wire}])

(def alias-keyword (keyword "alias with spaces"))
(def alias-string (str "keyword:" (subs (str alias-keyword) 1)))
(def alias-wire (observation/tagged-id alias-keyword))

(def alias-model
  (-> model
      (assoc-in [:registry :cues alias-keyword] (cue alias-keyword :warm))
      (assoc-in [:registry :cues alias-string] (cue alias-string :warm))
      (assoc-in [:registry :cues alias-wire] (cue alias-wire :warm))
      (assoc-in [:registry :cues 17] (cue 17 :warm))
      (assoc-in [:registry :cues "17"] (cue "17" :warm))))

(def decision
  {"basis" {"obs" (:basis basis)}
   "post" [{"events" param-events
            "guard" [{"human_idle" {"dest" (str instance-wire "/" shared-wire)}}
                     {"human_idle" {"dest" (str instance-wire "/opacity")}}
                     {"human_idle" {"dest" "var/keep"}}
                     {"human_idle" {"dest" (str unknown-wire "/" shared-wire)}}]}]
   "cancel" [{"ids" [schedule-wire "played" unknown-wire]
              "destination" {"instance-id" instance-wire "param" shared-wire}}]
   "move" [{"id" schedule-wire} {"id" unknown-wire} {"id" "new"}]
   "configure" [{"configuration" {"scope" {"cue-ids" ["wash" shown-wire]}
                                  "sections" [{"config" {"scope" {"cue-ids" [shown-wire]}}}]}}]
   "author" [{"cue" {"effect-id" "warm" "params" {shared-wire 0.7}}}
             {"cue" {"effect-id" "cool" "params" {shared-wire 0.4}}}]
   "inspect" [{"what" "cue" "id" shown-wire} {"what" "schedule" "id" unknown-wire}
              {"what" "fixtures" "id" fixture-wire} {"what" "effect" "id" "warm"}
              {"what" "instance" "id" instance-wire}]})

(defn reason-at [r path]
  (some #(when (= path (:path %)) (:reason %)) (:errors r)))

(def results
  (array-map
   :mixed-identities (post model batch)
   :after-collision-and-removal (post changed batch basis)
   :after-removal-no-basis (post changed batch)
   :selectors (post model selectors)
   :local-parameters (post model param-events)
   :reordered-parameter-scopes (post model (vec (reverse param-events)))
   :other-session (post changed batch (assoc basis :session "another-reader"))
   :stale-epoch (post (update model :epoch inc) batch basis)
   :digest-precedence (post alias-model (mapv #(hash-map :cue-id %) [alias-wire alias-keyword alias-string
                                                                      (observation/wire-id alias-wire)
                                                                      "17" 17 (observation/tagged-id 17)
                                                                      (observation/tagged-id "17")]))
   :cancel (observation/resolve-tool model "cancel_scheduled"
                                     {:event-ids [schedule-wire "played" unknown-wire "later" schedule-wire]
                                      :destination {:instance-id instance-wire :param shared-wire}})
   :scene (observation/resolve-tool model "set_lighting_scene"
                                    {:group-id "Front" :fixture-ids [fixture-wire unknown-wire fixture-wire]
                                     :effect-ids ["warm" "cool"] :params {shared-wire 0.3}})
   :decision (observation/resolve-decision changed decision basis)
   :stale-decision (observation/resolve-decision (update model :epoch inc) decision basis)
   :fresh-call (post model batch basis)))

(assert (contains? (get-in snapshot ["catalog" "cues" "rows"]) shown-wire))
(assert (= keyword-wire (observation/tagged-id :Wash)))
(assert (= alias-wire (observation/wire-id alias-string)))
(assert (= :ambiguous-id (reason-at (:mixed-identities results) [:events 0 :cue-id])))
(assert (= :Wash (get-in results [:mixed-identities :value :events 1 "cue-id"])))
(assert (= "Wash" (get-in results [:mixed-identities :value :events 2 :cue-id])))
(assert (= :wash (get-in results [:mixed-identities :value :events 3 :cue-id])))
(assert (= "WASH" (get-in results [:mixed-identities :value :events 4 :cue-id])))
(assert (= "Wash" (get-in results [:after-collision-and-removal :value :events 2 :cue-id])))
(assert (= :stale-id (reason-at (:after-collision-and-removal results) [:events 8 :cue-id])))
(assert (= :unknown-id (reason-at (:after-removal-no-basis results) [:events 8 :cue-id])))
(assert (= :stale-basis (reason-at (:stale-epoch results) [:basis])))
(assert (= nil (reason-at (:selectors results) [:events 0 :select :ids 0])))
(assert (= :unknown-id (reason-at (:selectors results) [:events 1 "select" "ids" 0])))
(assert (= :ambiguous-id (reason-at (:selectors results) [:events 0 :select :ids 1])))
(assert (= :shared (get-in results [:selectors :value :events 0 :select :ids 2])))
(assert (= [shared-wire scoped-keyword scoped-string scoped-keyword scoped-keyword
            scoped-string scoped-string :extra "extra" :extra]
           (mapv :param (take 10 (get-in results [:local-parameters :value :events])))))
(assert (= :ambiguous-id (reason-at (:digest-precedence results) [:events 0 :cue-id])))
(assert (= [schedule-id "played" unknown-wire "later" schedule-id]
           (get-in results [:cancel :value :event-ids])))
(assert (= :stale-basis (reason-at (:stale-decision results) ["basis" "obs"])))

(doseq [result results]
  (prn result))

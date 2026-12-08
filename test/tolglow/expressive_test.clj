(ns tolglow.expressive-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.data.json :as json]
            [afterglow.control.devices.expressive :as mapping]
            [afterglow.control.devices.seaboard :as seaboard]
            [afterglow.control.devices.session :as session]
            [tolglow.show :as show]
            [tolglow.studio :as studio]
            [tolglow.demo :as demo]
            [tolglow.expressive :as expressive]
            [tolglow.persistence :as files]
            [tolglow.studio.web :as web]
            [tolglow.transit :as transit])
  (:import [java.io ByteArrayInputStream]))

(defn request [uri data]
  {:request-method :post :uri uri :headers {"host" "localhost"}
   :body (ByteArrayInputStream. (.getBytes (json/write-str (web/json-data data)) "UTF-8"))})

(defn- transit-request [uri data studio-form?]
  {:request-method :post :uri uri
   :headers (cond-> {"host" "localhost" "content-type" "application/transit+json"
                     "accept" "application/transit+json"}
              studio-form? (assoc "x-tolglow-form" "studio-v1"))
   :body (ByteArrayInputStream. (.getBytes (transit/encode data) "UTF-8"))})

(defn result [response] (json/read-str (:body response) :key-fn keyword))

(def config
  {:devices {"push-main" {:enabled? true :auto? true :disabled-axes #{:glide}
                         :params {:level {:axis :pressure :range [0.1 0.8]
                                          :input-range [0.2 0.9] :curve :smoothstep :inverted? true}}
                         :cues {:ember {:params {:level {:axis :slide :range [0.2 0.6]}}}
                                :ice {:enabled? false}}}}})

(deftest preview-uses-actual-mapper-with-pinned-and-active-schemas
  (let [show (demo/model)
        show (assoc-in show [:settings :expressive] config)
        preview (expressive/preview show {:device-id "push-main" :cue-id :ember :device-kind :push-3})]
    (is (= #{:strike :pressure :glide :slide} (set (keys (:axes preview)))))
    (is (= :slide (get-in preview [:mappings 0 :axis])))
    (is (= [0.2 0.6] (get-in preview [:mappings 0 :range])))
    (is (= 0.2 (get-in preview [:samples 0 :values :level])))
    (is (= 0.6 (get-in preview [:samples 4 :values :level])))
    (is (= :unchanged (:note-lifecycle preview)))
    (is (false? (:hardware-verified? preview)))
    (let [draft (expressive/preview show {:device-id "push-main" :cue-id :ember :policy {:enabled? false}})]
      (is (empty? (:mappings draft)))
      (is (= [{:param :level :code :policy-disabled}] (:disabled-reasons draft))))
    (is (= config (get-in show [:settings :expressive])) "Preview never publishes its draft")
    (let [v1 (get-in show [:registry :effects :ember])
          v2 (-> v1 (assoc :version 2) (assoc-in [:params :level :bounds] [0 10]))
          pinned (-> show (assoc-in [:registry :effects :ember] v2)
                     (assoc-in [:registry :versions [:effects :ember 1]] v1)
                     (assoc-in [:registry :cues :ember :effect-version] 1))]
      (is (= 1 (:effect-version (expressive/preview pinned {:device-id "push-main" :cue-id :ember}))))
      (let [active (assoc-in pinned [:instances "held"] {:cue-id :ember :definition v2 :params {:level 5}})
            p (expressive/preview active {:device-id "push-main" :cue-id :ember :instance-id "held"})]
        (is (= 2 (:effect-version p)))
        (is (= [0 10] (get-in p [:schemas :level :bounds])))))))

(deftest ring-preview-normalizes-policy-and-rejects-unknown-inputs
  (let [runtime (show/create-runtime {:workspace-options nil})]
    (try
      (let [app (studio/handler runtime)
            response (app (request "/api/expressive/preview"
                                   {:device-id "push-main" :device-kind "push-3" :cue-id "ember"
                                    :policy {:disabled-axes ["pressure"]}}))]
        (is (= 200 (:status response)))
        (is (= [] (:mappings (result response))))
        (is (= [{:param "level" :axis "pressure" :code "axis-disabled"}]
               (:disabled-reasons (result response))))
        (doseq [payload [{:device-id "p" :cue-id :missing}
                         {:device-id "p" :cue-id :ember :device-kind :unknown}
                         {:device-id "p" :cue-id :ember :device-kind :mpe :axes [:x]}
                         {:device-id "p" :cue-id :ember :instance-id "missing"}
                         {:device-id "p" :cue-id :ember :policy {:params {:level {:axis :pressure :curve :wrong}}}}]]
          (is (= 400 (:status (app (request "/api/expressive/preview" payload))))))
        (is (empty? @(:devices runtime)) "Preview never opens hardware"))
      (finally (show/stop! runtime)))))

(deftest settings-save-and-full-show-roundtrip-restore-policy-only
  (let [runtime (show/create-runtime {:workspace-options nil})]
    (try
      (let [app (web/app {:heartbeat! (fn [_])
                          :submit! (fn [type payload]
                                     (let [receipt (show/submit! runtime type payload)]
                                       (show/tick! runtime 0) receipt))})
            saved (app (request "/api/settings" {:scope :expressive :values config}))
            stored (get-in @(:state runtime) [:model :settings :expressive])]
        (is (= 200 (:status saved)))
        (is (= :slide (get-in stored [:devices :push-main :cues :ember :params :level :axis])))
        (is (= #{:glide} (get-in stored [:devices :push-main :disabled-axes])))
        (is (= :smoothstep (get-in stored [:devices :push-main :params :level :curve])))
        (let [document (files/read-string (pr-str (show/export-show runtime)))
              restored (files/thaw (demo/model) document)
              receipt (show/submit! runtime :import {:source (pr-str document)})]
          (show/tick! runtime 1)
          (is (= :accepted (:status @receipt)))
          (is (= stored (get-in restored [:settings :expressive])))
          (is (= stored (get-in @(:state runtime) [:model :settings :expressive])))
          (is (empty? @(:devices runtime)))
          (is (= (:mappings (expressive/preview restored {:device-id "push-main" :cue-id :ember}))
                 (:mappings (expressive/preview (:model @(:state runtime)) {:device-id "push-main" :cue-id :ember})))))
        (is (= 422 (:status (app (request "/api/settings" {:scope :expressive
                                                           :values {:devices {:bad {:enabled? "false"}}}})))))
        (is (= stored (get-in @(:state runtime) [:model :settings :expressive])))
        (doseq [id ["stage/a" "stage/b"]]
          (is (= 200 (:status (app (request "/api/settings" {:scope :expressive :device-id id :values {:enabled? false}}))))))
        (let [policies (get-in @(:state runtime) [:model :settings :expressive :devices])]
          (is (= {:enabled? false} (get policies :stage/a) (get policies :stage/b)))
          (is (= (:devices stored) (dissoc policies :stage/a :stage/b))))
        (let [save (fn [values]
                     (app (transit-request "/api/settings"
                            {:scope "expressive" :device-id "stage/a" :values values} true)))
              values {"cues" {"stage/ember" {"params" {"light/level" {"axis" "lift" "range" [0.2 0.6]}}}}}]
          (is (= 200 (:status (save values))))
          (is (= {:axis :lift :range [0.2 0.6]}
                 (get-in @(:state runtime) [:model :settings :expressive :devices :stage/a
                                            :cues :stage/ember :params :light/level])))
          (is (= 422 (:status (save (assoc-in values ["cues" "stage/ember" "params" "light/level" "range"] [0.2 "0.6"])))))))
      (finally (show/stop! runtime)))))

(deftest invalid-imported-policy-is-rejected-before-restoring-state
  (let [valid (files/freeze (assoc-in (demo/model) [:settings :expressive] config))
        invalid (assoc-in valid [:model :settings :expressive :devices "push-main" :disabled-axes] #{:x})
        data (try (files/thaw (demo/model) invalid) nil
                  (catch clojure.lang.ExceptionInfo error (ex-data error)))]
    (is (= :invalid-show (:persistence/error data)))
    (is (= [:settings :expressive :devices "push-main" :disabled-axes]
           (get-in data [:errors 0 :path])))))

(deftest connected-profile-preview-uses-captured-defaults-and-axes
  (let [show (demo/model)
        profile {:id :seaboard-m :axes #{:pressure :slide :lift}
                 :defaults {:param-mappings {:level :lift}
                            :cue-mappings {:ember {:level {:axis :slide :inverted? true}}}}}
        preview (expressive/preview show {:device-id "roli" :cue-id :ember :device-kind :push-3} profile)]
    (is (= :connected (:profile-source preview)))
    (is (= :seaboard-m (:device-kind preview)))
    (is (= #{:pressure :slide :lift} (set (keys (:axes preview)))))
    (is (= :slide (get-in preview [:mappings 0 :axis])))
    (is (= 1.0 (get-in preview [:samples 0 :values :level])))
    (is (= 0.0 (get-in preview [:samples 4 :values :level])))
    (let [draft (expressive/preview show {:device-id "roli" :cue-id :ember
                                         :policy {:params {:level nil}}} profile)]
      (is (empty? (:mappings draft))))))

(deftest settings-and-connected-preview-drive-the-same-real-device-instance
  (let [runtime (show/create-runtime {:workspace-options nil})
        receive (atom nil)
        dispatch! (fn [type payload]
                    (let [receipt (show/submit! runtime type payload)]
                      (show/tick! runtime 0) @receipt))
        device (seaboard/connect!
                {:session-id "roli-session" :mapping-id "roli/policy"
                 :zone {:manager-channel 0 :member-channels [1 2]} :cue-id :ember
                 :param-mappings {:level :lift}
                 :model! #(get @(:state runtime) :model) :now-ms! (constantly 0)
                 :dispatch! #(dispatch! :command %)
                 :midi {:open! #(do (reset! receive %) :capture)
                        :close! (fn [_]) :send! (fn [_ _] (throw (ex-info "Unexpected hardware output" {})))}})]
    (try
      (swap! (:devices runtime) assoc "roli-session" device)
      (let [app (studio/handler runtime)
            payload {:device-id :roli/policy :cue-id :ember :device-kind :push-3}
            preview (fn [payload]
                      (let [response (app (assoc-in (request "/api/expressive/preview" payload)
                                                    [:headers "accept"] "application/transit+json"))
                            headless (show/expressive-preview runtime payload)]
                        (is (= 200 (:status response)))
                        (is (= headless (transit/decode (:body response))))
                        headless))
            configured (preview payload)]
        (is (= :connected (:profile-source configured)))
        (is (= :seaboard-m (:device-kind configured)))
        (is (= #{:strike :pressure :glide :slide :lift} (set (keys (:axes configured)))))
        (is (= :lift (get-in configured [:mappings 0 :axis])))
        (is (empty? (:mappings (preview (assoc payload :policy {:params {:level nil}})))))
        (let [policy {:cues {:ember {:params {:level {:axis :lift :curve :ease-in :range [0.2 0.6]}}}}}
              expected (show/expressive-preview runtime (assoc payload :policy policy))
              studio-policy (web/json-data policy)
              submit (fn [policy studio-form?]
                       (app (transit-request "/api/expressive/preview" (assoc payload :policy policy) studio-form?)))]
          (doseq [[body studio-form?] [[studio-policy true] [policy false]]
                  :let [response (submit body studio-form?)]]
            (is (= 200 (:status response)))
            (is (= expected (transit/decode (:body response)))))
          (is (= :connected (:profile-source expected)))
          (is (= [0.2 0.6] (get-in expected [:mappings 0 :range])))
          (is (= 400 (:status (submit (assoc-in studio-policy ["cues" "ember" "params" "level" "range"] [0.2 "0.6"]) true))))
          (let [ambiguous (submit (assoc-in studio-policy ["cues" "ember" "params" "level" :axis] :slide) true)]
            (is (= 400 (:status ambiguous)))
            (is (= {:key :axis} (:details (transit/decode (:body ambiguous)))))))
        (is (= configured (show/expressive-preview runtime payload)))
        (is (= :accepted (:status (dispatch! :settings {:scope :expressive
                                                       :values {:devices {"roli/policy" {:params {:level :slide}}}}}))))
        (@receive [0x91 60 127])
        (let [id (get-in (session/snapshot device) [:local :selected-instance])]
          (@receive [0xb1 74 127])
          (is (= (get-in (preview payload) [:samples 4 :values :level])
                 (get-in @(:state runtime) [:model :instances id :params :level])))
          (is (= 1.0 (get-in @(:state runtime) [:model :instances id :params :level])))
          (dispatch! :settings {:scope :expressive :values {:devices {"roli/policy" {:enabled? false}}}})
          (@receive [0xb1 74 0])
          (is (= 1.0 (get-in @(:state runtime) [:model :instances id :params :level])))
          (is (empty? (:mappings (preview payload))))
          (@receive [0x81 60 0])
          (is (= :releasing (get-in @(:state runtime) [:model :instances id :phase])))))
      (finally (session/close! device) (reset! (:devices runtime) {}) (show/stop! runtime)))))

(deftest every-demo-cue-gets-expression-or-an-explicit-opt-out
  ;; #1431: on Push 3 (all four axes) and Push 2 (strike and pressure), every
  ;; demo cue maps at least one parameter, or its policy turns expression off.
  (let [model (demo/model)
        opted-out (assoc-in model [:settings :expressive :devices "push-main" :cues :flash] {:enabled? false})]
    (doseq [[kind axes] [[:push-3 nil] [:mpe [:strike :pressure]]]
            cue-id (keys (get-in model [:registry :cues]))
            :let [request (cond-> {:device-id "push-main" :cue-id cue-id :device-kind kind} axes (assoc :axes axes))
                  plan (expressive/preview model request)]]
      (is (or (seq (:mappings plan)) (false? (get-in plan [:policy :enabled?])))
          (str kind " " cue-id " has no expression: " (pr-str (select-keys plan [:schemas :diagnostics])))))
    (let [plan (expressive/preview opted-out {:device-id "push-main" :cue-id :flash :device-kind :push-3})]
      (is (empty? (:mappings plan)))
      (is (false? (get-in plan [:policy :enabled?])) "the opt-out is explicit"))
    (let [{:keys [mappings]} (expressive/preview model {:device-id "push-main" :cue-id :sweep :device-kind :push-3})]
      (is (= [[:width :pressure :fallback]] (mapv (juxt :param :axis :origin) mappings))
          "a cue without a conventional name falls back to its numeric parameter"))))

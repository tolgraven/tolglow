(ns tolglow.studio.lighting-scenes-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [tolglow.studio.events-test :as events-test]
            [tolglow.studio.lighting-scenes :as scene]))

(def fixtures [{:id :front/wash :groups [:rig/washes]} {:id :rear/wash :groups [:rig/washes]}
               {:id "warn" :groups [:rig/washes]} {:id :stage/fog :groups [:rig/washes]}])

(def ids [:front/wash :rear/wash "warn"])

(def identity-key {:epoch 3 :show-id :club :runtime-id "test-runtime"})

(def db {:connection {:connected? true}
         :lighting-scene-ui {:identity identity-key :selected "group:rig/washes"}
         :server-projection {:view (assoc identity-key :rig {:fixtures fixtures}
                                          :lighting-scenes {:eligible-fixture-ids ids :groups []})}})

(defn body [db op]
  (dissoc (get-in (scene/request db op) [:studio/http :body]) :command-id))

(deftest groups-use-authoritative-emitter-membership-and-full-typed-ids
  (let [eligible (scene/eligible-fixtures fixtures ids)
        chosen (scene/selection (:lighting-scene-ui db) (scene/choices eligible [] nil) [])]
    (is (= ids (mapv :id eligible)))
    (is (= [:rig/washes ids] ((juxt :id :ids) chosen)))
    (is (= {:op :apply :group-id :rig/washes :fixture-ids ids :target 0.5 :expected-epoch 3 :runtime-id "test-runtime"}
           (body db :apply)))))

(deftest live-scenes-vary-release-and-disallow-overlapping-groups
  (let [active {:group-id :rig/washes :fixture-ids ids :target 0.25 :actual 0.19 :status :limited}
        live (assoc-in db [:server-projection :view :lighting-scenes :groups] [active])]
    (is (not (contains? (body live :vary) :target)) "Vary preserves the current target and its variable binding")
    (is (= 0.5 (:target (body (assoc-in live [:lighting-scene-ui :percent "group:rig/washes"] 50) :vary))))
    (is (string? (get-in (scene/request live :vary) [:studio/http :body :command-id])))
    (let [bound (-> live (assoc-in [:server-projection :view :lighting-scenes :groups 0 :target-var] [:audio/energy])
                    (assoc-in [:lighting-scene-ui :percent "group:rig/washes"] 50))]
      (is (not (contains? (body bound :vary) :target)))
      (is (= 0.5 (:target (body bound :apply)))))
    (is (= {:op :release :group-id :rig/washes :expected-epoch 3 :runtime-id "test-runtime"}
           (body live :release)))
    (is (nil? (scene/request (assoc-in live [:lighting-scene-ui :selected] "group:studio/all-lights") :apply)))
    (is (nil? (scene/request db :vary)))
    (is (nil? (scene/request (assoc-in live [:connection :connected?] false) :release)))))

(deftest new-scene-selection-requires-real-fixtures-and-a-name
  (let [custom (update db :lighting-scene-ui merge {:selected "custom" :name "Back wall" :picked [:rear/wash]})]
    (is (= {:op :apply :group-id :studio.scene/back-wall :fixture-ids [:rear/wash]
            :expected-epoch 3 :runtime-id "test-runtime" :target 0.5}
           (body custom :apply)))
    (is (nil? (scene/request (assoc-in custom [:lighting-scene-ui :name] " ") :apply)))
    (is (nil? (scene/request (assoc-in custom [:lighting-scene-ui :picked] [:no/light]) :apply)))
    (is (nil? (scene/request (:db (scene/request custom :apply)) :apply)))
    (testing "replacement shows discard prior fixture selections"
      (let [next-show (assoc-in custom [:server-projection :view :epoch] 4)]
        (is (= :studio/all-lights (get-in (scene/request next-show :apply) [:studio/http :body :group-id])))))))

(deftest match-reference-remains-typed-and-release-only-stops-the-group
  (let [with-mode (assoc-in db [:lighting-scene-ui :brightness-reference "group:rig/washes"] :global)]
    (is (= :global (:brightness-reference (body with-mode :apply))))
    (let [active (assoc-in with-mode [:server-projection :view :lighting-scenes :groups]
                           [{:group-id :rig/washes :fixture-ids ids :target 0.5 :brightness-reference :global}])]
      (is (= :release (:op (body active :release))))
      (is (not (contains? (body active :release) :brightness-reference))))))

(deftest applying-or-varying-an-active-role-uses-the-current-declaration
  (let [live (-> db
                 (assoc-in [:lighting-scene-ui :selected] "group:front.wash")
                 (update-in [:server-projection :view :lighting-scenes] merge
                            {:groups [{:group-id :front.wash :fixture-ids [:front/wash] :target 0.25}]
                             :role-fixture-ids {:front.wash [:rear/wash]}}))
        payload {:group-id :front.wash :expected-epoch 3 :runtime-id "test-runtime"}]
    (is (= (assoc payload :op :apply :target 0.25) (body live :apply)))
    (is (= (assoc payload :op :vary) (body live :vary)))
    (testing "a conflicting captured scene prevents retargeting onto its fixtures"
      (let [occupied (update-in live [:server-projection :view :lighting-scenes :groups] conj
                                {:group-id :fixed :fixture-ids [:rear/wash] :target 0.5})]
        (is (nil? (scene/request occupied :apply)))
        (is (nil? (scene/request occupied :vary)))
        (is (= (assoc payload :op :release) (body occupied :release)))))))

(deftest losing-a-selected-role-does-not-choose-all-lights
  (let [selected (-> db
                     (assoc-in [:lighting-scene-ui :selected] "group:front.wash")
                     (assoc-in [:server-projection :view :lighting-scenes :role-fixture-ids]
                               {:front.wash [:front/wash]}))
        removed (update-in selected [:server-projection :view :lighting-scenes :role-fixture-ids]
                           dissoc :front.wash)]
    (is (= :front.wash (:group-id (body selected :apply))))
    (is (nil? (scene/request removed :apply)))
    (is (= :studio/all-lights
           (:group-id (body (assoc-in removed [:lighting-scene-ui :selected] "group:studio/all-lights") :apply))))))

(deftest removing-an-active-role-leaves-only-release-until-a-new-group-is-chosen
  (let [active (-> db
                   (assoc-in [:lighting-scene-ui :selected] "group:front.wash")
                   (assoc-in [:server-projection :view :lighting-scenes :groups]
                             [{:group-id :front.wash :fixture-ids [:front/wash] :target 0.25 :role? true}]))
        explicit (assoc-in active [:server-projection :view :lighting-scenes :groups 0 :role?] nil)]
    (is (nil? (scene/request active :apply)))
    (is (nil? (scene/request active :vary)))
    (is (= {:group-id :front.wash :op :release :expected-epoch 3 :runtime-id "test-runtime"}
           (body active :release)))
    (is (= [:front/wash] (:fixture-ids (body explicit :apply)))
        "a role-shaped name can still belong to an ordinary saved scene")))

(deftest queued-scene-actions-still-belong-to-the-rendered-group
  (let [roles {:front.wash [:front/wash] :back.wash [:rear/wash]}
        selected (-> db
                     (assoc-in [:lighting-scene-ui :selected] "group:front.wash")
                     (assoc-in [:server-projection :view :lighting-scenes :role-fixture-ids] roles))
        chosen (scene/selection (:lighting-scene-ui selected)
                                (scene/choices (scene/eligible-fixtures fixtures ids) [] roles) [])
        event [::scene/send :apply (@#'scene/action-selection identity-key chosen)]
        submit #(get-in (events-test/transition % event) [:studio/http :body :group-id])]
    (is (= :front.wash (submit selected)))
    (is (nil? (submit (assoc-in selected [:lighting-scene-ui :selected] "group:back.wash"))))
    (is (nil? (submit (update-in selected [:server-projection :view :lighting-scenes :role-fixture-ids]
                                 dissoc :front.wash))))
    (is (nil? (submit (assoc-in selected [:server-projection :view :lighting-scenes :role-fixture-ids :front.wash]
                               [:rear/wash]))))
    (is (nil? (submit (assoc-in selected [:server-projection :view :epoch] 4))))))

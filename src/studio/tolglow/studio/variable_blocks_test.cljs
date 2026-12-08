(ns tolglow.studio.variable-blocks-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [tolglow.studio.events-test :refer [transition]]
            [tolglow.studio.variable-blocks :as blocks]))

(def ^:private density [:variables :weather :density])

(def ^:private wind [:variables :weather :wind])

(def ^:private chain {:stages [{:block :qa/water} {:block :qa/pulse}]})

(defn- db-with [bindings]
  {:connection {:connected? true}
   :server-projection {:view {:runtime-id "r" :show-id "s" :epoch 1 :revision 4
                              :settings {:variable-blocks {:bindings bindings}}}}})

(defn- form [db] (:tolglow.studio.variable-blocks/ui db))

(deftest a-chain-row-names-its-stages
  (is (= ["Through water" "pulse"]
         (blocks/stage-names {:qa/water {:name "Through water"}} (:stages chain))))
  (is (= [] (blocks/stage-names nil [])))
  (is (= "compose/variable/weather__density" (blocks/row-id density)))
  (testing "different variables never share a row"
    (is (= 3 (count (distinct (map blocks/row-id [[:variables (keyword "a b") :c] [:variables :a (keyword "b c")]
                                                   [:variables :a-b :c]])))))))

(deftest the-editor-sits-in-the-row-of-the-chain-it-edits
  (let [db (db-with {density chain})]
    (testing "Add chain opens the finder's row and looks for sources"
      (let [opened (transition db [::blocks/toggle])]
        (is (:open? (form (:db opened))))
        (is (= [[:dispatch [::blocks/search]] [:dispatch [:row/pin blocks/new-row true]]] (take 2 (:fx opened))))
        (is (nil? (:fx (transition (:db opened) [::blocks/toggle]))))))
    (testing "editing a saved chain loads it; its row opens for the editor (row/hold, in the view)"
      (let [chosen (transition db [::blocks/choose density nil])]
        (is (= density (:path (form (:db chosen)))))
        (is (= (:stages chain) (:stages (form (:db chosen)))))))
    (testing "a variable without a chain stays in the finder's row"
      (let [chosen (transition db [::blocks/choose wind :number])]
        (is (= wind (:path (form (:db chosen)))))
        (is (nil? (:dispatch chosen)))))
    (testing "a first save closes the finder and keeps the chain in the editor"
      (let [finding (:db (transition (:db (transition db [::blocks/toggle])) [::blocks/choose wind :number]))
            sent (transition finding [::blocks/submit :put])
            token (:pending (form (:db sent)))
            owner (:owner (form (:db sent)))
            done (transition (:db sent) [::blocks/submitted owner token {:stages []} {:status :accepted :revision 5}])]
        (is (= "/api/variable-block" (get-in sent [:studio/http :path])))
        (is (false? (:open? (form (:db done)))))
        (is (= "Variable chain saved." (:notice (form (:db done)))))
        (is (= wind (:path (form (:db done)))) "the editor stays loaded, and moves to the chain's own row")))
    (testing "saving a chain that already has a row leaves the finder as it is"
      (let [editing (:db (transition (:db (transition db [::blocks/toggle])) [::blocks/choose density nil]))
            sent (transition editing [::blocks/submit :put])
            done (transition (:db sent) [::blocks/submitted (:owner (form (:db sent))) (:pending (form (:db sent)))
                                         chain {:status :accepted :revision 5}])]
        (is (:open? (form (:db done))))))
    (testing "removing a chain clears the editor"
      (let [editing (:db (transition db [::blocks/choose density nil]))
            sent (transition editing [::blocks/submit :remove])
            done (transition (:db sent) [::blocks/submitted (:owner (form (:db sent))) (:pending (form (:db sent)))
                                         nil {:status :accepted :revision 5}])]
        (is (nil? (:path (form (:db done)))))
        (is (= "Variable chain removed." (:notice (form (:db done)))))
        (is (nil? (:dispatch done)))))
    (testing "a refused change keeps the editor and says why"
      (let [editing (:db (transition db [::blocks/choose density nil]))
            sent (transition editing [::blocks/submit :put])
            done (transition (:db sent) [::blocks/submitted (:owner (form (:db sent))) (:pending (form (:db sent)))
                                         chain {:status :rejected :message "Stale."}])]
        (is (= "Stale." (:error (form (:db done)))))
        (is (= density (:path (form (:db done)))))))))

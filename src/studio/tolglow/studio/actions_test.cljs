(ns tolglow.studio.actions-test
  (:require [cljs.test :refer [deftest is testing]]
            [tolglow.studio.actions :as actions]
            [tolglow.studio.page-routes :as pages]))

(def compiled (actions/compile-bindings actions/default-bindings))

(defn- press
  "Feed steps [step ms] through the resolver; return the fired action ids."
  [steps]
  (:fired (reduce (fn [{:keys [state] :as acc} [step at]]
                    (let [{:keys [state action]} (actions/resolve-key compiled state step at)]
                      (cond-> (assoc acc :state state) action (update :fired conj action))))
                  {:state nil :fired []} steps)))

(deftest every-binding-names-a-registered-action
  (doseq [[binding id] actions/default-bindings]
    (is (actions/by-id id) (str binding " -> " id))))

(deftest action-ids-are-unique
  (is (= (count actions/actions) (count actions/by-id))))

(deftest key-steps
  (testing "letters ignore Shift, so B and b both mean blackout as before"
    (is (= "b" (actions/key-step {:key "B" :shift? true})))
    (is (= "b" (actions/key-step {:key "b"}))))
  (testing "Cmd and Ctrl are both mod"
    (is (= "mod+k" (actions/key-step {:key "k" :meta? true})))
    (is (= "mod+shift+k" (actions/key-step {:key "K" :ctrl? true :shift? true})))
    (is (= "mod+`" (actions/key-step {:key "`" :ctrl? true}))))
  (testing "printable characters imply Shift, named keys keep it"
    (is (= "?" (actions/key-step {:key "?" :shift? true})))
    (is (= "shift+enter" (actions/key-step {:key "Enter" :shift? true})))
    (is (= "space" (actions/key-step {:key " "})))
    (is (= "space" (actions/key-step {:key " " :shift? true})) "Shift+Space still toggles transport")
    (is (= "shift" (actions/key-step {:key "Shift" :shift? true}))))
  (testing "Option and AltGr that type a character are part of it"
    (is (= "@" (actions/key-step {:key "@" :alt? true})))
    (is (= "@" (actions/key-step {:key "@" :alt? true :ctrl? true})))
    (is (= "alt+enter" (actions/key-step {:key "Enter" :alt? true}))))
  (testing "lone modifier presses are no step"
    (is (nil? (actions/key-step {:key "Control" :ctrl? true})))
    (is (nil? (actions/key-step {:key "Meta" :meta? true})))))

(deftest resolver
  (testing "single keys fire at once, as the old shortcuts did"
    (is (= [:show/blackout-toggle] (press [["b" 0]])))
    (is (= [:show/transport-toggle] (press [["space" 0]])))
    (is (= [(keyword "view" (name (:route (first pages/navigation))))] (press [["1" 0]])))
    (is (= [:repl/toggle] (press [["mod+`" 0]])))
    (is (= [:palette/open] (press [["mod+k" 0]]))))
  (testing "Shift Shift opens the palette only within the timeout"
    (is (= [:palette/open] (press [["shift" 0] ["shift" 200]])))
    (is (= [] (press [["shift" 0] ["shift" (inc actions/sequence-timeout-ms)]]))))
  (testing "a key between the Shifts breaks the sequence and still fires itself"
    (is (= [:show/blackout-toggle] (press [["shift" 0] ["b" 50] ["shift" 100]]))))
  (testing "Shift then ? (Shift is how ? is typed) opens the shortcut list"
    (is (= [:palette/shortcuts] (press [["shift" 0] ["?" 30]]))))
  (testing "@ @ repeats the last action; a lone @ waits"
    (is (= [] (press [["@" 0]])))
    (is (= [:action/repeat-last] (press [["@" 0] ["@" 100]])))
    (is (= [:action/repeat-last] (press [["shift" 0] ["@" 20] ["shift" 80] ["@" 100]]))
        "re-pressing Shift to type the second @ keeps the sequence"))
  (testing "unbound keys fire nothing"
    (is (= [] (press [["z" 0] ["mod+z" 10]])))))

(deftest labels
  (is (= "⌘K" (actions/binding-label "mod+k" true)))
  (is (= "Ctrl+K" (actions/binding-label "mod+k" false)))
  (is (= "⇧ ⇧" (actions/binding-label "shift shift" true)))
  (is (= "Shift Shift" (actions/binding-label "shift shift" false)))
  (is (= "Space" (actions/binding-label "space" false)))
  (is (= ["mod+k" "shift shift"] (actions/bindings-for actions/default-bindings :palette/open))))

(deftest footer
  (is (= [["⌘K" "actions"] ["B" "blackout"] ["Space" "transport"]
          [(str "1–" (count pages/navigation)) "views"]]
         (actions/footer-hints actions/default-bindings true))))

(deftest search
  (testing "title prefix wins over keyword matches"
    (is (= :show/blackout-toggle (:id (first (actions/search "toggle bl" {:connected? true}))))))
  (testing "a title word starting with the query beats a mid-word match, even with the view boost"
    (is (= :view/rig (:id (first (actions/search "rig" {:view :perform}))))))
  (testing "keywords and fuzzy subsequences match"
    (is (some #{:show/blackout-toggle} (map :id (actions/search "dark" {}))))
    (is (some #{:repl/toggle} (map :id (actions/search "trepl" {})))))
  (testing "the current view's actions rank first and the current view itself last"
    (let [ids (map :id (actions/search "" {:view :perform}))]
      (is (= :perform/toggle-edit (first ids)))
      (is (= :view/perform (last ids)))))
  (testing "recent actions rank above the rest"
    (is (= :show/export (:id (first (actions/search "" {:recent [:show/export]}))))))
  (testing "shows unavailable actions, marked"
    (is (false? (:available? (first (actions/search "blackout" {:connected? false})))))
    (is (true? (:available? (first (actions/search "blackout" {:connected? true}))))))
  (testing "shortcut mode lists only bound actions"
    (let [ids (set (map :id (actions/search "" {:bound-only? true :bindings actions/default-bindings})))]
      (is (contains? ids :show/blackout-toggle))
      (is (not (contains? ids :show/export))))))

(deftest surfaces
  (is (actions/allowed? (actions/by-id :show/blackout-toggle) :palette))
  (is (not (actions/allowed? (actions/by-id :palette/open) :macro)))
  (is (not (actions/allowed? nil :palette))))

(deftest command-actions
  (testing "args merge over fields; the caller never supplies the op"
    (is (= {:op :blackout/set :value true} (actions/command-for (actions/by-id :show/blackout-set) {:value true})))
    (is (= {:op :transport/set :transport {:playing? false}} (actions/command-for (actions/by-id :show/pause) nil)))
    (is (= "Unknown argument op" (:error (actions/command-for (actions/by-id :show/pause) {:op :master/set})))))
  (testing "arguments are checked against :params"
    (is (= "Missing argument value" (:error (actions/command-for (actions/by-id :show/blackout-set) {}))))
    (is (= "Invalid value" (:error (actions/command-for (actions/by-id :show/master-set) {:value 2}))))
    (is (= "Invalid value" (:error (actions/command-for (actions/by-id :show/blackout-set) {:value "yes"}))))
    (is (= "Arguments must be an object" (:error (actions/command-for (actions/by-id :show/master-set) "0.5"))))
    (is (= "Not an owner-command action" (:error (actions/command-for (actions/by-id :show/blackout-toggle) {})))))
  (testing "the palette offers only command actions that need no arguments"
    (doseq [action actions/actions :when (and (:command action) (actions/allowed? action :palette))]
      (is (empty? (:required action)) (str (:id action)))
      (is (nil? (:error (actions/command-for action nil))) (str (:id action)))))
  (testing "Studio-only actions are not offered to the API"
    (is (not (actions/allowed? (actions/by-id :palette/open) :api)))
    (is (actions/allowed? (actions/by-id :show/master-set) :api)))
  (testing "catalog descriptions carry params for command actions only"
    (is (= {:value {:type "boolean"}} (:params (actions/describe (actions/by-id :show/blackout-set)))))
    (is (not (contains? (actions/describe (actions/by-id :repl/toggle)) :params)))))

(deftest macro-bindings-and-helpers
  (let [normal (actions/compile-bindings (actions/mode-bindings :normal))
        recording (actions/compile-bindings (actions/mode-bindings :recording))
        fire (fn [compiled steps]
               (:action (reduce (fn [{:keys [state]} [step at]] (actions/resolve-key compiled state step at))
                                {} steps)))]
    (testing "q <register> records, @ <register> runs, q alone stops while recording"
      (is (= [:action-macro/record {:register "a"}] (fire normal [["q" 0] ["a" 600]])))
      (is (= [:action-macro/run {:register "z"}] (fire normal [["@" 0] ["z" 900]])))
      (is (= :action-macro/stop (fire recording [["q" 0]])))
      (is (= :action/repeat-last (fire normal [["@" 0] ["@" 10]])) "@ @ still repeats")
      (is (nil? (fire normal [["q" 0] ["a" (inc actions/register-timeout-ms)]]))
          "a register prefix times out"))
    (testing "titles"
      (is (= "Toggle blackout, then Next view tab ×2"
             (actions/macro-title [{:id :show/blackout-toggle} {:id :tabs/next} {:id :tabs/next}])))
      (is (= "Empty macro" (actions/macro-title [])))
      (is (= "Gone action" (actions/macro-title [{:id :x/gone :title "Gone action"}]))))
    (testing "counts are bounded"
      (is (= 1 (count (actions/expand-steps [{:id :tabs/next}] 0))))
      (is (= 100 (count (actions/expand-steps [{:id :tabs/next}] 1000)))))
    (testing "a macro naming a show ID is saved with the show"
      (is (= :user (actions/macro-scope {:steps [{:id :show/blackout-toggle}]})))
      (is (= :show (actions/macro-scope {:steps [{:id :x/launch :args {:cue-id :wash}}]}))))))

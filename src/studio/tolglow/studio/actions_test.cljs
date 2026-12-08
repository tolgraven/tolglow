(ns tolglow.studio.actions-test
  (:require [cljs.test :refer [deftest is testing]]
            [cljs.reader]
            [clojure.string]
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
    (is (= [(keyword "view" (name (:route (first pages/navigation))))] (press [["mod+1" 0]])))
    (is (= [:repl/toggle] (press [["mod+`" 0]])))
    (is (= [:palette/open] (press [["mod+k" 0]]))))
  (testing "Shift Shift opens the palette only within the timeout"
    (is (= [:palette/open] (press [["shift" 0] ["shift" 200]])))
    (is (= [] (press [["shift" 0] ["shift" (inc actions/sequence-timeout-ms)]]))))
  (testing "a key between the Shifts breaks the sequence and still fires itself"
    (is (= [:show/blackout-toggle] (press [["shift" 0] ["b" 50] ["shift" 100]]))))
  (testing "Shift then ? (Shift is how ? is typed) opens the shortcut list"
    (is (= [:palette/shortcuts] (press [["shift" 0] ["?" 30]]))))
  (testing "/ focuses the view's filter"
    (is (= [:studio/filter] (press [["/" 0]]))))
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
          [(str "⌘1–" (count pages/navigation)) "views"]]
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
      (is (= :action-macro/z (fire normal [["@" 0] ["z" 900]])))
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

(deftest user-rebinding
  (testing "rebinding moves an action's keys and takes the key from its old action"
    (let [o (actions/rebind {} :show/blackout-toggle "space")
          bindings (actions/effective-bindings o)]
      (is (= ["space"] (actions/bindings-for bindings :show/blackout-toggle)))
      (is (= [] (actions/bindings-for bindings :show/transport-toggle)))
      (is (nil? (get bindings "b")))
      (is (actions/overridden? o :show/blackout-toggle))
      (testing "resetting restores the defaults and gives the taken key back"
        (let [reset (actions/reset-binding o :show/blackout-toggle)
              bindings (actions/effective-bindings reset)]
          (is (= ["b"] (actions/bindings-for bindings :show/blackout-toggle)))
          (is (not (actions/overridden? reset :show/blackout-toggle)))
          (is (= ["space"] (actions/bindings-for bindings :show/transport-toggle)))))
      (testing "an action whose key was taken shows as changed, and reset takes it back"
        (let [o (actions/rebind {} :show/transport-toggle "b")
              bindings (actions/effective-bindings (actions/reset-binding o :show/blackout-toggle))]
          (is (actions/overridden? o :show/blackout-toggle))
          (is (= :show/blackout-toggle (get bindings "b")))))
      (testing "moving off a taken key gives it back"
        (let [o (actions/rebind o :show/blackout-toggle "x")
              bindings (actions/effective-bindings o)]
          (is (= ["space"] (actions/bindings-for bindings :show/transport-toggle)))
          (is (= ["x"] (actions/bindings-for bindings :show/blackout-toggle)))))))
  (testing "rebinding to a fresh key and again drops the previous user key"
    (let [o (-> {} (actions/rebind :tabs/next "x") (actions/rebind :tabs/next "y"))]
      (is (= ["y"] (actions/bindings-for (actions/effective-bindings o) :tabs/next)))
      (is (not (contains? o "x")))))
  (testing "unbinding removes single keys; sequences (shift shift) stay"
    (is (= ["shift shift"] (actions/bindings-for (actions/effective-bindings (actions/unbind {} :palette/open)) :palette/open))))
  (testing "page keys and bare modifiers can't be bound"
    (is (actions/binding-problem "enter"))
    (is (actions/binding-problem "tab"))
    (is (actions/binding-problem "mod+shift"))
    (is (nil? (actions/binding-problem "mod+enter"))))
  (testing "the footer drops the view range once a view key moves"
    (let [moved (actions/effective-bindings (actions/rebind {} :view/perform "x"))]
      (is (not-any? #(= "views" (second %)) (actions/footer-hints moved true)))
      (is (some #(= "views" (second %)) (actions/footer-hints actions/default-bindings true)))))
  (testing "reserved keys, sequences and macros can't be bound"
    (is (actions/binding-problem "q"))
    (is (actions/binding-problem "@"))
    (is (actions/binding-problem "g 1"))
    (is (nil? (actions/binding-problem "mod+shift+p")))
    (is (not (actions/rebindable? (actions/by-id :action-macro/record))))
    (is (not (actions/rebindable? (actions/macro-action "a" {:steps [{:id :tabs/next :title "Next tab"}]}))))
    (is (actions/rebindable? (actions/by-id :show/blackout-toggle))))
  (testing "a rebound chord of a global action still works while typing"
    (is (actions/global-binding? "mod+p" :palette/open))
    (is (not (actions/global-binding? "shift shift" :palette/open)))
    (is (not (actions/global-binding? "mod+k" :show/blackout-toggle)))
    (is (actions/editor-binding? "mod+`" :repl/toggle)))
  (testing "mode bindings sit over the user's bindings"
    (let [base (actions/effective-bindings (actions/rebind {} :show/blackout-toggle "x"))]
      (is (= :show/blackout-toggle (get (actions/mode-bindings :normal base) "x")))
      (is (= :action-macro/stop (get (actions/mode-bindings :recording base) "q"))))))

(deftest surface-commands
  (testing "agents may play and pause, never master, blackout or holds"
    (is (= {:op :transport/set :transport {:playing? false}} (actions/surface-command :show/pause nil :agent)))
    (is (:error (actions/surface-command :show/blackout-set {:value true} :agent)))
    (is (:error (actions/surface-command "show/master-set" {:value 0.2} :agent)))
    (is (:error (actions/surface-command :show/clear-holds nil :agent))))
  (testing "the scheduler gets only what it can schedule"
    (is (= {:op :blackout/set :value true} (actions/surface-command "show/blackout-set" {:value true} :scheduler)))
    (is (:error (actions/surface-command :show/pause nil :scheduler))))
  (testing "Studio-only and unknown actions say why"
    (is (re-find #"only in Studio" (:error (actions/surface-command :palette/open nil :agent))))
    (is (re-find #"Unknown action" (:error (actions/surface-command :show/nope nil :agent))))))

(deftest preference-toasts-name-the-credited-change
  (is (= "Liked the agent's cue/launch at bar 12." (actions/preference-toast "Liked" {:bound {:op "cue/launch" :bar 12} :weight 1})))
  (is (= "Disliked the agent's auto/configure at bar 0 (no operator input in the last 4 bars, so it weighs 0)."
         (actions/preference-toast "Disliked" {:bound {:op :auto/configure :bar 0} :weight 0})))
  (is (= "Kept with no recent agent change to credit." (actions/preference-toast "Kept" {:weight 1.0})))
  (is (= [:preference/confirmed "Liked"] (:on-ack (actions/by-id :agent/like)))))

(deftest vim-counts
  (let [normal (actions/compile-bindings (actions/mode-bindings :normal))]
    (testing "1-9 start a count, 0 continues it, and it expires"
      (is (= 3 (:n (actions/count-digit normal nil "3" 0))))
      (is (nil? (actions/count-digit normal nil "0" 0)))
      (is (= 30 (:n (actions/count-digit normal {:n 3 :at 0} "0" 10))))
      (is (= 100 (:n (actions/count-digit normal {:n 99 :at 0} "9" 10))))
      (is (= 7 (:n (actions/count-digit normal {:n 3 :at 0} "7" (inc actions/register-timeout-ms))))))
    (testing "a digit the user bound stays a binding"
      (is (nil? (actions/count-digit (actions/compile-bindings {"3" :show/blackout-toggle}) nil "3" 0))))
    (testing "letters aren't counts; only macros and @@ take one"
      (is (nil? (actions/count-digit normal nil "b" 0)))
      (is (actions/count-applies? :action-macro/a))
      (is (actions/count-applies? :action/repeat-last))
      (is (not (actions/count-applies? :show/blackout-toggle))))
    (testing "an abandoned prefix stops being held after its timeout"
      (is (= ["q"] (actions/held-prefix {:pending ["q"] :at 0} actions/register-timeout-ms)))
      (is (nil? (actions/held-prefix {:pending ["q"] :at 0} (inc actions/register-timeout-ms))))
      (is (nil? (actions/held-prefix {:pending ["shift"] :at 0} (inc actions/sequence-timeout-ms)))))))

(deftest vim-style-modes
  (let [base (actions/effective-bindings nil)]
    (testing "off: today's keys"
      (is (= base (actions/vim-bindings nil base))))
    (testing "Control keeps every key and adds Escape for Normal"
      (let [control (actions/vim-bindings :vim/control base)]
        (is (= :show/blackout-toggle (get control "b")))
        (is (= :vim/normal (get control "escape")))))
    (testing "Normal never plays the show; i goes to Control"
      (let [normal (actions/vim-bindings :vim/normal base)]
        (is (nil? (get normal "b")))
        (is (nil? (get normal "space")))
        (is (= :palette/open (get normal "mod+k")))
        (is (= :view/rig (get normal "mod+3")))
        (is (= :vim/control (get normal "i")))))
    (testing "owner commands count as playing the show"
      (is (actions/control-action? :show/master-set))
      (is (not (actions/control-action? :view/rig))))
    (testing "mode actions only with vim-style keys on"
      (is (not (actions/available? (actions/by-id :vim/normal) {})))
      (is (actions/available? (actions/by-id :vim/normal) {:vim? true})))))

(deftest every-action-has-a-leader-map
  ;; #1424: CI fails when an action a key can run has no mnemonic map.
  (let [mapped (set (concat (vals actions/leader-maps) (mapcat vals (vals actions/local-leader-maps))))]
    (doseq [action actions/actions :when (actions/leader-mappable? action)]
      (is (contains? mapped (:id action)) (str (:id action) " has no Leader or LocalLeader map"))))
  (testing "maps name real actions, and no map is a prefix of another"
    (doseq [table (cons actions/leader-maps (vals actions/local-leader-maps))
            [steps id] table]
      (is (actions/by-id id) (str steps " names " id))
      (is (not-any? #(and (not= % steps) (clojure.string/starts-with? % (str steps " "))) (keys table))
          (str steps " is a prefix"))))
  (testing "a key bound alone to Leader is dropped, an unbound action loses its maps, hints prefer direct keys"
    (let [base (actions/effective-bindings {"\\" :show/export "b" nil})
          control (actions/vim-bindings :vim/control base :perform)]
      (is (nil? (get control "\\")))
      (is (= :view/rig (get control "\\ g r")))
      (is (nil? (get control "\\ s b")) "Toggle blackout was unbound")
      (is (= "mod+k" (first (actions/bindings-for control :palette/open))))
      (is (= :agent/like (get (actions/vim-bindings :vim/normal base :rig) "\\ a l")) "Agent maps work in Normal")))
  (testing "Leader maps are in both modes, LocalLeader only in its view"
    (let [base (actions/effective-bindings nil)
          control (actions/vim-bindings :vim/control base :perform)
          normal (actions/vim-bindings :vim/normal base :rig)]
      (is (= :view/rig (get control "\\ g r")))
      (is (= :perform/toggle-edit (get control ", e")))
      (is (nil? (get normal ", e")))
      (is (= :view/rig (get normal "\\ g r")))
      (is (nil? (get normal "\\ s b")) "Normal still never plays the show")
      (is (= :show/blackout-toggle (get control "\\ s b")))
      (is (= :palette/open (get normal "\\ \\")))))
  (testing "the resolver walks a Leader sequence"
    (let [compiled (actions/compile-bindings (actions/vim-bindings :vim/normal (actions/effective-bindings nil) :rig))
          s1 (actions/resolve-key compiled nil "\\" 0)
          s2 (actions/resolve-key compiled (:state s1) "g" 10)
          s3 (actions/resolve-key compiled (:state s2) "c" 20)]
      (is (nil? (:action s1)))
      (is (= :view/compose (:action s3))))))


(deftest counted-cue-launches
  (testing "cues become palette actions that take a count (#1423)"
    (let [action (actions/cue-action {:id "strobe-1" :name "Strobe"})]
      (is (= :cue-launch/strobe-1 (:id action)))
      (is (= "Launch Strobe" (:title action)))
      (is (= [:actions/cue-run "strobe-1"] (:run action)))
      (is (actions/count-applies? (:id action)))
      (is (= :show (actions/macro-scope {:steps [{:id (:id action)}]})))
      (is (= :cue-launch/strobe-1 (:id (first (actions/search "strobe" {:connected? true :extra [action]}))))))
    (testing "namespaced IDs still print as readable keywords"
      (let [id (:id (actions/cue-action {:id :page/a}))]
        (is (= :cue-launch/page_a id))
        (is (= id (cljs.reader/read-string (pr-str id))))
        (is (= "Launch page/a" (:title (actions/cue-action {:id :page/a}))))))
    (testing "a cue launch plays the show (vim Normal guard)"
      (is (actions/control-action? :cue-launch/strobe-1))))
  (testing "a ms-timed cue runs for its length in beats; the scheduler takes no :duration-ms"
    (is (= {:mode "one-shot" :duration {:beats 6}} (actions/counted-launch {:duration-ms 3000} 120)))
    (is (= {:mode "one-shot" :duration {:bars 2}} (actions/counted-launch {:duration {:bars 2} :duration-ms 9} 120)))
    (is (= {:mode "one-shot"} (actions/counted-launch {} 120))))
  (testing "runs are spaced by the cue's length rounded up to whole bars"
    (let [meter {:beats-per-bar 4}]
      (is (= 2 (actions/repeat-bars {:duration {:bars 2}} meter 120)))
      (is (= 2 (actions/repeat-bars {:duration {:beats 6}} meter 120)))
      (is (= 1 (actions/repeat-bars {:duration {:beats 4}} meter 120)))
      (is (= 4 (actions/repeat-bars {:duration {:phrases 1}} meter 120)))
      ;; 3 s at 120 bpm = 6 beats = 2 bars; no length at all = one bar.
      (is (= 2 (actions/repeat-bars {:duration-ms 3000} meter 120)))
      (is (= 1 (actions/repeat-bars {} meter 120)))
      (is (= 1 (actions/repeat-bars {:duration {:beats 3}} {:beats-per-bar 3} 120)))))
  (testing "a 2-bar chase times 3 fills 6 bars from its first bar line"
    (is (= [{:op :cue/launch :cue-id "c" :launch {:mode "one-shot"} :at {:beat 24}}
            {:op :cue/launch :cue-id "c" :launch {:mode "one-shot"} :at {:beat 32}}]
           (actions/counted-launch-events "c" {:mode "one-shot"} 16 3 2 4))))
  (testing "a palette query may start with a count"
    (is (= [3 "strobe"] (actions/query-count "3 strobe")))
    (is (= [64 "x"] (actions/query-count "200 x")))
    (is (= [nil "strobe 3"] (actions/query-count "strobe 3")))
    (is (= [nil "3"] (actions/query-count "3")))))

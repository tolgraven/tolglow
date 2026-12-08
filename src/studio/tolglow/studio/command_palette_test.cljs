(ns tolglow.studio.command-palette-test
  "Action invocation, @ @ and vim-style action macros (#1326) through the
  registered events, without running their effects."
  (:require [tolglow.studio.test-reactive :as reactive]
            [cljs.reader]
            [cljs.test :refer-macros [deftest is testing]]
            [re-frame.core :as rf]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.actions]
            [tolglow.studio.command-palette :as palette]
            [tolglow.studio.events]
            [tolglow.studio.repl]))

(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(def ^:private connected {:show {:epoch 1 :runtime-id "rt"} :session "tab" :ui {:view :perform}})

(defn- dispatched [effects]
  (concat (keep (fn [[k v]] (when (= :dispatch k) v)) (:fx effects))
          (when-let [d (:dispatch effects)] [d])))

(deftest invoke-runs-the-action-event-and-remembers-it
  (let [effects (transition connected [:actions/invoke :show/blackout-toggle :keyboard])]
    (is (= [[:studio/blackout-toggle]] (dispatched effects)))
    (is (= {:id :show/blackout-toggle :surface :keyboard :args nil} (get-in effects [:db :actions :last])))
    (testing "macros survive storage: namespaced step ids round-trip through EDN"
      (let [macros {:a {:steps [{:id :show/blackout-toggle :title "Toggle blackout"}] :title "x"}}]
        (is (= macros (cljs.reader/read-string (pr-str macros))))))
    (is (= [:show/blackout-toggle] (get-in effects [:db :actions :recent]))))
  (testing "an action of another view switches there first"
    (is (= [[:studio/set-view :perform] [:studio/toggle-edit]]
           (dispatched (transition (assoc-in connected [:ui :view] :rig) [:actions/invoke :perform/toggle-edit :palette])))))
  (testing "an owner-command action sends its command"
    (let [effects (transition connected [:actions/invoke :show/pause :palette])
          [_ {:keys [op fields]}] (first (:fx effects))]
      (is (= "transport/set" op))
      (is (= {:transport {:playing? false}} fields))))
  (testing "an action needing arguments is refused, visibly, where none can be given"
    (is (= :studio/failure (first (first (dispatched (transition connected [:actions/invoke :show/blackout-set :midi]))))))))

(deftest a-recording-collects-invocations-and-saves-a-macro
  (let [recording (:db (transition connected [:action-macro/record {:register "a"}]))
        after-blackout (:db (transition recording [:actions/invoke :show/blackout-toggle :keyboard]))
        after-tab (:db (transition after-blackout [:actions/invoke :tabs/next :palette]))
        ;; Opening the palette is how you reach an action, not a step.
        after-palette (:db (transition after-tab [:actions/invoke :palette/open :keyboard]))
        stopped (transition after-palette [:action-macro/stop])
        macro (get-in stopped [:db :actions :macros :a])]
    (is (= {:register "a" :steps []} (get-in recording [:actions :recording])))
    (is (= [:show/blackout-toggle :tabs/next] (mapv :id (:steps macro))))
    (is (nil? (get-in stopped [:db :actions :recording])))
    (is (= :normal (:actions/key-mode stopped)))
    (is (some #(= :action-macro/store (first %)) (:fx stopped)) "a per-user macro is stored in this browser")
    (testing "it appears in the palette, titled from its steps"
      (reset! rf-db/app-db (:db (transition (:db stopped) [:palette/open])))
      (is (some #(= "Toggle blackout, then Next view tab" (:title %))
                (reactive/sub [:tolglow.studio.command-palette/results]))))
    (testing "@a runs the steps in order, each after the previous one finished"
      (let [run (transition (:db stopped) [:action-macro/run {:register "a" :count 2}])
            [_ run-id steps index] (:dispatch run)]
        (is (= 4 (count steps)) "a count repeats the steps")
        (is (= 0 index))
        (let [step (transition (:db run) [:action-macro/step run-id steps 0])
              [_ id surface _ then] (:dispatch step)]
          (is (= [:show/blackout-toggle :macro] [id surface]))
          (is (= [:action-macro/step run-id steps 1] then))
          (let [invoked (transition (:db run) (:dispatch step))]
            (is (= [[:studio/blackout-toggle then]] (dispatched invoked))
                "a toggle continues with the next step once its command is acknowledged")
            (is (= [[:view-tabs/step 1 true] [:action-macro/step run-id steps 9]]
                   (dispatched (transition (:db run) [:actions/invoke :tabs/next :macro nil [:action-macro/step run-id steps 9]])))
                "a client-only action is followed at once by the next step")
            (is (= (get-in run [:db :actions :last]) (get-in invoked [:db :actions :last]))
                "steps don't replace @@'s last action")))
        (is (= {:id :action-macro/a :surface :keyboard} (get-in run [:db :actions :last])) "@@ after @a repeats @a")
        (is (nil? (get-in (transition (:db run) [:action-macro/step run-id steps 4]) [:db :actions :running]))
            "the run ends after the last step")
        (is (nil? (transition (:db run) [:action-macro/step "stale" steps 0])) "a superseded run does nothing")))
    (testing "rename and delete"
      (let [renamed (:db (transition (:db stopped) [:action-macro/rename "a" "  Strobe drop  "]))]
        (is (= "Strobe drop" (get-in renamed [:actions :macros :a :title])))
        (is (nil? (get-in (transition renamed [:action-macro/delete "a"]) [:db :actions :macros :a])))))))

(deftest recording-edge-cases
  (testing "stopping an empty recording saves nothing"
    (let [stopped (transition (:db (transition connected [:action-macro/record {:register "b"}])) [:action-macro/stop])]
      (is (nil? (get-in stopped [:db :actions :macros :b])))))
  (testing "the palette's Record picks the first empty register"
    (is (= "b" (get-in (transition (assoc-in connected [:actions :macros :a] {:steps [{:id :tabs/next}]})
                                   [:action-macro/record {}])
                       [:db :actions :recording :register]))))
  (testing "a macro is not recorded into itself, but another macro run is a step"
    (let [db (-> connected
                 (assoc-in [:actions :macros] {:a {:steps [{:id :tabs/next}]} :b {:steps [{:id :tabs/previous}]}})
                 (assoc-in [:actions :recording] {:register "a" :steps []}))
          self (:db (transition db [:actions/invoke :action-macro/a :keyboard]))
          other (:db (transition db [:actions/invoke :action-macro/b :keyboard]))]
      (is (= [] (get-in self [:actions :recording :steps])))
      (is (= [:action-macro/b] (mapv :id (get-in other [:actions :recording :steps]))))))
  (testing "nested macros run inline, and a cycle stops"
    (let [db (assoc-in connected [:actions :macros]
                       {:a {:steps [{:id :tabs/next} {:id :action-macro/b}]}
                        :b {:steps [{:id :tabs/previous}]}
                        :c {:steps [{:id :action-macro/c} {:id :tabs/next}]}})]
      (is (= [:tabs/next :tabs/previous]
             (mapv :id (nth (:dispatch (transition db [:action-macro/run {:register "a"}])) 2))))
      (is (= [:tabs/next] (mapv :id (nth (:dispatch (transition db [:action-macro/run {:register "c"}])) 2)))
          "a self-reference is skipped")
      (let [db (assoc-in connected [:actions :macros]
                         {:a {:steps [{:id :tabs/next} {:id :action-macro/b}]}
                          :b {:steps [{:id :show/blackout-toggle} {:id :action-macro/a}]}})]
        (is (= [:tabs/next :show/blackout-toggle]
               (mapv :id (nth (:dispatch (transition db [:action-macro/run {:register "a"}])) 2)))
            "a -> b -> a runs each macro's steps once"))))
  (testing "@ on an empty register says so"
    (is (= [:studio/toast "@x is empty."] (:dispatch (transition connected [:actions/invoke :action-macro/x :keyboard])))))
  (testing "Record is refused while recording and when every register is full"
    (is (= :studio/failure (first (:dispatch (transition (assoc-in connected [:actions :recording] {:register "a" :steps []})
                                                         [:actions/invoke :action-macro/record :palette])))))
    (let [full (assoc-in connected [:actions :macros] (into {} (map (fn [r] [(keyword r) {:steps [{:id :tabs/next}]}])) tolglow.studio.actions/registers))]
      (is (= :studio/failure (first (:dispatch (transition full [:action-macro/record {}])))))))
  (testing "offline actions say to wait for the connection, not that nothing records"
    (is (= [:studio/failure "Toggle blackout: wait for the studio to connect."]
           (:dispatch (transition {:ui {:view :perform}} [:actions/invoke :show/blackout-toggle :keyboard])))))
  (testing "Stop with nothing recording says so"
    (is (= :studio/failure (first (:dispatch (transition connected [:actions/invoke :action-macro/stop :keyboard])))))))

(deftest toggles-flip-from-their-own-fresh-intent
  (let [[first-value db] (tolglow.studio.events/toggled {:show {:blackout? false}} :blackout? false 1000)
        ;; The projection still says false 200 ms later: the second toggle goes back to false.
        [second-value db] (tolglow.studio.events/toggled db :blackout? false 1200)
        ;; Long after, the projection is believed again.
        [third-value _] (tolglow.studio.events/toggled db :blackout? true 5000)]
    (is (= [true false false] [first-value second-value third-value]))))

(deftest repl-evaluations-become-macro-steps
  (testing "an evaluation is noted only while recording"
    (is (= connected (:db (transition connected [:actions/note :repl/eval {:source "(+ 1 2)"} "Evaluate (+ 1 2)"]))))
    (let [db (assoc-in connected [:actions :recording] {:register "r" :steps []})
          noted (:db (transition db [:actions/note :repl/eval {:source "(+ 1 2)" :session-id "main"} "Evaluate (+ 1 2)"]))]
      (is (= [{:id :repl/eval :title "Evaluate (+ 1 2)" :args {:source "(+ 1 2)" :session-id "main"}}]
             (get-in noted [:actions :recording :steps])))))
  (testing "replaying the step evaluates in the background and continues when done"
    (let [then [:action-macro/step "run" [] 1]
          invoked (transition connected [:actions/invoke :repl/eval :macro {:source "(+ 1 2)" :session-id "main"} then])
          [[_ event]] (:fx invoked)]
      (is (= [:repl/background-eval {:source "(+ 1 2)" :session-id "main"} then] event))
      (let [{:keys [body] :as stream} (:repl/background-stream (transition connected event))]
        (is (= {:session-id "main" :source "(+ 1 2)" :runtime-id "rt" :expected-epoch 1}
               (dissoc body :request-id)))
        (is (= then (:then stream))))))
  (testing "a completed console evaluation is noted; a failed one isn't"
    (let [db (-> connected
                 (assoc-in [:actions :recording] {:register "r" :steps []})
                 (assoc :repl {:session-id "main" :run "r1" :generation 0
                               :entries [{:request-id "r1" :source "(+ 1 2)" :events []}]}))
          token (tolglow.studio.repl/token db)
          noted (fn [status] (some (fn [[k v]] (when (and (= :dispatch k) (= :actions/note (first v))) v))
                                   (:fx (transition db [:repl/event token "r1" {:type "done" :status status :request-id "r1"}]))))]
      (is (= [:actions/note :repl/eval {:source "(+ 1 2)" :session-id "main"} "Evaluate (+ 1 2)"] (noted "completed")))
      (is (nil? (noted "error")))))
  (testing "step titles cut by code points"
    (is (= "Evaluate (+ 1 2)" (tolglow.studio.repl/step-title "(+ 1 2)\n(+ 3 4)")))
    (is (not (re-find #"[\uD800-\uDBFF]…" (tolglow.studio.repl/step-title (str (apply str (repeat 46 "x")) "🎛️ fader"))))))
  (testing "a step the registry no longer records is skipped"
    (let [db (assoc-in connected [:actions :running] {:register "a" :run-id "run"})
          steps [{:id :repl/toggle} {:id :tabs/next}]]
      (is (= [:action-macro/step "run" steps 1] (:dispatch (transition db [:action-macro/step "run" steps 0]))))))
  (testing "the REPL step is only a macro step, not a palette row or an API action"
    (is (not (tolglow.studio.actions/allowed? (tolglow.studio.actions/by-id :repl/eval) :palette)))
    (is (not (tolglow.studio.actions/allowed? (tolglow.studio.actions/by-id :repl/eval) :api)))))

(deftest generated-titles
  (let [steps [{:id :show/blackout-toggle :title "Toggle blackout"}]
        stopped (transition (assoc-in connected [:actions :recording] {:register "a" :steps steps}) [:action-macro/stop])
        request (some (fn [[k v]] (when (= :studio/http k) v)) (:fx stopped))
        db (:db stopped)]
    (testing "stopping asks for a title from the step titles"
      (is (= "/api/actions/title" (:path request)))
      (is (= {:steps ["Toggle blackout"]} (:body request)))
      (is (< 20000 (:timeout-ms request))))
    (testing "REPL source is never sent to the provider"
      (is (= ["Evaluate REPL code" "Toggle blackout"]
             (palette/title-request-steps [{:id :repl/eval :title "Evaluate (secret-token)"} {:id :show/blackout-toggle :title "Toggle blackout"}]))))
    (testing "an accepted title is used"
      (is (= "Kill the lights" (get-in (transition db [:action-macro/titled "a" steps {:status "accepted" :title "Kill the lights"}])
                                       [:db :actions :macros :a :title]))))
    (testing "never over a typed title, a re-recorded macro or a refusal"
      (let [renamed (assoc-in db [:actions :macros :a :title] "Mine")]
        (is (nil? (transition renamed [:action-macro/titled "a" steps {:status "accepted" :title "Theirs"}]))))
      (let [cleared (:db (transition db [:action-macro/rename "a" "  "]))]
        (is (nil? (get-in cleared [:actions :macros :a :title])))
        (is (nil? (transition cleared [:action-macro/titled "a" steps {:status "accepted" :title "Theirs"}]))))
      (is (nil? (transition db [:action-macro/titled "a" [{:id :tabs/next}] {:status "accepted" :title "Old"}])))
      (is (nil? (transition db [:action-macro/titled "a" steps {:status "unavailable" :message "No AI provider"}]))))))

(deftest rebinding-from-the-palette
  (let [captured (:db (transition connected [:palette/capture :show/blackout-toggle]))]
    (is (= :show/blackout-toggle (get-in captured [:ui :palette :capturing])))
    (testing "a key binds, is stored, recompiled and leaves capture"
      (let [fx (transition captured [:actions/rebind :show/blackout-toggle "x"])]
        (is (= {"b" nil "x" :show/blackout-toggle} (get-in fx [:db :actions :key-overrides])))
        (is (= {"b" nil "x" :show/blackout-toggle} (:actions/store-bindings fx)))
        (is (= {"b" nil "x" :show/blackout-toggle} (:actions/bindings fx)))
        (is (nil? (get-in fx [:db :ui :palette :capturing])))))
    (testing "a reserved key keeps capture open"
      (let [fx (transition captured [:actions/rebind :show/blackout-toggle "q"])]
        (is (nil? (:db fx)))))
    (testing "stealing a key names its previous action"
      (let [fx (transition captured [:actions/rebind :show/blackout-toggle "space"])
            toast (some (fn [[k v]] (when (= :dispatch k) v)) (:fx fx))]
        (is (re-find #"\(was " (second toast)))))
    (testing "reset drops the overrides"
      (let [db (assoc-in captured [:actions :key-overrides] {"b" nil "x" :show/blackout-toggle})]
        (is (= {} (:actions/store-bindings (transition db [:actions/reset-binding :show/blackout-toggle]))))))))

(defn- key-event [key & {:keys [prevented?]}]
  #js {:key key :shiftKey true :ctrlKey false :metaKey false :altKey false :repeat false
       :defaultPrevented (boolean prevented?) :target #js {:closest (fn [_] nil)} :preventDefault (fn [])})

(deftest shift-shift-is-not-two-shift-arrows
  (let [sent (atom [])
        had-document? (exists? js/document)]
    ;; The node test runner has no DOM; the listener only asks it for an open dialog.
    (when-not had-document? (set! (.-document js/globalThis) #js {:querySelector (fn [_] nil)}))
    (try
     (with-redefs [rf/dispatch #(swap! sent conj %) rf/dispatch-sync #(swap! sent conj %)]
      (let [opened? #(some #{[:palette/open]} @sent)]
        (tolglow.studio.command-palette/reset-sequence!)
        (testing "Shift Shift opens the palette"
          (tolglow.studio.command-palette/handle-keydown! (key-event "Shift"))
          (tolglow.studio.command-palette/handle-keydown! (key-event "Shift"))
          (is (opened?)))
        (reset! sent [])
        (testing "a Shift+Arrow another handler consumed (tile resize) ends the held Shift"
          (tolglow.studio.command-palette/handle-keydown! (key-event "Shift"))
          (tolglow.studio.command-palette/handle-keydown! (key-event "ArrowLeft" :prevented? true))
          (tolglow.studio.command-palette/handle-keydown! (key-event "Shift"))
          (is (not (opened?))))
        (tolglow.studio.command-palette/reset-sequence!)))
     (finally (when-not had-document? (js-delete js/globalThis "document"))))))

(deftest push-buttons-bind-inline
  ;; The exact projection: [:show] would present these keywords as strings.
  (let [push (-> connected
                 (assoc-in [:server-projection :view :status :push-modes] {"s1" :push/live})
                 (assoc-in [:server-projection :view :status :controller-sessions] {"s1" :push-3})
                 (assoc-in [:server-projection :view :status :controller-learn :learned] {:device-kind :push-3 :control :note :at 5})
                 (assoc-in [:server-projection :view :settings :controllers :action-bindings] {:push-3 {:mute :show/blackout-set}}))
        http (fn [fx] (keep (fn [[k v]] (when (= :studio/http k) v)) (:fx fx)))]
    (testing "capturing turns Push learn on and remembers the last learned press"
      (let [fx (transition push [:palette/capture :show/play])]
        (is (= [{:on? true}] (map :body (http fx))))
        (is (= 5 (get-in fx [:db :ui :palette :learned-before])))
        (testing "a key ends capture and turns learn off"
          (let [fx (transition (:db fx) [:actions/rebind :show/play "x"])]
            (is (some #(= {:on? false} (:body %)) (http fx)))))))
    (testing "without a Push, capture leaves learn alone"
      (is (empty? (http (transition connected [:palette/capture :show/play]))))))
  (testing "a learned press saves the show's bindings through the controllers scope"
    (let [db (-> connected (assoc-in [:server-projection :view :settings :controllers :action-bindings] {:push-3 {:mute :show/play}})
                 (assoc-in [:ui :palette :capturing] :show/play))
          fx (transition db [:actions/device-rebind :show/play {:device-kind :push-3 :control :note}])
          body (some (fn [[k v]] (when (= :studio/http k) (:body v))) (:fx fx))]
      (is (= "controllers" (:scope body)))
      (is (= {:push-3 {:note :show/play}} (get-in body [:values :action-bindings])))
      (testing "kept pending, so a second bind before the projection arrives builds on it"
        (let [db (-> (:db fx) (assoc-in [:ui :palette :capturing] :show/pause))
              fx (transition db [:actions/device-rebind :show/pause {:device-kind :push-3 :control :mute}])
              body (some (fn [[k v]] (when (= :studio/http k) (:body v))) (:fx fx))]
          (is (= {:push-3 {:note :show/play :mute :show/pause}} (get-in body [:values :action-bindings])))))
      (testing "a repeated press for a row no longer capturing does nothing"
        (is (nil? (transition (:db fx) [:actions/device-rebind :show/play {:device-kind :push-3 :control :note}]))))))
  (testing "a generic MIDI session alone enables learn, and its press saves under :midi"
    (let [midi (assoc-in connected [:server-projection :view :status :controller-sessions] {"m1" :midi})
          fx (transition midi [:palette/capture :show/play])]
      (is (some #(= {:on? true} (:body %)) (keep (fn [[k v]] (when (= :studio/http k) v)) (:fx fx))))
      (let [fx (transition (:db fx) [:actions/device-rebind :show/play {:device-kind :midi :control :ch2-cc-20}])
            body (some (fn [[k v]] (when (= :studio/http k) (:body v))) (:fx fx))]
        (is (= {:midi {:ch2-cc-20 :show/play}} (get-in body [:values :action-bindings])))))
    (testing "clearing with only MIDI connected keeps a disconnected Push's binding"
      (let [db (-> connected
                   (assoc-in [:server-projection :view :status :controller-sessions] {"m1" :midi})
                   (assoc-in [:server-projection :view :settings :controllers :action-bindings]
                             {:push-3 {:note :show/play} :midi {:ch1-cc-20 :show/play}}))
            body (some (fn [[k v]] (when (= :studio/http k) (:body v))) (:fx (transition db [:actions/unbind :show/play])))]
        (is (= {:push-3 {:note :show/play}} (get-in body [:values :action-bindings])))))
    (testing "a device kind Studio can't bind is refused"
      (let [fx (transition (assoc-in connected [:ui :palette :capturing] :show/play)
                           [:actions/device-rebind :show/play {:device-kind :x-touch :control :mute}])]
        (is (= :studio/failure (first (:dispatch fx)))))))
  (testing "a Studio-only action can't take a Push button"
    (let [fx (transition (assoc-in connected [:ui :palette :capturing] :palette/open)
                         [:actions/device-rebind :palette/open {:device-kind :push-3 :control :note}])]
      (is (= :studio/failure (first (:dispatch fx)))))))

(deftest counted-macro-runs
  (let [steps [{:id :tabs/next :title "Next tab"}]
        db (assoc-in connected [:actions :macros :a] {:steps steps})]
    (testing "3@a runs the steps three times"
      (let [fx (transition db [:action-macro/run {:register "a"} {:count 3}])]
        (is (= 3 (count (nth (:dispatch fx) 2))))))
    (testing "3@@ after a plain action runs it three times, one after another"
      (let [db (assoc-in connected [:actions :last] {:id :show/blackout-toggle :surface :keyboard})
            {:keys [db dispatch]} (transition db [:actions/repeat-last {:count 3}])
            [_ run-id steps index] dispatch]
        (is (= [:action-macro/step 0] [(first dispatch) index]))
        (is (= {:run-id run-id :surface :keyboard} (get-in db [:actions :running])))
        (is (= (repeat 3 {:id :show/blackout-toggle :args nil}) steps))
        (testing "each step continues only after the one before"
          (let [[_ id surface _ then] (:dispatch (transition db dispatch))]
            (is (= [:show/blackout-toggle :keyboard] [id surface]))
            (is (= [:action-macro/step run-id steps 1] then))
            (testing "an owner ack appended to the continuation doesn't change the surface"
              (is (= :keyboard (nth (:dispatch (transition db (conj then {:status "accepted"}))) 2))))))))
    (testing "a recorded 3@a inside another macro keeps its count"
      (let [db (assoc-in db [:actions :macros :b] {:steps [{:id :action-macro/a :args {:count 3}}]})]
        (is (= 3 (count (nth (:dispatch (transition db [:action-macro/run {:register "b"}])) 2))))))
    (testing "@@ after 3@a runs it once"
      (let [db (:db (transition db [:actions/invoke :action-macro/a :keyboard {:count 3}]))]
        (is (= {:id :action-macro/a :surface :keyboard :args {}} (get-in db [:actions :last])))))
    (testing "3@@ after a macro passes the count on"
      (let [db (assoc-in db [:actions :last] {:id :action-macro/a :surface :keyboard})]
        (is (= [:actions/invoke :action-macro/a :keyboard {:count 3}] (:dispatch (transition db [:actions/repeat-last {:count 3}]))))))))

(deftest counted-cue-runs
  (let [db (-> connected
               (assoc-in [:connection :connected?] true)
               (assoc-in [:show :cues] [{:id "chase" :name "Chase" :duration {:bars 2}}])
               (assoc-in [:show :transport] {:bpm 120 :meter {:beats-per-bar 4}}))]
    (testing "a cue's launch is an action by its ID"
      (let [{:keys [fx]} (transition db [:actions/invoke :cue-launch/chase :palette {:count 3}])]
        (is (some #(= [:dispatch [:actions/cue-run "chase" {:count 3}]] %) fx))))
    (testing "one run uses the Perform launch"
      (is (= [:studio/launch "chase"] (:dispatch (transition db [:actions/cue-run "chase"])))))
    (testing "3 runs: the first on the next bar line, the rest posted from its due beat"
      (let [[[_ {:keys [op fields on-success]}]] (:fx (transition db [:actions/cue-run "chase" {:count 3}]))
            launch {:mode "one-shot" :duration {:bars 2}}]
        (is (= "schedule/post" op))
        (is (= [{:op :cue/launch :cue-id "chase" :launch launch :grid {:bars 1}}] (:events fields)))
        (let [[[_ rest]] (:fx (transition db (conj on-success {:status :accepted :due-beats [16.0]})))]
          (is (= [24.0 32.0] (map (comp :beat :at) (get-in rest [:fields :events])))))))
    (testing "the palette passes a leading count"
      (let [db (assoc-in db [:ui :palette :query] "3 chase")]
        (is (= [:actions/invoke :cue-launch/chase :palette {:count 3}]
               (:dispatch (first (:dispatch-later (transition db [:palette/run :cue-launch/chase]))))))))
    (testing "a macro with a cue step is saved with the show"
      (let [db (-> db (assoc :settings-supported? true)
                   (assoc-in [:actions :macros] {:c {:steps [{:id :cue-launch/chase}]} :u {:steps [{:id :tabs/next}]}}))
            [_ {:keys [user show settings?]}] (#'palette/store-fx db)]
        (is (= [[:u] [:c] true] [(keys user) (keys show) settings?]))
        (testing "and loaded back with it, replacing an earlier show's"
          (let [loaded (tolglow.studio.events/apply-ui-preferences
                        (assoc-in db [:actions :macros :old] {:steps [{:id :cue-launch/x}]})
                        {:ui {:action-macros (pr-str show)}})]
            (is (= #{:c :u} (set (keys (get-in loaded [:actions :macros])))))))
        (testing "a register this browser fills keeps its own macro"
          (let [loaded (tolglow.studio.events/apply-ui-preferences
                        db {:ui {:action-macros (pr-str {:u {:steps [{:id :cue-launch/chase}]}})}})]
            (is (= [{:id :tabs/next}] (get-in loaded [:actions :macros :u :steps])))))
        (testing "without show settings, show macros stay in this browser"
          (let [[_ {:keys [user]}] (#'palette/store-fx (assoc db :settings-supported? false))]
            (is (= #{:c :u} (set (keys user))))))))))

(deftest vim-style-keys-toggle-and-switch-modes
  (let [fx (transition connected [:vim/set-style])
        db (:db fx)]
    (is (= [true :vim/control] [(get-in db [:actions :vim?]) (get-in db [:actions :vim-mode])]))
    (is (= :vim/control (:actions/vim-mode fx)))
    (is (true? (:actions/store-vim-style fx)))
    (testing "Normal drops the show keys from the hints"
      (let [db (:db (transition db [:vim/set-mode :vim/normal]))]
        (is (= :vim/normal (get-in db [:actions :vim-mode])))
        (is (nil? (get (palette/key-bindings db) "b")))))
    (testing "modes need vim-style keys on"
      (is (nil? (transition connected [:vim/set-mode :vim/normal]))))
    (testing "in Normal, keys can't play the show through @@ or a macro"
      (let [normal (-> db (assoc-in [:actions :vim-mode] :vim/normal)
                       (assoc-in [:actions :last] {:id :show/blackout-toggle :surface :keyboard})
                       (assoc-in [:actions :macros :a] {:steps [{:id :tabs/next} {:id :show/blackout-toggle}]})
                       (assoc-in [:actions :macros :b] {:steps [{:id :tabs/next}]}))]
        (doseq [id [:action/repeat-last :action-macro/a]]
          (is (= :studio/toast (first (:dispatch (transition normal [:actions/invoke id :keyboard])))) (str id)))
        (is (= [:action-macro/run {:register "b"}] (first (dispatched (transition normal [:actions/invoke :action-macro/b :keyboard]))))
            "A macro that doesn't play the show runs")
        (is (not= :studio/toast (first (:dispatch (transition normal [:actions/invoke :show/blackout-toggle :palette]))))
            "The palette still plays the show")))
    (testing "i and Escape can't be rebound while vim-style keys are on"
      (is (= :studio/toast (first (:dispatch (transition db [:actions/rebind :tabs/next "i"])))))
      (is (nil? (get-in (transition db [:actions/rebind :tabs/next "i"]) [:db :actions :key-overrides "i"]))))
    (testing "toggling again turns it off"
      (let [fx (transition db [:vim/set-style])]
        (is (nil? (get-in fx [:db :actions :vim-mode])))
        (is (nil? (:actions/vim-mode fx)))))))


(deftest a-push-learn-press-opens-the-palette-to-pick-its-action
  ;; Push 3 Learn (#1447): the learned control opens the palette in bind mode.
  (let [learned {:device-kind :push-3 :control :lower-1 :at 7 :pick? true :tab-id "tab"}
        fx (transition connected [:palette/open-bind learned])
        db (:db fx)]
    (is (= {:device-kind :push-3 :control :lower-1 :at 7} (get-in db [:ui :palette :binding])))
    (testing "only actions a Push button can take are listed"
      (is (tolglow.studio.command-palette/bindable? :push-3 {:id :show/play}))
      (is (not (tolglow.studio.command-palette/bindable? :push-3 {:id :palette/open})) "Studio-only")
      (is (not (tolglow.studio.command-palette/bindable? :push-3 {:id :show/play :register "a"})) "A macro register"))
    (testing "picking binds the action instead of running it, and closes the palette"
      (let [fx (transition db [:palette/run :show/play])
            body (some (fn [[k v]] (when (= :studio/http k) (:body v))) (:fx fx))]
        (is (= {:push-3 {:lower-1 :show/play}} (get-in body [:values :action-bindings])))
        (is (nil? (get-in fx [:db :ui :palette])))
        (is (nil? (:dispatch-later fx)) "Nothing runs")))))

(deftest binding-one-knob-direction-asks-for-the-other
  (is (= :knob-2-left (tolglow.studio.command-palette/other-direction :knob-2-right)))
  (is (= :knob-8-right (tolglow.studio.command-palette/other-direction :knob-8-left)))
  (is (nil? (tolglow.studio.command-palette/other-direction :lower-1)))
  (let [db (:db (transition connected [:palette/open-bind {:device-kind :push-3 :control :knob-1-right :at 3}]))
        fx (transition db [:palette/run :show/play])]
    (is (= [:palette/open-bind {:device-kind :push-3 :control :knob-1-left :at 3 :paired? true :exclude :show/play}]
           (:dispatch (first (:dispatch-later fx)))))
    (testing "the second direction asks for nothing more"
      (let [db (:db (transition connected [:palette/open-bind {:device-kind :push-3 :control :knob-1-left :at 3 :paired? true}]))]
        (is (nil? (:dispatch-later (transition db [:palette/run :show/pause]))))))))

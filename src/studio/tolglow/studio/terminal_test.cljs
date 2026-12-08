(ns tolglow.studio.terminal-test
  (:refer-clojure :exclude [key])
  (:require [cljs.test :refer-macros [deftest is]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.terminal :as terminal]))

(def key "workspace/tolglow")

(def base {:show {:runtime-id "server-one" :epoch 0}
           :terminals {key (merge terminal/defaults {:mounted? true :session-id "owned-pty" :workspace-id "workspace" :repo :tolglow :status "running"})}})

(defn transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %))
                                               (registrar/get-handler :event (first event))))))

(deftest unicode-terminal-input-is-bounded-and-does-not-split-surrogates
  (let [text (str (apply str (repeat 4095 "x")) "🦆λ")
        prefix (terminal/input-prefix text)]
    (is (= 4095 (count prefix)))
    (is (= "🦆λ" (subs text (count prefix))))
    (is (= text (.decode (js/TextDecoder.) (terminal/decode (terminal/encode text))))))
  (is (thrown? js/Error (terminal/append-input (apply str (repeat 65536 "x")) "y")))
  (is (thrown? js/Error (terminal/append-input "" (apply str (repeat 32769 "λ"))))))

(deftest ordered-input-never-replays-after-an-uncertain-acknowledgement
  (let [queued (transition base [:terminal/input key "echo one\n"])
        sent (transition (:db queued) (:dispatch queued))
        additional (transition (:db sent) [:terminal/input key "echo two\n"])
        blocked (transition (:db additional) [:terminal/send key])
        failed (transition (:db additional) [:terminal/failed key (terminal/token (:db additional) key) :input "Network failed"])]
    (is (= "echo one\n" (.decode (js/TextDecoder.) (terminal/decode (get-in sent [:studio/http :body :data])))))
    (is (nil? (:studio/http blocked)))
    (is (= "" (:input (terminal/state (:db failed) key))))
    (is (false? (:sending? (terminal/state (:db failed) key))))
    (is (nil? (:dispatch-later failed)))))

(deftest subscribed-tail-drains-after-exit-and-an-expired-page-is-not-written-twice
  (let [capture (terminal/token base key)
        send (fn [db cursor next available]
               (transition db [:terminal/output key capture cursor
                               {:value {:session-id "owned-pty" :state "exited" :cursor next
                                        :available-cursor available :data "eA==" :dropped? true}}]))
        first (send base 0 100 150)
        duplicate (send (:db first) 0 100 150)
        final (send (:db first) 100 150 150)]
    (is (= [:development/terminal-output "workspace" :tolglow "owned-pty" 0]
           (terminal/output-query (terminal/state base key))))
    (is (:dropped? (:terminal/write first)))
    (is (nil? (:terminal/write duplicate)))
    (is (= 100 (peek (terminal/output-query (terminal/state (:db first) key)))))
    (is (= 150 (:cursor (terminal/state (:db final) key))))
    (is (nil? (terminal/output-query (terminal/state (:db final) key))))))

(deftest remount-and-runtime-replacement-reject-stale-output
  (let [old (terminal/token base key)
        unmounted (:db (transition base [:terminal/unmount key]))
        mounted (:db (transition unmounted [:terminal/mount key]))
        stale (transition mounted [:terminal/output key old 0 {:value {:session-id "owned-pty" :state "running" :cursor 999 :data "eA=="}}])
        reset (:db (transition base [:terminal/runtime-change]))]
    (is (nil? (:terminal/write stale)))
    (is (= 0 (:cursor (terminal/state mounted key))))
    (is (= "owned-pty" (:session-id (terminal/state mounted key))))
    (is (nil? (:session-id (terminal/state reset key))))))

(deftest open-sends-the-selected-login-shell-or-tmux-target
  (let [closed (assoc-in base [:terminals key :status] "closed")
        shell (transition closed [:terminal/open key "workspace" :tolglow])
        tmux-db (-> closed (assoc-in [:terminal-launch key] {:kind "tmux" :session "show" :window "studio" :pane ""}))
        tmux (transition tmux-db [:terminal/open key "workspace" :tolglow])
        invalid (transition (assoc-in tmux-db [:terminal-launch key :window] "a b") [:terminal/open key "workspace" :tolglow])]
    (is (= {:kind "shell"} (get-in shell [:studio/http :body :launch])))
    (is (= {:kind "tmux" :session "show" :window "studio"} (get-in tmux [:studio/http :body :launch])))
    (is (= "opening" (:status (terminal/state (:db tmux) key))))
    (is (nil? (:studio/http invalid)) "An invalid tmux name never reaches the backend")
    (is (some? (:error (terminal/state (:db invalid) key))))
    (is (nil? (terminal/launch-request {:kind "tmux" :session ""})))
    (is (nil? (terminal/launch-request {:kind "tmux" :session "x;id"})))))

(defn- sent-text [effects]
  (some->> (get-in effects [:studio/http :body :data]) terminal/decode (.decode (js/TextDecoder.))))

(deftest ctrl-p-ctrl-q-detaches-tmux-and-other-keys-pass-through
  (let [tmux (assoc-in base [:terminals key :launch] {:kind "tmux" :session "show"})
        [prefix finish] terminal/detach-keys
        armed (transition tmux [:terminal/input key prefix])
        detach (transition (:db armed) [:terminal/input key finish])
        other (transition (:db armed) [:terminal/input key "x"])
        released (transition (:db armed) (-> armed :dispatch-later first :dispatch))
        stale (transition (:db other) (-> armed :dispatch-later first :dispatch))
        shell (transition base [:terminal/input key prefix])]
    (is (nil? (:dispatch armed)) "Ctrl-P is held, not sent")
    (is (= [:terminal/close key] (:dispatch detach)))
    (is (= (str prefix "x") (sent-text (transition (:db other) (:dispatch other)))) "Ctrl-P reaches the pane with the next key")
    (is (= prefix (sent-text (transition (:db released) (:dispatch released)))) "A lone Ctrl-P is released after the wait")
    (is (nil? (:dispatch stale)) "A release from an earlier press does nothing")
    (is (= prefix (sent-text (transition (:db shell) (:dispatch shell)))) "A login shell gets Ctrl-P at once")
    (is (= [:terminal/send key] (:dispatch (transition tmux [:terminal/input key "\u0003"]))) "Ctrl-C goes to the pane")
    (let [remounted (:db (transition (:db (transition (:db armed) [:terminal/unmount key])) [:terminal/mount key]))
          remounted (assoc-in remounted [:terminals key :status] "running")]
      (is (nil? (:detach-armed (terminal/state remounted key))) "Leaving the pane drops a held Ctrl-P")
      (is (= [:terminal/send key] (:dispatch (transition remounted [:terminal/input key finish])))
          "so a later Ctrl-Q goes to the pane instead of detaching"))))

(deftest engine-defaults-to-ghostty-and-a-startup-fallback-is-not-persisted
  (is (= "ghostty" (terminal/engine {})) "Without a stored choice Ghostty renders")
  (is (= ["ghostty" "xterm"] (keys terminal/engines)))
  (let [chosen (transition {} [:terminal/set-engine "xterm"])
        fallback (transition {} [:terminal/set-engine "xterm" false])]
    (is (= "xterm" (terminal/engine (:db chosen))))
    (is (= "xterm" (:terminal/store-engine chosen)) "An operator choice is remembered")
    (is (= "xterm" (terminal/engine (:db fallback))))
    (is (not (contains? fallback :terminal/store-engine)) "A failed Ghostty start falls back for this page only")
    (is (nil? (transition {} [:terminal/set-engine "kitty"])))))

(deftest a-pane-opens-its-shell-once-on-first-mount
  (let [key "w/r"
        first-mount (transition {} [:terminal/auto-open key "w" "r"])]
    (is (= [:terminal/open key "w" "r"] (:dispatch first-mount)) "A pane that never ran a shell opens one")
    (is (nil? (transition (:db first-mount) [:terminal/auto-open key "w" "r"])) "Remounting does not open a second")
    (is (nil? (transition {:terminals {key {:status "closed" :session-id "s1"}}} [:terminal/auto-open key "w" "r"]))
        "An ended or detached session waits for Open shell")
    (is (nil? (transition {} [:terminal/auto-open key nil "r"])) "No workspace, no shell")))

(deftest the-native-pane-owns-the-size-while-it-shows-the-session
  (let [shown (transition base [:terminal/native "owned-pty" true])
        db (:db shown)]
    (is (true? (get-in db [:terminals key :native?])))
    (is (nil? (:fx shown)) "Opening the native pane does not refit the web view")
    (is (nil? (transition db [:terminal/resize key 30 100])) "The web view no longer resizes the PTY")
    (is (nil? (transition base [:terminal/native "someone-else" true])) "Another session's pane changes nothing")
    (let [hidden (transition db [:terminal/native "owned-pty" false])]
      (is (false? (get-in hidden [:db :terminals key :native?])))
      (is (= [[:terminal/fit key]] (:fx hidden)) "The web view fits and takes the size back")
      (is (some? (:studio/http (transition (:db hidden) [:terminal/resize key 30 100])))))))

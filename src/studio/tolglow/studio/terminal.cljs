(ns tolglow.studio.terminal
  "A terminal view over the operator's login shell, optionally attached to a
  tmux session/window/pane. Ghostty's emulator core (ghostty-web, WASM) renders
  by default; xterm.js remains a selectable fallback (#1334). All UI state is in
  re-frame; terminal instances and ResizeObservers have explicit component lifetimes."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            ["@xterm/xterm" :as xterm]
            ["@xterm/addon-fit" :as xterm-fit]
            ["ghostty-web" :as ghostty]
            [tolglow.studio.events :as events]
            [tolglow.studio.show-window :as show-window]
            [tolglow.studio.ui.glass :as glass]
            [tolglow.studio.ui.inputs :as inputs]
            [tolglow.studio.output-reader :as output]))

(def defaults {:generation 0 :session-id nil :status "closed" :cursor 0
               :input "" :sending? false :mounted? false})

(defonce resources (atom {}))

(def engines
  "Both expose the xterm.js Terminal/FitAddon API that the viewport uses."
  {"ghostty" {:label "Ghostty" :terminal ghostty/Terminal :fit ghostty/FitAddon}
   "xterm" {:label "xterm.js" :terminal xterm/Terminal :fit xterm-fit/FitAddon}})

(def ^:private engine-storage-key "tolglow.terminal.engine")

(defn- stored-engine []
  (let [value (try (.getItem js/localStorage engine-storage-key) (catch :default _ nil))]
    (if (contains? engines value) value "ghostty")))

(defn engine [db] (or (get-in db [:terminal-settings :engine]) (stored-engine)))

(defonce ^:private ghostty-ready (atom nil))

(defn- ghostty-init!
  "Compile Ghostty's WASM once per page. Fonts load first because its canvas
  renderer measures cells when the terminal opens."
  []
  (or @ghostty-ready
      (reset! ghostty-ready
              ;; The bundled symbols face has a unicode-range, so it loads only
              ;; for a sample inside that range (a Powerline separator).
              (-> (if-let [fonts (.-fonts js/document)]
                    (-> (.load fonts "13px 'Tolglow Symbols Nerd Font Mono'" "\ue0b0")
                        (.catch (constantly nil))
                        (.then #(.-ready fonts)))
                    (js/Promise.resolve nil))
                  (.then #(ghostty/init))
                  (.catch (fn [error] (reset! ghostty-ready nil) (throw error)))))))

(rf/reg-sub :terminal/engine (fn [db _] (engine db)))
(rf/reg-fx :terminal/store-engine
  (fn [value] (try (.setItem js/localStorage engine-storage-key value) (catch :default _ nil))))
(rf/reg-event-fx :terminal/set-engine
  (fn [{:keys [db]} [_ value persist?]]
    (when (contains? engines value)
      (cond-> {:db (assoc-in db [:terminal-settings :engine] value)}
        (not= false persist?) (assoc :terminal/store-engine value)))))

(defn state [db key] (merge defaults (get-in db [:terminals key])))

(defn token [db key] [(get-in db [:show :runtime-id]) key (:generation (state db key)) (:session-id (state db key))])

(defn current? [db key captured] (= captured (token db key)))

(defn append-input [pending text]
  (let [next (str pending text)]
    (when (> (.-byteLength (.encode (js/TextEncoder.) next)) 65536)
      (throw (js/Error. "Terminal input is full. Wait for the current input to be delivered.")))
    next))

(defn input-prefix [text]
  (let [n (min 4096 (count text)) code (when (pos? n) (.charCodeAt text (dec n)))
        n (if (and (< n (count text)) (<= 0xD800 code 0xDBFF)) (dec n) n)]
    (subs text 0 n)))

(defn encode [text]
  (let [bytes (.encode (js/TextEncoder.) text)]
    (js/btoa (apply str (map #(js/String.fromCharCode %) (array-seq bytes))))))

(defn decode [base64]
  (let [text (js/atob base64) bytes (js/Uint8Array. (count text))]
    (dotimes [index (count text)] (aset bytes index (.charCodeAt text index))) bytes))

(defn- response-error [error] (events/error-message error))

(defn- request [db key operation body]
  {:path (str "/api/terminal/" (name operation))
   :body (merge {:runtime-id (get-in db [:show :runtime-id]) :session-id (:session-id (state db key))} body)
   :on-success [:terminal/received key (token db key) operation]
   :on-failure [:terminal/failed key (token db key) operation]})

(rf/reg-sub :terminal/state (fn [db [_ key]] (state db key)))
(rf/reg-fx :terminal/write
  (fn [{:keys [key data dropped?]}]
    (when-let [^js terminal (:terminal (get @resources key))]
      (when dropped? (.write terminal "\r\n\u001b[33m[Earlier terminal output expired]\u001b[0m\r\n"))
      (when (seq data) (.write terminal (decode data))))))
(defn- focus! [{:keys [^js terminal ^js node]}]
  ;; Ghostty's own focus() targets its container div, which receives no
  ;; beforeinput or composition events, so IME, dead-key, emoji-picker and
  ;; inserted text would be dropped. Its hidden textarea receives them, and
  ;; keydown still bubbles to the container's handler.
  (if-let [^js input (some-> node (.querySelector "textarea[aria-label='Terminal input']"))]
    (.focus input)
    (.focus terminal)))

(rf/reg-fx :terminal/focus (fn [key] (some-> (get @resources key) focus!)))
(rf/reg-fx :terminal/reset (fn [_] (doseq [[_ {:keys [^js terminal]}] @resources] (.reset terminal))))
(defn- place-screen!
  "Record where the screen starts on the page as `--terminal-top` (rem), so CSS
  can size a full-pane terminal down to the viewport bottom whatever notes or
  wrapped bars sit above it. Only the owned screen node is touched."
  [^js node]
  (let [^js doc (.-ownerDocument node) ^js win (.-defaultView doc)
        root-px (js/parseFloat (.-fontSize (.getComputedStyle win (.-documentElement doc))))
        top-px (+ (.-top (.getBoundingClientRect node)) (.-scrollY win))]
    (when (pos? root-px)
      (.setProperty (.-style node) "--terminal-top" (str (.toFixed (/ top-px root-px) 3) "rem")))))

(rf/reg-fx :terminal/fit
  (fn [key]
    (when-let [{:keys [^js terminal fit node]} (get @resources key)]
      (when node (place-screen! node))
      (js-invoke fit "fit")
      (rf/dispatch [:terminal/resize key (.-rows terminal) (.-cols terminal)]))))
(rf/reg-event-db :terminal/mount
  (fn [db [_ key]]
    (assoc-in db [:terminals key] (-> (state db key) (assoc :mounted? true :cursor 0 :draining? true :detach-armed nil) (update :generation inc)))))
(rf/reg-event-fx :terminal/auto-open
  ;; A terminal pane shows a shell, not an empty box: the first mount of a
  ;; pane that never ran one opens it. Once the operator ends or detaches it,
  ;; the pane waits for Open shell instead of starting another.
  (fn [{:keys [db]} [_ key workspace-id repo]]
    (let [s (state db key)]
      (when (and workspace-id repo (= "closed" (:status s)) (nil? (:session-id s)) (nil? (:exit-code s))
                 (not (get-in db [:terminal-auto-opened key])))
        {:db (assoc-in db [:terminal-auto-opened key] true)
         :dispatch [:terminal/open key workspace-id repo]}))))
(rf/reg-event-db :terminal/unmount
  (fn [db [_ key]] (update-in db [:terminals key] #(-> (merge defaults %) (assoc :mounted? false :input "" :sending? false :detach-armed nil) (update :generation inc)))))
(rf/reg-event-fx :terminal/runtime-change
  (fn [{:keys [db]} _]
    {:db (update db :terminals #(into {} (map (fn [[key s]]
                                               [key (assoc defaults :generation (inc (:generation s 0)) :mounted? (:mounted? s))])) %))
     :terminal/reset true}))
(def launch-defaults {:kind "shell" :session "tolglow" :window "" :pane ""})

(defn launch-state [db key] (merge launch-defaults (get-in db [:terminal-launch key])))

(def ^:private tmux-name #"[A-Za-z0-9_.-]{1,64}")

(defn launch-request
  "The wire launch selection, or nil when a tmux name is invalid. Blank window
  and pane mean the session's current window and pane."
  [{:keys [kind session window pane]}]
  (if (= "tmux" kind)
    (let [optional #(when (seq %) %)
          names [session (optional window) (optional pane)]]
      (when (and (re-matches tmux-name (str session))
                 (every? #(or (nil? %) (re-matches tmux-name %)) (rest names)))
        (cond-> {:kind "tmux" :session session}
          (optional window) (assoc :window window)
          (optional pane) (assoc :pane pane))))
    {:kind "shell"}))

(rf/reg-sub :terminal/launch (fn [db [_ key]] (launch-state db key)))
(rf/reg-event-db :terminal/launch-field
  (fn [db [_ key field value]] (assoc-in db [:terminal-launch key field] value)))
(rf/reg-event-fx :terminal/open
  (fn [{:keys [db]} [_ key workspace-id repo]]
    (let [s (state db key) launch (launch-request (launch-state db key))]
      (cond
        (#{"opening" "running"} (:status s)) nil
        (nil? launch) {:db (assoc-in db [:terminals key :error] "tmux names may use letters, digits, '.', '_' and '-' (up to 64).")}
        :else
        (let [db (assoc-in db [:terminals key] (merge defaults {:mounted? true :generation (inc (:generation s))
                                                              :status "opening" :workspace-id workspace-id :repo repo}))]
          {:db db :studio/http (request db key :open {:workspace-id workspace-id :repo (events/wire-id repo)
                                                     :rows 24 :cols 80 :launch launch})})))))
(defn output-query [s]
  (when (and (:mounted? s) (:session-id s) (or (= "running" (:status s)) (:draining? s)))
    [:development/terminal-output (:workspace-id s) (keyword (:repo s)) (:session-id s) (:cursor s)]))

(rf/reg-sub :terminal/token (fn [db [_ key]] (token db key)))
(rf/reg-event-fx :terminal/output
  (fn [{:keys [db]} [_ key captured cursor {:keys [value error]}]]
    (let [s (state db key)]
      (when (and (:mounted? s) (current? db key captured) (= cursor (:cursor s)))
        (cond
          error {:db (assoc-in db [:terminals key :error] "Terminal output is unavailable.")}
          (= (:session-id s) (:session-id value))
          (let [advanced? (> (:cursor value) cursor)
                more? (< (:cursor value) (:available-cursor value))
                next (assoc s :cursor (:cursor value) :status (:state value)
                              :exit-code (:exit-code value) :draining? more? :error (:error value))]
            (cond-> {:db (assoc-in db [:terminals key] next)}
              advanced? (assoc :terminal/write {:key key :data (:data value) :dropped? (:dropped? value)}))))))))

(def detach-keys
  "Docker-style detach chord for an attached tmux client: Ctrl-P then Ctrl-Q.
  Ctrl-C belongs to the program in the pane, so it never detaches."
  ["\u0010" "\u0011"])

(def ^:private detach-wait-ms 500)

(defn tmux? [s] (= "tmux" (some-> (:launch s) :kind name)))

(defn- forward [db key s text]
  (try {:db (assoc-in db [:terminals key] (assoc s :input (append-input (:input s) text) :detach-armed nil))
        :dispatch [:terminal/send key]}
       (catch :default error {:db (assoc-in db [:terminals key] (assoc s :error (response-error error) :detach-armed nil))})))

(rf/reg-event-fx :terminal/input
  (fn [{:keys [db]} [_ key text]]
    (let [s (state db key) [prefix finish] detach-keys]
      (when (= "running" (:status s))
        (cond
          ;; The chord's second key detaches; any other key releases the
          ;; held Ctrl-P with it, in order, so pane programs still get it.
          (:detach-armed s)
          (if (= finish text)
            {:db (assoc-in db [:terminals key :detach-armed] nil) :dispatch [:terminal/close key]}
            (forward db key s (str prefix text)))

          (and (tmux? s) (= prefix text))
          (let [arm (inc (:detach-arms s 0))]
            {:db (assoc-in db [:terminals key] (assoc s :detach-armed arm :detach-arms arm))
             :dispatch-later [{:ms detach-wait-ms :dispatch [:terminal/release-detach key (token db key) arm]}]})

          :else (forward db key s text))))))

(rf/reg-event-fx :terminal/release-detach
  (fn [{:keys [db]} [_ key captured arm]]
    (let [s (state db key)]
      (when (and (current? db key captured) (= arm (:detach-armed s)) (= "running" (:status s)))
        (forward db key s (first detach-keys))))))

(rf/reg-event-fx :terminal/send
  (fn [{:keys [db]} [_ key]]
    (let [s (state db key)]
      (when (and (= "running" (:status s)) (seq (:input s)) (not (:sending? s)))
        ;; The backend accepts bounded bytes. Keep one request in flight so
        ;; pasted commands and escape sequences retain their exact order.
        (let [part (input-prefix (:input s))
              db (assoc-in db [:terminals key] (assoc s :input (subs (:input s) (count part)) :sending? true))]
          {:db db :studio/http (request db key :input {:data (encode part)})})))))
(rf/reg-event-fx :terminal/resize
  (fn [{:keys [db]} [_ key rows cols]]
    (let [s (state db key)]
      ;; While the Mac app's native pane shows this session, that pane owns its size.
      (when (and (= "running" (:status s)) (not (:native? s)) (<= 2 rows 200) (<= 10 cols 400)
                 (not= [rows cols] (:dimensions s)))
        {:db (assoc-in db [:terminals key :dimensions] [rows cols])
         :studio/http (request db key :resize {:rows rows :cols cols})}))))
(defn native-pane?
  "Does the Mac app hosting this page offer a native Ghostty pane (#1335)?"
  []
  (true? (some-> (aget js/globalThis "tolglowStudioWindow") (aget "nativeTerminal"))))

(rf/reg-fx :terminal/show-native (fn [session-id] (show-window/post! {:type "native-terminal" :sessionId session-id})))

(rf/reg-event-fx :terminal/open-native
  ;; The native pane is another view of this same JVM session, not a new shell.
  (fn [{:keys [db]} [_ key]]
    (let [s (state db key)]
      (when (and (native-pane?) (= "running" (:status s)) (:session-id s))
        {:terminal/show-native (:session-id s)}))))

(rf/reg-event-fx :terminal/native
  ;; The app reports when its pane starts or stops showing a session. When it
  ;; stops, this view takes the size back on its next fit.
  (fn [{:keys [db]} [_ session-id open?]]
    (let [keys (for [[key s] (:terminals db) :when (and session-id (= session-id (:session-id s)))] key)]
      (when (seq keys)
        {:db (reduce (fn [db key] (update-in db [:terminals key] #(-> % (assoc :native? (boolean open?)) (dissoc :dimensions)))) db keys)
         :fx (when-not open? (mapv (fn [key] [:terminal/fit key]) keys))}))))

;; The listener lives as long as the page: the app's window owns both.
(defonce ^:private native-listener
  (when (native-pane?)
    (.addEventListener js/globalThis "tolglow-native-terminal"
                       (fn [^js event]
                         (let [^js detail (.-detail event)]
                           (rf/dispatch [:terminal/native (aget detail "sessionId") (true? (aget detail "open"))]))))))

(rf/reg-event-fx :terminal/close
  (fn [{:keys [db]} [_ key]]
    (let [s (state db key)]
      (when (:session-id s)
        {:db (assoc-in db [:terminals key] (assoc s :status "closing" :input ""))
         :studio/http (request db key :close {})}))))
(rf/reg-event-fx :terminal/received
  (fn [{:keys [db]} [_ key captured operation response]]
    (if-not (current? db key captured)
      ;; An open acknowledgement can arrive after replacement of the runtime
      ;; projection. Dispose that exact session; never attach it to a new tab.
      (when (and (= operation :open) (:session-id response))
        {:studio/http {:path "/api/terminal/close" :body {:session-id (:session-id response) :runtime-id (first captured)}}})
      (let [s (state db key)]
        (case operation
          :open {:db (assoc-in db [:terminals key] (merge s (select-keys response [:session-id :shell :launch]) {:status (:state response) :error nil}))
                 :fx [[:terminal/fit key] [:terminal/focus key]]}
          :input {:db (assoc-in db [:terminals key :sending?] false) :dispatch [:terminal/send key]}
          :close {:db (assoc-in db [:terminals key] (assoc s :status "closed" :draining? true :input "" :sending? false))}
          :resize {} {})))))
(rf/reg-event-fx :terminal/failed
  (fn [{:keys [db]} [_ key captured operation error]]
    (when (current? db key captured)
      (let [s (state db key)]
        ;; An input may have arrived before an acknowledgement was lost.
        {:db (assoc-in db [:terminals key]
                       (cond-> (assoc s :error (response-error error))
                         (= operation :open) (assoc :status "closed")
                         (= operation :input) (assoc :input "" :sending? false)))}))))
(def font-family
  "Locally installed Nerd Font families first, then the bundled symbols-only
  face (`terminal.css`, fonts/README.md), which supplies Powerline/Nerd glyphs
  from prompts and tmux themes when none is installed. It has no letters, so
  text still comes from the monospace families after it."
  (str "'MesloLGS NF', 'MesloLGS Nerd Font Mono', 'JetBrainsMono Nerd Font Mono', "
       "'Hack Nerd Font Mono', 'FiraCode Nerd Font Mono', 'Symbols Nerd Font Mono', "
       "'Tolglow Symbols Nerd Font Mono', 'SFMono-Regular', Menlo, Consolas, monospace"))

(defn viewport
  "Remounted (by key) when the engine changes; a remount replays the retained
  byte history into the new emulator, like returning to the pane."
  [key engine-id [workspace-id repo]]
  (let [node (atom nil) disposed? (atom false)
        create!
        (fn [{Terminal :terminal FitAddon :fit}]
          ;; Hinted: the classes come from the engines map, so without ^js
          ;; advanced compilation renames .loadAddon and friends.
          (let [^js terminal (Terminal. #js {:cursorBlink true :fontSize 13 :scrollback 3000
                                         :fontFamily font-family
                                         ;; Exact Bruvbox dark terminal_color_0..15 mapping;
                                         ;; native source/provenance lives in vendor/neovim/bruvbox.
                                         :theme #js {:background "#262525" :foreground "#f0e3ba" :cursor "#f0e3ba"
                                                     :selectionBackground "#46494c" :black "#3a393d" :red "#d18479"
                                                     :green "#b4b88d" :yellow "#dabd7a" :blue "#7692ab"
                                                     :magenta "#bd979d" :cyan "#91b8a4" :white "#c6bc9b"
                                                     :brightBlack "#46494c" :brightRed "#cca687" :brightGreen "#8b8c63"
                                                     :brightYellow "#d0af80" :brightBlue "#80a0b3" :brightMagenta "#af8589"
                                                     :brightCyan "#9ab499" :brightWhite "#f0e3ba"}})
                ^js fit (FitAddon.)
                ;; Built from the window that owns the terminal, which may be a
                ;; detached view's: another window's observer can miss its resizes.
                observer (let [^js host (or (some-> @node .-ownerDocument .-defaultView) js/window)]
                           (js/Reflect.construct (aget host "ResizeObserver") #js [#(rf/dispatch [:terminal/fit key])]))]
            (.loadAddon terminal fit) (.open terminal @node)
            ;; Ghostty's open retitles the container as a second "Terminal
            ;; input" textbox; its hidden textarea is the real input.
            (.removeAttribute @node "role")
            (.setAttribute @node "aria-label" "Shell terminal")
            (swap! resources assoc key {:terminal terminal :fit fit :observer observer :node @node
                                        :input (.onData terminal #(rf/dispatch [:terminal/input key %]))})
            (.observe observer @node)
            ;; A note or error appearing above the screen moves it without
            ;; resizing it; the section around it does resize.
            (some->> (.-parentElement @node) (.observe observer))
            (rf/dispatch [:terminal/mount key])
            (rf/dispatch [:terminal/auto-open key workspace-id repo])))]
    (r/create-class
     {:display-name "Studio terminal"
      :component-did-mount
      (fn [_]
        ;; ghostty-web draws with the main window's document, animation frames
        ;; and DPR, so a detached view window renders with xterm.js instead.
        (if (and (= "ghostty" engine-id) (identical? js/window (some-> @node .-ownerDocument .-defaultView)))
          (-> (ghostty-init!)
              (.then #(when-not @disposed? (create! (get engines "ghostty")))
                     (fn [error]
                       (js/console.error "Ghostty terminal failed to start; using xterm.js" error)
                       (rf/dispatch [:terminal/set-engine "xterm" false]))))
          (create! (get engines "xterm"))))
      :component-will-unmount
      (fn [_]
        (reset! disposed? true)
        (when-let [{:keys [^js terminal ^js input ^js observer]} (get @resources key)]
          (.disconnect observer) (.dispose input) (.dispose terminal) (swap! resources dissoc key))
        (rf/dispatch [:terminal/unmount key]))
      :reagent-render
      (fn [_ _ _]
        [:div.studio-terminal__screen
         {:ref #(reset! node %) :aria-label "Shell terminal" :data-engine engine-id
          ;; A click focuses Ghostty's contenteditable container, which drops
          ;; inserted text (emoji picker, some IMEs); hand focus back to the
          ;; input textarea whenever the container itself takes it.
          :on-focus (fn [^js e]
                      (when (identical? (.-target e) (.-currentTarget e))
                        (some-> (get @resources key) focus!)))}])})))

(rf/reg-event-fx :terminal/fit (fn [_ [_ key]] {:terminal/fit key}))

(defn- launch-label [{:keys [kind session window pane]}]
  (if (= "tmux" (some-> kind name))
    (str "tmux " session (when window (str ":" window)) (when pane (str "." pane)))
    "login shell"))

(defn panel-key [workspace-id repo] (str (events/wire-id workspace-id) "/" (events/wire-id repo)))

(defn- status-label
  "What the session state means to the operator: an attached tmux client
  differs from a shell this view owns."
  [s]
  (let [tmux (tmux? s)]
    (case (:status s)
      "running" (cond (:native? s) "in the native pane" tmux "attached" :else "running")
      "opening" (if tmux "attaching" "starting")
      "closing" (if tmux "detaching" "ending")
      (cond (some? (:exit-code s)) "exited"
            (and tmux (:session-id s)) "detached"
            :else "not started"))))

(defn- launch-controls [key launch disabled?]
  (let [text-field (fn [id title k placeholder]
                     [inputs/<field> {:title title :for id}
                      [:input {:id id :value (get launch k) :placeholder placeholder :disabled disabled?
                               :auto-complete "off" :spell-check false :max-length 64
                               :on-change #(rf/dispatch [:terminal/launch-field key k (.. % -target -value)])}]])]
    [:div.studio-terminal__launch
     [inputs/<field> {:title "Launch" :for (str key "-kind")}
      [:select {:id (str key "-kind") :value (:kind launch) :disabled disabled?
                :on-change #(rf/dispatch [:terminal/launch-field key :kind (.. % -target -value)])}
       [:option {:value "shell"} "Login shell"]
       [:option {:value "tmux"} "tmux"]]]
     (when (= "tmux" (:kind launch))
       [:<>
        (text-field (str key "-session") "Session" :session "tolglow")
        (text-field (str key "-window") "Window" :window "current")
        (text-field (str key "-pane") "Pane" :pane "current")])]))

(defn- engine-control
  "Switching engines keeps the session: the view remounts and replays history."
  [key]
  (let [id (str key "-engine") current @(rf/subscribe [:terminal/engine])]
    [inputs/<field> {:title "Emulator" :for id}
     ;; Locked while a shell is opening: a remount would make its reply stale.
     [:select {:id id :value current :disabled (= "opening" (:status @(rf/subscribe [:terminal/state key])))
               :on-change #(rf/dispatch [:terminal/set-engine (.. % -target -value)])}
      (for [[value {:keys [label]}] engines] ^{:key value} [:option {:value value} label])]]))

(defn- description [s launch repo]
  ;; In tmux mode the login shell only runs the attach wrapper; panes use
  ;; tmux's own default-shell, so naming the login shell there would mislead.
  (let [shown (or (:launch s) (launch-request launch) launch)]
    (if (= "tmux" (some-> shown :kind name))
      (str "A tmux client on the Studio host, attached to " (launch-label shown)
           " in the " (events/wire-id repo) " worktree. Detach (Ctrl-P Ctrl-Q) leaves the session running.")
      (str (or (:shell s) "Your login shell") " in the " (events/wire-id repo)
           " worktree. Ending it hangs up the shell."))))

(defn- options-id [key] (str "terminal-options-" (str/replace key #"[^A-Za-z0-9_-]" "-")))

(defn toolbar
  "Title, state and session actions for the bar above the terminal. Launch
  settings sit in a non-modal popover so the terminal keeps the pane and live
  controls stay usable."
  [workspace-id repo]
  (let [key (panel-key workspace-id repo)
        s @(rf/subscribe [:terminal/state key])
        launch @(rf/subscribe [:terminal/launch key])
        active? (#{"opening" "running" "closing"} (:status s))
        ;; The live session's target while it runs; the selection otherwise.
        shown (or (when active? (:launch s)) (launch-request launch) launch)
        popover (options-id key)]
    [:div.studio-terminal__toolbar {:role "group" :aria-label "Terminal session"}
     [:span.studio-terminal__title
      [:span.studio-terminal__state {:data-status (:status s) :aria-hidden true}]
      [:strong.studio-terminal__name (launch-label shown)]
      [:span.studio-terminal__status (status-label s)]]
     (when (and (tmux? s) (= "running" (:status s)))
       [:kbd.studio-terminal__hint "Ctrl-P Ctrl-Q detaches"])
     [:button.button.studio-terminal__options {:data-icon "settings-2" :type "button" :popover-target popover
                                               :aria-label "Terminal launch options" :title "Launch options"}
      "Options"]
     [glass/<glass> {:class "studio-terminal__popover" :props {:id popover :popover "auto" :role "group" :aria-label "Launch settings"}}
      [launch-controls key launch (boolean active?)]
      [engine-control key]
      [:p.studio-terminal__about (description s launch repo)]
      [:button.button {:data-icon "octagon-x" :type "button" :disabled (not= "running" (:status s))
                       :title "Send an interrupt (^C) to the program in the terminal"
                       :on-click #(rf/dispatch [:terminal/input key "\u0003"])} "Send Ctrl-C"]]
     (when (and (native-pane?) (= "running" (:status s)))
       [:button.button {:data-icon "panel-bottom" :type "button" :aria-keyshortcuts "Control+`"
                        :title "Show this shell in the app's native Ghostty pane"
                        :on-click #(rf/dispatch [:terminal/open-native key])}
        "Native pane"])
     (if (#{"running" "closing"} (:status s))
       [:button.button {:data-icon (if (tmux? s) "square-arrow-out-up-right" "square") :type "button" :disabled (= "closing" (:status s))
                        :aria-keyshortcuts (when (tmux? s) "Control+P Control+Q")
                        :title (when (tmux? s) "Detach: Ctrl-P Ctrl-Q")
                        :on-click #(rf/dispatch [:terminal/close key])}
        (if (tmux? s) "Detach" "End shell")]
       ;; Ghostty mounts its view asynchronously (fonts, WASM); opening before
       ;; that would be invalidated by the mount's generation bump.
       [:button.button.primary {:data-icon "terminal" :type "button" :disabled (or (= "opening" (:status s)) (not (:mounted? s)))
                                :on-click #(rf/dispatch [:terminal/open key workspace-id repo])}
        (if (= "tmux" (:kind launch)) "Attach tmux" "Open shell")])]))

(defn panel [workspace-id repo]
  (let [key (panel-key workspace-id repo)
        s @(rf/subscribe [:terminal/state key])]
    [:section.studio-terminal {:aria-label "Terminal"}
     (when-let [query (output-query s)]
       (output/at query [:terminal/output key @(rf/subscribe [:terminal/token key]) (:cursor s)]))
     (when (:error s) [:p.form-error.studio-terminal__note {:role "alert"} (:error s)])
     (cond
       ;; Closing hangs up the PTY, so its exit status is the hangup, not the shell's.
       (= "closed" (:status s))
       (when (:session-id s)
         [:p.studio-terminal__note (if (tmux? s)
                                     "Detached. The tmux session keeps running."
                                     "Shell ended.")])
       (some? (:exit-code s)) [:p.studio-terminal__note "Process exited with code " (:exit-code s)])
     ;; Before the first session the screen is blank; say what starts one.
     (when (and (= "closed" (:status s)) (nil? (:session-id s)) (nil? (:exit-code s)) (nil? (:error s)))
       [:p.studio-terminal__idle
        (if (= "tmux" (:kind @(rf/subscribe [:terminal/launch key])))
          "No session yet. Attach tmux connects to the session set in Options."
          (str "No session yet. Open shell starts your login shell in the " (events/wire-id repo) " worktree."))])
     (let [engine-id @(rf/subscribe [:terminal/engine])]
       ^{:key (str key "/" engine-id)} [viewport key engine-id [workspace-id repo]])]))

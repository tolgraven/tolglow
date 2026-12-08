(ns tolglow.studio.views
  "Reagent views. Domain changes go through re-frame events; the app-db is the
  source of truth. WebGL and Neovim own only their isolated canvas surfaces."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [reagent.core :as r]
            [tolglow.studio.chat :as chat]
            [tolglow.studio.checkbox :as checkbox]
            [tolglow.studio.checkpoints :as checkpoints]
            [tolglow.studio.command-palette :as command-palette]
            [tolglow.studio.cue-pad-preview :as pad-preview]
            [tolglow.studio.cue-staging :as cue-staging]
            [tolglow.studio.pad-breath :as pad-breath]
            [tolglow.studio.composition-layers :as layers]
            [tolglow.studio.variable-blocks :as variable-blocks]
            [tolglow.studio.debug :as debug]
            [tolglow.studio.camera-controls :as camera-controls]
            [tolglow.studio.preview-playback :as playback]
            [tolglow.studio.airplay :as airplay]
            [tolglow.studio.room-window :as room-window]
            [tolglow.studio.view-tabs :as view-tabs]
            [tolglow.studio.panel-layout :as panel-layout]
            [tolglow.studio.panel-tiles :as panel-tiles]
            [tolglow.studio.block-builder :as block-builder]
            [tolglow.studio.ui.code-area :as code-area]
            [tolglow.studio.ui.glass :as glass]
            [tolglow.studio.ui.icons :as icons]
            [tolglow.studio.ui.knob :as knob]
            [tolglow.studio.ui.row :as row]
            [tolglow.studio.material-designer :as materials]
            [tolglow.studio.connections :as connections]
            [tolglow.studio.run-signals :as run-signals]
            [tolglow.studio.db-slice :as db-slice]
            [tolglow.studio.events :as events]
            [tolglow.studio.timeline-drop :as drop]
            [tolglow.studio.keyframe-editor :as keyframes]
            [tolglow.studio.knob-candidates :as knob-candidates]
            [tolglow.studio.knobs :as knobs]
            [tolglow.studio.knob-presets :as knob-presets]
            [tolglow.studio.agent-goals :as agent-goals]
            [tolglow.studio.agent-decisions :as agent-decisions]
            [tolglow.studio.reactive-editor :as reactive-editor]
            [tolglow.studio.effect-group-mixer :as effect-group-mixer]
            [tolglow.studio.fixture-library :as fixture-library]
            [tolglow.studio.fog-fields :as fog-fields]
            [tolglow.studio.rdm :as rdm]
            [tolglow.studio.interop :as interop]
            [tolglow.studio.clock :as clock]
            [tolglow.studio.rig-editor :as rig-editor]
            [tolglow.studio.rig-translation :as rig-translation]
            [tolglow.studio.spatial :as spatial]
            [tolglow.studio.spatial-preview :as spatial-preview]
            [tolglow.studio.video-strips :as video-strips]
            [tolglow.studio.shader-cues :as shader-cues]
            [tolglow.studio.video-surfaces :as video-surfaces]
            [tolglow.studio.modulation :as modulation]
            [tolglow.studio.navigation :as nav]
            [tolglow.studio.operator-history :as history]
            [tolglow.studio.page-routes :as pages]
            [tolglow.studio.parameter-widgets :as widgets]
            [tolglow.authoring.parameter-controls :as controls]
            [tolglow.studio.numeric-display :as numeric]
            [tolglow.studio.parameter-source :as sources]
            [tolglow.studio.param-visualization :as visualization]
            [tolglow.studio.projection :as projection]
            [tolglow.studio.waveform :as waveform]
            [tolglow.studio.repl :as repl]
            [tolglow.studio.performance :as performance]
            [tolglow.studio.lighting-scenes :as lighting-scenes]
            [tolglow.studio.lighting-policy :as lighting-policy]
            [tolglow.studio.personality :as personality]
            [tolglow.studio.autopilot :as autopilot]
            [tolglow.studio.timeline :as timeline]
            [tolglow.studio.workspace :as workspace]
            [tolglow.studio.auto-plan :as auto-plan]
            [tolglow.studio.rehearsal :as rehearsal]
            [tolglow.studio.translation-review :as translation-review]
            [tolglow.studio.zoom-preferences :as zoom-preferences]))

(defn- send! [event] (rf/dispatch event))

;; Controlled values must reach app-db before React restores the input after
;; its DOM event. Commands remain queued; their acknowledgements arrive later.
(defn- input! [event] (rf/dispatch-sync event))

(defn- set-ui! [path value] (input! [:studio/ui-set path value]))

(defn- input-value [event] (.. event -target -value))

(defn- checked? [event] (.. event -target -checked))

(defn- number-value [event]
  (let [value (js/parseFloat (input-value event))]
    (when (js/Number.isFinite value) value)))

(defn- label [value] (str/replace (if (keyword? value) (name value) (str value)) #"[-_]" " "))

(defn- find-id [items id] (some #(when (= (:id %) id) %) items))

;; Text, whatever the definition's :name holds: the show does not check
;; it, and a name that is a list would be read as markup by every view
;; that shows it.
(defn- display-name [item] (str (or (:name item) (label (:id item)))))

(defn- swatch [item] (widgets/swatch-css (or (:swatch item) "#a8b99a")))

(defn- color-style [item] {"--cue-color" (swatch item)})

(defn- hex-color [components]
  (str "#" (apply str (map (fn [n] (.padStart (.toString (js/Math.round (* 255 (max 0 (min 1 (or n 0)))) ) 16) 2 "0")) (take 3 components)))))

(defn- color-components [hex]
  (mapv #( / (js/parseInt (subs hex % (+ % 2)) 16) 255) [1 3 5]))

(defn- button [id text event & [class]]
  [:button {:id id :type "button" :class (or class "button") :data-icon (icons/label-icon text) :on-click #(send! event)} text])

(defn- import-selection! [event]
  (let [input (.-target event)]
    (when-let [file (aget (.-files input) 0)] (send! [:studio/import-file file]))
    (set! (.-value input) "")))

(defn- file-actions [mobile?]
  [:<>
   [button (if mobile? "mobile-export" "export-show") "Export show" [:studio/export] "text-button"]
   [button (if mobile? "mobile-restore-show" "restore-show") "Restore show" [:checkpoints/open] "text-button"]
   [:label.text-button.file-label {:data-icon "upload" :id (when mobile? "mobile-import")} "Import show"
    [:input.studio-file-input {:id (if mobile? "mobile-import-show" "import-show") :type "file"
                               :accept ".transit,.edn,application/transit+json" :on-change import-selection!}]]])

(defn- show-files
  "The sidebar's show file actions, behind one button: Studio autosaves the
  open show, so these are for moving a show between hosts and for restoring a
  checkpoint, not routine saving."
  []
  [:<>
   [:button.text-button.show-files__open {:data-icon "folder" :type "button" :popover-target "show-files"}
    "Show files"]
   [glass/<glass> {:class "show-files" :props {:id "show-files" :popover "auto" :role "group" :aria-label "Show files"}}
    [file-actions false]
    [:p.show-files__about "Studio saves this show automatically and keeps recent checkpoints. "
     "Export downloads a portable copy to open on another host; Restore show opens a checkpoint."]]])

(defn- reveal-nav-link! [^js link]
  (when link
    (let [rail (.-parentElement link)]
      (when (< (.-clientWidth rail) (.-scrollWidth rail))
        (let [link-box (.getBoundingClientRect link)
              rail-box (.getBoundingClientRect rail)
              left (- (.-left link-box) (.-left rail-box))
              right (- (.-right link-box) (.-right rail-box))]
          (cond
            (< left -0.5) (set! (.-scrollLeft rail) (+ (.-scrollLeft rail) (js/Math.floor left)))
            (> right 0.5) (set! (.-scrollLeft rail) (+ (.-scrollLeft rail) (js/Math.ceil right)))))))))

(defn- navigation-link [current {:keys [route label short-label icon shortcut]}]
  (let [current? (= route current)]
    [:a.nav-item {:href (nav/href route) :class (when current? "selected")
                  :data-view (name route) :aria-label label :title label
                  :aria-current (when current? "page")
                  :on-focus (fn [event]
                              (let [link (.-currentTarget event)]
                                (when (.matches link ":focus-visible") (reveal-nav-link! link))))
                  :ref (when current? reveal-nav-link!)}
     [:span.nav-icon {:aria-hidden true
                      :style {"--nav-icon" (str "url('/studio/icons/lucide/" (name icon) ".svg')")}}]
     [:span.nav-title label]
     [:span.nav-short {:aria-hidden true} (or short-label label)]
     [:span.nav-key {:aria-hidden true} shortcut]]))

(defn- navigation-rail [current]
  (r/with-let [rail (volatile! nil)
               reveal-current! (fn []
                                 (when-let [element @rail]
                                   (reveal-nav-link! (.querySelector element "a[aria-current=page]"))))
               viewport (volatile! nil)
               viewport-size (fn [^js window] [(.-innerWidth window) (.-innerHeight window)])
               viewport-resized! (fn [^js event]
                                   (let [[old-width old-height] @viewport
                                         [width height :as size] (viewport-size (.-currentTarget event))]
                                     (vreset! viewport size)
                                     ;; A coalesced width change can reset scrollLeft and report the original size.
                                     (when (or (not= width old-width) (= height old-height))
                                       (reveal-current!))))
               observer (when (exists? js/ResizeObserver)
                          (js/ResizeObserver. reveal-current!))
               bind-rail! (fn [element]
                            (when-let [window (some-> @rail .-ownerDocument .-defaultView)]
                              (.removeEventListener window "resize" viewport-resized!))
                            (vreset! rail element)
                            (when observer
                              (.disconnect observer)
                              (when element (.observe observer element)))
                            (when-let [window (some-> element .-ownerDocument .-defaultView)]
                              (vreset! viewport (viewport-size window))
                              (.addEventListener window "resize" viewport-resized!)))]
    [:nav {:aria-label "Studio views" :ref bind-rail!}
     (for [link pages/navigation]
       ^{:key (:route link)} [navigation-link current link])]))

(def ^:private sidebar-paths [[:ui :view] [:connection :connected?] [:show :status :output :type]])

(defn- sidebar [db]
  (let [{:keys [ui connection]} db]
    [:aside.sidebar
     [:a.brand {:href (nav/href :home) :aria-label "Tolglow studio home"}
      [:span.brand-mark "t" [:span "g"]] [:span "tolglow" [:small "LIGHT IN MOTION"]]]
     [navigation-rail (:view ui)]
     [:div.sidebar-bottom
      [:div.connection [:i#connection-dot {:class (if (:connected? connection) "connected" "failed")}]
       [:span#connection-label (if (:connected? connection) "Studio connected" "Connecting to studio")]]
      [:div#output-status.muted.small
       (case (some-> (get-in db [:show :status :output :type]) name)
         "art-net" "Art-Net output enabled"
         "ola" "OLA output enabled"
         "sacn" "sACN output enabled"
         "routes" "Routed output enabled"
         "Local studio · preview")]
      [show-files]]]))

(def ^:private topbar-paths [[:ui :view] [:show :transport] [:show :master] [:show :blackout?] [:show :rig :name]])

(defn- topbar [db]
  (let [show (:show db) ui (:ui db) playing? (get-in show [:transport :playing?] true)
        master (:master show 1)]
    [:header.topbar
     [:div.session-title [:span.eyebrow "STUDIO / " [:span#view-label (str/upper-case (name (:view ui :perform)))]]
      [:span#session-title (or (get-in show [:rig :name]) "Night studies")]]
     [:div.transport-group
      [:button#transport.icon-button {:aria-label (if playing? "Pause transport" "Play transport")
                                      :title "Play / pause transport"
                                      :on-click #(send! [:studio/command "transport/set" {:transport {:playing? (not playing?)}}])}
       [:span.transport-symbol {:class (if playing? "pause" "play") :aria-hidden true}]]
      [:label.bpm-label
       [numeric/number-input {:id "bpm" :type "number" :min 1 :max 999 :value (get-in show [:transport :bpm] 120)
                    :aria-label "Tempo in beats per minute"
                    :on-change #(when-let [value (number-value %)]
                                  (send! [:studio/command "transport/set" {:transport {:bpm value}}]))}]
       [:span "BPM"]] [:span#beat-pulse.beat-pulse {:aria-hidden true}]]
     [:label.master-control [:span "MASTER"]
      [:input#master {:type "range" :min 0 :max 1 :step 0.01 :value master
                      :aria-label "Master intensity" :on-change #(when-let [value (number-value %)] (input! [:studio/master value]))}]
      [:output#master-value (str (js/Math.round (* 100 master)) "%")]]
     [:button#open-operator-history.button.operator-history-open
      {:data-icon "history" :type "button" :aria-label "Open operator history" :aria-haspopup "dialog"
       :on-click #(send! [:operator-history/open])} "History"]
     [:button#open-repl.icon-button.repl-open {:aria-label "Open Clojure REPL" :title "Clojure REPL · Ctrl+`"
                                              :on-click #(send! [:repl/toggle])} ">_"]
     [:button#blackout.blackout {:aria-pressed (boolean (:blackout? show))
                                :on-click #(send! [:studio/command "blackout/set" {:value (not (:blackout? show))}])}
      [:span {:aria-hidden true} "●"] " Blackout"]]))

(defn- heading [title & [action]]
  [:div.view-heading [:h1 title] action])

(defn- duration-control [id title value unit on-change & [allow-zero?]]
  (let [steps (cond->> (remove zero? (get knob/musical-steps unit (get knob/musical-steps "beats")))
                allow-zero? (cons 0))]
    [:label [:span.duration-name title]
     [:span.duration-control
      [knob/<step-knob> {:id id :value value :unit unit :steps steps :min (if allow-zero? 0 0.001)
                         :label title :entry-label (str title " value")
                         :on-change #(on-change % nil)}]
      [:select {:id (str id "-unit") :aria-label (str title " unit") :value unit
                :on-change #(on-change nil (input-value %))}
       [:option {:value "beats"} "Beats"] [:option {:value "bars"} "Bars"]
       [:option {:value "phrases"} "Phrases"] [:option {:value "ms"} "Milliseconds"]]]]))

(defn- slot-duration [slot]
  (or (some (fn [[k v]] (when (#{:beats :bars :phrases :ms} k) [v (name k)])) (:duration slot))
      (when-let [ms (:duration-ms slot)] [ms "ms"])
      [4 "beats"]))

(defn- cue-cell [db page x y colors]
  (r/with-let [pressed (volatile! #{})
               finish! (fn [action id]
                         (vswap! pressed disj id)
                         (if (= action :studio/gesture-up) (drop/finish! id) (drop/cancel! id))
                         (send! [action id]))]
    (let [show (get-in db [:server-projection :view]) ui (:ui db)
          page-id (when page (projection/presentation (:id page)))
          recent? (events/recent-page? db page-id)
          typed-cue-id (:cue-id (some #(when (and (= x (:x %)) (= y (:y %))) %) (:cells page)))
          cue-id (when typed-cue-id (events/wire-id typed-cue-id))
          cue (find-id (:cues show) typed-cue-id)
          cue-name (when cue (events/wire-id (display-name cue)))
          preview (or (get colors typed-cue-id) (get colors cue-id))
          active (filter #(= typed-cue-id (:cue-id %)) (:instances show))
          queued? (and cue (some #(= typed-cue-id (:cue-id %)) (:pending-cue-launches show)))
          state (pad-breath/pad-state active queued?)
          cell {:cue-id cue-id :typed-cue-id typed-cue-id :cue-name cue-name
                :x x :y y :page-id page-id :typed-page-id (:id page)
                :owner (select-keys show [:runtime-id :epoch])}
          start! (fn [id x y]
                   (vswap! pressed conj id)
                   (send! [:studio/gesture-down (assoc cell :pointer-id id :client-x x :client-y y)]))
          down (fn [event]
                 (when (and (or cue (not recent?))
                            (or (= 0 (.-button event)) (= "touch" (.-pointerType event))))
                   (.setPointerCapture (.-currentTarget event) (.-pointerId event))
                   (start! (.-pointerId event) (.-clientX event) (.-clientY event))
                   ;; A pad that launches on release can be dragged onto the
                   ;; timeline instead; a held pad already fired on press.
                   (when (and cue (not (:edit? ui)) (not= "held" (events/press-mode db cue-id)))
                     (drop/begin! (.-pointerId event)
                                  {:kind :cue :cue-id cue-id :label cue-name
                                   :color (if preview (widgets/color-css preview) (get (color-style cue) "--cue-color"))
                                   ;; The presented cue, as the posted launch reads it.
                                   :duration (:duration (events/cue db cue-id)) :duration-ms (:duration-ms (events/cue db cue-id))}
                                  (.-clientX event) (.-clientY event) (.-pointerType event)))))]
      [:button.cue-cell
       {:class (str (when-not cue "empty ") (pad-breath/pad-classes state)
                    (when (and (:edit? ui) (not recent?)) "editing"))
        :style (when cue (if preview {"--cue-color" (widgets/color-css preview)} (color-style cue)))
        :data-preview (when preview "live") :data-x x :data-y y :data-cue-id (or cue-id "")
        :disabled (not (get-in db [:connection :connected?]))
        :aria-label (str (or cue-name "Empty cell") ", column " (inc x) ", row " (inc y)
                         (cond (:held state) ", held" (:running state) ", running"
                               (:releasing state) ", releasing")
                         (when queued? ", queued"))
        :aria-pressed (boolean (seq active)) :on-pointer-down down
        :on-pointer-move (fn [event]
                          (drop/move! (.-pointerId event) (.-clientX event) (.-clientY event))
                          (send! [:studio/gesture-move {:pointer-id (.-pointerId event) :client-x (.-clientX event)
                                                        :client-y (.-clientY event)}]))
        :on-pointer-up #(finish! :studio/gesture-up (.-pointerId %))
        :on-pointer-cancel #(finish! :studio/gesture-cancel (.-pointerId %))
        :on-lost-pointer-capture #(finish! :studio/gesture-cancel (.-pointerId %))
        :on-context-menu (fn [event] (.preventDefault event)
                           (finish! :studio/gesture-cancel (.-pointerId event))
                           (when-not recent? (send! [:studio/open-actions cell])))
        :on-key-down (fn [event]
                       (cond
                         (contains? #{"ArrowLeft" "ArrowRight" "ArrowUp" "ArrowDown"} (.-key event))
                         (let [[dx dy] (get {"ArrowLeft" [-1 0] "ArrowRight" [1 0]
                                            "ArrowUp" [0 -1] "ArrowDown" [0 1]} (.-key event))
                               selector (str "[data-x=\"" (max 0 (min 7 (+ x dx)))
                                             "\"][data-y=\"" (max 0 (min 7 (+ y dy))) "\"]")]
                           (.preventDefault event)
                           (when-let [target (.querySelector (.closest (.-currentTarget event) "#cue-grid") selector)]
                             (.focus target)))
                         (or (= "ContextMenu" (.-key event)) (and (= "F10" (.-key event)) (.-shiftKey event)))
                         (do (.preventDefault event) (when-not recent? (send! [:studio/open-actions cell])))
                         (and (#{" " "Enter"} (.-key event)) (not (.-repeat event)))
                         (do (.preventDefault event)
                             (start! "keyboard" 0 0))))
        :on-key-up (fn [event] (when (#{" " "Enter"} (.-key event))
                                  (.preventDefault event) (finish! :studio/gesture-up "keyboard")))
        :on-blur #(finish! :studio/gesture-cancel "keyboard")}
       (if cue
         [:<> [:span.cue-index (str (inc y) "." (inc x))] [:span.cue-dot]
          [:span.cue-name cue-name]
          [:span.cue-category (if queued? "Queued" (or (some-> (:category cue) events/wire-id) "CUE"))]]
         (when-not recent? "+"))])
    (finally
      ;; The browser can send loss of pointer capture to the document after removal.
      (doseq [id @pressed] (send! [:studio/gesture-cancel id])))))

(defn- pad-breath-wanted?
  "Whether any pad on this page breathes, blinks or flashes, so the shared
  clock only runs while something on screen needs it."
  [db page]
  (let [show (get-in db [:server-projection :view])
        cue-ids (set (keep :cue-id (:cells page)))]
    (boolean (or (some #(and (contains? cue-ids (:cue-id %))
                             (contains? #{"running" "releasing"} (some-> (:phase %) events/wire-id)))
                       (:instances show))
                 (some #(contains? cue-ids (:cue-id %)) (:pending-cue-launches show))))))

(defn queued-cues [db]
  (let [{:keys [cues pending-cue-launches]} (:show db)]
    (when (seq pending-cue-launches)
      [:section.queued-launches {:aria-label "Queued cue launches"}
       [:strong "Queued launches"]
       [:ul
        (for [{:keys [command-id cue-id due-beat] :as launch} pending-cue-launches
              :let [cue-name (or (some-> (find-id cues cue-id) display-name) (label cue-id))]]
          ^{:key command-id}
           [:li {:data-launch-id command-id}
           [:span (str cue-name " · beat " (numeric/number-label due-beat))]
           (when (events/owns-cue-launch? db launch)
             [:button.text-button {:data-icon "x" :type "button" :aria-label (str "Cancel queued " cue-name)
                                   :disabled (not (get-in db [:connection :connected?]))
                                   :on-click #(send! [:studio/cancel-queued-cue command-id])} "Cancel"])])]])))

(defn- ramp-target-label [to]
  (if (number? to) (numeric/number-label to) (str to)))

(defn- held-destination-label [{:keys [target instance-id param variable]}]
  (case (events/wire-id target)
    "param" (str instance-id " " (events/wire-id param))
    "opacity" (str instance-id " opacity")
    "variable" (str "variable " (events/wire-id variable))
    (str (events/wire-id target))))

(defn- agent-present?
  "Holds matter only while an agent works the show: this tab's chat has a
  conversation, or an agent posted something the schedule lists."
  [db {:keys [upcoming ramps recent]}]
  (boolean (or (get-in db [:chat :conversation-id]) (get-in db [:chat :running?])
               (some #(= "agent" (events/wire-id (get-in % [:source :adapter]))) (concat upcoming ramps recent)))))

(defn scheduled-events
  "Beat-clock schedule from the shared :schedule projection (docs/scheduler.md):
  pending scheduled events and running ramps, each cancellable by event ID,
  and, while an agent works the show, the controls a performer holds against
  agents (#854) in a collapsed list, each clearable."
  [db]
  (let [schedule (get-in db [:show :schedule])
        {:keys [upcoming ramps]} schedule
        holds (when (agent-present? db schedule) (:holds schedule))
        ;; Ramp progress follows the per-frame clock; only this list re-renders.
        show (clock/with-clock (:show db) (when (seq ramps) @(rf/subscribe [:studio/clock])))
        ms? (fn [ramp] (= "ms" (events/wire-id (:unit ramp))))
        ;; The projection is stable; live progress comes from the transport clock.
        progress (fn [{:keys [start end] :as ramp}]
                   (let [now (if (ms? ramp) (:time-ms show) (get-in show [:transport :beat]))]
                     (if (and (number? now) (number? start) (number? end) (< start end))
                       (max 0 (min 1 (/ (- now start) (- end start)))) 0)))
        ;; An :ms ramp ends on the owner's millisecond clock, not on a beat.
        ending (fn [{:keys [end] :as ramp}]
                 (cond
                   (not (ms? ramp)) (str "by beat " (numeric/number-label end))
                   (and (number? end) (number? (:time-ms show)))
                   (str "in " (numeric/number-label (/ (max 0 (- end (:time-ms show))) 1000)) " s")
                   :else "on the millisecond clock"))
        scheduled (filterv #(= "scheduled" (events/wire-id (:origin %))) upcoming)
        connected? (get-in db [:connection :connected?])
        cancel! (fn [event-id] #(send! [:studio/command "schedule/cancel" {:event-ids [event-id]}]))
        ;; Who posted each entry (#930), from the same :source the REPL reads.
        poster (fn [source]
                 (let [{:keys [kind label]} (events/source-poster (:session db) source)]
                   [:span.event-poster.small.muted {:data-poster kind} (str "by " label)]))]
    (when (or (seq scheduled) (seq ramps) (seq holds))
      [:section.queued-launches.scheduled-events {:aria-label "Scheduled events"}
       [:strong "Scheduled"]
       [:ul
        (for [{:keys [event-id label op due-beat category source]} scheduled
              :let [title (or label (events/wire-id op))]]
          ^{:key (str "event-" event-id)}
          [:li {:data-event-id event-id :data-category (events/wire-id category)}
           [:span (str title " · beat " (numeric/number-label due-beat))]
           (poster source)
           [:button.text-button {:data-icon "x" :type "button" :aria-label (str "Cancel scheduled " title)
                                 :disabled (not connected?) :on-click (cancel! event-id)} "Cancel"]])
        (for [{:keys [event-id label to destination source] :as ramp} ramps
              :let [title (or label event-id)]]
          ^{:key (str "ramp-" event-id "-" (pr-str destination))}
          [:li {:data-ramp-id event-id}
           [:span (str title " → " (ramp-target-label to) " " (ending ramp))]
           (poster source)
           [:progress {:max 1 :value (progress ramp) :aria-label (str title " progress")}]
           [:button.text-button {:data-icon "square" :type "button" :aria-label (str "Stop ramp " title)
                                 :disabled (not connected?) :on-click (cancel! event-id)} "Stop"]])
        ;; Agents stay off these until the performer lets go and the grace ends.
        (when (seq holds)
          [:li.agent-holds
           [:details
            [:summary (str "Held from agents (" (count holds) ")")]
            [:ul
             (for [{:keys [destination until-beat touched?]} holds
                   :let [title (held-destination-label destination)]]
               ^{:key (str "hold-" (pr-str destination))}
               [:li.agent-hold {:data-held (events/wire-id (:target destination))}
                [:span (str "Held from agents: " title
                            (if (or touched? (not (number? until-beat)))
                              " · while touched"
                              (str " · until beat " (numeric/number-label until-beat))))]
                [:button.text-button {:data-icon "eraser" :type "button" :aria-label (str "Clear hold on " title) :disabled (not connected?)
                                      :on-click #(send! [:studio/command "holds/clear" {:destination destination}])}
                 "Clear"]])]
            [:button.text-button {:data-icon "eraser" :type "button" :aria-label "Clear every hold" :disabled (not connected?)
                                  :on-click #(send! [:studio/command "holds/clear" {}])}
             "Clear all"]]])]])))

(defn- live-clock-driver
  "Feed the pad clock the committed transport with its per-frame beat. Only
  this invisible component follows each frame."
  [generation animate?]
  [pad-breath/clock-driver @(rf/subscribe [:studio/transport]) generation animate?])

(def ^:private cue-grid-paths
  "What the cue grid, its cells, queued launches and scheduled events read.
  Instances keep only the fields a pad shows, so a parameter edit leaves the
  grid's slice equal."
  [[:ui :page-id] [:ui :typed-page-id] [:ui :edit?] [:ui :full-grid?] [:ui :launch-mode] [:ui :launch-grid]
   [:ui :view] [:ui :recent-page?]
   [:chat :conversation-id] [:chat :running?]
   [:server-projection :view :pages] [:server-projection :view :recent-page] [:server-projection :view :cues]
   {:path [:server-projection :view :instances] :select [:id :cue-id :phase :launch-mode]}
   [:server-projection :view :pending-cue-launches] [:server-projection :view :runtime-id]
   [:server-projection :view :epoch] [:server-projection :view :held-blackout-cue-ids]
   [:show :recent-page] [:show :cues] [:show :pending-cue-launches] [:show :schedule] [:show :transport-generation]
   [:show :status :response-sample-faults]
   [:connection :connected?] [:session]])

(defn- cue-grid [db]
  (let [view (get-in db [:server-projection :view]) ui (:ui db)
        authored-pages (:pages view)
        recent-page (:recent-page view)
        pages (cond-> (vec authored-pages) recent-page (conj recent-page))
        selected-recent (when (events/selected-recent-page db) recent-page)
        matching (filter #(= (events/wire-id (:id %)) (:page-id ui)) authored-pages)
        page (or selected-recent (find-id matching (:typed-page-id ui)) (first matching) (first authored-pages))
        rows (performance/visible-cue-rows page (or selected-recent (:edit? ui) (:full-grid? ui)))]
    [:section.cue-panel.panel {:aria-label "Cue performance grid"}
     [:div.panel-top
      [:div#page-tabs.page-tabs {:aria-label "Cue pages"}
       (for [item pages]
         ^{:key (pr-str (:id item))} [:button.page-tab {:class (when (= (:id item) (:id page)) "selected")
                                                       :on-click #(send! [:studio/set-page (projection/presentation (:id item)) (:id item)])}
                                     (events/wire-id (display-name item))])]
      [:button#add-page.icon-button {:data-icon "plus" :title "Create cue page" :aria-label "Create cue page" :on-click #(send! [:studio/add-page])}]]
     [:div.grid-toolbar [:span#cue-count.muted.small (str (count (:cells page)) " cues / 64 slots")]
      [:div#launch-modes.segmented {:role "group" :aria-label "Cue launch behavior"}
       (for [[mode title] [["toggle" "Toggle"] ["one-shot" "One-shot"] ["held" "Hold"]]]
         ^{:key mode} [:button {:data-mode mode :class (when (= mode (:launch-mode ui)) "selected")
                                :aria-pressed (= mode (:launch-mode ui))
                                :on-click #(send! [:studio/set-launch mode])} title])]
      [:label.launch-grid {:for "launch-grid"}
       [:span "Launch grid"]
       [:select#launch-grid {:value (:launch-grid ui "off") :on-change #(set-ui! [:launch-grid] (input-value %))}
        (for [[choice title] events/launch-grids]
          ^{:key choice} [:option {:value choice} title])]]
      (when-not selected-recent
        [:button#edit-grid.edit-button {:data-icon "pencil" :aria-pressed (boolean (:edit? ui)) :on-click #(send! [:studio/toggle-edit])} "Edit grid"])]
     [:div.cue-grid-scroll
      [pad-preview/grid (:id page) rows (and (not selected-recent) (= :perform (:view ui))
                                             (get-in db [:connection :connected?]))
       cue-cell db page]
      [live-clock-driver (get-in db [:show :transport-generation])
       (and (= :perform (:view ui)) (pad-breath-wanted? db page))]]
     [queued-cues db]
     [scheduled-events db]
     [:div.grid-footer [:span#gesture-hint (cond (and (:edit? ui) (not selected-recent)) "Choose a cell to edit its actions."
                                               (and (= "held" (:launch-mode ui)) (not= "off" (:launch-grid ui)))
                                               "Hold through the grid boundary to play. Release to cancel or fade out."
                                               (= "held" (:launch-mode ui)) "Hold a cue to play it. Release to fade it out."
                                               selected-recent "Tap to play."
                                               :else "Tap to play. Long-press for cue actions.")]
      (when-not selected-recent
        [:button.text-button {:type "button" :aria-pressed (boolean (or (:edit? ui) (:full-grid? ui))) :disabled (boolean (:edit? ui))
                             :on-click #(set-ui! [:full-grid?] (not (:full-grid? ui)))}
         (cond (:edit? ui) "64 slots while editing" (= rows 8) "Compact grid" :else "All 64 slots")])
      [button "end-all" "Release all" [:studio/end-all] "text-button"]]]))

(defn- parameter-control [instance parameter schema & [handlers options]]
  (let [value (get-in instance [:params parameter] (:default schema))
        choices (:choices schema)
        ;; The shared control projection names the control family, as the
        ;; Live parameter device reads it (#625).
        type (name (controls/control-type schema @(rf/subscribe [:waveform/catalog])))
        shapes (when (= "shape" type) (waveform/shape-choices schema))
        change! (or (:change handlers) #(input! [:studio/param-set (:id instance) parameter %]))
        component! (or (:component handlers) #(input! [:studio/param-component (:id instance) parameter %1 %2]))
        source (when-not handlers (sources/reading instance parameter))
        overlay (if (and source (some? (:effective-value source))) (:effective-value source)
                  (when-not handlers @(rf/subscribe [:performance/parameter-overlay (:id instance) parameter])))
        bounds (:bounds schema) title (controls/title parameter schema)
        ;; The shared description chooses the widget (#655): a declared fader
        ;; is vertical in the strip and in detail.
        fader? (= :fader (controls/widget schema))
        skin @(rf/subscribe [:ui/knob-skin])
        ;; A driven parameter shows its plot below the control. On a slot
        ;; grid (#795) the bank draws plots below the grid instead, so a card
        ;; never grows when a source starts driving it.
        visual? (and (not (:slot-grid? options)) (sources/driven? instance parameter) (not (:strip? options))
                     (#{"number" "integer" "vector" "color" "range"} type)
                     (or (not (:compact? options)) (visualization/spatial-kind schema)))
        ;; Every card of one widget type takes the same standard slot (#795).
        description (controls/control parameter schema @(rf/subscribe [:waveform/catalog]))]
    [:div.param-row (merge {:data-param (name parameter) :class (when (:strip? options) "strip-control")
                            :data-control (name (or (:widget description) (:type description)))
                            :data-slot (name (:slot description))}
                           (:slot-attrs options))
     [:label [:span title] [:output (cond (= "gradient" type) (str (count value) (if (= 1 (count value)) " stop" " stops"))
                                          (vector? value) (str/join ", " (map #(numeric/number-label schema %) value))
                                          :else (widgets/value-label schema value))]]
     (case type
       ;; Stops are edited from the REPL, definitions or the scheduler (#529);
       ;; the row shows the ramp and says when outputs sample fewer stops (#689).
       "gradient" [:div.param-gradient
                   [widgets/color-view value {:schema schema}]
                   (when-let [{:keys [from to]} (get-in instance [:gradient-reductions parameter])]
                     [:span.gradient-reduced {:role "status"}
                      (str "Outputs sample " to " evenly spaced stops of " from)])]
       "waveform" [waveform/picker (:id instance) parameter schema value change!
                   {:params (:params instance) :live? (nil? handlers)}]
       "shape" [widgets/shape-picker title shapes value change!]
       "choice" (let [selected (or (first (keep-indexed #(when (= value (:value %2)) %1) choices)) 0)]
                  [:select {:aria-label title :value selected :on-change #(change! (:value (get choices (js/parseInt (input-value %) 10))))}
                   (for [[index choice] (map-indexed vector choices)]
                     ^{:key index} [:option {:value index} (or (:label choice) (label (:id choice)) (str (:value choice)))])])
       "boolean" [checkbox/input {:aria-label title :checked (boolean value) :on-change #(change! (checked? %))}]
       "enum" (let [choices (vec (or (:values schema) (:options schema)))
                    selected (or (first (keep-indexed #(when (= value %2) %1) choices)) 0)]
                [:select {:aria-label title :value selected :on-change #(change! (get choices (js/parseInt (input-value %) 10)))}
                 (for [[index item] (map-indexed vector choices)] ^{:key index} [:option {:value index} (label item)])])
       "color" [:input {:type "color" :aria-label title :value (hex-color (widgets/color-components value))
                         :on-change #(change! (cond-> (color-components (input-value %))
                                               (and (vector? value) (= 4 (count value))) (conj (nth value 3))))}]
       "vector" (if (#{:xy :xyz :rings} (controls/compound-widget schema))
                  [widgets/vector-compound
                   {:title title :schema schema :values (if (sequential? overlay) overlay value) :base value :skin skin
                    :set-component! component!
                    :set! (if handlers
                            #(doseq [[index n] %] (component! index n))
                            #(input! [:studio/param-components (:id instance) parameter % value]))
                    :key! (if handlers
                            (:component-key handlers)
                            #(input! [:studio/param-component-key (:id instance) parameter %2 %1 %3 value]))}]
                  [widgets/vector-control title schema value component!])
       "range"
       [:div.param-vector
        (for [index (range (or (:size schema) (count value)))]
          ^{:key index} [numeric/number-input {:display-schema schema :type "number" :step "any" :value (get value index 0)
                                 :min (first bounds) :max (second bounds)
                                 :aria-label (str title " component " (inc index))
                                 :on-change #(when-let [n (number-value %)]
                                               (component! index n))}])]
       (if (widgets/numeric-range schema)
         [:div.parameter-number-layout {:data-widget (if fader? "fader" "rotary")}
          (let [key-change (or (:key-change handlers) #(input! [:studio/param-key (:id instance) parameter schema %]))]
            (if fader?
              [widgets/vertical-fader schema (or value 0) change!
               {:name title :base-value value :effective-value overlay :key-change key-change :skin skin}]
              [widgets/rotary-control schema (or value 0) change!
               {:name (str title " rotary") :base-value value :effective-value overlay
                :strip? (:strip? options) :skin skin :key-change key-change}]))
          [:div.parameter-number-fields
           (when-not fader?
             [numeric/number-input {:type "range" :aria-label title :value (or value 0)
                            :min (first bounds) :max (second bounds)
                            :step (controls/input-step schema)
                            :on-change #(when-let [n (number-value %)] (change! n))}])
           (when-not (:compact? options)
             [numeric/number-input {:class "numeric-exact" :display-schema schema :type "number" :aria-label (str title " exact value") :value (or value 0)
                            :min (first bounds) :max (second bounds) :step (if (= "integer" type) 1 "any")
                            :on-change #(when-let [n (number-value %)] (change! n))}])]]
         [numeric/number-input {:display-schema schema :type "number" :aria-label title :value (or value 0) :step (if (= "integer" type) 1 "any")
                        :on-change #(when-let [n (number-value %)] (change! n))}]))
     (when (and (nil? handlers) (:id instance)) [sources/trigger (:id instance) parameter title source nil (:source-mount options)])
     (when visual?
       [sources/result-visual visualization/studio instance parameter schema])]))

(defn- preview-film-controls [settings]
  [:details.preview-film
   [:summary "Image"]
   (for [[key label high step default] [[:exposure "Exposure" 3 0.01 0.85]
                                         [:bloom "Bloom" 2 0.01 0.28]
                                         [:grain "Grain" 0.08 0.001 0.0015]]]
     ^{:key key}
     [:label label
      [:input {:type "range" :min 0 :max high :step step :value (get settings key default)
               :aria-label (str "Preview " label)
               :on-change #(when-let [v (number-value %)] (input! [:studio/preview-setting key v]))}]])])

(defn- scene-draft-banner [db]
  (when-let [{:keys [id revision operations status pending? connected? preview] :as control} (events/scene-draft-control db)]
    (let [busy? (or pending? (not connected?))
          scheduled? (= :scheduled status)]
      (cond
        (= :translation (:kind preview))
        ;; A cross-rig translation (#889) auditions on its own rig; the review panel ends it.
        [:div.scene-draft-banner {:role "status" :aria-label "Room draft audition" :data-draft-id id}
         [:div [:strong "Translation audition"]
          [:span.small.muted (str " · onto " (some-> (:target preview) name) (events/scene-draft-note control))]
          [:p.small.muted "Auditioning on the target rig. This Room draws the live rig, so it keeps the live show. Live output is unchanged."]]
         [:div.button-row
          [:button.text-button {:data-icon "square" :type "button" :disabled busy?
                                :on-click #(send! [:studio/scene-draft-discard])} "Stop audition"]]]

        preview
        ;; A generated knob candidate (#667) auditions here; it is kept or discarded from its panel.
        [:div.scene-draft-banner {:role "status" :aria-label "Room draft audition" :data-draft-id id}
         [:div [:strong "Suggested multi-param"]
          [:span.small.muted (str " · " (:name preview) " at " (.toFixed (js/Number (:value preview)) 2)
                                  (events/scene-draft-note control))]
          [:p.small.muted "The Room shows the suggested multi-param. Keep or discard it under Multi-params; live output is unchanged."]]
         [:div.button-row
          [:button.text-button {:data-icon "square" :type "button" :disabled busy?
                                :on-click #(send! [:studio/scene-draft-discard])} "Stop audition"]]]

        :else
      [:div.scene-draft-banner {:role "status" :aria-label "Room draft audition" :data-draft-id id}
       [:div [:strong "Draft audition"]
        [:span.small.muted (str " · " id " · revision " revision " · " operations " staged"
                                (events/scene-draft-note control))]
        [:p.small.muted (if (#{:stale :error} status)
                          "The Room shows the live show. Live output is unchanged."
                          "The Room shows this draft. Live output is unchanged until you apply it.")]]
       [:div.button-row
        [:button.button.primary {:data-icon "check" :type "button" :disabled (or busy? scheduled? (#{:stale :error} status))
                                 :on-click #(send! [:studio/scene-draft-apply nil])} "Apply"]
        [:button.button {:data-icon "check" :type "button" :disabled (or busy? scheduled? (#{:stale :error} status))
                         :on-click #(send! [:studio/scene-draft-apply {:bars 1}])} "Apply on next bar"]
        [:button.text-button {:data-icon "circle-x" :type "button" :disabled busy?
                              :on-click #(send! [:studio/scene-draft-discard])} "Discard"]]]))))

(def ^:private room-paths
  [[:ui :view] [:ui :preview-expanded?] [:ui :room-window] [:ui :panel-layout] [:ui :fullscreen-preview-controls?]
   [:ui :preview-controls?] [:ui :preview-settings] [:ui :preview-lights] [:ui :fog] [:ui :window-tiers] [:show :rig :fixtures] [:show :output :atmosphere] [:server-projection :view :scene-draft]
   [:scene-draft-request] [:connection :connected?]])

(rf/reg-sub ::room-input (fn [db _] (interop/room-input (events/room-show db))))

;; The rig's fog cue, recomputed only when the cue or effect lists change.
;; Name and id only, so the Fog button re-renders when the choice changes.
(rf/reg-sub ::show-cues (fn [db _] (get-in db [:show :cues])))

(rf/reg-sub ::show-effects (fn [db _] (get-in db [:show :effects])))

(rf/reg-sub ::fog-cue :<- [::show-cues] :<- [::show-effects]
  (fn [[cues effects] _] (some-> (events/fog-cue-of cues effects) (select-keys [:id :name]))))

(rf/reg-sub ::spatial-settings (fn [db _] (get-in db [:server-projection :view :settings :spatial])))

(defn room-scene
  "The Perform Room. Its structural input changes with each show revision, so
  only this component, not the panel's controls, follows it."
  []
  [spatial-preview/scene @(rf/subscribe [::room-input]) @(rf/subscribe [::spatial-settings]) :perform])

(defn- preview-panel [db]
  [:section#preview-panel.preview-panel.panel {:aria-label "Live fixture preview"
                                              :class (when (get-in db [:ui :preview-expanded?]) "expanded")}
   [:div.panel-top [:div [:span.section-label "THE ROOM"] [:span#fixture-count.muted.small (str (count (get-in db [:show :rig :fixtures])) " fixtures")]]
    [:div.preview-size-controls
     (when (or (= :perform (get-in db [:ui :view])) (room-window/popped? db))
       [:<> [room-window/controls db] [playback/control "preview"] [airplay/control "preview"]])
     [:button.text-button.preview-fullscreen-tools
      {:data-icon "sliders-horizontal" :type "button" :aria-pressed (boolean (get-in db [:ui :fullscreen-preview-controls?]))
       :on-click #(set-ui! [:fullscreen-preview-controls?] (not (get-in db [:ui :fullscreen-preview-controls?])))} "Controls"]
     (when-not (or (room-window/popped? db) (panel-layout/active-layout db))
       [:button.text-button.preview-expand-control {:data-icon (if (get-in db [:ui :preview-expanded?]) "shrink" "expand")
                                                    :type "button" :aria-pressed (boolean (get-in db [:ui :preview-expanded?]))
                              :on-click #(send! [:studio/preview-expand])} (if (get-in db [:ui :preview-expanded?]) "Compact" "Expand")])
     [:button.icon-button {:data-icon "maximize" :type "button" :aria-label "Fullscreen preview" :title "Fullscreen preview"
                            :on-click #(input! [:studio/preview-fullscreen])}]]]
   [scene-draft-banner db]
   [room-scene]
   [camera-controls/controls]
   (when (get-in db [:ui :preview-controls?])
     [:div.preview-settings
      [:label "Work light"
       [:input {:type "range" :min 0 :max 1 :step 0.01 :aria-label "Preview work light"
                 :value (get-in db [:ui :preview-settings :worklight] 0.12)
                 :on-change #(when-let [value (number-value %)] (input! [:studio/preview-setting :worklight value]))}]]
      [:select {:aria-label "Preview quality" :value (get-in db [:ui :preview-settings :quality] "auto")
                 :on-change #(input! [:studio/preview-setting :quality (input-value %)])}
       [:option {:value "auto"} "Auto quality"] [:option {:value "mobile"} "Mobile"]
       [:option {:value "desktop"} "Desktop"] [:option {:value "high"} "High"]]
      [:select {:aria-label "Room full lights" :title "Full lights (real spotlight and raymarched beam); the rest are faked beams. Under Auto quality a lower tier can lower the choice."
                :value (get-in db [:ui :preview-settings :light-budget] "auto")
                :on-change #(input! [:studio/preview-setting :light-budget (input-value %)])}
       (let [chosen (get-in db [:ui :preview-settings :light-budget] "auto") effective (events/effective-lights db)]
         (for [choice events/light-budgets]
           ^{:key choice} [:option {:value choice} (events/light-budget-label choice (= choice chosen) effective)]))]
      [:label "Fixture updates"
       [:select {:aria-label "Preview fixture updates" :value (get-in db [:ui :preview-settings :lighting-mode]
                                                        (:lighting-mode events/default-preview-settings))
                 :on-change #(input! [:studio/preview-setting :lighting-mode (input-value %)])}
        [:option {:value "hold"} "Follow show frames"]
        [:option {:value "interpolate"} "Smooth · one frame delay"]]]
      [:select {:aria-label "Preview camera" :value (get-in db [:ui :preview-settings :camera] "audience")
                 :on-change #(input! [:studio/preview-setting :camera (input-value %)])}
       [:option {:value "audience"} "Audience"] [:option {:value "overview"} "Overview"]]
      [preview-film-controls (get-in db [:ui :preview-settings])]])
   [:div.fog-controls [:label {:html-for "fog-density"} "Atmosphere "
                        [:span.muted
                         (if-let [air (get-in db [:show :output :atmosphere])]
                           (let [flow (* 60 (reduce + 0 (keep :flow-m3-s (:sources air))))]
                             (str "DMX · " (.toFixed flow 1) " m³/min"))
                           "preview")]]
    [:input#fog-density {:type "range" :aria-label "Preview fog density" :min 0 :max 1 :step 0.01
                         :value (or (get-in db [:ui :fog]) 1)
                         :on-change #(when-let [value (number-value %)] (send! [:studio/preview-fog value]))}]
    (let [dmx? (get-in db [:show :output :atmosphere]) cue (when dmx? @(rf/subscribe [::fog-cue]))]
      (when (or (not dmx?) cue)
        [:button#fog-burst.text-button
         {:type "button" :data-icon "cloud-fog"
          :title (if cue
                   (str "Run the " (:name cue) " cue once: the rig's fog machine pumps through its DMX channel.")
                   "Pump more fog into the room. It spreads, mixes into even haze and slowly clears back to the standing level.")
          :on-click #(send! [:studio/preview-burst])} "Fog"]))
    [:button#reset-camera.icon-button {:aria-label "Reset preview camera" :title "Reset preview camera"
                                       :on-click #(send! [:studio/preview-reset])} "⟳"]]])

(defn- room-panel [as]
  [db-slice/view-as as room-paths room-window/room preview-panel])

(def ^:private auto-paths [[:ui :auto-form] [:show :auto] [:show :transport :meter]])

;; The section plan editor (#217) reads its draft, the auto state, the cue list and the connection.
(def ^:private auto-plan-paths [[:ui :auto-plan] [:show :auto] [:show :cues] [:connection :connected?]])

(defn- auto-panel [db]
  (let [form (get-in db [:ui :auto-form])
        {:keys [enabled? target]} (events/auto-activity db)
        percent (js/Math.round (* 100 target))]
    [row/row {:id "perform/wander" :title "Let it wander" :body-class "auto-panel"
              :agent (events/auto-agent (get-in db [:show :auto]))
              :status (if (get-in db [:show :auto :enabled?]) :active :faint)
              :values [["" [:span#auto-status (if (get-in db [:show :auto :enabled?]) "Auto mode · on" "Auto mode · off")]]
                       ["" (when (get-in db [:show :auto :enabled?]) (not-empty (events/auto-summary db)))]]}
     [:div.form-body [:p.small.muted "Let the show choose cues at an interval. Movement cues are paired with light when the rig needs it."]
      [:div.form-row
       [duration-control "auto-interval" "Every" (:interval-value form 8) (:interval-unit form "beats")
        (fn [value unit] (when (some? value) (set-ui! [:auto-form :interval-value] value))
          (when unit (set-ui! [:auto-form :interval-unit] unit)))]
       [:label "Cues per step" [numeric/number-input {:id "auto-count" :type "number" :min 1 :max 8 :value (:count form 1)
                                                 :on-change #(when-let [n (number-value %)] (set-ui! [:auto-form :count] n))}]]]
      [:div.form-row
       [:label "Choose from" [:select#auto-scope {:value (:scope form "page") :on-change #(set-ui! [:auto-form :scope] (input-value %))}
                              [:option {:value "page"} "Current page"] [:option {:value "all"} "Every page"]]]
       [:label "Launch as" [:select#auto-mode {:value (:mode form "timed") :on-change #(set-ui! [:auto-form :mode] (input-value %))}
                            [:option {:value "timed"} "Timed"] [:option {:value "one-shot"} "One-shot"] [:option {:value "persistent"} "Persistent"]]]]
      [duration-control "auto-duration" "Cue duration" (:duration-value form 4) (:duration-unit form "beats")
       (fn [value unit] (when (some? value) (set-ui! [:auto-form :duration-value] value))
         (when unit (set-ui! [:auto-form :duration-unit] unit)))]
      [:label.policy-toggle [checkbox/input {:checked enabled?
                                    :on-change #(set-ui! [:auto-form :target-activity?] (checked? %))}]
       "Choose cues by visual activity"]
      (when enabled?
        [:label.scene-target
         [:span "Target visual activity" [:output (str percent "%")]]
         [:input {:type "range" :min 0 :max 100 :step 1 :value percent
                  :aria-label "Target visual activity" :aria-valuetext (str percent "%")
                  :on-change #(set-ui! [:auto-form :activity-target] (/ (js/Number (input-value %)) 100))}]])
      [:label.policy-toggle [checkbox/input {:id "auto-randomize" :checked (events/auto-varies? db)
                                             :on-change #(set-ui! [:auto-form :randomize?] (checked? %))}]
       "Vary marked parameters within their ranges"]
      (when-let [plan (events/auto-plan db)]
        [:label.policy-toggle [checkbox/input {:id "auto-keep-plan" :checked (events/auto-keeps-plan? db)
                                               :on-change #(set-ui! [:auto-form :keep-plan?] (checked? %))}]
         (str "Keep the section plan"
              (when-let [sections (seq (:sections plan))]
                (str " (" (str/join ", " (map (comp events/wire-id :id) sections)) ")")))])
      (let [section? (some? (get-in db [:show :auto :section-end-beat]))]
        [:label "Start or stop" [:select#auto-applies {:value (:applies form "now") :on-change #(set-ui! [:auto-form :applies] (input-value %))}
                                 (for [[value label] events/auto-lines]
                                   ^{:key value} [:option {:value value :disabled (and (= "next-section" value) (not section?))} label])]])
      [:div.button-row [button "auto-start" "Start auto" [:studio/auto-start] "button primary"] [button "auto-stop" "Stop auto" [:studio/auto-stop]]]
      (let [summary (events/auto-summary db)]
        (when-not (str/blank? summary) [:p#auto-reason.small {:role "status"} summary]))
      (when-let [pending (seq (get-in db [:show :auto :pending]))]
        [:ul#auto-pending.small {:aria-label "Auto changes waiting on their line"}
         (for [[i {:keys [event-id]} text] (map vector (range) pending (events/auto-pending-text db))]
           ^{:key event-id} [:li {:data-event-id event-id} text " "
                             [button (str "auto-pending-cancel-" i) "Cancel"
                              [:studio/command "schedule/cancel" {:event-ids [event-id]}] "text-button"]])])
      [:p.small.muted "Persistent cues remain active until released. You can keep playing the grid while auto mode runs. A look you change is handed to you and auto mode leaves it running."]]]))

(defn- response-duration-label [envelope stage]
  (if-let [[unit value] (or (first (get envelope stage))
                           (when-let [value (get envelope (keyword (str (name stage) "-ms")))]
                             [:ms value]))]
    (str (numeric/number-label value) " " (name unit))
    "0"))

(def ^:private response-paths [[:ui :response-form] [:server-projection :view :responses]])

(defn- response-panel [db]
  (let [form (get-in db [:ui :response-form])
        responses (get-in db [:server-projection :view :responses])]
    [row/row {:id "perform/response" :title "Shape the response" :body-class "auto-panel response-panel"
              :status (if (seq responses) :active :faint)
              :values [["envelopes" (count responses)]]}
     [:div.form-body
      [:p.small.muted "Fade numeric parameters across the show or the selected effect. Original knob values stay intact."]
      [:div.form-row
       [:label "Name" [:input#response-id {:value (:id form) :on-change #(set-ui! [:response-form :id] (input-value %))}]]
       [:label "Parameters" [:input#response-params {:value (:params form) :placeholder "level, speed"
                                                    :on-change #(set-ui! [:response-form :params] (input-value %))}]]]
      [:div.form-row
       [:label "Apply to" [:select#response-scope {:value (:scope form) :on-change #(set-ui! [:response-form :scope] (input-value %))}
                           [:option {:value "all"} "All effects"] [:option {:value "effect"} "Selected effect type"]
                           [:option {:value "instance"} "Selected instance"]]]
       [:label "Curve" [:select#response-curve {:value (:curve form) :on-change #(set-ui! [:response-form :curve] (input-value %))}
                        [:option {:value "linear"} "Linear"] [:option {:value "smoothstep"} "Smooth"]
                        [:option {:value "ease-in"} "Ease in"] [:option {:value "ease-out"} "Ease out"]]]]
      [duration-control "response-attack" "Attack" (:attack-value form) (:unit form)
       (fn [value unit] (when (some? value) (set-ui! [:response-form :attack-value] value))
         (when unit (set-ui! [:response-form :unit] unit))) true]
      [duration-control "response-decay" "Decay" (:decay-value form 0) (:unit form)
       (fn [value unit] (when (some? value) (set-ui! [:response-form :decay-value] value))
         (when unit (set-ui! [:response-form :unit] unit))) true]
      [:label "Sustain level (0–1)"
       [numeric/number-input {:id "response-sustain" :type "number" :min 0 :max 1 :step "any"
                             :value (:sustain form 1)
                             :on-change #(when-let [n (number-value %)] (set-ui! [:response-form :sustain] n))}]]
      [duration-control "response-release" "Release" (:release-value form) (:unit form)
       (fn [value unit] (when (some? value) (set-ui! [:response-form :release-value] value))
         (when unit (set-ui! [:response-form :unit] unit))) true]
      [:div.button-row [button "response-start" "Start / retrigger" [:studio/response-start] "button primary"]]
      (for [{:keys [id envelope state enabled?]} responses
            :let [envelope (projection/presentation envelope)]]
        ^{:key (pr-str id)}
        [:div.list-card {:data-response-id (events/wire-id id)}
         [:div [:strong (pr-str id)]
          [:p.small.muted (cond
                           (false? enabled?) "Inactive"
                           (or (:released-at-beat state) (:released-at-ms state)) "Releasing / held at zero"
                           :else "Gate held")]
          [:p.small.muted (str "Attack " (response-duration-label envelope :attack)
                              " · Decay " (response-duration-label envelope :decay)
                              " · Sustain " (numeric/number-label (:sustain envelope 1))
                              " · Release " (response-duration-label envelope :release))]]
         [:div.button-row [button nil "Release" [:studio/response-action :release id]]
          [button nil "Remove" [:studio/response-action :delete id] "text-button"]]])
      [:p.small.muted "Attack, decay and release share one unit. Release fades to zero and holds there. Remove the envelope to restore the original parameters."]]]))

(rf/reg-sub ::section-patterns (fn [db _] (events/section-pattern-control db)))

(defn- section-pattern-panel []
  (when-let [{:keys [override? pending? connected?]} @(rf/subscribe [::section-patterns])]
    [row/row {:id "perform/section-patterns" :title "Section patterns"
              :status (if override? :warning :active)
              :values [["" [:span {:role "status"} (if override? "Override active" "Override off")]]]
              :control [:button.button {:type "button" :disabled (or pending? (not connected?))
                                        :aria-label (if override? "Resume automatic patterns" "Suspend automatic patterns")
                                        :on-click #(send! [:studio/section-pattern-override (not override?)])}
                        (cond pending? "Applying…" override? "Resume" :else "Suspend")]}]))

(def ^:private perform-paths
  ;; Perform's heading, layout and panel windows.
  ;; The edit chrome offers Detach or Redock for the Room from [:ui :room-window].
  [[:ui :view] [:ui :performance-section] [:ui :preview-expanded?] [:ui :panel-layout] [:ui :panel-windows]
   [:ui :room-window] [:ui :window-tiers]])

(rf/reg-sub ::perform
  ;; Its slice and how many launches run, not the instances themselves.
  (fn [db [_ paths]] (assoc (db-slice/slice db paths) ::running (count (get-in db [:show :instances])))))

;; Staged cues (#477): show identity scopes the drafts and pending actions.
(def ^:private cue-staging-paths
  [[:show :staged-cues] [:show :revision] [:show :runtime-id] [:show :show-id] [:show :epoch]
   [:ui :cue-staging] [:ui :launch-grid] [:connection :connected?] [:awaiting-full?]
   [:server-projection :view :operator-history]])

(def ^:private board-paths [[:show] [:ui :performance] [:server-projection :view :compositions]])

(def ^:private knob-presets-paths
  [[:show :knob-presets :slots] [:show :knobs :knobs] [:connection :connected?] [:ui :knob-presets :error]])

(def ^:private knob-candidates-paths
  ;; The candidate card's destination picker (`knobs/add-link-form`) reads each
  ;; running launch's definition and LFO sources, the bound waveforms and the
  ;; knob form drafts.
  [[:show :knob-candidates] [:show :knobs :knobs] [:show :parameter-waveforms]
   {:path [:show :instances] :select [:id :cue-id :phase :order :definition :parameter-sources]}
   [:connection :connected?] [:ui :knob-candidates] [:ui :knobs :forms]])

(declare with-db)

(defn- perform-view
  "Perform, as the current view `as` names ({[:ui :view] view}): the main
  page's, or :perform in its own window. Its panels that read the current
  view receive the same override."
  [as]
  (let [db (db-slice/guard (db-slice/with-overrides @(rf/subscribe [::perform (db-slice/without-overridden perform-paths as)]) as) perform-paths)
        section (get-in db [:ui :performance-section] "cues")
        count-active (::running db)
        custom? (some? (panel-layout/active-layout db))]
    [:section#view-perform.view {:hidden (not= :perform (get-in db [:ui :view]))
                                :data-section section :data-layout (if custom? "custom" "built-in")}
     [:div.perform-heading [:h1 "Perform"]
      [:span.small.muted (str count-active " running")]
      [:div.perform-section-tabs {:role "group" :aria-label "Performance sections"}
       (for [[id title] [["cues" "Cues"] ["live" (str "Live · " count-active)] ["room" "Room"]]]
         ^{:key id} [:button {:type "button" :aria-pressed (= id section)
                              :on-click #(set-ui! [:performance-section] id)} title])]
      [row/view-filter {:placeholder "Filter panels and settings…"}]
      [panel-layout/toolbar db]]
     [timeline/panel]
     [panel-layout/arrangement db
      {:class (when (and (not custom?) (get-in db [:ui :preview-expanded?])) "preview-expanded")}
      ;; Each panel subscribes to its own slice of app-db, so it re-renders
      ;; only when what it shows changes.
      {:cues [:div.performance-launch [db-slice/view-as as cue-grid-paths cue-grid]
                                    [db-slice/view cue-staging-paths cue-staging/panel parameter-control]] ; staged cues (#477)
       ;; Below the board everything is a row (ui/row): one line with its
       ;; live values, the controls in a peek on hover and pinned on click.
       :live [:div.performance-live
              [db-slice/view board-paths performance/board parameter-control]
              [knobs/panel {:actions [db-slice/view knob-candidates-paths knob-candidates/actions]
                            :draft [db-slice/view knob-candidates-paths knob-candidates/draft]}]
              [row/group {:id "perform/mix" :title "Mix"}
               [personality/panel] [effect-group-mixer/panel]
               [db-slice/view knob-presets-paths knob-presets/panel]] ; knob looks (#547)
              [row/group {:id "perform/autonomy" :title "Autonomy" :meta "what drives the show besides you"}
               [section-pattern-panel] [db-slice/view auto-paths auto-panel] [db-slice/view auto-plan-paths auto-plan/panel]
               [autopilot/panel] [db-slice/view agent-goals/paths agent-goals/view]
               [db-slice/view agent-decisions/paths agent-decisions/view]]
              [row/group {:id "perform/output" :title "Output"}
               [lighting-scenes/panel] [lighting-policy/panel] [autopilot/hdr-panel]]]
       :room [:div.performance-room [room-panel as]]
       :tools [:div.performance-tools
               [row/group {:id "perform/tools" :title "Tools"}
                [modulation/panel nil] [db-slice/view response-paths response-panel]
                [run-signals/panel (= :perform (get-in db [:ui :view]))]
                [db-slice/view rehearsal/paths rehearsal/panel]]]}
      ;; Added tiles of a saved layout still read the whole db.
      {:render (fn [entry tier] [with-db panel-tiles/render parameter-control entry tier])
       :chrome (fn [entry] [with-db panel-tiles/chrome entry])}]]))

(defn- slot-parameter-editor [db index slot]
  (let [cue (find-id (get-in db [:show :cues]) (:cue-id slot))
        definition (find-id (get-in db [:show :effects]) (:effect-id cue))
        instance {:id (str "slot-" index) :params (events/slot-parameters db index)}]
    [:details.slot-parameter-editor
     [:summary (str "Parameters" (when (seq (:params slot)) (str " · " (count (:params slot)))))]
     (if (seq (:params definition))
       [:<>
        (for [[parameter schema] (:params definition)]
          ^{:key parameter}
          [parameter-control instance parameter (assoc schema :name (str "Step " (inc index) " · " (or (:name schema) (label parameter))))
           {:change #(input! [:studio/slot-param index parameter %])
            :key-change #(input! [:studio/slot-param-key index parameter schema %])
            :component #(input! [:studio/slot-param-component index parameter %1 %2])
            ;; Compound widgets step a component against app-db, so presses accumulate.
            :component-key #(input! [:studio/slot-param-component-key index parameter %2 %1 %3])}])
        [button nil "Reset to cue defaults" [:studio/slot-params-reset index] "text-button"]]
       [:p.small.muted "This cue has no adjustable parameters."])]))

(defn empty-slot?
  "Sequence steps authored with :kind :empty occupy time without a cue."
  [slot]
  (= "empty" (some-> (:kind slot) name)))

(defn sequence-only-steps?
  "Empty and muted steps only have meaning in a step sequence."
  [slots]
  (boolean (some #(or (empty-slot? %) (:muted? %)) slots)))

(defn- composition-settings [composition macro?]
  [:div.compose-settings
   ;; The identifier follows the name until the first save (events
   ;; :studio/composition-name); the editor's foot shows it.
   [:label "Name" [:input#composition-name {:value (:name composition "") :max-length 80
                                            :on-change #(input! [:studio/composition-name (input-value %)])}]]
   [:label "Behavior" [:select#composition-mode {:value (:mode composition "sequence") :on-change #(set-ui! [:composition :mode] (input-value %))}
                       [:option {:value "sequence"} "Step sequence"] (let [blocked? (sequence-only-steps? (:slots composition))]
                         [:option {:value "macro" :disabled blocked?
                                   :title (when blocked? "Remove empty and muted steps to play these cues together")}
                          (if blocked? "Macro · needs no empty or muted steps" "Macro · together")])]]
   (when-not macro?
     [:label "Playback" [:select#composition-loop {:value (:loop composition "once") :on-change #(set-ui! [:composition :loop] (input-value %))}
                         [:option {:value "once"} "Once"] [:option {:value "loop"} "Loop"] [:option {:value "ping-pong"} "Back and forth"] [:option {:value "random"} "Random"]]])
   [layers/opacity-control (:opacity composition)]])

(defn- slot-actions
  "Duplicate, move and remove a step; with a sequence step, also mute it (#554)."
  [index last? step]
  [:div.slot-actions
   (when step
     [:button.icon-button.slot-mute {:type "button" :aria-pressed (boolean (:muted? step))
                                     :aria-label (str (if (:muted? step) "Unmute" "Mute") " step " (inc index))
                                     :title "A muted step keeps its time and launches no cue. While the sequence plays, this applies at once."
                                     :on-click #(send! [:studio/slot-muted index (not (:muted? step))])}
      (if (:muted? step) "🔇" "🔈")])
   [:button.icon-button {:data-icon "copy" :type "button" :aria-label (str "Duplicate step " (inc index))
                         :title "Insert a copy right after this step" :on-click #(send! [:studio/composition-duplicate index])}]
   (for [[caption title offset] [["↑" "Move earlier" -1] ["↓" "Move later" 1] ["×" "Remove slot" 0]]]
     ^{:key offset} [:button.icon-button {:aria-label (str title ": step " (inc index)) :title title
                                          :disabled (or (and (= offset -1) (zero? index)) (and (= offset 1) last?))
                                          :on-click #(send! (if (zero? offset) [:studio/composition-remove index]
                                                             [:studio/composition-move index offset]))} caption])])

(defn slot-title
  "Name a step from the saved program, including empty and muted steps."
  [cues slot]
  (str (if (empty-slot? slot) "Empty step" (display-name (find-id cues (:cue-id slot))))
       (when (:muted? slot) " · muted")))

(defn- composition-slot [db index slot macro? last?]
  (let [[duration-value duration-unit] (slot-duration slot)]
    [:li.composition-slot {:class (when macro? "macro-slot")}
     [:span.slot-number (inc index)]
     [:strong.slot-title (slot-title (get-in db [:show :cues]) slot)]
     (when-not macro?
       [duration-control (str "slot-duration-" index) (str "Step " (inc index) " duration") duration-value duration-unit
        (fn [value unit] (input! [:studio/slot-duration index value unit]))])
     [slot-actions index last? (when-not macro? slot)]
     (when-not (empty-slot? slot)
       [:div.slot-editors [slot-parameter-editor db index slot] [layers/slot-controls index slot]])]))

(defn- composition-editor
  "The editor of the draft composition, inside the row it belongs to. One
  draft exists at a time, so one row shows this."
  [db]
  (let [show (:show db) composition (get-in db [:ui :composition]) slots (:slots composition [])
        selected-cue (or (get-in db [:ui :slot-cue]) (:id (first (:cues show))))
        macro? (= "macro" (:mode composition))]
    [:div.composition-editor
     [composition-settings composition macro?]
     [:div.slots-heading
      [:h3 (if macro? "Cue slots" "Steps")] [:span.count (count slots)]
      [:div.form-row.add-slot
       [:select#slot-cue {:aria-label "Cue to add" :value (or selected-cue "") :on-change #(set-ui! [:slot-cue] (input-value %))}
        (for [cue (:cues show)] ^{:key (:id cue)} [:option {:value (:id cue)} (display-name cue)])]
       [button "add-slot" "Add cue" [:studio/composition-add]]
       (when-not macro? [button "add-empty-step" "Add empty step" [:studio/composition-add-empty] "text-button"])]]
     [:ol#composition-slots.composition-slots
      (if (seq slots)
        (for [[index slot] (map-indexed vector slots)]
          ^{:key (str index "/" (:cue-id slot))} [composition-slot db index slot macro? (= index (dec (count slots)))])
        [:li.empty-state "Choose a cue to add the first slot."])]
     [:div.button-row
      [button "save-composition" "Save composition" [:studio/composition-save false] "button primary"]
      [button "run-composition" "Save & play" [:studio/composition-save true]]
      ;; The identifier follows the name until the first save, then stays.
      [:span.composition-identifier
       (if (some? (get-in db [:ui :composition-saved-id])) "Saved as " "Will save as ")
       [:code#composition-id (events/composition-save-id db)]]]]))

(defn slot-length
  "A step's duration as text: \"2 bars\", \"1 beat\", \"250 ms\"."
  [slot]
  (let [[value unit] (slot-duration slot)]
    (str value " " (if (and (= 1 value) (not= "ms" unit)) (subs unit 0 (dec (count unit))) unit))))

(defn- composition-summary
  "What a saved composition holds, read only: the peek of its row. Editing
  loads it into the draft, which replaces this with the editor."
  [cues item]
  (let [macro? (= "macro" (some-> (:mode item) name))]
    [:div.compose-summary
     [:ol.compose-steps
      (for [[index slot] (map-indexed vector (:slots item))]
        ^{:key index}
        [:li {:class (when (or (empty-slot? slot) (:muted? slot)) "compose-step--silent")}
         [:span.compose-step__name (slot-title cues slot)]
         (when-not macro? [:span.compose-step__length (slot-length slot)])])]
     [:div.button-row [button nil "Edit" [:studio/composition-open item]]]]))

(defn composition-kind
  "One word for how a saved composition plays: a macro launches its cues
  together; a sequence is named by how it repeats."
  [item]
  (if (= "macro" (some-> (:mode item) name))
    "macro"
    (get {"loop" "loop" "ping-pong" "back and forth" "random" "random order"} (some-> (:loop item) name) "sequence")))

(defn- composition-row
  "The row of a saved composition. `twin?` says another composition has the
  same name, so the row also shows its identifier."
  [db item editing? twin?]
  (let [id (:id item) running? (boolean (:running? item))
        macro? (= "macro" (some-> (:mode item) name))
        n (count (:slots item))]
    [row/row {:id (events/composition-row id) :title (display-name item)
              :status (if running? :running :faint)
              :values [["" (composition-kind item)]
                       ["" (str n (if macro? " cue" " step") (when (not= 1 n) "s"))]
                       ["" (cond running? "playing" editing? "editing")]
                       ["" (when twin? (events/wire-id id))]]
              :control [:button.button {:type "button" :data-icon (if running? "square" "play")
                                        :data-composition-id id
                                        :aria-label (str (if running? "Stop " "Play ") (display-name item))
                                        :on-click #(send! (if running? [:studio/composition-stop id] [:studio/composition-run id]))}
                        (if running? "Stop" "Play")]}
     ;; The editor can arrive here from a save or an Edit; never in a closed row.
     [row/hold (events/composition-row id) editing?]
     (if editing? [composition-editor db] [composition-summary (get-in db [:show :cues]) item])]))

(defn- composition-view [db]
  (let [show (:show db) draft (get-in db [:ui :composition])
        editing (events/composition-editing db)
        compose? (= :compose (get-in db [:ui :view]))
        ;; By name, as the operator reads them; the identifier settles ties.
        compositions (sort-by (juxt (comp str/lower-case str display-name) (comp events/wire-id :id)) (:compositions show))
        named (frequencies (map display-name compositions))]
    [:section#view-compose.view {:hidden (not compose?)}
     [:div.view-heading
      [:h1 "Compose"]
      [row/view-filter {:placeholder "Filter compositions, cues and variables…"}]]
     [row/columns
      [(into [row/group {:id "compose/compositions" :title "Macros & sequences"
                         :meta "cues played together, or one after another"
                         :action [:<>
                                  [button "capture-macro" "Capture running" [:studio/capture-macro] "text-button"]
                                  [button "new-composition" "New" [:studio/composition-new] "text-button"]]}]
             (concat
               (for [item compositions]
                 ^{:key (events/composition-row (:id item))}
                 [composition-row db item (= (:id item) (:id editing)) (< 1 (named (display-name item)))])
               ;; A composition that has not been saved has no row of its own
               ;; yet. The draft Studio starts with shows only once it holds
               ;; something, or while there is nothing else to open.
               (when (and (not editing)
                          (or (seq (:slots draft)) (get-in db [:ui :composition-started?])
                              ;; Only once the show has arrived: while it loads, no compositions
                              ;; is not yet known, and the row would flash.
                              (and (or (some? (:compositions show)) (some? (:cues show))) (empty? (:compositions show)))))
                 [^{:key events/composition-draft-row}
                  [row/row {:id events/composition-draft-row :title (or (not-empty (:name draft)) "New composition")
                            :status :info :open? true
                            :values [["" "not saved"]
                                     ["" (let [n (count (:slots draft))] (str n " step" (when (not= 1 n) "s")))]]}
                   [composition-editor db]]])))]
      ;; The chains read the block library only while Compose is in front.
      [(when compose? [variable-blocks/panel])]]]))

(defn- plan-point [svg event width depth]
  (let [rect (.getBoundingClientRect svg)]
    [(- (* width (/ (- (.-clientX event) (.-left rect)) (.-width rect))) (/ width 2))
     (- (* depth (/ (- (.-clientY event) (.-top rect)) (.-height rect))) (/ depth 2))]))

(defn- rig-plan [rig]
  (let [width (max 1 (get-in rig [:room :width] 12)) depth (max 1 (get-in rig [:room :depth] 10))
        interaction
        (fn [kind index item]
          {:tab-index 0 :role "button" :aria-label (str "Move " (display-name item) " in the rig plan")
           :data-rig-kind (name kind) :data-rig-id (:id item)
           :on-pointer-down (fn [event]
                              (.preventDefault event)
                              (let [svg (.-ownerSVGElement (.-currentTarget event))
                                    [x z] (plan-point svg event width depth)]
                                (.setPointerCapture svg (.-pointerId event))
                                (input! [:studio/rig-drag-start kind index (.-pointerId event) x z])))
           :on-key-down (fn [event]
                          (when-let [[dx dz] (get {"ArrowLeft" [-1 0] "ArrowRight" [1 0] "ArrowUp" [0 -1] "ArrowDown" [0 1]} (.-key event))]
                            (.preventDefault event)
                            (let [step (if (.-shiftKey event) 1 0.1)]
                              (input! [:studio/rig-nudge kind index (* step dx) (* step dz)]))))})]
    [:div.rig-plan-panel
     [:div.rig-plan-wrap
      [:svg#rig-plan {:view-box (str (- (/ width 2)) " " (- (/ depth 2)) " " width " " depth)
                      :preserve-aspect-ratio "none" :style {:aspect-ratio (str width " / " depth)}
                      :role "group" :aria-label "Graphical rig placement" :aria-describedby "rig-plan-help"
                      :on-pointer-move (fn [event] (let [[x z] (plan-point (.-currentTarget event) event width depth)]
                                                    (input! [:studio/rig-drag-move (.-pointerId event) x z])))
                      :on-pointer-up #(input! [:studio/rig-drag-end (.-pointerId %)])
                      :on-pointer-cancel #(input! [:studio/rig-drag-end (.-pointerId %)])
                      :on-lost-pointer-capture #(input! [:studio/rig-drag-end (.-pointerId %)])}
       [:defs [:pattern#rig-plan-grid {:width 1 :height 1 :pattern-units "userSpaceOnUse"}
               [:path {:d "M 1 0 L 0 0 0 1" :fill "none" :stroke "#35412e" :stroke-width 0.015}]]]
       [:rect {:x (- (/ width 2)) :y (- (/ depth 2)) :width width :height depth :fill "url(#rig-plan-grid)"}]
       [:path {:d (str "M " (- (/ width 2)) " 0 H " (/ width 2) " M 0 " (- (/ depth 2)) " V " (/ depth 2))
               :stroke "#56664b" :stroke-width 0.025 :stroke-dasharray "0.1 0.15"}]
       (for [[index truss] (map-indexed vector (:trusses rig))
             :let [[x _ z] (:position truss [0 3 0])
                   angle (* (/ js/Math.PI 180) (get-in truss [:rotation-deg 1] 0))
                   dx (* (/ (:length truss 4) 2) (js/Math.cos angle)) dz (- (* (/ (:length truss 4) 2) (js/Math.sin angle)))]]
         ^{:key (:id truss)}
         [:g.rig-plan-truss (interaction :trusses index truss)
          [:line.rig-plan-hit {:x1 (- x dx) :y1 (- z dz) :x2 (+ x dx) :y2 (+ z dz)}]
          [:line.rig-plan-beam {:x1 (- x dx) :y1 (- z dz) :x2 (+ x dx) :y2 (+ z dz)}]
          [:text {:x x :y (- z 0.25) :text-anchor "middle"} (display-name truss)]])
       (for [[index fixture] (take 128 (remove (comp :pixel-layout-id second) (map-indexed vector (:fixtures rig))))
             :let [[x _ z] (:position fixture [0 3 0])]]
         ^{:key (:id fixture)}
         [:g.rig-plan-fixture (interaction :fixtures index fixture)
          [:circle.rig-plan-hit {:cx x :cy z :r 0.34}]
          [:circle.rig-plan-dot {:cx x :cy z :r 0.12}]
          [:text {:x x :y (+ z 0.4) :text-anchor "middle"} (str (inc index))]])]]
     [:p#rig-plan-help.small.muted "Drag fixtures and trusses to position them. Arrow keys move 0.1 m; Shift moves 1 m. Height stays unchanged. Save rig to apply."]
     (when (> (count (:fixtures rig)) 128) [:p.small.muted "The plan shows up to 128 fixtures. Use the 3D editor to inspect pixel layouts."])]))

(defn- metres [n] (str (js/Number (.toFixed (js/Number (or n 0)) 2))))

(defn- address-range
  "A fixture's DMX span as \"001–012\": its start address and its footprint,
  declared or the highest offset its channel map uses. Nil while unpatched."
  [{:keys [address channels footprint]}]
  (when (number? address)
    (let [pad #(.padStart (str %) 3 "0")
          footprint (or footprint
                        (reduce max 1 (filter number? (mapcat fixture-library/channel-offsets (vals channels)))))]
      (if (< 1 footprint) (str (pad address) "–" (pad (+ address footprint -1))) (pad address)))))

(defn- fixture-row [index fixture]
  ;; Lazy: a big rig keeps only the open fixtures' fields in the page.
  [row/row {:id (str "rig/fixture/" (:id fixture)) :title (display-name fixture) :status :active :lazy? true
            :values [;; A fixture patched from the library names its type.
                     ["" (some-> (:fixture-type-id fixture) (#(if (keyword? %) (name %) (str %))) (str/split #"/") last label)]
                     [(str "U" (:universe fixture)) (address-range fixture)]
                     ["" (str (str/join ", " (map metres (:position fixture [0 0 0]))) " m")]]}
   [:div.fixture-card
    [:div.fixture-card-head
     [:label [:span.fixture-field-title "Name"]
      [:input {:aria-label (str "Fixture " (inc index) " name") :value (or (:name fixture) (:id fixture))
               :on-change #(input! [:studio/rig-set [:fixtures index :name] (input-value %)])}]]
     [:span.fixture-id (:id fixture)]]
    [:div.fixture-fields
     (for [[title key] [["X · m" 0] ["Y · m" 1] ["Z · m" 2] ["Universe" :universe] ["Address" :address]]]
       ^{:key key} [:label [:span.fixture-field-title title]
                    [numeric/number-input {:aria-label (str (display-name fixture) " " title) :type "number" :step (if (number? key) 0.1 1) :min (when (keyword? key) 1) :max (when (= key :address) 512)
                             :value (if (number? key) (get-in fixture [:position key] 0) (get fixture key))
                             :on-change #(when-let [n (number-value %)]
                                           (input! [:studio/rig-set (if (number? key) [:fixtures index :position key] [:fixtures index key]) n]))}]])]
    ;; After the fields so Tab reaches it last.
    [:button.text-button.fixture-remove {:data-icon "x" :aria-label (str "Remove fixture " (display-name fixture))
                                         :on-click #(send! [:studio/rig-remove index])}
     "Remove"]]])

(defn- truss-row [index truss]
  [row/row {:id (str "rig/truss/" (:id truss)) :title (display-name truss) :status :info :lazy? true
            :values [["" (str (metres (:length truss 4)) " m at " (metres (get-in truss [:position 1] 3)) " m")]]}
   [:div.fixture-card.truss-card
    [:div.fixture-card-head
     [:label [:span.fixture-field-title "Name"]
      [:input {:aria-label (str "Truss " (inc index) " name") :value (or (:name truss) (label (:id truss)))
               :on-change #(input! [:studio/rig-set [:trusses index :name] (input-value %)])}]]]
    [:div.fixture-fields
     (for [[title path value] [["X · m" [:position 0] (get-in truss [:position 0] 0)]
                              ["Height · m" [:position 1] (get-in truss [:position 1] 3)]
                              ["Z · m" [:position 2] (get-in truss [:position 2] 0)]
                              ["Length · m" [:length] (:length truss 4)]
                              ["Angle · °" [:rotation-deg 1] (get-in truss [:rotation-deg 1] 0)]]]
       ^{:key path} [:label [:span.fixture-field-title title]
                     [numeric/number-input {:type "number" :step 0.1 :min (when (= path [:length]) 0.1) :value value
                                    :on-change #(when-let [n (number-value %)]
                                                  (input! [:studio/truss-set index path n]))}]])]
    [:button.text-button.fixture-remove {:data-icon "x" :aria-label (str "Remove truss " (display-name truss))
                                         :on-click #(send! [:studio/truss-remove index])}
     "Remove"]]])

(defn- room-size-row [rig]
  [row/row {:id "rig/room-size" :title "Size" :status :info
            :values [["" (str (str/join " × " (map #(metres (get-in rig [:room %] 1)) [:width :height :depth])) " m")]]}
   [:div.form-row.room-dimensions
    (for [[dimension title] [[:width "Width · m"] [:height "Height · m"] [:depth "Depth · m"]]]
      ^{:key dimension} [:label title [numeric/number-input {:id (str "room-" (name dimension)) :type "number" :min 1 :max 1000 :step 0.1
                                              :value (get-in rig [:room dimension] 1)
                                              :on-change #(when-let [n (number-value %)] (input! [:studio/rig-set [:room dimension] n]))}]])]
   [:p.small.muted "X runs left to right, Y is height, Z is depth, in metres. DMX addresses start at 1; the show rejects overlapping addresses when the rig is saved."]])

(defn- atmosphere-row [rig]
  (let [measurement (get-in rig [:room :measured-fog])
        ventilation (get-in rig [:room :air-changes-per-hour]) half-life (get-in rig [:room :fog-half-life-s])]
    [row/row {:id "rig/atmosphere" :title "Atmosphere" :status (if measurement :success :info)
              :values (if measurement
                        [["half-life" (when (js/Number.isFinite (:clearance-half-life-s measurement))
                                        (str (js/Number (.toPrecision (:clearance-half-life-s measurement) 3)) " s"))]
                         ["" "measured"]]
                        [["" (str (or ventilation 0) " air changes/h")] ["half-life" (str (or half-life 180) " s")]])}
     (when measurement [fog-fields/measured-clearance measurement])
     [:fieldset.form-row.room-dimensions {:disabled (some? measurement)}
      [:legend (if measurement "Configured fallback" "Room atmosphere")]
      (for [[field title default minimum maximum]
            [[:air-changes-per-hour "Ventilation (air changes/h)" 0 0 3600]
             [:fog-half-life-s "Fog deposition half-life (s)" 180 0 nil]]]
        ^{:key field}
        [:label {:for (name field)} title
         [numeric/number-input {:id (name field) :type "number" :step "any"
                        :min minimum :max maximum :placeholder (str default)
                        :value (get-in rig [:room field] "")
                        :on-change (fn [e]
                                     (let [raw (input-value e)]
                                       (if (empty? raw) (input! [:studio/rig-atmosphere field nil])
                                         (when-let [n (number-value e)] (input! [:studio/rig-atmosphere field n])))))}]])]]))

(defn- rig-view [db]
  (let [rig (get-in db [:ui :rig-draft])
        shown? (= :rig (get-in db [:ui :view]))
        fixtures (keep-indexed (fn [index fixture] (when (nil? (:pixel-layout-id fixture)) [index fixture])) (:fixtures rig))
        pixel-count (- (count (:fixtures rig)) (count fixtures))]
    [:section#view-rig.view {:hidden (not shown?)}
     [:div.view-heading
      [:h1 "Rig & space"]
      [row/view-filter {:placeholder "Filter fixtures, trusses and panels…"}]
      [button "save-rig" "Save rig" [:studio/rig-save] "button primary"]]
     ;; A rig edit the show holds while it compiles the new rig (#811).
     (when-let [{:keys [programs programs-ready patch-ready?]} (get-in db [:show :status :rig-edit-pending])]
       [:p.small.muted.rig-edit-pending {:role "status"}
        (str "Applying the rig edit: compiling " (if patch-ready? "programs" "the patch and programs")
             ", " programs-ready " of " programs " ready.")])
     [rig-editor/panel db]
     [row/columns
      [(into [row/group {:id "rig/fixtures" :title "Fixtures"
                         :meta (str (count fixtures) " in the rig"
                                    (when (pos? pixel-count) (str " · " pixel-count " pixels, edited in Pixel layouts above")))
                         :action [button "add-fixture" "Add RGBW head" [:studio/rig-add] "text-button"]}]
             (if (seq fixtures)
               (for [[index fixture] fixtures] ^{:key (:id fixture)} [fixture-row index fixture])
               [[:p.row-group__empty "No fixtures yet. Add a head here, or bring one in from the fixture library."]]))
       (into [row/group {:id "rig/room" :title "Room" :action [button "add-truss" "Add truss" [:studio/truss-add] "text-button"]}
              [room-size-row rig]
              [atmosphere-row rig]]
             (concat
              (for [[index truss] (map-indexed vector (:trusses rig))] ^{:key (:id truss)} [truss-row index truss])
              [^{:key "plan"} [row/row {:id "rig/plan" :title "Floor plan" :status :faint :lazy? true
                                        :values [["" (str (count fixtures) (if (= 1 (count fixtures)) " fixture · " " fixtures · ")
                                                          (count (:trusses rig)) (if (= 1 (count (:trusses rig))) " truss" " trusses") ", top view")]]}
                               [rig-plan rig]]]))]
      [[row/group {:id "rig/library" :title "Add and manage fixtures"}
        [fixture-library/panel db]
        [rdm/panel]]
       (when shown?
         [row/group {:id "rig/space" :title "Video and space"}
          [spatial/panel]
          [video-strips/panel]
          [shader-cues/panel]
          [video-surfaces/panel]])
       [row/group {:id "rig/translation" :title "Other rigs" :meta "how this show maps onto different fixtures"}
        [zoom-preferences/panel]
        [rig-translation/panel]
        [translation-review/panel]]]]]))

(defn- visual-builder [db]
  (let [builder (get-in db [:ui :builder])
        reactive (:reactive builder)
        loaded? (some? (:base reactive))
        reactive? (true? (:enabled? reactive))]
    [:div#visual-editor {:hidden (not= :form (get-in db [:ui :definition :mode]))}
     [:div.form-row
      [:label "Identifier" [:input#builder-id {:value (:id builder "") :pattern "[a-zA-Z][a-zA-Z0-9._/-]*"
                                              :disabled loaded?
                                              :on-change #(set-ui! [:builder :id] (input-value %))}]]
      [:label "Name" [:input#builder-name {:value (:name builder "") :on-change #(set-ui! [:builder :name] (input-value %))}]]]
     (when (and (= :library (get-in db [:ui :view])) (= :form (get-in db [:ui :definition :mode])))
       [reactive-editor/editor reactive (boolean (get-in db [:ui :definition :publishing?]))
        #(input! [:studio/builder-reactive %])])
     (when-not loaded?
       [:<>
        [:div.form-row
         [:label "Color" [:input#builder-color {:type "color" :value (:color builder "#b981a3") :on-change #(set-ui! [:builder :color] (input-value %))}]]
         (when-not reactive?
           [:label "Intensity" [numeric/number-input {:id "builder-level" :type "number" :min 0 :max 1 :step 0.01 :value (:level builder 0.7)
                                                    :on-change #(when-let [n (number-value %)] (set-ui! [:builder :level] n))}]])
         [duration-control "builder-duration" "Duration" (:duration-value builder 4) (:duration-unit builder "beats")
          (fn [value unit] (when (some? value) (set-ui! [:builder :duration-value] value))
            (when unit (set-ui! [:builder :duration-unit] unit)))]]
        (when-not reactive?
          [:<>
           [duration-control "builder-release" "Release" (:release-value builder 1) (:release-unit builder "beats")
            (fn [value unit] (when (some? value) (set-ui! [:builder :release-value] value))
              (when unit (set-ui! [:builder :release-unit] unit))) true]
           [keyframes/editor (:keyframes builder) [:level] #(set-ui! [:builder :keyframes] %)]
           (when (and (= :library (get-in db [:ui :view])) (= :form (get-in db [:ui :definition :mode])))
             [block-builder/field {:id (some-> builder :id not-empty keyword) :params {:level {:type :number}}
                                   :outputs {:color nil :dimmer nil}}
              (or (:blocks builder) {}) (fn [f] (input! [:studio/ui-update [:builder :blocks] #(f (or % {}))]))])])
        [:label.checkbox-label [checkbox/input {:id "builder-cue" :checked (boolean (:cue? builder)) :on-change #(set-ui! [:builder :cue?] (checked? %))}]
         "Create matching cue"]])
     [button "builder-preview" "Generate EDN" [:studio/builder-generate]]]))

(defn- definition-row-id
  "The Definitions row of an effect or cue (ui/row id)."
  [kind id]
  (str "library/" (if (= "cues" kind) "cue" "effect") "/" (row/id-part (events/wire-id id))))

(defn- safely
  "`(f)`, or nil when it throws. The show validates what it runs, not
  everything a summary reads (an effect's :tags, outputs given as a list):
  one definition shaped another way must cost its own summary, not the
  page."
  [f]
  (try (f) (catch :default _ nil)))

(defn- length-text
  "A definition's length as text (\"2 bars\"), nil when it declares none."
  [duration]
  (safely #(when (and (map? duration) (seq duration)) (slot-length {:duration duration}))))

(defn- version-text
  "\"v3\" for a definition published more than once; a first version says
  nothing, so a list of them is not a column of v1."
  [item]
  (when (and (number? (:version item)) (< 1 (:version item))) (str "v" (:version item))))

(defn- value-text [value]
  (cond (keyword? value) (name value)
        (and (number? value) (not (integer? value))) (str (/ (js/Math.round (* 1000 value)) 1000))
        (sequential? value) (str/join " " (map value-text value))
        :else (str value)))

(defn- names-text [values]
  (not-empty (str/join ", " (map value-text values))))

(defn- output-names
  "The attributes an effect writes: the keys of an outputs map, or the
  :attribute of each entry of an outputs list (the registry takes both)."
  [effect]
  (let [outputs (:outputs effect)]
    (cond (map? outputs) (keys outputs)
          (sequential? outputs) (distinct (keep #(when (map? %) (:attribute %)) outputs)))))

(defn- tag-names [item]
  (let [tags (:tags item)]
    (cond (coll? tags) (seq tags)
          (some? tags) [tags])))

(defn- facts
  "Label and value pairs as a description list; pairs without a value are
  left out."
  [& pairs]
  (into [:dl.definition-facts]
        (for [[label value] (partition 2 pairs) :when (and value (not= "" value))]
          ^{:key label} [:<> [:dt label] [:dd value]])))

(defn- effect-summary
  "What an effect holds, read only: the peek of its row."
  [effect cues]
  (or (safely
        #(let [launchers (filter (fn [cue] (= (events/wire-id (:id effect)) (events/wire-id (:effect-id cue)))) cues)
               release (length-text (or (:release-duration effect) (get-in effect [:envelope :release])))
               params (:params effect)]
           (facts
             "Identifier" [:code (events/wire-id (:id effect))]
             "Outputs" (names-text (output-names effect))
             "Parameters" (when (map? params)
                            (not-empty (str/join ", " (for [[k spec] params]
                                                        (str (value-text k)
                                                             (when (and (map? spec) (some? (:default spec)))
                                                               (str " " (value-text (:default spec)))))))))
             "Length" (some-> (length-text (:duration effect)) (str (when release (str ", release " release))))
             "Launched by" (if (seq launchers) (str/join ", " (map (comp str display-name) launchers)) "no cue yet")
             "Tags" (names-text (tag-names effect))
             "Version" (str (:version effect 1)))))
      (facts "Identifier" [:code (events/wire-id (:id effect))])))

(defn- cue-summary
  "What a cue holds, read only: the peek of its row."
  [cue effects]
  (or (safely
        #(let [effect (some (fn [effect] (when (= (events/wire-id (:id effect)) (events/wire-id (:effect-id cue))) effect)) effects)
               params (:params cue)]
           (facts
             "Identifier" [:code (events/wire-id (:id cue))]
             "Launches" (if effect (str (display-name effect)) (str (events/wire-id (:effect-id cue)) ", which is not published"))
             "Parameters" (when (map? params)
                            (not-empty (str/join ", " (for [[k v] params] (str (value-text k) " " (value-text v))))))
             "Length" (length-text (:duration cue))
             "Priority" (when-not (contains? #{nil 0} (:priority cue)) (str (:priority cue)))
             "On reload" (some-> (:reload-policy cue) value-text (str/replace "-" " "))
             "Version" (str (:version cue 1)))))
      (facts "Identifier" [:code (events/wire-id (:id cue))])))

(defn- editing
  "What the definition editor holds, for its title and for the list: its
  kind, the published definition it is an edit of (nil for one the show
  does not have), and the name to show for it. The visual builder holds
  its own effect, whatever was loaded as source before."
  [show definition builder]
  (let [form? (= :form (:mode definition))
        kind (if form? "effects" (:kind definition "effects"))
        id (if form? (:id builder) (:loaded-id definition))
        item (when id
               (some #(when (= (events/wire-id id) (events/wire-id (:id %))) %) (get show (if (= "cues" kind) :cues :effects))))]
    {:kind kind :item item
     :title (cond (and form? (not-empty (:name builder))) (:name builder)
                  item (str (display-name item))
                  (= "cues" kind) "New cue"
                  :else "New effect")}))

(defn- definition-row
  "A published effect or cue as a selecting row. `held?` says the editor
  already holds it: with the editor out of view (`away?`, a material is
  showing), choosing it shows the editor as it was left; otherwise it is
  read from the show again."
  [kind item {:keys [held? away? peek-up?]} facts-line keywords summary]
  [row/row {:id (definition-row-id kind (:id item)) :title (str (display-name item)) :swatch (safely #(swatch item))
            :values facts-line :current? (and held? (not away?)) :lazy? true :peek-up? peek-up?
            :keywords (safely #(str/join " " (map value-text keywords)))
            :on-select #(if (and held? away?)
                          (rf/dispatch [:studio/definition-pane :definition])
                          (send! [:studio/definition-load kind (:id item)]))}
   summary])

(defn- draft-row
  "The editor's definition while the show does not have it: the row that
  is current then, and the way back to it from a material."
  [title current?]
  [row/row {:id "library/draft" :title title :status :faint :values [["" "not published"]]
            :current? current? :keywords "new draft"
            :on-select #(rf/dispatch [:studio/definition-pane :definition])}])

(defn- definition-list
  "Every definition as a one-line row: effects, cues, materials. A row
  loads its definition into the editor; the pointer resting on it peeks at
  what it holds. `held` is what the editor holds ({:kind :id :title
  :draft?}, see `editing`), `material?` that the designer is showing in
  its place."
  [show {:keys [kind id title draft?]} material?]
  (let [by-name #(sort-by (juxt (comp str/lower-case str display-name) (comp events/wire-id :id)) %)
        effects (by-name (:effects show)) cues (by-name (:cues show))
        materials @(rf/subscribe [::materials/count])
        effect-names (into {} (map (juxt (comp events/wire-id :id) (comp str display-name))) effects)
        draft (fn [of] (when (and draft? (= of kind)) [^{:key "draft"} [draft-row title (not material?)]]))
        state (fn [of item before after]
                {:held? (and (not draft?) (= of kind) (some? id) (= (events/wire-id id) (events/wire-id (:id item))))
                 :away? material?
                 :peek-up? (row/peek-up? before after)})
        show-material! #(rf/dispatch [:studio/definition-pane :material])]
    [:div#definition-list.definitions__list
     (into [row/group {:id "library/effects" :title "Effects" :meta "what the light does"
                       ;; Replace the source before the next input event, which would otherwise be overwritten.
                       :action [:button#new-definition.text-button {:data-icon "plus" :aria-label "New effect"
                                                                    :on-click #(input! [:studio/definition-new "effects"])}
                                "New"]}]
           (concat
             (draft "effects")
             (if (seq effects)
               (for [[index effect] (map-indexed vector effects)]
                 ^{:key (definition-row-id "effects" (:id effect))}
                 [definition-row "effects" effect
                  (state "effects" effect index (+ (- (count effects) index 1) (count cues) materials))
                  [["" (length-text (:duration effect))] ["" (version-text effect)]]
                  (concat ["effect" (:id effect)] (safely #(doall (output-names effect))) (tag-names effect))
                  [effect-summary effect cues]])
               (when-not (draft "effects") [[:p.row-group__empty "No effects yet. New starts one."]]))))
     (into [row/group {:id "library/cues" :title "Cues" :meta "ready to launch"
                       :action [:<>
                                [button "generate-registry-page" "Build page" [:studio/generate-page] "text-button"]
                                [:button#new-cue.text-button {:data-icon "plus" :aria-label "New cue"
                                                              :on-click #(input! [:studio/definition-new "cues"])}
                                 "New"]]}]
           (concat
             (draft "cues")
             (if (seq cues)
               (for [[index cue] (map-indexed vector cues)]
                 (let [effect (get effect-names (events/wire-id (:effect-id cue)))]
                   ^{:key (definition-row-id "cues" (:id cue))}
                   [definition-row "cues" cue
                    (state "cues" cue (+ (count effects) index) (+ (- (count cues) index 1) materials))
                    ;; A cue named after its effect says so by its name alone.
                    [["" (when (not= effect (str (display-name cue))) (or effect (events/wire-id (:effect-id cue))))]
                     ["" (length-text (:duration cue))] ["" (version-text cue)]]
                    ["cue" (:id cue) (:effect-id cue)]
                    [cue-summary cue effects]]))
               (when-not (draft "cues") [[:p.row-group__empty "No cues yet. New starts one for the first effect."]]))))
     [row/group {:id "library/materials" :title "Materials" :meta "optics for effect blocks"
                 :action [:button#new-material.text-button
                          {:data-icon "plus" :aria-label "New material"
                           :on-click #(do (rf/dispatch-sync [::materials/new]) (show-material!))}
                          "New"]}
      [materials/rows material? show-material! (+ (count effects) (count cues))]]]))

(defn- definition-title
  "What the editor holds: the definition's name and kind, or that the show
  does not have it yet."
  [{:keys [kind item title]}]
  [:h2.definition-title
   (when item [:span.row__square {:style {"--row-swatch" (safely #(swatch item))} :aria-hidden true}])
   title
   [:small (cond (nil? item) "not published"
                 (= "cues" kind) "Cue"
                 :else "Effect")]])

(defn- definition-editor [db]
  (let [show (:show db) ui (:ui db) definition (:definition ui)]
    [:section.definition-editor {:aria-label "Definition editor"}
     [:div.definition-toolbar
      [definition-title (editing show definition (:builder ui))]
      [:div#editor-modes.segmented {:role "group" :aria-label "Editing mode"}
       (for [[mode title] [[:source "EDN source"] [:form "Visual builder"]]]
         (let [selected? (= mode (:mode definition))]
           ^{:key mode} [:button {:class (when selected? "selected") :data-editor-mode (name mode) :aria-pressed selected?
                                  :on-click #(set-ui! [:definition :mode] mode)} title]))]
      [:button#publish-definition.button.primary {:disabled (boolean (:publishing? definition))
                                                   :on-click #(send! [:studio/definition-publish])} "Validate & publish"]]
     [:div.definition-feedback
      [:span#definition-status.small.muted (:status definition "Ready to create")]
      [:div#validation-result.validation-result {:class (when (:error? definition) "error") :role "status" :aria-live "polite"}
       (:result definition "")]]
     [:div.form-body
      [:div#source-editor {:hidden (= :form (:mode definition))}
       (if (= :neovim (:engine definition))
         [interop/neovim definition]
         [:<> [:label.sr-only {:html-for "definition-source"} "Declarative EDN definition"]
          [code-area/<code-area> {:id "definition-source" :language "edn" :value (:source definition "") :aria-describedby "source-help"
                                  :on-change #(input! [:studio/definition-source (input-value %)])
                                  :on-key-down (fn [event]
                                                 (when (and (or (.-ctrlKey event) (.-metaKey event)) (= "Enter" (.-key event)))
                                                   (.preventDefault event) (send! [:studio/definition-publish])))}]])
       [:p#source-help.muted.small "EDN is data. Publishing validates the definition and compiles its effect expressions; arbitrary Clojure is not evaluated."]]
      (when (and (= :library (:view ui)) (= :source (:mode definition)) (= "effects" (:kind definition)))
        [block-builder/source-field (:source definition) #(input! [:studio/apply-block-source (:source definition) %])])
      [visual-builder db]]
     ;; How this browser edits, not part of any definition: one quiet line.
     [:div.definition-settings
      [:label "Editor" [:select#editor-engine {:value (name (:engine definition :textarea)) :disabled (= :form (:mode definition))
                                               :on-change #(send! [:studio/editor-engine (keyword (input-value %))])}
                        [:option {:value "textarea"} "Text editor"] [:option {:value "neovim"} "Neovim · WASM"]]]
      [:label.auto-publish [checkbox/input {:id "auto-publish" :checked (boolean (:auto? definition))
                                            :on-change #(set-ui! [:definition :auto?] (checked? %))}]
       "Publish valid edits"]]]))

(defn- definition-view [db]
  (let [show (:show db) ui (:ui db) definition (:definition ui)
        library? (= :library (:view ui))
        ;; The designer shows in the editor's place only while it has a
        ;; material: another show empties it, and the editor is back.
        material? (and (= :material (:pane definition)) @(rf/subscribe [::materials/designing?]))
        {:keys [kind item title]} (editing show definition (:builder ui))
        ;; A definition the show does not have is a row of its own while it
        ;; shows, and for as long as it holds something to come back to.
        draft? (and (nil? item)
                    (or (not material?) (= :form (:mode definition)) (events/definition-unsaved? definition)))]
    [:section#view-library.view {:hidden (not library?)}
     [:div.view-heading
      [:h1 "Definitions"]
      [row/view-filter {:placeholder "Filter effects, cues and materials…"}]]
     ;; The list's material rows read the library each time Definitions
     ;; comes to the front, once there is a show to read it from.
     (when (and library? show)
       ^{:key [(:runtime-id show) (:show-id show) (:epoch show)]} [materials/library])
     [:div.definitions
      [definition-list (select-keys show [:effects :cues]) {:kind kind :id (:id item) :title title :draft? draft?} material?]
      [:div#definition-editor.definitions__detail
       ;; Both stay mounted: the definition editor keeps its text and its
       ;; Neovim while a material is designed.
       [:div {:hidden material?} [definition-editor db]]
       (when (and library? material?) [materials/designer])]]]))

(defn- dialog [attrs & children]
  (into [:dialog (assoc attrs :ref (fn [node] (when (and node (not (.-open node))) (.showModal node))))] children))

(defn- cancel-macro-picker! []
  (input! [:studio/macro-picker-back])
  (r/after-render #(some-> (.getElementById js/document "add-to-saved-macro") .focus)))

(defn- cue-macro-picker [db {:keys [macro-id request error] :as picker}]
  (let [macros (events/saved-macros db)
        ids (into {} (map (juxt (comp pr-str :id) :id)) macros)
        selected? (contains? ids (pr-str macro-id))]
    [:form {:aria-busy (boolean request)
            :on-submit (fn [event] (.preventDefault event) (send! [:studio/macro-picker-submit]))}
     (if (seq macros)
       [:div.form-row
        [:label {:html-for "cue-saved-macro"} "Saved macro"
         [:select#cue-saved-macro {:auto-focus true :disabled (boolean request)
                                 :value (if selected? (pr-str macro-id) "")
                                 :on-change #(set-ui! [:macro-picker] (assoc picker :macro-id (get ids (input-value %)) :error nil))}
          [:option {:value ""} "Choose a macro"]
          (for [macro macros :let [id (pr-str (:id macro))]]
            ^{:key id} [:option {:value id} (display-name macro)])]]]
       [:p "No saved macros. Save a macro in Compose to add cues here."])
     (when error [:p {:role "alert"} error])
     [:div.button-row
      [:button.button {:data-icon "x" :type "button" :auto-focus (empty? macros) :disabled (boolean request)
                       :on-click cancel-macro-picker!} "Cancel"]
      [:button.button.primary {:type "submit"
                               :disabled (or (boolean request) (not selected?) (not (get-in db [:connection :connected?])))}
       (cond request "Adding…" (events/macro-picker-retry? db picker) "Retry append" :else "Add cue")]]]))

(defn- cue-actions [db]
  (when-let [cell (get-in db [:ui :action-cell])]
    (let [projection (get-in db [:server-projection :view])
          cue (find-id (:cues projection) (:typed-cue-id cell))
          occupied? (some? (:typed-cue-id cell))
          clipboard (get-in db [:ui :clipboard])
          assigned (or (get-in db [:ui :assign-cue]) (:id (first (get-in db [:show :cues]))))
          picker (get-in db [:ui :macro-picker])]
      [dialog {:id "cue-actions" :class (if picker "action-dialog cue-macro-dialog" "action-dialog")
               :aria-labelledby "action-cue-name"
               :on-cancel (fn [event]
                            (.preventDefault event)
                            (when-not (:request picker)
                              (if picker (cancel-macro-picker!) (send! [:studio/close-actions]))))}
       [:div.dialog-header
        [:div (when-not picker [:span.eyebrow "CUE ACTIONS"])
         [:h2#action-cue-name (if picker (str "Add " (:cue-name picker) " to macro")
                                  (or (:cue-name cell) "An open space"))]]
        [:button.icon-button {:data-icon "x" :aria-label "Close actions" :disabled (boolean (:request picker))
                              :on-click #(send! [:studio/close-actions])}]]
       (if picker
         [cue-macro-picker db picker]
         [:<>
          (when-not occupied?
            [:div#assign-cue-row.form-row.add-slot
             [:select#assign-cue {:aria-label "Choose a cue for this empty cell" :value (or assigned "")
                                 :on-change #(set-ui! [:assign-cue] (input-value %))}
              (for [item (get-in db [:show :cues])] ^{:key (:id item)} [:option {:value (:id item)} (display-name item)])]
             [:button#assign-cue-button.button.primary {:data-icon "map-pin" :disabled (nil? assigned)
                                                        :on-click #(send! [:studio/cue-action :assign])} "Place cue"]])
          (when cue [spatial/cue-target-picker (:id cue)])
          [:div.radial-actions
           (for [[action icon title] (cond-> [[:launch "▷" "One-shot"]]
                                      (not= "off" (get-in db [:ui :launch-grid])) (conj [:launch-now "▷" "One-shot now"])
                                      true (into [[:inspect "⌁" "Inspect"] [:copy "⧉" "Copy cue"]
                                                  [:paste "↙" "Paste here"] [:compose "+" "Add to composition"]
                                                  [:edit "⌘" "Edit definition"] [:remove "−" "Clear cell"]]))]
             ^{:key action} [:button {:data-cue-action (name action)
                                      :disabled (if (= action :paste) (or (nil? clipboard) occupied?) (nil? cue))
                                      :on-click #(send! [:studio/cue-action action])} [:span icon] title])]
          (when occupied? [button "add-to-saved-macro" "Add to macro" [:studio/macro-picker-open]])
          (when (and cue (not (some #{(:id cue)} (:held-blackout-cue-ids projection))))
            [cue-staging/stage-button db (:id cue)])
          (when-let [error (:error cell)] [:p {:role "alert"} error])
          [:p.small.muted "These actions are also available with Shift + F10 on a focused cell."]])])))

(rf/reg-sub ::prompt (fn [db _] (get-in db [:ui :prompt])))

(defn- prompt-dialog []
  (when-let [prompt @(rf/subscribe [::prompt])]
    [dialog {:id "text-prompt" :class "prompt-dialog" :aria-labelledby "text-prompt-title"
             :on-cancel (fn [event] (.preventDefault event) (send! [:studio/prompt-cancel]))}
     [:form#text-prompt-form {:on-submit (fn [event] (.preventDefault event) (send! [:studio/prompt-submit]))}
      [:h2#text-prompt-title (:title prompt)]
      [:label [:span#text-prompt-label (:label prompt)]
       [:input#text-prompt-input {:required true :max-length 80 :auto-focus true :value (:value prompt "")
                                 :on-change #(set-ui! [:prompt :value] (input-value %))}]]
      [:div.button-row [button "text-prompt-cancel" "Cancel" [:studio/prompt-cancel]]
       [:button.button.primary {:data-icon "plus" :type "submit"} "Create"]]]]))

(rf/reg-sub ::session-meta
  (fn [db _]
    (str (count (get-in db [:show :rig :fixtures])) " fixtures · " (count (get-in db [:show :cues])) " cues · revision " (get-in db [:show :revision] 0))))

(defn- footer []
  [:footer.workspace-footer
   [:span "TOLGLOW STUDIO " [:span.muted "/"] " "
    [:span#session-meta @(rf/subscribe [::session-meta])]]
   [:span.mobile-file-actions [file-actions true]]
   [command-palette/footer-hint]])

(defn- operator-history []
  (let [{:keys [open?] :as inspector} @(rf/subscribe [:operator-history/inspector])]
    (when open?
      [history/panel
       (assoc inspector
              :dispatch-local! #(input! [:operator-history/inspect %])
              :command! #(send! [:operator-history/navigate %1 %2])
              :on-close (fn [_]
                          (send! [:operator-history/close])
                          (some-> (.getElementById js/document "open-operator-history") .focus)))])))

(defn- with-db
  "Render (panel db & args) from the whole app-db. Only for panels that are
  shown rarely (an open dialog, the Develop view, a saved layout's added
  tiles); every other panel subscribes to its own slice."
  [panel & args]
  (into [panel @(rf/subscribe [:studio/db])] args))

(def ^:private view-tabs-paths [[:view-tabs] [:ui :view] [:ui :panel-windows] [:window :show] [:show :rig :name]])

(def ^:private main-paths
  ;; Detached views (#669): which views have a window (panel-window/detached?),
  ;; the placeholder's and each window's phase.
  [[:ui :view] [:ui :panel-windows] [:view-tabs :active] [:show :status :error :message] [:connection]])

(def ^:private folder-notice-paths [[:show :show-folder] [:ui :show-folder-notices]])

(defn- folder-notice [db] [checkpoints/folder-notice (checkpoints/notice-props db)])

(def ^:private composition-paths
  [[:ui :view] [:ui :composition] [:ui :composition-saved-id] [:ui :composition-started?] [:ui :slot-cue] [:show :cues] [:show :effects]
   [:show :compositions]])

(def ^:private rig-paths
  ;; The rig editor's Room reads the show's spatial settings, which the rig
  ;; view's props did not carry before slices.
  [[:ui :view] [:ui :rig-draft] [:ui :rig-dirty?] [:ui :rig-editor] [:ui :preview-settings] [:ui :page-id]
   [:ui :fixture-library] [:show] [:server-presentation] [:session] [:server-projection :view :settings :spatial]])

(def ^:private definition-paths
  [[:ui :view] [:ui :definition] [:ui :builder]
   [:show :effects] [:show :cues] [:show :pages] [:show :runtime-id] [:show :show-id] [:show :epoch]])

(def ^:private chat-paths
  [[:chat] [:ui :view] [:ui :provider-form] [:ui :chat-draft] [:show :rig :fixtures] [:show :cues]])

(def ^:private connections-paths
  [[:show :cues] [:show :transport]
   [:show :settings :output :presentation] [:show :settings :controllers :push-display]])

(def ^:private kept-mounted
  "Views that stay mounted, hidden, while another view shows."
  #{:perform :library :assistant})

(defn- view-content
  "One view's content for `db`, whose current view is `view`. The main page
  and a detached view's window (#669) render the same content. Each panel
  reads its own slice of app-db, with `db`'s current view in place of the
  main page's: a view in its own window is the current view there. A view
  reads the current view only to compare it with itself, so a hidden view
  sees one constant and navigating between other views leaves it alone."
  [db view]
  (let [as {[:ui :view] (if (= view (get-in db [:ui :view])) view ::elsewhere)}]
    (case view
      :perform [perform-view as]
      :compose [db-slice/view-as as composition-paths composition-view]
      :rig [db-slice/view-as as rig-paths rig-view]
      :library [db-slice/view-as as definition-paths definition-view]
      :assistant [db-slice/view-as as chat-paths chat/panel]
      :connections [db-slice/view connections-paths connections/panel]
      :develop [with-db workspace/panel]
      :debug [debug/panel]
      nil)))

(defn- main-area [db]
  (let [error (or (get-in db [:show :status :error :message]) (get-in db [:connection :error]))
        connected? (get-in db [:connection :connected?])
        current (get-in db [:ui :view])
        detached (set (view-tabs/detached-views db))]
    [:main#main (merge {:tab-index -1} (view-tabs/panel-attributes db))
     (when (or error (not connected?))
       [:div#connection-banner.connection-banner {:role "status"}
        (or error "Connecting to the studio. Cue controls become available when the show is ready.")])
     [db-slice/view folder-notice-paths folder-notice]
     ;; A detached view renders only in its own window, never here as well.
     ;; Views in navigation order, from the one route table.
     (for [view (view-tabs/views)
           :when (and (not (detached view)) (or (kept-mounted view) (= view current)))]
       (with-meta (view-content db view) {:key view}))
     (when (detached current) [view-tabs/placeholder db current])
     [view-tabs/windows db view-content]
     [footer]]))

(rf/reg-sub ::checkpoint-props (fn [db _] (checkpoints/view-props db)))

(defn- checkpoint-panel [] [checkpoints/panel @(rf/subscribe [::checkpoint-props])])

(rf/reg-sub ::action-cell (fn [db _] (get-in db [:ui :action-cell])))

(defn- cue-actions-dialog
  "The cue actions dialog reads the whole db, but only while it is open."
  []
  (when @(rf/subscribe [::action-cell]) [with-db cue-actions]))

(rf/reg-sub ::toast (fn [db _] (get-in db [:ui :toast])))

(defn studio []
  (let [toast @(rf/subscribe [::toast])]
    [:<>
     [:a.skip {:href "#main"} "Skip to show controls"]
     [db-slice/view sidebar-paths sidebar]
     [:div.workspace [db-slice/view topbar-paths topbar] [db-slice/view view-tabs-paths view-tabs/strip]
      [db-slice/view main-paths main-area]]
     [cue-actions-dialog] [prompt-dialog] [checkpoint-panel] [operator-history] [repl/console-view] [command-palette/palette] [command-palette/recording-indicator] [:div.mode-chips [command-palette/vim-mode-line] [command-palette/push-mode-indicator]]
     (when toast
       [:div#toast.toast {:class (when (:error? toast) "error") :role "status" :aria-live "polite"} (:message toast)])]))

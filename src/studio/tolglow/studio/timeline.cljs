(ns tolglow.studio.timeline
  "Musical timeline for the Perform view (#646). Now is fixed at the centre:
  the left half has played and the right half is upcoming. The panel leases
  the shared [:timeline/view window] projection, the same map the REPL reads
  with (show/timeline runtime), and only maps its beats to pixels. One
  animation-frame loop owned by the mounted panel slides the lanes under the
  centre line between committed transport samples."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [re-frame.db :as rf-db]
            [reagent.core :as r]
            [reagent.ratom :as ratom]
            [tolglow.studio.parameter-widgets :as widgets]
            [tolglow.studio.state-socket :as socket]
            [tolglow.studio.timeline-drop :as drop]
            [tolglow.studio.timeline-model :as model]
            [tolglow.studio.timeline-pinch :as pinch]
            [tolglow.studio.view-tabs :as view-tabs]
            [tolglow.studio.visibility :as visibility]))

(def query-id :timeline/view)

(def lanes [[:events "Events"] [:audio "Audio"] [:sections "Sections"] [:grid "Grid"]])

(defn settings [db]
  (merge {:open? true :bars model/default-bars :collapsed #{}} (get-in db [:ui :timeline])))

(defn window-request [{:keys [bars zoom-window]}]
  (or zoom-window {:bars bars}))

(rf/reg-sub ::settings (fn [db _] (settings db)))

(defn- stream-ready? [db]
  (and (true? (get-in db [:connection :connected?])) (not (:awaiting-full? db))))

(rf/reg-sub ::stream-ready? (fn [db _] (stream-ready? db)))

;; On the main page's Perform view or in a detached Perform window (#669).
(rf/reg-sub ::visible? (fn [db _] (view-tabs/shown? db :perform)))

(defn toggle-selection [db id]
  (assoc-in db [:ui :timeline :selected] (when (not= id (get-in db [:ui :timeline :selected])) id)))

(rf/reg-event-db ::select (fn [db [_ id]] (toggle-selection db id)))

(defn- set-ui! [key value] (rf/dispatch-sync [:studio/ui-set [:timeline key] value]))

(defn- wire [value] (if (keyword? value) (subs (str value) 1) (str value)))

(defn- px [value] (str (.toFixed value 2) "px"))

;; Icons ---------------------------------------------------------------------------

(def ^:private icon-paths
  "One glyph per action category, drawn on a 16-unit grid."
  {"cue" [[:path {:d "M5 3.2v9.6L13 8z" :class "solid"}]]
   "instance" [[:rect {:x 4 :y 4 :width 8 :height 8 :rx 1.2 :class "solid"}]]
   "param" [[:path {:d "M2.5 8h11"}] [:circle {:cx 10 :cy 8 :r 2.4 :class "solid"}]]
   "ramp" [[:path {:d "M2.5 12.5C7 12.5 8 3.5 13.5 3.5"}]]
   "master" [[:path {:d "M8 2.5v11M4.5 13.5h7"}] [:rect {:x 5.2 :y 5 :width 5.6 :height 3 :rx 0.8 :class "solid"}]]
   "variable" [[:path {:d "M5.5 2.5c-2 0-1 5.5-3 5.5 2 0 1 5.5 3 5.5M10.5 2.5c2 0 1 5.5 3 5.5-2 0-1 5.5-3 5.5"}]]
   "macro" [[:path {:d "M3 4.5h10M3 8h7M3 11.5h10"}]]
   "scene" [[:circle {:cx 8 :cy 8 :r 2.6 :class "solid"}]
            [:path {:d "M8 1.8v2M8 12.2v2M1.8 8h2M12.2 8h2M3.6 3.6l1.4 1.4M11 11l1.4 1.4M12.4 3.6L11 5M5 11l-1.4 1.4"}]]
   "callback" [[:path {:d "M6 4.5L2.5 8 6 11.5M10 4.5L13.5 8 10 11.5"}]]
   "auto" [[:path {:d "M2.5 11.5l3-4 2.5 2.5 3-5 2.5 3"}] [:circle {:cx 13.5 :cy 8 :r 1.4 :class "solid"}]]})

(defn- icon [category]
  (into [:svg.timeline-icon {:view-box "0 0 16 16" :aria-hidden true :focusable "false"}]
        (get icon-paths (wire category) [[:circle {:cx 8 :cy 8 :r 3 :class "solid"}]])))

;; Store and frame loop -----------------------------------------------------------------

(def ^:private parts
  [:request :window :meter :grid :events :ramps :sections :audio :audio-status :meters :feel :clock])

(defn new-store []
  {:parts (into {} (map (fn [key] [key (r/atom nil)])) parts)
   :width (r/atom nil) :origin (r/atom nil) :status (r/atom :loading) :stale (r/atom nil)
   :playhead (atom nil) :layers (atom #{}) :canvas (atom nil) :audio-cache (atom {}) :match-clock (atom nil)
   :match-visible? (r/atom false)
   :drawn (atom nil) :lines (atom {}) :frame (atom nil)})

(defn- part [store key] @(get-in store [:parts key]))

(defn install!
  "Split a committed projection into per-lane cells, so a lane re-renders only
  when its own data changed, and give the playhead its next sample."
  [store view now]
  (when (map? view)
    (let [position (:position view)
          audio (:audio view)
          reference (:reference audio)
          derived {:clock {:bar (:bar position) :phrase (:phrase position)
                           :beat (when (number? (:beat position)) (js/Math.floor (:beat position)))
                           :bpm (:bpm view) :playing? (:playing? view)}
                   :audio-status (cond-> {:available? (:available? audio) :timing-valid? (:timing-valid? audio)
                                              :empty? (empty? (:columns audio))}
                                   (:available? reference) (assoc :confidence (:confidence reference)))}]
      (if (and (:available? reference) (= :ready @(:status store)))
        (let [key (:lock-key reference)
              deadline (+ now (:valid-for-ms reference))]
          (swap! (:match-clock store)
                 (fn [previous]
                   {:key key :deadline (if (= key (:key previous))
                                         (min deadline (:deadline previous)) deadline)})))
        (reset! (:match-clock store) nil))
      (doseq [[key cell] (:parts store)]
        (let [value (get derived key (get view key))]
          (when (not= value @cell) (reset! cell value))))
      (when-let [scale (model/scale @(:width store) (:window view))]
        (let [origin (model/origin @(:origin store) (:window view) scale)]
          (when (not= origin @(:origin store)) (reset! (:origin store) origin))))
      (swap! (:playhead store) model/accept (select-keys view [:beat :time-ms :playing? :epoch]) now))))

(defn- number-attribute [el name]
  (let [value (js/parseFloat (.getAttribute el name))]
    (when (js/Number.isFinite value) value)))

(defn- place-layer!
  "Slide one layer so `beat` sits under the centre line, from the origin and
  scale its children were positioned with."
  [el beat]
  (when-let [transform (model/translation {:ppb (number-attribute el "data-ppb")
                                           :centre (number-attribute el "data-centre")}
                                          (number-attribute el "data-origin")
                                          (number-attribute el "data-shift")
                                          beat)]
    (set! (.. el -style -transform) transform)))

(defn- audio-columns
  "Cache each set of measured colours independently of the animation clock."
  [store side columns]
  (let [cache (get @(:audio-cache store) side)]
    (if (and cache (identical? columns (:columns cache)))
      (:list cache)
      (let [band (if (= side :future) 3 5)
            entry (fn [[i row]]
                    (let [old (get (:entries cache) i)]
                      [i (if (and old (= row (aget old 1)))
                           old
                           #js [i row (widgets/audio-bin-color {:low (nth row band) :mid (nth row (inc band))
                                                               :high (nth row (+ 2 band))})])]))
            entries (into {} (map entry) columns)
            list (into-array (vals entries))]
        (swap! (:audio-cache store) assoc side {:columns columns :list list :entries entries})
        list))))

(defn- paint-columns! [context list placement beat {:keys [centre width] :as scale} height]
  (.save context)
  (.beginPath context)
  (if placement
    (do (.rect context centre 0 (- width centre) height)
        (set! (.-globalAlpha context) 0.46))
    (.rect context 0 0 centre height))
  (.clip context)
  (dotimes [index (alength list)]
    (let [entry (aget list index)
          row (aget entry 1)
          rect (if placement
                 (model/recording-rect (aget entry 0) row placement beat scale height)
                 (model/column-rect row beat scale height))]
      (when-let [[x w y h] rect]
        (set! (.-fillStyle context) (aget entry 2))
        (.fillRect context x y (max 1 (- w 0.4)) h))))
  (.restore context))

(defn- draw-audio! [store canvas beat]
  (let [width (.-clientWidth canvas) height (.-clientHeight canvas)
        ppb (number-attribute canvas "data-ppb") centre (number-attribute canvas "data-centre")
        audio (part store :audio)
        visible? (and (= :ready @(:status store))
                      (boolean (when-let [deadline (:deadline @(:match-clock store))]
                                 (< (.now js/performance) deadline))))
        live (audio-columns store :past (:columns audio))
        future (audio-columns store :future (when visible? (get-in audio [:reference :columns])))
        placement (when visible? (get-in audio [:reference :placement]))
        key [live future placement beat width height ppb]]
    (when (not= visible? @(:match-visible? store)) (reset! (:match-visible? store) visible?))
    (when (and (pos? width) (pos? height) ppb centre (number? beat) (not= key @(:drawn store)))
      (let [ratio (or (.-devicePixelRatio js/window) 1)
            pixel-width (js/Math.round (* width ratio)) pixel-height (js/Math.round (* height ratio))
            context (.getContext canvas "2d")
            scale {:ppb ppb :centre centre :width width}]
        (when (or (not= pixel-width (.-width canvas)) (not= pixel-height (.-height canvas)))
          (set! (.-width canvas) pixel-width)
          (set! (.-height canvas) pixel-height))
        (.setTransform context ratio 0 0 ratio 0 0)
        (.clearRect context 0 0 width height)
        (paint-columns! context live nil beat scale height)
        (when placement (paint-columns! context future placement beat scale height))
        (reset! (:drawn store) key)))))

(defn- frame! [store]
  (when-let [beat (model/position @(:playhead store) (.now js/performance))]
    (doseq [el @(:layers store)] (place-layer! el beat))
    (when-let [canvas @(:canvas store)] (draw-audio! store canvas beat))))

(defn- start-loop! [store]
  (letfn [(tick [_]
            (frame! store)
            (reset! (:frame store) (js/requestAnimationFrame tick)))]
    (reset! (:frame store) (js/requestAnimationFrame tick))))

(defn- stop-loop! [store]
  (when-let [id @(:frame store)] (js/cancelAnimationFrame id))
  (reset! (:frame store) nil))

(defn- layer
  "Beat-positioned content that the frame loop slides. :shift is the left edge
  of a clipping parent, for the past-only and future-only halves.

  The render writes the transform for the current playhead together with the
  children's positions. A zoom, resize or origin move then commits new
  positions and their matching transform in one DOM update. Leaving the
  transform to the next frame-loop tick showed one painted frame of new
  positions under the old transform whenever Reagent rendered after that
  frame's tick. Zooming out then shifted every item left by the playhead's
  distance from the origin at the new scale, often hundreds of pixels, so
  upcoming events appeared behind now (#801)."
  [store _ & _]
  (let [node (volatile! nil)
        ref (fn [el]
              (when-let [old @node] (swap! (:layers store) disj old))
              (vreset! node el)
              (when el
                (swap! (:layers store) conj el)
                (place-layer! el (model/position @(:playhead store) (.now js/performance)))))]
    (fn [_ {:keys [scale origin shift class]} & children]
      (let [transform (model/translation scale origin shift (model/position @(:playhead store) (.now js/performance)))]
        (into [:div.timeline-layer {:class class :ref ref :data-origin origin :data-ppb (:ppb scale)
                                    :data-centre (:centre scale) :data-shift (or shift 0)
                                    :style (when transform {:transform transform})}]
              children)))))

(defn- playhead-now
  "[beat bpm] at this instant: the displayed playhead and the committed tempo."
  [store]
  [(model/position @(:playhead store) (.now js/performance)) (:bpm @(get-in store [:parts :clock]))])

(defn- geometry [store]
  (let [window (part store :window)
        scale (model/scale @(:width store) window)
        origin @(:origin store)]
    (when (and scale (number? origin)) {:scale scale :origin origin :window window})))

;; Lanes ---------------------------------------------------------------------------------

(defn- curve [{:keys [shape shape-progress stopped-level] :as item} fill?]
  (when-let [{:keys [end-x points]} (model/curve-path shape (model/falling? item) shape-progress stopped-level)]
    [:svg.timeline-curve {:view-box (str "0 -0.15 " end-x " 1.3") :preserve-aspect-ratio "none"
                          :aria-hidden true :focusable "false"}
     (when fill? [:polygon {:points (str "0,1.15 " points " " end-x ",1.15")}])
     [:polyline {:points points :vector-effect "non-scaling-stroke"}]]))

(defn- item-style [{:keys [left right line]}]
  {:left (px left) :top (px (* line model/line-height)) :width (px (- right left))})

(defn movable?
  "A scheduled event Studio may drag along the timeline or off it: one that
  has not fired and that :schedule/move and :schedule/cancel accept. Ramps
  keep their span; only point events move."
  [{:keys [kind state cancellable?]}]
  (and cancellable? (not= :ramp kind) (= "pending" (wire state))))

(defn- drag-handlers
  "Pointer and keyboard handlers that let a scheduled event be dragged to a new
  beat, dragged off the timeline to cancel it, nudged with Alt+arrows or
  cancelled with Delete. A press that became a drag swallows its click."
  [store item dragged? nudged]
  (let [{:keys [event-id title category beat]} item
        nudge! (fn [steps]
                 (when-let [{:keys [scale]} (geometry store)]
                   (let [unit (drop/snap-unit (:ppb scale) (part store :meter))
                         ;; Presses faster than the owner's confirmation step
                         ;; on from the last requested beat, not the drawn one.
                         {:keys [from to]} @nudged
                         base (if (= from beat) to beat)
                         to (+ base (* steps unit))
                         [now bpm] (playhead-now store)]
                     (if (drop/still-future? {:state :future :beat to} now bpm)
                       (do (vreset! nudged {:from beat :to to})
                           (rf/dispatch [::drop/move event-id to]))
                       (rf/dispatch [:studio/failure "An event can only move ahead of now."])))))]
    {:on-pointer-down (fn [event]
                        (when (= 0 (.-button event))
                          (vreset! dragged? false)
                          (.setPointerCapture (.-currentTarget event) (.-pointerId event))
                          (drop/begin! (.-pointerId event) {:kind :event :event-id event-id :label title
                                                            :category (wire category) :beat beat}
                                       (.-clientX event) (.-clientY event) (.-pointerType event))))
     :on-pointer-move #(drop/move! (.-pointerId %) (.-clientX %) (.-clientY %))
     :on-pointer-up #(when (drop/finish! (.-pointerId %)) (vreset! dragged? true))
     :on-pointer-cancel #(drop/cancel! (.-pointerId %))
     :on-lost-pointer-capture #(drop/cancel! (.-pointerId %))
     :on-key-down (fn [event]
                    (case (.-key event)
                      ("ArrowLeft" "ArrowRight")
                      (when (.-altKey event)
                        (.preventDefault event)
                        ;; A held key would flood the owner with moves.
                        (when-not (.-repeat event)
                          (nudge! (if (= "ArrowLeft" (.-key event)) -1 1))))
                      ("Delete" "Backspace")
                      (do (.preventDefault event) (rf/dispatch [::drop/cancel event-id]))
                      nil))}))

(defn- event-button [store item selected? select!]
  (r/with-let [dragged? (volatile! false) nudged (volatile! nil)]
    (let [{:keys [event-id category state title caption]} item
          movable (movable? item)]
      [:button.timeline-event
       (merge {:type "button" :style (item-style item)
               :class [(when selected? "selected") (when (and movable @(r/track drop/dragging? event-id)) "dragged")]
               :data-event-id event-id :data-category (wire category) :data-state (wire state)
               :data-movable (when movable true)
               :aria-label (model/item-label item) :aria-pressed selected?
               :aria-keyshortcuts (when movable "Alt+ArrowLeft Alt+ArrowRight Delete")
               :title (str title " · " (model/state-label state)
                           (when movable " · drag to move, drag off the timeline or press Delete to cancel"))
               :on-click (fn [_] (if @dragged? (vreset! dragged? false) (select! item)))}
              (when movable (drag-handlers store item dragged? nudged)))
       [:span.timeline-chip [icon category]]
       (when (pos? caption) [:span.timeline-caption title])])))

(defn- drop-marker
  "Where the dragged cue or event would land, in the sliding layer so it moves
  with the beats under it. A cue with a length shows its span."
  [store scale origin]
  (let [{:keys [active? target kind label] :as dragged} @drop/drag]
    (when (and active? (number? (:beat target)))
      (let [left (model/x scale origin (:beat target))
            beats (when (= :cue kind)
                    (drop/cue-beats dragged (part store :meter) (:bpm (part store :clock))))
            width (when (and (= :future (:state target)) (number? beats) (pos? beats)) (* beats (:ppb scale)))]
        [:div.timeline-drop-marker {:data-state (name (:state target)) :aria-hidden true
                                    :style {:left (px left) :width (when width (px width))}}
         [:span.timeline-drop-marker__label label]]))))

(defn- ramp-button [item selected? select!]
  (let [{:keys [event-id state title span]} item]
    [:button.timeline-ramp
     {:type "button" :style (item-style item) :class (when selected? "selected")
      :data-event-id event-id :data-category "ramp" :data-state (wire state)
      :aria-label (model/item-label item) :aria-pressed selected?
      :title (str title " · " (model/state-label state))
      :on-click #(select! item)}
     [:span.timeline-ramp-span {:style {:width (px span)}}
      [curve item false]]
     [:span.timeline-ramp-label [icon :ramp] title]]))

(defn- ramp-fill
  "The same bar in the past-only half: the part left of now is the progress."
  [item]
  [:div.timeline-ramp-fill {:style (assoc (item-style item) :width (px (:span item)))
                            :data-state (wire (:state item))}
   [curve item true]])

(defn overflow-picker [{:keys [items] :as group} select!]
  (let [label (str "Choose from " (count items) " overlapping timeline items")]
    (into [:select.timeline-event.timeline-overflow
           {:style (item-style group)
            :data-overflow (count items) :aria-label label :title label :value ""
            :on-change (fn [event]
                         (let [value (.. event -target -value)]
                           (when-let [item (some #(when (= value (:key %)) %) items)]
                             (select! item))))}
           [:option {:value "" :disabled true} (str "+" (count items))]]
          (for [item items]
            ^{:key (:key item)} [:option {:value (:key item)} (model/item-label item)]))))

(defn events-lane [store selected select!]
  (when-let [{:keys [scale origin window]} (geometry store)]
    (let [boxes (concat (map #(model/event-box scale origin %) (part store :events))
                        (keep #(model/ramp-box scale origin %) (part store :ramps)))
          {:keys [items lines assignment]} (model/stack boxes @(:lines store) 4)
          selected-key (:key (model/selected-item items selected))
          choose! (fn [item] (select! (when (not= selected-key (:key item)) item)))
          items (if (model/overview? window)
                  (let [beat (get-in @(:playhead store) [:sample :beat])
                        visible-left (model/x scale origin (- beat (:past-beats window)))]
                    (model/group-overflow items visible-left))
                  items)
          ramps (filter #(= :ramp (:kind %)) items)]
      (reset! (:lines store) assignment)
      [:div.timeline-lane-body {:style {:height (px (* (max 1 lines) model/line-height))}}
       [:div.timeline-past {:style {:width (px (:centre scale))} :aria-hidden true}
        (into [layer store {:scale scale :origin origin}]
              (for [item ramps] ^{:key (:key item)} [ramp-fill item]))]
       (into [layer store {:scale scale :origin origin :class "interactive"}]
             (for [item items
                   :let [selected? (= selected-key (:key item))]]
               (with-meta (case (:kind item)
                            :overflow [overflow-picker item choose!]
                            :ramp [ramp-button item selected? choose!]
                            [event-button store item selected? choose!])
                 {:key (:key item)})))
       [layer store {:scale scale :origin origin :class "timeline-drop-layer"} [drop-marker store scale origin]]
       (when (empty? items) [:p.timeline-empty [:span "Nothing scheduled in this window"]])])))

(defn audio-lane [store]
  (r/with-let [ref (fn [el] (reset! (:canvas store) el) (reset! (:drawn store) nil))]
    (let [scale (:scale (geometry store))
          {:keys [available? timing-valid? empty? confidence]} (part store :audio-status)]
      [:div.timeline-lane-body.timeline-audio
       [:canvas {:ref ref :data-ppb (:ppb scale) :data-centre (:centre scale)
                 :role "img" :aria-label (if @(:match-visible? store)
                                          "Captured audio before now and matched recording ahead"
                                          "Captured audio, scrolling into the past from now")}]
       (when (and @(:match-visible? store) (number? confidence))
         [:span.timeline-match.timeline-wave-match (str "Match " (js/Math.round (* 100 confidence)) "%")])
       (cond
         (not available?) [:p.timeline-empty [:span "No captured audio"]]
         (false? timing-valid?) [:p.timeline-empty [:span "Capture timing is not valid"]]
         (and empty? (false? (:playing? (part store :clock)))) [:p.timeline-empty [:span "Transport stopped"]])])))

(defn- confidence-text [confidence]
  (when (number? confidence) (str (js/Math.round (* 100 confidence)) "%")))

(defn- section-block [scale origin window {:keys [label confidence state source] :as section}]
  (let [{:keys [left width]} (model/section-box scale origin section window)]
    [:div.timeline-section {:style {:left (px left) :width (px width)}
                            :data-state (wire state) :data-source (wire source)
                            :title (str label (when-let [text (confidence-text confidence)] (str " · " text " confidence")))}
     [:strong label] (when-let [text (confidence-text confidence)] [:span text])]))

(defn sections-lane [store]
  (when-let [{:keys [scale origin window]} (geometry store)]
    (let [{:keys [items match]} (part store :sections)
          {causal true reference false} (group-by #(= "causal" (wire (:source %))) items)
          status (some-> (:status match) wire)]
      [:div.timeline-lane-body.timeline-sections
       [:div.timeline-past {:style {:width (px (:centre scale))}}
        (into [layer store {:scale scale :origin origin}]
              (for [section causal] ^{:key (:key section)} [section-block scale origin window section]))]
       [:div.timeline-future {:style {:left (px (:centre scale))}}
        (into [layer store {:scale scale :origin origin :shift (:centre scale)}]
              (for [section reference] ^{:key (:key section)} [section-block scale origin window section]))]
       (when match
         [:span.timeline-match {:data-status status}
          (if (= "locked" status) "Matched recording" (str "No match" (when-let [reason (:reason match)] (str " · " (wire reason)))))])
       (when (and (empty? items) (nil? match)) [:p.timeline-empty [:span "No section analysis"]])])))

(defn grid-lane [store]
  (when-let [{:keys [scale origin]} (geometry store)]
    (let [marks (model/grid-marks (:lines (part store :grid)) scale (part store :meter))]
      [:div.timeline-lane-body.timeline-grid {:aria-hidden true}
       (into [layer store {:scale scale :origin origin}]
             (for [{:keys [beat kind bar phrase label? phrase-label?]} marks]
               ^{:key (str (wire kind) beat)}
               [:div.timeline-tick {:data-kind (wire kind) :style {:left (px (model/x scale origin beat))}}
                (when label? [:span bar])
                (when phrase-label? [:small (str "phrase " phrase)])]))])))

(defn- guides
  "Bar and phrase lines behind every lane, from the same grid as the ruler."
  [store]
  (when-let [{:keys [scale origin]} (geometry store)]
    (let [marks (model/grid-marks (:lines (part store :grid)) scale (part store :meter))]
      [:div.timeline-guides {:aria-hidden true}
       (into [layer store {:scale scale :origin origin}]
             (for [{:keys [beat kind]} marks
                   :when (not= :beat kind)]
               ^{:key (str (wire kind) beat)}
               [:i {:data-kind (wire kind) :style {:left (px (model/x scale origin beat))}}]))])))

(defn- lane [store collapsed id title body]
  (let [closed? (contains? collapsed id)]
    [:div.timeline-lane {:data-lane (name id) :class (when closed? "collapsed")}
     [:button.timeline-lane-toggle
      {:type "button" :aria-expanded (not closed?) :aria-label (str (if closed? "Show " "Hide ") (str/lower-case title) " lane")
       :on-click #(set-ui! :collapsed ((if closed? disj conj) collapsed id))}
      [:span title] [:i {:aria-hidden true} (if closed? "▸" "▾")]]
     (when-not closed? body)]))

;; Meters ----------------------------------------------------------------------------------

(defn- percent [value] (str (js/Math.round (* 100 value)) "%"))

(defn- meter-text [{:keys [available? value dbfs relative breakdown? used-watts limit-watts]}]
  (cond
    (not available?) "No reading"
    (number? dbfs) (str (percent value) ", " dbfs " dBFS")
    (number? relative) (str relative " × recent level" (when breakdown? ", breakdown"))
    (number? limit-watts) (str (percent value) ", " used-watts " of " limit-watts " W")
    :else (percent value)))

(defn- meter [{:keys [id label available? value mean target peak class breakdown?] :as reading}]
  [:div.timeline-meter {:role "meter" :aria-label label :aria-valuemin 0 :aria-valuemax 1
                        :aria-valuenow (if available? value 0) :aria-valuetext (meter-text reading)
                        :data-meter (wire id) :data-class (some-> class wire) :title (str label ": " (meter-text reading))
                        :class [(when-not available? "unavailable") (when breakdown? "breakdown")]}
   [:div.timeline-meter-track
    [:i.timeline-meter-fill {:style {:transform (str "scaleY(" (if available? value 0) ")")}}]
    (when (and available? (number? peak)) [:i.timeline-meter-mark.peak {:style {:bottom (percent peak)}}])
    (when (and available? (number? mean)) [:i.timeline-meter-mark.mean {:style {:bottom (percent mean)}}])
    (when (number? target) [:i.timeline-meter-mark.target {:style {:bottom (percent target)}}])]
   [:output (if available? (percent value) "—")]
   [:span label]])

(defn feel-slot
  "The active track-feel personality (#647), drawn from whatever the projection
  supplies: an icon, a name and a palette. Empty until one is published."
  [{:keys [label name icon-url icon-svg palette] :as feel}]
  (let [text (or label name (some-> (:id feel) wire))
        source (or icon-url (when (string? icon-svg)
                              (str "data:image/svg+xml;charset=utf-8," (js/encodeURIComponent icon-svg))))]
    [:div.timeline-feel {:data-filled (boolean feel) :aria-label (if feel (str "Track feel: " text) "Track feel: none")}
     (if feel
       [:<>
        (if source [:img {:src source :alt "" :width 40 :height 40}] [:span.timeline-feel-mark {:aria-hidden true}])
        [:span text]
        (when (seq palette)
          [:span.timeline-feel-palette {:aria-hidden true}
           (for [[index colour] (map-indexed vector (take 6 palette))
                 :when (string? colour)]
             ^{:key index} [:i {:style {:background colour}}])])]
       [:span.muted "Feel"])]))

(defn meters-panel [store]
  [:aside.timeline-meters {:aria-label "Energy and light meters"}
   [feel-slot (part store :feel)]
   (into [:div.timeline-meter-row]
         (for [reading (part store :meters)] ^{:key (wire (:id reading))} [meter reading]))])

;; Details and toolbar -----------------------------------------------------------------------

(defn- selected-item [store selected]
  (when selected
    (when-let [{:keys [scale origin]} (geometry store)]
      (model/selected-item
       (concat (map #(model/event-box scale origin %) (part store :events))
               (keep #(model/ramp-box scale origin %) (part store :ramps)))
       selected))))

(defn detail-panel [item connected?]
  (let [action (model/action-label item)]
    [:section.timeline-detail {:aria-label "Selected event" :data-event-id (:event-id item)
                               :data-category (wire (:category item)) :data-state (wire (:state item))}
     [:header
      [:span.timeline-chip [icon (:category item)]]
      [:strong (:title item)]
      [:span.timeline-state (model/state-label (:state item))]]
     [:dl (for [[term text] (model/details item)] ^{:key term} [:div [:dt term] [:dd text]])]
     [:div.timeline-detail-actions
      (when action
        [:button.button.timeline-cancel
         {:type "button" :disabled (not connected?)
          :aria-label (str action " " (:title item))
          ;; The same validated owner command as (show/cancel-events! runtime {:event-ids [...]}).
          :on-click #(rf/dispatch [:studio/command "schedule/cancel" {:event-ids [(:event-id item)]}])}
         action])
      [:button.text-button {:data-icon "x" :type "button" :on-click #(set-ui! :selected nil)} "Close"]]]))

(defn- readout [store]
  (let [{:keys [bar beat bpm playing?]} (part store :clock)]
    [:span.timeline-readout.muted.small
     (if (number? bar)
       (str "bar " bar " · beat " beat (when (number? bpm) (str " · " (.toFixed bpm 1) " BPM"))
            (when (false? playing?) " · stopped"))
       "Waiting for the show")]))

(defn status-line
  "The timeline's loading, unavailable or behind-sampling status, if any."
  [store]
  (let [status @(:status store)
        [text compact] (case status
                         :error ["The timeline is unavailable for this show." "Unavailable"]
                         :loading (if (part store :window)
                                    ["Waiting for the current timeline. Showing the previous sample." "Earlier sample"]
                                    ["Waiting for the timeline…" "Waiting for sample…"])
                         :stale [@(:stale store) (if (part store :window) "Earlier sample" "Waiting for sample…")]
                         nil)]
    (when text
      [:span.timeline-status.muted {:role "status" :title text :data-stale (when (= :stale status) true)}
       [:span.timeline-status-full text]
       [:span.timeline-status-compact {:aria-hidden true} compact]])))

(defn- selected-window [store settings]
  (or (part store :request) (window-request settings)))

(defn- zoom-ready? [store]
  (and (= :ready @(:status store)) @(rf/subscribe [::stream-ready?])))

(defn zoom-availability
  "Keep the native gesture owner informed even when resync completes before React renders."
  [store]
  ;; Read both atoms directly. A subscription may batch the lost and restored
  ;; stream states into one update and keep an old gesture alive.
  (let [available? (ratom/make-reaction
                     #(and (= :ready @(:status store)) (stream-ready? @rf-db/app-db))
                     :auto-run true)]
    @available?
    available?))

(defn- zoom! [store steps]
  (when (zoom-ready? store)
    (rf/dispatch [:studio/command "timeline/zoom" {:steps steps}])))

(defn- toolbar [store {:keys [open?] :as settings}]
  [:div.panel-top.timeline-top
   [:div.timeline-heading
    [:div.timeline-title [:span.section-label "TIMELINE"] (when open? [readout store])]
    (when open? [status-line store])]
   [:div.timeline-tools
    (when open?
      (let [request (selected-window store settings)
            window-label (model/window-label request)
            ready? (zoom-ready? store)
            meter (part store :meter)
            closer? (and ready? (some? (model/zoom request meter :in)))
            wider? (and ready? (some? (model/zoom request meter :out)))]
        [:<>
         [:button.icon-button {:data-icon "plus" :type "button" :aria-label "Zoom in: show fewer bars" :title "Show fewer bars"
                               :aria-disabled (not closer?) :on-click #(when closer? (zoom! store 1))}]
         [:span.timeline-zoom {:aria-hidden true} (str "±" window-label)]
         [:output.sr-only {:aria-label "Visible window"} (str window-label " on each side of the playhead")]
         [:button.icon-button {:data-icon "minus" :type "button" :aria-label "Zoom out: show more bars" :title "Show more bars"
                               :aria-disabled (not wider?) :on-click #(when wider? (zoom! store -1))}]]))
    [:button.text-button {:data-icon (if open? "eye-off" "eye") :type "button" :aria-expanded open? :on-click #(set-ui! :open? (not open?))}
     (if open? "Hide" "Show")]]])

(defn- observe-width
  "Track the lane viewport's width in the store. Returns the ref callback."
  [store]
  (let [observer (volatile! nil)]
    (fn [el]
      (when-let [old @observer] (.disconnect old) (vreset! observer nil))
      (when el
        (reset! (:width store) (.-clientWidth el))
        (when (exists? js/ResizeObserver)
          (let [watch (js/ResizeObserver. (fn [_] (reset! (:width store) (.-clientWidth el))))]
            (.observe watch el)
            (vreset! observer watch)))))))

(defn- selection [store selected]
  (when-let [item (selected-item store selected)]
    [detail-panel item (and (= :ready @(:status store)) @(rf/subscribe [::stream-ready?]))]))

(defn projection-status
  "A cached result is current only while the show stream is synchronized."
  [stream-ready? result]
  (cond (or (not stream-ready?) (nil? result)) :loading
        (socket/behind? result) :stale
        (:error result) :error
        :else :ready))

(defn- track-window! [store]
  ;; Each visible client follows the same committed operator window. Keep
  ;; this lease stable when another controller changes magnification.
  (r/track!
   (fn []
     (let [result @(rf/subscribe [:studio/remote-result [query-id {:follow? true}] :fresh])
           status (projection-status @(rf/subscribe [::stream-ready?]) result)
           note (socket/stale-note "The timeline" result)]
       (when (not= note @(:stale store)) (reset! (:stale store) note))
       (when (not= status @(:status store)) (reset! (:status store) status))
       (install! store (:value result) (.now js/performance))))))

(defn- live-feed [store]
  (r/with-let [feed (track-window! store)
               _ (start-loop! store)]
    nil
    (finally
      (stop-loop! store)
      (r/dispose! feed)
      (reset! (:status store) :loading))))

(defn- client-rect [el]
  (let [r (.getBoundingClientRect el)]
    {:left (.-left r) :top (.-top r) :right (.-right r) :bottom (.-bottom r)}))

(defn drop-zone
  "The lanes as a drop target for timeline-drop: their client rect, and the
  snapped beat under a client x at this instant."
  [store lanes]
  {:rect #(client-rect lanes)
   :playhead #(playhead-now store)
   ;; The client x where a beat is drawn now, for a dragged event's grab offset.
   :x-of (fn [beat]
           (when-let [{:keys [scale]} (geometry store)]
             (when-let [view (.querySelector lanes ".timeline-viewport")]
               (let [[now] (playhead-now store)]
                 (when (number? now)
                   (+ (.-left (.getBoundingClientRect view)) (:centre scale) (* (:ppb scale) (- beat now))))))))
   :resolve (fn [client-x]
              (when-let [{:keys [scale]} (geometry store)]
                (when-let [view (.querySelector lanes ".timeline-viewport")]
                  (let [[beat bpm] (playhead-now store)]
                    (drop/target scale beat (part store :meter) bpm
                                 (- client-x (.-left (.getBoundingClientRect view))))))))})

(defn- lanes-ref
  "Ref for the lanes: pinch zoom, and registration as the drop zone."
  [store zoom-ref]
  (let [registered (volatile! nil)]
    (fn [el]
      (zoom-ref el)
      (when-let [old @registered] (drop/unregister-zone! old) (vreset! registered nil))
      (when el
        (let [zone (drop-zone store el)]
          (drop/register-zone! zone)
          (vreset! registered zone))))))

(defn- body [store in-view?]
  (r/with-let [viewport (observe-width store)
               zoom-available? (zoom-availability store)
               zoom-ref (pinch/listener-ref zoom-available? #(zoom! store %))
               lanes (lanes-ref store zoom-ref)
               select! (fn [item] (rf/dispatch-sync [::select (when item (model/selection-id item))]))]
    (let [{:keys [collapsed selected] :as settings} @(rf/subscribe [::settings])]
      [:<>
       [:div.timeline-body
        [:div.timeline-lanes {:ref lanes :class (when @(r/track drop/active?) "dragging") :role "group" :aria-label (str "Timeline, " (model/window-label (selected-window store settings)) " either side of now")}
         [:div.timeline-viewport {:ref viewport} [guides store]]
         [lane store collapsed :events "Events" [events-lane store selected select!]]
         [lane store collapsed :audio "Audio" [audio-lane store]]
         [lane store collapsed :sections "Sections" [sections-lane store]]
         [lane store collapsed :grid "Grid" [grid-lane store]]
         [:div.timeline-now-layer {:aria-hidden true} [:div.timeline-now [:span "NOW"]]]]
        [meters-panel store]]
       [selection store selected]
       (when in-view? [live-feed store])])
    (finally
      (lanes nil)
      (r/dispose! zoom-available?))))

(defn panel
  "The timeline panel. Hidden, or on another view, it holds no lease and runs
  no frame loop."
  []
  (r/with-let [store (new-store)]
    (let [{:keys [open?] :as settings} @(rf/subscribe [::settings])
          visible? @(rf/subscribe [::visible?])]
      [:section#timeline-panel.timeline-panel.panel {:aria-label "Musical timeline" :data-open (boolean open?)}
       [visibility/watch-visibility
        (fn [in-view?]
          [:<>
           [toolbar store settings]
           (when (and open? visible?) [body store in-view?])
           (when (and open? visible?) [drop/overlay])])]])))

(ns tolglow.studio.ui.dropdown
  "Our own list for every single-choice `<select>` (docs/style-guide.md
  section 11, `dropdown.css`, #1538).

  The `<select>` stays in the page: it is the control you see, the value the
  app reads, what a `<label>` points at and what browser checks drive with
  `selectOption`. `install!` only replaces the browser's menu: it cancels the
  press or key that would open it and shows a flush glass list under the
  control instead. Choosing an option sets the select and fires the same
  `input` and `change` events the browser would, so no view knows the
  difference.

  Keyboard follows the ARIA select-only combobox: arrows, Home, End, Page
  keys and typing move the highlight, Enter or Space choose, Escape cancels,
  Tab chooses and moves on. Focus never leaves the select.

  Experiment (Joen, 2026-12-08): on a mouse the list also opens when the
  pointer rests on a control and closes when it leaves control and list.
  Choosing still takes a click, and a hover-opened list ignores clicks for a
  moment after it appears, so a click already on its way to whatever the
  list now covers changes nothing. `hover?`/`set-hover!` hold the stored
  switch.

  Left to the browser: `multiple` and `size` selects, and any select or
  ancestor marked `data-native`.

  This is a DOM enhancer rather than a component on purpose: it holds no
  application state (the select and re-frame stay the owner), and its
  listeners live as long as the document they are installed on."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]))

;; ---------------------------------------------------------------------------
;; Pure parts (tested in Node)

(defn step
  "The position of the next choosable item `delta` steps from `from` in
  `items`, skipping group labels and disabled options and stopping at the
  ends. `from` nil starts before the first (or after the last) item."
  [items from delta]
  (let [n (count items)
        ok? #(let [item (nth items % nil)] (and item (= :option (:kind item)) (not (:disabled? item))))
        dir (if (neg? delta) -1 1)
        start (or from (if (pos? dir) -1 n))]
    (loop [at start left (js/Math.abs delta) best (when (and from (ok? from)) from)]
      (let [next (+ at dir)]
        (cond (or (zero? left) (neg? next) (<= n next)) best
              (ok? next) (recur next (dec left) next)
              :else (recur next left best))))))

(defn edge
  "The first (`:first`) or last choosable position in `items`."
  [items which]
  (if (= :first which) (step items nil 1) (step items nil -1)))

(defn typeahead
  "The position typing `buffer` moves to from `from`: the next choosable
  option whose label starts with it, wrapping round. One repeated letter
  cycles through the options that start with that letter."
  [items from buffer]
  (let [text (str/lower-case buffer)
        cycle? (and (seq text) (apply = (seq text)))
        prefix (if cycle? (subs text 0 1) text)
        n (count items)
        start (if (and from (or cycle? (= 1 (count text)))) (inc from) (or from 0))]
    (when (seq prefix)
      (some (fn [offset]
              (let [at (mod (+ start offset) n) item (nth items at)]
                (when (and (= :option (:kind item)) (not (:disabled? item))
                           (str/starts-with? (str/lower-case (str/triml (:label item))) prefix))
                  at)))
            (range n)))))

(defn placement
  "Where the list goes. `control` is the select's box and `view` the
  viewport, both in px; `natural` the list's own height and `width` its own
  width. Below the control when it fits or when there is more room there,
  else above; never taller than the room, never past the right edge."
  [{:keys [top bottom left]} {:keys [vw vh]} {:keys [natural width margin]}]
  (let [below (- vh bottom margin)
        above (- top margin)
        side (if (or (<= natural below) (<= above below)) :below :above)
        room (max 0 (if (= :below side) below above))]
    {:side side
     :max-height (min natural room)
     :left (max margin (min left (- vw width margin)))
     :top (when (= :below side) bottom)
     :bottom (when (= :above side) (- vh top))}))

;; ---------------------------------------------------------------------------
;; The stored switch for the hover experiment

(def ^:private hover-key "tolglow.dropdown-hover")

(defn hover?
  "Whether lists open on hover. On unless switched off."
  []
  (not= "off" (try (.getItem js/localStorage hover-key) (catch :default _ nil))))

(defn set-hover! [on?]
  (try (.setItem js/localStorage hover-key (if on? "on" "off")) (catch :default _ nil))
  on?)

(rf/reg-fx :dropdown/store-hover set-hover!)

(rf/reg-cofx :dropdown/hover (fn [cofx _] (assoc cofx :dropdown/hover (hover?))))

;; The :studio/dropdown-hover action: flip the switch and say which way.
(rf/reg-event-fx :dropdown/toggle-hover
  [(rf/inject-cofx :dropdown/hover)]
  (fn [{on? :dropdown/hover} _]
    {:dropdown/store-hover (not on?)
     :dispatch [:studio/toast (if on? "Dropdowns open on click only." "Dropdowns open on hover.")]}))

;; ---------------------------------------------------------------------------
;; DOM

;; Hover: the pointer has to rest this long, still, on a control.
(def ^:private hover-open-ms 200)

(def ^:private hover-close-ms 260)

;; A hover-opened list takes no click until it has been up this long: a
;; click planned before the list appeared was meant for what it covers.
(def ^:private hover-arm-ms 350)

(def ^:private typeahead-ms 700)

(def ^:private margin-px 8)

;; A list is never taller than this share of the window.
(def ^:private max-share 0.6)

(def ^:private tap-slop-px 10)

;; One list is open at a time:
;; {:select :list :items :active :via :opened :observer :frame :seen :chosen}
(defonce ^:private open-list (atom nil))

(defonce ^:private timers (atom {}))

(defonce ^:private typed (atom {:text "" :at 0}))

(defonce ^:private last-pointer (atom "mouse"))

;; Where the pointer was when a click closed a list. Until it moves from
;; there, hover opens nothing: the browser reports the control that is now
;; under a pointer that has not moved, and that is not someone resting on it.
(defonce ^:private parked (atom nil))

;; A press that opened a list and has not been released yet.
(defonce ^:private pressing (atom nil))

(defonce ^:private touch-start (atom nil))

(defonce ^:private next-id (atom 0))

(defn- enhanceable? [^js el]
  (and el (= "SELECT" (.-tagName el)) (not (.-multiple el)) (<= (.-size el) 1)
       (not (.closest el "[data-native]"))))

(defn- usable?
  "Not disabled, by itself or by a `<fieldset disabled>` around it."
  [^js select]
  (not (.matches select ":disabled")))

(defn- select-of
  "The select an event started on, if it is one of ours."
  [^js event]
  (let [^js target (.-target event)
        ^js el (when (and target (.-closest target)) (.closest target "select"))]
    (when (enhanceable? el) el)))

(defn- read-items
  "The select's options and group labels, in order."
  [^js select]
  (let [out (volatile! [])]
    (doseq [^js node (array-seq (.-children select))]
      (case (.-tagName node)
        "OPTION" (when-not (.-hidden node)
                   (vswap! out conj {:kind :option :label (.-label node) :index (.-index node) :disabled? (.-disabled node)}))
        "OPTGROUP" (do (vswap! out conj {:kind :group :label (.-label node)})
                       (doseq [^js option (array-seq (.-children node))]
                         (when (and (= "OPTION" (.-tagName option)) (not (.-hidden option)))
                           (vswap! out conj {:kind :option :label (.-label option) :index (.-index option) :grouped? true
                                             :disabled? (or (.-disabled option) (.-disabled node))}))))
        nil))
    @out))

(defn- label-text
  "What the select is called: its aria-label, else its label's own text
  (a wrapping label's text also holds every option, so skip the select)."
  [^js select]
  (or (not-empty (.getAttribute select "aria-label"))
      (when-let [^js label (some-> (.-labels select) (aget 0))]
        (not-empty (str/trim (str/join " " (for [^js node (array-seq (.-childNodes label))
                                                  :when (not (or (= node select) (and (.-contains node) (.contains node select))))]
                                              (str/trim (.-textContent node)))))))))

(defn- clear-timer! [k]
  (when-let [t (get @timers k)] (js/clearTimeout t) (swap! timers dissoc k)))

(defn- set-timer! [k ms f]
  (clear-timer! k)
  (swap! timers assoc k (js/setTimeout (fn [] (swap! timers dissoc k) (f)) ms)))

(defn- option-node [^js list at]
  (.querySelector list (str "[data-at=\"" at "\"]")))

(defn- highlight! [at scroll?]
  (when-let [{:keys [^js list ^js select active]} @open-list]
    (when-let [^js old (and (some? active) (option-node list active))] (.removeAttribute old "data-active"))
    (swap! open-list assoc :active at)
    (if-let [^js node (and (some? at) (option-node list at))]
      (do (.setAttribute node "data-active" "")
          (.setAttribute select "aria-activedescendant" (.-id node))
          (when scroll? (.scrollIntoView node #js {:block "nearest"})))
      (.removeAttribute select "aria-activedescendant"))))

(defn- place! []
  (when-let [{:keys [^js list ^js select]} @open-list]
    (let [^js win (.-defaultView (.-ownerDocument select))
          rect (.getBoundingClientRect select)
          style (.-style list)
          vh (.-innerHeight win)]
      (set! (.-maxHeight style) "none")
      (set! (.-minWidth style) (str (.-width rect) "px"))
      (let [{:keys [side max-height left top bottom]}
            (placement {:top (.-top rect) :bottom (.-bottom rect) :left (.-left rect)}
                       {:vw (.-innerWidth win) :vh vh}
                       {:natural (min (.-offsetHeight list) (* max-share vh)) :width (.-offsetWidth list) :margin margin-px})]
        (.setAttribute list "data-side" (name side))
        (.setAttribute select "data-dropdown-open" (name side))
        (set! (.-maxHeight style) (str max-height "px"))
        (set! (.-left style) (str left "px"))
        (set! (.-top style) (if top (str top "px") "auto"))
        (set! (.-bottom style) (if bottom (str bottom "px") "auto"))))))

(defn- render! []
  (when-let [{:keys [^js list ^js select items]} @open-list]
    (let [doc (.-ownerDocument select) chosen (.-selectedIndex select) base (.-id list)
          el (fn [class text]
               (let [^js node (.createElement doc "div")]
                 (set! (.-className node) class)
                 (when text (set! (.-textContent node) (if (str/blank? text) "\u00a0" text)))
                 node))
          parent (volatile! list)]
      (set! (.-textContent list) "")
      (swap! open-list assoc :chosen chosen)
      (doseq [[at {:keys [kind label index disabled? grouped?]}] (map-indexed vector items)]
        (if (= :group kind)
          ;; A group is announced by its label; the visible label is for the eye.
          (let [^js group (el "dropdown__group" nil)
                ^js title (el "dropdown__group-label" label)]
            (.setAttribute group "role" "group")
            (.setAttribute group "aria-label" label)
            (.setAttribute title "aria-hidden" "true")
            (.appendChild group title)
            (.appendChild list group)
            (vreset! parent group))
          (let [^js node (el (str "dropdown__option" (when grouped? " dropdown__option--grouped")) nil)]
            (when-not grouped? (vreset! parent list))
            ;; The text sits in its own box so a long label ends in an ellipsis.
            (.appendChild node (el "dropdown__label" label))
            (set! (.-id node) (str base "-" at))
            (.setAttribute node "role" "option")
            (.setAttribute node "data-at" at)
            (.setAttribute node "aria-selected" (str (= index chosen)))
            (when disabled? (.setAttribute node "aria-disabled" "true"))
            (.appendChild @parent node)))))))

(defn close!
  "Close the open list, if any. Nothing is chosen."
  []
  (clear-timer! :open)
  (clear-timer! :close)
  (when-let [{:keys [^js list ^js select ^js observer frame]} @open-list]
    (reset! open-list nil)
    (when frame (.cancelAnimationFrame (.-defaultView (.-ownerDocument select)) frame))
    (some-> observer .disconnect)
    (.removeAttribute select "data-dropdown-open")
    (.removeAttribute select "aria-activedescendant")
    (.removeAttribute select "aria-controls")
    (.remove list)))

(defn- chosen-position [items ^js select]
  (let [index (.-selectedIndex select)]
    (first (keep-indexed (fn [at item] (when (and (= :option (:kind item)) (= index (:index item))) at)) items))))

(defn- refresh!
  "The select's options or value changed under an open list: draw them again."
  []
  (when-let [{:keys [^js select active]} @open-list]
    (let [items (read-items select)]
      (swap! open-list assoc :items items)
      (render!)
      (highlight! (if (and active (< active (count items)) (= :option (:kind (nth items active)))) active (chosen-position items select)) false)
      (place!))))

(defn- follow!
  "While a list is open, keep it on its control: each frame, close it when
  the control has left the page or the viewport or was disabled, draw it
  again when the app changed the value, and place it again when the control
  has moved (scrolling, a layout change, a resized window)."
  []
  (when-let [{:keys [^js select seen chosen]} @open-list]
    (let [^js win (.-defaultView (.-ownerDocument select))
          rect (.getBoundingClientRect select)
          box [(.-top rect) (.-left rect) (.-width rect) (.-height rect) (.-innerWidth win) (.-innerHeight win)]]
      (if (or (not (.-isConnected select)) (not (usable? select)) (zero? (.-width rect))
              (< (.-bottom rect) 0) (< (.-innerHeight win) (.-top rect)))
        (close!)
        (do (cond (not= chosen (.-selectedIndex select)) (refresh!)
                  (and seen (not= seen box)) (place!))
            (swap! open-list assoc :seen box :frame (.requestAnimationFrame win follow!)))))))

(defn- host-of
  "Where the list goes in the page. A modal dialog makes everything outside
  it inert, and an auto popover closes on a press outside it, so the list
  lives inside whichever of those its select is in."
  [^js select]
  (or (.closest select "dialog[open]")
      (try (.closest select "[popover]:popover-open") (catch :default _ nil))
      (.-body (.-ownerDocument select))))

(defn open!
  "Open our list for `select`. `via` is how: `:press`, `:key` or `:hover`."
  [^js select via]
  (let [items (when (and (enhanceable? select) (usable? select)) (read-items select))]
    ;; Nothing to choose: nothing to open.
    (when (edge items :first)
      (close!)
      (let [doc (.-ownerDocument select)
            ^js win (.-defaultView doc)
            ^js list (.createElement doc "div")]
        (set! (.-id list) (str "dropdown-" (swap! next-id inc)))
        ;; The glass surface without its refraction map: lists open often
        ;; (every hover), and the map costs a few milliseconds each time.
        (set! (.-className list) "dropdown glass glass--solid")
        (.setAttribute list "role" "listbox")
        (.setAttribute list "data-via" (name via))
        ;; Options are set in the control's text size (dropdown.css keeps a floor).
        (.setProperty (.-style list) "--dropdown-font" (.-fontSize (.getComputedStyle win select)))
        (when-let [label (label-text select)] (.setAttribute list "aria-label" label))
        (.appendChild (host-of select) list)
        (when (fn? (.-showPopover list))
          (.setAttribute list "popover" "manual")
          ;; A popover that could not be shown stays hidden; fall back to a
          ;; plain fixed box.
          (try (.showPopover list) (catch :default _ (.removeAttribute list "popover"))))
        (.setAttribute select "aria-controls" (.-id list))
        (let [observer (when-let [Observer (.-MutationObserver win)]
                         (doto (new Observer (fn [_] (refresh!)))
                           (.observe select #js {:childList true :subtree true :characterData true :attributes true
                                                 :attributeFilter #js ["disabled" "label" "hidden"]})))]
          (reset! open-list {:select select :list list :items items :active nil :via via
                             :opened (js/Date.now) :observer observer}))
        (render!)
        (place!)
        (highlight! (or (chosen-position items select) (edge items :first)) true)
        (follow!)))))

(defn- choose!
  "Set the select to the highlighted option and tell the app, as the
  browser would."
  [at]
  (when-let [{:keys [^js select items]} @open-list]
    (let [{:keys [kind index disabled?]} (nth items at nil)]
      (when (and (= :option kind) (not disabled?) (usable? select))
        (close!)
        (when (not= index (.-selectedIndex select))
          (set! (.-selectedIndex select) index)
          (.dispatchEvent select (js/Event. "input" #js {:bubbles true}))
          (.dispatchEvent select (js/Event. "change" #js {:bubbles true})))))))

(defn- in-list? [^js node]
  (when-let [{:keys [^js list]} @open-list]
    (and node (.contains list node))))

(defn- option-at
  "The position of the choosable option an event is on."
  [^js event]
  (when (in-list? (.-target event))
    (when-let [^js node (.closest (.-target event) "[data-at]")]
      (when-not (.hasAttribute node "aria-disabled")
        (js/parseInt (.getAttribute node "data-at") 10)))))

(defn- armed?
  "Whether the open list takes a click yet (see `hover-arm-ms`)."
  []
  (let [{:keys [via opened]} @open-list]
    (or (not= :hover via) (<= hover-arm-ms (- (js/Date.now) opened)))))

(defn- pin!
  "A press on the control keeps a hover-opened list until it is dismissed."
  []
  (swap! open-list assoc :via :press)
  (.setAttribute (:list @open-list) "data-via" "press"))

(defn- press!
  "A press or tap on `select`: open its list, pin a hover-opened one, or
  close the one that is open."
  [^js select]
  (clear-timer! :open)
  (let [{current :select via :via} @open-list]
    (cond (and (= current select) (= :hover via)) (pin!)
          (= current select) (close!)
          :else (open! select :press))))

(defn- on-pointerdown [^js event]
  (reset! last-pointer (or (.-pointerType event) "mouse"))
  ;; A press anywhere else closes the list. Touches that never become a
  ;; mousedown (a fader, a scroll) count too.
  (when (and @open-list (not (in-list? (.-target event))) (not= (:select @open-list) (select-of event)))
    (close!)))

(defn- on-mousedown [^js event]
  (cond
    ;; Keep focus on the select; the click that follows chooses.
    (in-list? (.-target event)) (.preventDefault event)

    (zero? (.-button event))
    (when-let [^js select (select-of event)]
      ;; This is what stops the browser's own menu.
      (.preventDefault event)
      (when (usable? select)
        (press! select)
        (reset! pressing select)
        ;; Only a mouse focuses the control: on a phone or with a pen,
        ;; focusing a select can raise the system picker.
        (when (= "mouse" @last-pointer) (.focus select))))))

(defn- on-mouseup [^js event]
  ;; Press on the control, drag onto an option, release: chooses, as a
  ;; native menu does.
  (let [^js select @pressing]
    (reset! pressing nil)
    (when (and select (= select (:select @open-list)))
      (when-let [at (option-at event)]
        (reset! parked [(.-clientX event) (.-clientY event)])
        (choose! at)))))

(defn- on-touchstart [^js event]
  (let [^js touch (aget (.-touches event) 0)]
    (reset! touch-start (when-let [select (and touch (= 1 (.-length (.-touches event))) (select-of event))]
                          {:select select :x (.-clientX touch) :y (.-clientY touch)}))))

(defn- on-touchend [^js event]
  ;; A tap on a select: cancel it, so no mouse events and no focus follow
  ;; (that is what would raise a phone's own picker), and open ours.
  (when-let [{:keys [^js select x y]} @touch-start]
    (reset! touch-start nil)
    (let [^js touch (aget (.-changedTouches event) 0)]
      (when (and touch (= select (select-of event))
                 (< (js/Math.abs (- (.-clientX touch) x)) tap-slop-px)
                 (< (js/Math.abs (- (.-clientY touch) y)) tap-slop-px))
        (when (.-cancelable event) (.preventDefault event))
        (when (usable? select) (press! select))))))

(defn- on-click [^js event]
  (when (in-list? (.-target event))
    (reset! parked [(.-clientX event) (.-clientY event)])
    (if (armed?)
      (when-let [at (option-at event)] (choose! at))
      ;; Too soon after a hover opened it: this click was on its way to
      ;; whatever the list covers. Choose nothing and get out of the way.
      (close!))))

(defn- printable? [^js event]
  (and (= 1 (count (.-key event))) (not (.-ctrlKey event)) (not (.-metaKey event)) (not (.-altKey event))))

(defn- on-keydown [^js event]
  (let [key (.-key event)
        {current :select :keys [items active]} @open-list
        ^js select (select-of event)
        command? (or (.-ctrlKey event) (.-metaKey event))
        handled! #(do (.preventDefault event) (.stopPropagation event))]
    (cond
      (and current (= current select) (not command?))
      (case key
        "ArrowDown" (do (handled!) (highlight! (step items active 1) true))
        "ArrowUp" (do (handled!) (highlight! (step items active -1) true))
        "Home" (do (handled!) (highlight! (edge items :first) true))
        "End" (do (handled!) (highlight! (edge items :last) true))
        "PageDown" (do (handled!) (highlight! (step items active 10) true))
        "PageUp" (do (handled!) (highlight! (step items active -10) true))
        "Enter" (do (handled!) (if (some? active) (choose! active) (close!)))
        "Escape" (do (handled!) (close!))
        "Tab" (when (some? active) (choose! active))
        (when (printable? event)
          (handled!)
          (let [now (js/Date.now)
                typing (when (< (- now (:at @typed)) typeahead-ms) (:text @typed))
                text (str typing key)]
            ;; Space chooses, unless it is a space inside what is being typed.
            (if (and (= " " key) (str/blank? typing))
              (if (some? active) (choose! active) (close!))
              (do (reset! typed {:text text :at now})
                  (when-let [at (typeahead items active text)] (highlight! at true)))))))

      ;; Ctrl and Cmd chords are someone else's shortcuts.
      (and select (usable? select) (not command?)
           (contains? #{"ArrowDown" "ArrowUp" "Enter" " " "F4"} key))
      (do (handled!) (reset! typed {:text "" :at 0}) (open! select :key))

      (and current (= "Escape" key))
      (do (handled!) (close!)))))

(defn- hover-target
  "The select a resting mouse may open: ours, usable, hover switched on, and
  not inside a row that is only peeking. A peek is itself held open by the
  pointer, so a list hanging from it would vanish as the pointer moved onto
  the list; a press there pins the row and opens the list as usual."
  [^js event]
  (when-let [^js select (select-of event)]
    (when (and (hover?) (usable? select) (not (.closest select ".row:not([data-open])"))) select)))

(defn- rest!
  "Start (or restart) the wait before `select` opens by hover."
  [^js select]
  (set-timer! :open hover-open-ms #(when (.matches select ":hover") (open! select :hover))))

(defn- moved?
  "False while the pointer still sits where a click just closed a list."
  [^js event]
  (if (= @parked [(.-clientX event) (.-clientY event)])
    false
    (do (reset! parked nil) true)))

(defn- on-pointerover [^js event]
  (when (and (= "mouse" (.-pointerType event)) (zero? (.-buttons event)) (moved? event))
    (let [{current :select via :via} @open-list
          ^js select (select-of event)]
      (cond
        ;; On the list: stay open, and the highlight follows the pointer.
        (in-list? (.-target event))
        (do (clear-timer! :close)
            (when-let [at (option-at event)] (highlight! at false)))

        (and select (= select current)) (clear-timer! :close)

        (or (nil? current) (= :hover via))
        (when-let [select (hover-target event)] (rest! select))))))

(defn- on-pointermove [^js event]
  ;; Resting means still: moving across a control keeps restarting the wait.
  (when (and (= "mouse" (.-pointerType event)) (zero? (.-buttons event)) (moved? event)
             (or (contains? @timers :open)
                 ;; The first move after a click parked the pointer on a control.
                 (nil? @open-list)))
    (when-let [select (hover-target event)] (rest! select))))

(defn- on-pointerout [^js event]
  (when (= "mouse" (.-pointerType event))
    (let [^js to (.-relatedTarget event)
          {current :select via :via} @open-list]
      (when (select-of event) (clear-timer! :open))
      (when (and current (= :hover via) (not (in-list? to)) (not= to current)
                 (or (in-list? (.-target event)) (= current (select-of event))))
        (set-timer! :close hover-close-ms close!)))))

(defn- on-focusout [^js event]
  (when-let [{current :select} @open-list]
    (when (and (= current (.-target event)) (not (in-list? (.-relatedTarget event))))
      (close!))))

(defn install!
  "Replace the browser's menu with our list for the selects of `doc` (the
  page's document by default; a pop-out window passes its own). Safe to call
  again. The listeners stay for the life of the document."
  ([] (install! js/document))
  ([^js doc]
   (when-not (aget doc "tolglowDropdown")
     (aset doc "tolglowDropdown" true)
     (let [^js win (.-defaultView doc)
           capture #js {:capture true}]
       (.addEventListener doc "pointerdown" on-pointerdown capture)
       (.addEventListener doc "mousedown" on-mousedown capture)
       (.addEventListener doc "mouseup" on-mouseup capture)
       (.addEventListener doc "touchstart" on-touchstart #js {:capture true :passive true})
       (.addEventListener doc "touchend" on-touchend #js {:capture true :passive false})
       (.addEventListener doc "click" on-click)
       (.addEventListener doc "keydown" on-keydown capture)
       (.addEventListener doc "pointerover" on-pointerover)
       (.addEventListener doc "pointermove" on-pointermove #js {:passive true})
       (.addEventListener doc "pointerout" on-pointerout)
       (.addEventListener doc "focusout" on-focusout)
       (.addEventListener win "blur" close!)))))

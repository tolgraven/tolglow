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

  Experiment (Joen, 2026-12-08): on a mouse the list also opens after a short
  hover and closes when the pointer leaves control and list. Choosing still
  takes a click. `hover?`/`set-hover!` hold the stored switch.

  Left to the browser: `multiple` and `size` selects, and any select or
  ancestor marked `data-native`."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [tolglow.studio.ui.glass :as glass]))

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

(def ^:private hover-open-ms 140)
(def ^:private hover-close-ms 260)
(def ^:private typeahead-ms 700)
(def ^:private margin-px 8)

;; One list is open at a time:
;; {:select :list :items :active :via :observer :detach :frame :seen}
(defonce ^:private open-list (atom nil))
(defonce ^:private timers (atom {}))
(defonce ^:private typed (atom {:text "" :at 0}))
(defonce ^:private last-pointer (atom "mouse"))
(defonce ^:private next-id (atom 0))

(defn- enhanceable? [^js el]
  (and el (= "SELECT" (.-tagName el)) (not (.-multiple el)) (<= (.-size el) 1)
       (not (.closest el "[data-native]"))))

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
          style (.-style list)]
      (set! (.-maxHeight style) "none")
      (set! (.-minWidth style) (str (.-width rect) "px"))
      (let [{:keys [side max-height left top bottom]}
            (placement {:top (.-top rect) :bottom (.-bottom rect) :left (.-left rect)}
                       {:vw (.-innerWidth win) :vh (.-innerHeight win)}
                       {:natural (.-offsetHeight list) :width (.-offsetWidth list) :margin margin-px})]
        (.setAttribute list "data-side" (name side))
        (.setAttribute select "data-dropdown-open" (name side))
        (set! (.-maxHeight style) (str max-height "px"))
        (set! (.-left style) (str left "px"))
        (set! (.-top style) (if top (str top "px") "auto"))
        (set! (.-bottom style) (if bottom (str bottom "px") "auto"))))))

(defn- render! []
  (when-let [{:keys [^js list ^js select items]} @open-list]
    (let [doc (.-ownerDocument select) chosen (.-selectedIndex select) base (.-id list)]
      (set! (.-textContent list) "")
      (doseq [[at {:keys [kind label index disabled? grouped?]}] (map-indexed vector items)]
        (let [^js node (.createElement doc "div")]
          (set! (.-textContent node) (if (str/blank? label) " " label))
          (if (= :group kind)
            (do (set! (.-className node) "dropdown__group") (.setAttribute node "role" "presentation"))
            (do (set! (.-className node) (str "dropdown__option" (when grouped? " dropdown__option--grouped")))
                (set! (.-id node) (str base "-" at))
                (.setAttribute node "role" "option")
                (.setAttribute node "data-at" at)
                (.setAttribute node "aria-selected" (str (= index chosen)))
                (when disabled? (.setAttribute node "aria-disabled" "true"))))
          (.appendChild list node))))))

(defn close!
  "Close the open list, if any. Nothing is chosen."
  []
  (clear-timer! :open)
  (clear-timer! :close)
  (when-let [{:keys [^js list ^js select ^js observer detach frame]} @open-list]
    (reset! open-list nil)
    (when frame (.cancelAnimationFrame (.-defaultView (.-ownerDocument select)) frame))
    (some-> observer .disconnect)
    (when detach (detach))
    (.removeAttribute select "data-dropdown-open")
    (.removeAttribute select "aria-activedescendant")
    (.removeAttribute select "aria-controls")
    (.setAttribute select "aria-expanded" "false")
    (.remove list)))

(defn- chosen-position [items ^js select]
  (let [index (.-selectedIndex select)]
    (first (keep-indexed (fn [at item] (when (and (= :option (:kind item)) (= index (:index item))) at)) items))))

(defn- refresh!
  "The select's options changed under an open list: draw them again."
  []
  (when-let [{:keys [^js select active]} @open-list]
    (let [items (read-items select)]
      (swap! open-list assoc :items items)
      (render!)
      (highlight! (if (and active (< active (count items)) (= :option (:kind (nth items active)))) active (chosen-position items select)) false)
      (place!))))

(defn- follow!
  "While a list is open, keep it on its control: each frame, close it when
  the control has left the page or the viewport, and place it again when
  the control has moved (scrolling, a layout change, a resized window)."
  []
  (when-let [{:keys [^js select seen]} @open-list]
    (let [^js win (.-defaultView (.-ownerDocument select))
          rect (.getBoundingClientRect select)
          box [(.-top rect) (.-left rect) (.-width rect) (.-height rect) (.-innerWidth win) (.-innerHeight win)]]
      (if (or (not (.-isConnected select)) (.-disabled select) (zero? (.-width rect))
              (< (.-bottom rect) 0) (< (.-innerHeight win) (.-top rect)))
        (close!)
        (do (when (and seen (not= seen box)) (place!))
            (swap! open-list assoc :seen box :frame (.requestAnimationFrame win follow!)))))))

(defn open!
  "Open our list for `select`. `via` is how: `:press`, `:key` or `:hover`."
  [^js select via]
  (when (and (enhanceable? select) (not (.-disabled select)))
    (close!)
    (let [doc (.-ownerDocument select)
          ^js win (.-defaultView doc)
          ^js list (.createElement doc "div")
          ;; A modal dialog makes the rest of the page inert, so the list
          ;; lives inside the dialog its select is in.
          ^js host (or (.closest select "dialog[open]") (.-body doc))
          items (read-items select)]
      (set! (.-id list) (str "dropdown-" (swap! next-id inc)))
      (set! (.-className list) "dropdown glass--solid")
      (.setAttribute list "role" "listbox")
      (.setAttribute list "data-via" (name via))
      ;; Options are set in the control's text size (dropdown.css keeps a floor).
      (.setProperty (.-style list) "--dropdown-font" (.-fontSize (.getComputedStyle win select)))
      (when-let [label (label-text select)] (.setAttribute list "aria-label" label))
      (.appendChild host list)
      (when (fn? (.-showPopover list))
        (.setAttribute list "popover" "manual")
        ;; A popover that could not be shown stays hidden; fall back to a
        ;; plain fixed box.
        (try (.showPopover list) (catch :default _ (.removeAttribute list "popover"))))
      (.setAttribute select "aria-expanded" "true")
      (.setAttribute select "aria-controls" (.-id list))
      (let [observer (when-let [Observer (.-MutationObserver win)]
                       (doto (new Observer (fn [_] (refresh!)))
                         (.observe select #js {:childList true :subtree true :characterData true :attributes true
                                               :attributeFilter #js ["disabled" "label" "hidden"]})))]
        (reset! open-list {:select select :list list :items items :active nil :via via
                           :observer observer :detach (glass/attach! list)}))
      (render!)
      (place!)
      (highlight! (or (chosen-position items select) (edge items :first)) true)
      (follow!))))

(defn- choose!
  "Set the select to the highlighted option and tell the app, as the
  browser would."
  [at]
  (when-let [{:keys [^js select items]} @open-list]
    (let [{:keys [kind index disabled?]} (nth items at nil)]
      (when (and (= :option kind) (not disabled?))
        (close!)
        (when (not= index (.-selectedIndex select))
          (set! (.-selectedIndex select) index)
          (.dispatchEvent select (js/Event. "input" #js {:bubbles true}))
          (.dispatchEvent select (js/Event. "change" #js {:bubbles true})))))))

(defn- in-list? [^js node]
  (when-let [{:keys [^js list]} @open-list]
    (and node (.contains list node))))

(defn- on-mousedown [^js event]
  (cond
    (in-list? (.-target event))
    ;; Keep focus on the select; the click that follows chooses.
    (.preventDefault event)

    :else
    (if-let [^js select (select-of event)]
      (when (zero? (.-button event))
        ;; This is what stops the browser's own menu.
        (.preventDefault event)
        (clear-timer! :open)
        (let [{current :select via :via} @open-list]
          (cond (and (= current select) (= :hover via)) (do (swap! open-list assoc :via :press)
                                                            (.setAttribute (:list @open-list) "data-via" "press"))
                (= current select) (close!)
                :else (open! select :press)))
        ;; A touch that focuses a select opens the phone's own picker.
        (when (and (not= "touch" @last-pointer) (not (.-disabled select))) (.focus select)))
      (close!))))

(defn- on-click [^js event]
  (when (in-list? (.-target event))
    (when-let [^js node (.closest (.-target event) "[data-at]")]
      (choose! (js/parseInt (.getAttribute node "data-at") 10)))))

(defn- printable? [^js event]
  (and (= 1 (count (.-key event))) (not (.-ctrlKey event)) (not (.-metaKey event)) (not (.-altKey event))))

(defn- on-keydown [^js event]
  (let [key (.-key event)
        {current :select :keys [items active]} @open-list
        ^js select (select-of event)
        handled! #(do (.preventDefault event) (.stopPropagation event))]
    (cond
      (and current (= current select))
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

      (and select (not (.-disabled select))
           (or (contains? #{"ArrowDown" "ArrowUp" "Enter" " " "F4"} key)))
      (do (handled!) (reset! typed {:text "" :at 0}) (open! select :key))

      (and current (= "Escape" key))
      (do (handled!) (close!)))))

(defn- on-pointerdown [^js event]
  (reset! last-pointer (or (.-pointerType event) "mouse")))

(defn- on-pointerover [^js event]
  (when (and (= "mouse" (.-pointerType event)) (zero? (.-buttons event)))
    (let [^js select (select-of event)
          {current :select via :via} @open-list]
      (cond
        ;; Back on the control or the list: stay open.
        (or (in-list? (.-target event)) (and select (= select current)))
        (clear-timer! :close)

        (and select (hover?) (not (.-disabled select)) (or (nil? current) (= :hover via)))
        (set-timer! :open hover-open-ms #(when (.matches select ":hover") (open! select :hover)))))))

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
  page's document by default). Safe to call again."
  ([] (install! js/document))
  ([^js doc]
   (when-not (aget doc "tolglowDropdown")
     (aset doc "tolglowDropdown" true)
     (let [^js win (.-defaultView doc)
           capture #js {:capture true}]
       (.addEventListener doc "pointerdown" on-pointerdown capture)
       (.addEventListener doc "mousedown" on-mousedown capture)
       (.addEventListener doc "click" on-click)
       (.addEventListener doc "keydown" on-keydown capture)
       (.addEventListener doc "pointerover" on-pointerover)
       (.addEventListener doc "pointerout" on-pointerout)
       (.addEventListener doc "focusout" on-focusout)
       (.addEventListener win "blur" close!)))))

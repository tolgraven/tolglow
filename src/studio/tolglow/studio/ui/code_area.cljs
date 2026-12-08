(ns tolglow.studio.ui.code-area
  "The light code editor: a native textarea over a Highlight.js-coloured copy of
  its text, in Bruvbox (code-area.css). For snippets, and for pages where WASM
  Neovim can't run. The textarea stays the real input, so caret, selection,
  IME, undo, accessibility and browser tests behave as for any textarea.
  tolgrAVen highlights code the same way (Highlight.js via lowlight)."
  (:require [clojure.string :as str]
            [reagent.core :as r]
            ["highlight.js/lib/core" :as hljs]
            ["highlight.js/lib/languages/bash" :as bash]
            ["highlight.js/lib/languages/clojure" :as clojure]
            ["highlight.js/lib/languages/css" :as css]
            ["highlight.js/lib/languages/glsl" :as glsl]
            ["highlight.js/lib/languages/ini" :as ini]
            ["highlight.js/lib/languages/javascript" :as javascript]
            ["highlight.js/lib/languages/json" :as json]
            ["highlight.js/lib/languages/markdown" :as markdown]
            ["highlight.js/lib/languages/python" :as python]
            ["highlight.js/lib/languages/typescript" :as typescript]
            ["highlight.js/lib/languages/xml" :as xml]
            ["highlight.js/lib/languages/yaml" :as yaml]))

(def ^:private grammars
  {"bash" bash "clojure" clojure "css" css "glsl" glsl "ini" ini "javascript" javascript
   "json" json "markdown" markdown "python" python "typescript" typescript "xml" xml "yaml" yaml})

(defonce ^:private registered
  (doseq [[id grammar] grammars] (.registerLanguage hljs id grammar)))

(def languages
  "Studio and Neovim file types to Highlight.js grammars."
  {"clojure" "clojure" "edn" "clojure" "javascript" "javascript" "typescript" "typescript"
   "css" "css" "html" "xml" "xml" "xml" "json" "json" "markdown" "markdown" "python" "python"
   "sh" "bash" "bash" "bash" "yaml" "yaml" "toml" "ini" "glsl" "glsl"})

(def max-highlighted
  "Longer text stays plain: highlighting runs on every keystroke, about 12 ms
  for 50,000 characters of Clojure on an M-class laptop."
  50000)

(defn- escape [text]
  (-> text (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")))

(defn highlight-html
  "Escaped HTML for text, coloured when the language is known."
  [text language]
  (let [grammar (languages language)]
    (or (when (and grammar (<= (count text) max-highlighted))
          (try
            (let [^js result (.highlight hljs text #js {:language grammar :ignoreIllegals true})
                  html (unchecked-get result "value")]
              ;; Never trade visible text for an empty copy: the textarea's own text is transparent.
              (when (and (string? html) (or (seq html) (empty? text))) html))
            (catch :default error (js/console.warn "code-area: highlighting failed" error) nil)))
        (escape text))))

(def ^:private mirrored
  ;; Everything that decides where a glyph lands, copied from the textarea so
  ;; callers keep styling the textarea alone.
  ["fontFamily" "fontSize" "fontWeight" "fontStyle" "fontStretch" "fontVariant"
   "fontVariantLigatures" "fontFeatureSettings" "fontKerning" "lineHeight"
   "letterSpacing" "wordSpacing" "tabSize" "textIndent" "textTransform"
   "textRendering" "direction"
   "paddingTop" "paddingRight" "paddingBottom" "paddingLeft"
   "borderTopWidth" "borderRightWidth" "borderBottomWidth" "borderLeftWidth"
   "borderRadius" "whiteSpace" "overflowWrap" "wordBreak"])

(defn- scroll! [^js code ^js area]
  ;; Translate rather than scroll the copy: a scrolled <pre> can stop short of
  ;; the textarea's last scroll position (end padding isn't scrollable everywhere).
  (set! (.. code -style -transform)
        (str "translate(" (- (.-scrollLeft area)) "px," (- (.-scrollTop area)) "px)")))

(defn- mirror! [^js pre ^js code ^js area]
  (let [^js style (.getComputedStyle (.-defaultView (.-ownerDocument area)) area)
        px #(js/parseFloat (aget style %))]
    (doseq [k mirrored] (aset (.-style pre) k (aget style k)))
    ;; The textarea's scrollbars narrow its text box; pad the copy by the same
    ;; measured amount so lines wrap alike.
    (let [right (- (.-offsetWidth area) (.-clientWidth area) (px "borderLeftWidth") (px "borderRightWidth"))
          bottom (- (.-offsetHeight area) (.-clientHeight area) (px "borderTopWidth") (px "borderBottomWidth"))]
      (set! (.. pre -style -paddingRight) (str (+ (px "paddingRight") (max 0 right)) "px"))
      (set! (.. pre -style -paddingBottom) (str (+ (px "paddingBottom") (max 0 bottom)) "px")))
    (scroll! code area)))

(defn- classes [class]
  (str/join " " (remove nil? (flatten ["code-area__input" class]))))

(defn <code-area>
  "Takes textarea attributes plus :language (a key of `languages`)."
  [_attrs]
  (let [nodes (atom {}) observer (atom nil)
        html (atom nil) written (atom nil)
        sync! #(let [{:keys [pre ^js code area]} @nodes]
                 (when (and pre code area)
                   ;; Written here rather than through dangerouslySetInnerHTML, so
                   ;; the copy is set on the same element and commit as the mirroring.
                   (when-not (and (identical? code (:code @written)) (= @html (:html @written)))
                     (set! (.-innerHTML code) @html)
                     (reset! written {:code code :html @html}))
                   (mirror! pre code area)))]
    (r/create-class
     {:display-name "code-area"
      :component-did-mount
      (fn [_]
        (sync!)
        ;; A resize (drag handle, viewport units) changes the scrollbar gutter.
        (when (and (:area @nodes) (exists? js/ResizeObserver))
          (reset! observer (doto (js/ResizeObserver. sync!) (.observe (:area @nodes))))))
      :component-did-update sync!
      :component-will-unmount #(when-let [^js o @observer] (.disconnect o))
      :reagent-render
      (fn [{:keys [value language on-scroll class] :as attrs}]
        ;; The trailing newline keeps a final empty line as tall as the textarea's.
        (reset! html (str (highlight-html (str value) language) "\n"))
        [:div.code-area
         [:pre.code-area__highlight {:ref #(swap! nodes assoc :pre %) :aria-hidden true}
          [:code.hljs {:ref #(swap! nodes assoc :code %)}]]
         [:textarea (-> attrs
                        (dissoc :language)
                        (assoc :ref #(swap! nodes assoc :area %)
                               :class (classes class)
                               :spell-check false
                               :on-scroll (fn [e]
                                            (let [{:keys [code area]} @nodes] (when (and code area) (scroll! code area)))
                                            (when on-scroll (on-scroll e)))))]])})))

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
  "Longer text stays plain: highlighting runs on every keystroke."
  200000)

(defn- escape [text]
  (-> text (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")))

(defn highlight-html
  "Escaped HTML for text, coloured when the language is known."
  [text language]
  (let [grammar (languages language)]
    (if (and grammar (<= (count text) max-highlighted))
      (.-value (.highlight hljs text #js {:language grammar :ignoreIllegals true}))
      (escape text))))

(def ^:private mirrored
  ;; Everything that decides where a glyph lands, copied from the textarea so
  ;; callers keep styling the textarea alone.
  ["fontFamily" "fontSize" "fontWeight" "lineHeight" "letterSpacing" "tabSize"
   "paddingTop" "paddingRight" "paddingBottom" "paddingLeft"
   "borderTopWidth" "borderRightWidth" "borderBottomWidth" "borderLeftWidth"
   "borderRadius" "whiteSpace" "overflowWrap" "wordBreak"])

(defn <code-area>
  "Takes textarea attributes plus :language (a key of `languages`)."
  [_attrs]
  (let [highlight (atom nil) input (atom nil)
        sync! (fn []
                (when-let [^js pre @highlight]
                  (when-let [^js area @input]
                    (let [^js style (.getComputedStyle (.-defaultView (.-ownerDocument area)) area)]
                      (doseq [k mirrored] (aset (.-style pre) k (aget style k)))
                      ;; The textarea's scrollbars narrow its text box; pad the
                      ;; copy by the same measured amount so lines wrap and
                      ;; scroll alike.
                      (let [px #(js/parseFloat (aget style %))
                            right (- (.-offsetWidth area) (.-clientWidth area) (px "borderLeftWidth") (px "borderRightWidth"))
                            bottom (- (.-offsetHeight area) (.-clientHeight area) (px "borderTopWidth") (px "borderBottomWidth"))]
                        (set! (.. pre -style -paddingRight) (str (+ (px "paddingRight") (max 0 right)) "px"))
                        (set! (.. pre -style -paddingBottom) (str (+ (px "paddingBottom") (max 0 bottom)) "px")))
                      (set! (.-scrollTop pre) (.-scrollTop area))
                      (set! (.-scrollLeft pre) (.-scrollLeft area))))))]
    (r/create-class
     {:display-name "code-area"
      :component-did-mount sync!
      :component-did-update sync!
      :reagent-render
      (fn [{:keys [value language on-scroll class] :as attrs}]
        [:div.code-area
         [:pre.code-area__highlight {:ref #(reset! highlight %) :aria-hidden true}
          ;; The trailing newline keeps a final empty line as tall as the textarea's.
          [:code.hljs {:dangerouslySetInnerHTML {:__html (str (highlight-html (str value) language) "\n")}}]]
         [:textarea (-> attrs
                        (dissoc :language)
                        (assoc :ref #(reset! input %)
                               :class (str/join " " (remove nil? ["code-area__input" class]))
                               :spell-check false
                               :on-scroll (fn [e] (sync!) (when on-scroll (on-scroll e)))))]])})))

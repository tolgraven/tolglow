(require '[tolglow.transit :as wire])

(defn bytes-of [text] (alength (.getBytes ^String text java.nio.charset.StandardCharsets/UTF_8)))

(def samples
  [{:colon {:tiny :a :normal :abcd :same :abcd :date (java.util.Date. Long/MIN_VALUE)}
    :cmap {[0 1] "λ{}" 2 "\u0000\\{\"" :key #{'a 'aa 'λ}}
    :with-types [Long/MAX_VALUE -2/23 0.9M \u03BB (byte-array [0 127 -1])
                 (java.time.Instant/parse "2026-12-02T10:05:45.123456789Z") (java.util.UUID. 1 2)]}
   {:many-map-keys (into {} (map (fn [i] [(keyword (str "cache-" i)) [:a :b :abc "λ{}" (inc i)]]) (range 4200)))}
   {:nested (vec (repeat 96 [{:name "value with quote \" and emoji 🌊" :flag true :many '(1 2 3)}]))}])

(defn split-bound [{:keys [model frame-output]}]
  (let [entries #(transduce (map wire/encoded-size-upper-bound) + %)
        extensions (:extensions model)
        split? (and (seq extensions) (every? keyword? (keys extensions)))]
    (+ 128 (entries (if split? (dissoc model :extensions) model))
       (if split? (entries extensions) 0) (entries frame-output))))

(doseq [extension-key [:keyword "string-key"]
        :let [document {:schema-version 2 :model {:settings (first samples) :extensions {extension-key (second samples)}}
                        :frame-output (last samples)}
              exact (bytes-of (wire/encode document))
              bound (split-bound document)]]
  (println {:extension-key extension-key :fields 4200 :utf8 exact :bound bound})
  (assert (<= exact bound)))

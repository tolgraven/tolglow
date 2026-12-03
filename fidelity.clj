(require '[clojure.java.io :as io]
         '[clojure.string :as str])

(let [[original-script _ original-output] *command-line-args*]
  (with-open [reader (java.io.PushbackReader. (io/reader original-script))]
    (loop [form (read reader)]
      (if (= 'let (first form))
        (when original-output
          (binding [*command-line-args* [original-output]] (eval form)))
        (do (eval form) (recur (read reader)))))))

(defn sample [{:keys [model head effect cue]} times]
  (let [{:keys [packets patch]} (capture model (get-in model [:rig :fixtures])
                                         effect cue operator false times)]
    {:packets packets
     :values (into {}
                   (for [attribute [:strobe :dimmer :red :green :blue]
                         :let [slot (get-in patch [:by-id (:id head) :compiled-channels attribute :coarse])]
                         :when slot]
                     [attribute (mapv #(get-in % slot) packets)]))}))

(let [[_ output-dir] *command-line-args*
      target {:id :rgb-par :fixture-type-id :rgb-par-type :universe 1 :address 1
              :channels {:dimmer 1 :red 2 :green 3 :blue 4}}
      initial (assoc (control/new-show) :rig {:fixtures [target]})
      source (source-case (gig/model) :wash-5 :strobe 11)
      times [0 50 100 150 200 500 1000]
      source (update source :effect assoc :outputs [(fx/color [1 0 0]) (fx/intensity 0.6) (fx/output :strobe (/ 11.0 255))])
      modulated (assoc-in source [:effect :envelope] {:attributes [:strobe] :attack {:ms 200}})
      normal (assoc-in source [:effect :envelope] {:attributes [:dimmer :color] :attack {:ms 200}})
      implicit (-> source
                   (assoc-in [:effect :envelope] {:attack {:ms 200}})
                   (update-in [:effect :outputs] #(filterv (fn [entry] (not= :dimmer (:attribute entry))) %)))
      propose (fn [model source]
                (substitution/candidates model (assoc (request source [(:id target)]) :target-frame-rate 40)))
      translate (fn [model source]
                  (let [proposal (first (:candidates (propose model source)))]
                    (require! (= :dimmer-pulse (:id proposal)) (propose model source))
                    (assoc proposal :model model :head target)))
      hdr-settings {:enabled? true :gain 1.0 :white-mix 1.0}
      hdr-model (assoc-in initial [:settings :hdr] hdr-settings)
      hdr-source (-> target
                     (assoc :id :rgb-strobe :fixture-type-id :rgb-strobe-type)
                     (assoc-in [:channels :strobe] {:offset 5 :functions [{:start 11 :end 11 :type :strobe :hz [1 1]}]}))
      hdr (-> (source-case (assoc-in hdr-model [:rig :fixtures] [hdr-source]) :rgb-strobe :strobe 11)
              (assoc-in [:effect :outputs] [(fx/color [1 0 0]) (fx/output :dimmer 1.25) (fx/output :strobe (/ 11.0 255))]))
      profiles {:modulated (propose initial modulated)
                :malformed (propose initial (assoc-in source [:head :channels :strobe :functions]
                                                     [{:start nil :end 11 :type :strobe :hz [1 1]}]))}
      arms (array-map :modulated-source (sample modulated times)
                      :authored-envelope (sample normal times)
                      :translated-envelope (sample (translate initial normal) times)
                      :implicit-source (sample implicit times)
                      :implicit-target (sample (translate initial implicit) times)
                      :hdr-source (sample hdr times)
                      :hdr-target (sample (translate hdr-model hdr) times))
      summary (update-vals arms :values)
      columns [[:modulated-source :strobe] [:authored-envelope :dimmer] [:translated-envelope :dimmer]
               [:authored-envelope :red] [:translated-envelope :red] [:implicit-source :dimmer]
               [:implicit-target :dimmer] [:hdr-source :green] [:hdr-target :green] [:hdr-target :dimmer]]]
  (require! (= {:modulated :unsupported-strobe-write :malformed :source-strobe-profile-unavailable}
               (update-vals profiles :reason)) profiles)
  (require! (= [0 3 6 8 11 11 11] (get-in summary [:modulated-source :strobe])) summary)
  (require! (= [255 255 255 255 255 0 255] (get-in summary [:implicit-target :dimmer])) summary)
  (require! (= [255 255 255 255 255 0 255] (get-in summary [:hdr-target :dimmer])) summary)
  (require! (= [64 64 64 64 64 0 64] (get-in summary [:hdr-target :green])) summary)
  (prn {:times-ms times :status (update-vals profiles :reason) :bytes summary})
  (spit (str output-dir "/fidelity-packets.edn")
        (str (pr-str {:times-ms times :refusals profiles :arms arms}) "\n"))
  (spit (str output-dir "/fidelity-trace.csv")
        (str (str/join "," (cons "time_ms" (map #(str/join "_" (map name %)) columns))) "\n"
             (str/join "\n" (map-indexed (fn [index time]
                                           (str/join "," (cons time (map #(nth (get-in summary %) index) columns)))) times))
             "\n")))
(shutdown-agents)

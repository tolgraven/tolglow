(require '[clojure.java.io :as io]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase]
         '[tolglow.studio.parameter-precision :as precision]
         '[tolglow.surface.push-2-display :as native]
         '[tolglow.surface.push-vector-encoders-test]
         '[tolglow.transit :as transit])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(defn fixture [k]
  (ns-resolve 'tolglow.surface.push-vector-encoders-test k))

(defn accepted! [reply]
  (when-not (= :accepted (:status reply))
    (throw (ex-info "Probe command was refused" {:receipt reply})))
  reply)

(defn model [case-name]
  (if (= :showcase-aim case-name)
    (assoc-in (showcase/model) [:transport :playing?] false)
    (let [continuous ((fixture 'model) @(fixture 'bank))
          path [:registry :effects :rig :params :offset :bounds]]
      (case case-name
        :large-negative (assoc-in continuous path [(- Double/MAX_VALUE) 0.0])
        :large-positive (assoc-in continuous path [0.0 Double/MAX_VALUE])
        (assoc-in continuous path [-1.0 1.0])))))

(defn probe! [case-name out]
  (let [create! show/create-runtime
        {:keys [runtime input!] :as h} (with-redefs [show/create-runtime #(create! (assoc % :recovery false))]
                                        ((fixture 'harness) (model case-name)))
        showcase? (= case-name :showcase-aim)
        cue (if showcase? :searchlight-drift :c0)
        parameter (if showcase? :center :offset)]
    (try
      (let [slot (if showcase? 0 2)
            id (:instance-id (accepted! ((fixture 'submit!) h {:op :cue/launch :cue-id cue
                                                                 :launch (cond-> {:mode :persistent}
                                                                           showcase? (assoc :targets [:beam-1]))})))
            p2 ((fixture 'connect-2!) h "push2")
            p3 ((fixture 'connect-3!) h "push3" (when showcase? {:encoder-bindings {:e0 {:param :center}}}))
            initial (get ((fixture 'params) h id) parameter)
            precise (fn [unit]
                      (precision/push-view (atom nil) (:model @(:state runtime))
                                           ((fixture 'view) h unit)))
            samples (atom [])]
        (doseq [unit ["push2" "push3"]] (input! unit [0x90 slot 127]))
        (doseq [[sample x] (case case-name
                             :large-negative [[:large-negative (- Double/MAX_VALUE)]
                                              [:wide-negative-integer -99999999999.0]]
                             :large-positive [[:large-positive Double/MAX_VALUE]
                                              [:wide-positive-integer 999999999999.0]]
                             [[:zero 0.0] [:tiny-negative -1.234e-7] [:negative-zero -0.0]
                              [:visible-negative -0.001] [:tiny-positive 1.234e-7]])]
          (accepted! ((fixture 'submit!) h {:op :param/set :instance-id id :param parameter
                                          :value (assoc initial 0 x)}))
          ((fixture 'refresh!) h "push2" p2)
          ((fixture 'refresh-3!) h p3)
          (let [v2 (precise "push2")
                v3 (precise "push3")
                stored (get-in ((fixture 'params) h id) [parameter 0])
                p2-native (get-in (native/vector-panel v2) [:columns slot :text])
                p3-transport-text (get-in v3 [:vector-encoders :components 0 :text])
                schema (get-in v3 [:parameters slot :schema])
                receipt {:case case-name :sample sample :stored stored
                         :zero? (zero? stored) :raw-bits (Long/toHexString (Double/doubleToRawLongBits stored))
                         :width (:dmx-bits schema)
                         :native-push2 p2-native
                         :push3-projection p3-transport-text
                         :push3-slot slot
                         :push3-view v3}]
            (when-not (and (number? stored) (string? p2-native) (string? p3-transport-text))
              (throw (ex-info "The takeover did not produce both readouts" {:receipt receipt})))
            (when (#{:tiny-negative :large-negative :large-positive} sample)
              (ImageIO/write (native/render-view! (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB) v2)
                             "png" (io/file out (str (name case-name) "-" (name sample) "-native-push2.png"))))
            (prn (dissoc receipt :push3-view))
            (swap! samples conj receipt)))
        @samples)
      (finally (show/stop! runtime)))))

(try
  (let [out (io/file (first *command-line-args*))]
    (.mkdirs out)
    (spit (io/file out "semantic-views.transit.json")
          (transit/encode (into [] (mapcat #(probe! % out))
                                [:continuous :showcase-aim :large-negative :large-positive]))))
  (finally (shutdown-agents)))

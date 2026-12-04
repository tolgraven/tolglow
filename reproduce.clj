(require '[afterglow.control.devices.push-2 :as push]
         '[afterglow.control.devices.transports :as transports]
         '[afterglow.control.parameter-edit :as edit]
         '[clojure.java.io :as io]
         '[tolglow.authoring.parameter-controls :as controls]
         '[tolglow.show :as show]
         '[tolglow.showcase :as showcase]
         '[tolglow.studio.parameter-precision :as precision]
         '[tolglow.surface.push-2 :as surface]
         '[tolglow.surface.push-2-display :as native])
(import '[java.awt.image BufferedImage] '[javax.imageio ImageIO])

(defn submit! [runtime time command]
  (let [receipt (show/submit! runtime command)]
    (show/tick! runtime time)
    (let [result (deref receipt 5000 {:status :timeout})]
      (assert (= :accepted (:status result)) (pr-str result))
      result)))

(defn capture! [destination]
  (.mkdirs (io/file destination))
  (let [base (assoc-in (showcase/model) [:transport :playing?] false)
        runtime (show/create-runtime {:model base :workspace-options nil :recovery false :workers 1})
        profile (surface/profile {:vector-encoders true})
        image (BufferedImage. 960 160 BufferedImage/TYPE_INT_RGB)
        pending-file (atom nil)
        sink (transports/wayang-display
                 {:renderer! (native/renderer)
                  :backend {:open! (constantly image)
                            :send! #(ImageIO/write image "png" (io/file destination @pending-file))
                            :close! (fn [])}})
        handle ((:open! sink))]
    (try
      (let [id (:instance-id (submit! runtime 0 {:op :cue/launch :cue-id :searchlight-drift
                                                :launch {:mode :persistent}}))
            before (:model @(:state runtime))
            definition (get-in before [:instances id :definition])
            slot (.indexOf (vec (edit/ordered-parameters definition)) :center)
            ;; Seed the palette a connected Push would have reported during startup.
            select (assoc (:initial-state profile) :ready? true :selected-instance id :selected-cue :searchlight-drift
                          :palettes (zipmap (range 128) (repeat [0 0 0 0])))
            inject (fn [state model time midi]
                     ((:input profile) state midi model {:time-ms time}))
            touched (:state (inject select before 1 {:type :note-on :note slot :raw-value 127}))
            shifted (:state (inject touched before 2 {:type :control-change :controller 49 :raw-value 127}))
            frame! (fn [profile-state model time name]
                     (let [{:keys [state display]} ((:feedback profile) profile-state model {:time-ms time})]
                       (assert display "The controller did not publish display feedback")
                       (reset! pending-file name)
                       ((:render! sink) handle display)
                       [state display]))
            [before-state before-view] (frame! shifted before 2 "before-shift-turn.png")
            turned (inject before-state before 3 {:type :control-change :controller (+ 71 slot) :raw-value 1})
            command (first (:commands turned))
            _ (submit! runtime 3 command)
            after (:model @(:state runtime))
            [_ after-view] (frame! (:state turned) after 4 "after-shift-turn.png")
            panel-column (fn [view] (get-in (native/vector-panel view) [:columns slot :text]))
            readouts (mapv panel-column [before-view after-view])
            values (mapv #(get-in % [:instances id :params :center 0]) [before after])
            projection (precision/push-view (atom nil) before (push/display-view shifted before))
            schema (:schema (first (filter #(= :center (:param %)) (:parameters projection))))
            result {:cue :searchlight-drift :parameter :center :component :x
                    :dmx-bits (:dmx-bits schema) :display-places (controls/decimal-places schema)
                    :positions-m values :native-readouts readouts :command command}]
        (assert (and (:fine? command) (= 0 (:component command))))
        (assert (= 4 (:display-places result)))
        (assert (= (/ 12.0 65535) (- (second values) (first values))))
        (prn result))
      (finally
        ((:close! sink) handle)
        (show/stop! runtime)))))

(try (capture! (first *command-line-args*)) (finally (shutdown-agents)))

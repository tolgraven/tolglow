(require '[afterglow.control.devices.push-3.display :as screen]
         '[afterglow.control.devices.session :as session]
         '[clojure.java.io :as io]
         '[clojure.java.shell :as shell]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show]
         '[tolglow.studio :as studio])
(import '[javax.imageio ImageIO])

(def ^:dynamic *transferred-image* nil)

(defn await! [f]
  (let [deadline (+ (System/nanoTime) 20000000000)]
    (loop []
      (or (f) (do (when (> (System/nanoTime) deadline)
                    (throw (ex-info "Display or show receipt did not arrive" {})))
                  (Thread/sleep 8)
                  (recur))))))

(defn submit! [runtime op payload]
  (let [reply (show/submit! runtime :command (assoc payload :op op) {:operator-id "xyz-browser-capture"})]
    (show/tick! runtime 0)
    @reply))

(defn packet! [runtime receive bytes]
  (let [sent (future (@receive bytes))]
    (await! #(if (realized? sent) (do @sent true) (do (show/tick! runtime 0) nil)))))

(defn browser-undo! [runtime url script dir]
  (let [browser (future (shell/sh "node" script url dir))
        result (await! #(if (realized? browser) @browser (do (show/tick! runtime 0) nil)))]
    (when-not (zero? (:exit result))
      (throw (ex-info "Studio History browser replay failed" result)))
    (spit (io/file dir "studio-http.json") (:out result))))

(defn capture! [dir script]
  (let [definition {:type :vector :size 3 :default [0 1 2] :bounds [-20 20]
                    :component-schemas [{:type :integer :bounds [0 10]}
                                        {:type :integer :bounds [-3 4]}
                                        {:type :integer :bounds [0.2 10.8] :step 2}]}
        runtime (show/create-runtime {:workspace-options nil :workers 1
                                      :model (assoc-in (demo/model) [:registry :effects :ember :params :xyz] definition)})
        counts (atom {:headers 0 :payloads 0})
        gate (atom false)
        presented (atom nil)
        receive (atom nil)
        wire (screen/sink {:backend {:open! (constantly :memory)
                                     :write! (fn [_ bytes]
                                               (swap! counts update (if (< (alength ^bytes bytes) 1000) :headers :payloads) inc))
                                     :close! (constantly nil)}})
        sink (assoc wire :render-with-receipt!
                    (fn [handle image done]
                      (when-not @gate
                        ((:render-with-receipt! wire) handle image
                         #(binding [*transferred-image* image] (done))))))]
    (try
      (let [web (studio/listen! runtime {:host "127.0.0.1" :port 0})
            url (str "http://127.0.0.1:" (:port web))]
        (try
          (let [launch (submit! runtime :cue/launch {:cue-id :ember})
                id (:instance-id launch)
                committed #(get-in @(:state runtime) [:model :instances id :params :xyz])
                incoming #(packet! runtime receive %)
                view (fn [id pred]
                       (let [{:keys [view image]} (await! #(when (pred (:view @presented)) @presented))]
                         (ImageIO/write image "png" (io/file dir (str id ".png")))
                         (select-keys view [:display-mode :instance-id :pad-overlay])))
                device (show/connect-device! runtime :push-3
                         {:session-id "virtual-xyz-capture" :user-mode? true :expression-mode :poly-aftertouch
                          :cue-variation-pads? true :schedule! nil
                          :layout {:pads (into {} (for [y (range 8) x (range 8)]
                                                   [[x y] {:channel 3 :note (+ 36 x (* y 8))}]))
                                   :encoder-touches {:xyz {:channel 2 :note 9} :level {:channel 2 :note 10}}
                                   :encoders {:xyz {:channel 2 :controller 19} :level {:channel 2 :controller 20}}
                                   :buttons {:cycle {:channel 4 :controller 28}}}
                          :encoder-bindings {:xyz {:param :xyz} :level {:param :level}}
                          :button-bindings {:cycle :variation/cycle}
                          :midi {:open! #(do (reset! receive %) :capture) :close! (constantly nil) :send! (fn [_ _])}
                          :display (show/push-browser-display runtime
                                     {:device :push-3 :presentation-receipts? true :sink sink
                                      :url (str url "/push-display")
                                      :browser-executable "/usr/bin/chromium"
                                      :capture-timeout-ms 8000 :startup-timeout-ms 30000
                                      :presented! #(reset! presented {:view % :image *transferred-image*})})})
                _ (assert (= :accepted (:status launch)))
                initial (view "00-grid" #(and (= id (:instance-id %)) (nil? (:pad-overlay %))))]
            (reset! gate true)
            (incoming [0x92 9 127])
            (incoming [0x93 99 96])
            (assert (nil? (get-in (session/snapshot device) [:local :pad-overlay-presented])))
            (assert (= [0 1 2] (committed)))
            (reset! gate false)
            (let [opened (view "00-xyz-open" #(= [0 1 2] (get-in % [:pad-overlay :coordinates])))]
              (incoming [0x93 99 96])
              (assert (= [0 1 2] (get-in (:view @presented) [:pad-overlay :coordinates])))
              (incoming [0x83 99 0])
              (incoming [0x92 10 127])
              (incoming [0x82 10 0])
              (incoming [0x93 78 96])
              (incoming [0xb2 19 1])
              (let [draft (view "01-xyz-integer-draft" #(= [3 2 4] (get-in % [:pad-overlay :coordinates])))]
                (assert (= [0 1 2] (committed)))
                (incoming [0x82 9 0])
                (let [closed (view "02-grid-return" #(and (= id (:instance-id %)) (nil? (:pad-overlay %))))
                      model (:model @(:state runtime))
                      history (get-in model [:control :edit-history])
                      node (get-in history [:nodes (:cursor history)])]
                  (assert (= [3 2 4] (committed)))
                  (assert (= #{id} (set (keys (:instances model)))))
                  (assert (= [[0 1 2] [3 2 4]] ((juxt :before :after) node)))
                  (assert (every? integer? (:after node)))
                  (incoming [0x83 78 0])
                  (browser-undo! runtime url script dir)
                  (assert (= [0 1 2] (committed)))
                  (assert (= (:parent node) (get-in @(:state runtime) [:model :control :edit-history :cursor])))
                  (incoming [0x93 37 96])
                  (incoming [0x83 37 0])
                  (assert (some #(= :merlot (:cue-id %)) (vals (get-in @(:state runtime) [:model :instances]))))
                  (spit (io/file dir "receipt.edn")
                        (pr-str {:input :virtual-midi :display :chromium-with-in-memory-usb
                                 :early-press-held true :after-lift [3 2 4] :after-studio-undo (committed)
                                 :grid-launch :merlot
                                 :history-node (select-keys node [:before :after :target]) :packets @counts
                                 :views [initial opened draft closed]}))))))
          (finally ((:stop! web)))))
      (finally (show/stop! runtime)))))

(apply capture! *command-line-args*)
(shutdown-agents)

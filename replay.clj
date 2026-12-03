(require '[afterglow.control.codecs.push-2 :as push-2]
         '[afterglow.control.codecs.push-3 :as codec]
         '[afterglow.control.devices.session :as session]
         '[afterglow.control.devices.transports :as transports]
         '[clojure.string :as str]
         '[tolglow.application :as app]
         '[tolglow.demo :as demo]
         '[tolglow.show :as show])

(load-file (first *command-line-args*))
(require '[tolglow.qa.naut-hardware :as naut])

(defn await! [ready?]
  (let [deadline (+ (System/nanoTime) 3000000000)]
    (loop []
      (when-not (ready?)
        (assert (< (System/nanoTime) deadline) "Expected transition within 3 seconds")
        (Thread/sleep 10)
        (recur)))))

(defn sample! [transport inject! bytes]
  (let [receipt (naut/capture-layout!
                  {:transport transport
                   :plan [{:kind :encoder :id :tempo :prompt "Single turn"}]
                   :operator {:prompt! (fn [_ _ _] (inject! bytes))}
                   :timeout-ms 100 :settle-ms 5})]
    (assert (empty? (:skipped receipt)))
    (mapv #(Integer/parseInt % 16)
          (str/split (get-in receipt [:samples 0 :bytes]) #" "))))

(try
  (transports/midi-transport {:input-index 0})
  (throw (ex-info "Unexpected input-only stock transport" {}))
  (catch clojure.lang.ExceptionInfo error
    (println "Stock input-only constructor" (ex-message error))
    (assert (= "Explicit input/output indices and valid batch options are required" (ex-message error)))))

(let [three (naut/virtual-peer)
      opens (atom 0)
      closes (atom 0)
      transport (-> (:transport three)
                    (update :open! (fn [open!] (fn [receive!] (swap! opens inc) (open! receive!))))
                    (update :close! (fn [close!] (fn [handle] (swap! closes inc) (close! handle)))))
      clockwise (sample! transport (:emit! three) [0xb2 42 1])
      counterclockwise (sample! transport (:emit! three) [0xb2 42 127])
      layout (codec/capture {} {:kind :encoder :id :tempo :bytes clockwise})
      reversed-layout (codec/capture {} {:kind :encoder :id :tempo :bytes counterclockwise})
      compiled (codec/compile-layout layout)
      deltas (mapv #(:delta (codec/decode compiled %)) [clockwise counterclockwise])
      _ (assert (= layout reversed-layout))
      _ (assert (= [1 -1] deltas))
      _ (assert (= [2 2] [@opens @closes]))
      runtime (app/start! {:init {:components [:show] :modules [:web-server]}
                           :show {:model (demo/model) :workspace-options nil :recovery false}
                           :web-server {:host "127.0.0.1" :port 0}})
      request #(:request (show/timeline runtime))
      levels #(let [snapshot (show/snapshot runtime)]
                [(get-in snapshot [:transport :bpm]) (:master snapshot)])
      baseline (levels)]
  (try
    (prn {:baseline baseline :window (request)})
    (assert (every? number? baseline))
    (assert (= {:bars 8} (request)))
    (let [device (show/connect-device! runtime :push-3
                   {:session-id "timeline-push3" :user-mode? true
                    :expression-mode :poly-aftertouch :timeline-zoom-encoder :tempo :layout layout
                    :transport (assoc transport :send! (fn [_ _] (throw (ex-info "Unexpected Push 3 output" {}))))})]
      (assert (= [3 2] [@opens @closes]))
      ((:emit! three) clockwise)
      (await! #(= {:bars 4} (request)))
      ((:emit! three) counterclockwise)
      (await! #(= {:bars 8} (request)))
      (assert (empty? (:errors (session/snapshot device))))
      (assert (= baseline (levels)))
      (show/disconnect-device! runtime "timeline-push3")
      (assert (= [3 3] [@opens @closes]))
      (prn {:arm :push-3 :layout layout :deltas deltas :windows [8 4 8] :opens @opens :closes @closes
            :tempo-master (levels) :physical-io false}))
    (let [two (naut/virtual-peer)
          device (show/connect-device! runtime :push-2
                   {:session-id "timeline-push2" :history-button false :schedule! nil :transport (:transport two)})]
      ((:emit! two) [0xb0 14 1])
      (assert (= {:bars 8} (request)))
      (assert (not (get-in (session/snapshot device) [:local :ready?])))
      (doseq [index (range 128)]
        (assert (= (push-2/palette-request 0 index) (peek @(:sent two))))
        ((:emit! two) (assoc (push-2/palette-write 0 index [0 0 0 0]) 6 4)))
      (assert (get-in (session/snapshot device) [:local :ready?]))
      (assert (= 128 (count (get-in (session/snapshot device) [:local :palettes]))))
      (assert (some #{(push-2/sysex 0 [0x0a 1])} @(:sent two)))
      (assert (some #{(push-2/sysex 0 [0x1e 1])} @(:sent two)))
      ((:emit! two) [0xb0 14 1])
      (await! #(= {:bars 4} (request)))
      ((:emit! two) [0xb0 14 127])
      (await! #(= {:bars 8} (request)))
      (assert (empty? (:errors (session/snapshot device))))
      (assert (= baseline (levels)))
      (show/disconnect-device! runtime "timeline-push2")
      (prn {:arm :push-2 :palette 128 :startup-user-and-poly true :windows [8 4 8]
            :tempo-master (levels) :physical-io false}))
    (finally
      (app/stop! runtime)
      (shutdown-agents))))

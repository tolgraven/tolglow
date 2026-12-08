(ns tolglow.qa.push-light-studio
  "Captured Push 3 for the Push panel light editor browser check (#1441).

    $W/bin/repl run tolglow.qa.push-light-studio <port> <work-dir>

  Starts the demo show (preview only, no output armed) with a Push 3 session
  \"qa-push3\" on an in-memory MIDI transport and display sink, so Studio's
  Push panel shows its buttons. dev/studio/push-light-qa.mjs edits a light in
  Studio and saves it; this namespace waits for the stored setting, then for
  the Push to write the animation's colours into its palette slot, and
  writes state.json: the stored :controllers settings and the slot writes
  seen. A file named stop in the work directory stops the show."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.show :as show]))

(def ^:private palette-write [0xf0 0x00 0x21 0x1d 0x01 0x01 0x03])

(defn- slot-rgbw [[_ _ _ _ _ _ _ slot rl rh gl gh bl bh wl wh]]
  [slot (+ rl (* 128 rh)) (+ gl (* 128 gh)) (+ bl (* 128 bh)) (+ wl (* 128 wh))])

(defn- await! [pred what ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (or (pred)
          (if (> (System/currentTimeMillis) deadline)
            (throw (ex-info (str "Timed out waiting for " what) {}))
            (do (Thread/sleep 50) (recur)))))))

(defn -main [& [port work-dir]]
  (let [directory (doto (io/file (str work-dir)) (.mkdirs))
        ;; A manual rerun in the same directory starts clean.
        _ (doseq [f ["state.json" "stop"]] (io/delete-file (io/file directory f) true))
        stop? #(.exists (io/file directory "stop"))
        sent (atom [])
        host (app/start! {:init {:components [:show] :modules [:web-server]}
                          :show {:model (demo/model) :workspace-options nil :recovery false}
                          :web-server {:host "127.0.0.1" :port (Long/parseLong (str port))}})]
    (try
      (show/connect-device! host :push-3
                            {:session-id "qa-push3" :user-mode? true :expression-mode :poly-aftertouch
                             ;; One captured button; the factory layout adds the rest.
                             :layout {:buttons {:play {:channel 0 :controller 85}}}
                             :transport {:open! (fn [_] :midi)
                                         :send! (fn [_ batch] (swap! sent into (filter vector?) batch))
                                         :close! (fn [_])}
                             :display {:device :push-3 :input :view :open! (constantly :display)
                                       :render! (fn [_ _]) :close! (fn [_])}})
      (println "push-light-qa ready") (flush)
      (let [stored (await! #(or (get-in @(:state host) [:model :settings :controllers :button-animations]) (and (stop?) ::stopped))
                           "the saved light" 900000)]
        (when-not (= ::stopped stored)
          (reset! sent [])
          ;; Two cycles of a 1 bar animation at the demo's tempo, then every distinct colour written.
          (Thread/sleep 5000)
          (let [writes (into [] (comp (filter (fn [m] (= palette-write (take 7 m)))) (map slot-rgbw) (distinct)) @sent)]
            (spit (io/file directory "state.json")
                  (json/write-str {:stored stored
                                   :animation-css (get-in @(:state host) [:model :settings :controllers :animation-css])
                                   :writes writes}
                                  :key-fn #(if (keyword? %) (name %) (str %))))
            (println "push-light-qa saved") (flush))))
      (await! stop? "stop" 600000)
      (finally
        (app/stop! host)))))

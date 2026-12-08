(ns tolglow.application-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [tolglow.application :as app]
            [tolglow.agents :as agents]
            [tolglow.modules :as modules]
            [tolglow.show :as show]
            [tolglow.studio.display :as display]
            [afterglow.control.devices.push-3.usb :as push-3-usb])
  (:import [java.nio.file Files]))

(defn setup-extension [context options]
  {:value [(:loaded-components context) options]})

(deftest ordered-config-uses-real-namespace-registration-and-cleans-up
  (let [log (atom [])
        setup (fn [ctx {:keys [label]}]
                (swap! log conj [:open label])
                {:value (:loaded-components ctx)
                 :stop! #(swap! log conj [:close label])})
        registry (-> {} (modules/register :required setup) (modules/register :enabled setup))
        config {:init {:components [:required] :modules [:disabled :enabled] :post [:setup-extension]
                       :search-in-namespaces ['tolglow.application-test]}
                :required {:enabled false :label "first"} :disabled false :enabled {:label "second"}
                :setup-extension {:beat 1/8}}
        result (modules/start! registry config)]
    (is (= [:required :enabled :setup-extension] (:loaded-components result)))
    (is (= [[:required :enabled] {:beat 1/8}] (get-in result [:modules :setup-extension])))
    (is (not (contains? (:modules result) :disabled)))
    (is (thrown? Exception (modules/register registry :required setup)))
    (is (thrown? Exception (modules/plan registry (assoc-in config [:init :modules] [:required]))))
    ((:stop! result))
    ((:stop! result))
    (is (= [[:open "first"] [:open "second"] [:close "second"] [:close "first"]] @log))
    (reset! log [])
    (let [bad (assoc registry :broken (fn [_ _] (throw (ex-info "bad setup" {}))))]
      (is (thrown-with-msg? Exception #"bad setup" (modules/start! bad (assoc-in config [:init :post] [:broken]))))
      (is (= [[:open "first"] [:open "second"] [:close "second"] [:close "first"]] @log)))
    (reset! log [])
    (is (thrown? Exception (modules/start! registry (assoc-in config [:init :post] [:unknown]))))
    (is (empty? @log))))

(deftest a-failing-module-stop-reports-every-failure-without-reflection
  ;; The compiled host has no reflection metadata for Throwable.addSuppressed,
  ;; so these calls must be type-hinted (the iPad host's stop failed on this).
  (let [setup (fn [_ {:keys [label]}] {:value label :stop! #(throw (ex-info (str label " broke") {}))})
        registry (-> {} (modules/register :one setup) (modules/register :two setup))
        result (modules/start! registry {:init {:components [] :modules [:one :two] :post []}
                                         :one {:label "one"} :two {:label "two"}})
        failure (try ((:stop! result)) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (= "Module shutdown failed" (ex-message failure)))
    (is (= 2 (:failures (ex-data failure))))
    (is (= #{"one broke" "two broke"} (set (:messages (ex-data failure)))))
    (is (= #{"one broke" "two broke"} (set (map ex-message (.getSuppressed ^Throwable failure)))))))

(deftest stop-path-namespaces-compile-without-reflection
  ;; The JVM resolves reflective calls at run time, so only the compiler's
  ;; warnings show what the compiled host would fail on during startup
  ;; (folder claim and recovery) and shutdown.
  (doseq [ns '[tolglow.modules tolglow.studio.query-stream tolglow.studio.web
               tolglow.show.recovery tolglow.desktop.launch]]
    ;; Load dependencies first so only this namespace's own warnings count.
    (require ns)
    (let [warnings (java.io.StringWriter.)]
      (binding [*warn-on-reflection* true *err* warnings]
        (require ns :reload))
      (is (= "" (str warnings)) (str ns)))))

(deftest cli-config-starts-a-headless-show-and-restores-its-transit-state
  (let [dir (.toFile (Files/createTempDirectory "tolglow-app-" (make-array java.nio.file.attribute.FileAttribute 0)))
        config-file (io/file dir "config.edn") saved (io/file dir "show.transit")
        config (assoc (app/default-config)
                      :show {:workers 1 :workspace-options nil}
                      :web-server true :hz 24
                      :sensor-osc {:enabled true :address "127.0.0.1" :port-in 0}
                      :expressive {:enabled true :devices {"test-pad" {:enabled? false}}}
                      :show-state {:enabled true :save-file (.getPath saved)})]
    (try
      (spit config-file (pr-str config))
      (let [runtime (app/launch! ["--config" (.getPath config-file) "--headless" "true"])]
        (try
          (is (= [:show :show-state :sensor-osc :expressive :warm-up :nrepl] (get-in runtime [:application :loaded-components])))
          (is (empty? @(:observers runtime)))
          (is (pos? (get-in runtime [:application :modules :sensor-osc :port])))
          (is (false? (get-in @(:state runtime) [:model :settings :expressive :devices "test-pad" :enabled?])))
          (is (= :accepted (:status (deref (show/submit! runtime {:op :master/set :value 0.42}) 4000 {}))))
          (is (pos? (get-in @(:state runtime) [:model :frame-number])))
          (finally (app/stop! runtime) (app/stop! runtime))))
      (is (pos? (.length saved)))
      (let [runtime (app/start! (-> config
                                    (assoc :sensor-osc false :expressive false :web-server {:port 0})
                                    (assoc :show-state {:load-file (.getPath saved)})))]
        (try
          (is (= 0.42 (get-in @(:state runtime) [:model :master])))
          (let [port (get-in runtime [:application :modules :web-server :port])
                state (slurp (str "http://127.0.0.1:" port "/api/state"))]
            (is (pos? port))
            (is (.contains state (:id runtime))))
          (finally (app/stop! runtime))))
      (finally (doseq [file [saved config-file dir]] (io/delete-file file true))))))

(def configured-venue
  {:init {:components [:show] :modules [:fixtures :cue-pages :waveforms :agents :web-server] :post []}
   :show {:workers 1 :workspace-options nil}
   :web-server false
   :fixtures {:patches [{:id :desk :position [0 0 0] :address 1 :universe 20 :channels {:dimmer 1}}]}
   :cue-pages {:definitions [{:id :desk-page :name "Desk" :cells {}}]}
   :waveforms {:definitions [{:id :flat :version 1 :name "Flat" :params {} :range [0 1]
                              :expression {:op :const :value 0.25}}]}
   :agents {:provider :openai :model "venue-model"}})

(deftest venue-var-installs-waveforms-and-agent-settings
  (let [runtime (app/launch! ["--config" "tolglow.application-test/configured-venue"])]
    (try
      (is (= [:desk] (mapv :id (get-in (show/snapshot runtime) [:rig :fixtures]))))
      (is (= "Desk" (get-in @(:state runtime) [:model :pages :desk-page :name])))
      (is (= [:show :fixtures :cue-pages :waveforms :agents :warm-up :nrepl] (get-in runtime [:application :loaded-components])))
      (is (= :flat (get-in (show/waveform-action! runtime :registry {}) [:waveforms :flat :id])))
      (is (= "venue-model" (:model (agents/public-config (show/agent-manager runtime)))))
      (finally (app/stop! runtime)))))

(deftest declarative-audio-sync-and-sensor-modules-own-their-inputs
  (let [opened-audio (promise) opened-clock (promise) released (promise)
        closed-audio (atom 0) closed-clock (atom 0)
        config {:init {:components [:show] :modules [:sensors :clock-sync :audio] :post []}
                :show {:workers 1 :workspace-options nil
                       :audio-options {:open-source! (fn [cfg]
                                                       (deliver opened-audio cfg)
                                                       {:read! (fn [& _] @released -1)
                                                        :close! #(do (swap! closed-audio inc) (deliver released true))})}
                       :sync-options {:midi-factory (fn [_ _]
                                                      {:open! (fn [receive!] (deliver opened-clock receive!) :clock)
                                                       :close! (fn [_] (swap! closed-clock inc))})}}
                :audio {:enabled true :default? true :block-frames 240}
                :clock-sync {:midi {:enabled? true :input-index 0} :selected-source :midi-clock}
                :sensors {:sources {"watch" {:config {:version 1}
                                             :pairing {:credential-ref (str "credential-" (java.util.UUID/randomUUID))}}}}}
        runtime (app/start! config)]
    (try
      (is (= [:show :sensors :clock-sync :audio] (get-in runtime [:application :loaded-components])))
      (is (= 240 (:block-frames (deref opened-audio 2000 nil))))
      (is (fn? (deref opened-clock 2000 nil)))
      (is (= :midi-clock (get-in (show/sync-action! runtime :status {}) [:clock :selected-source])))
      (is (= {:version 1} (get-in @(:state runtime) [:model :sensors :sources "watch" :config])))
      (finally (app/stop! runtime)))
    (is (= 1 @closed-clock @closed-audio))))


(deftest failed-listener-releases-its-own-observer
  (let [runtime (app/start! {:init {:components [:show] :modules []}
                             :show {:workers 1 :workspace-options nil}})
        listen! (requiring-resolve 'tolglow.studio/listen!)]
    (try
      (let [first-server (listen! runtime {:port 0})]
        (try
          (is (thrown? java.io.IOException (listen! runtime {:port (:port first-server)})))
          (is (= 1 (count @(:observers runtime))))
          (is (.contains (slurp (str "http://127.0.0.1:" (:port first-server) "/api/state")) (:id runtime)))
          (finally ((:stop! first-server))))
        (is (empty? @(:observers runtime)))
        (is @(:running runtime)))
      (finally (app/stop! runtime)))))

(deftest generic-osc-remains-separate-from-paired-motion-sensors
  (let [runtime (app/start! {:init {:components [:show] :modules [:osc :sensor-osc]}
                             :show {:workers 1 :workspace-options nil}
                             :osc {:port-in 0 :bind-host "127.0.0.1" :mappings {"/master" {:op :master/set}}}
                             :sensor-osc {:port-in 0 :address "127.0.0.1"}})]
    (try
      (let [control-port (get-in runtime [:application :modules :osc :port])
            sensor-port (get-in runtime [:application :modules :sensor-osc :port])
            osc-client (requiring-resolve 'overtone.osc/osc-client)
            send! (requiring-resolve 'overtone.osc/osc-send)
            close! (requiring-resolve 'overtone.osc/osc-close)
            peer (osc-client "127.0.0.1" control-port)
            receipt (promise)]
        (try
          (add-watch (:state runtime) ::osc
                     (fn [_ _ _ state] (when (= 0.25 (get-in state [:model :master])) (deliver receipt true))))
          (send! peer "/master" (float 0.25))
          (is (and (pos? sensor-port) (pos? control-port) (not= sensor-port control-port)))
          (is (true? (deref receipt 3000 false)))
          (finally (remove-watch (:state runtime) ::osc) (close! peer))))
      (finally (app/stop! runtime)))))

(deftest aborted-startup-preserves-the-last-saved-show
  (let [backup (java.io.File/createTempFile "tolglow-previous-run-" ".transit")
        runtime (promise)
        registry (modules/register app/registry :failed-post
                   (fn [context _]
                     (deliver runtime (get-in context [:modules :show]))
                     (throw (ex-info "Post-start failed" {}))))
        config {:init {:components [:show] :modules [:show-state] :post [:failed-post]}
                :show {:workers 1 :workspace-options nil}
                :show-state {:save-file (.getPath backup)}}]
    (try
      (let [previous (app/start! (assoc-in config [:init :post] []))]
        (try (is (= :accepted (:status @(show/submit! previous {:op :master/set :value 0.65}))))
             (finally (app/stop! previous))))
      (let [saved (slurp backup)]
        (is (pos? (count saved)))
        (is (thrown-with-msg? Exception #"Post-start failed" (app/start! config registry)))
        (is (= saved (slurp backup))))
      (is (false? @(:running @runtime)))
      (finally (io/delete-file backup true)))))

(deftest headless-performance-modules-use-the-show-settings
  (let [options {:lighting-budget {:global {:limit 0.6 :max-active 2}}
                 :output-response {:global {:release {:beats 1/2}}}
                 :lighting-activity {}}
        runtime (app/start! (merge (update-vals options #(assoc % :enabled true))
                                   {:init {:components [:show] :modules (vec (keys options))}
                                    :show {:workers 1 :workspace-options nil}}))]
    (try
      (let [settings (:settings (show/snapshot runtime))]
        (doseq [[scope config] options]
          (is (= (assoc config :enabled? true)
                 (select-keys (get settings scope) (conj (vec (keys config)) :enabled?)))))
        (is (number? (get-in (show/variables runtime) [:lighting/activity :scene :score]))))
      (finally (app/stop! runtime)))))

(deftest backup-captures-input-intent-before-module-teardown-and-restores-once
  (let [backup (java.io.File/createTempFile "tolglow-live-inputs" ".transit")
        clocks (atom 0) captures (atom 0)
        cfg {:init {:components [:show] :modules [:show-state :clock-sync :audio]}
             :show {:workers 1 :workspace-options nil
                    :audio-options {:open-source! (fn [_] (swap! captures inc)
                                                    (let [released (promise)]
                                                      {:read! (fn [& _] @released -1) :close! #(deliver released true)}))}
                    :sync-options {:midi-factory (fn [_ _] {:open! (fn [_] (swap! clocks inc) :clock) :close! (fn [_])})}}
             :audio {:default? true :block-frames 240}
             :clock-sync {:midi {:enabled? true :input-index 0} :selected-source :midi-clock}
             :show-state {:save-file (.getPath backup)}}
        wait-for (fn [n] (loop [attempt 0] (when (and (< attempt 400) (or (< @clocks n) (< @captures n)))
                                             (Thread/sleep 5) (recur (inc attempt)))))]
    (try
      (let [runtime (app/start! cfg)]
        (try (wait-for 1) (is (= 1 @clocks @captures)) (finally (app/stop! runtime))))
      (let [runtime (app/start! (assoc cfg :show-state {:load-file (.getPath backup)}))]
        (try (wait-for 2) (is (= 2 @clocks @captures)) (finally (app/stop! runtime))))
      (finally (.delete backup)))))

(deftest startup-modules-apply-the-show-material-library-before-its-variable-consumers
  (let [config (assoc (app/default-config)
                      :web-server false
                      :prefabs {:enabled true
                                :definitions {:show/filter {:name "Filter" :inputs {} :mode :multiply :glsl "0.5"}}}
                      :variable-blocks {:enabled true
                                        :bindings {[:variables :transmission]
                                                   {:base 0.8 :stages [{:block :show/filter}]}}})
        runtime (app/start! config)]
    (try
      (is (= [:show :prefabs :variable-blocks] (get-in runtime [:application :loaded-components])))
      (is (= 0.4 (:transmission (show/variables runtime))))
      (finally (app/stop! runtime)))))

(deftest push-3-display-module-warms-libusb-only-when-configured-and-never-blocks
  (let [warm-ups @#'display/push-3-usb-warmups saved @warm-ups
        calls (atom []) scan (promise)
        config {:init {:components [] :modules [:push-3-display]}}]
    (reset! warm-ups {})
    (try
      (with-redefs [push-3-usb/prepare-in-background! (fn [options] (swap! calls conj options) scan)]
        (is (= [{:id :push-3-display :enabled? false}]
               (->> (modules/plan app/registry (app/default-config))
                    (filter #(= :push-3-display (:id %))) (map #(select-keys % [:id :enabled?])))))
        (is (= [] (:loaded-components (modules/start! app/registry (assoc config :push-3-display false)))))
        (is (empty? @calls))
        ;; The scan never finishes here, yet startup completes with it pending.
        (let [app (modules/start! app/registry (assoc config :push-3-display {:library "/opt/test/libusb-1.0.dylib"}))]
          (is (= [:push-3-display] (:loaded-components app)))
          (is (identical? scan (get-in app [:modules :push-3-display])))
          (is (= [{:library "/opt/test/libusb-1.0.dylib"}] @calls))
          (is (= {:status :preparing} (display/push-3-usb-status {:library "/opt/test/libusb-1.0.dylib"})))
          ((:stop! app))))
      (finally (reset! warm-ups saved)))))

(deftest entry-point-nrepl-serves-the-running-show-on-loopback
  (let [dir (.toFile (Files/createTempDirectory "tolglow-nrepl" (make-array java.nio.file.attribute.FileAttribute 0)))
        port-file (io/file dir ".nrepl-port")
        config (app/with-nrepl (assoc (app/default-config) :web-server false) (str port-file))
        runtime (app/start! config)
        {:keys [host port]} (get-in runtime [:application :modules :nrepl])]
    (try
      (is (= "127.0.0.1" host))
      (is (= (str port) (slurp port-file)))
      (with-open [conn ((requiring-resolve 'nrepl.core/connect) :host host :port port)]
        (let [client ((requiring-resolve 'nrepl.core/client) conn 10000)
              reply ((requiring-resolve 'nrepl.core/message) client {:op "eval" :code "(identical? user/runtime user/runtime)"})]
          (is (= [true] ((requiring-resolve 'nrepl.core/response-values) reply)))))
      (is (identical? (get-in runtime [:application :modules :show]) @(resolve 'user/runtime)))
      (finally (app/stop! runtime)))
    (is (not (.exists port-file)))
    (is (= config (app/with-nrepl config "ignored")))
    (is (= (:init (app/default-config)) (:init (app/with-nrepl (assoc (app/default-config) :nrepl false) "x"))))))

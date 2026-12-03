(require '[afterglow.control.devices.session :as device-session]
         '[clojure.test :as t :refer [deftest is testing]]
         '[tolglow.show :as show]
         '[tolglow.surface.x-touch-host-test])

(defn fx [symbol] @(ns-resolve 'tolglow.surface.x-touch-host-test symbol))
(def faders [{:name :group :note 104 :status 0xe0 :level-index 0}
             {:name :master :note 112 :status 0xe8 :level-index 1}])
(defn touch [{:keys [note]}] [0x90 note 127])
(defn lift [{:keys [note]}] [0x90 note 0])
(defn position [{:keys [status]} high] [status 0 high])
(defn level [high] (/ (* high 128.0) 16383.0))
(defn current-level [h fader] (nth ((fx 'mixer-levels) h) (:level-index fader)))
(defn motor! [h {:keys [status]}]
  (filterv #(and (vector? %) (= status (first %))) ((fx 'take-sent!) h :main)))
(defn edits [{:keys [runtime]}]
  (mapv :after (rest (:nodes (show/operator-history runtime)))))

(defn deferred-retouch! [{:keys [time receive! input! tick!] :as h} fader]
  (input! :main (touch fader))
  (motor! h fader)
  (with-redefs-fn {#'show/now-ms (constantly @time) #'show/device-command-wait-ms 1}
    #(receive! :main (position fader 80) (lift fader)
               (touch fader) (position fader 24) (lift fader)))
  (is (empty? (motor! h fader)))
  (tick!)
  (is (= (level 80) (current-level h fader)))
  (is (= [(level 80)] (edits h))))

(deftest a-deferred-retouch-does-not-follow-a-recreated-group
  (let [{:keys [runtime input!] :as h} ((fx 'harness))
        fader (first faders)
        target [:effect-group-level :g0 :manual]
        generation #(get-in ((fx 'model-of) h) [:control :edit-history :generations target])]
    (try
      (let [{:keys [refresh!]} ((fx 'desk!) h)]
        (deferred-retouch! h fader)
        (let [prior (generation)
              new-group {:id :g0 :name "Replacement" :cue-ids [:c3] :level (level 104)}]
          ((fx 'accepted!) h {:op :effect-groups/configure :config {:manual []}})
          ((fx 'accepted!) h {:op :effect-groups/configure :config {:manual [new-group]}})
          (is (and (number? prior) (number? (generation)) (> (generation) prior)))
          (refresh!)
          (let [after-replacement (current-level h fader)
                saved-edits (edits h)
                after-motor (motor! h fader)]
            (is (= (level 104) after-replacement))
            (is (= [(level 80)] saved-edits))
            (is (= [(position fader 104)] after-motor))
            (is (empty? (get-in ((fx 'model-of) h) [:control :edit-history :open])))
            (input! :main (touch fader) (position fader 40) (lift fader))
            (is (= (level 40) (current-level h fader)))
            (is (= (conj saved-edits (level 40)) (edits h)))
            (is (= [(position fader 40)] (motor! h fader)))
            (prn :recreated-group {:generations [prior (generation)] :replacement after-replacement
                                   :before-fresh-edit saved-edits :motor after-motor}))))
      (finally (show/stop! runtime)))))

(deftest an-old-epoch-retouch-cannot-follow-a-reconnected-session-id
  (doseq [fader faders]
    (testing (name (:name fader))
      (let [{:keys [runtime input! receive! tick!] :as h} ((fx 'harness))]
        (try
          (let [{:keys [main]} ((fx 'desk!) h)]
            (deferred-retouch! h fader)
            (let [epoch (:epoch (show/snapshot runtime))
                  ack ((fx 'accepted!) h {:op :show/restart})]
              (is (= :accepted (:status ack)))
              (is (= (inc epoch) (:epoch (show/snapshot runtime))))
              (is (empty? @(:devices runtime)))
              (let [baseline (current-level h fader)
                    before-edits (edits h)]
                (receive! :main (position fader 127) (lift fader))
                (device-session/refresh! main)
                (is (= baseline (current-level h fader)))
                (is (= before-edits (edits h)))
                (let [reconnected ((fx 'connect!) h "xt-main" :main (fx 'main-options))]
                  (tick!)
                  (device-session/refresh! reconnected)
                  (motor! h fader)
                  (input! :main (position fader 24) (lift fader))
                  (is (= baseline (current-level h fader)))
                  (is (= before-edits (edits h)))
                  (motor! h fader)
                  (input! :main (touch fader) (position fader 40) (lift fader))
                  (is (= (level 40) (current-level h fader)))
                  (is (= (conj before-edits (level 40)) (edits h)))
                  (is (= [(position fader 40)] (motor! h fader)))
                  (prn :reconnected {:fader (:name fader) :epochs [epoch (:epoch (show/snapshot runtime))]
                                      :level-before-fresh-touch baseline :edits (edits h)})))))
          (finally (show/stop! runtime)))))))

(let [result (t/run-tests 'user)]
  (shutdown-agents)
  (System/exit (+ (:fail result) (:error result))))

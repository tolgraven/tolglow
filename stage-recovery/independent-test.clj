(ns tolglow.push-history-independent-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-2 :as push-2]
            [tolglow.surface.push-3 :as push-3]
            [tolglow.surface.push-staging-test]))

(defn- fixture [symbol]
  (var-get (ns-resolve 'tolglow.surface.push-staging-test symbol)))

(deftest native-and-configured-addresses-have-one-owner
  (is (= 119 (:history-button (push-2/validate-options! {}))))
  (is (nil? (:history-button (push-2/validate-options! {:history-button false}))))
  (is (nil? (:history-button (push-2/validate-options! {:capture-button 119}))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"free button CC"
                        (push-2/validate-options! {:history-button 119 :capture-button 119})))
  (is (= 120 (:history-button (push-2/validate-options! {:history-button 120 :temporary-encoder-modifier 119}))))
  (let [base {:user-mode? true :expression-mode :poly-aftertouch
              :layout {:buttons {:undo {:channel 0 :controller 119}
                                 :alternate {:channel 3 :controller 110}}}}]
    (is (= :undo (push-3/history-button! base)))
    (is (= :alternate (push-3/history-button! (assoc base :history-button :alternate))))
    (is (nil? (push-3/history-button! (assoc base :expression-mode :mpe))))
    (is (nil? (push-3/history-button! (assoc base :history-button false))))
    (is (nil? (push-3/history-button! (assoc base :button-bindings {:undo :transport}))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"free captured User Mode button"
                          (push-3/history-button! (assoc base :history-button :undo :button-bindings {:undo :transport}))))))

(deftest a-fresh-undo-after-an-external-stage-cancel-uses-committed-history
  (let [with-capture (fixture 'with-capture)
        send! (fixture 'send!)
        live-level (fixture 'live-level)
        owner-ops (fixture 'owner-ops)
        open-stage! (fixture 'open-stage!)
        midi (fn [& names] (map fixture names))]
    (doseq [kind [:push-2 :push-3]]
      (testing (name kind)
        (with-capture kind :off
          (fn [{:keys [runtime time enqueue! commands] :as capture}]
            (apply send! capture (midi 'pad-down 'pad-up 'touch-down 'detent 'touch-up))
            (is (= 0.375 (live-level runtime)))
            (let [{:keys [stage-id sequence]} (open-stage! capture)
                  identity (select-keys (show/snapshot runtime) [:show-id :epoch])
                  cancel (enqueue! :command (merge identity {:op :cue-stage/cancel :stage-id stage-id
                                                              :stage-sequence sequence :command-id "remote-cancel"
                                                              :source {:adapter :repl :session-id "review"}}))]
              (show/tick! runtime (swap! time inc))
              (is (= :accepted (:status (deref cancel 1000 nil))))
              (is (empty? (show/staged-cues runtime)))
              (apply send! capture (midi 'undo-down 'undo-up))
              (is (= 0.25 (live-level runtime)) "the committed stage has already closed before this new press")
              (is (= :history/undo (peek (owner-ops commands)))))))))))

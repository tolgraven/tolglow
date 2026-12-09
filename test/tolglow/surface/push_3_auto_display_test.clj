(ns tolglow.surface.push-3-auto-display-test
  "A Push 3 connection opens its tethered screen by itself (#1447)."
  (:require [afterglow.control.devices.session :as device-session]
            [clojure.test :refer [deftest is testing]]
            [tolglow.show :as show]
            [tolglow.surface.push-vector-encoders-test :as capture]))

(deftest the-screen-opens-only-when-asked-or-the-host-drives-one
  (let [runtime (show/create-runtime {:model (#'capture/model @#'capture/bank) :workspace-options nil})
        auto? #(#'show/push-3-auto-display? runtime %)]
    (try
      (testing "Without a host default, only :browser-display asks for the screen"
        (is (false? (boolean (auto? {}))))
        (is (true? (boolean (auto? {:browser-display true}))))
        (is (true? (boolean (auto? {:browser-display {:url "http://127.0.0.1:8600/push-display"}})))))
      (testing "A host default opens it for every connection"
        (show/set-push-3-display-defaults! runtime {:enabled true})
        (is (true? (boolean (auto? {}))))
        (is (= {} @(:push-3-display-defaults runtime)) ":enabled is the module's switch, not a display setting"))
      (testing "An explicit display or :browser-display false wins"
        (is (false? (boolean (auto? {:display {:device :push-3}}))))
        (is (false? (boolean (auto? {:browser-display false})))))
      (testing "Turning the default off"
        (show/set-push-3-display-defaults! runtime nil)
        (is (false? (boolean (auto? {})))))
      (finally (show/stop! runtime)))))

(deftest a-screen-that-cannot-open-leaves-the-controls-connected
  (let [{:keys [runtime transport] :as h} (#'capture/harness)]
    (try
      ;; An empty browser path is refused when the display is built, before any
      ;; browser or USB claim, which stands in for a host with no browser.
      (show/set-push-3-display-defaults! runtime {:browser-executable "" :usb {:bus 250 :address 250}})
      (let [device (show/connect-device! runtime :push-3
                                         {:session-id "push3" :user-mode? true :expression-mode :poly-aftertouch
                                          :schedule! nil :layout @#'capture/push-3-layout :transport (transport "push3")
                                          :factory-buttons? false})]
        ((:tick! h))
        (is (= :active (:status (device-session/snapshot device))))
        (is (not (contains? @(:resources device) :display)) "No screen, but the session runs")
        (is (not (contains? (:options device) :browser-display)) "The request never reaches Afterglow"))
      (finally (show/stop! runtime)))))

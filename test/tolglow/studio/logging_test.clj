(ns tolglow.studio.logging-test
  (:require [clojure.test :refer [deftest is testing]]
            [taoensso.timbre :as timbre]
            [tolglow.studio.logging :as logging]))

(deftest jetty-debug-is-off-and-other-levels-stay
  (let [saved timbre/*config*]
    (try
      (testing "Timbre's unconfigured :debug default"
        (timbre/set-min-level! :debug)
        (logging/quiet-jetty!)
        (is (not (timbre/may-log? :debug "org.eclipse.jetty.websocket.core.WebSocketCoreSession")))
        (is (timbre/may-log? :info "org.eclipse.jetty.server.Server"))
        (is (timbre/may-log? :debug "tolglow.show")))
      (testing "idempotent"
        (let [once (:min-level timbre/*config*)]
          (logging/quiet-jetty!)
          (is (= once (:min-level timbre/*config*)))))
      (testing "an application's :info floor is kept for everything else"
        (timbre/set-min-level! :info)
        (logging/quiet-jetty!)
        (is (not (timbre/may-log? :debug "tolglow.show")))
        (is (not (timbre/may-log? :debug "org.eclipse.jetty.io.ManagedSelector"))))
      (testing "an existing per-namespace vector keeps its entries after the floor"
        (is (= [logging/jetty-floor [#{"taoensso.*"} :error] [#{"*"} :debug]]
               (:min-level (logging/with-jetty-floor {:min-level [[#{"taoensso.*"} :error] [#{"*"} :debug]]})))))
      (testing "a stricter global level is not loosened for Jetty"
        (is (= {:min-level :warn} (logging/with-jetty-floor {:min-level :warn}))))
      (testing "the application's own Jetty rule wins"
        (let [config {:min-level [[#{"org.eclipse.jetty.*"} :error] [#{"*"} :debug]]}]
          (is (= config (logging/with-jetty-floor config)))))
      (testing "the floor is not stacked when it sits behind other rules"
        (let [config {:min-level [[#{"tolglow.*"} :trace] logging/jetty-floor [#{"*"} :debug]]}]
          (is (= config (logging/with-jetty-floor config)))))
      (finally (timbre/set-config! saved)))))

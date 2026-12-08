(ns tolglow.studio.logging
  "Keep Jetty's per-frame debug logging off the Studio JVM.

  slf4j-timbre routes Jetty's SLF4J calls to Timbre, whose default minimum
  level is :debug when nothing configured it (a REPL-started Studio). Jetty
  then logs every websocket frame it sends at debug, and the adapter walks the
  thread's stack for each call: ~267 exceptions/s and their garbage in the live
  Studio (tolglow#298)."
  (:require [taoensso.timbre :as timbre]))

(def jetty-floor
  "Jetty loggers log at :info and above; every other namespace keeps its level."
  [#{"org.eclipse.jetty.*"} :info])

(def ^:private noisy-logger
  "The logger whose per-frame debug calls the floor exists to silence."
  "org.eclipse.jetty.websocket.core.WebSocketCoreSession")

(defn with-jetty-floor
  "A Timbre config whose :min-level puts `jetty-floor` first, or `config`
  unchanged when it already keeps Jetty's websocket debug calls off (a stricter
  global level, its own Jetty rule, or the floor itself). A keyword or nil level
  becomes the catch-all after the floor; an existing vector keeps its entries."
  [{:keys [min-level] :as config}]
  (cond
    (not (timbre/may-log? :debug noisy-logger config)) config
    (vector? min-level) (assoc config :min-level (into [jetty-floor] min-level))
    :else (assoc config :min-level [jetty-floor [#{"*"} (or min-level :trace)]])))

(defn quiet-jetty!
  "Apply `with-jetty-floor` to the global Timbre config. Idempotent."
  []
  (timbre/swap-config! with-jetty-floor))

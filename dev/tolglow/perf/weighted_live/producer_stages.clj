(ns tolglow.perf.weighted-live.producer-stages
  "Measure the weighted benchmark's calling producer thread during selected slots."
  (:require [afterglow.output.scheduler :as scheduler]
            [afterglow.render.compute :as compute]
            [afterglow.runtime.engine :as engine]
            [tolglow.perf.timing :as timing]
            [tolglow.show :as show]
            [tolglow.spatial :as spatial])
  (:import [java.lang.management ManagementFactory ThreadMXBean]))

(def ^:dynamic ^:private *frame* nil)

(defn- enable-cpu-time! [^ThreadMXBean bean]
  (try
    (.setThreadCpuTimeEnabled bean true)
    true
    (catch UnsupportedOperationException _ false)
    (catch SecurityException _ false)))

(defn- with-cpu-clock [capture!]
  (let [^ThreadMXBean bean (ManagementFactory/getThreadMXBean)
        supported? (.isCurrentThreadCpuTimeSupported bean)
        enabled? (and supported? (.isThreadCpuTimeEnabled bean))
        changed? (and supported? (not enabled?) (enable-cpu-time! bean))
        read-cpu (if (or enabled? changed?) #(.getCurrentThreadCpuTime bean) (constantly -1))]
    (try
      (capture! read-cpu)
      (finally
        (when changed? (.setThreadCpuTimeEnabled bean false))))))

(defn- timed [stage call!]
  (let [{:keys [spans producer read-wall read-cpu]} *frame*]
    (if (identical? producer (Thread/currentThread))
      (let [start (read-wall)
            cpu-start (read-cpu)
            outcome (volatile! :returned)]
        (try
          (call!)
          (catch Throwable error
            (vreset! outcome :threw)
            (throw error))
          (finally
            (let [cpu-end (read-cpu)
                  end (read-wall)]
              (vswap! spans conj
                      (cond-> {:stage stage :start-ns start :end-ns end
                               :thread-id (.getId ^Thread producer) :outcome @outcome}
                        (<= 0 cpu-start cpu-end) (assoc :thread-cpu-ns (- cpu-end cpu-start))))))))
      (call!))))

(defn- observe-stage [stage call!]
  (fn [& args]
    (timed stage #(apply call! args))))

(defn- record-slot [rows read-wall read-cpu slot render!]
  (let [spans (volatile! [])]
    (binding [*frame* {:producer (Thread/currentThread) :spans spans :read-wall read-wall :read-cpu read-cpu}]
      (try
        (timed :producer render!)
        (finally
          (swap! rows conj {:frame {:slot slot} :spans @spans}))))))

(defn observe
  "Add same-slot wall and calling-thread CPU receipts. Use only in a dedicated
  benchmark JVM, and stop the show owner before returning from capture!."
  [window read-wall capture!]
  (when (Boolean/getBoolean "clojure.compiler.direct-linking")
    (throw (ex-info "Producer stage timing requires Clojure direct linking to be off" {})))
  (timing/with-capture-lock
    (fn []
      (with-cpu-clock
        (fn [read-cpu]
          (let [rows (atom [])
                frame-renderer compute/frame-renderer
                hooks {#'show/render-slot! (timing/slot-observer window (partial record-slot rows read-wall read-cpu)
                                                                 show/render-slot!)
                       #'show/render-frame (observe-stage :render-frame @#'show/render-frame)
                       #'spatial/advance (observe-stage :spatial spatial/advance)
                       #'engine/advance (observe-stage :engine engine/advance)
                       #'compute/frame-renderer (fn [& args] (observe-stage :resolve-frame (apply frame-renderer args)))
                       #'scheduler/complete! (observe-stage :complete scheduler/complete!)}
                report (with-redefs-fn hooks capture!)]
            (assoc report :frame-stage-receipts @rows)))))))

(def ^:private required-stages #{:producer :render-frame :spatial :engine :resolve-frame :complete})

(defn incomplete-slots
  "Return completed measured slots missing a returned span for a required stage."
  [{:keys [first-slot last-slot renders frame-stage-receipts]}]
  (let [by-slot (group-by #(get-in % [:frame :slot]) frame-stage-receipts)]
    (into []
          (keep (fn [{:keys [slot ready-at-ms]}]
                  (when (and ready-at-ms (<= first-slot slot last-slot))
                    (let [spans (mapcat :spans (get by-slot slot))
                          returned (into #{} (comp (filter #(= :returned (:outcome %))) (map :stage)) spans)]
                      (when-not (every? returned required-stages) slot)))))
          renders)))

(ns tolglow.perf.native-timing
  "Opt-in producer intervals for the weighted venue's native material capture."
  (:require [afterglow.render.fields :as fields]
            [tolglow.perf.timing :as timing]
            [tolglow.show :as show])
  (:import [java.util.concurrent CancellationException ExecutionException Future TimeUnit TimeoutException]))

(def ^:dynamic ^:private *frame* nil)

(def ^:dynamic ^:private *material-pass* nil)

(defn- failure-outcome [error]
  (cond
    (instance? TimeoutException error) :timeout
    (instance? CancellationException error) :cancelled
    (instance? InterruptedException error) :interrupted
    (instance? ExecutionException error) :failed
    :else :threw))

(defn- timed [read-wall spans detail f]
  (let [start (read-wall)
        outcome (volatile! :returned)]
    (try
      (f)
      (catch Throwable error
        (vreset! outcome (failure-outcome error))
        (throw error))
      (finally
        (let [end (read-wall)]
          (swap! spans conj (assoc detail :start-ns start :end-ns end :outcome @outcome)))))))

(defn- observed-future [^Future job read-wall spans detail]
  (let [wait-detail (assoc detail :stage :native-await)]
    (reify Future
      (get [_]
        (timed read-wall spans wait-detail #(.get job)))
      (get [_ timeout unit]
        (timed read-wall spans wait-detail #(.get job timeout ^TimeUnit unit)))
      (cancel [_ interrupt?] (.cancel job interrupt?))
      (isCancelled [_] (.isCancelled job))
      (isDone [_] (.isDone job)))))

(defn- observe-submission [submit! & args]
  (if (some? *material-pass*)
    (let [{:keys [read-wall spans next-job]} *frame*
          detail {:material-pass *material-pass* :job (vswap! next-job inc)}
          ;; The default three-argument submit delegates to the four-argument Var.
          job (timed read-wall spans (assoc detail :stage :native-submit)
                     #(binding [*material-pass* nil] (apply submit! args)))]
      (observed-future job read-wall spans detail))
    (apply submit! args)))

(defn- observe-evaluator [factory evaluate!]
  (let [evaluate (factory evaluate!)]
    (fn [blocks]
      (if-let [{:keys [read-wall spans next-pass]} *frame*]
        (binding [*material-pass* (vswap! next-pass inc)]
          (timed read-wall spans {:stage :deferred-materials :material-pass *material-pass*} #(evaluate blocks)))
        (evaluate blocks)))))

(defn- record-slot [frames read-wall slot render!]
  (let [spans (atom [])
        frame {:read-wall read-wall :spans spans :next-pass (volatile! 0) :next-job (volatile! 0)}]
    (binding [*frame* frame *material-pass* nil]
      (try
        (timed read-wall spans {:stage :render-slot} render!)
        (finally
          (swap! frames conj {:slot slot :spans @spans}))))))

(defn observe
  "Measure the matching capture sink during its measured render slots. Each job's
  submission and caller wait nest inside its material pass. The returned report
  adds monotonic spans keyed by the same slot number as the scheduler rows.
  Supply :capture-clock-ns to place the spans on the benchmark clock. The
  capture must stop its owner before returning. Use a dedicated capture JVM."
  [{:keys [first-slot last-slot submit-var capture-clock-ns] :as window} capture!]
  (when (Boolean/getBoolean "clojure.compiler.direct-linking")
    (throw (ex-info "Native material timing requires Clojure direct linking to be off" {})))
  (timing/with-capture-lock
    (fn []
      (let [submit-var (or submit-var (requiring-resolve 'afterglow.render.gpu.session/submit!))
            submit! @submit-var
            factory fields/frame-evaluator
            read-wall (or capture-clock-ns #(System/nanoTime))
            frames (atom [])
            hooks {submit-var (partial observe-submission submit!)
                   #'fields/frame-evaluator (partial observe-evaluator factory)
                   #'show/render-slot! (timing/slot-observer window (partial record-slot frames read-wall) show/render-slot!)}
            report (with-redefs-fn hooks capture!)]
        (assoc report :native-material-timing
               {:clock (if capture-clock-ns :capture-monotonic-nanos :monotonic-nanos)
                :first-slot first-slot :last-slot last-slot :frames @frames})))))

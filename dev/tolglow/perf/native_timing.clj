(ns tolglow.perf.native-timing
  "Opt-in producer intervals for the weighted venue's native material capture."
  (:require [afterglow.render.fields :as fields]
            [tolglow.show :as show])
  (:import [java.util.concurrent CancellationException ExecutionException Future TimeUnit TimeoutException]))

(def ^:private capture-lock (Object.))

(def ^:dynamic ^:private *frame* nil)

(def ^:dynamic ^:private *material-pass* nil)

(defn- failure-outcome [error]
  (cond
    (instance? TimeoutException error) :timeout
    (instance? CancellationException error) :cancelled
    (instance? InterruptedException error) :interrupted
    (instance? ExecutionException error) :failed
    :else :threw))

(defn- timed [spans detail f]
  (let [start (System/nanoTime)
        outcome (volatile! :returned)]
    (try
      (f)
      (catch Throwable error
        (vreset! outcome (failure-outcome error))
        (throw error))
      (finally
        (let [end (System/nanoTime)]
          (swap! spans conj (assoc detail :start-ns start :end-ns end :outcome @outcome)))))))

(defn- observed-future [^Future job spans detail]
  (let [wait-detail (assoc detail :stage :native-await)]
    (reify Future
      (get [_]
        (timed spans wait-detail #(.get job)))
      (get [_ timeout unit]
        (timed spans wait-detail #(.get job timeout ^TimeUnit unit)))
      (cancel [_ interrupt?] (.cancel job interrupt?))
      (isCancelled [_] (.isCancelled job))
      (isDone [_] (.isDone job)))))

(defn- observe-submission [submit! & args]
  (if (some? *material-pass*)
    (let [{:keys [spans next-job]} *frame*
          detail {:material-pass *material-pass* :job (vswap! next-job inc)}
          ;; The default three-argument submit delegates to the four-argument Var.
          job (timed spans (assoc detail :stage :native-submit)
                     #(binding [*material-pass* nil] (apply submit! args)))]
      (observed-future job spans detail))
    (apply submit! args)))

(defn- observe-evaluator [factory evaluate!]
  (let [evaluate (factory evaluate!)]
    (fn [blocks]
      (if-let [{:keys [spans next-pass]} *frame*]
        (binding [*material-pass* (vswap! next-pass inc)]
          (timed spans {:stage :deferred-materials :material-pass *material-pass*} #(evaluate blocks)))
        (evaluate blocks)))))

(defn- slot-observer [sink first-slot last-slot frames render-slot!]
  (fn [runtime {:keys [slot] :as ticket}]
    (if (and (identical? sink (:sink runtime)) (integer? slot) (<= first-slot slot last-slot))
      (let [spans (atom [])
            frame {:spans spans :next-pass (volatile! 0) :next-job (volatile! 0)}]
        (binding [*frame* frame *material-pass* nil]
          (try
            (timed spans {:stage :render-slot} #(render-slot! runtime ticket))
            (finally
              (swap! frames conj {:slot slot :spans @spans})))))
      (render-slot! runtime ticket))))

(defn observe
  "Measure the matching capture sink during its measured render slots. Each job's
  submission and caller wait nest inside its material pass. The returned report
  adds monotonic spans keyed by the same slot number as the scheduler rows.
  The capture must stop its owner before returning. Use a dedicated capture JVM."
  [{:keys [sink first-slot last-slot submit-var]} capture!]
  (when (Boolean/getBoolean "clojure.compiler.direct-linking")
    (throw (ex-info "Native material timing requires Clojure direct linking to be off" {})))
  (locking capture-lock
    (let [submit-var (or submit-var (requiring-resolve 'afterglow.render.gpu.session/submit!))
          submit! @submit-var
          factory fields/frame-evaluator
          frames (atom [])
          hooks {submit-var (partial observe-submission submit!)
                 #'fields/frame-evaluator (partial observe-evaluator factory)
                 #'show/render-slot! (slot-observer sink first-slot last-slot frames show/render-slot!)}
          report (with-redefs-fn hooks capture!)]
      (assoc report :native-material-timing
             {:clock :monotonic-nanos :first-slot first-slot :last-slot last-slot :frames @frames}))))

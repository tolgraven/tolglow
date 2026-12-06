(ns tolglow.perf.timing
  "Shared scope for weighted capture hooks that temporarily replace render Vars.")

(def ^:private capture-lock (Object.))

(defn with-capture-lock [capture!]
  (locking capture-lock (capture!)))

(defn slot-observer
  [{:keys [sink first-slot last-slot]} observe-slot render-slot!]
  (fn [runtime {:keys [slot] :as ticket}]
    (if (and (identical? sink (:sink runtime)) (integer? slot) (<= first-slot slot last-slot))
      (observe-slot slot #(render-slot! runtime ticket))
      (render-slot! runtime ticket))))

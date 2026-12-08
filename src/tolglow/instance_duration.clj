(ns tolglow.instance-duration
  "How long a running launch keeps running, set after it started (#1433).

  {:op :instance/set-duration :instance-id id :duration {:bars 6}} makes the
  launch release that long from now: one beat, bar or phrase value, on the
  launch's own clock (a paused launch's time stands still) and meter, as a
  timed launch's duration runs. :duration nil clears it, and the launch runs
  until something ends it; a timed or one-shot launch becomes persistent.
  The engine releases any running launch whose duration timer is done,
  whatever its launch mode, so a held launch still ends on release too."
  (:require [afterglow.control.system :as system]
            [afterglow.time :as musical-time]))

(def operations #{:instance/set-duration})

(defn- refuse! [code message]
  (throw (ex-info message {:control/error code})))

(def ^:private units #{:beats :bars :phrases})

(defn- check-duration! [duration]
  (when-not (and (map? duration) (= 1 (count duration)) (contains? units (ffirst duration))
                 (empty? (musical-time/validate-duration duration)) (pos? (val (first duration))))
    (refuse! :invalid-duration "A launch duration is one positive beats, bars or phrases value")))

(defn set-duration
  "instance with duration (nil clears it) starting at clock, the launch's own."
  [instance duration clock]
  (if (nil? duration)
    (cond-> (dissoc instance :duration :duration-timer :duration-ms)
      (#{:timed :one-shot} (:launch-mode instance)) (assoc :launch-mode :persistent))
    (-> (dissoc instance :duration-ms)
        (assoc :duration duration
               :duration-timer (musical-time/start duration (assoc clock :meter (:timing-meter instance)))))))

(defn apply-operation
  "The :instance/set-duration domain operation."
  [model {:keys [instance-id duration time-ms]}]
  (let [instance (get-in model [:instances instance-id])]
    (when-not (= :running (:phase instance))
      (refuse! :unknown-instance "Only a running launch takes a duration"))
    (when (some? duration) (check-duration! duration))
    ;; The same duration again restarts it from now.
    (let [clock (system/private-clock instance (musical-time/frame-clock {:time-ms time-ms :transport (:transport model)}))
          updated (set-duration instance duration clock)]
      {:model (assoc-in model [:instances instance-id] updated)
       :result {:instance-id instance-id :duration duration}})))

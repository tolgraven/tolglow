(ns tolglow.studio.test-console
  "Record console output that a test provokes on purpose. The test run fails on
  any other console.warn or console.error (dev/studio-node-globals.cjs), so a
  green run has no unexplained warnings.")

(defn capturing
  "Call f with console.warn and console.error recorded instead of printed.
  Returns [result entries]; each entry is [level first-argument-as-string]."
  [f]
  (let [warn (.-warn js/console)
        error (.-error js/console)
        entries (atom [])
        record (fn [level] (fn [& args] (swap! entries conj [level (str (first args))])))]
    (set! (.-warn js/console) (record :warn))
    (set! (.-error js/console) (record :error))
    (try
      (let [result (f)] [result @entries])
      (finally
        (set! (.-warn js/console) warn)
        (set! (.-error js/console) error)))))

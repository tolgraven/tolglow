import sys
from pathlib import Path

file = Path(sys.argv[1])
original = len(sys.argv) > 2 and sys.argv[2] == "original"
text = file.read_text()
text = text.replace("[afterglow.control.codecs.push-2 :as push-2]", """[afterglow.control.codecs.push-2 :as push-2]
            [afterglow.control.devices.repl :as devices]
            [tolglow.surface.push-2 :as push-2-surface]""", 1)
text = text.replace("            transport display/transport\n            options", """            transport display/transport
            open-push-2 push-2-surface/connect!
            open-push-3 devices/open-push-3!
            confirm-load! host/confirm-load!
            release-registration (promise)
            replacement-opened (promise)
            receipts (atom [])
            defer-registration (fn [open options]
                                 (let [device (open options)]
                                   (when (= 2 @openings)
                                     (deliver replacement-opened true)
                                     (deref release-registration 12000 nil))
                                   device))
            options""", 1)
text = text.replace("(with-redefs [display/process-capture", """(with-redefs [push-2-surface/connect! (partial defer-registration open-push-2)
                        devices/open-push-3! (partial defer-registration open-push-3)
                        host/confirm-load! (fn [runtime saves confirmation device]
                                             (let [{:keys [receipt] :as reply} (confirm-load! runtime saves confirmation device)]
                                               (when receipt (swap! receipts conj receipt))
                                               reply))
                        display/process-capture""", 1)
anchor = '              (is (= [2 1] [@openings @closes]))\n'
start = text.index(anchor) + len(anchor)
finish = text.index('          (finally\n', start)
pending = """                (dotimes [_ 3] (expect! #(= :pending (checkpoint-status %))))
                (is (= previous-submissions (count @receipts)))
                (is (= (inc before) (:epoch (show/snapshot runtime))))
                (prn {:profile kind :case :waiting-for-registration :submissions (count @receipts)
                      :registered? (contains? @(:devices runtime) "captured") :opened @openings :closed @closes})
                (deliver release-registration true)
"""
if original:
    pending = """                (expect! #(= :pending (checkpoint-status %)))
                (expect! #(= :refused (checkpoint-status %)))
                (let [reply (deref (peek @receipts) 2500 nil)]
                  (is (= :stale-device-session (get-in reply [:details :code])))
                  (is (= (inc before) (:epoch (show/snapshot runtime))))
                  (prn {:profile kind :case :submitted-before-registration :reply reply
                        :registered? (contains? @(:devices runtime) "captured") :opened @openings :closed @closes}))
                (deliver release-registration true)
                (is (loop [attempts 100]
                      (if-let [fresh (get @(:devices runtime) "captured")]
                        (not (identical? device fresh))
                        (when (pos? attempts) (Thread/sleep 25) (recur (dec attempts))))))
                (press! 55)
                (expect! #(get-in % [:saved-show-catalog :preview]))
                (press! control)
                (expect! #(= :ready (checkpoint-status %)))
                (press! 104)
                (expect! #(= :pending (checkpoint-status %)))
"""
expected_submissions = "(+ 2 previous-submissions)" if original else "(inc previous-submissions)"
text = text[:start] + """              (is (true? (deref replacement-opened 2500 nil)))
              (is (not (contains? @(:devices runtime) "captured")))
              (old-input [0xb0 55 127])
              (old-input [0xb0 55 0])
              (expect! #(= :restored (checkpoint-status %)))
              (let [previous-submissions (count @receipts)]
                (press! 55)
                (expect! #(nil? (:saved-show-catalog %)))
                (press! 56)
                (expect! #(get-in % [:saved-show-catalog :rows 0]))
                (press! 20)
                (expect! #(get-in % [:saved-show-catalog :preview]))
                (press! control)
                (expect! #(= :ready (checkpoint-status %)))
                (press! 104)
""" + pending + f"""\
                (expect! #(= :restored (checkpoint-status %)))
                (is (= {expected_submissions} (count @receipts)))
                (is (= :accepted (:status (deref (peek @receipts) 2500 nil))))
                (is (= (+ before 2) (:epoch (show/snapshot runtime))))
                (is (= [3 2] [@openings @closes]))
                (prn {{:profile kind :case :submitted-after-registration :status (:status @(peek @receipts))
                      :epoch (:epoch (show/snapshot runtime)) :opened @openings :closed @closes}}))))
""" + text[finish:]
text = text.replace('          (finally\n            (show/stop! runtime)\n            (doseq [entry (reverse (file-seq directory))]', '''          (finally
            (deliver release-registration true)
            (show/stop! runtime)
            (doseq [entry (reverse (file-seq directory))]''', 1)
file.write_text(text)

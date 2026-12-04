(ns tolglow.qa.effect-selection-browser
  "Single-press exclusive Solo from the REPL and from Studio (#749), checked in
  both directions against one running show:

    $W/bin/repl run tolglow.qa.effect-selection-browser 18890 target/effect-selection-qa

  The show starts three demo cues with an additive Solo default. The REPL
  solos two of them, then sends one :mode :exclusive toggle; the browser
  script (dev/studio/effect-selection-browser-qa.mjs) must see only that
  card soloed. It then uses Exclusive once, Alt-click and a plain click in
  the production Studio build, and this namespace reads the committed
  selection back from show/snapshot. A captured Push 3 session on the same
  show checks Solo and Mute feedback before Studio takes over. Preview only:
  the MIDI transport and display sink are in memory and no output is armed."
  (:require [afterglow.control.devices.session :as session]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.show :as show]))

(defn- submit! [host payload]
  (let [ack (deref (show/submit! host :command (merge {:source {:adapter :repl :session-id "qa"}} payload)) 5000 ::timeout)]
    (when-not (= :accepted (:status ack)) (throw (ex-info "QA command failed" {:payload payload :ack ack})))
    ack))

(defn- soloed [host]
  (into [] (keep #(when (:soloed? %) (:id %))) (:instances (:effect-selection (show/snapshot host)))))

(defn- capture-push! [host ids toggle directory]
  (let [receiver (atom nil)
        display (atom nil)
        device (show/connect-device! host :push-3
                                     {:session-id "selection-qa" :user-mode? true :expression-mode :poly-aftertouch
                                      :schedule! nil
                                      :layout {:buttons {:solo {:channel 0 :controller 61}
                                                         :mute {:channel 0 :controller 60}}}
                                      :button-bindings {:solo :effect-selection/solo :mute :effect-selection/mute}
                                      :transport {:open! (fn [receive!] (reset! receiver receive!) :midi)
                                                  :send! (fn [_ _]) :close! (fn [_])}
                                      :display {:device :push-3 :input :view :open! (constantly :display)
                                                :render! (fn [_ view] (reset! display view)) :close! (fn [_])}})
        target (:instance-id @display)
        other (first (remove #{target} ids))
        press! (fn [cc] (@receiver [0xb0 cc 127]) (@receiver [0xb0 cc 0]))
        capture (fn [expected]
                  (session/refresh! device)
                  (when-not (= expected (:effect-selection @display))
                    (throw (ex-info "Push feedback differs from the committed selection" {:expected expected :view @display})))
                  (select-keys @display [:title :page :status :cue :master :bpm :instance-id :effect-selection]))]
    (try
      (when-not (contains? (set ids) target)
        (throw (ex-info "Push did not choose a launched effect" {:instance-id target})))
      (submit! host (toggle other :exclusive))
      (let [excluded (capture {:soloed? false :muted? false :suppressed-by :solo})
            _ (do (@receiver [0xb0 49 127]) (press! 61) (@receiver [0xb0 49 0]))
            solo (capture {:soloed? true :muted? false :suppressed-by nil})
            _ (press! 60)
            both (capture {:soloed? true :muted? true :suppressed-by :mute})]
        (when-not (= (set [target other]) (set (soloed host)))
          (throw (ex-info "Shift Solo did not add the Push target" {:selected (soloed host)})))
        (press! 60)
        (submit! host (toggle target))
        (submit! host (toggle other))
        (spit (io/file directory "push-views.json") (json/write-str [excluded solo both])))
      (finally (session/close! device true)))))

(defn -main [& [port directory]]
  (let [port (Long/parseLong (or port "18890"))
        directory (or directory "target/effect-selection-qa")
        host (app/start! {:init {:components [:show] :modules [:web-server]}
                          :show {:model (demo/model) :workspace-options nil :recovery false}
                          :web-server {:host "127.0.0.1" :port port}})
        origin (str "http://127.0.0.1:" (get-in host [:application :modules :web-server :port]))]
    (try
      (.mkdirs (io/file directory))
      (let [[a b c] (mapv #(:instance-id (submit! host {:op :cue/launch :cue-id % :launch {:mode :persistent}}))
                          [:ember :breathe :sweep])
            toggle (fn [id & [mode]] (cond-> {:op :effect-selection/toggle :control :solo :selector {:instance-ids [id]}}
                                       mode (assoc :mode mode)))]
        (submit! host {:op :effect-selection/configure :modes {:solo :additive}})
        (capture-push! host [a b c] toggle directory)
        (submit! host (toggle a))
        (submit! host (toggle c))
        (let [ack (submit! host (toggle b :exclusive))]
          (when-not (= [b] (:selected-instance-ids ack) (soloed host))
            (throw (ex-info "The REPL's exclusive Solo did not replace the selection" {:ack ack :soloed (soloed host)}))))
        (println "REPL: :mode :exclusive on" b "left Solo on" (soloed host))
        (let [{:keys [exit out err]} (shell/sh "node" "dev/studio/effect-selection-browser-qa.mjs" origin directory a b c)]
          (print out) (flush)
          (when-not (zero? exit)
            (binding [*out* *err*] (print err) (flush))
            (throw (ex-info "Effect selection browser check failed" {:error err}))))
        ;; The browser's last step was a plain click on c with the additive default after Alt-click on a.
        (let [final (soloed host)]
          (when-not (= (set [a c]) (set final))
            (throw (ex-info "The REPL does not see Studio's last selection" {:soloed final})))
          (when-not (= :additive (get-in (show/snapshot host) [:effect-selection :modes :solo]))
            (throw (ex-info "A one-action mode changed the Solo default" {})))
          (println "REPL: show/snapshot after the browser shows Solo on" final "with the default still :additive")))
      (finally (app/stop! host) (shutdown-agents)))))

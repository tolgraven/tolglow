(ns tolglow.qa.post-effects
  "Run the optimized Studio against the demo show with the #479 post-effects
  published: Moon, a muddy warm white, on every head, a colour guard over the
  right half and a held blackout cue for the left half. Studio stays in its
  default toggle launch mode. `dev/studio/post-effects-qa.mjs` holds and
  releases a blackout pad even when a show edit removes its row, edits a
  filter from Studio and the REPL, opens the Compose presets and saves
  screenshots. Arguments: screenshot directory and an optional port (0 picks
  one). Preview only: no output is armed."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [tolglow.application :as app]
            [tolglow.demo :as demo]
            [tolglow.effects.post :as post]
            [tolglow.show :as show]))

(def left [:head-1 :head-2 :head-3 :head-4])

(def right [:head-5 :head-6 :head-7 :head-8])

(def ^:private effect-only-cell [2 7])

(defn model []
  (let [guard (post/color-guard :guard {:defaults {:min-saturation 0.75}})
        blackout (post/group-blackout :blackout)
        left-ids (set left)]
    (-> (demo/model)
        (assoc-in [:registry :effects :guard] guard)
        (assoc-in [:registry :effects :blackout] blackout)
        (assoc-in [:registry :cues :guard] {:id :guard :version 1 :name "Colour guard" :effect-id :guard
                                            :priority 900 :selector {:fixture-ids right} :swatch "#d9a441"})
        (assoc-in [:registry :cues :left-out] (post/blackout-cue :left-out :blackout {:fixture-ids left}
                                                                 :name "Left blackout"))
        (assoc-in [:registry :cues :effect-only-out] {:id :effect-only-out :version 1 :name "Effect-only blackout"
                                                   :effect-id :blackout :selector {:fixture-ids left}})
        (update-in [:rig :fixtures] (fn [fixtures]
                                    (mapv #(cond-> % (left-ids (:id %)) (update :groups (fnil conj []) :blackout-side))
                                          fixtures)))
        (assoc-in [:settings :output-response] {:enabled? true :groups {:blackout-side {:release {:ms 2500}}}})
        (assoc-in [:pages :main :cells [0 3]] :left-out)
        (assoc-in [:pages :main :cells [1 3]] :guard)
        (assoc-in [:pages :main :cells effect-only-cell] :effect-only-out))))

(defn- operator-command! [host command]
  (let [ack (deref (show/submit! host (assoc command :source {:adapter :repl :session-id "post-effects-qa"})) 5000 {})]
    (when-not (= :accepted (:status ack)) (throw (ex-info "Post-effects QA command was refused" {:command command :ack ack})))
    ack))

(defn- await-browser-request! [browser ^java.io.File request action]
  (loop [attempt 0]
    (cond
      (.isFile request) (action)
      (realized? browser) nil
      (< attempt 1800) (do (Thread/sleep 50) (recur (inc attempt)))
      :else (throw (ex-info "Studio did not request the show edit" {:request (.getName request)})))))

(defn -main [& [directory port]]
  (let [host (app/start! {:init {:components [:show] :modules [:web-server]}
                          :show {:model (model) :workspace-options nil :recovery false}
                          :web-server {:host "127.0.0.1" :port (Long/parseLong (or port "0"))}})
        origin (str "http://127.0.0.1:" (get-in host [:application :modules :web-server :port]))
        directory (or directory "target/post-effects")
        remove-row (io/file directory (str (random-uuid) ".remove-row"))
        repl-edit (io/file directory (str (random-uuid) ".repl-edit"))]
    (try
      (.mkdirs (io/file directory))
      (operator-command! host {:op :cue/launch :cue-id :moon :launch {:mode :persistent}})
      (let [guard-id (:instance-id (operator-command! host {:op :cue/launch :cue-id :guard :launch {:mode :persistent}}))
            browser (future (shell/sh "node" "dev/studio/post-effects-qa.mjs" origin directory
                                      (.getPath remove-row) (.getPath repl-edit)))]
        (await-browser-request! browser remove-row
          #(let [page (get-in @(:state host) [:model :pages :main])]
             (operator-command! host {:op :page/put :page (update page :cells dissoc effect-only-cell)})))
        (await-browser-request! browser repl-edit
          #(operator-command! host {:op :param/set :instance-id guard-id :param :min-saturation :value 0.75}))
        (let [{:keys [exit out err]} (deref browser 45000 {:err "Browser did not exit after REPL edit"})]
          (print out) (flush)
          (when-not (= 0 exit)
            (binding [*out* *err*] (print err) (flush))
            (throw (ex-info "Post-effect browser check failed" {:error err})))))
      (finally
        (io/delete-file remove-row true)
        (io/delete-file repl-edit true)
        (app/stop! host)
        (shutdown-agents)))))

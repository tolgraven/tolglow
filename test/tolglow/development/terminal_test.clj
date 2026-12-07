(ns tolglow.development.terminal-test
  (:require [clojure.test :refer :all]
            [clojure.java.io :as io]
            [tolglow.development.terminal :as terminal]
            [tolglow.development.workspace :as workspace]
            [tolglow.development.workspace-test :as fixtures])
  (:import [java.nio.file Path]))

(deftest construction-and-status-do-not-start-a-process-or-resolve-workspaces
  (let [calls (atom 0) manager (terminal/create-manager {:resolve-workspace #(do (swap! calls inc) %)
                                                       :docker "/definitely/not/a/docker/executable"})]
    (is (= "tolglow-dev:local" (:image (terminal/status manager))))
    (is (= :none (:network (terminal/status manager))))
    (is (empty? (:pending-containers (terminal/status manager))))
    (is (zero? @calls))
    (is (= {:closed? true} (terminal/close! manager)))))

(deftest invalid-input-and-unowned-directories-fail-before-process-execution
  (let [manager (terminal/create-manager {:resolve-workspace (fn [id] {:workspace-id id :workspace-root "/tmp" :repositories {}})
                                          :docker "/definitely/not/a/docker/executable"})]
    (try
      (is (thrown? clojure.lang.ExceptionInfo ((terminal/runner manager) {:argv ["echo" "x"] :workspace-id "valid"
                                                                        :workspace-root "/etc" :cwd "/etc" :timeout-ms 1000 :max-output-bytes 100})))
      (finally (terminal/close! manager)))))

(defn- eventually [predicate]
  (let [deadline (+ (System/nanoTime) 5000000000)]
    (loop []
      (if (predicate) true
          (if (> (System/nanoTime) deadline) false
              (do (Thread/sleep 10) (recur)))))))

(defn- with-delayed-docker [options f]
  ;; A real executable is the process-boundary fixture. It deliberately keeps
  ;; create alive after caller cancellation, like the VFS daemon does; production
  ;; lifecycle/thread/argv/resource code remains unchanged.
  (fixtures/with-workspace {}
    (fn [{:keys [manager root] :as fixture}]
      (workspace/create! manager {:id "delayed"})
      (let [script (.resolve ^Path root "docker-fixture")
            started (.toFile (.resolve ^Path root "create-started"))
            allow (.toFile (.resolve ^Path root "allow-create"))
            operations (.toFile (.resolve ^Path root "operations"))
            _ (spit (str script)
                    (str "#!/usr/bin/python3\nimport pathlib,sys,time,os\np=pathlib.Path(__file__).parent\na=sys.argv[1:]\n"
                         "def record(s):\n with (p/'operations').open('a') as f: f.write(s+'\\n')\n"
                         "if a[:2]==['image','inspect']:\n print('fixture-image');sys.exit(0)\n"
                         "if a[0]=='create':\n n=a[a.index('--name')+1];(p/'create-started').write_text(n)\n"
                         " while not (p/'allow-create').exists(): time.sleep(.01)\n"
                         " (p/n).write_text('owned');record('created');print(n)\n"
                         "elif a[0]=='rm':\n n=a[-1];record('removed' if (p/n).exists() else 'premature-remove');(p/n).unlink(missing_ok=True)\n"
                         "elif a[0]=='start':\n record('started');print('executed')\n"
                         "else: sys.exit(2)\n"))
            _ (.setExecutable (.toFile script) true)
            term (terminal/create-manager (merge {:resolve-workspace #(workspace/runtime-paths manager %)
                                                   :docker (str script)} options))
            paths (workspace/runtime-paths manager "delayed")
            request {:workspace-id "delayed" :workspace-root (:workspace-root paths)
                     :cwd (get-in paths [:repositories :tolglow :path]) :argv ["true"]
                     :timeout-ms 500 :max-output-bytes 1024}]
        (try (f (assoc fixture :terminal term :request request :started started :allow allow :operations operations))
             (finally (spit allow "finish") (terminal/close! term)
                      (is (eventually #(empty? (:pending-containers (terminal/status term)))))))))))

(deftest cancellation-during-create-keeps-ownership-until-late-container-is-removed
  (with-delayed-docker {}
    (fn [{:keys [terminal request started allow operations]}]
      (let [result (promise)
            worker (Thread. (fn [] (try (deliver result ((terminal/runner terminal) request))
                                       (catch InterruptedException _ (deliver result :interrupted)))))]
        (.start worker)
        (is (eventually #(.exists started)))
        (.interrupt worker)
        (is (= :interrupted (deref result 1000 :timeout)))
        (is (= :creating (:phase (first (:pending-containers (terminal/status terminal))))))
        (is (not (.exists operations)))
        (spit allow "finish")
        (is (eventually #(empty? (:pending-containers (terminal/status terminal)))))
        (is (= ["created" "removed"] (clojure.string/split-lines (slurp operations))))
        (.join worker 1000)
        (is (not (.isAlive worker)))))))

(deftest creation-timeout-does-not-discard-its-outstanding-cleanup
  (with-delayed-docker {:create-timeout-ms 50}
    (fn [{:keys [terminal request started allow operations]}]
      (let [error (try ((terminal/runner terminal) request) (catch clojure.lang.ExceptionInfo error error))]
        (is (= :create-timeout (:terminal/error (ex-data error))))
        (is (eventually #(.exists started)))
        (is (= 1 (count (:pending-containers (terminal/status terminal)))))
        (is (not (.exists operations)))
        (spit allow "finish")
        (is (eventually #(empty? (:pending-containers (terminal/status terminal)))))
        (is (= ["created" "removed"] (clojure.string/split-lines (slurp operations))))))))

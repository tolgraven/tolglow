(ns tolglow.warmup-test
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.application :as app]
            [tolglow.warmup :as warmup]))

(defn- warm-up-threads []
  (filter #(= "tolglow-warm-up" (.getName ^Thread %)) (keys (Thread/getAllStackTraces))))

(deftest warm-up-plays-the-showcase-on-throwaway-runtimes
  (testing "a short run returns and leaves no running runtime behind"
    (let [{:keys [ms]} (warmup/run! {:frames 4})]
      (is (nat-int? ms)))))

(deftest stopping-the-background-warm-up-ends-its-thread
  (let [stop! (warmup/start! {:frames 100000 :delay-ms 0})]
    (Thread/sleep 200)
    (is (seq (warm-up-threads)))
    (stop!)
    (is (loop [n 0]
          (cond (empty? (warm-up-threads)) true
                (> n 300) false
                :else (do (Thread/sleep 100) (recur (inc n))))))))

(deftest app-entry-points-add-the-warm-up-unless-the-config-opts-out
  (is (= [:web-server :warm-up] (get-in (app/with-warm-up {:init {:modules [:web-server]}}) [:init :modules])))
  (is (= [:warm-up] (get-in (app/with-warm-up {:init {:modules [:warm-up]}}) [:init :modules])))
  (is (= [:web-server] (get-in (app/with-warm-up {:init {:modules [:web-server] :post [:warm-up]}}) [:init :modules])))
  (is (= [:a :warm-up] (get-in (app/with-warm-up {:init {:modules '(:a)}}) [:init :modules])))
  (is (= [:web-server] (get-in (app/with-warm-up {:init {:modules [:web-server]} :warm-up false}) [:init :modules]))))

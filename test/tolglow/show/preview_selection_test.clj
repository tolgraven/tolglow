(ns tolglow.show.preview-selection-test
  "The primitive preview selection picks exactly what the boxed
  PriorityQueue selection it replaced picked (tolglow#298)."
  (:require [clojure.test :refer [deftest is testing]]
            [tolglow.show.preview :as preview])
  (:import [java.util PriorityQueue Random]))

(defn- consider! [^PriorityQueue candidates limit level tie i]
  (let [full? (= limit (.size candidates))
        weakest (when full? (.peek candidates))]
    (when (or (not full?) (> level (double (first weakest)))
              (and (== level (double (first weakest))) (> tie (long (nth weakest 1)))))
      (when full? (.poll candidates))
      (.add candidates [level tie i]))))

(defn- reference-indices
  "The selection as written before tolglow#298, scoring with boxed entries."
  [order score]
  (if (<= (count order) 16)
    (range (count order))
    (let [active (PriorityQueue.) fixed (PriorityQueue.)]
      (dotimes [i (count order)]
        (let [id (nth order i)
              level (double (score i id))]
          (when (pos? level)
            (let [tie (hash id)]
              (consider! active 128 level tie i)
              (when (<= level 1.0) (consider! fixed 16 level tie i))))))
      (let [lit (if (= 128 (.size active))
                  (into #{} (comp (map peek) (distinct) (take 128))
                        (concat fixed (sort #(compare %2 %1) active)))
                  (into #{} (map peek) active))]
        (if (< (count lit) 16)
          (into lit (take (- 16 (count lit)) (remove lit (range 16))))
          lit)))))

(def ^:private selection @#'preview/preview-indices)

(defn- scores
  "Levels drawn from a few shapes: dark, coarse steps that tie often, fixed
  emitters (<= 1) and movers (> 2)."
  [^Random random n shape]
  (vec (repeatedly n #(case shape
                        :sparse (if (< (.nextDouble random) 0.9) 0.0 (.nextDouble random))
                        :ties (* 0.25 (.nextInt random 5))
                        :movers (if (< (.nextDouble random) 0.5) (+ 2.0 (* 0.5 (.nextInt random 3)))
                                    (* 0.5 (.nextInt random 3)))
                        :mixed (let [r (.nextDouble random)]
                                 (cond (< r 0.2) 0.0 (< r 0.6) (.nextDouble random)
                                       :else (+ 2.0 (.nextDouble random))))))))

(deftest primitive-selection-matches-the-boxed-selection
  (let [random (Random. 298)]
    (doseq [n [0 1 16 17 100 127 128 129 144 500 2000 10000]
            shape [:sparse :ties :movers :mixed]
            ids [:keywords :colliding]]
      (testing [n shape ids]
        (let [levels (scores random n shape)
              ;; Seven hashes for every ID: equal [level tie] entries are common.
              order (case ids
                      :keywords (mapv #(keyword (str "t" %)) (range n))
                      :colliding (mapv #(let [h (mod % 7)] (reify Object (hashCode [_] h))) (range n)))
              score (fn ^double [^long i _] (double (nth levels i)))]
          (is (= (set (reference-indices order score)) (set (selection order score)))))))))

(deftest an-ordinary-score-fn-still-selects
  (let [order (mapv #(keyword (str "t" %)) (range 300))
        score (fn [i _] (if (even? i) (/ i 300.0) 0))]
    (is (= (set (reference-indices order score)) (set (selection order score))))))

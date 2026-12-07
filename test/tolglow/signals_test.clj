(ns tolglow.signals-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [afterglow.render.ir :as ir]
            [tolglow.signals :as signals]
            [tolglow.effects :as fx]
            [tolglow.effects-test :as recipes]
            [tolglow.compiler :as compiler]
            [tolglow.compiler.batch :as batch]))

(defn near? [expected actual tolerance]
  (< (Math/abs (- (double expected) (double actual))) tolerance))

(deftest builtin-registry-and-pinned-history-survive-edn-reload
  (let [initial (signals/new-registry)
        source (pr-str initial)
        restored (signals/validate-registry (edn/read-string source))
        original (get-in initial [:waveforms :sine])
        changed (assoc original :version 2 :expression (fx/constant 0.25))
        revised (signals/publish restored changed)]
    (is (= initial restored))
    (is (= #{:sine :triangle :saw :pulse :adsr} (set (keys (:waveforms restored)))))
    (is (every? empty? (map signals/validate-waveform (vals (:waveforms restored)))))
    (is (identical? revised (signals/publish revised changed)))
    (is (= original (get-in revised [:versions [:sine 1]])))
    (is (= revised (signals/validate-registry (edn/read-string (pr-str revised)))))
    (is (near? 1.0 (get-in (signals/preview revised :sine {:version 1 :samples 5}) [:samples 1 :value]) 1.0e-12))
    (is (= 0.25 (get-in (signals/preview revised :sine {:samples 5}) [:samples 1 :value])))
    (is (thrown? clojure.lang.ExceptionInfo (signals/publish revised (assoc original :name "Changed old revision"))))))

(deftest sine-derived-channels-match-analytic-cycle-domain-values
  (let [result (signals/preview (signals/new-registry) :sine {:samples 5 :window 1.0e-4 :angle-span-deg 180})
        curvature (* 2 Math/PI Math/PI)]
    (doseq [[row value slope jagginess]
            (map vector (:samples result) [0.5 1 0.5 0 0.5]
                 [Math/PI 0 (- Math/PI) 0 Math/PI] [0 curvature 0 curvature 0])]
      (is (near? value (:value row) 1.0e-10))
      (is (near? slope (:slope row) 1.0e-5))
      (is (near? (* 180 slope) (:angular-velocity row) 1.0e-3))
      (is (near? jagginess (:jagginess row) 1.0e-4)))
    (is (= :amplitude-per-cycle (get-in result [:units :slope])))
    (is (= :degrees-per-cycle (get-in result [:units :angular-velocity])))
    (is (= :amplitude-per-cycle-squared (get-in result [:units :jagginess])))))

(deftest pulse-discontinuities-are-visible-window-dependent-values
  (let [state (signals/new-registry)
        result (signals/preview state :pulse {:samples 3 :window (/ 1.0 128.0)})
        narrower (signals/preview state :pulse {:samples 3 :window (/ 1.0 256.0)})]
    (is (= [1.0 0.0 1.0] (mapv :value (:samples result))))
    (is (= [64.0 -64.0 64.0] (mapv :slope (:samples result))))
    (is (= [16384.0 16384.0 16384.0] (mapv :jagginess (:samples result))))
    (is (= [128.0 -128.0 128.0] (mapv :slope (:samples narrower))))
    (is (= [0.0 0.0 0.0]
           (mapv :value (:samples (signals/preview state :pulse {:samples 3 :params {:duty 0.0}})))))
    (is (= [1.0 1.0 1.0]
           (mapv :value (:samples (signals/preview state :pulse {:samples 3 :params {:duty 1.0}})))))))

(deftest pulse-edge-time-preserves-width-and-pinned-history
  (let [state (signals/new-registry)
        values (fn [opts]
                 (mapv :value (:samples (signals/preview state :pulse (assoc opts :samples 17)))))
        soft {:params {:duty 1/4 :slope 1/2}}
        ;; Edge length is 1/8 cycle. Sample every 1/16 cycle.
        cycle (values soft)]
    (is (= 2 (get-in state [:waveforms :pulse :version])))
    (is (= #{:duty} (set (keys (get-in state [:versions [:pulse 1] :params])))))
    (is (= [0.0 0.5 1.0 1.0 1.0 0.5 0.0] (subvec cycle 0 7)))
    (is (every? zero? (subvec cycle 7)))
    (is (= cycle (values (assoc soft :start-phase -3))))
    (is (== 1/4 (/ (reduce + (pop cycle)) 16)))
    (doseq [duty [0 1/4 1/2 1]]
      (is (= (values {:version 1 :params {:duty duty}})
             (values {:params {:duty duty :slope 0}}))))
    (doseq [duty [0 1]]
      (is (every? #(== duty %) (values {:params {:duty duty :slope 1}}))))
    (is (thrown? clojure.lang.ExceptionInfo (values {:params {:slope 2}})))))

(deftest dynamically-driven-pulse-inputs-match-fixed-controls
  (let [registry (signals/new-registry)
        phase (fx/param :phase)
        evaluator (fn [inputs]
                    (ir/compile-expression
                     (signals/sample registry :pulse {:phase phase :params inputs})))
        dynamic (evaluator {:duty (fx/param :d) :slope (fx/param :s)})]
    (doseq [width [0.0 1/8 1/2 7/8 1.0]
            slope [0.0 Double/MIN_VALUE 1/3 1.0]
            :let [fixed (evaluator {:duty width :slope slope})]
            p [(- Double/MIN_VALUE) -0.5 0.0 0.125 0.5 (Math/nextDown 1.0) 2.0]
            :let [inputs {:params {:phase p :d width :s slope}}]]
      (is (== (fixed inputs) (dynamic inputs)) (str [width slope p])))))

(deftest folded-pulse-divisors-remain-representable-in-glsl
  (let [params {:duty 1.0e-25 :slope 1.0e-25}
        expression (signals/sample (signals/new-registry) :pulse
                                   {:phase (fx/param :p) :params params})
        nodes (tree-seq :args :args expression)
        denominators (for [{:keys [op args]} nodes :when (= op :divide)] (second args))]
    (is (seq denominators))
    (is (every? #(or (not= :const (:op %)) (>= (:value %) Float/MIN_NORMAL)) denominators))
    (is (== 0.5 ((ir/compile-expression expression) {:params {:p (* 0.5 1.0e-25 1.0e-25)}})))))

(deftest subnormal-pulse-edges-keep-a-normal-divisor-on-the-plateau
  (let [registry (signals/new-registry)
        inputs {:duty 0.25 :slope 1.0e-40}
        context {:params (assoc inputs :p 0.125)}]
    (doseq [params [inputs {:duty (fx/param :duty) :slope (fx/param :slope)}]]
      (let [expr (signals/sample registry :pulse {:phase (fx/param :p) :params params})
            divisors (for [node (tree-seq :args :args expr) :when (= :divide (:op node))]
                       ((ir/compile-expression (second (:args node))) context))]
        (is (seq divisors))
        (is (every? #(>= % Float/MIN_NORMAL) divisors))
        (is (== 1.0 ((ir/compile-expression expr) context)))))))

(deftest custom-waveforms-compose-by-lowering-existing-templates
  (let [initial (signals/new-registry)
        body (fx/multiply (signals/sample initial :sine {:phase (fx/param signals/phase-input)})
                          (signals/sample initial :triangle {:phase (fx/param signals/phase-input)}))
        definition {:id :rounded :version 1 :name "Rounded triangle" :category :composite
                    :range [0.0 1.0] :params {} :expression body}
        state (signals/publish initial definition)
        output (signals/preview state :rounded {:samples 5})]
    (is (empty? (signals/validate-waveform definition)))
    (is (= definition (get-in (signals/validate-registry (edn/read-string (pr-str state))) [:waveforms :rounded])))
    (doseq [[expected sample] (map vector [0.0 0.5 0.5 0.0 0.0] (:samples output))]
      (is (near? expected (:value sample) 1.0e-10)))))

(deftest selector-schema-and-boundaries-execute-through-the-real-typed-compiler
  (let [state (signals/new-registry) choices [:sine :triangle :saw :pulse]
        schema (signals/selector-schema state choices {:default-id :triangle})
        pinned (:choices schema)
        signal (signals/select-waveform state (fx/param :waveform) pinned {:phase (fx/cycles {:beats 4})})
        definition (fx/effect :selected {:params {:waveform schema}} (fx/intensity signal))
        scalar (compiler/compile-effect definition)
        typed (batch/compile-effect definition recipes/fixtures)]
    (is (= :waveform-selector (:semantic/type schema)))
    (is (= ["Sine" "Triangle" "Saw" "Pulse"] (mapv :label (:choices schema))))
    (is (= 1.0 (:default schema)))
    (is (= :slide (:control/axis schema)))
    (is (= :batch (:backend (meta typed))))
    (doseq [[index expected] [[0.0 (+ 0.5 (/ (Math/sqrt 2) 4))]
                              [0.49 (+ 0.5 (/ (Math/sqrt 2) 4))]
                              [0.5 0.25] [1.49 0.25] [1.5 0.125] [2.49 0.125] [2.5 1.0] [3.0 1.0]]]
      (let [input (assoc-in (recipes/context 0.5) [:instance :params :waveform] index)
            actual (recipes/frame typed input) expected-frame (recipes/frame scalar input)]
        (is (near? expected (get-in actual [:values :left :dimmer]) 1.0e-10))
        (is (= (recipes/frame-bytes expected-frame) (recipes/frame-bytes actual)))
        (is (= [:batch] (mapv :kind (:contributions (typed input)))))))
    (let [preview (signals/preview state {:selector 1.5 :choices pinned} {:samples 5})]
      (is (= [0.0 0.25 0.5 0.75 0.0] (mapv :value (:samples preview)))))))

(deftest derived-channels-compose-into-other-numeric-fixture-outputs
  (let [state (signals/new-registry)
        channels (signals/channels state :sine {:phase (fx/cycles {:bars 1}) :window 1.0e-4})
        definition (fx/effect :derived {}
                     (fx/color [0.5 0.02 0.15])
                     (fx/intensity (fx/add 0.5 (fx/multiply 0.1 (:slope channels))))
                     (fx/zoom (fx/multiply 0.02 (:jagginess channels)))
                     (fx/focus (fx/multiply 0.0001 {:op :abs :args [(:angular-velocity channels)]})))
        typed (batch/compile-effect definition recipes/fixtures)
        scalar (compiler/compile-effect definition)
        input (recipes/context 1.0)
        output (recipes/frame typed input)]
    (is (= :batch (:backend (meta typed))))
    (is (= [:batch] (mapv :kind (:contributions (typed input)))))
    (is (near? 0.5 (get-in output [:values :left :dimmer]) 1.0e-9))
    (is (near? (* 0.04 Math/PI Math/PI) (get-in output [:values :left :zoom]) 1.0e-5))
    (is (near? 0.0 (get-in output [:values :left :focus]) 1.0e-9))
    (is (= (recipes/frame-bytes (recipes/frame scalar input)) (recipes/frame-bytes output)))))

(deftest selector-metadata-preserves-per-choice-bindings-for-authoring-and-preview
  (let [state (signals/new-registry)
        schema (signals/selector-schema state [:sine {:id :pulse :params {:duty 0.25}}])
        restored (edn/read-string (pr-str schema))
        preview (signals/preview state {:selector 1 :choices (:choices restored)} {:samples 5})
        expression-schema (signals/selector-schema state [{:id :pulse :params {:duty (fx/param :width)}}])]
    (is (= schema restored))
    (is (= {:duty 0.25} (get-in restored [:choices 1 :params])))
    (is (= [1.0 0.0 0.0 0.0 1.0] (mapv :value (:samples preview))))
    (is (= {:duty (fx/param :width)} (get-in expression-schema [:choices 0 :params])))))

(deftest invalid-registry-templates-and-preview-bounds-reject-with-paths
  (let [state (signals/new-registry) sine (get-in state [:waveforms :sine])]
    (doseq [definition [(assoc sine :expression {:op :time})
                        (assoc sine :expression (fx/param :missing))
                        (assoc sine :params nil)
                        (assoc sine :params {signals/phase-input (fx/parameter 0.0)})
                        (assoc sine :expression (fx/constant [0 1 0]))
                        (assoc sine :callback (fn [] :not-data))]]
      (is (seq (signals/validate-waveform definition)))
      (is (thrown? clojure.lang.ExceptionInfo (signals/publish state definition))))
    (doseq [action [(fn [] (signals/preview state :sine {:samples 2049}))
                    (fn [] (signals/preview state :sine {:cycles 0}))
                    (fn [] (signals/preview state :sine {:window 0}))
                    (fn [] (signals/preview state :pulse {:params {:duty 2}}))
                    (fn [] (signals/select-waveform state 0 (vec (repeat 17 :sine)) {}))
                    (fn [] (signals/selector-schema state [:sine] {:default-id :pulse}))
                    (fn [] (signals/sample state :sine {:channel :unknown}))
                    (fn [] (signals/validate-registry (assoc-in state [:waveforms :sine :name] "Altered history")))]]
      (is (seq (try (action) nil (catch clojure.lang.ExceptionInfo error (:errors (ex-data error)))))))))

(deftest adsr-rises-decays-holds-and-releases-within-one-cycle
  (let [state (signals/new-registry)
        values (fn [params] (mapv :value (:samples (signals/preview state :adsr {:samples 17 :params params}))))
        ;; Sample every 1/16 cycle: attack 1/8, decay 1/8 to 0.5, release 1/4.
        cycle (values {:attack 1/8 :decay 1/8 :sustain 1/2 :release 1/4})]
    (is (every? empty? [(signals/validate-waveform (get-in state [:waveforms :adsr]))]))
    (is (= [0.0 0.5 1.0 0.75 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.5 0.375 0.25 0.125 0.0]
           (mapv #(/ (Math/round (* 1000.0 (double %))) 1000.0) cycle)))
    (testing "zero-width stages become steps and the whole cycle stays in range"
      (let [square (values {:attack 0 :decay 0 :sustain 1 :release 0})]
        (is (every? #(<= 0.0 % 1.0) square))
        (is (= 1.0 (nth square 8)))))))

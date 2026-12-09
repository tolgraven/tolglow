(ns tolglow.studio.material-designer-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [re-frame.db :as rf-db]
            [re-frame.interceptor :as interceptor]
            [re-frame.registrar :as registrar]
            [tolglow.studio.material-designer :as designer]))

(deftest shared-material-ids-have-stable-typed-identities
  (is (= :venue/shimmer (designer/material-id "venue/shimmer")))
  (is (= :ripple (designer/material-id "ripple")))
  (doseq [text ["" ":ripple" "venue/" "a/b/c" "bad name" nil]]
    (is (nil? (designer/material-id text)))))

(deftest canvas-pixels-preserve-the-sampled-colour-channels
  (is (= [1 2 3 255 4 5 6 255] (designer/rgba [[1 2 3] [4 5 6]]))))

;; The registered handlers, with their I/O left unapplied.
(defn- transition [db event]
  (reset! rf-db/app-db db)
  (:effects (interceptor/execute event (remove #(= :do-fx (:id %)) (registrar/get-handler :event (first event))))))

(def ^:private at [:ui ::designer/designer])

(def ^:private show {:runtime-id "r" :show-id "s" :epoch 1})

(def ^:private water {:name "Water" :mode :multiply})

(def ^:private template {:name "Through water" :mode :multiply})

(defn- holding
  "A Studio whose designer holds the saved material `:water`, with `changes`."
  [changes]
  {:show show
   :ui {::designer/designer (merge {:owner show :id "water" :expected water :origin water :draft water
                                    :materials {:water water} :presets {:optics/through-water template}}
                                   changes)}})

(defn- reload [db fresh? materials]
  (let [asked (:db (transition db [::designer/open fresh?]))]
    (get-in (transition asked [::designer/loaded (get-in asked (conj at :load-token))
                               {:materials materials :presets {:optics/through-water template}}])
            (into [:db] at))))

(deftest a-material-removed-elsewhere-becomes-a-new-one
  (let [edited (assoc water :name "Deep water")
        form (reload (holding {:draft edited}) false {})]
    (is (= edited (:draft form)) "the edit stays")
    (is (nil? (:expected form)) "Save sends no version to be refused for")
    (is (= "water" (:id form)))
    (is (re-find #"removed from the show" (:notice form)))))

(deftest reload-library-takes-the-show's-copy
  (let [theirs (assoc water :name "Their water")
        mine (assoc water :name "My water")]
    (testing "asked for: the show's copy replaces an edit"
      (let [form (reload (holding {:draft mine}) true {:water theirs})]
        (is (= theirs (:draft form)))
        (is (= theirs (:expected form)))))
    (testing "coming back to the list keeps an edit"
      (let [form (reload (holding {:draft mine}) false {:water theirs})]
        (is (= mine (:draft form)))
        (is (= water (:expected form)))))
    (testing "a save whose reply was lost: the show has it, the next save builds on it"
      (let [form (reload (holding {:draft mine :write-token "lost"}) true {:water mine})]
        (is (= mine (:expected form)))
        (is (nil? (:write-token form)) "the form is usable again")))))

(deftest a-reply-for-a-material-no-longer-shown-leaves-the-designer
  (let [other {:name "Smoke" :mode :multiply}
        db (holding {:id "smoke" :expected other :origin other :draft (assoc other :name "Thick smoke")
                     :materials {:water water :smoke other} :write-token "t"})
        saved (assoc water :name "Saved water")
        form (get-in (transition db [::designer/written "t" :water saved {:status :accepted}]) (into [:db] at))]
    (is (= "Thick smoke" (get-in form [:draft :name])) "what is being edited stays")
    (is (= saved (get-in form [:materials :water])) "the list has the save")
    (is (nil? (:write-token form)))))

(deftest new-shows-the-new-material-already-started
  (let [started {:id "mist" :expected nil :origin template :draft (assoc template :name "Mist")}]
    (is (nil? (:db (transition (holding started) [::designer/new]))) "an edited new material is kept")
    (is (= template (get-in (transition (holding {}) [::designer/new]) (into [:db] (conj at :draft))))
        "from a saved material, New starts from the template")))

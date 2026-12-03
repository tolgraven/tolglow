(ns tolglow.studio.zoom-preferences-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.zoom-preferences :as zoom]))

(def source :qa/spot)

(def target "qa/spot")

(def pair [source target])

(def footprint-order [:preserve-footprint :preserve-degrees :fixed-beam])

(def scope [:server-projection :view :settings :capability-substitution])

(def show-owner {:runtime-id "original-runtime" :show-id :current-show :epoch 5})

(def base {:connection {:connected? true}
           :server-projection {:view (assoc show-owner :revision 4
                                              :fixture-types [{:id source :name "Spot"}]
                                              :rig {:fixtures [{:id :target :fixture-type-id target}]})}})

(def selected (-> base (zoom/select-type 0 (pr-str source)) (zoom/select-type 1 (pr-str target))))

(defn saved [db order revision]
  (-> db
      (assoc-in scope {:schema "xrig-rules/1" :overrides (if order {pair {:zoom order}} {})})
      (assoc-in [:server-projection :view :revision] revision)))

(deftest selects-exact-types-and-keeps-the-built-in-order
  (is (= #{source target} (set (map :id (zoom/type-options base)))))
  (is (= pair (:pair (zoom/model selected))))
  (is (= zoom/default-order (:order (zoom/model selected))))
  (is (nil? (zoom/save selected :save "noop")))
  (is (nil? (zoom/save selected :clear "noop")))
  (is (= selected (zoom/move selected :preserve-degrees -1)))
  (is (= selected (zoom/move selected :fixed-beam 1)))
  (let [with-archived (assoc-in base scope {:overrides {["unpatched" :legacy] {:zoom footprint-order}}})]
    (is (= #{source target "unpatched" :legacy} (set (map :id (zoom/type-options with-archived)))))))

(deftest sends-the-owner-edit-and-shows-only-committed-settings
  (let [draft (zoom/move selected :preserve-footprint -1)
        {{:keys [body path typed?]} :studio/http pending :db} (zoom/save draft :save "edit")
        acked (zoom/receipt pending show-owner "edit" 5 nil)
        committed (saved acked footprint-order 5)
        {{clear-body :body} :studio/http clearing :db} (zoom/save committed :clear "clear")]
    (is (= footprint-order (:order (zoom/model draft))))
    (is (= ["/api/settings" true] [path typed?]))
    (is (= {:scope :capability-substitution :runtime-id "original-runtime" :expected-epoch 5
            :values {:fixture-pair pair :attribute :zoom :order footprint-order :expected-order nil}} body))
    (is (:pending? (zoom/model pending)))
    (is (:pending? (zoom/model acked)))
    (is (nil? (:saved (zoom/model acked))))
    (is (= footprint-order (:order (zoom/model acked))))
    (is (not (:pending? (zoom/model committed))))
    (is (= footprint-order (:saved (zoom/model committed))))
    (is (= {:fixture-pair pair :attribute :zoom :order nil :expected-order footprint-order}
           (:values clear-body)))
    (is (= zoom/default-order
           (:order (zoom/model (saved (zoom/receipt clearing show-owner "clear" 6 nil) nil 6)))))
    (is (nil? (zoom/save (assoc-in draft [:connection :connected?] false) :save "offline")))))

(deftest rejects-stale-acks-and-reads-repl-edits-while-open
  (let [draft (zoom/move selected :preserve-footprint -1)
        pending (:db (zoom/save draft :save "current"))
        replacement (assoc-in pending [:server-projection :view :epoch] 6)
        failed (zoom/receipt pending show-owner "current" nil "Show rejected the edit")
        repl-order [:fixed-beam :preserve-degrees :preserve-footprint]
        repl-edit (saved failed repl-order 5)]
    (is (= replacement (zoom/receipt replacement show-owner "current" 5 nil)))
    (is (= pending (zoom/receipt pending show-owner "older" 5 nil)))
    (is (= "Show rejected the edit" (:error (zoom/model failed))))
    (is (:dirty? (zoom/model failed)))
    (is (nil? (:saved (zoom/model failed))))
    (is (= repl-order (:order (zoom/model repl-edit))))
    (is (:stale? (zoom/model repl-edit)))
    (is (not (:dirty? (zoom/model repl-edit))))
    (is (nil? (zoom/save repl-edit :save "obsolete")))))

(deftest aim-and-zoom-orders-use-the-same-owner-with-independent-rows
  (let [with-zoom (saved selected footprint-order 5)
        aim (zoom/select-attribute with-zoom :aim)
        draft (-> aim (zoom/move :static -1) (zoom/move :static -1))
        order [:static :travel-to-level :travel-to-colour :drop]
        {{:keys [body]} :studio/http pending :db} (zoom/save draft :save "aim")
        committed (-> (zoom/receipt pending show-owner "aim" 6 nil)
                      (assoc-in (into scope [:overrides pair :aim]) order)
                      (assoc-in [:server-projection :view :revision] 6))]
    (is (= [:travel-to-level :travel-to-colour :static :drop] (:order (zoom/model aim))))
    (is (= {:fixture-pair pair :attribute :aim :order order :expected-order nil} (:values body)))
    (is (= pending (zoom/select-attribute pending :zoom)))
    (is (= order (:saved (zoom/model committed))))
    (is (= footprint-order (:saved (zoom/model (zoom/select-attribute committed :zoom)))))
    (is (= order (:saved (zoom/model (-> committed (zoom/select-attribute :zoom) (zoom/select-attribute :aim))))))))

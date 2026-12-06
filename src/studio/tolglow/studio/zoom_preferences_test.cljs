(ns tolglow.studio.zoom-preferences-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.rig.capability-rules :as rules]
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

(def layout-pair (mapv rules/layout-type-ids [:path :grid]))

(def strip-key (pr-str (first layout-pair)))

(def matrix-key (pr-str (second layout-pair)))

(deftest selects-layout-types-and-edits-density-through-the-shared-owner
  (let [[strip matrix] layout-pair
        density (-> base (zoom/select-attribute :density) (zoom/select-type 0 strip-key) (zoom/select-type 1 matrix-key))
        order (get-in rules/table [:rows :density])
        legacy-order [:blocks :sample-point :extrude :sample-row]
        legacy (assoc-in density scope {:schema (:schema rules/table)
                                        :overrides {layout-pair {:density legacy-order}}})
        moved (into [:unroll] (remove #{:unroll}) order)
        draft (reduce (fn [db _] (zoom/move db :unroll -1)) legacy legacy-order)
        {{:keys [body]} :studio/http pending :db} (zoom/save draft :save "density")
        committed (-> (zoom/receipt pending show-owner "density" 6 nil)
                      (assoc-in (into scope [:overrides layout-pair :density]) moved)
                      (assoc-in [:server-projection :view :revision] 6))
        other-row (zoom/select-attribute committed :aim)]
    (is (= #{"Pixel strip (path)" "Pixel matrix (grid)"}
           (set (map :label (filter #(#{strip matrix} (:id %)) (zoom/type-options density))))))
    (is (= layout-pair (:pair (zoom/model density))))
    (is (:ready? (zoom/model density)))
    (is (= order (:order (zoom/model density))))
    (is (= order (:saved (zoom/model legacy))))
    (is (= moved (:order (zoom/model draft))))
    (is (= {:fixture-pair layout-pair :attribute :density :order moved :expected-order order} (:values body)))
    (is (= moved (:saved (zoom/model committed))))
    (is (= #{source target} (set (map :id (zoom/type-options other-row)))))
    (is (not (:ready? (zoom/model other-row))))
    (is (= moved (:order (zoom/model (zoom/select-attribute other-row :density)))))))

(deftest prefers-axis-projection-for-matrix-to-strip
  (let [matrix-to-strip (vec (reverse layout-pair))
        built-in (get-in rules/table [:rows :density])
        previous-order [:sample-row :blocks :sample-point :extrude :unroll]
        projected (into [:project-dominant-axis] previous-order)
        stored (assoc-in base scope {:schema (:schema rules/table)
                                     :overrides {matrix-to-strip {:density previous-order}}})
        selected (-> stored (zoom/select-attribute :density)
                     (zoom/select-type 0 matrix-key) (zoom/select-type 1 strip-key))
        draft (reduce (fn [db _] (zoom/move db :project-dominant-axis -1)) selected previous-order)
        {{:keys [body]} :studio/http pending :db} (zoom/save draft :save "project-axis")
        committed (-> (zoom/receipt pending show-owner "project-axis" 5 nil)
                      (assoc-in (into scope [:overrides matrix-to-strip :density]) projected)
                      (assoc-in [:server-projection :view :revision] 5))
        reverse-direction (-> committed (zoom/select-type 0 "") (zoom/select-type 1 matrix-key)
                              (zoom/select-type 0 strip-key))]
    (is (= (conj previous-order :project-dominant-axis) (:order (zoom/model selected))))
    (is (= {:fixture-pair matrix-to-strip :attribute :density :order projected
            :expected-order (conj previous-order :project-dominant-axis)} (:values body)))
    (is (= projected (:saved (zoom/model committed))))
    (is (= built-in (:order (zoom/model reverse-direction))))
    (is (nil? (:saved (zoom/model reverse-direction))))))

(deftest generated-layout-selections-only-offer-a-compatible-counterpart
  (let [density (zoom/select-attribute base :density)
        strip (zoom/select-type density 0 strip-key)
        matrix (zoom/select-type density 1 matrix-key)
        typed (zoom/select-type density 0 (pr-str source))
        choices (fn [db index] (mapv :key (nth (:choices (zoom/model db)) index)))]
    (is (= [matrix-key] (choices strip 1)))
    (is (= [strip-key] (choices matrix 0)))
    (is (= (set (map pr-str [source target])) (set (choices typed 1))))
    (is (= strip (zoom/select-type strip 1 strip-key)))
    (is (= strip (zoom/select-type strip 1 (pr-str target))))
    (is (= typed (zoom/select-type typed 1 matrix-key)))
    (is (nil? (zoom/save strip :save "incomplete")))
    (doseq [keys [[(pr-str source) matrix-key] [strip-key strip-key]]]
      (let [order (get-in rules/table [:rows :density])
            invalid (assoc density ::zoom/editor {:identity show-owner :attribute :density :type-keys keys
                                                  :draft {:base nil :order (vec (reverse order))}})]
        (is (:dirty? (zoom/model invalid)))
        (is (not (:ready? (zoom/model invalid))))
        (is (nil? (zoom/save invalid :save "invalid")))))
    (is (:ready? (zoom/model (zoom/select-type typed 1 (pr-str target)))))
    (is (:ready? (zoom/model (zoom/select-type typed 1 (pr-str source)))))
    (let [reverse (-> strip (zoom/select-type 0 "") (zoom/select-type 1 strip-key)
                      (zoom/select-type 0 matrix-key))]
      (is (:ready? (zoom/model reverse)))
      (is (= (mapv rules/layout-type-ids [:grid :path]) (:pair (zoom/model reverse)))))))

(deftest actual-and-saved-fixture-ids-remain-distinct-from-layouts
  (let [strip-type :pixel-layout/path
        matrix-type :pixel-layout/grid
        db (-> base
               (update-in [:server-projection :view :fixture-types] conj {:id strip-type :name "Real strip type"})
               (assoc-in scope {:schema (:schema rules/table)
                                :overrides {[source matrix-type] {:aim (get-in rules/table [:rows :aim])}
                                            layout-pair {:density (get-in rules/table [:rows :density])}}}))
        explicit (-> db (zoom/select-attribute :density)
                     (zoom/select-type 0 (pr-str strip-type)) (zoom/select-type 1 (pr-str matrix-type)))
        ids #{source target strip-type matrix-type}]
    (is (= ids (set (map :id (zoom/type-options db)))))
    (is (= ids (set (map :id (zoom/type-options (zoom/select-attribute db :aim))))))
    (is (= [strip-type matrix-type] (:pair (zoom/model explicit))))
    (is (:ready? (zoom/model explicit)))
    (is (= (into ids layout-pair) (set (map :id (zoom/type-options (zoom/select-attribute db :density))))))))

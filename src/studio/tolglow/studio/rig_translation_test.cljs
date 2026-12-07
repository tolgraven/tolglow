(ns tolglow.studio.rig-translation-test
  (:require [cljs.test :refer-macros [deftest is]]
            [tolglow.studio.rig-translation :as translation]))

(def target-identity {:runtime-id "active-target" :show-id :target :epoch 3})

(def layout-path [:server-projection :view :rig :pixel-layouts])

(def fixtures-path [:server-projection :view :rig :fixtures])

(def target-layouts (mapv (fn [id] {:id id :pixels 10}) [:tube "tube" :c :d :e :f :g]))

(def base {:connection {:connected? true}
           :server-projection {:view (assoc target-identity :rig {:pixel-layouts target-layouts
                                                         :fixtures [{:id :tube-head-1 :pixel-layout-id :tube
                                                                     :universe 9 :address 1}]})}})

(def target (assoc target-identity :revision 4 :layouts target-layouts :patch-basis "patch-before"))

(def cue {:id :steps :name "Steps" :version 4 :effect-id :chase :effect-version 2})

(def all-heads (mapv (fn [id] {:id id :name (name id)}) [:a :b :c :d :e :f :g]))

(defn catalogued []
  (let [upload (translation/begin-file base "show.transit" "file")
        request (translation/file-ready upload "file" "saved-show")]
    (translation/received (:db request) "file"
                          {:source {:show-id :origin :cues [cue (assoc cue :id "steps")] :total 2 :offset 0}
                           :target target})))

(defn source-page [heads total offset]
  {:source {:show-id :origin :cue cue :heads heads :total total :offset offset} :target target})

(defn first-head-page []
  (let [response (source-page (subvec all-heads 0 6) 7 0)
        selection (translation/select-cue (catalogued) ":steps" "choose")]
    (translation/received (:db selection) "choose" response)))

(defn assigned-page []
  (reduce (fn [db [{head :id} {layout :id}]] (translation/assign db head (pr-str layout)))
          (first-head-page) (map vector all-heads target-layouts)))

(defn all-assigned []
  (let [p (translation/head-page (assigned-page) 6 "page-2")
        db (translation/received (:db p) "page-2" (source-page [(peek all-heads)] 7 6))]
    (translation/assign db :g ":g")))

(deftest files-and-catalogues-are-bound-to-the-current-target
  (let [upload (translation/begin-file base "show.transit" "file")
        request (translation/file-ready upload "file" "saved-show")
        replacement (assoc-in (:db request) [:server-projection :view :epoch] 4)
        new-file (translation/begin-file (:db request) "new.transit" "new")
        extra (translation/search-cues (catalogued) "walk" 32 "catalog-page")
        payload {:source {:show-id :origin :cues [cue]} :target target}]
    (is (= {:path "/api/translation/blocks/query" :typed? true :raw-response? true}
           (select-keys (:studio/http request) [:path :typed? :raw-response?])))
    (is (= {:source "saved-show" :runtime-id "active-target" :expected-epoch 3 :limit 32}
           (get-in request [:studio/http :body])))
    (is (nil? (translation/file-ready new-file "file" "older")))
    (is (nil? (translation/editor replacement)))
    (is (= replacement (translation/received replacement "file" payload)))
    (is (= new-file (translation/received new-file "file" payload)))
    (is (= "The target show changed. Choose the source export again."
           (:error (translation/editor (translation/received (:db request) "file"
                                                           (assoc-in payload [:target :epoch] 4))))))
    (is (= {:cue-query "walk" :offset 32 :limit 32} (select-keys (get-in extra [:studio/http :body]) [:cue-query :offset :limit])))))

(deftest pinned-cues-and-destinations-preserve-typed-ids
  (let [state (catalogued)
        keyword-request (translation/select-cue state ":steps" "keyword")
        string-request (translation/select-cue state "\"steps\"" "string")
        first-page (first-head-page)
        assigned (translation/assign first-page :a ":tube")]
    (is (= :steps (get-in keyword-request [:studio/http :body :cue-id])))
    (is (= "steps" (get-in string-request [:studio/http :body :cue-id])))
    (is (= [4 2] ((juxt :version :effect-version) (:cue (translation/editor first-page)))))
    (is (= assigned (translation/assign assigned :b ":tube")))
    (is (= {:a :tube :b "tube"}
           (:assignments (translation/editor (translation/assign assigned :b "\"tube\"")))))
    (is (= assigned (translation/assign assigned :missing ":c")))
    (is (= assigned (translation/assign assigned :b ":missing")))))

(deftest can-assign-and-inspect-heads-across-server-pages
  (let [six (assigned-page)
        all (all-assigned)
        request (translation/inspect all 6 0 "inspect")
        refused (translation/received (:db request) "inspect"
                                       (assoc (source-page [(peek all-heads)] 7 6)
                                              :result {:reason :unsupported-block-effect}))]
    (is (= 6 (count (:assignments (translation/editor six)))))
    (is (not (translation/ready? six)))
    (is (translation/ready? all))
    (is (= {:offset 6 :limit 6 :span-offset 0 :target-layouts {:a :tube :b "tube" :c :c :d :d :e :e :f :f :g :g}}
           (select-keys (get-in request [:studio/http :body]) [:offset :limit :span-offset :target-layouts])))
    (is (= :unsupported-block-effect (:reason (translation/visible-result refused))))
    (is (= "The effect version pinned by this cue is missing from the source export."
           (:error (translation/editor (translation/received (:db request) "inspect"
                                                           (assoc (source-page [] 0 0) :reason :source-effect-not-found))))))))

(defn block [head layout offset address]
  {:source-id head :target-layout-id layout :target-ids [:only-first-page] :target-total 50
   :span-offset offset :span-total 9 :dmx-spans [{:universe 9 :start address :end (+ address 3)}]})

(defn preview-response [blocks]
  (assoc (source-page (subvec all-heads 0 6) 7 0)
         :result {:default :blocks :candidates [{:id :blocks :report-total 7 :report blocks}]}))

(deftest paging-spans-updates-only-the-requested-head
  (let [request (translation/inspect (all-assigned) 0 0 "inspect")
        first-block (block :a :tube 0 1)
        second-block (block :b "tube" 0 17)
        rendered (translation/received (:db request) "inspect" (preview-response [first-block second-block]))
        first-page (:rows (translation/visible-result rendered))
        nested (translation/span-page rendered :a 6 "spans")
        after (translation/received (:db nested) "spans"
                                    (preview-response [(block :a :tube 6 101) (block :b "tube" 6 117)]))
        next-page (:rows (translation/visible-result after))]
    (is (= 50 (get-in first-page [0 :pixels])))
    (is (= 7 (:total (translation/visible-result rendered))))
    (is (= 6 (get-in nested [:studio/http :body :span-offset])))
    (is (= "patch-before" (get-in nested [:studio/http :body :expected-patch-basis])))
    (is (= first-page (:rows (translation/visible-result (:db nested)))))
    (is (= 101 (get-in next-page [0 :dmx-spans 0 :start])))
    (is (= (second first-page) (second next-page)))
    (is (nil? (translation/visible-result (update-in after layout-path pop))))
    (is (nil? (translation/visible-result (translation/assign after :a ""))))))

(deftest a-head-repatch-invalidates-old-inspection-and-span-replies
  (let [request (translation/inspect (all-assigned) 0 0 "inspect")
        response (preview-response [(block :a :tube 0 1)])
        rendered (translation/received (:db request) "inspect" response)
        nested (translation/span-page rendered :a 6 "spans")
        repatch #(assoc-in % (into fixtures-path [0 :address]) 20)
        obsolete-inspect (translation/received (repatch (:db request)) "inspect" response)
        obsolete-spans (translation/received (repatch (:db nested)) "spans" response)
        wrong-server-basis (translation/received (:db nested) "spans"
                                                  (assoc-in response [:target :patch-basis] "patch-after"))
        next-frame (assoc-in rendered [:server-projection :view :frame-number] 500)]
    (is (= (get-in rendered layout-path) (get-in (repatch rendered) layout-path)))
    (is (= (translation/visible-result rendered) (translation/visible-result next-frame)))
    (is (nil? (translation/visible-result (repatch rendered))))
    (is (nil? (translation/span-page (repatch rendered) :a 6 "stale")))
    (doseq [db [obsolete-inspect obsolete-spans wrong-server-basis]]
      (is (nil? (translation/visible-result db)))
      (is (= "The target patch changed. Inspect the assignments again." (:error (translation/editor db))))
      (is (nil? (get-in (translation/inspect db 0 0 "new") [:studio/http :body :expected-patch-basis]))))))

(deftest target-options-stay-bounded-and-find-off-page-layouts
  (let [layouts (mapv (fn [index] {:id (str "Tube " index) :pixels 10 :name index}) (range 200))
        assignments {:a "Tube 192" :b "Tube 193"}
        broad (translation/choices layouts "" assignments :a)
        filtered (translation/choices layouts "Tube 19" assignments :a)
        ids (comp (partial map :id) :items)]
    (is (:more? broad))
    (is (= 33 (count (:items broad))))
    (is (some #{"Tube 192"} (ids broad)))
    (is (some #{"Tube 199"} (ids filtered)))
    (is (not (some #{"Tube 193"} (ids filtered))))))

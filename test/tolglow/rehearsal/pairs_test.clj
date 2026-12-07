(ns tolglow.rehearsal.pairs-test
  "Blind take comparison (#840): pairs of club takes that differ only in the
  agent's seed, seeded presentation with hidden repeats, the preference
  ledger and rater reliability."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [tolglow.preference :as preference]
            [tolglow.rehearsal.pairs :as pairs]))

(def pair (delay (pairs/make-pair 670 [1 2])))

(defn- temp-ledger []
  (let [file (java.io.File/createTempFile "tolglow-preferences" ".jsonl")]
    (.delete file)
    (.deleteOnExit file)
    (.getPath file)))

(deftest two-agent-seeds-give-a-pair-that-replays-exactly
  (let [{:keys [pair-id passage takes runs]} @pair]
    (is (re-matches #"club-670-1-2-[0-9a-f]{12}" pair-id))
    (is (= {:id :club :seed 670} (select-keys passage [:id :seed])))
    (testing "the takes share the music and differ in the agent's decisions"
      (is (= (get-in runs [:a :passage :onsets]) (get-in runs [:b :passage :onsets])))
      (is (= (get-in runs [:a :passage :sections]) (get-in runs [:b :passage :sections])))
      (is (not= (get-in takes [:a :sequence]) (get-in takes [:b :sequence])))
      (is (re-matches #"sha256:[0-9a-f]{64}" (get-in takes [:a :sequence]))))
    (testing "replaying with the same seeds reproduces both command sequences"
      (is (pairs/replays? @pair)))))

(deftest an-agent-seed-draws-differently-on-another-passage
  (is (not= (:take-seed (pairs/take-passage 670 :a 1)) (:take-seed (pairs/take-passage 671 :a 1))))
  (is (= [:a :b] (map #(get-in @pair [:runs % :passage :take]) [:a :b]))))

(deftest equal-seeds-are-not-a-pair
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"two different agent seeds" (pairs/make-pair 670 [3 3]))))

(defn- ledger-pair [id a b]
  {:pair-id id :passage {:id :club :seed 1}
   :takes {:a {:agent-seed 1 :sequence a} :b {:agent-seed 2 :sequence b}}})

(def three-pairs [(ledger-pair "p1" "sha256:a1" "sha256:b1")
                  (ledger-pair "p2" "sha256:a2" "sha256:b2")
                  (ledger-pair "p3" "sha256:a3" "sha256:b3")])

(deftest a-session-orders-and-sides-pairs-from-its-seed-and-repeats-some-swapped
  (let [session (pairs/new-session three-pairs {:seed 7 :rater "r1" :viewpoint :front-of-house :repeats 2})
        {:keys [trials]} session]
    (is (= session (pairs/new-session three-pairs {:seed 7 :rater "r1" :viewpoint :front-of-house :repeats 2})))
    (is (= 5 (count trials)))
    (is (= #{"p1" "p2" "p3"} (set (map :pair-id (take 3 trials)))))
    (doseq [{:keys [repeat-of pair-id order]} (drop 3 trials)]
      (let [original (some #(when (= repeat-of (:trial-id %)) %) trials)]
        (is (= pair-id (:pair-id original)))
        (is (= (reverse (:order original)) order))))
    (testing "orders differ across seeds or raters"
      (is (some #(not= (map (juxt :pair-id :order) trials)
                       (map (juxt :pair-id :order) (:trials (pairs/new-session three-pairs %))))
                (concat (for [s (range 8 20)] {:seed s :rater "r1" :repeats 2})
                        [{:seed 7 :rater "r2" :repeats 2}]))))
    (testing "another set of pairs is another session, with its own trial IDs in the ledger"
      (is (not= (:session-id session) (:session-id (pairs/new-session (take 2 three-pairs) {:seed 7 :rater "r1" :repeats 2})))))
    (is (thrown? clojure.lang.ExceptionInfo (pairs/new-session three-pairs {:seed 7 :rater "r1" :role :critic})))
    (is (thrown? clojure.lang.ExceptionInfo (pairs/new-session [(dissoc (first three-pairs) :pair-id)] {:seed 7 :rater "r1"})))))

(deftest a-choice-is-a-ledger-pair-naming-both-sequences-the-rater-viewpoint-and-order
  (let [path (temp-ledger)
        session (pairs/new-session [(dissoc @pair :runs)] {:seed 3 :rater "op-1" :role :operator
                                                           :viewpoint :front-of-house :repeats 0})
        {:keys [trial-id order]} (first (:trials session))
        event (pairs/choose! session path trial-id :left)
        [stored] (pairs/read-ledger path)]
    (is (= (dissoc event :takes :passage) (dissoc stored :takes :passage)) "the choice reads back as it was made")
    (is (= preference/schema-id (:schema stored)))
    (is (= :blind-ab (get-in stored [:signal :type])))
    (is (= (first order) (:winner stored)))
    (is (= (get-in @pair [:takes (first order) :sequence]) (:preferred stored)))
    (is (= (get-in @pair [:takes (second order) :sequence]) (:over stored)))
    (is (= {:rater "op-1" :role :operator :viewpoint :front-of-house :order order :picked :left}
           (select-keys stored [:rater :role :viewpoint :order :picked])))
    (is (= [] (pairs/pending session (pairs/read-ledger path))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"already answered" (pairs/choose! session path trial-id :right)))
    (is (= 1 (count (pairs/read-ledger path))))))

(deftest a-write-cut-short-loses-only-itself
  (let [path (temp-ledger)
        session (pairs/new-session three-pairs {:seed 5 :rater "r1" :repeats 0})
        [t0 t1] (map :trial-id (:trials session))]
    (pairs/choose! session path t0 :left)
    (spit path "{\"type\":\"preference/pair\",\"event-id\":\"cut" :append true)
    (is (= [t0] (map :trial-id (pairs/read-ledger path))))
    (pairs/choose! session path t1 :right)
    (is (= [t0 t1] (map :trial-id (pairs/read-ledger path))) "the next choice starts on a fresh line")
    (testing "a damaged line is listed, not silently lost"
      (is (= [2] (:torn (meta (pairs/read-ledger path))))))
    (testing "the show's own events in the same ledger are kept and left alone"
      (spit path (str (json/write-str {:schema preference/schema-id :signal {:type "like"}}) "\n") :append true)
      (is (= [t0 t1 nil] (map :trial-id (pairs/read-ledger path))))
      (is (= {:repeats 0 :consistent 0} (select-keys (pairs/reliability (pairs/read-ledger path) "r1") [:repeats :consistent]))))
    (io/delete-file path true)))

(defn- answer-all!
  "Answer every trial, picking the take named by prefer (a fn of pair ID),
  except that the repeats are answered by repeat-prefer."
  [session path prefer repeat-prefer]
  (doseq [{:keys [trial-id pair-id order repeat-of]} (:trials session)]
    (let [want ((if repeat-of repeat-prefer prefer) pair-id)]
      (pairs/choose! session path trial-id (if (= want (first order)) :left :right)))))

(deftest a-hidden-repeat-answered-inconsistently-lowers-the-raters-weight
  (let [consistent (temp-ledger)
        inconsistent (temp-ledger)
        session (pairs/new-session three-pairs {:seed 11 :rater "dj-1" :role :dj :repeats 1})
        prior (:weight (pairs/reliability [] "dj-1"))]
    (answer-all! session consistent (constantly :a) (constantly :a))
    (answer-all! session inconsistent (constantly :a) (constantly :b))
    (is (= 0.5 prior))
    (is (= {:repeats 1 :consistent 1} (select-keys (pairs/reliability (pairs/read-ledger consistent) "dj-1") [:repeats :consistent])))
    (is (> (:weight (pairs/reliability (pairs/read-ledger consistent) "dj-1")) prior))
    (is (< (:weight (pairs/reliability (pairs/read-ledger inconsistent) "dj-1")) prior))
    (testing "another rater's answers do not count"
      (is (= prior (:weight (pairs/reliability (pairs/read-ledger inconsistent) "dj-2")))))
    (io/delete-file consistent true)
    (io/delete-file inconsistent true)))

(deftest a-clip-replays-its-take-and-keeps-the-frames-of-its-bars
  (let [clip (pairs/clip-passage @pair :b {:from-bar 1 :bars 1})
        {:keys [frames sequence]} clip
        path (temp-ledger)]
    (is (= (get-in @pair [:takes :b :sequence]) sequence))
    (is (seq frames))
    (testing "from the last frame at or before beat 4 through the first at or after beat 8"
      (is (<= (:beat (first frames)) 4.0))
      (is (< 4.0 (:beat (second frames))))
      (is (>= (:beat (peek frames)) 8.0))
      (is (every? #(< (:beat %) 8.0) (pop frames))))
    (is (apply < (map :beat frames)))
    (is (every? #(and (seq (get-in % [:snapshot :rig :fixtures])) (seq (get-in % [:snapshot :output :values]))) frames))
    (testing "the show measured lighting activity, so the L0 strobe and flashing meters are numbers"
      (is (every? #(and (number? (get-in % [:meters :flashing])) (number? (get-in % [:meters :strobe]))) frames)))
    (testing "written as the passage file room-clip.mjs reads"
      (pairs/write-clip-passage! path clip)
      (let [read (json/read-str (slurp path))]
        (is (= (count frames) (count (get read "frames"))))
        (is (= #{"beat" "snapshot" "meters"} (set (keys (first (get read "frames"))))))
        (is (contains? (get-in read ["frames" 0 "snapshot"]) "frame-number"))))
    (io/delete-file path true)))

(deftest a-clip-from-bar-zero-holds-the-first-committed-frame-from-beat-zero
  (let [{:keys [frames]} (pairs/clip-passage @pair :a {:bars 2})]
    (is (= 0.0 (:beat (first frames))))
    (is (pos? (:held-from-beat (first frames))))
    (is (= (:snapshot (first frames)) (:snapshot (second frames))))))

(defrecord Point [x y])

(deftest a-clip-file-writes-records-as-maps-and-non-finite-numbers-as-null
  (let [path (temp-ledger)]
    (pairs/write-clip-passage! path {:window {:from-bar 0 :bars 1}
                                     :frames [{:beat 0.0 :meters {:flashing Double/NaN :strobe Double/POSITIVE_INFINITY}
                                               :snapshot {:rig (->Point 1.0 2.0)}}]})
    (let [read (json/read-str (slurp path))]
      (is (= {"flashing" nil "strobe" nil} (get-in read ["frames" 0 "meters"])))
      (is (= {"x" 1.0 "y" 2.0} (get-in read ["frames" 0 "snapshot" "rig"]))))
    (io/delete-file path true)))

(deftest a-ledger-from-before-the-shared-format-still-reads
  (let [path (temp-ledger)
        session (pairs/new-session three-pairs {:seed 5 :rater "r1" :repeats 0})
        [t0 t1] (map :trial-id (:trials session))
        legacy (-> (pairs/choice-event session t0 :left "2026-12-07T10:00:00Z")
                   (dissoc :schema :signal :decision :actor :attention :weight :propensity :scope))]
    (spit path (str (pr-str legacy) "\n"))
    (is (= [t0] (map :trial-id (pairs/read-ledger path))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"already answered" (pairs/choose! session path t0 :right)))
    (pairs/choose! session path t1 :right)
    (is (= [t0 t1] (map :trial-id (pairs/read-ledger path))))
    (io/delete-file path true)))

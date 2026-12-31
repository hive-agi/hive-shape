(ns hive-shape.recipe-pipeline-test
  "Tests for recipe pipeline: review, apply, and orchestration."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-shape.recipe.pipeline :as pipeline]
            [hive-shape.recipe.review :as review]
            [hive-shape.recipe.apply :as rapply]))

;; =============================================================================
;; Test Data Generators
;; =============================================================================

(defn- make-match
  "Create a synthetic scan match for testing."
  [{:keys [kind confidence file line new-body]
    :or   {kind :rescue confidence 0.9 file "/tmp/test.clj" line 10
           new-body "(rescue nil (requiring-resolve 'foo/bar))"}}]
  {:file           file
   :line           line
   :col            1
   :old-body-str   "(try (requiring-resolve 'foo/bar) (catch Exception _ nil))"
   :catches-count  1
   :has-finally?   false
   :classification {:kind kind :confidence confidence}
   :suggestion     {:new-body new-body :confidence confidence :kind kind
                    :reason "test match"}})

(def ^:private high-conf-match  (make-match {:kind :rescue :confidence 0.9}))
(def ^:private low-conf-match   (make-match {:kind :needs-review :confidence 0.0 :new-body nil}))
(def ^:private mid-conf-match   (make-match {:kind :try-result :confidence 0.5}))

;; =============================================================================
;; group-cases tests
;; =============================================================================

(deftest group-cases-empty
  (is (= [] (pipeline/group-cases []))))

(deftest group-cases-groups-by-kind
  (let [cases (pipeline/group-cases [high-conf-match high-conf-match mid-conf-match])]
    (is (= 2 (count cases)))
    (is (= #{:rescue :try-result} (set (map :kind cases))))))

(deftest group-cases-preserves-total-count
  (let [matches [high-conf-match high-conf-match mid-conf-match low-conf-match]
        cases   (pipeline/group-cases matches)]
    (is (= (count matches)
           (reduce + (map (comp count :matches) cases))))))

(deftest group-cases-confidence-is-minimum
  (let [m1 (make-match {:kind :rescue :confidence 0.9})
        m2 (make-match {:kind :rescue :confidence 0.7})
        [case] (pipeline/group-cases [m1 m2])]
    (is (= 0.7 (:confidence case)))))

;; =============================================================================
;; RuleReviewer tests
;; =============================================================================

(deftest rule-reviewer-approves-above-threshold
  (let [reviewer (review/->RuleReviewer 0.85)
        cases    (pipeline/group-cases [high-conf-match])
        result   (review/review-cases reviewer cases)]
    (is (r/ok? result))
    (is (= :approved (:verdict (first (:ok result)))))))

(deftest rule-reviewer-ambiguous-below-threshold
  (let [reviewer (review/->RuleReviewer 0.85)
        cases    (pipeline/group-cases [mid-conf-match])
        result   (review/review-cases reviewer cases)]
    (is (r/ok? result))
    (is (= :ambiguous (:verdict (first (:ok result)))))))

(deftest rule-reviewer-boundary-exact-threshold
  (let [reviewer (review/->RuleReviewer 0.9)
        cases    (pipeline/group-cases [high-conf-match])
        result   (review/review-cases reviewer cases)]
    (is (r/ok? result))
    (is (= :approved (:verdict (first (:ok result)))))))

;; =============================================================================
;; CompositeReviewer tests
;; =============================================================================

(deftest composite-reviewer-delegates-ambiguous
  (let [approve-all (reify review/IReviewer
                      (review-cases [_ cases]
                        (r/ok (mapv #(hash-map :case % :verdict :approved :reason "fallback") cases))))
        composite   (review/->CompositeReviewer
                      (review/->RuleReviewer 0.85)
                      approve-all)
        cases       (pipeline/group-cases [mid-conf-match])
        result      (review/review-cases composite cases)]
    (is (r/ok? result))
    (is (= :approved (:verdict (first (:ok result)))))))

(deftest composite-reviewer-no-fallback-rejects
  (let [composite (review/->CompositeReviewer (review/->RuleReviewer 0.85) nil)
        cases     (pipeline/group-cases [mid-conf-match])
        result    (review/review-cases composite cases)]
    (is (r/ok? result))
    (is (= :rejected (:verdict (first (:ok result)))))))

;; =============================================================================
;; filter-approved tests
;; =============================================================================

(deftest filter-approved-selects-only-approved
  (let [reviews [{:case {:matches [high-conf-match]} :verdict :approved}
                 {:case {:matches [mid-conf-match]} :verdict :rejected}]]
    (is (= 1 (count (pipeline/filter-approved reviews))))))

(deftest filter-approved-empty-on-all-rejected
  (let [reviews [{:case {:matches [high-conf-match]} :verdict :rejected}]]
    (is (empty? (pipeline/filter-approved reviews)))))

;; =============================================================================
;; DryRunApplicator tests
;; =============================================================================

(deftest dry-run-never-mutates
  (let [applicator (rapply/->DryRunApplicator)
        patch      {:file "/tmp/test.clj" :line 10 :new-body "(rescue nil x)"}
        result     (rapply/apply-patch! applicator patch)]
    (is (r/ok? result))
    (is (false? (:applied? (:ok result))))
    (is (true? (:preview? (:ok result))))))

;; =============================================================================
;; Pipeline integration (dry-run)
;; =============================================================================

(deftest pipeline-dry-run-roundtrip
  (testing "Full pipeline with DryRunApplicator — no files touched"
    (let [matches    [high-conf-match high-conf-match]
          reviewer   (review/->RuleReviewer 0.85)
          applicator (rapply/->DryRunApplicator)
          result     (pipeline/recipe-apply! matches reviewer applicator)]
      (is (r/ok? result))
      (let [out (:ok result)]
        (is (= 2 (:scanned out)))
        (is (= 1 (:grouped out)))
        (is (= 2 (:approved out)))
        (is (= 2 (:applied out)))
        (is (= 0 (:failed out)))))))

(deftest pipeline-no-matches-no-apply
  (testing "Empty scan results → zero everything"
    (let [result (pipeline/recipe-apply! [] (review/->RuleReviewer 0.85) (rapply/->DryRunApplicator))]
      (is (r/ok? result))
      (is (= 0 (:applied (:ok result)))))))

(deftest pipeline-filters-needs-review
  (testing "Matches without :new-body are filtered out"
    (let [matches    [low-conf-match]
          result     (pipeline/recipe-apply! matches (review/->RuleReviewer 0.0) (rapply/->DryRunApplicator))]
      (is (r/ok? result))
      ;; approved but no new-body → 0 applied
      (is (= 0 (:applied (:ok result)))))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.suggestions-test
  "Levenshtein is a METRIC, so it has laws worth asserting rather than a table
   of hand-picked distances. The four metric axioms are the spine here:
   identity, non-negativity, symmetry and the triangle inequality. A
   hand-rolled Wagner-Fischer over two int-arrays is exactly the kind of code
   where an off-by-one passes every example you thought to write and still
   breaks the triangle inequality.

   The bounds law is the one that would actually catch a swapped index:
   |len a - len b| <= d <= max(len a, len b).

   Generators are size-bounded on purpose. The distance is O(mn) and an
   unbounded string generator makes this suite the slowest thing in the repo."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-shape.rewrite.suggestions :as sug]))

(def ^:private short-string
  "Bounded on purpose: levenshtein is O(mn)."
  (gen/fmap str/join (gen/vector gen/char-alphanumeric 0 12)))

;; ---------------------------------------------------------------------------
;; The metric axioms
;; ---------------------------------------------------------------------------

(defspec levenshtein-is-zero-exactly-on-equal-strings 200
  (prop/for-all [a short-string
                 b short-string]
    (= (zero? (sug/levenshtein a b)) (= a b))))

(defspec levenshtein-is-non-negative 200
  (prop/for-all [a short-string b short-string]
    (nat-int? (sug/levenshtein a b))))

(defspec levenshtein-is-symmetric 200
  (prop/for-all [a short-string b short-string]
    (= (sug/levenshtein a b) (sug/levenshtein b a))))

(defspec levenshtein-obeys-the-triangle-inequality 200
  (prop/for-all [a short-string b short-string c short-string]
    (<= (sug/levenshtein a c)
        (+ (sug/levenshtein a b) (sug/levenshtein b c)))))

(defspec levenshtein-is-bounded-by-the-lengths 200
  ;; The law an off-by-one in the Wagner-Fischer loop breaks first.
  (prop/for-all [a short-string b short-string]
    (let [d (sug/levenshtein a b)]
      (and (<= (Math/abs (- (count a) (count b))) d)
           (<= d (max (count a) (count b)))))))

(defspec levenshtein-counts-one-edit-as-one 100
  (prop/for-all [a (gen/not-empty short-string)]
    (= 1 (sug/levenshtein a (str a "x")))))

(deftest levenshtein-coerces-non-strings-to-empty
  (testing "the docstring's contract, which callers rely on for error paths"
    (is (= 3 (sug/levenshtein nil "abc")))
    (is (= 3 (sug/levenshtein "abc" nil)))
    (is (= 0 (sug/levenshtein nil nil)))
    (is (= 0 (sug/levenshtein 42 :kw)) "both coerce to \"\", so distance 0"))
  (testing "case matters"
    (is (= 1 (sug/levenshtein "a" "A")))))

;; ---------------------------------------------------------------------------
;; near-matches: a filter plus a total order
;; ---------------------------------------------------------------------------

(defspec near-matches-returns-only-candidates-within-the-budget 100
  (prop/for-all [target short-string
                 cands  (gen/vector short-string 0 8)
                 budget (gen/choose 0 5)]
    (every? #(<= (sug/levenshtein target %) budget)
            (sug/near-matches target cands budget))))

(defspec near-matches-is-a-subset-of-its-input 100
  (prop/for-all [target short-string
                 cands  (gen/vector short-string 0 8)
                 budget (gen/choose 0 5)]
    (every? (set cands) (sug/near-matches target cands budget))))

(defspec near-matches-is-sorted-by-distance-then-alphabetically 100
  (prop/for-all [target short-string
                 cands  (gen/vector short-string 0 8)
                 budget (gen/choose 0 5)]
    (let [out  (sug/near-matches target cands budget)
          keys (map (fn [c] [(sug/levenshtein target c) c]) out)]
      (= keys (sort-by identity compare keys)))))

(deftest near-matches-worked-examples
  (testing "the docstring's own example"
    (is (= ["help" "hero"] (sug/near-matches "hel" ["help" "hero" "world"] 2))))
  (testing "an exact match sorts ahead of its neighbours"
    (is (= "resolve-provider"
           (first (sug/near-matches "resolve-provider"
                                    ["resolve-kondo-analysis" "resolve-provider"]
                                    5)))))
  (testing "nothing within budget is an empty vector, not nil"
    (is (= [] (sug/near-matches "xyzzy" ["resolve-provider" "read-form"] 2))))
  (testing "non-string candidates are ignored rather than throwing"
    (is (= ["ab"] (sug/near-matches "ab" ["ab" 42 nil :kw] 1))))
  (testing "nil candidates is empty, and nil target behaves as \"\""
    (is (= [] (sug/near-matches "foo" nil 2)))
    (is (= ["a"] (sug/near-matches nil ["a" "loooong"] 1)))))

;; ---------------------------------------------------------------------------
;; Formatting, and the empty-vs-nil-vs-"" contract callers depend on
;; ---------------------------------------------------------------------------

(deftest format-did-you-mean-is-nil-only-when-there-is-nothing-to-say
  (is (nil? (sug/format-did-you-mean [])))
  (is (nil? (sug/format-did-you-mean nil)))
  (is (nil? (sug/format-did-you-mean [42 nil])) "no STRING candidates")
  (is (= "Did you mean: a?" (sug/format-did-you-mean ["a"])))
  (is (= "Did you mean: a, b?" (sug/format-did-you-mean ["a" "b"]))))

(defspec format-did-you-mean-names-every-candidate-it-was-given 100
  (prop/for-all [cands (gen/vector (gen/not-empty short-string) 1 5)]
    (let [s (sug/format-did-you-mean cands)]
      (every? #(str/includes? s %) cands))))

(deftest suggest-form-name-always-answers-a-string
  ;; The contract that lets callers do (str msg " " (suggest-form-name ...))
  ;; without a nil check. format-did-you-mean returns nil; this must not.
  (testing "a near miss suggests"
    (is (= "Did you mean: resolve-provider?"
           (sug/suggest-form-name "resolv-provider"
                                  [{:name "resolve-provider"}
                                   {:name "resolve-kondo-analysis"}
                                   {:name "format-did-you-mean"}]))))
  (testing "nothing near answers the EMPTY STRING, never nil"
    (is (= "" (sug/suggest-form-name "xyzzy" [{:name "resolve-provider"}])))
    (is (= "" (sug/suggest-form-name nil [{:name "foo"}])))
    (is (= "" (sug/suggest-form-name "x" nil)))
    (is (= "" (sug/suggest-form-name "x" [{} {:name 42}]))
        "forms with no usable :name contribute nothing")))

(defspec suggest-form-name-is-total-and-never-nil 100
  (prop/for-all [target (gen/one-of [short-string (gen/return nil)])
                 forms  (gen/vector (gen/fmap (fn [n] {:name n}) short-string) 0 6)]
    (string? (sug/suggest-form-name target forms))))

(deftest suggest-form-name-scales-its-budget-with-target-length
  ;; max-dist = (max 2 (quot (count target) 4)), so a long target tolerates
  ;; more typos than a short one. Asserted as the BEHAVIOUR, not the formula.
  (testing "a short target is strict: 3 edits away is not suggested"
    (is (= "" (sug/suggest-form-name "abc" [{:name "xyzq"}]))))
  (testing "a long target tolerates proportionally more"
    (let [long-name "resolve-provider-from-registry-entry"
          typo      (str/replace long-name "registry" "regsitry")]
      (is (str/includes? (sug/suggest-form-name typo [{:name long-name}])
                         long-name)))))

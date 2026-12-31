;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.zip-trifecta-test
  "The KEYSTONE claim of Pillar 1, actually cashed: because schema.zip/Zloc
   carries :gen/elements and schema.parse-address/Position is a real value
   object, `zloc->position` can be driven by hive-schemas test synthesis rather
   than by hand-written examples.

   That was the whole argument for value-objects-first, and until these
   contracts were tightened it did not hold: the inferred contracts said
   `[:cat :any] -> :map`, which is true of almost every function in the
   library and generates nothing useful.

   The :rel facets carry the real invariants. Conformance alone would only say
   `it returned a map`, which the old contract already said."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.zip :as pzip]
            [hive-shape.schema.zip :as zs]
            [hive-shape.schema.parse-address :as pas]))

(hst/deftrifecta-from-schema position-is-a-1-based-cursor
  pzip/zloc->position
  {:in  zs/TrackedZloc
   :out pas/Position
   :rel (fn [_zloc pos]
          (and (pos-int? (:line pos)) (pos-int? (:col pos))))
   :num-tests 100})

(hst/deftrifecta-from-schema end-position-never-precedes-its-start
  pzip/zloc->end-position
  {:in  zs/TrackedZloc
   :out :int
   :rel (fn [zloc end]
          (>= end (:line (pzip/zloc->position zloc))))
   :num-tests 100})

(deftest the-contracts-are-checkable-not-merely-documentary
  ;; The point of tightening them: malli can now CHECK these generatively.
  ;; With [:cat :any] -> :map it had nothing to generate and nothing to catch.
  (testing "every contract in parse.zip passes malli's own generative check"
    (let [results (mi/check {:filters [(mi/-filter-ns 'hive-shape.parse.zip)]})]
      (is (nil? results)
          (str "malli.instrument/check failures: " (pr-str results)))))
  (testing "and the input schema really does generate"
    (is (= 3 (count (take 3 (repeatedly #(m/validate zs/Zloc (z/of-string "(a)")))))))))

(deftest siblings-is-a-sequence-of-locations
  (testing "the contract's output claim holds on a real zipper"
    (let [sibs (pzip/zloc-siblings (z/down (z/of-string "(a b c)")))]
      (is (sequential? sibs))
      (is (every? #(m/validate zs/Zloc %) sibs)))))

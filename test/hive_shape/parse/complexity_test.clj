;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.complexity-test
  "Golden metrics for the extracted parse.complexity ns, plus a façade-agreement
   check confirming structural.parse re-exports delegate here unchanged."
  (:require [clojure.test :refer [deftest is testing]]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.complexity :as cx]
            [hive-shape.parse :as parse]))

(defn- zof [s] (z/of-string s))

(deftest nesting-depth-golden
  (is (= 0 (cx/nesting-depth (zof "x"))))
  (is (= 1 (cx/nesting-depth (zof "(f x)"))))
  (is (= 3 (cx/nesting-depth (zof "(a (b (c)))"))))
  (testing "vectors/maps/sets/fn count as containers"
    (is (= 2 (cx/nesting-depth (zof "[{:a 1}]"))))
    (is (= 1 (cx/nesting-depth (zof "#(inc %)"))))))

(deftest count-let-bindings-golden
  (is (= 0 (cx/count-let-bindings (zof "(f x)"))))
  (is (= 2 (cx/count-let-bindings (zof "(let [a 1 b 2] a)"))))
  (testing "loop/when-let/if-let all count"
    (is (= 1 (cx/count-let-bindings (zof "(loop [i 0] i)"))))
    (is (= 1 (cx/count-let-bindings (zof "(when-let [x y] x)"))))))

(deftest count-cond-branches-golden
  (is (= 0 (cx/count-cond-branches (zof "(f x)"))))
  (is (= 2 (cx/count-cond-branches (zof "(cond a 1 :else 2)"))))
  (testing "condp discounts its leading pred+expr args"
    (is (= 1 (cx/count-cond-branches (zof "(condp = x 1 :one)"))))))

(deftest form-complexity-aggregate
  (let [m (cx/form-complexity
           (zof "(defn f [x] (let [a 1] (cond (pos? x) a :else 0)))"))]
    (is (= #{:nesting-depth :let-bindings :cond-branches
             :total-nodes :interop-calls}
           (set (keys m))))
    (is (= 1 (:let-bindings m)))
    (is (= 2 (:cond-branches m)))
    (is (pos? (:total-nodes m))))
  (testing "interop calls counted by leading-dot symbols"
    (is (= 1 (:interop-calls (cx/form-complexity (zof "(.length s)")))))))

(deftest facade-delegates-to-complexity
  (doseq [s ["x" "(let [a 1 b 2] (cond a 1 :else 2))" "[{:a #{1 2}}]"]]
    (let [zf (zof s)]
      (is (= (cx/nesting-depth zf) (parse/nesting-depth zf)))
      (is (= (cx/count-let-bindings zf) (parse/count-let-bindings zf)))
      (is (= (cx/count-cond-branches zf) (parse/count-cond-branches zf)))
      (is (= (cx/form-complexity zf) (parse/form-complexity zf))))))

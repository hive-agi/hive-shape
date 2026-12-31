;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.zip-forms-test
  "The predicates two rewrite recipes share. Their docstrings all say `a list
   beginning with the symbol X`, and the load-bearing part is the word SYMBOL:
   `(try ...)` is a try form, `(\"try\" ...)` and `(:try ...)` and `[try ...]`
   are not. A predicate that answered on the STRING would match all four.

   safe-sexpr is the reason these can be predicates at all: it swallows the
   throw on a node that has no sexpr, so a caller never has to guard."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [rewrite-clj.zip :as z]
            [hive-shape.rewrite.zip-forms :as zf]
            [clojure.string :as str]))

(defn- zloc [s] (z/of-string s))

;; ---------------------------------------------------------------------------
;; safe-sexpr — total where z/sexpr throws
;; ---------------------------------------------------------------------------

(deftest safe-sexpr-is-total
  (testing "it reads what z/sexpr reads"
    (is (= 'try (zf/safe-sexpr (z/down (zloc "(try 1)")))))
    (is (= 42 (zf/safe-sexpr (zloc "42"))))
    (is (= :kw (zf/safe-sexpr (zloc ":kw")))))
  (testing "and answers nil where z/sexpr would throw, instead of propagating"
    ;; An uneval node has no sexpr. Without the rescue every predicate below
    ;; would need its own try/catch.
    (is (thrown? Exception (z/sexpr (zloc "#_ignored"))))
    (is (nil? (zf/safe-sexpr (zloc "#_ignored"))))
    (is (nil? (zf/safe-sexpr nil)))))

;; ---------------------------------------------------------------------------
;; zloc-children
;; ---------------------------------------------------------------------------

(deftest zloc-children-walks-one-level
  (testing "first child plus right siblings, in source order"
    (is (= ["try" "1" "2"]
           (map z/string (zf/zloc-children (zloc "(try 1 2)"))))))
  (testing "it does NOT descend"
    (is (= ["do" "(a)" "(b)"]
           (map z/string (zf/zloc-children (zloc "(do (a) (b))"))))))
  (testing "an empty container has no children, and nil is nil-safe"
    (is (empty? (zf/zloc-children (zloc "()"))))
    (is (nil? (zf/zloc-children nil))))
  (testing "vectors and maps are containers too"
    (is (= ["1" "2"] (map z/string (zf/zloc-children (zloc "[1 2]")))))))

(defspec zloc-children-count-matches-the-collection 100
  (prop/for-all [items (gen/vector (gen/choose 0 99) 0 8)]
    (let [src (str "(" (str/join " " items) ")")]
      (= (count items) (count (zf/zloc-children (zloc src)))))))

;; ---------------------------------------------------------------------------
;; The three head predicates
;; ---------------------------------------------------------------------------

(def ^:private predicates
  {"try"     zf/try-form?
   "catch"   zf/catch-form?
   "finally" zf/finally-form?})

(deftest each-predicate-matches-its-own-head-and-no-other
  (doseq [[head pred] predicates]
    (testing head
      (is (pred (zloc (str "(" head " x)"))) "its own head matches")
      (doseq [[other _] (dissoc predicates head)]
        (is (not (pred (zloc (str "(" other " x)"))))
            (str "must not match (" other " ...)"))))))

(deftest a-head-must-be-a-SYMBOL-in-a-LIST
  (doseq [[head pred] predicates]
    (testing head
      (testing "a string head is not the symbol"
        (is (not (pred (zloc (str "(\"" head "\" x)"))))))
      (testing "a keyword head is not the symbol"
        (is (not (pred (zloc (str "(:" head " x)"))))))
      (testing "a vector with the right head is still not a list"
        (is (not (pred (zloc (str "[" head " x]"))))))
      (testing "a namespaced symbol is a different symbol"
        (is (not (pred (zloc (str "(clojure.core/" head " x)"))))))
      (testing "the bare symbol outside a list does not match"
        (is (not (pred (zloc head)))))
      (testing "nil and an empty list are false, not a throw"
        (is (not (pred nil)))
        (is (not (pred (zloc "()"))))))))

(deftest predicates-answer-on-the-head-not-on-nesting
  (testing "a try nested inside is not the outer form"
    (is (not (zf/try-form? (zloc "(do (try 1))"))))
    (is (zf/try-form? (-> (zloc "(do (try 1))") z/down z/right))))
  (testing "a form whose head is unreadable is simply false"
    (is (not (zf/try-form? (zloc "(#_x 1)"))))))

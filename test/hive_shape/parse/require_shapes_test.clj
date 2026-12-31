;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.require-shapes-test
  "`extract-ns-declaration` over every legal :require libspec shape.

   A libspec is a symbol, or a vector whose second element is absent or a
   keyword. Every other sequential dep is a prefix list and expands."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.parse.forms :as forms]))

(defn- requires
  [src]
  (:requires (forms/extract-ns-declaration src)))

(deftest bare-symbol-libspecs-are-extracted
  (testing "a lone bare symbol"
    (is (= [{:ns "clojure.walk" :as nil :refer nil}]
           (requires "(ns x (:require clojure.walk))"))))
  (testing "a bare symbol beside a vector libspec"
    (is (= [{:ns "malli.core" :as "m" :refer nil}
            {:ns "clojure.walk" :as nil :refer nil}]
           (requires "(ns x (:require [malli.core :as m] clojure.walk))"))))
  (testing "two bare symbols"
    (is (= ["clojure.walk" "clojure.set"]
           (mapv :ns (requires "(ns x (:require clojure.walk clojure.set))"))))))

(deftest prefix-lists-expand-in-both-spellings
  (testing "the vector spelling — the one that appears in real source"
    (is (= [{:ns "clojure.string" :as "s" :refer nil}
            {:ns "clojure.set" :as "st" :refer nil}]
           (requires "(ns x (:require [clojure [string :as s] [set :as st]]))"))))
  (testing "the list spelling"
    (is (= [{:ns "clojure.string" :as "s" :refer nil}]
           (requires "(ns x (:require (clojure [string :as s])))"))))
  (testing "a bare leaf inside a prefix list"
    (is (= ["clojure.string" "clojure.set"]
           (mapv :ns (requires "(ns x (:require [clojure string set]))")))))
  (testing "nesting to any depth"
    (is (= [{:ns "a.b.c" :as "cc" :refer nil}]
           (requires "(ns x (:require [a [b [c :as cc]]]))")))))

(deftest a-vector-libspec-is-never-read-as-a-prefix-list
  (testing "a keyword second element keeps it a libspec"
    (is (= [{:ns "c.d" :as nil :refer ["q" "z"]}]
           (requires "(ns x (:require [c.d :refer [q z]]))"))))
  (testing "an absent second element keeps it a libspec"
    (is (= [{:ns "c.d" :as nil :refer nil}]
           (requires "(ns x (:require [c.d]))")))))

(deftest as-alias-declares-an-alias
  (is (= [{:ns "foo.bar" :as "fb" :refer nil}]
         (requires "(ns x (:require [foo.bar :as-alias fb]))"))))

(deftest degenerate-clauses-yield-no-deps-rather-than-throwing
  (testing "an empty :require clause"
    (is (= [] (requires "(ns x (:require))"))))
  (testing "no :require clause at all"
    (is (= [] (requires "(ns x)")))))

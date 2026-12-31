;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.namespaced-def-head-test
  "A namespaced def head (`s/defn`) becomes addressable through the semantics
   registry — never by widening `def-form?`, which excludes namespaced heads
   because `s/def` names by keyword."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.parse.forms :as forms]
            [hive-shape.parse.semantics :as semantics]
            [hive-shape.parse.tokens :as tokens]))

(def ^:private src
  "(ns x (:require [schema.core :as s]))\n(s/defn widget [a] a)\n(defn plain [b] b)\n")

(defn- outline
  []
  (mapv (juxt :type :name) (:forms (forms/file-outline src))))

(defn- with-registered
  "Register `semantics` for `head`, call f, restore the prior registration."
  [head sem f]
  (let [prior (semantics/registered head)]
    (try
      (semantics/register! head sem {:replace? true})
      (f)
      (finally
        (if prior
          (semantics/register! head prior {:replace? true})
          (semantics/unregister! head))))))

(deftest def-form?-excludes-namespaced-heads-on-purpose
  (testing "a simple def-prefixed head is a def form"
    (is (true? (tokens/def-form? 'defn))))
  (testing "a namespaced head is not — s/def names by keyword, not by symbol"
    (is (false? (tokens/def-form? 's/def)))
    (is (false? (tokens/def-form? 's/defn)))))

(deftest an-unregistered-namespaced-def-head-stays-structural-syntax
  (is (= [[:ns "x"] [:other nil] [:defn "plain"]] (outline))))

(deftest registering-the-canonical-head-makes-the-alias-address
  (testing "the source alias s resolves to schema.core, so the form is named"
    (with-registered 'schema.core/defn
      (semantics/positional {:type :defn :name-index 1 :name-style :symbol})
      (fn []
        (is (= [[:ns "x"] [:defn "widget"] [:defn "plain"]] (outline)))))))

(deftest the-registration-is-restored-after-use
  (is (nil? (semantics/registered 'schema.core/defn))))

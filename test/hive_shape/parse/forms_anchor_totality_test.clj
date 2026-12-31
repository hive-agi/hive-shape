;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape.parse.forms-anchor-totality-test
  "preferred-named-anchor must be TOTAL over the outlined forms it is handed:
   a form whose :type is absent yields an untyped anchor, never a throw."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as forms]))

(def ^:private preferred-named-anchor
  #'hive-shape.parse.forms/preferred-named-anchor)

(deftest typeless-form-does-not-throw
  (testing "A form with no :type yields the bare short name, not an NPE"
    (let [a (preferred-named-anchor "my.ns" {:name "foo" :type nil})]
      (is (some? a))
      (is (= "foo" (anchor/anchor->short-name a)))
      (is (= "my.ns" (anchor/anchor->ns a))))))

(deftest typed-and-qualified-styles-are-unchanged
  (testing "A def-form keyword still addresses by bare short name"
    (is (= "foo" (anchor/anchor->short-name
                  (preferred-named-anchor "my.ns" {:name "foo" :type :defn})))))
  (testing "A non-def keyword still addresses by <type>:<name>"
    (let [a (preferred-named-anchor "my.ns" {:name "foo" :type :reg-sub})]
      (is (= "reg-sub:foo" (anchor/anchor->short-name a)))))
  (testing "An explicit :address-style still wins over the derived one"
    (is (= "foo" (anchor/anchor->short-name
                  (preferred-named-anchor
                   "my.ns" {:name "foo" :type :reg-sub :address-style :qualified}))))))

(defspec preferred-named-anchor-is-total 200
  (prop/for-all [nm    (gen/not-empty gen/string-alphanumeric)
                 typ   (gen/one-of [(gen/return nil)
                                    gen/keyword
                                    gen/string-alphanumeric])
                 ns-in (gen/one-of [(gen/return nil)
                                    (gen/return "my.ns")])]
    (try
      (preferred-named-anchor ns-in {:name nm :type typ})
      true
      (catch Throwable _ false))))

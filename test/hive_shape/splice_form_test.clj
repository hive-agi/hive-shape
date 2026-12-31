;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.splice-form-test
  "Regression tests for splice-form-at — multi-form new-body support.

   Prior behaviour silently dropped trailing top-level forms when
   new-body contained N>1 forms (root cause: rewrite-clj.zip/of-string
   parses only the first form). These tests lock in that ALL forms
   land in the spliced output and that single-form callers are
   unaffected."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-shape.core :as sc]
            [hive-shape.parse :as parse]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-three-defns
  (str "(ns my.example)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta [x y] (+ x y))\n\n"
       "(defn gamma [] :done)\n"))

;; =============================================================================
;; Single-form regression — preserve legacy behaviour
;; =============================================================================

(deftest splice-single-form-preserved
  (testing "single-form new-body still replaces exactly one form"
    (let [r (sc/splice-form-at
             {:source   src-three-defns
              :line     3  ; inside alpha
              :new-body "(defn alpha [x] (* x 2))"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= 1 (:form-count r)))
      (is (false? (:multi-form? r)))
      (let [content (:new-content r)]
        (is (str/includes? content "(* x 2)"))
        (is (not (str/includes? content "(inc x)")))
        (is (str/includes? content "(defn beta"))
        (is (str/includes? content "(defn gamma"))))))

;; =============================================================================
;; Multi-form bug fix — ALL top-level forms land
;; =============================================================================

(deftest splice-multi-form-all-land
  (testing "multi-form new-body: every top-level form appears in output"
    (let [new-body (str "(def constant 42)\n\n"
                        "(defn- helper [x] (+ x constant))\n\n"
                        "(defn- other-helper [y] (* y constant))")
          r (sc/splice-form-at
             {:source   src-three-defns
              :line     3  ; replace alpha with 3 forms
              :new-body new-body})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= 3 (:form-count r)))
      (is (true? (:multi-form? r)))
      (let [content (:new-content r)]
        ;; All three new forms present
        (is (str/includes? content "(def constant 42)"))
        (is (str/includes? content "(defn- helper"))
        (is (str/includes? content "(defn- other-helper"))
        ;; Untouched siblings still intact
        (is (str/includes? content "(ns my.example)"))
        (is (str/includes? content "(defn beta"))
        (is (str/includes? content "(defn gamma"))
        ;; Old alpha body gone
        (is (not (str/includes? content "(inc x)")))))))

(deftest splice-multi-form-round-trip-findable
  (testing "each spliced form is individually findable by name in the output"
    (let [new-body (str "(def alpha-const 1)\n\n"
                        "(defn- beta-helper [] :b)\n\n"
                        "(defn- gamma-helper [] :g)")
          r (sc/splice-form-at
             {:source   src-three-defns
              :line     3
              :new-body new-body})
          content (:new-content r)]
      (is (nil? (:error r)))
      (is (= 3 (:form-count r)))
      (doseq [nm ["alpha-const" "beta-helper" "gamma-helper"]]
        (let [found (parse/extract-form-by-name content nm)]
          (is (some? found)
              (str "form '" nm "' not findable via extract-form-by-name"))
          (when found
            (is (= nm (:name found))))))
      ;; Untouched neighbours still findable
      (is (some? (parse/extract-form-by-name content "beta")))
      (is (some? (parse/extract-form-by-name content "gamma"))))))

(deftest splice-multi-form-two-forms
  (testing "N=2 case: def + defn (the specific repro shape)"
    (let [new-body (str "(def port 9090)\n\n"
                        "(defn- bind [] (println port))")
          r (sc/splice-form-at
             {:source   src-three-defns
              :line     3
              :new-body new-body})
          content (:new-content r)]
      (is (nil? (:error r)))
      (is (= 2 (:form-count r)))
      (is (true? (:multi-form? r)))
      (is (str/includes? content "(def port 9090)"))
      (is (str/includes? content "(defn- bind"))
      (is (not (str/includes? content "(inc x)"))))))

(deftest splice-empty-body-errors
  (testing "new-body with no parseable forms returns error, not silent success"
    (let [r (sc/splice-form-at
             {:source   src-three-defns
              :line     3
              :new-body "   \n  ;; just a comment\n  "})]
      (is (some? (:error r))))))

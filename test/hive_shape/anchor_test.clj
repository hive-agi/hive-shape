;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.anchor-test
  "Property + unit tests for hive-shape.anchor.

   Pivotal property: `anchor->short-name` is the unification point for the
   carto write-form (qn) vs insert-form (short-name) input divergence.
   For any (ns, sym), the qn-anchor and short-anchor projections MUST agree."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-shape.parse.anchor :as anchor]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-symbol-segment
  "A non-empty alpha-only segment usable in ns parts or symbol names."
  (gen/let [n (gen/choose 1 8)
            cs (gen/vector gen/char-alpha n)]
    (apply str cs)))

(def gen-ns
  "Generator for a Clojure-shaped namespace string (1–4 dot-separated segments)."
  (gen/let [n (gen/choose 1 4)
            segs (gen/vector gen-symbol-segment n)]
    (str/join "." segs)))

(def gen-sym
  "Generator for a non-blank short symbol string (alpha + optional ?/!/-)."
  (gen/let [head gen-symbol-segment
            tail (gen/elements ["" "?" "!" "-x" "-fn"])]
    (str head tail)))

;; =============================================================================
;; Properties
;; =============================================================================

(defspec qn-and-short-agree-on-short-projection 200
  (prop/for-all [ns  gen-ns
                 sym gen-sym]
    (= (anchor/anchor->short-name (anchor/qn-anchor ns sym))
       (anchor/anchor->short-name (anchor/short-anchor sym))
       sym)))

(defspec parse-anchor-roundtrip-qn 200
  (prop/for-all [ns  gen-ns
                 sym gen-sym]
    (let [qn-str (str ns "/" sym)
          a      (anchor/parse-anchor qn-str)]
      (and (anchor/anchor? a)
           (= :anchor/qn (anchor/anchor->variant a))
           (= ns (anchor/anchor->ns a))
           (= sym (anchor/anchor->short-name a))
           (= qn-str (anchor/anchor->qn a))
           (= qn-str (anchor/anchor->string a))))))

(defspec parse-anchor-roundtrip-short 200
  (prop/for-all [sym gen-sym]
    (let [a (anchor/parse-anchor sym)]
      (and (anchor/anchor? a)
           (= :anchor/short (anchor/anchor->variant a))
           (= sym (anchor/anchor->short-name a))
           (= sym (anchor/anchor->string a))
           (nil? (anchor/anchor->qn a))
           (nil? (anchor/anchor->ns a))))))

(defspec parse-anchor-passthrough 100
  (prop/for-all [ns  gen-ns
                 sym gen-sym]
    (let [a (anchor/qn-anchor ns sym)]
      (identical? a (anchor/parse-anchor a)))))

(defspec ->short-name-totality 200
  (prop/for-all [s (gen/one-of [gen-sym
                                (gen/fmap (fn [[ns sym]] (str ns "/" sym))
                                          (gen/tuple gen-ns gen-sym))])]
    (let [out (anchor/->short-name s)]
      (and (string? out)
           (not (str/blank? out))
           (not (str/includes? out "/"))))))

;; =============================================================================
;; Unit tests
;; =============================================================================

(deftest discriminator-composes-orthogonally
  (let [parsed (anchor/parse-anchor "demo/calc::tools/call")
        built  (anchor/qn-anchor "demo" "calc" ":tools/call")]
    (is (= parsed built))
    (is (= "demo/calc" (anchor/anchor->qn parsed)))
    (is (= "tools/call" (anchor/anchor->discriminator parsed)))
    (is (= "tools/call" (anchor/anchor->dispatch parsed))
        "legacy projection delegates to the syntax-neutral name")
    (is (= "demo/calc::tools/call" (anchor/anchor->string parsed)))
    (is (= (anchor/short-anchor "calc" "tools/call")
           (anchor/unqualified-anchor parsed)))))

(deftest constructors-enforce-value-object-invariants
  (is (thrown? clojure.lang.ExceptionInfo
               (anchor/qn-anchor "" "foo")))
  (is (thrown? clojure.lang.ExceptionInfo
               (anchor/qn-anchor "demo" "")))
  (is (thrown? clojure.lang.ExceptionInfo
               (anchor/short-anchor "")))
  (is (nil? (anchor/parse-anchor "/foo")))
  (is (nil? (anchor/parse-anchor "demo/"))))

(deftest blank-and-nil-inputs
  (testing "parse-anchor returns nil for blank/nil"
    (is (nil? (anchor/parse-anchor nil)))
    (is (nil? (anchor/parse-anchor "")))
    (is (nil? (anchor/parse-anchor "   "))))
  (testing "->short-name returns nil for blank/nil"
    (is (nil? (anchor/->short-name nil)))
    (is (nil? (anchor/->short-name "")))))

(deftest qn-shape
  (testing "qualified construction + projection"
    (let [a (anchor/qn-anchor "my.ns" "foo")]
      (is (= :anchor/qn (anchor/anchor->variant a)))
      (is (= :form-ref/qualified
             (:adt/variant (anchor/anchor->form-ref a))))
      (is (= "foo" (anchor/anchor->short-name a)))
      (is (= "my.ns" (anchor/anchor->ns a)))
      (is (= "my.ns/foo" (anchor/anchor->qn a))))))

(deftest short-shape
  (testing "short construction + projection"
    (let [a (anchor/short-anchor "foo")]
      (is (= :anchor/short (anchor/anchor->variant a)))
      (is (= :form-ref/short
             (:adt/variant (anchor/anchor->form-ref a))))
      (is (= "foo" (anchor/anchor->short-name a)))
      (is (nil? (anchor/anchor->qn a)))
      (is (nil? (anchor/anchor->ns a))))))

(deftest parse-recognises-slash
  (testing "final slash separates namespace and local name"
    (let [a (anchor/parse-anchor "x/y.z/foo-bar?")]
      (is (= :anchor/qn (anchor/anchor->variant a)))
      (is (= "x/y.z" (anchor/anchor->ns a)))
      (is (= "foo-bar?" (anchor/anchor->short-name a)))))
  (testing "string without slash parses to short"
    (let [a (anchor/parse-anchor "foo")]
      (is (= :anchor/short (anchor/anchor->variant a)))
      (is (= "foo" (anchor/anchor->short-name a))))))

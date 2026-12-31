;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.parse-qn-test
  "Property + unit tests for hive-shape.fs.ops/parse-qn.

   Contracts pinned here:
   - \"ns/fn\" -> [ns fn]; \"ns/fn::d\" -> [ns fn d]
   - the ::dispatch suffix is stripped at the FIRST \"::\" BEFORE the '/'
     split, so a namespaced dispatch literal (\"ns/fn::cmd/create\") keeps
     its own '/' intact and the base still resolves ns/fn
   - the base splits at its LAST '/', so multi-slash bases yield
     [\"a/b\" \"c\"] for \"a/b/c\"
   - a blank dispatch after \"::\" is dropped: 2-tuple, not 3-tuple
   - nil for non-string input and for any base without '/'
   - backward compat: (second (parse-qn qn)) is always the fn name"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-shape.fs.ops :as ops]))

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

(def gen-dispatch
  "Generator for a non-blank dispatch literal: a bare symbol string, or a
   namespaced one containing its own '/' (e.g. \"cmd/create\")."
  (gen/one-of
   [gen-sym
    (gen/let [d-ns gen-symbol-segment
              d-name gen-sym]
      (str d-ns "/" d-name))]))

;; =============================================================================
;; Properties
;; =============================================================================

(defspec roundtrip-plain-qn 200
  (prop/for-all [ns gen-ns
                 sym gen-sym]
    (= [ns sym] (ops/parse-qn (str ns "/" sym)))))

(defspec roundtrip-dispatch-qn-including-slash-bearing-dispatch 200
  (prop/for-all [ns gen-ns
                 sym gen-sym
                 d gen-dispatch]
    (= [ns sym d] (ops/parse-qn (str ns "/" sym "::" d)))))

(defspec second-is-always-the-fn-name 200
  (prop/for-all [ns gen-ns
                 sym gen-sym
                 d gen-dispatch]
    (and (= sym (second (ops/parse-qn (str ns "/" sym))))
         (= sym (second (ops/parse-qn (str ns "/" sym "::" d)))))))

(defspec multi-slash-base-splits-at-last-slash 200
  (prop/for-all [ns gen-ns
                 mid gen-symbol-segment
                 sym gen-sym]
    (= [(str ns "/" mid) sym]
       (ops/parse-qn (str ns "/" mid "/" sym)))))

(defspec slashless-base-is-nil 200
  (prop/for-all [s gen-ns]
    (nil? (ops/parse-qn s))))

(defspec total-on-arbitrary-strings 200
  (prop/for-all [s gen/string]
    (let [r (ops/parse-qn s)]
      (or (nil? r)
          (and (vector? r)
               (<= 2 (count r) 3)
               (every? string? r))))))

;; =============================================================================
;; Unit edges
;; =============================================================================

(deftest parse-qn-shapes
  (testing "documented result shapes"
    (doseq [[label qn expected]
            [["plain ns/fn"                          "my.ns/calc"             ["my.ns" "calc"]]
             ["dispatch suffix"                      "my.ns/calc::premium"    ["my.ns" "calc" "premium"]]
             ["namespaced dispatch keeps its slash"  "my.ns/calc::cmd/create" ["my.ns" "calc" "cmd/create"]]
             ["dispatch split at FIRST ::"           "my.ns/calc::a::b"       ["my.ns" "calc" "a::b"]]
             ["multi-slash base splits at last /"    "a/b/c"                  ["a/b" "c"]]
             ["blank dispatch dropped -> 2-tuple"    "my.ns/calc::"           ["my.ns" "calc"]]
             ["whitespace dispatch dropped"          "my.ns/calc::   "        ["my.ns" "calc"]]
             ["empty ns part before /"               "/calc"                  ["" "calc"]]
             ["empty fn part after /"                "my.ns/"                 ["my.ns" ""]]]]
      (testing label
        (is (= expected (ops/parse-qn qn)))))))

(deftest parse-qn-nil-cases
  (testing "nil for non-strings and for bases without '/'"
    (doseq [[label qn]
            [["nil input"                        nil]
             ["number input"                     42]
             ["keyword input"                    :my.ns/calc]
             ["symbol input"                     'my.ns/calc]
             ["vector input"                     ["my.ns" "calc"]]
             ["bare name, no slash"              "calc"]
             ["dotted ns, no slash"              "my.ns.calc"]
             ["empty string"                     ""]
             ["dispatch only, empty base"        "::create"]
             ["only slash lives in the dispatch" "::cmd/create"]
             ["'::' before the only slash"       "ns::weird/fn"]]]
      (testing label
        (is (nil? (ops/parse-qn qn)))))))

(deftest parse-qn-result-arity
  (testing "dispatch is the optional 3rd element"
    (is (= 2 (count (ops/parse-qn "a/b"))))
    (is (= 3 (count (ops/parse-qn "a/b::c"))))
    (is (= 2 (count (ops/parse-qn "a/b::"))))))

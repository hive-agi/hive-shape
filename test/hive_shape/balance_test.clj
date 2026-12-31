;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.balance-test
  "Coverage for the delimiter-balance scanner (parse.balance/scan-balance) and
   its enrichment of the three edit entry points (insert-form, splice-form-at,
   splice-sexp-at).

   Facets:
     (1) unit    — one case per imbalance class: missing / extra / mismatch /
                   unterminated-string, plus the four no-false-positive contexts
                   (paren in string, in comment, in char literal, in regex) and a
                   balanced multi-form body.
     (2) message — the actionable hint text pins the required shape.
     (3) schema  — hive-schemas free coverage: every scan-balance output conforms
                   to schema.balance/Balance (totality over arbitrary strings).
     (4) property— NO FALSE POSITIVES: any renderable valid form (schema.render/Form
                   → emit.render/render-form) scans :balanced? true. The rewrite-clj
                   parser stays the authority; the scanner must never reject a body
                   the reader accepts.
     (5) mutation— a raw open==close count, blind to strings/comments/chars, is
                   caught; an always-balanced scanner is caught.
     (6) wiring  — each edit surface returns the enriched {:reason :unbalanced-body}
                   error on an unbalanced :new-body, and proceeds on a balanced one."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-shape.parse.balance :as balance]
            [hive-shape.schema.balance :as sb]
            [hive-shape.schema.render :as rs]
            [hive-shape.emit.render :as render]
            [hive-shape.core :as sc]
            [clojure.test.check.generators :as gen]))

;; ============================================================================
;; (1) unit — one case per class; scanner is aware of string/comment/char/regex
;; ============================================================================

(deftest missing-closer-is-unbalanced
  (let [r (balance/scan-balance "(defn foo [x]")]
    (is (false? (:balanced? r)))
    (is (= :unbalanced-body (:reason r)))
    (is (= {:paren 1} (:missing r)))
    (is (= {:delim "(" :line 1 :col 1} (:first-unclosed r)))))

(deftest missing-multiple-closers-counts-by-kind
  (let [r (balance/scan-balance "(defn foo [x")]
    (is (false? (:balanced? r)))
    (is (= {:paren 1 :bracket 1} (:missing r)))
    (is (= "(" (get-in r [:first-unclosed :delim])))))

(deftest extra-closer-is-unbalanced
  (let [r (balance/scan-balance "(foo))")]
    (is (false? (:balanced? r)))
    (is (= :unbalanced-body (:reason r)))
    (is (= {:paren 1} (:extra r)))))

(deftest mismatched-delims-are-unbalanced
  (let [r (balance/scan-balance "[a}")]
    (is (false? (:balanced? r)))
    (is (= :unbalanced-body (:reason r)))
    (is (= {:delim "[" :line 1 :col 1} (get-in r [:mismatch :open])))
    (is (= {:delim "}" :line 1 :col 3} (get-in r [:mismatch :close])))))

(deftest unterminated-string-is-flagged
  (let [r (balance/scan-balance "(def x \"abc")]
    (is (false? (:balanced? r)))
    (is (= :unterminated-string (:reason r)))
    (is (= {:delim "\"" :line 1 :col 8} (:string-open r)))))

(deftest paren-inside-string-does-not-count
  (is (:balanced? (balance/scan-balance "(str \"(\")")))
  (is (:balanced? (balance/scan-balance "(str \")))]}\")"))))

(deftest paren-inside-comment-does-not-count
  (is (:balanced? (balance/scan-balance "(foo) ; )( ] }")))
  (is (:balanced? (balance/scan-balance "(foo)\n;; ))))\n"))))

(deftest paren-in-char-literal-does-not-count
  (is (:balanced? (balance/scan-balance "(f \\( \\) \\[ \\])"))
      "char-literal parens/brackets are literals, not delimiters")
  (is (:balanced? (balance/scan-balance "(f \\; \\\")"))
      "char-literal semicolon and quote do not start a comment or string"))

(deftest paren-in-regex-literal-does-not-count
  (is (:balanced? (balance/scan-balance "(re-find #\"[)]\" s)")))
  (is (:balanced? (balance/scan-balance "(re-matches #\"\\(\\d+\\)\" s)"))))

(deftest balanced-multi-form-body-is-balanced
  (is (:balanced? (balance/scan-balance "(def a 1)\n(def b 2)\n(defn c [] (+ a b))")))
  (is (:balanced? (balance/scan-balance "  \n(def a 1)  \n"))))

(deftest blank-and-comment-only-bodies-are-balanced
  (is (:balanced? (balance/scan-balance "")))
  (is (:balanced? (balance/scan-balance "   \n\t")))
  (is (:balanced? (balance/scan-balance ";; just a comment"))))

;; ============================================================================
;; (2) message — the actionable hint pins the required shape
;; ============================================================================

(deftest error-messages-carry-delimiter-hint
  (testing "missing names the count, the closer and the first unclosed opener"
    (is (= "new-body is unbalanced: missing 1 closing ')' — first unclosed '(' opened at line 1, col 1"
           (:error (balance/scan-balance "(defn foo [x]")))))
  (testing "extra names the count, the closer and its position"
    (is (= "new-body is unbalanced: 1 extra ')' at line 1, col 6"
           (:error (balance/scan-balance "(foo))")))))
  (testing "mismatch names both the opener and the wrong closer with positions"
    (is (= "new-body is unbalanced: '[' opened at line 1, col 1 closed by '}' at line 1, col 3"
           (:error (balance/scan-balance "[a}")))))
  (testing "multi-line coordinates are 1-based"
    (is (= "new-body is unbalanced: missing 1 closing ']' — first unclosed '[' opened at line 2, col 3"
           (:error (balance/scan-balance "(ok)\n  [x"))))))

;; ============================================================================
;; (3) schema — hive-schemas free coverage: totality + output conformance
;; ============================================================================

;; THEOREM: scan-balance is total over every string and always yields a Balance.
(hst/deftrifecta-from-schema scan-balance-always-conforms
  hive-shape.parse.balance/scan-balance
  {:in  :string
   :out sb/Balance
   :rel (fn [_in out]
          (and (boolean? (:balanced? out))
               (if (:balanced? out)
                 (= #{:balanced?} (set (keys out)))
                 (and (string? (:error out)) (keyword? (:reason out))))))
   :mutation false
   :num-tests 300})

;; ============================================================================
;; (4) property — NO FALSE POSITIVES over renderable valid forms
;; ============================================================================

;; size 30 caps a generated form near 13 KB. Unbounded test.check sizing
;; reaches ~300 KB, and render-form costs ~31 us/char, so the same 300 cases
;; take 113 s instead of 7 s.
(defspec rendered-valid-forms-are-always-balanced 300
  (prop/for-all [form (gen/resize 30 (mg/generator rs/Form))]
    (:balanced? (balance/scan-balance (render/render-form form)))))

;; ============================================================================
;; (5) mutation — would a blind scanner be CAUGHT?
;; ============================================================================

(mut/deftest-mutations scan-balance-catches-mutants
  hive-shape.parse.balance/scan-balance
  [["raw open==close count, blind to strings/comments/char/regex"
    (fn [s]
      {:balanced? (= (count (filter #{\( \[ \{} s))
                     (count (filter #{\) \] \}} s)))})]
   ["always balanced — never catches an imbalance"
    (fn [_] {:balanced? true})]]
  (fn []
    ;; string context: a raw count sees 2 '(' vs 1 ')' and cries unbalanced
    (is (:balanced? (balance/scan-balance "(str \"(\")")))
    ;; mismatch: raw count sees 1 open + 1 close and calls it balanced
    (is (false? (:balanced? (balance/scan-balance "[a}"))))
    ;; plain missing closer: kills the always-balanced mutant
    (is (false? (:balanced? (balance/scan-balance "(defn foo [x]"))))))

;; ============================================================================
;; (6) wiring — the three edit surfaces enrich the unbalanced-body failure path
;; ============================================================================

(def ^:private src
  (str "(ns my.ex)\n\n(defn alpha [x] (inc x))\n"))

(deftest insert-form-enriches-unbalanced-body
  (let [r (sc/insert-form {:source src :after "alpha" :new-body "(defn b [x] (inc x)"})]
    (is (= :unbalanced-body (:reason r)))
    (is (str/includes? (:error r) "missing 1 closing ')'"))
    (is (nil? (:new-content r)) "no insertion happens on an unbalanced body"))
  (testing "a balanced body still inserts"
    (let [r (sc/insert-form {:source src :after "alpha" :new-body "(defn b [x] (inc x))"})]
      (is (nil? (:error r)))
      (is (= 1 (:form-count r))))))

(deftest splice-form-at-enriches-unbalanced-body
  (let [r (sc/splice-form-at {:source src :line 3 :new-body "(defn alpha [x] [x}"})]
    (is (= :unbalanced-body (:reason r)))
    (is (str/includes? (:error r) "closed by"))
    (is (nil? (:new-content r))))
  (testing "a balanced body still splices"
    (let [r (sc/splice-form-at {:source src :line 3 :new-body "(defn alpha [x] (dec x))"})]
      (is (nil? (:error r)))
      (is (some? (:new-content r))))))

(deftest splice-sexp-at-enriches-unbalanced-body
  (let [r (sc/splice-sexp-at {:source src :target-line 3 :target-col 17 :new-body "(inc x"})]
    (is (= :unbalanced-body (:reason r)))
    (is (str/includes? (:error r) "missing 1 closing ')'"))
    (is (nil? (:new-content r))))
  (testing "a balanced inner form still splices"
    (let [r (sc/splice-sexp-at {:source src :target-line 3 :target-col 17 :new-body "(dec x)"})]
      (is (nil? (:error r)))
      (is (some? (:new-content r))))))

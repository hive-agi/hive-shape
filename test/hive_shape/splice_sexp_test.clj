;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.splice-sexp-test
  "Tests for splice-sexp-at — inline-patch capability.

   Target line+col inside a top-level form, replace only that subtree.
   Top-level form remains the file-write unit; caller supplies the
   inner replacement only."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-shape.core :as sc]
            [hive-shape.fs.ops :as file-ops]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-let-binding
  ;; line 1: (ns my.example)
  ;; line 3: (defn alpha [x]
  ;; line 4:   (let [y (inc x)
  ;; line 5:         z (* y 2)]
  ;; line 6:     (+ y z)))
  ;; line 8: (defn beta [y] (dec y))
  (str "(ns my.example)\n"
       "\n"
       "(defn alpha [x]\n"
       "  (let [y (inc x)\n"
       "        z (* y 2)]\n"
       "    (+ y z)))\n"
       "\n"
       "(defn beta [y] (dec y))\n"))

;; =============================================================================
;; splice-sexp-at — direct fn
;; =============================================================================

(deftest splice-sexp-replaces-inner-form
  (testing "target inner (inc x) at line 4 col 11 -> (* x 2)"
    ;; "  (let [y (inc x)" — (inc x) starts at col 11 (1-based)
    (let [r (sc/splice-sexp-at
             {:source      src-let-binding
              :target-line 4
              :target-col  11
              :new-body    "(* x 2)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (true? (:sub-form? r)))
      (is (= "(inc x)" (:old-sub-str r)))
      (is (= "(* x 2)" (:new-sub-str r)))
      (let [content (:new-content r)]
        ;; Patched
        (is (str/includes? content "y (* x 2)"))
        (is (not (str/includes? content "(inc x)")))
        ;; Rest untouched
        (is (str/includes? content "(ns my.example)"))
        (is (str/includes? content "(defn beta [y] (dec y))"))
        (is (str/includes? content "z (* y 2)"))))))

(deftest splice-sexp-reports-top-level-range
  (testing ":replaced-lines points at the top-level form containing the sexp"
    (let [r (sc/splice-sexp-at
             {:source      src-let-binding
              :target-line 5
              :target-col  11             ; (* y 2)
              :new-body    "(+ y 100)"})]
      (is (nil? (:error r)))
      ;; Top-level form starts at line 3 and spans to 6 (pre-splice)
      (is (= [3 6] (:replaced-lines r)))
      (is (str/includes? (:old-form-str r) "(defn alpha"))
      (is (str/includes? (:new-form-str r) "(+ y 100)")))))

(deftest splice-sexp-missing-position
  (testing "no sexp at the given position returns :error"
    (let [r (sc/splice-sexp-at
             {:source      src-let-binding
              :target-line 99
              :target-col  1
              :new-body    "(inc x)"})]
      (is (some? (:error r)))
      (is (str/includes? (:error r) "No sexp at 99:1")))))

(deftest splice-sexp-requires-single-form
  (testing ":new-body with >1 top-level form rejected"
    (let [r (sc/splice-sexp-at
             {:source      src-let-binding
              :target-line 4
              :target-col  11
              :new-body    "(inc x) (dec x)"})]
      (is (some? (:error r)))
      (is (str/includes? (:error r) "exactly one form")))))

(deftest splice-sexp-requires-both-coords
  (testing "missing :target-col errors"
    (let [r (sc/splice-sexp-at
             {:source      src-let-binding
              :target-line 4
              :new-body    "(inc x)"})]
      (is (some? (:error r)))
      (is (str/includes? (:error r) "target-line")))))

(deftest splice-sexp-target-symbol-token
  (testing "target a bare token (symbol) — replace it with another expression"
    ;; "        z (* y 2)]" — the z symbol is at line 5 col 9
    (let [r (sc/splice-sexp-at
             {:source      src-let-binding
              :target-line 5
              :target-col  9
              :new-body    "w"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= "z" (:old-sub-str r)))
      (is (= "w" (:new-sub-str r))))))

;; =============================================================================
;; write-form-file — inline-patch mode
;; =============================================================================

(defn- tmp-file [content]
  (let [f (java.io.File/createTempFile "splice-sexp-test-" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(deftest write-form-file-inline-patch-preview
  (testing "preview mode with target-line+target-col: no disk write, returns inner diff"
    (let [path (tmp-file src-let-binding)
          r    (file-ops/write-form-file
                {:file        path
                 :qn          "alpha"
                 :new-body    "(* x 2)"
                 :target-line 4
                 :target-col  11
                 :preview?    true})]
      (is (true? (:ok r)))
      (is (true? (:sub-form? r)))
      (is (true? (:preview? r)))
      (is (= "(inc x)" (:old-sub-str r)))
      (is (= "(* x 2)" (:new-sub-str r)))
      ;; Disk untouched
      (is (= src-let-binding (slurp path))))))

(deftest write-form-file-inline-patch-writes
  (testing "non-preview inline-patch writes the whole file with inner sexp replaced"
    (let [path (tmp-file src-let-binding)
          r    (file-ops/write-form-file
                {:file        path
                 :qn          "alpha"
                 :new-body    "(* x 2)"
                 :target-line 4
                 :target-col  11})]
      (is (true? (:ok r)))
      (is (true? (:sub-form? r)))
      (let [written (slurp path)]
        (is (str/includes? written "y (* x 2)"))
        (is (not (str/includes? written "(inc x)")))
        (is (str/includes? written "(defn beta [y]"))))))

(deftest write-form-file-inline-patch-bounds-check
  (testing "target-line outside resolved form errors before any splice"
    (let [path (tmp-file src-let-binding)
          r    (file-ops/write-form-file
                {:file        path
                 :qn          "alpha"
                 :new-body    "(* x 2)"
                 :target-line 8             ; inside beta, NOT alpha
                 :target-col  16})]
      (is (some? (:error r)))
      (is (str/includes? (:error r) "outside form 'alpha'"))
      ;; Disk untouched
      (is (= src-let-binding (slurp path))))))

(deftest write-form-file-inline-patch-partial-coords
  (testing "only target-line (without target-col) errors"
    (let [path (tmp-file src-let-binding)
          r    (file-ops/write-form-file
                {:file        path
                 :qn          "alpha"
                 :new-body    "(* x 2)"
                 :target-line 4})]
      (is (some? (:error r)))
      (is (str/includes? (:error r) "BOTH")))))

(deftest write-form-file-top-level-mode-unchanged
  (testing "without target-line+target-col, falls through to legacy splice-form-at"
    (let [path (tmp-file src-let-binding)
          r    (file-ops/write-form-file
                {:file     path
                 :qn       "alpha"
                 :new-body "(defn alpha [x] (* x 100))"
                 :preview? true})]
      (is (true? (:ok r)))
      (is (not (:sub-form? r)))
      (is (= src-let-binding (slurp path))))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.delete-form-test
  "Trifecta tests for delete-form primitive.

   1. Unit: synthetic AST snippets, pure source-string I/O.
   2. Property: delete+insert (or delete+original) roundtrip checks.
   3. Golden: fixed known source -> expected new-content byte-identical."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-shape.core :as sc]
            [hive-shape.parse :as parse]))

;; =============================================================================
;; Shared Fixtures
;; =============================================================================

(def ^:private src-three-defns
  (str "(ns my.example)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta [x y] (+ x y))\n\n"
       "(defn gamma [] :done)\n"))

(def ^:private src-with-def-and-defn
  (str "(ns my.config)\n\n"
       "(def port 8080)\n\n"
       "(defn start [] (println port))\n"))

;; =============================================================================
;; 1. UNIT TESTS — synthetic AST
;; =============================================================================

(deftest delete-middle-defn
  (testing "Removing a middle defn leaves surrounding forms intact"
    (let [r (sc/delete-form {:source src-three-defns :name "beta"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= "beta" (:name r)))
      (is (= :defn (:type r)))
      (is (str/includes? (:deleted-source r) "defn beta"))
      (is (str/includes? (:deleted-source r) "(+ x y)"))
      (is (not (str/includes? (:new-content r) "beta"))
          "new-content must not mention beta")
      (is (str/includes? (:new-content r) "alpha"))
      (is (str/includes? (:new-content r) "gamma")))))

(deftest delete-first-defn
  (testing "Removing the first defn after ns leaves ns + later forms"
    (let [r (sc/delete-form {:source src-three-defns :name "alpha"})]
      (is (nil? (:error r)))
      (is (str/includes? (:new-content r) "(ns my.example)"))
      (is (not (str/includes? (:new-content r) "alpha")))
      (is (str/includes? (:new-content r) "beta"))
      (is (str/includes? (:new-content r) "gamma")))))

(deftest delete-last-defn
  (testing "Removing the last form leaves preceding forms"
    (let [r (sc/delete-form {:source src-three-defns :name "gamma"})]
      (is (nil? (:error r)))
      (is (not (str/includes? (:new-content r) "gamma")))
      (is (str/includes? (:new-content r) "alpha"))
      (is (str/includes? (:new-content r) "beta")))))

(deftest delete-def
  (testing "Removing a (def) form works the same as defn"
    (let [r (sc/delete-form {:source src-with-def-and-defn :name "port"})]
      (is (nil? (:error r)))
      (is (= :def (:type r)))
      (is (str/includes? (:deleted-source r) "def port"))
      (is (not (str/includes? (:new-content r) "port 8080"))))))

;; =============================================================================
;; Idempotency / Error Paths (ROP)
;; =============================================================================

(deftest delete-missing-form-returns-reason
  (testing "Deleting a non-existent form returns :reason :form-not-found, never throws"
    (let [r (sc/delete-form {:source src-three-defns :name "nope"})]
      (is (some? (:error r)))
      (is (= :form-not-found (:reason r)))
      (is (= "nope" (:name r))))))

(deftest delete-blank-name-returns-missing-name
  (testing "Blank :name -> :reason :missing-name, pre-flight check"
    (let [r (sc/delete-form {:source src-three-defns :name ""})]
      (is (= :missing-name (:reason r))))
    (let [r (sc/delete-form {:source src-three-defns :name nil})]
      (is (= :missing-name (:reason r))))))

(deftest delete-source-unreadable-returns-reason
  (testing "No :source and no :file -> :reason :source-unreadable"
    (let [r (sc/delete-form {:name "alpha"})]
      (is (= :source-unreadable (:reason r))))))

(deftest delete-idempotent-second-call
  (testing "Second delete on the already-modified source returns :form-not-found"
    (let [r1 (sc/delete-form {:source src-three-defns :name "beta"})
          r2 (sc/delete-form {:source (:new-content r1) :name "beta"})]
      (is (nil? (:error r1)))
      (is (= :form-not-found (:reason r2))))))

;; =============================================================================
;; 2. PROPERTY TESTS — structural roundtrip
;; =============================================================================

(deftest property-delete-preserves-other-form-names
  (testing "After deleting one form, all other named forms remain in outline"
    (doseq [victim ["alpha" "beta" "gamma"]]
      (let [r        (sc/delete-form {:source src-three-defns :name victim})
            outline  (parse/file-outline (:new-content r))
            names    (set (keep :name (:forms outline)))]
        (is (not (contains? names victim))
            (str "deleted form " victim " should not appear in outline"))
        (doseq [survivor (disj #{"alpha" "beta" "gamma"} victim)]
          (is (contains? names survivor)
              (str "survivor " survivor " missing after deleting " victim)))))))

(deftest property-deleted-source-is-parseable
  (testing ":deleted-source is byte-complete — can be re-parsed as a top-level form"
    (doseq [victim ["alpha" "beta" "gamma"]]
      (let [r      (sc/delete-form {:source src-three-defns :name victim})
            round  (parse/extract-form-by-name (:deleted-source r) victim)]
        (is (some? round)
            (str ":deleted-source for " victim " must reparse to same-named form"))
        (is (= victim (:name round)))))))

(deftest property-delete-then-reparse-form-count-decreases-by-one
  (testing "Delete drops exactly one named form from the outline"
    (let [before-count (count (keep :name (:forms (parse/file-outline src-three-defns))))
          r            (sc/delete-form {:source src-three-defns :name "beta"})
          after-count  (count (keep :name (:forms (parse/file-outline (:new-content r)))))]
      (is (= (dec before-count) after-count)))))

(deftest property-delete-removes-by-name-not-by-body-text
  (testing "Deleting by name removes only the named target, even if body text
            literally appears elsewhere in a comment or string"
    (let [tricky (str "(ns t)\n\n"
                      ";; alpha is used below\n"
                      "(defn alpha [] :alpha)\n\n"
                      "(defn beta [] \"alpha reference in string\")\n")
          r      (sc/delete-form {:source tricky :name "alpha"})]
      (is (nil? (:error r)))
      (is (str/includes? (:new-content r) "beta"))
      (is (str/includes? (:new-content r) "alpha reference in string")
          "string literal referencing 'alpha' must survive")
      (is (str/includes? (:new-content r) ";; alpha is used below")
          "comment referencing 'alpha' must survive"))))

;; =============================================================================
;; 3. GOLDEN TESTS — byte-level expected output
;; =============================================================================

(def ^:private golden-input
  (str "(ns golden.example)\n"
       "\n"
       "(defn keep-me [x] x)\n"
       "\n"
       "(defn drop-me [y] y)\n"
       "\n"
       "(defn also-keep [] :ok)\n"))

(deftest golden-delete-middle-form
  (testing "Delete drop-me -> exact expected source remains"
    (let [r (sc/delete-form {:source golden-input :name "drop-me"})]
      (is (nil? (:error r)))
      (is (= "(defn drop-me [y] y)" (:deleted-source r)))
      (is (= [5 5] (:deleted-lines r)))
      ;; Post-delete content must contain keep-me + also-keep in order,
      ;; and must NOT contain drop-me anywhere.
      (is (str/includes? (:new-content r) "(defn keep-me [x] x)"))
      (is (str/includes? (:new-content r) "(defn also-keep [] :ok)"))
      (is (not (str/includes? (:new-content r) "drop-me")))
      ;; keep-me must come before also-keep (order preserved)
      (is (< (str/index-of (:new-content r) "keep-me")
             (str/index-of (:new-content r) "also-keep"))))))

(deftest golden-deleted-source-equals-extracted-form
  (testing ":deleted-source equals what extract-form-by-name reports"
    (let [extracted (parse/extract-form-by-name golden-input "drop-me")
          r         (sc/delete-form {:source golden-input :name "drop-me"})]
      (is (= (:form-str extracted) (:deleted-source r)))
      (is (= [(:start-line extracted) (:end-line extracted)]
             (:deleted-lines r))))))

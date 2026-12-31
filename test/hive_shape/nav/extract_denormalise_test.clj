;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav.extract-denormalise-test
  "extract-form must hand back what is in the FILE, not what the reader saw.

   A dialect file is READ through a normaliser because the reader cannot read
   raw elisp. The normaliser is a regex over source text, so it rewrites `1+`
   to `+1` everywhere the token appears, INCLUDING inside string literals.
   Returning that view meant the obvious workflow — extract a form, edit the
   string, splice it back — silently corrupted the file, with no error and no
   coordinate shift to notice, because the rewrite is length-preserving."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [hive-shape.nav.dialect :as dialect]
            [hive-shape.nav.cljel :as cljel]
            [hive-shape.nav :as nav]
            [hive-shape.nav.match :as match]
            [hive-shape.edit :as edit]
            [hive-shape.validate :as edit-ns]))

(defn- restoring-registry [f]
  (let [before (dialect/registrations)]
    (try
      (f)
      (finally
        (doseq [[scope entries] (dialect/registrations)
                [ext _]         entries]
          (when-not (get-in before [scope ext])
            (dialect/unregister! ext scope)))))))

(use-fixtures :each restoring-registry)

(defn- temp-file [ext content]
  (let [f (doto (java.io.File/createTempFile "denorm-" (str "." ext)) .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

(def ^:private elisp
  (str "(defun inc-it (n) (1+ n))\n\n"
       "(defun dec-it (n) (1- n))\n\n"
       "(defun slashy () ?/)\n\n"
       "(defun talky () \"a 1+ b 1- c\")\n"))

;; ---------------------------------------------------------------------------
;; The bug
;; ---------------------------------------------------------------------------

(deftest extracted-form-str-is-the-raw-file-text
  (let [f (temp-file "cljel" elisp)]
    (testing "elisp tokens come back as written, on every rule"
      (is (= "(defun inc-it (n) (1+ n))" (:form-str (match/extract-form {:file f :name "inc-it"}))))
      (is (= "(defun dec-it (n) (1- n))" (:form-str (match/extract-form {:file f :name "dec-it"}))))
      (is (= "(defun slashy () ?/)"      (:form-str (match/extract-form {:file f :name "slashy"})))))
    (testing "STRING LITERAL contents survive too — the normaliser rewrites those as well"
      (is (= "(defun talky () \"a 1+ b 1- c\")"
             (:form-str (match/extract-form {:file f :name "talky"})))))
    (testing "the recovered span is flagged as raw, not normalised"
      (is (nil? (:normalised? (match/extract-form {:file f :name "inc-it"})))))))

(deftest every-extracted-span-occurs-verbatim-in-the-file
  (testing "the property the fix is actually about: :form-str is a substring of the raw file"
    (let [f   (temp-file "cljel" elisp)
          raw (slurp f)]
      (doseq [nm ["inc-it" "dec-it" "slashy" "talky"]]
        (let [{:keys [form-str]} (match/extract-form {:file f :name nm})]
          (is (str/includes? raw form-str)
              (str "'" nm "' came back as text that is NOT in the file")))))))

(deftest extract-then-splice-back-is-a-fixpoint
  (testing "the workflow the bug was about: read a form out, put it back unchanged"
    (let [f   (temp-file "cljel" elisp)
          raw (slurp f)]
      (doseq [nm ["inc-it" "dec-it" "slashy" "talky"]]
        (let [{:keys [form-str start-line]} (match/extract-form {:file f :name nm})
              spliced (edit/splice-form-at {:file f :line start-line :new-body form-str})]
          (is (nil? (:error spliced)) nm)
          (is (= raw (:new-content spliced))
              (str "round-tripping '" nm "' must not change a single byte")))))))

(deftest splicing-one-form-leaves-every-other-elisp-token-alone
  (testing "the whole-file hazard: z/root-string over the normalised view would
            rewrite 1+ everywhere, not just in the target"
    (let [f       (temp-file "cljel" elisp)
          {:keys [start-line]} (match/extract-form {:file f :name "inc-it"})
          spliced (edit/splice-form-at {:file f
                                        :line start-line
                                        :new-body "(defun inc-it (n) (1+ (1+ n)))"})]
      (is (nil? (:error spliced)))
      (is (str/includes? (:new-content spliced) "(defun inc-it (n) (1+ (1+ n)))")
          "the new body lands verbatim")
      (is (str/includes? (:new-content spliced) "(defun dec-it (n) (1- n))")
          "an untouched neighbour keeps its elisp")
      (is (str/includes? (:new-content spliced) "(defun slashy () ?/)"))
      (is (str/includes? (:new-content spliced) "\"a 1+ b 1- c\"")
          "and so does an untouched string literal")
      (is (not (str/includes? (:new-content spliced) "+1"))
          "nothing anywhere was normalised on the way out"))))

(deftest splice-sexp-at-patches-an-inner-sexp-without-touching-the-file-around-it
  (let [f (temp-file "cljel" elisp)
        r (edit/splice-sexp-at {:file f :target-line 1 :target-col 19
                                :new-body "(1+ (1+ n))"})]
    (is (nil? (:error r)))
    (testing "the caller's own elisp lands verbatim, not the reader's view of it"
      (is (= "(1+ (1+ n))" (:new-sub-str r)))
      (is (str/includes? (:new-content r) "(1+ (1+ n))")))
    (testing "the sexp that was replaced is reported as the FILE had it"
      (is (= "(1+ n)" (:old-sub-str r))))
    (testing "the containing form is reported raw on both sides"
      (is (= "(defun inc-it (n) (1+ n))" (:old-form-str r)))
      (is (= "(defun inc-it (n) (1+ (1+ n)))" (:new-form-str r))))
    (testing "and nothing else in the file was rewritten"
      (is (str/includes? (:new-content r) "(defun dec-it (n) (1- n))"))
      (is (str/includes? (:new-content r) "(defun slashy () ?/)"))
      (is (str/includes? (:new-content r) "\"a 1+ b 1- c\""))
      (is (not (str/includes? (:new-content r) "+1"))))))

(deftest splice-sexp-at-through-a-length-changing-dialect-is-refused
  (let [f (temp-file "grow" "(def a 1)\n\n(def b 2)\n")]
    (dialect/register! "grow" (fn [src] (str/replace src "(def a 1)" "(def aaaaa 1)")))
    (let [r (edit/splice-sexp-at {:file f :target-line 1 :target-col 9 :new-body "3"})]
      (is (= :dialect-not-length-preserving (:reason r)))
      (is (nil? (:new-content r))))))

(def ^:private elisp-with-ns
  (str "(ns my.el\n  (:require [clojure.string :as str]))\n\n" elisp))

(deftest ns-form-edits-change-the-ns-form-and-nothing-else
  (testing "ensure-require adds the dep and leaves every elisp token alone"
    (let [f (temp-file "cljel" elisp-with-ns)
          r (edit-ns/ensure-require {:file f :ns "clojure.set" :as "set"})]
      (is (nil? (:error r)))
      (is (str/includes? (:new-content r) "[clojure.set :as set]"))
      (is (str/includes? (:new-content r) "(defun inc-it (n) (1+ n))"))
      (is (str/includes? (:new-content r) "\"a 1+ b 1- c\""))
      (is (not (str/includes? (:new-content r) "+1")))))
  (testing "an idempotent ensure-require hands back the RAW file, byte for byte"
    (let [f   (temp-file "cljel" elisp-with-ns)
          raw (slurp f)
          r   (edit-ns/ensure-require {:file f :ns "clojure.string" :as "str"})]
      (is (false? (:changed? r)))
      (is (= raw (:new-content r))
          "a no-op that returns the reader's view is a whole-file rewrite")))
  (testing "ns-edit add-require, same property"
    (let [f (temp-file "cljel" elisp-with-ns)
          r (edit-ns/ns-edit {:file f :op :add-require :ns "clojure.walk" :as "walk"})]
      (is (str/includes? (:new-content r) "[clojure.walk :as walk]"))
      (is (str/includes? (:new-content r) "(defun dec-it (n) (1- n))"))
      (is (not (str/includes? (:new-content r) "+1")))))
  (testing "ns-edit rename-require rewrites ns AND alias in one contiguous region"
    (let [f (temp-file "cljel" elisp-with-ns)
          r (edit-ns/ns-edit {:file f :op :rename-require :ns "clojure.string"
                              :new-ns "clojure.string2" :new-as "s2"})]
      (is (str/includes? (:new-content r) "[clojure.string2 :as s2]"))
      (is (str/includes? (:new-content r) "(defun slashy () ?/)"))
      (is (not (str/includes? (:new-content r) "+1"))))))

(deftest ns-form-edits-through-a-length-changing-dialect-are-refused
  (let [f (temp-file "grow" "(ns a)\n\n(def b 2)\n")]
    (dialect/register! "grow" (fn [src] (str/replace src "(ns a)" "(ns aaaaa)")))
    (doseq [[label r] [["ensure-require" (edit-ns/ensure-require {:file f :ns "clojure.set"})]
                       ["ns-edit"        (edit-ns/ns-edit {:file f :op :add-require
                                                           :ns "clojure.set"})]]]
      (is (= :dialect-not-length-preserving (:reason r)) label)
      (is (nil? (:new-content r)) label))))

(deftest delete-form-removes-one-form-and-preserves-the-rest-raw
  (let [f (temp-file "cljel" elisp)
        r (edit/delete-form {:file f :name "dec-it"})]
    (is (nil? (:error r)))
    (is (= "(defun dec-it (n) (1- n))" (:deleted-source r))
        ":deleted-source is the raw text, not the reader's view")
    (is (not (str/includes? (:new-content r) "dec-it")))
    (is (str/includes? (:new-content r) "(defun inc-it (n) (1+ n))"))
    (is (str/includes? (:new-content r) "\"a 1+ b 1- c\""))
    (is (not (str/includes? (:new-content r) "+1")))))

(deftest an-edit-through-a-length-changing-dialect-is-refused
  (let [f (temp-file "grow" "(def a 1)\n\n(def b 2)\n")]
    (dialect/register! "grow" (fn [src] (str/replace src "(def a 1)" "(def aaaaa 1)")))
    (testing "splice refuses rather than writing at shifted offsets"
      (let [r (edit/splice-form-at {:file f :line 1 :new-body "(def c 3)"})]
        (is (= :dialect-not-length-preserving (:reason r)))
        (is (nil? (:new-content r)))))
    (testing "delete refuses the same way"
      (let [r (edit/delete-form {:file f :name "aaaaa"})]
        (is (= :dialect-not-length-preserving (:reason r)))
        (is (nil? (:new-content r)))))))

(deftest a-normaliser-that-changes-length-is-flagged-not-guessed
  (let [f (temp-file "grow" "(def a 1)\n")]
    (dialect/register! "grow" (fn [src] (str/replace src "(def a 1)" "(def aaaaa 1)")))
    (let [r (match/extract-form {:file f :name "aaaaa"})]
      (testing "the reader's view is still what found the form"
        (is (nil? (:error r)))
        (is (str/includes? (:form-str r) "aaaaa")))
      (testing "but the caller is TOLD the span is the reader's, not the file's"
        (is (true? (:normalised? r))
            "silently returning a length-shifted slice would be worse than saying so")))))

;; ---------------------------------------------------------------------------
;; Non-dialect paths are untouched
;; ---------------------------------------------------------------------------

(deftest a-plain-clojure-file-is-unaffected
  (let [f (temp-file "clj" "(ns a)\n\n(defn g [x] (+ x 1))\n")
        r (match/extract-form {:file f :name "g"})]
    (is (= "(defn g [x] (+ x 1))" (:form-str r)))
    (is (nil? (:normalised? r))
        "no normalisation happened, so there is nothing to flag"))
  (testing "a :source read with no :file has no dialect and is returned as given"
    (let [r (match/extract-form {:source "(defn h [] (1+ 2))" :name "h"})]
      (is (= "(defn h [] (1+ 2))" (:form-str r))))))

(deftest the-normaliser-itself-still-rewrites-what-the-reader-needs
  (testing "denormalisation restores the RESULT without weakening the read path"
    (is (= "(defun f (n) (+1 n))" (cljel/normalize-source "(defun f (n) (1+ n))")))
    (let [f (temp-file "cljel" elisp)]
      (is (= 4 (count (:forms (nav/outline {:file f}))))
          "all four defuns are still readable, which needs the normalised view"))))

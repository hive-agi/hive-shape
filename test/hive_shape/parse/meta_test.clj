;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.meta-test
  "Regression + property tests for metadata-unwrapping in
   `hive-shape.parse.meta`.

   Primary regression: an earlier bug report
     `carto scan leaks ^:metadata into qn`
   Root cause: `unwrap-meta-name` only matched rewrite-clj's `:meta` tag
   and fell through `z/string` for `:meta*` (the `#^meta value` legacy
   reader form), leaking literals like `\"#^String harvest-foo\"` into
   qn short-names — poisoning every downstream KG edge keyed on that qn.

   These tests lock the contract: for any def-like form with any
   metadata shape (modern `^meta`, legacy `#^meta`, stacked, type-hint,
   keyword, map), the extracted short-name is the bare symbol string
   with NO `^` / `#^` / metadata literal leakage."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-shape.parse :as parse]
            [hive-shape.parse.meta :as pmeta]))

;; =============================================================================
;; Generators — metadata forms x def shapes
;; =============================================================================

(def gen-bare-name
  "Valid Clojure symbol names we expect to see on def-like forms."
  (gen/fmap (fn [n] (str "harvest-foo-" n)) (gen/choose 1 9999)))

(def gen-meta-form
  "Generator of a metadata literal that legally prefixes a symbol.
   Covers all syntaxes rewrite-clj can tag as :meta or :meta*."
  (gen/one-of
    [;; Keyword metadata: ^:deprecated
     (gen/fmap (fn [k] (str "^:" k))
               (gen/elements ["deprecated" "private" "dynamic" "const"]))
     ;; Map metadata: ^{:doc \"x\"} / ^{:tag String}
     (gen/elements ["^{:doc \"x\"}"
                    "^{:tag String}"
                    "^{:added \"1.0\"}"
                    "^{:deprecated true}"])
     ;; Type-hint metadata: ^String / ^long
     (gen/elements ["^String" "^long" "^clojure.lang.IFn"])
     ;; Legacy #^ reader form (the bug that escaped the :meta-only check)
     (gen/elements ["#^String" "#^:private" "#^{:tag String}"])]))

(def gen-meta-prefix
  "Generator of a whitespace-joined stack of 1-3 metadata literals.
   Models `^:private ^:deprecated ^String foo` etc."
  (gen/let [n     (gen/choose 1 3)
            metas (gen/vector gen-meta-form n)]
    (str/join " " metas)))

(def gen-def-keyword
  "The def-like head token that wraps the metadata-tagged name."
  (gen/elements ["defn" "defn-" "def" "defonce" "defmulti"
                 "defrecord" "deftype" "defprotocol" "defmacro"]))

(def gen-form-type
  "Map def-keyword string to the form-type keyword `extract-form-name`
   expects. Kept in sync with `tokens/classify-form-type`."
  (gen/elements
    [[:defn       "defn"]
     [:defn-      "defn-"]
     [:def        "def"]
     [:defonce    "defonce"]
     [:defmulti   "defmulti"]
     [:defrecord  "defrecord"]
     [:deftype    "deftype"]
     [:defprotocol "defprotocol"]
     [:defmacro   "defmacro"]]))

;; =============================================================================
;; Unit regressions — lock each bug shape
;; =============================================================================

(deftest unwrap-meta-name-regressions
  (testing "^meta forms unwrap to bare symbol"
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "^:deprecated harvest-foo"))))
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "^{:doc \"x\"} harvest-foo"))))
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "^String harvest-foo")))))

  (testing "stacked ^meta forms unwrap through all layers"
    (is (= "harvest-foo"
           (pmeta/unwrap-meta-name (z/of-string "^:private ^:deprecated harvest-foo"))))
    (is (= "harvest-foo"
           (pmeta/unwrap-meta-name (z/of-string "^:private ^String ^:deprecated harvest-foo")))))

  (testing "#^meta (legacy reader) forms unwrap to bare symbol
            (an earlier bug report regression)"
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "#^String harvest-foo"))))
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "#^{:tag String} harvest-foo"))))
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "#^:private harvest-foo")))))

  (testing "mixed ^ / #^ stacking unwraps fully"
    (is (= "harvest-foo"
           (pmeta/unwrap-meta-name (z/of-string "^:private #^String harvest-foo"))))
    (is (= "harvest-foo"
           (pmeta/unwrap-meta-name (z/of-string "#^String ^:deprecated harvest-foo")))))

  (testing "no metadata passes through unchanged"
    (is (= "harvest-foo" (pmeta/unwrap-meta-name (z/of-string "harvest-foo"))))
    (is (= "*dynamic-thing*" (pmeta/unwrap-meta-name (z/of-string "*dynamic-thing*"))))))

(deftest extract-form-name-regressions
  (testing "full top-level def shapes with leaky metadata
            (golden for carto scan qn contract)"
    (let [cases {"(defn ^:deprecated harvest-foo [x] x)"        "harvest-foo"
                 "(defn ^{:doc \"x\"} harvest-foo [x] x)"        "harvest-foo"
                 "(defn ^:private ^:deprecated harvest-foo [x] x)" "harvest-foo"
                 "(defn ^String harvest-foo [x] x)"              "harvest-foo"
                 "(defn harvest-foo [x] x)"                      "harvest-foo"
                 "(defn #^String harvest-foo [x] x)"             "harvest-foo"
                 "(def  #^{:tag String} *dynamic-thing* 1)"      "*dynamic-thing*"
                 "(defmulti #^:private apply-ns-op identity)"    "apply-ns-op"
                 "(defmethod ^:private render :foo [x] x)"       "render"
                 "(defrecord ^:private FooRec [a b])"            "FooRec"
                 "(defprotocol ^:private Foo (bar [this]))"      "Foo"
                 "(deftype ^:private Bar [])"                    "Bar"}]
      (doseq [[src expected] cases]
        (let [outline (parse/file-outline src)
              form    (first (:forms outline))]
          (is (= expected (:name form))
              (str "Form-name leak for: " src
                   " — got " (pr-str (:name form)))))))))

;; =============================================================================
;; Property: for ANY metadata stack on ANY def shape, the extracted qn
;; short-name equals the bare generator-chosen symbol — no metadata
;; characters allowed to leak.
;; =============================================================================

(defspec extract-form-name-strips-all-metadata 200
  (prop/for-all [[form-type head] gen-form-type
                 meta-prefix      gen-meta-prefix
                 bare-name        gen-bare-name]
                (let [;; Stitch a syntactically valid def form. Minimal body
                      ;; so the parser sees a complete top-level list.
                      body (case form-type
                             (:defn :defn- :defmacro) (str "[x] x")
                             :def                     "1"
                             :defonce                 "1"
                             :defmulti                "identity"
                             :defrecord               "[a]"
                             :deftype                 "[]"
                             :defprotocol             "(bar [this])"
                             "1")
                      src  (str "(" head " " meta-prefix " " bare-name " " body ")")
                      {:keys [forms]} (parse/file-outline src)
                      extracted (:name (first forms))]
                  (and (= extracted bare-name)
                       (not (str/includes? (str extracted) "^"))
                       (not (str/includes? (str extracted) " "))))))

(defspec unwrap-meta-name-is-idempotent 200
  (prop/for-all [meta-prefix gen-meta-prefix
                 bare-name   gen-bare-name]
                (let [src   (str meta-prefix " " bare-name)
                      once  (pmeta/unwrap-meta-name (z/of-string src))
                      twice (pmeta/unwrap-meta-name (z/of-string once))]
                  (= once twice bare-name))))

(defspec unwrap-meta-name-bare-passthrough 100
  (prop/for-all [bare-name gen-bare-name]
                (= bare-name
                   (pmeta/unwrap-meta-name (z/of-string bare-name)))))

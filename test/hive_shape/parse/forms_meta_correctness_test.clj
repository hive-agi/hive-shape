;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape.parse.forms-meta-correctness-test
  "Locks kanban 20260628124908 smells #1 + #2:
   (1) ^:private / ^{:private true} / #^:private metadata on the NAME makes
       the outline report :private? true (was: only defn-/defmacro-).
   (2) an attr-map between docstring and args no longer breaks arity
       extraction."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse.forms :as forms]))

(defn- outline-1
  "Outline of a single-form source string → the first form map."
  [src]
  (first (:forms (forms/file-outline src))))

;; ── golden cases ─────────────────────────────────────────────────────────────

(deftest private-metadata-forms
  (testing "^:private on name → :private? true"
    (is (true? (:private? (outline-1 "(defn ^:private foo [x] x)"))))
    (is (true? (:private? (outline-1 "(def ^:private bar 1)"))))
    (is (true? (:private? (outline-1 "(defmulti ^:private baz :kind)")))))
  (testing "map + stacked + legacy metadata"
    (is (true? (:private? (outline-1 "(defn ^{:private true} foo [x] x)"))))
    (is (true? (:private? (outline-1 "(defn ^:private ^String foo [x] x)"))))
    (is (true? (:private? (outline-1 "(defn #^:private foo [x] x)")))))
  (testing "public stays public"
    (is (false? (:private? (outline-1 "(defn foo [x] x)"))))
    (is (false? (:private? (outline-1 "(defn ^String foo [x] x)")))))
  (testing "defn- still private"
    (is (true? (:private? (outline-1 "(defn- foo [x] x)"))))))

(deftest attr-map-arities
  (testing "docstring + attr-map, single arity"
    (is (= [["x"]]
           (mapv :args (:arities (outline-1 "(defn foo \"doc\" {:added \"1.0\"} [x] x)"))))))
  (testing "docstring + attr-map, multi arity"
    (is (= [["x"] ["x" "y"]]
           (mapv :args (:arities (outline-1 "(defn foo \"doc\" {:added \"1.0\"} ([x] x) ([x y] y))"))))))
  (testing "attr-map only (no docstring)"
    (is (= [["x"]]
           (mapv :args (:arities (outline-1 "(defn foo {:added \"1.0\"} [x] x)"))))))
  (testing "plain forms unchanged"
    (is (= [["x"]] (mapv :args (:arities (outline-1 "(defn foo [x] x)")))))
    (is (= [["x"]] (mapv :args (:arities (outline-1 "(defn foo \"doc\" [x] x)")))))))

;; ── property: 200 trials over metadata × docstring × attr-map ────────────────

(def gen-meta-prefix
  (gen/elements ["" "^:private " "^{:private true} " "^:private ^String "
                 "#^:private " "^String "]))

(def gen-docstring (gen/elements ["" "\"doc\" "]))
(def gen-attr-map  (gen/elements ["" "{:added \"1.0\"} "]))
(def gen-multi?    gen/boolean)

(defspec outline-meta-attrmap-roundtrip 200
  (prop/for-all [meta-prefix gen-meta-prefix
                 doc gen-docstring
                 attr gen-attr-map
                 multi? gen-multi?]
    (let [;; attr-map without docstring is legal; docstring without args is not
          body (if multi? "([x] x) ([x y] y)" "[x] x")
          src  (str "(defn " meta-prefix "foo " doc attr body ")")
          form (outline-1 src)
          expected-private? (str/includes? meta-prefix ":private")
          expected-arities  (if multi? [["x"] ["x" "y"]] [["x"]])]
      (and (= "foo" (:name form))
           (= expected-private? (:private? form))
           (= expected-arities (mapv :args (:arities form)))))))
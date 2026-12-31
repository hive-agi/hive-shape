;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.laws-test
  "Layout, hygiene and inertness laws for the emit surface.

   Complements `hive-shape.render-law-test` (round-trip + single-source laws)
   with the properties a CALLER of `code`/`render-form` relies on: emitted
   source is parseable and width-bounded, `def`-heads always break, `raw`
   reindents to its splice column, `::kw` is auto-resolved only when unqualified,
   and a string payload can never become code."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.emit.code :refer [code]]
            [hive-shape.emit.render :as render]
            [rewrite-clj.zip :as z]))

(def nested-form
  (list 'defn 'frobnicate
        "Docstring stating the contract."
        '[port a b]
        (list 'let ['x (list 'port/frobnicate 'port 'a)
                    'y {:kind :alpha :payload [1 2 3]}]
              (list 'when (list 'and 'x (list '= (list :kind 'y) :alpha))
                    (list 'assoc 'y :result 'x)))))

(def methods-fixture
  [{:name 'now-millis :args []}
   {:name 'sleep :args '[ms]}])

(deftest def-heads-always-break
  (testing "a def-head never keeps its name on the same line as the body"
    (is (str/starts-with? (render/render-form nested-form)
                          "(defn frobnicate\n"))))

(deftest round-trip-over-pinned-shapes
  (testing "hand-picked shapes the generator does not reach still round-trip"
    (doseq [form [nested-form
                  '(defmethod route :alpha [subject] (assoc subject :ok true))
                  {:a [1 2 {:b #{:x}}] :c "s"}
                  (list 'quote 'sym)
                  (list 'deftest 'big-test
                        (list 'let ['base {:k (vec (range 30))}]
                              (list 'is (list '= 'base 'base))))]]
      (is (= form (read-string (render/render-form form)))
          (render/render-form form)))))

(deftest parseable-and-width-bounded
  (let [s (render/render-form
           (list 'deftest 'big-test
                 (list 'let ['base {:k (vec (range 30))}]
                       (list 'is (list '= 'base 'base)))))]
    (testing "emitted source re-parses"
      (is (z/of-string s)))
    (testing "no emitted line exceeds 80 columns"
      (is (every? #(<= (count %) 80) (str/split-lines s))))))

(deftest raw-multiline-reindents-to-splice-column
  (testing "a multi-line raw block is re-indented under its insertion point"
    (is (str/includes?
         (render/render-form
          (list 'defn 'f '[x] (render/raw "(-> x\n    inc)")))
         "(-> x\n      inc)"))))

(deftest symbols-stay-unqualified
  (testing "clojure's ` would qualify these; code must not"
    (is (= '(defn frobnicate "Doc." [port a] (port/frobnicate port a))
           (code (defn frobnicate "Doc." [port a] (port/frobnicate port a)))))))

(deftest splice-into-collections
  (testing "a nested code form splices as data into its enclosing form"
    (is (= '(defprotocol Clock
              (now-millis [this] "C.")
              (sleep [this ms] "C."))
           (code (defprotocol Clock
                   ~@(map (fn [m]
                            (code (~(:name m) [this ~@(:args m)] "C.")))
                          methods-fixture))))))
  (testing "splice mixed with literal neighbours"
    (is (= '[:a 1 2 :b] (code [:a ~@[1 2] :b])))))

(deftest auto-resolved-only-when-unqualified
  (let [rendered (render/render-form
                  (code (defmethod route ::unhandled
                          [subject]
                          (r/err ::unhandled {:subject subject}))))]
    (testing "::kw survives as an auto-resolved literal in the emitted source"
      (is (= "(defmethod route ::unhandled\n  [subject]\n  (r/err ::unhandled {:subject subject}))"
             rendered)))
    (testing "a foreign qualified keyword is NOT rewritten"
      (is (= '(f :acme.orders/kind) (code (f :acme.orders/kind)))))))

(deftest hostile-strings-stay-inert
  (testing "an injection payload renders as a string literal, never as code"
    (let [payload  "(spit \"/tmp/owned\" \"x\") (defn replacement"
          rendered (render/render-form (code (defprotocol P (m [this] ~payload))))
          reparsed (read-string rendered)]
      (is (= payload (nth (nth reparsed 2) 2)))
      (is (not-any? #{'spit} (filter symbol? (tree-seq coll? seq reparsed)))))))
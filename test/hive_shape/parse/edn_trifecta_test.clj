;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.edn-trifecta-test
  "Trifecta for the concrete EDN outline parser (structural.parse.edn): EDN ->
   addressable node tree + containment + config->code ref candidates via a
   structural rewrite-clj walk that never z/sexpr's a tagged literal.

   - Unit:     node model (coordinate keys, types, /-free names), config->code
               refs, tagged-literal safety, malformed degrade, pseudo-ns.
   - Property: every emitted node :name survives the collect drop-guard
               (non-blank, '/'-free, space-free, '^'-free).
   - Mutation: a naive z/sexpr walker throws on #inst — the structural walk
               must not (asserted via tagged-literals-safe)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.generators :as gen]
            [clojure.string :as str]
            [hive-shape.parse.edn :as pe]))

(def ^:private deps-fixture
  (str "{:paths [\"src\"]\n"
       " :deps {org.clojure/clojure {:mvn/version \"1.12.0\"}\n"
       "        hive-dsl/hive-dsl {:local/root \"../hive-dsl\"}}\n"
       " :aliases {:dev {:extra-paths [\"dev\"]}}}"))

(def ^:private cfg-fixture
  (str "{:handler my.app.server/start\n"
       " :middleware [my.app.mw/wrap ring.mw/params]\n"
       " :subs #:app{:loading? my.subs/loading?}\n"
       " :routes {:index my.app.routes/home}}"))

;; ---------------------------------------------------------------------------
;; Unit — node model
;; ---------------------------------------------------------------------------

(deftest coordinate-keys-encode-slash-free
  (testing "deps coordinate keys become nodes with '~' (never '/') in the name"
    (let [names (set (map :name (:forms (pe/edn-outline deps-fixture))))]
      (is (contains? names ":deps>org.clojure~clojure"))
      (is (contains? names ":deps>hive-dsl~hive-dsl"))
      (is (contains? names ":deps>org.clojure~clojure>:mvn~version"))
      (is (contains? names ":aliases>:dev>:extra-paths")))))

(deftest node-types-classified
  (let [by-name (into {} (map (juxt :name :type)) (:forms (pe/edn-outline deps-fixture)))]
    (is (= :edn-file       (get by-name ":edn-file")))
    (is (= :edn-vector     (get by-name ":paths")))
    (is (= :edn-map        (get by-name ":deps")))
    (is (= :edn-coordinate (get by-name ":deps>org.clojure~clojure")))
    (is (= :edn-entry      (get by-name ":deps>org.clojure~clojure>:mvn~version")))))

(deftest file-node-always-present
  (testing "every EDN source gets exactly one :edn-file root node"
    (is (= 1 (count (filter #(= :edn-file (:type %))
                            (:forms (pe/edn-outline "[1 2 3]"))))))
    (is (= 1 (count (filter #(= :edn-file (:type %))
                            (:forms (pe/edn-outline deps-fixture))))))))

;; ---------------------------------------------------------------------------
;; Unit — config -> code reference candidates (the KG payoff)
;; ---------------------------------------------------------------------------

(deftest config-code-refs-resolve
  (let [refs (set (:refs (pe/parse-edn-tree cfg-fixture)))]
    (is (contains? refs [":handler" "my.app.server/start"]))
    (is (contains? refs [":middleware" "my.app.mw/wrap"]))
    (is (contains? refs [":middleware" "ring.mw/params"]))
    (is (contains? refs [":routes>:index" "my.app.routes/home"]))
    (testing "namespaced-keyword scalar -> ref target with leading ':' stripped"
      (is (contains? refs [":subs>:app~loading?" "my.subs/loading?"])))
    (testing "refs ride on the deepest owning key node, not the file node"
      (is (not-any? #(= ":edn-file" (first %)) refs)))))

;; ---------------------------------------------------------------------------
;; Unit — tagged-literal / discard safety (mutation kill: sexpr walker throws)
;; ---------------------------------------------------------------------------

(deftest tagged-literals-safe
  (testing "#inst / #uuid / #app/foo / #_ / #_#_ never throw + leak no bogus refs"
    (let [src  (str "{:t #inst \"2026-01-01\"\n"
                    " :u #uuid \"00000000-0000-0000-0000-000000000000\"\n"
                    " :r #app/x [a.b/c]\n"
                    " :d [keep.me/x #_ drop.me/y #_#_ :k drop2.me/z]}")
          tree (pe/parse-edn-tree src)
          refs (set (map second (:refs tree)))]
      (is (map? tree))
      (is (contains? refs "a.b/c") "inner ref under a #app/x reader-macro is captured")
      (is (not (contains? refs "app/x")) "the #app/x TAG symbol is NOT a ref")
      (is (contains? refs "keep.me/x"))
      (is (not (contains? refs "drop.me/y")) "#_ discarded form yields no ref")
      (is (not (contains? refs "drop2.me/z")) "#_#_ double-discard yields no ref"))))

(deftest malformed-degrades-never-throws
  ;; Malformed / truncated EDN never throws and never silently loses the file:
  ;; it degrades to the lone :edn-file node (rescue fallback carries the file
  ;; node so a parse StackOverflowError/reader error still yields ONE node, not
  ;; an empty result). See parse-edn-tree finding #1.
  (let [r (pe/parse-edn-tree "{:a 1 :b")]
    (is (= [:edn-file] (mapv :type (:nodes r))) "degrades to exactly the file node")
    (is (= ":edn-file" (:name (first (:nodes r)))))
    (is (= [] (:containment r)))
    (is (= [] (:refs r))))
  (is (map? (pe/edn-outline "not [ valid ("))))

;; ---------------------------------------------------------------------------
;; Unit — path-derived pseudo-namespace
;; ---------------------------------------------------------------------------

(deftest edn-file->ns-derivation
  (is (= "deps.edn"             (pe/edn-file->ns "/p/deps.edn" "/p")))
  (is (= "resources.config.edn" (pe/edn-file->ns "/p/resources/config.edn" "/p")))
  (is (= ".hive-project.edn"    (pe/edn-file->ns "/p/.hive-project.edn" "/p")))
  (testing "always ends in a .edn segment -> can never collide with a code ns"
    (is (str/ends-with? (pe/edn-file->ns "/p/deps.edn" "/p") ".edn")))
  (testing "distinct relative paths -> distinct pseudo-ns"
    (is (not= (pe/edn-file->ns "/p/deps.edn" "/p")
              (pe/edn-file->ns "/p/sub/deps.edn" "/p")))))

(deftest edn-path?-predicate
  (is (pe/edn-path? "/x/deps.edn"))
  (is (not (pe/edn-path? "/x/foo.clj")))
  (is (not (pe/edn-path? nil))))

;; ---------------------------------------------------------------------------
;; Property — every node name survives the collect drop-guard
;; (worker/collect drops names that are blank / contain '/', ' ', or '^')
;; ---------------------------------------------------------------------------

(defspec node-names-are-collect-safe 120
  (prop/for-all [pairs (gen/vector
                        (gen/tuple (gen/elements [":a" ":b/c" "x.y/z" ":ns/kw" ":d" ":e"])
                                   (gen/elements ["1" "\"s\"" "sym.a/b" ":kw" "[a/b c/d]" "{:k v/w}"]))
                        1 8)]
    (let [src   (str "{" (str/join " " (map (fn [[k v]] (str k " " v)) pairs)) "}")
          names (map :name (:forms (pe/edn-outline src)))]
      (every? (fn [nm]
                (and (string? nm)
                     (not (str/blank? nm))
                     (not (re-find #"[/ ^]" nm))))
              names))))

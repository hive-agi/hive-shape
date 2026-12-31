;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.index-roots-test
  "Trifecta + regression for carto index-root resolution
   (file-ops/merge-index-roots & resolve-index-roots).

   The property + mutation facets on the pure merge are SYNTHESIZED from
   index-roots-schema by hive-schemas.test — no hand-written generator or
   oracle. Hand-written below only what a schema cannot state: the additive-union
   source ORDER, the fallback-masking regression, the .lsp/HCR readers, and the
   injected ignore-pred (DIP) contract.

   Every FS-reading test builds an EPHEMERAL temp project dir and tears it down —
   never the real repo's .hive-project.edn / .lsp/config.edn (test-isolation
   axiom 20260629165653)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-shape.schema.index-roots :as schema]
            [hive-shape.fs.ops :as fo]
            [hive-shape.fs.source-exts :as ext]))

;; ============================================================================
;; Schema-synthesized — property generated from index-roots-schema/RootSources
;; ============================================================================

;; THEOREM: merging any RootSources yields exactly the distinct, non-blank union
;; of its four sources in source order. Vector :out ⇒ no schema map-entries to
;; corrupt, so :mutation false (mutation teeth = the hand mutants below).
(hst/deftrifecta-from-schema merge-unions-sources-distinct-in-order
  hive-shape.fs.ops/merge-index-roots
  {:in  schema/RootSources
   :out schema/IndexRoots
   :rel (fn [in out]
          (let [normalized (->> (concat (:deps-roots in) (:lsp-roots in)
                                        (:hcr-roots in) (:fallback-roots in))
                                (filter string?)
                                (remove str/blank?))]
            (and (= out (vec (distinct normalized)))       ; exact union, order + dedup
                 (= (count out) (count (distinct out)))    ; distinct
                 (every? #(>= (count %) 1) out))))         ; non-blank (IndexRoots contract)
   :mutation false
   :num-tests 300})

;; ============================================================================
;; Mutation — would a broken merge actually be CAUGHT?
;; ============================================================================

(mut/deftest-mutations merge-catches-mutants
  hive-shape.fs.ops/merge-index-roots
  [["drops the fallback fold — the masking bug returns"
    (fn [{:keys [deps-roots lsp-roots hcr-roots]}]
      (vec (distinct (concat deps-roots lsp-roots hcr-roots))))]
   ["loses distinct — cross-source duplicates leak through"
    (fn [{:keys [deps-roots lsp-roots hcr-roots fallback-roots]}]
      (vec (concat deps-roots lsp-roots hcr-roots fallback-roots)))]
   ["ignores the ignore? predicate — pruning is gone"
    (fn [{:keys [deps-roots lsp-roots hcr-roots fallback-roots]}]
      (->> (concat deps-roots lsp-roots hcr-roots fallback-roots)
           (filter string?) (remove str/blank?) distinct vec))]]
  (fn []
    ;; masking: the fallback dev survives even though deps declares only src
    (is (= ["src" "dev"]
           (fo/merge-index-roots {:deps-roots ["src"] :fallback-roots ["src" "dev"]})))
    ;; distinct across all four sources
    (is (= ["src" "dev"]
           (fo/merge-index-roots {:deps-roots ["src" "src"] :lsp-roots ["dev"]
                                  :fallback-roots ["dev"]})))
    ;; injected ignore? prunes a matching root
    (is (= ["src"]
           (fo/merge-index-roots {:deps-roots ["src" "dev"] :ignore? #{"dev"}})))))

;; ============================================================================
;; Ephemeral fixture helpers
;; ============================================================================

(defn- mk-fixture!
  "Create a throwaway project dir. `dirs` are created on disk; deps.edn,
   .lsp/config.edn, and .hive-project.edn are written when the corresponding
   key is supplied. Returns the absolute path."
  [{:keys [dirs deps-paths lsp-paths carto]}]
  (let [root (str (System/getProperty "java.io.tmpdir") "/idxroots-test-" (System/nanoTime))]
    (doseq [d dirs] (.mkdirs (java.io.File. ^String (str root "/" d))))
    (when deps-paths
      (spit (str root "/deps.edn") (pr-str {:paths deps-paths})))
    (when lsp-paths
      (.mkdirs (java.io.File. ^String (str root "/.lsp")))
      (spit (str root "/.lsp/config.edn") (pr-str {:source-paths (set lsp-paths)})))
    (when carto
      (spit (str root "/.hive-project.edn") (pr-str {:project-id "idxroots-test" :carto carto})))
    root))

(defn- rm-rf! [path]
  (let [f (java.io.File. ^String path)]
    (when (.exists f)
      (doseq [c (reverse (file-seq f))] (.delete c)))))

;; ============================================================================
;; Unit — the fallback-masking regression (the point of the change)
;; ============================================================================

(deftest masking-fix-folds-undeclared-on-disk-root
  (testing "deps declares only src; on-disk dev/ is undeclared — dev must survive"
    (let [root (mk-fixture! {:dirs ["src" "dev"] :deps-paths ["src"]})]
      (try
        (is (some #{"dev"} (fo/resolve-index-roots root))
            "undeclared on-disk dev/ is folded in via the fallback (masking fixed)")
        (is (= ["src" "dev"] (fo/resolve-index-roots root)))
        (finally (rm-rf! root))))))

;; ============================================================================
;; Unit — the 3-source additive union + ORDER (a schema cannot say order)
;; ============================================================================

(deftest three-source-additive-union-in-order
  (let [root (mk-fixture! {:dirs       ["src" "lsp-only" "scratch" "dev"]
                           :deps-paths ["src"]
                           :lsp-paths  ["lsp-only"]
                           :carto      {:source-roots ["scratch"]}})]
    (try
      (is (= ["src" "lsp-only" "scratch" "dev"] (fo/resolve-index-roots root))
          "order: deps, then .lsp/config.edn, then HCR :carto :source-roots, then fallback")
      (finally (rm-rf! root)))))

(deftest resolve-filters-to-on-disk-dirs
  (testing "a declared root that does not exist on disk is dropped"
    (let [root (mk-fixture! {:dirs ["src"] :deps-paths ["src"]
                             :carto {:source-roots ["ghost"]}})]
      (try
        (is (= ["src"] (fo/resolve-index-roots root)) "ghost/ absent on disk → not indexed")
        (finally (rm-rf! root))))))

;; ============================================================================
;; Unit — the individual source readers
;; ============================================================================

(deftest carto-source-roots-reads-hcr-declaration
  (let [root (mk-fixture! {:dirs ["scratch"] :carto {:source-roots ["scratch" "phantom"]}})]
    (try
      (is (= ["scratch" "phantom"] (fo/carto-source-roots root))
          "reads the raw declared roots; on-disk filtering is resolve's job")
      (finally (rm-rf! root)))))

(deftest carto-source-roots-empty-without-declaration
  (let [root (mk-fixture! {:dirs ["src"]})]
    (try
      (is (= [] (fo/carto-source-roots root)))
      (finally (rm-rf! root)))))

(deftest lsp-source-paths-reads-existing-config
  (let [root (mk-fixture! {:dirs ["a"] :lsp-paths ["a" "b"]})]
    (try
      (is (= #{"a" "b"} (set (fo/lsp-source-paths root))))
      (finally (rm-rf! root)))))

(deftest lsp-source-paths-empty-without-config
  (let [root (mk-fixture! {:dirs ["src"]})]
    (try
      (is (= [] (fo/lsp-source-paths root)))
      (finally (rm-rf! root)))))

;; ============================================================================
;; Contract — DIP: an injected ignore? prunes roots, no code change above
;; ============================================================================

(deftest ignore-pred-injection-prunes-declared-root
  (let [root (mk-fixture! {:dirs ["src" "scratch"] :deps-paths ["src"]
                           :carto {:source-roots ["scratch"]}})]
    (try
      (is (= ["src" "scratch"] (fo/resolve-index-roots root)))
      (is (= ["src"] (fo/resolve-index-roots root {:ignore? #{"scratch"}}))
          "the injected ignore predicate prunes scratch; the union logic is unchanged")
      (finally (rm-rf! root)))))

(deftest degraded-fallback-honours-ignore-and-hygiene
  ;; The degraded fallback is the dialect registry's union, not a clj-centric
  ;; literal: "bb" is there because babashka declares it, and a glob root is
  ;; dropped because nothing can expand a `*` with no project-dir.
  (testing "when nothing on disk matches, the raw fallback still obeys :ignore?"
    (is (= ext/literal-source-roots (fo/resolve-index-roots nil))
        "the degraded path is exactly the globless projection of the registry")
    (is (= ["src" "test"] (take 2 (fo/resolve-index-roots nil)))
        "src and test stay first, ahead of whatever else the registry contributes")
    (is (= (remove #{"dev"} ext/literal-source-roots)
           (fo/resolve-index-roots nil {:ignore? #{"dev"}}))
        "an explicitly ignored root must not leak through the degraded path"))
  (testing "a glob root never survives the degraded path"
    (is (= ["src"] (fo/resolve-index-roots nil {:fallback ["src" "crates/*/src"]})))
    (is (not-any? #(str/includes? % "*") (fo/resolve-index-roots nil))))
  (testing "blank/duplicate hygiene applies to the degraded fallback too"
    (is (= ["src" "dev"] (fo/resolve-index-roots nil {:fallback ["src" "" "src" nil "dev"]}))))
  (testing "an empty :fallback is the only way to get an empty result"
    (is (= [] (fo/resolve-index-roots nil {:fallback []})))))

(deftest explicit-nil-ignore-pred-prunes-nothing
  (testing "an explicit :ignore? nil behaves like an absent one, it does not throw"
    (is (= ["src"] (fo/merge-index-roots {:deps-roots ["src"] :ignore? nil})))
    (is (= (fo/merge-index-roots {:deps-roots ["src"]})
           (fo/merge-index-roots {:deps-roots ["src"] :ignore? nil})))
    (is (= ext/literal-source-roots (fo/resolve-index-roots nil {:ignore? nil})))))

;; ============================================================================
;; Contract — the legacy funnel delegates to the union
;; ============================================================================

(deftest discover-source-roots-delegates-to-resolve
  (let [root (mk-fixture! {:dirs ["src" "dev"] :deps-paths ["src"]})]
    (try
      (is (= (fo/resolve-index-roots root) (fo/discover-source-roots root))
          "discover-source-roots is resolve-index-roots with no ignore predicate")
      (finally (rm-rf! root)))))
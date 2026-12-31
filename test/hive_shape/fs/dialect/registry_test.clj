;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.dialect.registry-test
  "Coverage for the Clojure-dialect registry.

   Facets:
     (1) hive-schemas `deftrifecta-from-schema` — the registry derivations
         driven by generated `Registry` values off the src schemas.
     (2) inventory + `malli.instrument/check` — every public fn is contracted
         or exempted with a reason, and the contracts are checked generatively.
     (3) plain deftest — the coverage gate against the dialects
         `clojure-test-suite` runs, registry invariants, and the OCP
         `register` contract."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.set :as set]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [hive-shape.fs.dialect.registry :as reg]
            [hive-shape.fs.dialect.schema :as schema]))

(def ^:private registry reg/default-registry)

;; =============================================================================
;; (1) schema-derived free coverage — generated registries drive the derivations
;; =============================================================================

(hst/deftrifecta-from-schema ids-preserve-registry-order
  hive-shape.fs.dialect.registry/ids
  {:in  schema/Registry
   :out [:vector schema/DialectId]
   :rel (fn [in out]
          (= out (mapv :dialect/id in)))
   :mutation false})

(hst/deftrifecta-from-schema ext-index-covers-every-owned-ext
  hive-shape.fs.dialect.registry/ext->id
  {:in  schema/Registry
   :out [:map-of schema/Ext schema/DialectId]
   :rel (fn [in out]
          (and (= (set (keys out)) (set (mapcat :dialect/exts in)))
               (every? (fn [[e id]]
                         (some #(and (= id (:dialect/id %))
                                     (contains? (:dialect/exts %) e))
                               in))
                       out)))
   :mutation false})

(hst/deftrifecta-from-schema executable-selects-runtime-kind
  hive-shape.fs.dialect.registry/executable
  {:in  schema/Registry
   :out [:vector schema/DialectId]
   :rel (fn [in out]
          (= out (into [] (comp (filter #(= :runtime (:dialect/kind %)))
                                (map :dialect/id))
                       in)))
   :mutation false})

;; =============================================================================
;; (2) contract inventory + generative check
;; =============================================================================

(def ^:private uncontracted-by-design
  "Public vars with no `m/=>`, and the reason each one carries none."
  {'hive-shape.fs.dialect.registry/default-registry
   "a data var, not a function — its shape is pinned by schema/Registry in
    registry-conforms-to-schema below."})

(defn- public-fn-syms
  [ns-sym]
  (->> (ns-publics ns-sym)
       (filter (fn [[_ v]] (fn? @v)))
       (map (fn [[s _]] (symbol (name ns-sym) (name s))))
       set))

(defn- all-public-syms
  [ns-sym]
  (into #{} (map (fn [[s _]] (symbol (name ns-sym) (name s)))) (ns-publics ns-sym)))

(deftest every-public-fn-is-contracted-or-exempt
  (let [nss      '[hive-shape.fs.dialect.registry hive-shape.fs.dialect.schema]
        _        (run! require nss)
        declared (into #{} (mapcat (fn [n]
                                     (map #(symbol (name n) (name %))
                                          (keys (get (m/function-schemas) n)))))
                       nss)
        publics  (into #{} (mapcat public-fn-syms) nss)
        exempt   (set (keys uncontracted-by-design))]
    (testing "no public fn is silently uncontracted"
      (is (empty? (set/difference publics declared exempt))))
    (testing "no exemption names a var that no longer exists"
      (is (empty? (set/difference exempt (into #{} (mapcat all-public-syms) nss)))))
    (testing "the registry is non-vacuously contracted"
      (is (contains? declared 'hive-shape.fs.dialect.registry/ext->id)))))

(deftest contracts-hold-generatively
  (let [results (mi/check {:filters [(mi/-filter-ns 'hive-shape.fs.dialect.registry)
                                     (mi/-filter-ns 'hive-shape.fs.dialect.schema)]})]
    (is (nil? results) (str "malli.instrument/check failures: " (pr-str results)))))

;; =============================================================================
;; (3) the coverage gate, invariants, and OCP
;; =============================================================================

(def ^:private suite-dialects
  "The dialects `clojure-test-suite` runs (its `bb test` vocabulary), mapped to
   the registry id each one must resolve to."
  {"jvm"  :clj
   "cljs" :cljs
   "cljr" :cljr
   "bb"   :bb
   "lpy"  :lpy
   "phel" :phel
   "cljw" :cljw
   "rust" :cljrs})

(def ^:private suite-features
  "The reader-conditional feature key each suite dialect selects on."
  {:clj   :clj
   :cljs  :cljs
   :cljr  :cljr
   :bb    :bb
   :lpy   :lpy
   :phel  :phel
   :cljw  :cljw
   :cljrs :rust})

(deftest every-suite-dialect-is-registered
  (let [known (set (reg/ids registry))]
    (doseq [[label id] suite-dialects]
      (testing (str label " -> " id)
        (is (contains? known id))
        (is (= :runtime (:dialect/kind (reg/dialect registry id))))))))

(deftest suite-feature-keys-match-the-registry
  (doseq [[id feature] suite-features]
    (testing (str id " selects on " feature)
      (is (contains? (reg/features-of registry id) feature)
          "the feature key the suite writes must be one the dialect presents")
      (is (= feature (first (:dialect/features (reg/dialect registry id))))
          "the dialect's own key must have highest priority"))))

(deftest every-suite-dialect-reads-cljc
  ;; The suite ships 249 .cljc files and no dialect-native sources; a dialect
  ;; that does not read .cljc cannot run it.
  (doseq [[label id] suite-dialects]
    (testing label
      (is (contains? (:dialect/reads (reg/dialect registry id)) ".cljc")))))

(deftest registry-conforms-to-schema
  (testing "well-formed: schema-valid, unique ids, disjoint owned extensions"
    (is (schema/well-formed? registry)))
  (testing "every dialect reads the extensions it owns"
    (is (schema/reads-own-exts? registry)))
  (testing "every runtime dialect presents at least one platform feature"
    (doseq [d registry :when (= :runtime (:dialect/kind d))]
      (is (seq (:dialect/features d)) (str (:dialect/id d) " has no features"))))
  (testing "portable and data dialects present none"
    (doseq [d registry :when (not= :runtime (:dialect/kind d))]
      (is (empty? (:dialect/features d))))))

(deftest ext-ownership-is-total-and-unique
  (let [idx (reg/ext->id registry)]
    (testing "every owned extension resolves to exactly one dialect"
      (is (= (count idx) (reduce + (map (comp count :dialect/exts) registry)))
          "a table smaller than the declaration count means two dialects collide"))
    (testing "each dialect's own extensions resolve back to it"
      (doseq [{:dialect/keys [id exts]} registry]
        (testing (str id)
          (doseq [ext exts]
            (is (= id (get idx ext)))))))
    (testing "the table holds nothing no dialect declares"
      (is (= (set (keys idx))
             (into #{} (mapcat :dialect/exts) registry))))
    (testing "ClojureWasm owns .cljw and still reads .clj/.cljc (ADR-0189)"
      (is (= #{".cljw"} (:dialect/exts (reg/dialect registry :cljw))))
      (is (= #{".cljw" ".clj" ".cljc"} (:dialect/reads (reg/dialect registry :cljw)))))))

(deftest clojuredart-profile-matches-its-compiler
  ;; Measured against ClojureDart 0.9.20260822a (git sha 01c4159):
  ;;   compiler.cljc `(read {... :features #{:cljd}} in)`  -> the feature key
  ;;   compiler.cljc `[(str base ".cljd") (str base ".cljc")]` -> what it reads
  ;;   clj/src/cljd/core.cljd                               -> the core ns
  (let [d (reg/dialect registry :cljd)]
    (testing "the feature key the compiler's reader selects on"
      (is (= [:cljd] (:dialect/features d))))
    (testing "the two extensions its ns->file probe consumes"
      (is (= #{".cljd" ".cljc"} (:dialect/reads d)))
      (is (= #{".cljd"} (:dialect/exts d))))
    (testing "cljd.core, not clojure.core: the core ns is Dart-hosted"
      (is (= "cljd.core" (:dialect/core-ns d))))
    (testing "clj-kondo walks .cljd and clojure-lsp types it :clj, so a scan
              takes its var-defs off the analyzer rather than fs-walking"
      (is (true? (:dialect/lsp? d)))
      (is (true? (:dialect/tracked? d)))
      (is (true? (:dialect/compile-target? d))))))

(deftest readers-of-is-registry-ordered
  (let [order (reg/ids registry)
        owned (reg/ext->id registry)]
    (testing "the answer is always a SUBSEQUENCE of registry order"
      (doseq [ext (keys owned)]
        (testing ext
          (let [readers (reg/readers-of registry ext)]
            (is (= readers (filterv (set readers) order))
                "readers-of must preserve registry order, never sort or group")))))
    (testing "the readers of an extension are exactly the dialects declaring it"
      (doseq [ext (keys owned)]
        (testing ext
          (is (= (into [] (comp (filter #(contains? (:dialect/reads %) ext))
                                (map :dialect/id))
                       registry)
                 (reg/readers-of registry ext))))))
    (testing "an owner always reads what it owns, so it is never absent"
      (doseq [[ext id] owned]
        (testing ext
          (is (contains? (set (reg/readers-of registry ext)) id)))))
    (testing "the portable extension is shared; a native one is not"
      (let [shared (count (reg/readers-of registry ".cljc"))
            native (->> (keys owned)
                        (filter #(= 1 (count (reg/readers-of registry %))))
                        set)]
        (is (< 1 shared)
            ".cljc is what every dialect reads; one reader means the registry lost some")
        (is (seq native)
            "at least one extension must be read by its owner alone")
        (is (not (contains? native ".cljc")))))
    (testing "an unowned extension has no readers"
      (is (= [] (reg/readers-of registry ".nope"))))))

(deftest register-is-open-for-extension
  (let [jank {:dialect/id :jank
              :dialect/label "jank"
              :dialect/kind :runtime
              :dialect/binary "jank"
              :dialect/exts #{".jank"}
              :dialect/reads #{".jank" ".cljc"}
              :dialect/features [:jank]
              :dialect/source-roots ["src" "test"]
              :dialect/default? true
              :dialect/syntax? true
              :dialect/compile-target? true
              :dialect/tracked? true
              :dialect/lsp? false}
        r    (reg/register registry jank)]
    (testing "a new dialect appends without disturbing the existing entries"
      (is (= (reg/ids registry) (vec (butlast (reg/ids r)))))
      (is (= :jank (last (reg/ids r))))
      (is (schema/well-formed? r))
      (is (= :jank (get (reg/ext->id r) ".jank")))
      (is (= #{:jank} (reg/features-of r :jank))))
    (testing "re-registering an id replaces in place, preserving order"
      (let [r2 (reg/register registry (assoc (reg/dialect registry :cljrs)
                                             :dialect/binary "cljrs-dev"))]
        (is (= (reg/ids registry) (reg/ids r2)))
        (is (= "cljrs-dev" (:dialect/binary (reg/dialect r2 :cljrs))))))
    (testing "the derivations follow the registry they are given, not the default"
      (is (contains? (set (reg/exts-where r :dialect/tracked?)) ".jank"))
      (is (not (contains? (set (reg/exts-where registry :dialect/tracked?)) ".jank"))))
    (testing "a dialect declaring a NEW root widens the union; the default is untouched"
      (let [zig (assoc jank :dialect/id :zig :dialect/exts #{".zig"}
                       :dialect/reads #{".zig"}
                       :dialect/source-roots ["zig-src"])
            r3  (reg/register registry zig)]
        (is (contains? (set (reg/source-roots r3 :dialect/tracked?)) "zig-src"))
        (is (not (contains? (set (reg/source-roots registry :dialect/tracked?)) "zig-src")))))))

(deftest unregistered-lookups-are-nil-safe
  (is (nil? (reg/dialect registry :nope)))
  (is (= #{} (reg/features-of registry :nope)))
  (is (= [] (reg/readers-of registry ".nope")))
  (is (nil? (get (reg/ext->id registry) ".nope"))))

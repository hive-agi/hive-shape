;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.dialect.registry
  "The Clojure-dialect registry: profile data plus pure derivations.

   Adding a dialect is one entry in `default-registry`; every extension set,
   dialect lookup and reader-feature answer in hive-shape derives from it."
  (:require [malli.core :as m]
            [hive-shape.fs.dialect.schema :as schema]))

(def default-registry
  "Registered dialects, in ns->file probe order."
  [{:dialect/id :clj
    :dialect/label "Clojure"
    :dialect/kind :runtime
    :dialect/binary "clojure"
    :dialect/exts #{".clj"}
    :dialect/reads #{".clj" ".cljc"}
    :dialect/features [:clj]
    :dialect/source-roots ["src" "test" "dev"]
    :dialect/core-ns "clojure.core"
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? true}

   {:dialect/id :cljc
    :dialect/label "Portable Clojure"
    :dialect/kind :portable
    :dialect/binary nil
    :dialect/exts #{".cljc"}
    :dialect/reads #{".cljc"}
    :dialect/features []
    :dialect/source-roots []
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? true}

   {:dialect/id :cljs
    :dialect/label "ClojureScript"
    :dialect/kind :runtime
    :dialect/binary nil
    :dialect/exts #{".cljs"}
    :dialect/reads #{".cljs" ".cljc"}
    :dialect/features [:cljs]
    :dialect/source-roots ["src" "test"]
    :dialect/core-ns "cljs.core"
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? true}

   {:dialect/id :cljd
    :dialect/label "ClojureDart"
    :dialect/kind :runtime
    :dialect/binary nil
    :dialect/exts #{".cljd"}
    :dialect/reads #{".cljd" ".cljc"}
    :dialect/features [:cljd]
    :dialect/source-roots ["src" "test"]
    :dialect/core-ns "cljd.core"
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? true}

   {:dialect/id :cljel
    :dialect/label "ClojureElisp"
    :dialect/kind :runtime
    :dialect/binary nil
    :dialect/exts #{".cljel"}
    :dialect/reads #{".cljel"}
    :dialect/features [:cljel]
    :dialect/source-roots ["src" "test"]
    :dialect/default? false
    :dialect/syntax? true
    :dialect/compile-target? false
    :dialect/tracked? true
    :dialect/lsp? false}

   {:dialect/id :cljr
    :dialect/label "ClojureCLR"
    :dialect/kind :runtime
    :dialect/binary "cljr"
    :dialect/exts #{".cljr"}
    :dialect/reads #{".cljr" ".clj" ".cljc"}
    :dialect/features [:cljr :clj]
    :dialect/source-roots ["src" "test"]
    :dialect/core-ns "clojure.core"
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? false}

   {:dialect/id :bb
    :dialect/label "Babashka"
    :dialect/kind :runtime
    :dialect/binary "bb"
    :dialect/exts #{".bb"}
    :dialect/reads #{".bb" ".clj" ".cljc"}
    :dialect/features [:bb :clj]
    :dialect/source-roots ["bb" "src" "test"]
    :dialect/core-ns "clojure.core"
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? false}

   {:dialect/id :lpy
    :dialect/label "Basilisp"
    :dialect/kind :runtime
    :dialect/binary "basilisp"
    :dialect/exts #{".lpy"}
    :dialect/reads #{".lpy" ".cljc"}
    :dialect/features [:lpy]
    :dialect/source-roots ["src" "test"]
    :dialect/core-ns "basilisp.core"
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? false}

   {:dialect/id :cljrs
    :dialect/label "clojurust"
    :dialect/kind :runtime
    :dialect/binary "cljrs"
    :dialect/exts #{".cljrs"}
    :dialect/reads #{".cljrs" ".cljc"}
    :dialect/features [:rust]
    :dialect/source-roots ["crates/*/src" "crates/*/test" "src" "test"]
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? false}

   {:dialect/id :cljw
    :dialect/label "ClojureWasm"
    :dialect/kind :runtime
    :dialect/binary "cljw"
    :dialect/exts #{".cljw"}
    :dialect/reads #{".cljw" ".clj" ".cljc"}
    :dialect/features [:cljw :clj]
    :dialect/source-roots ["src" "test"]
    :dialect/default? true
    :dialect/syntax? true
    :dialect/compile-target? true
    :dialect/tracked? true
    :dialect/lsp? false}

   {:dialect/id :phel
    :dialect/label "Phel"
    :dialect/kind :runtime
    :dialect/binary "phel"
    :dialect/exts #{".phel"}
    :dialect/reads #{".phel" ".cljc"}
    :dialect/features [:phel]
    :dialect/source-roots ["src" "test"]
    :dialect/default? true
    :dialect/syntax? false
    :dialect/compile-target? false
    :dialect/tracked? false
    :dialect/lsp? false}

   {:dialect/id :edn
    :dialect/label "EDN"
    :dialect/kind :data
    :dialect/binary nil
    :dialect/exts #{".edn"}
    :dialect/reads #{".edn"}
    :dialect/features []
    :dialect/source-roots []
    :dialect/default? false
    :dialect/syntax? false
    :dialect/compile-target? false
    :dialect/tracked? true
    :dialect/lsp? false}])

(defn ids
  "Dialect ids in registry order."
  [registry]
  (mapv :dialect/id registry))

(defn by-id
  "Map of dialect id -> dialect."
  [registry]
  (into {} (map (juxt :dialect/id identity)) registry))

(defn dialect
  "The dialect registered under `id`, or nil."
  [registry id]
  (get (by-id registry) id))

(defn ext->id
  "Map of owned extension -> owning dialect id."
  [registry]
  (into {}
        (mapcat (fn [{:dialect/keys [id exts]}]
                  (map (fn [e] [e id]) exts)))
        registry))

(defn exts-where
  "Owned extensions of every dialect satisfying `pred`, in registry order."
  [registry pred]
  (into []
        (comp (filter pred)
              (mapcat (fn [d] (sort (:dialect/exts d)))))
        registry))

(defn features-of
  "Platform features of `id` as a set, or `#{}` when unregistered."
  [registry id]
  (set (:dialect/features (dialect registry id))))

(defn source-roots-of
  "Conventional source roots of `id`, or `[]` when unregistered."
  [registry id]
  (vec (:dialect/source-roots (dialect registry id))))

(defn source-roots
  "Deduped union of the source roots of every dialect satisfying `pred`, in
   registry order (first occurrence wins)."
  [registry pred]
  (into [] (comp (filter pred) (mapcat :dialect/source-roots) (distinct))
        registry))

(defn readers-of
  "Ids of every dialect that consumes extension `ext`, in registry order."
  [registry ext]
  (into [] (comp (filter #(contains? (:dialect/reads %) ext))
                 (map :dialect/id))
        registry))

(defn executable
  "Ids of the `:runtime` dialects, in registry order."
  [registry]
  (into [] (comp (filter #(= :runtime (:dialect/kind %)))
                 (map :dialect/id))
        registry))

(defn core-ns-of
  "The namespace `id` refers into every compilation unit without a `:require`,
   or nil when the dialect declares none (or is unregistered)."
  [registry id]
  (:dialect/core-ns (dialect registry id)))

(defn core-nses
  "Set of every `:dialect/core-ns` declared in `registry`.

   A dialect that declares none contributes nothing, so the set only ever
   states which namespaces ARE implicitly referred — never that one is not."
  [registry]
  (into #{} (keep :dialect/core-ns) registry))

(defn register
  "Registry with `d` added, replacing any entry sharing its id in place."
  [registry d]
  (let [id (:dialect/id d)]
    (if (some #(= id (:dialect/id %)) registry)
      (mapv #(if (= id (:dialect/id %)) d %) registry)
      (conj registry d))))

(m/=> source-roots-of [:=> [:cat schema/Registry [:maybe schema/DialectId]] [:vector :string]])
(m/=> source-roots [:=> [:cat schema/Registry [:=> [:cat schema/Dialect] :any]] [:vector :string]])

(m/=> ids [:=> [:cat schema/Registry] [:vector schema/DialectId]])
(m/=> by-id [:=> [:cat schema/Registry] [:map-of schema/DialectId schema/Dialect]])
(m/=> dialect [:=> [:cat schema/Registry [:maybe schema/DialectId]] [:maybe schema/Dialect]])
(m/=> ext->id [:=> [:cat schema/Registry] [:map-of schema/Ext schema/DialectId]])
(m/=> exts-where [:=> [:cat schema/Registry [:=> [:cat schema/Dialect] :any]] [:vector schema/Ext]])
(m/=> features-of [:=> [:cat schema/Registry [:maybe schema/DialectId]] [:set schema/Feature]])
(m/=> readers-of [:=> [:cat schema/Registry [:maybe schema/Ext]] [:vector schema/DialectId]])
(m/=> executable [:=> [:cat schema/Registry] [:vector schema/DialectId]])
(m/=> register [:=> [:cat schema/Registry schema/Dialect] schema/Registry])

(m/=> core-ns-of [:=> [:cat schema/Registry [:maybe schema/DialectId]] [:maybe :string]])

(m/=> core-nses [:=> [:cat schema/Registry] [:set :string]])

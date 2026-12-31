;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.dialect.schema
  "Malli value objects for the Clojure-dialect registry.

   A `Dialect` describes one member of the Clojure family: which file
   extensions it owns, which it reads, its reader-conditional platform
   features, and how carto should treat its sources."
  (:require [malli.core :as m]))

(def Ext
  "Dotted, lower-case file extension."
  [:re {:error/message "must be a dotted lower-case extension, e.g. \".cljc\""}
   #"^\.[a-z0-9]+$"])

(def BareExt
  "Extension without the leading dot."
  [:re {:error/message "must be a bare lower-case extension, e.g. \"cljc\""}
   #"^[a-z0-9]+$"])

(def DialectId
  "Registry key for a dialect."
  :keyword)

(def Feature
  "Reader-conditional platform feature keyword, as it appears in `#?(...)`."
  :keyword)

(def DialectKind
  "`:runtime` — an executable Clojure dialect.
   `:portable` — a cross-dialect source extension with no runtime of its own.
   `:data` — a tracked, non-executable extension."
  [:enum :runtime :portable :data])

(def Dialect
  "One registry entry.

   :dialect/exts            extensions this dialect OWNS (may be empty when a
                            runtime has no extension of its own)
   :dialect/reads           every extension the runtime consumes
   :dialect/features        platform features, highest priority first
   :dialect/source-roots    conventional project-relative roots this dialect's
                            sources live under, in probe order; a segment may
                            be `*` (e.g. \"crates/*/src\"). Repo-specific roots
                            belong in .hive-project.edn, not here.
   :dialect/core-ns         the namespace this dialect refers into every
                            compilation unit WITHOUT a `:require` (\"clojure.core\"
                            for Clojure, \"cljs.core\" for ClojureScript). Absent
                            when the dialect has no such namespace or the fact
                            is not established; absence never asserts that a
                            require IS needed.
   :dialect/default?        honours a `:default` reader-conditional branch
   :dialect/syntax?         owned extensions are Clojure surface syntax
   :dialect/compile-target? owned extensions are Clojure compilation units
   :dialect/tracked?        carto indexes the owned extensions
   :dialect/lsp?            clojure-lsp / clj-kondo surface var-defs for the
                            owned extensions; when false carto must fs-walk
                            them instead

   The `:gen/max` bounds below are GENERATION-ONLY. malli consults them when
   building a generator and never when validating, so a real dialect may own
   any number of extensions. See `Registry` for what they buy."
  [:map {:closed true}
   [:dialect/id DialectId]
   [:dialect/label [:string {:min 1}]]
   [:dialect/kind DialectKind]
   [:dialect/binary [:maybe [:string {:min 1}]]]
   [:dialect/exts [:set {:gen/max 3} Ext]]
   [:dialect/reads [:set {:gen/max 4} Ext]]
   [:dialect/features [:vector {:gen/max 3} Feature]]
   [:dialect/source-roots [:vector {:gen/max 3} [:string {:min 1}]]]
   [:dialect/core-ns {:optional true} [:maybe [:string {:min 1}]]]
   [:dialect/default? :boolean]
   [:dialect/syntax? :boolean]
   [:dialect/compile-target? :boolean]
   [:dialect/tracked? :boolean]
   [:dialect/lsp? :boolean]])

(def Registry
  "Ordered vector of dialects. Order is the ns->file probe order.

   `:gen/max` bounds the GENERATOR, not the value: malli reads it only when
   building a generator, so `m/validate` still accepts a registry of any
   length. The real default-registry has 11 dialects; unbounded generation
   produced ~26, each carrying up to 30 regex-generated extensions, and
   sampling cost grows super-linearly with that size. Nothing about `ids` /
   `ext->id` / `executable` is exercised by a 26-dialect value that a
   4-dialect one misses."
  [:vector {:min 1 :gen/max 4} Dialect])

(defn well-formed?
  "True when `registry` conforms to `Registry`, its ids are unique, and no
   extension is owned by two dialects."
  [registry]
  (boolean
   (and (m/validate Registry registry)
        (let [ids  (map :dialect/id registry)
              exts (mapcat :dialect/exts registry)]
          (and (= (count ids) (count (set ids)))
               (= (count exts) (count (set exts))))))))

(defn reads-own-exts?
  "True when every dialect reads the extensions it owns."
  [registry]
  (every? (fn [{:dialect/keys [exts reads]}]
            (every? reads exts))
          registry))

(m/=> well-formed? [:=> [:cat :any] :boolean])
(m/=> reads-own-exts? [:=> [:cat Registry] :boolean])

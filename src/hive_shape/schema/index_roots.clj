;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.index-roots
  "Malli value-object schemas for carto index-root resolution — the types layer
   under the source-root funnel (hive-shape.fs.ops).

   Vocabulary (DDD):
     SourceRoot   — one project-relative index root: a non-blank path string.
     CartoBlock   — the .hive-project.edn :carto block (:source-roots / :ignore),
                    modeled permissively for HCR-merged, hand-edited EDN.
     RootSources  — the four ordered inputs to the pure root merge
                    (deps-roots, lsp-roots, hcr-roots, fallback-roots).
     IndexRoots   — the merged output: a vec of non-blank roots. Distinctness
                    comes from the merge, not from the schema.

   Single source: these drive the m/=> contract on fs.ops/merge-index-roots
   AND the hive-schemas.test property/mutation facets — tighten a schema and the
   tests tighten with it, no hand-written generator.")

(def SourceRoot
  [:string {:min 1}])

(def RelPathSeq
  "A permissive sequence of path strings as they arrive from EDN: nil-tolerant at
   both the seq and element level (HCR chains and hand edits carry nils)."
  [:maybe [:sequential [:maybe :string]]])

(def CartoBlock
  "The .hive-project.edn :carto block. Both keys optional; open for forward keys."
  [:map {:closed false}
   [:source-roots {:optional true} RelPathSeq]
   [:ignore       {:optional true} RelPathSeq]])

(def RootSources
  "Inputs to the pure index-root merge — four ordered, nil-tolerant sources:
   deps.edn roots, existing .lsp/config.edn :source-paths, HCR-declared
   :carto :source-roots, on-disk fallback. Open map: an optional :ignore?
   predicate (a fn) rides alongside, unschematized."
  [:map {:closed false}
   [:deps-roots     {:optional true} RelPathSeq]
   [:lsp-roots      {:optional true} RelPathSeq]
   [:hcr-roots      {:optional true} RelPathSeq]
   [:fallback-roots {:optional true} RelPathSeq]])

(def IndexRoots
  "The merged index roots: a vec of non-blank relative path strings.

   Distinctness is a guarantee of the PRODUCER (fs.ops/merge-index-roots
   dedupes), not of this schema — a vector with repeats validates."
  [:vector SourceRoot])

(def schemas
  "Declarative {schema-key malli-form} bundle — registrable into the shared
   hive-spi core-op registry when a config-validation surface is wired."
  {:carto/source-root  SourceRoot
   :carto/block        CartoBlock
   :carto/root-sources RootSources
   :carto/index-roots  IndexRoots})

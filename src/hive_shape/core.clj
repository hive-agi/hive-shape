;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.core
  "Façade over the structural-analysis submodules.

   The public surface is decomposed into:

     nav       — IO boundary + outline + ns-declaration (read-only)
     match     — extract-form + complexity + search-forms (read-only)
     edit      — splice / insert / delete top-level forms (pure mutators)
     validate  — ensure-require + ns-edit (ns-form shape edits)

   This ns re-exports the same public surface for backwards
   compatibility: every `requiring-resolve
   'hive-shape.core/<sym>` callsite keeps working,
   `with-redefs` on core/<sym> still intercepts the call, and the
   :sa/* registry keys resolve unchanged.

   IO semantics: reads files, delegates to parse.clj (pure). Each
   public fn takes a keyed map {:file str | :source str} and returns a
   data map or {:error str}."
  (:require [hive-shape.nav :as nav]
            [hive-shape.nav.match :as match]
            [hive-shape.edit :as edit]
            [hive-shape.validate :as validate]
            [malli.core]
            [hive-shape.schema.nav :as nav-schema]
            [hive-shape.schema.edit :as edit-schema]
            [hive-shape.schema.ns-specs :as ns-schema]))

;; =============================================================================
;; Re-exports — docstrings live on the underlying vars in the submodules.
;; We use `defn` (not `def`) to delegate through the implementation Var on
;; every invocation: (doc core/outline) points to this forwarding function,
;; and `with-redefs` on core's var still intercepts callers independently
;; without touching the submodule, preserving the contract tests' seam.
;; =============================================================================

;; nav — read-only file structure
(defn outline "See hive-shape.nav/outline." [& args] (apply nav/outline args))

(defn ns-declaration "See hive-shape.nav/ns-declaration." [& args] (apply nav/ns-declaration args))

;; match — read-only extraction / search / complexity
(defn extract-form "See hive-shape.nav.match/extract-form." [& args] (apply match/extract-form args))

(defn complexity "See hive-shape.nav.match/complexity." [& args] (apply match/complexity args))

(defn search-forms "See hive-shape.nav.match/search-forms." [& args] (apply match/search-forms args))

;; edit — pure mutators (return new source, do NOT write)
(defn splice-form-at "See hive-shape.edit/splice-form-at." [& args] (apply edit/splice-form-at args))

(defn splice-sexp-at "See hive-shape.edit/splice-sexp-at." [& args] (apply edit/splice-sexp-at args))

(defn insert-form "See hive-shape.edit/insert-form." [& args] (apply edit/insert-form args))

(defn delete-form "See hive-shape.edit/delete-form." [& args] (apply edit/delete-form args))

;; validate — ns-form shape edits
(defn ensure-require "See hive-shape.validate/ensure-require." [& args] (apply validate/ensure-require args))

(defn ns-edit "See hive-shape.validate/ns-edit." [& args] (apply validate/ns-edit args))

;; =============================================================================
;; Contracts — each forwarder carries the SAME schema as the var it delegates
;; to, so the facade promises exactly what the submodule promises.
;; =============================================================================

(malli.core/=> outline
               [:=> [:cat nav-schema/SourceRef] nav-schema/OutlineResult])

(malli.core/=> ns-declaration
               [:=> [:cat nav-schema/SourceRef] nav-schema/NsDeclarationResult])

(malli.core/=> extract-form
               [:=> [:cat nav-schema/ExtractParams] nav-schema/ExtractResult])

(malli.core/=> complexity
               [:=> [:cat nav-schema/SourceRef] nav-schema/ComplexityResult])

(malli.core/=> search-forms
               [:=> [:cat nav-schema/SearchParams] nav-schema/SearchResult])

(malli.core/=> splice-form-at
               [:=> [:cat edit-schema/SpliceFormParams] edit-schema/SpliceFormResult])

(malli.core/=> splice-sexp-at
               [:=> [:cat edit-schema/SpliceSexpParams] edit-schema/SpliceSexpResult])

(malli.core/=> insert-form
               [:=> [:cat edit-schema/InsertParams] edit-schema/InsertResult])

(malli.core/=> delete-form
               [:=> [:cat edit-schema/DeleteParams] edit-schema/DeleteResult])

(malli.core/=> ensure-require
               [:=> [:cat ns-schema/NsEditParams] ns-schema/NsEditResult])

(malli.core/=> ns-edit
               [:=> [:cat ns-schema/NsEditParams] ns-schema/NsEditResult])

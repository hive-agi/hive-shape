;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse
  "Façade over the hive-shape.parse.* submodules.

   Original parse.clj (615 LOC) decomposed by SLAP (refactor plan P0
   hotspot 04) into:

     parse.tokens  — def-form classification constants + safe-sexpr
     parse.zip     — zipper position / sibling primitives
     parse.meta    — per-form metadata (arity/docstring/name) +
                     ns-clause parsers (:require / :import)
     parse.complexity — form-level complexity metrics (nesting,
                     let/cond counts, aggregate form-complexity)
     parse.forms   — file-outline, extraction, structural search,
                     ns-declaration, forms-diff

   This ns re-exports the same public surface for backwards
   compatibility: every `hive-shape.parse/<sym>`
   callsite keeps resolving, and `with-redefs` on this ns's vars still
   intercepts callers that went through the façade.

   L1.5: Complements L1 (clj-kondo var-defs/call-graph) with form-level
   awareness: complete form bodies, structural outlines, nesting
   metrics, arity details, docstrings, and pattern-based structural
   search."
  (:require [hive-shape.parse.forms :as forms]
            [hive-shape.parse.complexity :as cx]
            [hive-shape.parse.address :as address]
            [hive-shape.parse.semantics :as semantics]
            [hive-shape.parse.schema :as pschema]
            [malli.core]
            [hive-shape.schema.parse :as parse-schema]
            [hive-shape.schema.satellite :as sat-schema]))

;; =============================================================================
;; Re-exports — the full pre-refactor public API, pointing at forms.clj
;; (which transitively pulls in tokens / zip / meta).
;; =============================================================================

(def nesting-depth
  "See hive-shape.parse.complexity/nesting-depth."
  cx/nesting-depth)

(def count-let-bindings
  "See hive-shape.parse.complexity/count-let-bindings."
  cx/count-let-bindings)

(def count-cond-branches
  "See hive-shape.parse.complexity/count-cond-branches."
  cx/count-cond-branches)

(def form-complexity
  "See hive-shape.parse.complexity/form-complexity."
  cx/form-complexity)

(def file-outline
  "See hive-shape.parse.forms/file-outline."
  forms/file-outline)

(def form-anchors
  "See hive-shape.parse.forms/form-anchors."
  forms/form-anchors)

(def primary-form-address
  "See hive-shape.parse.forms/primary-form-address."
  forms/primary-form-address)

(def form-qn
  "See hive-shape.parse.forms/form-qn."
  forms/form-qn)

(def primary-form-anchor
  "See hive-shape.parse.forms/primary-form-anchor."
  forms/primary-form-anchor)

(def addressable-handles
  "See hive-shape.parse.forms/addressable-handles."
  forms/addressable-handles)

(def addressable-forms
  "See hive-shape.parse.forms/addressable-forms."
  forms/addressable-forms)

(def addressable-anchors
  "See hive-shape.parse.forms/addressable-anchors."
  forms/addressable-anchors)

(def resolve-addressable-form
  "See hive-shape.parse.forms/resolve-addressable-form."
  forms/resolve-addressable-form)

(def extract-form-at-line
  "See hive-shape.parse.forms/extract-form-at-line."
  forms/extract-form-at-line)

(def extract-form-by-name
  "See hive-shape.parse.forms/extract-form-by-name."
  forms/extract-form-by-name)

(def find-forms-matching
  "See hive-shape.parse.forms/find-forms-matching."
  forms/find-forms-matching)

(def extract-ns-declaration
  "See hive-shape.parse.forms/extract-ns-declaration."
  forms/extract-ns-declaration)

(def source-ns
  "See hive-shape.parse.forms/source-ns."
  forms/source-ns)

(def forms-diff
  "See hive-shape.parse.forms/forms-diff."
  forms/forms-diff)

(def addressable-syntax
  "See hive-shape.parse.address/addressable-syntax."
  address/addressable-syntax)

(def resolve-form-address
  "See hive-shape.parse.address/resolve-address."
  address/resolve-address)

(def replace-form-address
  "See hive-shape.parse.address/replace-address."
  address/replace-address)

(def delete-form-address
  "See hive-shape.parse.address/delete-address."
  address/delete-address)

(def form-address-strings
  "See hive-shape.parse.address/address-strings."
  address/address-strings)

(def register-form-semantics!
  "See hive-shape.parse.semantics/register!."
  semantics/register!)

(def unregister-form-semantics-provider!
  "See hive-shape.parse.semantics/unregister-provider!."
  semantics/unregister-provider!)

(def register-form-semantics-provider!
  "See hive-shape.parse.semantics/register-provider!."
  semantics/register-provider!)

(def form-semantics-provider
  "See hive-shape.parse.semantics/provider."
  semantics/provider)

(def unregister-form-semantics!
  "See hive-shape.parse.semantics/unregister!."
  semantics/unregister!)

(def form-semantics-registrations
  "See hive-shape.parse.semantics/registrations.

   The macro vocabulary a parse resolves against, read at CALL time. Select a
   scope by binding `hive-shape.parse.semantics/*scope*` itself: the dynamic var
   is deliberately NOT re-exported here, because a `def` alias would copy its
   value at load time and never see a later binding."
  semantics/registrations)

;; =============================================================================
;; Function-schema satellites — `(m/=> subj …)` / `(s/fdef subj …)` forms, the
;; subject they name, and the qualified var that subject resolves to.
;; =============================================================================

(def satellite-head?
  "See hive-shape.parse.schema/satellite-head?."
  pschema/satellite-head?)

(def satellite-info
  "See hive-shape.parse.schema/satellite-info."
  pschema/satellite-info)

(def satellites
  "See hive-shape.parse.schema/satellites."
  pschema/satellites)

(def satellite-ns-context
  "See hive-shape.parse.schema/ns-context."
  pschema/ns-context)

(def resolve-satellite-subject
  "See hive-shape.parse.schema/resolve-subject."
  pschema/resolve-subject)

(def linked-satellites
  "See hive-shape.parse.schema/linked-satellites."
  pschema/linked-satellites)

(def satellites-by-subject
  "See hive-shape.parse.schema/satellites-by-subject."
  pschema/satellites-by-subject)

(def local-satellites
  "See hive-shape.parse.schema/local-satellites."
  pschema/local-satellites)

(def attached-satellites
  "See hive-shape.parse.schema/attached-satellites."
  pschema/attached-satellites)

(def strip-satellites
  "See hive-shape.parse.schema/strip-satellites."
  pschema/strip-satellites)

(def satellite-require
  "See hive-shape.parse.schema/satellite-require."
  pschema/satellite-require)

(malli.core/=> file-outline
               [:=> [:cat parse-schema/Source] [:maybe parse-schema/FileOutline]])

(malli.core/=> extract-form-by-name
               [:=> [:cat parse-schema/Source parse-schema/SemanticAddress] [:maybe parse-schema/ExtractedForm]])

(malli.core/=> extract-form-at-line
               [:=> [:cat parse-schema/Source :int] [:maybe parse-schema/ExtractedForm]])

(malli.core/=> find-forms-matching
               [:=> [:cat parse-schema/Source parse-schema/FormPredicates] [:maybe [:vector parse-schema/OutlineForm]]])

(malli.core/=> extract-ns-declaration
               [:=> [:cat parse-schema/Source] [:maybe parse-schema/NsDeclaration]])

(malli.core/=> source-ns
               [:=> [:cat parse-schema/Source] [:maybe :string]])

(malli.core/=> forms-diff
               [:=> [:cat parse-schema/Source parse-schema/Source] parse-schema/FormsDiff])

(malli.core/=> form-complexity
               [:=> [:cat parse-schema/Zloc] parse-schema/ComplexityMetrics])

(malli.core/=> nesting-depth
               [:=> [:cat parse-schema/Zloc] :int])

(malli.core/=> count-let-bindings
               [:=> [:cat parse-schema/Zloc] :int])

(malli.core/=> count-cond-branches
               [:=> [:cat parse-schema/Zloc] :int])

(malli.core/=> addressable-handles
               [:=> [:cat parse-schema/Source] parse-schema/HandleSet])

(malli.core/=> addressable-forms
               [:=> [:cat parse-schema/Source] [:maybe [:vector parse-schema/AddressableForm]]])

(malli.core/=> addressable-anchors
               [:=> [:cat parse-schema/Source] parse-schema/AnchorSet])

(malli.core/=> resolve-addressable-form
               [:=> [:cat parse-schema/Source parse-schema/SemanticAddress] [:maybe parse-schema/ParsedForm]])

(malli.core/=> primary-form-address
               [:=> [:cat [:maybe :string] [:maybe :map]] [:maybe :string]])

(malli.core/=> addressable-syntax
               [:function
                [:=> [:cat parse-schema/Source] [:vector parse-schema/AddressedForm]]
                [:=> [:cat parse-schema/SourceId parse-schema/Source] [:vector parse-schema/AddressedForm]]])

(malli.core/=> resolve-form-address
               [:function
                [:=> [:cat parse-schema/Source parse-schema/AddressRequest] [:maybe parse-schema/AddressedForm]]
                [:=> [:cat parse-schema/SourceId parse-schema/Source parse-schema/AddressRequest] [:maybe parse-schema/AddressedForm]]])

(malli.core/=> replace-form-address
               [:function
                [:=> [:cat parse-schema/Source parse-schema/AddressRequest [:maybe :string]] parse-schema/AddressEditResult]
                [:=> [:cat parse-schema/SourceId parse-schema/Source parse-schema/AddressRequest [:maybe :string]] parse-schema/AddressEditResult]])

(malli.core/=> delete-form-address
               [:function
                [:=> [:cat parse-schema/Source parse-schema/AddressRequest] parse-schema/AddressEditResult]
                [:=> [:cat parse-schema/SourceId parse-schema/Source parse-schema/AddressRequest] parse-schema/AddressEditResult]])

(malli.core/=> form-address-strings
               [:=> [:cat parse-schema/FormAddress] [:vector :string]])

(malli.core/=> register-form-semantics!
               [:function
                [:=> [:cat :symbol parse-schema/Semantics] parse-schema/Semantics]
                [:=> [:cat :symbol parse-schema/Semantics parse-schema/RegisterOpts] parse-schema/Semantics]])

(malli.core/=> unregister-form-semantics!
               [:=> [:cat :symbol] [:maybe parse-schema/Semantics]])

(malli.core/=> register-form-semantics-provider!
               [:=> [:cat parse-schema/SemanticsProvider] parse-schema/SemanticsProvider])

(malli.core/=> unregister-form-semantics-provider!
               [:=> [:cat parse-schema/SemanticsProvider] parse-schema/SemanticsProvider])

(malli.core/=> form-semantics-provider
               [:=> [:cat :map] parse-schema/SemanticsProvider])

(malli.core/=> satellite-info
               [:=> [:cat parse-schema/Zloc] [:maybe sat-schema/Satellite]])

(malli.core/=> satellites
               [:=> [:cat parse-schema/Source] [:vector sat-schema/Satellite]])

(malli.core/=> satellite-ns-context
               [:=> [:cat parse-schema/Source] sat-schema/NsContext])

(malli.core/=> resolve-satellite-subject
               [:=> [:cat sat-schema/NsContext sat-schema/Satellite] parse-schema/SubjectResolution])

(malli.core/=> linked-satellites
               [:function
                [:=> [:cat parse-schema/Source] [:vector sat-schema/LinkedSatellite]]
                [:=> [:cat parse-schema/Source sat-schema/NsContext] [:vector sat-schema/LinkedSatellite]]])

(malli.core/=> satellites-by-subject
               [:function
                [:=> [:cat parse-schema/Source] parse-schema/SatellitesBySubject]
                [:=> [:cat parse-schema/Source sat-schema/NsContext] parse-schema/SatellitesBySubject]])

(malli.core/=> local-satellites
               [:function
                [:=> [:cat parse-schema/Source] parse-schema/LocalSatellites]
                [:=> [:cat parse-schema/Source sat-schema/NsContext] parse-schema/LocalSatellites]])

(malli.core/=> attached-satellites
               [:function
                [:=> [:cat parse-schema/Source parse-schema/SatelliteTargets] [:vector sat-schema/LinkedSatellite]]
                [:=> [:cat parse-schema/Source parse-schema/SatelliteTargets sat-schema/NsContext] [:vector sat-schema/LinkedSatellite]]])

(malli.core/=> strip-satellites
               [:function
                [:=> [:cat parse-schema/Source parse-schema/SatelliteTargets] [:maybe :string]]
                [:=> [:cat parse-schema/Source parse-schema/SatelliteTargets sat-schema/NsContext] [:maybe :string]]])

(malli.core/=> satellite-require
               [:=> [:cat sat-schema/Satellite] sat-schema/Libspec])

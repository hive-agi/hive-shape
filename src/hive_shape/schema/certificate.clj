;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.certificate
  "The certificate value object: what a rewrite suggestion can CLAIM about
   itself, and at what strength.

   THE BOUNDARY, settled by [HIVE-SHAPE-P6]. hive-shape owns the certificate's
   SHAPE. It does not own the tier LADDER. The ladder ranks external verifiers
   (clj-kondo, malli contracts, Typed Clojure, generative check, ansatz proof)
   and lives with them, in hive-carto's `cartography.verify.vocabulary`. This
   leaf emits evidence and never a rung: its one producer,
   `rewrite.try-catch/classification->certificate`, answers :tier :none
   unconditionally, and can measure nothing stronger.

   So the five-key shape is the invariant and the tier vocabulary is a
   PARAMETER. `certificate` takes a tier schema and returns the map schema;
   `Certificate` is the open instance at `Tier`. A consumer holding a closed
   vocabulary narrows by calling `certificate` with it, so the five keys have
   one definition rather than one per repo.

   Narrowing only ever tightens the :tier position, so every value of
   `(certificate T)` is a value of `Certificate` whenever T is narrower than
   `Tier`. That substitution law is checked, not asserted.

   THE INVARIANT WORTH STATING: confidence is EVIDENCE, never a tier. A
   0.9-confidence heuristic guess is not a proof, and the algebra must not let
   a caller launder one into the other. That is why :confidence lives under
   :evidence and has no path to :tier."
  (:require [hive-shape.schema.parse-anchor :as anchor-schema]
            [malli.core]))

(def Tier
  "How strongly the certificate's claim is BACKED, as an OPEN keyword.

   Open because the rungs are a REGISTRY, and it lives in the consumer
   (hive-carto `cartography.verify.vocabulary/register-tier!`, which an IAddon
   may extend at runtime). An enum here would turn adding a rung into a schema
   break instead of a registration.

   :none is the only tier this leaf produces."
  :keyword)

(def Verdict
  "What the certificate SAYS about the suggestion.

   :needs-review is the human gate: the shared checker refuses the suggestion
   rather than each caller re-implementing the check. :unknown is the honest
   answer for every heuristic result that is not explicitly gated."
  [:enum :needs-review :unknown])

(def Obligations
  "What must still be discharged before the claim holds. Empty under tier
   :none, because a certificate with no witness cannot have discharged
   anything, and a caller must never read empty as `nothing left to do`."
  [:set :keyword])

(def Anchors
  "The addresses the claim is ABOUT. Empty today: the try-catch classifier
   reports on the form it was handed and does not name it."
  [:set anchor-schema/Anchor])

(def Evidence
  "Whatever the producer observed, uninterpreted. OPEN on purpose — each
   classifier records what it saw, and a consumer that does not recognise a
   producer must be able to carry the map through rather than reject it.

   :confidence is a heuristic's self-report. It belongs HERE, under evidence,
   and must never be read as a tier."
  [:map {:closed false}
   [:classifier {:optional true} :keyword]
   [:kind       {:optional true} [:maybe :keyword]]
   [:confidence {:optional true} [:maybe number?]]
   [:details    {:optional true} [:maybe :map]]])

(defn certificate
  "The certificate map schema over `tier-schema`.

   All five keys always present: a certificate missing :obligations would read
   as `nothing outstanding`, which is the opposite of what an absent key means.

   `tier-schema` is the ONLY variable. A consumer holding a closed tier
   vocabulary narrows by calling this with it, rather than restating the five
   keys and drifting from them."
  [tier-schema]
  [:map
   [:tier        tier-schema]
   [:verdict     Verdict]
   [:obligations Obligations]
   [:anchors     Anchors]
   [:evidence    Evidence]])

(def Certificate
  "The OPEN certificate: `certificate` at the unconstrained `Tier`.

   The weakest member of the family and the one every narrowing refines, so a
   value carrying a tier this leaf has never heard of still validates here."
  (certificate Tier))

(malli.core/=> certificate [:=> [:cat :any] vector?])

(def Classification
  "Input to `classification->certificate`: a try-catch classifier verdict.
   Every key optional and nilable — the fn is total over a partial map and
   answers :unknown rather than throwing."
  [:map {:closed false}
   [:kind       {:optional true} [:maybe :keyword]]
   [:confidence {:optional true} [:maybe number?]]
   [:details    {:optional true} [:maybe :map]]])

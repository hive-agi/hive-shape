;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.parse-hygiene
  "Malli value objects for qualifier justification.

   Mirrors `hive-shape.schema.parse-kind`, which does the same job for the
   classification chain, so the two extensible chains in this library are
   schematized the same way rather than one being described and one not.

   Requires NOTHING from hive-shape.parse.hygiene: the implementation requires
   this. The justifier protocol is therefore opaque `some?` here and is
   :and-composed with a local `satisfies?` guard AT the contract site, where
   the protocol is in scope.")

(def RuleId
  "A justification's identity. Any keyword: the built-ins are unqualified and a
   consumer's should be namespaced, but nothing enforces that, because a
   registry that rejected a consumer's chosen key would defeat the seam."
  :keyword)

(def Justifies
  "The predicate a rule contributes: (fn [context qualifier]) truthy when the
   rule EXCUSES the qualifier.

   Only ever consulted for its truthiness, and only ever able to excuse. A rule
   cannot veto, which is what makes registering one monotonic."
  [:=> [:cat :map :string] :any])

(def JustificationRule
  "One registered justification. :order decides evaluation position and is
   spaced by 100 among the built-ins so a consumer can slot between them.
   Because the chain is a DISJUNCTION, order affects only cost, never outcome."
  [:map
   [:justification/id RuleId]
   [:justification/order number?]
   [:justification/justifies? fn?]])

(def RuleChain
  "Rules in evaluation order, as `chain` returns them."
  [:sequential JustificationRule])

(def RuleRegistry
  "The registry as stored: id -> rule. `chain` is its ordered projection."
  [:map-of RuleId JustificationRule])

(def Context
  "What the ns form establishes, against which a qualifier is judged.

   Namespaces and aliases are STRING sets, not symbols, because a qualifier
   read off a symbol is itself a string and comparing the two forms directly is
   the whole job. :own-ns is nil in a file with no ns form, which is not an
   error: it simply justifies nothing."
  [:map
   [:nses [:set :string]]
   [:aliases [:set :string]]
   [:own-ns [:maybe :string]]])

(def Finding
  "One unjustified qualifier: the symbol as written, and the qualifier alone so
   a caller can group by it without re-parsing."
  [:map
   [:sym symbol?]
   [:alias :string]])

(def Findings
  "A lint report. Empty means clean, and because the chain can only excuse, a
   report never grows when a rule is registered."
  [:vector Finding])

(def Justifier
  "A value implementing parse.hygiene/IQualifierJustifier. Opaque here for the
   same reason parse-kind/Classifier is: the protocol lives in the
   implementation namespace. NOT a generator source."
  [:fn {:error/message "must satisfy hive-shape.parse.hygiene/IQualifierJustifier"}
   some?])

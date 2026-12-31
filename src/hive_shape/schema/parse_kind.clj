;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.schema.parse-kind
  "Malli value-objects for `hive-shape.parse.kind` — the OPEN rule chain that
   decides which syntax family a CST node belongs to.

   Requires NOTHING from hive-shape.parse.kind: the implementation requires
   this. The classifier protocol is therefore opaque `some?` here and is
   :and-composed with a local `satisfies?` guard AT the contract site, where
   the protocol is in scope.")

(def RuleId
  "The family a rule votes for. It is the DISPATCH VALUE of
   `hive-shape.parse.address/syntax-kind`, which is why registering a rule and
   adding the matching `defmethod` are the two halves of one act."
  :keyword)

(def Node
  "What a rule is asked to classify: the zipper location plus whatever semantic
   projection was already resolved for it.

   :zloc is a rewrite-clj location, opaque here. :semantic-form is nil when no
   registered macro semantics matched, which is the ordinary case and the
   reason `:semantic` cannot simply be a tag test."
  [:map
   [:zloc :any]
   [:semantic-form {:optional true} [:maybe :map]]])

(def KindRule
  "One vote in the chain. :match? is called with the Node and answers truthy to
   claim it.

   :order is the tie-breaker and the whole reason this is a chain rather than a
   set: `:semantic` must beat `:list` on a node that is both. Lower runs first.
   Rules registered at equal order keep registration order, so a consumer that
   does not care never has to invent a number."
  [:map
   [:kind-rule/id     RuleId]
   [:kind-rule/match? fn?]
   [:kind-rule/order  :int]])

(def KindRules
  "The chain, already sorted. Always non-empty in practice: the built-in
   fallback rule claims everything nothing else did."
  [:sequential KindRule])

(def RuleRegistry
  "The stored chain, keyed by rule id so a re-registration REPLACES rather than
   duplicates. Order is recovered from :kind-rule/order, never from map order."
  [:map-of RuleId KindRule])

(def Classifier
  "A value implementing parse.kind/IKindClassifier. Opaque here for the same
   reason parse-semantics/Semantics is: the protocol lives in the implementation
   namespace. NOT a generator source."
  [:fn {:error/message "must satisfy hive-shape.parse.kind/IKindClassifier"} some?])

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.edit.guard
  "The post-write source guard: \"the source still parses\" enforced as a
   post-condition on every EditOp, not just the one that happened to check.

   THE SHAPE. An edit executor writes; the guard reads the file back, asks an
   oracle whether it still parses, and restores the pre-edit bytes when the
   edit is what broke it. `guarding` wraps any executor, so a seventh EditOp
   variant is covered the moment it is dispatched, with no edit here.

   THE ORACLE IS A SEAM, and it must be, because hive-shape addresses twelve
   dialects and the Clojure reader is the right judge of only some of them.
   `ISourceOracle` answers two questions: does it have standing over this file,
   and does this text parse. `clojure-syntax-oracle` takes standing from the
   dialect registry's `:dialect/syntax?` flag, so registering a dialect brings
   it under (or leaves it outside) the guard by declaration rather than by an
   edit here. An oracle without standing ABSTAINS; it never rejects.

   THE GUARD BLAMES THE EDIT, NOT THE FILE. A source that already failed to
   parse before the edit was not broken by it, and rolling back would restore
   an equally broken file while hiding that fact. So `decide` reads both the
   before and the after verdict, and only rolls back the edit that moved the
   source from parsing to not."
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-shape.edit.operation :as edit-op]
            [hive-shape.fs.dialect.registry :as dialects]
            [hive-shape.parse.diagnostic :as diagnostic]
            [malli.core]))

;; ---------------------------------------------------------------------------
;; Kernel: pure, no filesystem, no reader
;; ---------------------------------------------------------------------------

(defadt GuardDecision
  "What the guard concluded about one write.

   Two variants, and the set is closed: either the written bytes stand or they
   are restored. The :reason is what makes a `keep` auditable, since three very
   different situations all keep."
  [:guard/keep     {:reason keyword?}]
  [:guard/rollback {:reason keyword? :diagnostic map?}])

(def GuardReason
  "Why the guard decided as it did. Enumerated because the four cases are
   exactly the four rows of `decide`, and a fifth would be a change to the
   decision itself rather than a new registration."
  [:enum :dialect-not-guarded :source-parses :already-invalid
   :source-would-not-parse])

(defn decide
  "Decide the fate of a write from the oracle's standing and its two verdicts.

   Total over the four cases, and deliberately asymmetric about blame:

     no standing              -> keep, :dialect-not-guarded
     after parses             -> keep, :source-parses
     after fails, before too  -> keep, :already-invalid
     after fails, before ok   -> ROLLBACK, :source-would-not-parse

   The third row is the one worth stating: an edit to an already-broken file
   did not break it, and restoring the equally-broken original would destroy
   the caller's work while claiming to protect it."
  [standing? before-verdict after-verdict]
  (cond
    (not standing?)         (guard-decision :guard/keep {:reason :dialect-not-guarded})
    (:valid? after-verdict) (guard-decision :guard/keep {:reason :source-parses})
    (not (:valid? before-verdict))
    (guard-decision :guard/keep {:reason :already-invalid})
    :else (guard-decision :guard/rollback
                          {:reason     :source-would-not-parse
                           :diagnostic after-verdict})))

(defn rollback?
  "True when `decision` calls for restoring the pre-edit bytes."
  [decision]
  (= :guard/rollback (:adt/variant decision)))

(defn reason
  "The decision's reason keyword."
  [decision]
  (:reason decision))

;; ---------------------------------------------------------------------------
;; Protocol: the oracle seam
;; ---------------------------------------------------------------------------

(defprotocol ISourceOracle
  "Judge of whether a source text is well-formed.

   `-standing?` is the abstention seam: an oracle asked about a file it cannot
   judge answers false, and the guard then keeps the write untouched. It is
   never an oracle's job to reject what it does not understand."
  (-standing? [oracle file] "Can this oracle judge `file`?")
  (-diagnose [oracle text] "A ParseDiagnostic verdict for `text`."))

(defn ext-of
  "The extension of `path`, dot included, or nil. Pure."
  [path]
  (when (string? path)
    (let [base (subs path (inc (.lastIndexOf ^String path "/")))
          dot  (.lastIndexOf ^String base ".")]
      (when (pos? dot) (subs base dot)))))

(defn clojure-syntax-oracle
  "The Clojure reader as an oracle, with standing over exactly those files
   whose owning dialect declares `:dialect/syntax? true`.

   Standing is READ FROM THE REGISTRY, not listed here, so a dialect that
   arrives through `dialects/register` is judged (or excused) by its own
   declaration. `.phel` and `.edn` declare false and are left alone."
  ([] (clojure-syntax-oracle dialects/default-registry))
  ([registry]
   (let [ext->id (dialects/ext->id registry)
         by-id   (dialects/by-id registry)]
     (reify ISourceOracle
       (-standing? [_ file]
         (boolean (some-> file ext-of ext->id by-id :dialect/syntax?)))
       (-diagnose [_ text]
         (diagnostic/diagnose-source text))))))

;; ---------------------------------------------------------------------------
;; Boundary: wraps an executor; the filesystem arrives as functions
;; ---------------------------------------------------------------------------

(defrecord SourceGuard [oracle read-file write-file!])

(defn source-guard
  "A guard over `oracle`, reading and writing through the supplied functions.

   The filesystem arrives as two functions rather than a required namespace so
   the guard is exercised in memory over a map of path -> text, which is how
   its laws are actually checked."
  [oracle read-file write-file!]
  (->SourceGuard oracle read-file write-file!))

(defn guarding
  "Wrap `execute!` so the source it writes is read back and judged.

   Returns a function of one EditOp. An op whose target the oracle cannot judge
   runs unwrapped. An op that leaves the file byte-identical is not diagnosed,
   which keeps a no-op cheap and keeps an untouched broken file from being
   blamed on the op that did not touch it.

   On rollback the pre-edit bytes are restored and the op's result is REPLACED
   by an error naming the diagnostic, so a caller cannot read success off a
   write that was undone."
  [{:keys [oracle read-file write-file!]} execute!]
  (fn guarded-execute! [op]
    (let [file (edit-op/target-file op)]
      (if-not (and file (-standing? oracle file))
        (execute! op)
        (let [before (read-file file)
              result (execute! op)
              after  (read-file file)]
          (if (= before after)
            result
            (let [decision (decide true
                                   (-diagnose oracle before)
                                   (-diagnose oracle after))]
              (if-not (rollback? decision)
                result
                (do
                  (write-file! file before)
                  {:error        "Edit left source unparseable; original restored"
                   :reason       :post-edit-invalid
                   :failed-op    (edit-op/op-map op)
                   :diagnostic   (:diagnostic decision)
                   :rollback-ok? (= before (read-file file))})))))))))

(def Oracle
  "A value implementing `ISourceOracle`. Opaque to a schema namespace for the
   usual reason, so the `satisfies?` guard is stated here."
  [:fn {:error/message "must satisfy hive-shape.edit.guard/ISourceOracle"}
   #(satisfies? ISourceOracle %)])

(def Guard
  "What `guarding` consumes: an oracle plus the two filesystem functions. A map
   rather than a record schema, so a caller may hand over a plain map and skip
   `source-guard` entirely."
  [:map
   [:oracle Oracle]
   [:read-file fn?]
   [:write-file! fn?]])

(malli.core/=> decide
               [:=> [:cat :boolean [:maybe :map] [:maybe :map]] GuardDecisionMalli])

(malli.core/=> clojure-syntax-oracle
               [:function
                [:=> [:cat] Oracle]
                [:=> [:cat [:sequential :map]] Oracle]])

(malli.core/=> source-guard [:=> [:cat Oracle fn? fn?] Guard])

(malli.core/=> guarding [:=> [:cat Guard fn?] fn?])

(malli.core/=> rollback? [:=> [:cat GuardDecisionMalli] :boolean])

(malli.core/=> reason [:=> [:cat GuardDecisionMalli] GuardReason])

(malli.core/=> ext-of [:=> [:cat :any] [:maybe :string]])

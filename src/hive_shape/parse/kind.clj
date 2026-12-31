;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.kind
  "Which SYNTAX FAMILY does a CST node belong to?

   The answer is a rule id, and that id is the dispatch value of
   `hive-shape.parse.address/syntax-kind`. Adding a family is therefore two
   REGISTRATIONS and no edits: `register-rule!` here, `defmethod syntax-kind`
   there. Before this namespace the decision was a `cond` inside the
   multimethod's own dispatch fn, so the multimethod was open at the tail and
   closed at the head: you could add a method but nothing could ever reach it.

   ORDER IS THE POINT. A `(defn f [x] ...)` node is a :list AND, once macro
   semantics resolve it, a :semantic. The chain is ordered so :semantic votes
   first; a set of predicates could not express that.

   LAYERING. Everything here is pure except the one registry atom: rules are
   data, `classify` is a fold over them, and `RuleChainClassifier` is a record
   over a chain VALUE, so a caller can classify against an explicit chain with
   no global state at all. The atom exists only so a consumer loaded later can
   extend the default chain."
  (:require [rewrite-clj.zip :as z]
            [malli.core]
            [hive-shape.parse.outline-cache :as ocache]
            [hive-shape.schema.parse-kind :as pkx]))

;; ---------------------------------------------------------------------------
;; Protocol — the strategy seam (DIP)
;; ---------------------------------------------------------------------------

(defprotocol IKindClassifier
  "How a node is assigned to a syntax family.

   ONE method on purpose (ISP). A consumer that wants a wholly different
   strategy — a parser that already knows the family, a cache, a stub in a test
   — implements this and never touches the rule chain. Consumers that only want
   one more family register a rule instead."
  (-classify [classifier node]
    "Return the rule id claiming `node`. Must be TOTAL: every node gets a
     family, so an implementation that can abstain has to supply its own
     fallback rather than answering nil."))

;; ---------------------------------------------------------------------------
;; Core — the built-in families, as data
;; ---------------------------------------------------------------------------

(def collection-tags
  "rewrite-clj tags that are a collection literal, not an invocation."
  #{:vector :map :set})

(def reader-tags
  "rewrite-clj tags introduced by reader syntax rather than by a head symbol."
  #{:quote :syntax-quote :unquote :unquote-splicing :deref :var
    :reader-macro :meta :meta* :uneval :fn :namespaced-map :map-qualifier
    :reader-cond :reader-cond-splice :tagged-literal})

(defn- tag-of
  [{:keys [zloc]}]
  (when zloc (z/tag zloc)))

(def built-in-rules
  "The BASELINE chain, in the order it is evaluated. Not the effective chain:
   read that with `rules`, since a consumer may have registered more.

   These reproduce, exactly, the cond that used to live inside syntax-kind's
   dispatch fn. The orders are spaced by 100 so a consumer can slot a rule
   between two of them without renumbering anything."
  [{:kind-rule/id     :semantic
    :kind-rule/order  100
    :kind-rule/match? (fn [node] (some? (:semantic-form node)))}
   {:kind-rule/id     :comment
    :kind-rule/order  200
    :kind-rule/match? (fn [node] (= :comment (tag-of node)))}
   {:kind-rule/id     :list
    :kind-rule/order  300
    :kind-rule/match? (fn [node] (= :list (tag-of node)))}
   {:kind-rule/id     :collection
    :kind-rule/order  400
    :kind-rule/match? (fn [node] (contains? collection-tags (tag-of node)))}
   {:kind-rule/id     :reader
    :kind-rule/order  500
    :kind-rule/match? (fn [node] (contains? reader-tags (tag-of node)))}
   {:kind-rule/id     :literal
    :kind-rule/order  1000
    :kind-rule/match? (constantly true)}])

;; ---------------------------------------------------------------------------
;; Pure — the chain and the fold over it
;; ---------------------------------------------------------------------------

(defn- assert-rule
  [{:kind-rule/keys [id match? order] :as rule}]
  (when-not (keyword? id)
    (throw (ex-info "Kind rule id must be a keyword"
                    {:type :parse-kind/invalid-id :rule rule})))
  (when-not (fn? match?)
    (throw (ex-info "Kind rule :match? must be a function"
                    {:type :parse-kind/invalid-match :rule rule})))
  (when-not (int? order)
    (throw (ex-info "Kind rule :order must be an integer"
                    {:type :parse-kind/invalid-order :rule rule})))
  rule)

(defn chain
  "Sort a registry into the chain evaluation order: by :kind-rule/order, then
   by registration sequence so equal orders are stable. Pure."
  [registry]
  (->> (vals registry)
       (sort-by (juxt :kind-rule/order :kind-rule/seq))
       vec))

(defn classify-with
  "The rule id `chain` assigns to `node`: the first rule whose :match? claims
   it. Pure, and total as long as the chain ends in a catch-all — the built-in
   :literal rule is that catch-all.

   Answers nil for a chain that claims nothing, rather than inventing a family.
   `classify` is where totality is enforced."
  [chain node]
  (some (fn [{:kind-rule/keys [id match?]}]
          (when (match? node) id))
        chain))

;; ---------------------------------------------------------------------------
;; Boundary — the one piece of state, and the default strategy over it
;; ---------------------------------------------------------------------------

(defonce ^:private registry
  ;; rule-id -> rule, carrying a :kind-rule/seq stamp for stable ordering
  (atom (into {}
              (map-indexed (fn [i r] [(:kind-rule/id r) (assoc r :kind-rule/seq i)]))
              built-in-rules)))

;; The kind chain is a HIDDEN INPUT to every outline, exactly as the macro
;; vocabulary is: parse.forms memoizes on source content alone, so a rule
;; change has to drop the memo. Watched rather than invalidated per call site,
;; so register-rule!, unregister-rule!, reset-rules! and anything added later
;; are covered by construction.
(add-watch registry ::invalidate-outline-cache
           (fn [_ _ old new]
             (when (not= old new)
               (ocache/clear!))))

(defn rules
  "The EFFECTIVE chain, resolved at call time. Read this rather than
   `built-in-rules`, which is the frozen baseline and cannot see a
   registration."
  []
  (chain @registry))

(defn register-rule!
  "Add or REPLACE the rule with this id. Returns the rule.

   Replacing by id rather than appending is deliberate: a consumer reloading
   its namespace must not stack duplicate rules, and re-registering an
   identical rule has to be a no-op.

   Registering `:literal` replaces the catch-all, which is how a consumer
   narrows the fallback. Doing so without supplying another total rule makes
   `classify` throw rather than answer a wrong family."
  [rule]
  (assert-rule rule)
  (swap! registry
         (fn [reg]
           (assoc reg (:kind-rule/id rule)
                  (assoc rule :kind-rule/seq
                         (or (get-in reg [(:kind-rule/id rule) :kind-rule/seq])
                             (inc (reduce max -1 (keep :kind-rule/seq (vals reg)))))))))
  rule)

(defn unregister-rule!
  "Remove the rule with this id. Returns it, or nil. Removing a BUILT-IN rule
   is allowed and is how a consumer suppresses a family; the baseline is
   restored by `reset-rules!`."
  [id]
  (let [former (get @registry id)]
    (swap! registry dissoc id)
    former))

(defn reset-rules!
  "Restore the built-in chain, discarding every registration. For tests."
  []
  (reset! registry
          (into {}
                (map-indexed (fn [i r] [(:kind-rule/id r) (assoc r :kind-rule/seq i)]))
                built-in-rules))
  nil)

(defrecord RuleChainClassifier [chain]
  IKindClassifier
  (-classify [_ node]
    (or (classify-with chain node)
        (throw (ex-info "No kind rule claimed the node, and no fallback remains"
                        {:type :parse-kind/unclassified
                         :tag  (tag-of node)})))))

(defn rule-chain-classifier
  "A classifier over an EXPLICIT chain, so a caller can classify with no global
   state. Zero-arity snapshots the effective chain at call time."
  ([] (->RuleChainClassifier (rules)))
  ([chain] (->RuleChainClassifier chain)))

(defn classify
  "The rule id claiming `node`, using the effective chain. Total: throws rather
   than answering nil, because a node with no family would silently become
   whatever the caller's `defmethod :default` happened to be."
  [node]
  (-classify (rule-chain-classifier) node))

(malli.core/=> chain [:=> [:cat pkx/RuleRegistry] pkx/KindRules])

(malli.core/=> classify-with
               [:=> [:cat pkx/KindRules pkx/Node] [:maybe pkx/RuleId]])

(malli.core/=> rules [:=> [:cat] pkx/KindRules])

(malli.core/=> register-rule! [:=> [:cat pkx/KindRule] pkx/KindRule])

(malli.core/=> unregister-rule! [:=> [:cat pkx/RuleId] [:maybe pkx/KindRule]])

(malli.core/=> classify [:=> [:cat pkx/Node] pkx/RuleId])

;; `reset-rules!` returns the restored registry; it exists for tests, and its
;; contract says so rather than leaving a bare :any.
(malli.core/=> reset-rules! [:=> [:cat] pkx/RuleRegistry])

(malli.core/=> rule-chain-classifier
               [:function
                [:=> [:cat] pkx/Classifier]
                [:=> [:cat pkx/KindRules] pkx/Classifier]])

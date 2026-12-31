;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.complexity
  "Form-level complexity metrics over rewrite-clj forms — nesting depth,
   let/cond counts, and the aggregate form-complexity map.

   Pure. One DFS over the node tree computes every metric; the public
   arities are projections of that single walk. Split out of parse.forms
   (cx-139 hygiene): the metrics cluster is self-contained and shares no
   state with outline / extraction / search / diff."
  (:require [hive-shape.schema.zip :as zs]
            [rewrite-clj.zip :as z]
            [rewrite-clj.node :as n]
            [clojure.string :as str]
            [malli.core]))

(def ^:private container-tags
  "Node tags that open a nesting level."
  #{:list :vector :map :set :fn})

;; -----------------------------------------------------------------------------
;; L1 contract: the head vocabulary, as DATA.
;;
;; Both sets are CLOSED (they name core Clojure special forms and macros, and
;; grow only by editing this namespace), so they are tables rather than an
;; open registry. Keeping the arity adjustment in the table is what stops
;; `condp` from living as a branch inside the traversal.
;; -----------------------------------------------------------------------------

(def ^:private binding-heads
  "Heads whose next sibling is a binding vector; the pair count is the metric."
  #{'let 'letfn 'loop 'when-let 'if-let 'when-some 'if-some})

(def ^:private branch-heads
  "Heads whose trailing siblings are test/expr pairs, mapped to the number of
   leading siblings that are NOT part of a pair (`condp` carries a predicate
   and an expression before its branches)."
  {'cond    0
   'condp   2
   'case    0
   'cond->  0
   'cond->> 0})

(defn- code-children
  "Children of `node` with whitespace and comments removed, matching the
   nodes rewrite-clj zipper movement would visit. [] for a leaf."
  [node]
  (if (n/inner? node)
    (filterv (complement n/whitespace-or-comment?) (n/children node))
    []))

(defn- token-symbol
  "The symbol a :token node carries, or nil for any other node."
  [node]
  (when (= :token (n/tag node))
    (let [v (:value node)]
      (when (symbol? v) v))))

;; -----------------------------------------------------------------------------
;; L2 policy: what one head contributes. Pure, total, sibling-local.
;; -----------------------------------------------------------------------------

(defn- binding-pairs
  "Binding pairs contributed by a `binding-heads` symbol at index `i` of the
   sibling vector `kids`. 0 unless the next sibling is a vector."
  [kids i nk]
  (let [b (when (< (inc i) nk) (nth kids (inc i)))]
    (if (and b (= :vector (n/tag b)))
      (quot (count (code-children b)) 2)
      0)))

(defn- branch-pairs
  "Branch pairs contributed by a `branch-heads` symbol at index `i` of the
   sibling vector `kids`: the trailing siblings, less the head's declared
   non-pair prefix, taken two at a time."
  [prefix i nk]
  (quot (max 0 (- nk (inc i) prefix)) 2))

(defn metrics
  "Every complexity metric for the form at `zloc`, in ONE depth-first walk
   over the node tree.

   Input:  zloc — zipper positioned at a form (nil tolerated)
   Output: {:nesting-depth int :let-bindings int :cond-branches int
            :total-nodes int :interop-calls int}

   Counts descendants of the form, excluding the form node itself and every
   whitespace/comment node, which is the set a `z/next` traversal visits."
  [zloc]
  (if (nil? zloc)
    {:nesting-depth 0 :let-bindings 0 :cond-branches 0
     :total-nodes 0 :interop-calls 0}
    (let [root    (z/node zloc)
          total   (volatile! 0)
          interop (volatile! 0)
          lets    (volatile! 0)
          conds   (volatile! 0)
          max-d   (volatile! 0)
          prev-d  (volatile! 0)]
      (letfn [(visit! [kids anc-cont]
                (let [nk (count kids)]
                  (dotimes [i nk]
                    (let [kid   (nth kids i)
                          tag   (n/tag kid)
                          cont? (boolean (container-tags tag))
                          ;; A container takes its depth from the previously
                          ;; visited node; a leaf reads its container ancestry.
                          d     (if cont? (inc @prev-d) anc-cont)]
                      (vswap! total inc)
                      (vreset! prev-d d)
                      (when (> d @max-d) (vreset! max-d d))
                      (when-let [s (token-symbol kid)]
                        (when (str/starts-with? (str s) ".")
                          (vswap! interop inc))
                        (when (binding-heads s)
                          (vswap! lets + (binding-pairs kids i nk)))
                        (when-let [prefix (branch-heads s)]
                          (vswap! conds + (branch-pairs prefix i nk))))
                      (when (n/inner? kid)
                        (visit! (code-children kid)
                                (if cont? (inc anc-cont) anc-cont)))))))]
        (visit! (code-children root)
                (if (container-tags (n/tag root)) 1 0))
        {:nesting-depth  @max-d
         :let-bindings   @lets
         :cond-branches  @conds
         :total-nodes    @total
         :interop-calls  @interop}))))

(defn nesting-depth
  "Compute maximum nesting depth of a form.
   Counts nested :list, :vector, :map, :set, :fn nodes.

   Input:  zloc — zipper positioned at a form
   Output: int (0 for atomic forms)"
  [zloc]
  (:nesting-depth (metrics zloc)))

(defn count-let-bindings
  "Count let/letfn/loop binding pairs within a form.

   Input:  zloc — zipper positioned at a form
   Output: int"
  [zloc]
  (:let-bindings (metrics zloc)))

(defn count-cond-branches
  "Count cond/condp/case/cond->/cond->> branches within a form.

   Input:  zloc — zipper positioned at a form
   Output: int"
  [zloc]
  (:cond-branches (metrics zloc)))

(defn form-complexity
  "Aggregate complexity metrics for a form.

   Input:  zloc — zipper positioned at a form
   Output: {:nesting-depth int
            :let-bindings int
            :cond-branches int
            :total-nodes int
            :interop-calls int}"
  [zloc]
  (metrics zloc))

(malli.core/=> form-complexity [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :map])

;; Complexity metrics are counts: never negative, never nil, and defined over
;; any location including one that contains none of the construct counted.
;; `metrics` is the single source those counts are read from, so its contract
;; names every key the projections above are allowed to ask for.
(malli.core/=> metrics
               [:=> [:cat [:maybe zs/Zloc]]
                [:map {:closed true}
                 [:nesting-depth  [:int {:min 0}]]
                 [:let-bindings   [:int {:min 0}]]
                 [:cond-branches  [:int {:min 0}]]
                 [:total-nodes    [:int {:min 0}]]
                 [:interop-calls  [:int {:min 0}]]]])
(malli.core/=> count-cond-branches [:=> [:cat [:maybe zs/Zloc]] :int])
(malli.core/=> count-let-bindings [:=> [:cat [:maybe zs/Zloc]] :int])
(malli.core/=> nesting-depth [:=> [:cat [:maybe zs/Zloc]] :int])

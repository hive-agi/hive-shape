;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.expand
  "Generator terms -> plain Clojure forms, by iterated rewriting to a fixpoint.

   Macro expansion, staged one level down. Clojure's expander rewrites the forms
   a compiler is about to consume; this rewrites the forms hive-shape is about
   to PRINT. Same three parts, deliberately named after their counterparts:

     table       head symbol -> (fn [& args] form')   cf. a macro var
     expand      rewrite the HEAD to a fixpoint       cf. macroexpand
     expand-all  walk the tree, outside-in            cf. macroexpand-all

   Two differences, each of which buys something:

   1. The table is an ARGUMENT, not `*ns*`. Expansion is a pure function of
      (table, form), so a generator algebra is a VALUE — composable with merge,
      diffable, testable, and shippable without a namespace to intern it into.
      Two algebras can disagree about `defport` in one process.
   2. Expansion is BOUNDED. `fuel` caps the rewrite chain, so a non-terminating
      algebra raises rather than hangs, and says which head kept firing.

   Staging. The pipeline this half completes is:

     algebra term --expand-all--> Clojure form --render-form--> source text

   Stage 1 is here, stage 2 is hive-shape.kernel.emit. Neither stage evaluates
   anything, so the whole compiler runs wherever data does.

   Portability contract, same three rules as hive-shape.kernel.balance:
   no :require, no host interop, no clojure.string. That is why the composition
   of the two stages lives one level up, in hive-shape.emit.generate, rather
   than here: this namespace may not require its sibling.

   Laws (gated in hive-shape.kernel.expand-law-test):
   - fixpoint     no head of (expand table f) is in table
   - agreement    (expand table f) = (peek (expansion table f))
   - identity     an empty table is the identity on every form
   - conservation expand-all preserves collection type and map keys
   - barrier      nothing under (quote ...) is rewritten")

(def default-fuel
  "Rewrite steps a single head may take before expansion is declared divergent.
   Generator chains are short — a term that has not settled in this many steps
   is looping, not deep."
  128)

;; =============================================================================
;; One step
;; =============================================================================

(defn- head
  "The operator position of `form`, or nil when `form` is not a non-empty list.
   Vectors and maps are DATA in an emitted form, never applications."
  [form]
  (when (and (seq? form) (seq form))
    (first form)))

(defn expander
  "The expander `table` holds for `form`, or nil.

   Only a symbol head dispatches. A form whose head is itself a list — the
   result of a generator that produced a callable position — is left alone,
   exactly as Clojure leaves ((f) x) alone."
  [table form]
  (let [h (head form)]
    (when (symbol? h)
      (get table h))))

(defn expands?
  "True iff `form` is an application of an expander in `table`."
  [table form]
  (some? (expander table form)))

(defn expand-1
  "One rewrite step. Returns [expanded? form] — the flag, not a sentinel value,
   because an expander is allowed to return its own input unchanged and that is
   a fixpoint, not a non-event."
  [table form]
  (if-let [f (expander table form)]
    [true (apply f (rest form))]
    [false form]))

;; =============================================================================
;; To a fixpoint
;; =============================================================================

(defn- diverged!
  [form steps]
  (throw (ex-info "expansion did not terminate"
                  {:reason ::diverged
                   :head   (head form)
                   :steps  steps
                   :form   form})))

(defn expand
  "Rewrite the HEAD of `form` until no expander in `table` applies.

   Does not descend: the arguments are returned as the last expander left them,
   which is what makes this the primitive `expand-all` walks with. Raises
   ::diverged when the chain outruns `fuel`."
  ([table form] (expand table form default-fuel))
  ([table form fuel]
   (loop [cur form n fuel]
     (let [[did? nxt] (expand-1 table cur)]
       (cond
         (not did?)  cur
         (zero? n)   (diverged! cur (- fuel n))
         :else       (recur nxt (dec n)))))))

(defn expansion
  "The whole head-expansion chain as a vector, `form` first and the fixpoint
   last. The counterpart of stepping macroexpand-1 at a REPL: it is what makes
   a generated form auditable, since the reader of the output never sees the
   term it came from."
  ([table form] (expansion table form default-fuel))
  ([table form fuel]
   (loop [acc [form] cur form n fuel]
     (let [[did? nxt] (expand-1 table cur)]
       (cond
         (not did?)  acc
         (zero? n)   (diverged! cur (- fuel n))
         :else       (recur (conj acc nxt) nxt (dec n)))))))

;; =============================================================================
;; The whole tree
;; =============================================================================

(defn- quoted?
  [form]
  (and (seq? form) (= 'quote (head form))))

(defn expand-all
  "Expand every application in `form`, outside-in.

   Outside-in, not bottom-up, for the same reason Clojure's expander is: an
   expander decides what its arguments MEAN, so rewriting them first would
   expand terms the outer expander was going to discard or re-interpret.

   Three things are left alone:
   - anything under (quote ...), which is data the generator chose to emit
   - records, which are ICodeAtom leaves owning their own source text
   - collection type and map key ORDER, which the renderer treats as authored"
  ([table form] (expand-all table form default-fuel))
  ([table form fuel]
   (let [form (expand table form fuel)
         down (fn [x] (expand-all table x fuel))]
     (cond
       (quoted? form)  form
       (record? form)  form
       (seq? form)     (apply list (map down form))
       (vector? form)  (mapv down form)
       (set? form)     (into #{} (map down) form)
       (map? form)     (into (empty form)
                             (map (fn [[k v]] [(down k) (down v)]))
                             form)
       :else           form))))

;; =============================================================================
;; Algebras as values
;; =============================================================================

(defn heads
  "The head symbols `table` rewrites. The renderer needs these to lay an
   emitted macro out as a macro rather than as a call — see the :emitted? flag
   on hive-shape.kernel.emit/layout-rules."
  [table]
  (set (keys table)))

(defn compose
  "One algebra from many, later tables winning a contested head.

   Plain merge, exposed under a name because the ORDER is the semantics: this
   is how a project overrides a house generator for one head without forking
   the table it came from."
  [& tables]
  (apply merge tables))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.emit
  "Forms-as-data -> INDENTED Clojure source, in one pass, on any runtime.

   The renderer threads the ACTUAL output column through the walk, so it places
   both the line breaks and the indentation itself. Nothing re-parses the text
   afterwards.

   Portability contract, same three rules as hive-shape.kernel.balance:
   no :require, no host interop, no clojure.string. Measured green on
   ClojureWasm v1.12.0.

   Laws (both gated in hive-shape.kernel.emit-law-test):
   - round-trip  (read-string (render-form form)) = form, for ICodeAtom-free data
   - fixpoint    (cljfmt/reformat-string (render-form form)) = (render-form form)

   The fixpoint law is what licenses emitting without cljfmt: cljfmt is the
   ORACLE the kernel is checked against, never a dependency it calls.

   Leaf nodes escape through ICodeAtom.")

(def default-width
  "Column budget the break decisions respect. Exact, not an estimate: the walk
   knows the real column, so a form that is placed is a form that fits."
  80)

(def ^:dynamic *width* default-width)

;; =============================================================================
;; Leaf escape
;; =============================================================================

(defprotocol ICodeAtom
  "Leaf node that owns its emitted source text."
  (atom-source [this]))

(defrecord Raw [source]
  ICodeAtom
  (atom-source [_] source))

(defrecord AutoKw [kw-name]
  ICodeAtom
  (atom-source [_] (str "::" kw-name)))

(defn raw
  "Verbatim pre-formatted source splice owned by the caller."
  [source]
  (->Raw source))

(defn auto-kw
  "Auto-resolved keyword literal (::name) resolving in the EMITTED ns."
  [kw-name]
  (->AutoKw (name kw-name)))

;; =============================================================================
;; Layout table — ONE definition, two projections
;; =============================================================================

(def layout-rules
  "head symbol -> layout for that head. ONE row drives BOTH the line break and
   the indentation, so the two can no longer disagree:

     :head-args   n args that stay on the head line when the form breaks
     :force?      break even when the form would fit on one line
     :pair-opts?  keep trailing keyword/value option pairs on a shared line
     :binding-vec? render the head-arg vector as name/value pairs
     :indent      [:block n] — body at col+2 when exactly n args are on the
                  head line, else aligned under the first arg
                  [:inner]   — body at col+2 unconditionally
     :inner-children? cljfmt's [:inner 1]: every list one level down (a method
                  form such as `(tick [_] body)`) indents its own body two
                  columns, whatever that method's name is

   `:indent` values are cljfmt's, measured from `cljfmt.core/default-indents`
   on 2026-08-29 rather than transcribed, so the fixpoint law holds by
   construction. Every `[:block n]` row carries `:head-args n` — that equality
   is what makes block indent apply, and `block-rule-matches-head-args` pins it.

   Open table: assoc to extend. A head that is absent uses the head-arg
   heuristic and aligns under its first argument."
  {'defn        {:head-args 1 :force? true :indent [:inner]}
   'defn-       {:head-args 1 :force? true :indent [:inner]}
   'def         {:head-args 1 :indent [:inner]}
   'defmulti    {:head-args 1 :force? true :pair-opts? true :indent [:inner]}
   'defmethod   {:head-args 2 :force? true :indent [:inner]}
   'deftest     {:head-args 1 :force? true :indent [:inner]}
   'defrecord   {:head-args 2 :force? true :indent [:block 2] :inner-children? true}
   'defprotocol {:head-args 1 :force? true :indent [:block 1] :inner-children? true}
   'reify       {:head-args 1 :force? true :indent [:inner] :inner-children? true}
   ;; The rest of cljfmt's [:inner 1] family the formulas can emit: deftype
   ;; mirrors defrecord, extend-type / extend-protocol mirror defprotocol.
   'deftype         {:head-args 2 :force? true :indent [:block 2] :inner-children? true}
   'extend-type     {:head-args 1 :force? true :indent [:block 1] :inner-children? true}
   'extend-protocol {:head-args 1 :force? true :indent [:block 1] :inner-children? true}
   'testing     {:head-args 1 :indent [:block 1]}
   'let         {:head-args 1 :binding-vec? true :indent [:block 1]}
   'binding     {:head-args 1 :binding-vec? true :indent [:block 1]}
   'doseq       {:head-args 1 :binding-vec? true :indent [:block 1]}
   'loop        {:head-args 1 :binding-vec? true :indent [:block 1]}
   'fn          {:head-args 1 :indent [:inner]}
   'when        {:head-args 1 :indent [:block 1]}
   'if          {:head-args 1 :indent [:block 1]}
   'try         {:head-args 0 :indent [:block 0]}
   'catch       {:head-args 2 :indent [:block 2]}
   'do          {:head-args 0 :indent [:block 0]}
   ;; :emitted? marks a head cljfmt ships no default for — hive-shape's own
   ;; emitted macros. hive-shape.emit.render projects exactly these rows back out
   ;; as `emitted-macros`, so that table is derived from this one rather than
   ;; being a second place a new emitted head must be registered.
   'defspec                     {:head-args 2 :force? true :emitted? true :indent [:block 2]}
   'prop/for-all                {:head-args 1 :force? true :emitted? true :binding-vec? true :indent [:block 1]}
   'hst/deftrifecta-from-schema {:head-args 1 :force? true :emitted? true :indent [:block 1]}
   'hmut/deftest-mutations      {:head-args 1 :force? true :emitted? true :indent [:block 1]}})

(def ^:private regex-indent-prefixes
  "cljfmt keys its `^def(?!ault)(?!late)(?!er)` and `^with-` rules by REGEX, and
   both map to [[:inner 0]]. Spelled as prefix + exclusion data so the kernel
   needs no regex engine — a host object the portability contract forbids."
  [{:prefix "def" :not-prefixes ["default" "delate" "defer"] :indent [:inner]}
   {:prefix "with-" :not-prefixes [] :indent [:inner]}])

(defn- starts-with?
  "True when string `s` begins with `p`. Local so the kernel needs no
   clojure.string."
  [s p]
  (let [n (count p)]
    (and (>= (count s) n)
         (loop [i 0]
           (cond (>= i n) true
                 (not= (nth s i) (nth p i)) false
                 :else (recur (inc i)))))))

(defn- regex-indent
  "The [:inner] rule cljfmt's regex keys would give `head-name`, or nil."
  [head-name]
  (some (fn [{:keys [prefix not-prefixes indent]}]
          (when (and (starts-with? head-name prefix)
                     (not (some #(starts-with? head-name %) not-prefixes)))
            indent))
        regex-indent-prefixes))

(defn layout-for
  "Layout row for `head`, with the regex-derived indent folded in when the
   explicit table has no row. Returns nil for a non-symbol head."
  [head]
  (when (symbol? head)
    (or (get layout-rules head)
        (when-let [ind (regex-indent (name head))]
          {:head-args 1 :indent ind}))))

;; =============================================================================
;; Pure string helpers (no clojure.string)
;; =============================================================================

(defn- join [sep coll]
  (apply str (interpose sep coll)))

(defn- spaces [n]
  (apply str (repeat n \space)))

(defn- multiline? [s]
  (boolean (some #(= \newline %) s)))

(defn- end-col
  "Column the text `s` ends at, given it began at `col`. A break resets the
   origin, so once `s` is multi-line only its LAST line counts."
  [col s]
  (loop [i 0, c col]
    (if (>= i (count s))
      c
      (recur (inc i) (if (= \newline (nth s i)) 0 (inc c))))))

(defn- split-lines*
  "Lines of `s`, splitting on \\newline. Local so the kernel needs no
   clojure.string; unlike str/split-lines it keeps a trailing empty line, which
   matters because a spliced block may legitimately end in a break."
  [s]
  (loop [i 0, start 0, out []]
    (cond
      (>= i (count s)) (conj out (subs s start i))
      (= \newline (nth s i)) (recur (inc i) (inc i) (conj out (subs s start i)))
      :else (recur (inc i) start out))))

(defn- shift-continuations
  "Re-indent every line after the first by `col`.

   An ICodeAtom carries source the CALLER formatted, indented relative to column
   zero. Splicing it at a deeper column has to move it, or its continuation lines
   land left of the form containing them. The old pipeline got this for free
   because cljfmt reindented the finished text; placing indentation ourselves
   means doing it here."
  [s col]
  (if (or (zero? col) (not (multiline? s)))
    s
    (let [[head & tail] (split-lines* s)
          pad (spaces col)]
      (apply str head (mapcat (fn [line] ["\n" pad line]) tail)))))

;; =============================================================================
;; Flat rendering
;; =============================================================================

(def ^:private reader-macros
  "head symbol -> the reader macro that prints it back."
  {'quote "'"
   'clojure.core/deref "@"
   'var "#'"})

(defn- reader-macro-form
  "[prefix operand] when `node` is a 1-arg call the reader prints as a macro."
  [node]
  (when (and (seq? node) (= 2 (count node)))
    (when-let [prefix (get reader-macros (first node))]
      [prefix (second node)])))

(defn- atom-node? [node]
  (or (symbol? node) (keyword? node) (number? node) (boolean? node)
      (nil? node) (string? node)))

(declare inline)

(defn set-order
  "Set members in a runtime-independent order: ascending by their own rendered
   text. A set literal carries no author order to preserve, but hash iteration
   order DOES differ between the JVM and cljw — so without this the same form
   emits different bytes on different hosts and the kernel is not a
   substitutable emitter. Sorting is semantics-free here: reading the result
   back yields the same set either way.

   Maps are deliberately NOT reordered: up to 8 entries Clojure keeps a literal's
   insertion order, and that order is the author's. A map literal with more than
   8 entries is a hash-map and IS host-ordered — the one shape whose emitted
   bytes this kernel does not promise to be runtime-independent."
  [s]
  (sort-by inline s))

(declare inline*)

(def ^:dynamic *inline-memo*
  "Per-render cache of `inline` results, or nil when none is installed.

   `render-node` asks every node for its flat source before deciding whether to
   break it, and a node's flat source already contains every descendant's. So
   without a cache each subtree is re-flattened once per ancestor, and the cost
   of a form grows with the product of its size and its depth. The public
   entry points install a volatile for the duration of one render; `inline`
   called outside one still works, uncached."
  nil)

(defn inline
  "Single-line source for `node`, ignoring width.

   Memoized through `*inline-memo*` when one is installed. `inline` is a pure
   function of the node's value, so the cache is transparent: it changes what
   the emitter costs, never what it emits."
  [node]
  (if-let [memo *inline-memo*]
    (let [cached (get @memo node ::miss)]
      (if (identical? ::miss cached)
        (let [v (inline* node)]
          (vswap! memo assoc node v)
          v)
        cached))
    (inline* node)))

(defn- inline*
  "`inline` without the cache. Recurses through `inline`, so descendants are
   cached too."
  [node]
  (if-let [[prefix operand] (reader-macro-form node)]
    (str prefix (inline operand))
    (cond
      (satisfies? ICodeAtom node) (atom-source node)
      (string? node) (pr-str node)
      (vector? node) (str "[" (join " " (map inline node)) "]")
      (set? node) (str "#{" (join " " (map inline (set-order node))) "}")
      (map? node) (str "{" (join " " (mapcat (fn [[k v]] [(inline k) (inline v)])
                                             node)) "}")
      (seq? node) (str "(" (join " " (map inline node)) ")")
      :else (pr-str node))))

(defn- fits?
  "Exact: the text placed at `col` ends within the budget and holds no break."
  [s col]
  (and (not (multiline? s))
       (<= (+ col (count s)) *width*)))

;; =============================================================================
;; Broken rendering — every fn returns text whose FIRST line carries no leading
;; indent (the caller has already placed it) and whose later lines carry their
;; own absolute indentation.
;; =============================================================================

(declare render-node)

(defn- render-seq-at
  "Render `items` one per line, each starting at `col`."
  [items col]
  (join (str "\n" (spaces col)) (map #(render-node % col) items)))

(defn- render-pairs
  "Group `items` into option-pair lines: a keyword followed by a value shares a
   line, anything else takes its own. Each line starts at `col`."
  [items col]
  (loop [xs (seq items) out []]
    (if-not xs
      (join (str "\n" (spaces col)) out)
      (let [[a b & _] xs]
        (if (and (keyword? a) b)
          (let [ks (inline a)]
            (recur (nnext xs)
                   (conj out (str ks " " (render-node b (+ col (count ks) 1))))))
          (recur (next xs) (conj out (render-node a col))))))))

(defn- render-map-broken
  "Map with one entry per line, entries aligned one column inside the brace."
  [m col]
  (let [ecol (inc col)]
    (str "{"
         (join (str "\n" (spaces ecol))
               (map (fn [[k v]]
                      (let [ks (inline k)
                            vs (render-node v (+ ecol (count ks) 1))]
                        (str ks " " vs)))
                    m))
         "}")))

(defn- render-binding-vec
  "Binding vector with each name/value pair sharing a line, pairs aligned one
   column inside the bracket."
  [v col]
  (let [ecol (inc col)]
    (str "["
         (join (str "\n" (spaces ecol))
               (map (fn [pair]
                      (let [[k val] pair]
                        (if (= 2 (count pair))
                          (let [ks (inline k)]
                            (str ks " " (render-node val (+ ecol (count ks) 1))))
                          (render-node k ecol))))
                    (partition-all 2 v)))
         "]")))

(defn- head-arg-count
  "How many args stay on the head line: the rule's count, else the heuristic —
   a leading vector or scalar rides along, anything else starts the body."
  [rule args col]
  (let [head-arg (first args)]
    (cond
      rule (:head-args rule)
      (and (seq args) (vector? head-arg) (fits? (inline head-arg) col)) 1
      (and (seq args) (atom-node? head-arg)) 1
      :else 0)))

(defn- body-col
  "Column the continuation lines start at. [:inner] indents two unconditionally;
   [:block n] indents two only when exactly n args sit on the head line.

   Otherwise the body takes cljfmt's list indent, which does NOT depend on the
   head's type: it aligns under the first argument when one is on the head line,
   and indents a single column when the head line holds only the head.

   `inner-child?` is true when this list is a direct child of a head whose row
   carries :inner-children? (defrecord, defprotocol, reify). That is cljfmt's
   [:inner 1] rule: a method form such as `(tick [_] body)` indents its body two
   columns like a defn, whatever its own head is."
  ([rule col head-str n] (body-col rule col head-str n false))
  ([rule col head-str n inner-child?]
   (let [[kind bn] (:indent rule)]
     (cond
       inner-child? (+ col 2)
       (= kind :inner) (+ col 2)
       (and (= kind :block) (= bn n)) (+ col 2)
       (pos? n) (+ col 1 (count head-str) 1)
       :else (+ col 1)))))

(defn- render-broken-call
  "Call form broken across lines, starting at `col`.

   `inner-child?` says this list is a direct child of a head whose layout row
   carries :inner-children? (see `body-col`). The parent's own row decides
   it for each body item it renders."
  ([node col] (render-broken-call node col false))
  ([node col inner-child?]
   (let [head     (first node)
         head-str (inline head)
         rule     (layout-for head)
         args     (rest node)
         arg-col  (+ col 1 (count head-str) 1)
         n        (head-arg-count rule args arg-col)
         taken    (take n args)
         rest-args (drop n args)
         ;; head-line args are laid left to right; each begins where the text so
         ;; far ends, so a broken one indents against its own true column.
         head-line (loop [acc (str "(" head-str) xs (seq taken)]
                     (if-not xs
                       acc
                       (let [at (inc (end-col col acc))
                             x  (first xs)
                             s  (if (and (:binding-vec? rule) (vector? x))
                                  (render-binding-vec x at)
                                  (render-node x at))]
                         (recur (str acc " " s) (next xs)))))
         bcol (body-col rule col head-str n inner-child?)
         body (cond
                (:pair-opts? rule)
                (render-pairs rest-args bcol)

                (:inner-children? rule)
                (join (str "\n" (spaces bcol))
                      (map #(render-node % bcol true) rest-args))

                :else
                (render-seq-at rest-args bcol))]
     (if (seq rest-args)
       (str head-line "\n" (spaces bcol) body ")")
       (str head-line ")")))))

(defn- render-node
  "Render `node` starting at column `col`. `inner-child?` is forwarded to
   `render-broken-call` for a list in a method position (see `body-col`)."
  ([node col] (render-node node col false))
  ([node col inner-child?]
   (let [flat (inline node)
         forced? (and (seq? node) (:force? (layout-for (first node))))
         ;; An empty collection has nothing to break. Without this it overflows a
         ;; deep column, reaches render-broken-call, and `(first '())` renders the
         ;; nil head — turning () into (nil) and breaking the round-trip law.
         atomic? (and (coll? node) (empty? node))]
     (if (and (not forced?) (or atomic? (fits? flat col)))
       flat
       (if-let [[prefix operand] (reader-macro-form node)]
         (str prefix (render-node operand (+ col (count prefix))))
         (cond
           (satisfies? ICodeAtom node) (shift-continuations (atom-source node) col)
           (vector? node) (str "[" (render-seq-at node (inc col)) "]")
           (set? node) (str "#{" (render-seq-at (set-order node) (+ col 2)) "}")
           (map? node) (render-map-broken node col)
           (seq? node) (render-broken-call node col inner-child?)
           :else flat))))))

;; =============================================================================
;; Public entry points
;; =============================================================================

(defn render-form
  "Render one top-level form of data to indented emitted source."
  [form]
  (binding [*inline-memo* (volatile! {})]
    (render-node form 0)))

(defn render-forms
  "Render top-level data forms joined by blank lines."
  [forms]
  (binding [*inline-memo* (volatile! {})]
    (join "\n\n" (mapv #(render-node % 0) forms))))

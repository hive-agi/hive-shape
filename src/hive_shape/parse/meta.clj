;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.meta
  "Per-form metadata extractors + ns-clause parsers.

   Operates on rewrite-clj zippers positioned at (a) a def-like form's
   first-symbol child (for arity / docstring / name extraction) or (b)
   the children of a (ns ...) form (for :require / :import parsing).

   Pure — no IO, no cross-namespace cycles. Consumed by
   hive-shape.parse.forms (outline + ns-declaration + diff)."
  (:require [rewrite-clj.zip :as z]
            [clojure.string :as str]
            [hive-shape.parse.zip :as pzip]
            [hive-shape.parse.tokens :as tokens]
            [malli.core]
            [hive-shape.schema.parse-meta :as meta-schema]))

(defn- vector-arity
  "Project an argument-vector zloc and its owning syntax line to arity data."
  [args-loc owner-loc]
  {:args (->> (z/down args-loc)
              (iterate z/right)
              (take-while some?)
              (mapv z/string))
   :line (:line (pzip/zloc->position owner-loc))})

(defn- multi-arities
  "Project consecutive list-shaped arity clauses beginning at loc."
  [loc]
  (->> (pzip/zloc-siblings loc)
       (filter #(= :list (z/tag %)))
       (keep (fn [arity-loc]
               (let [args-loc (z/down arity-loc)]
                 (when (= :vector (some-> args-loc z/tag))
                   (vector-arity args-loc arity-loc)))))
       vec))

(def ^:private signature-prefix-tags
  "Syntax nodes allowed between a callable name and its arity clauses."
  #{:map :token :multi-line})

(defn extract-arities-from
  "Extract callable arities beginning at the first signature-tail node.

   The caller chooses where the signature begins: after a defn's declared name,
   or directly after a defprotocol method name."
  [loc]
  (loop [candidate loc]
    (cond
      (nil? candidate)
      []

      (= :vector (z/tag candidate))
      [(vector-arity candidate candidate)]

      (= :list (z/tag candidate))
      (multi-arities candidate)

      (signature-prefix-tags (z/tag candidate))
      (recur (z/right candidate))

      :else
      [])))

;; =============================================================================
;; defn arities / docstring / name
;; =============================================================================

(defn extract-arities
  "Extract arities from a defn-like form whose head is followed by a name."
  [_form-zloc def-sym-zloc]
  (extract-arities-from
   (some-> def-sym-zloc z/right z/right)))

(defn extract-docstring-from
  "Return a docstring when the signature-tail node at loc is a string."
  [loc]
  (when loc
    (let [value (tokens/safe-sexpr loc)]
      (when (string? value)
        value))))

(defn extract-docstring
  "Extract a docstring from a def-like form whose head is followed by a name."
  [def-sym-zloc]
  (extract-docstring-from
   (some-> def-sym-zloc z/right z/right)))

(def ^:private meta-tags
  "rewrite-clj zipper tags that indicate a metadata-wrapped node.

   `:meta`  — the modern `^meta value` reader form. Covers keyword
              metadata (`^:private foo`), map metadata (`^{:doc \"x\"}
              foo`), type-hint metadata (`^String foo`), and stacked
              forms (`^:private ^:deprecated foo`).
   `:meta*` — the legacy `#^meta value` reader form (`#^String foo`,
              `#^{:tag String} foo`). Omitting this tag was the carto
              scan qn leak in an earlier bug report: a scanned
              `(defn #^String harvest-foo ...)` produced the literal
              `\"#^String harvest-foo\"` as the qn short-name instead of
              `\"harvest-foo\"`, poisoning every downstream KG edge keyed
              on that qn."
  #{:meta :meta*})

(defn unwrap-meta-name
  "If zloc is a metadata-tagged node (e.g. `^:private foo` or
   `#^String foo`), drill into it and return the string of the final
   (non-meta) child. Otherwise return z/string of zloc unchanged.

   Handles stacked metadata of either form (`^:private ^String foo`,
   `#^:private ^:deprecated foo`) by recursing on rightmost children
   until a non-meta token is reached.

   Rationale: `(defmulti ^:private apply-ns-op ...)` wraps the multimethod
   name in a meta node; z/string of that node returns the whole
   `^:private apply-ns-op` literal, which breaks name-equality lookups
   used by delete-form / extract-form-by-name / read-all-forms-by-name
   and leaks metadata into carto-scan qns used as KG node keys."
  [zloc]
  (when zloc
    (if (contains? meta-tags (z/tag zloc))
      ;; A :meta/:meta* node's children are [meta-val wrapped-value],
      ;; possibly stacked (e.g. `^:private ^String foo`). Take the
      ;; rightmost child and recurse if it's still a meta node.
      (let [inner (some-> zloc z/down z/rightmost)]
        (cond
          (nil? inner)                        (z/string zloc)
          (contains? meta-tags (z/tag inner)) (recur inner)
          :else                               (z/string inner)))
      (z/string zloc))))

(defn private-name?
  "True when a def-like form's NAME node carries `:private` metadata —
   `^:private foo`, `^{:private true} foo`, stacked (`^:private ^String foo`),
   or legacy `#^:private foo` (kanban 20260628124908 smell #1).

   `name-loc` is the zloc immediately right of the def symbol. rewrite-clj's
   sexpr applies reader metadata to the produced symbol, so a plain meta
   read suffices; unreadable forms are treated as public."
  [name-loc]
  (boolean
   (when name-loc
     (let [s (tokens/safe-sexpr name-loc)]
       (and (symbol? s) (:private (meta s)))))))

(defn symbol-name-loc?
  "True when `name-loc` holds a plain (simple, non-namespaced) symbol,
   including metadata-wrapped shapes (`^:private foo`, `#^String foo`)
   that `unwrap-meta-name` reduces to a bare name. Keywords, literals,
   and collections do not qualify."
  [name-loc]
  (boolean
   (when name-loc
     (simple-symbol? (tokens/safe-sexpr name-loc)))))

(defn extract-keyword-form-name
  "Extract a name from a keyword-registered call form — e.g.
   `(re-frame/reg-event-db ::open-modal ...)`, `(s/def ::parcela ...)`,
   `(rf/reg-sub :app/loading? ...)`.

   `head-zloc` is the form's first child (the call symbol). When the
   second child is a keyword token, returns its name part as a string
   (\"open-modal\"); otherwise nil.

   Reads the raw token string rather than z/sexpr so auto-resolved
   keywords (`::foo`, `::alias/foo`) need no namespace resolution."
  [head-zloc]
  (let [name-loc (z/right head-zloc)
        s        (when (and name-loc (= :token (z/tag name-loc)))
                   (z/string name-loc))]
    (when (and s (str/starts-with? s ":"))
      (let [bare  (str/replace s #"^:+" "")
            slash (str/last-index-of bare "/")
            nm    (if slash (subs bare (inc slash)) bare)]
        (when-not (str/blank? nm) nm)))))

(defn extract-ns-form-name
  "Namespace named by an `(ns ...)` / `(in-ns ...)` form, as a string.

   `head-zloc` is the form's first child (the `ns` / `in-ns` symbol). The name
   sits in 2nd position, bare for `ns` and QUOTED for `in-ns`:

     (ns demo.subs ...)   -> \"demo.subs\"
     (in-ns 'demo.subs)   -> \"demo.subs\"   ; the quote is not part of the name

   Returns nil when 2nd position is neither — the form declares no namespace."
  [head-zloc]
  (when-let [name-loc (z/right head-zloc)]
    (let [s (tokens/safe-sexpr name-loc)]
      (cond
        (symbol? s)
        (str s)

        (and (seq? s) (= 'quote (first s)) (symbol? (second s)))
        (str (second s))))))

(defn extract-form-name
  "Extract name from a def-like form. Returns string or nil.

   Handles metadata-tagged names like `(defmulti ^:private foo ...)` or
   `(defn #^String foo ...)` by unwrapping the outer :meta/:meta* node so
   the returned name is the bare symbol string (e.g. \"foo\", not
   \"^:private foo\" or \"#^String foo\")."
  [def-sym-zloc form-type]
  (case form-type
    :defmethod
    ;; defmethod has dispatch-val between name and args
    (let [name-loc (z/right def-sym-zloc)]
      (unwrap-meta-name name-loc))

    ;; All other def forms: name is 2nd child
    (let [name-loc (z/right def-sym-zloc)]
      (unwrap-meta-name name-loc))))

(defn extract-dispatch-val
  "Extract a `defmethod`'s dispatch value as its raw source string — e.g.
   \":premium\", \":default\", \"[:a :b]\", \"::cmd/create\". Returns nil for
   non-defmethod forms or when no dispatch node follows the multifn name.

   The dispatch literal sits between the multifn name and the arg vector:
   `(defmethod calc :premium [_ a] ...)` → \":premium\". This is the node the
   comment in `extract-form-name` flags but discards; capturing it here is what
   makes per-dispatch defmethod addressing (`ns/calc::premium`) possible."
  [def-sym-zloc form-type]
  (when (= :defmethod form-type)
    (let [disp-loc (some-> def-sym-zloc z/right z/right)]
      (when disp-loc
        (let [s (str/trim (z/string disp-loc))]
          (when-not (str/blank? s) s))))))

;; =============================================================================
;; ns-form :require / :import clause parsers
;; =============================================================================

(defn parse-require-dep
  "Parse a single :require libspec zloc into a dep map.
   Returns nil when zloc is not a libspec (a bare symbol or a [ns & opts]
   vector). Prefix lists are not libspecs — see `expand-require-dep`.

   Input:  dep-zloc — zipper at a child inside (:require ...)
   Output: {:ns str :as str|nil :refer [str]|nil} or nil"
  [dep-zloc]
  (case (z/tag dep-zloc)
    :token
    (let [sym (tokens/safe-sexpr dep-zloc)]
      (when (symbol? sym)
        {:ns (str sym) :as nil :refer nil}))

    :vector
    (let [children  (mapv tokens/safe-sexpr (pzip/zloc-siblings (z/down dep-zloc)))
          ns-sym    (first children)
          as-idx    (.indexOf children :as)
          alias-idx (.indexOf children :as-alias)
          named-at  (if (pos? as-idx) as-idx alias-idx)
          refer-idx (.indexOf children :refer)
          refer-val (nth children (inc refer-idx) nil)]
      {:ns    (str ns-sym)
       :as    (when (pos? named-at)
                (str (nth children (inc named-at) nil)))
       :refer (when (and (pos? refer-idx) (vector? refer-val))
                (mapv str refer-val))})

    nil))

(defn- prefix-list-dep?
  "True when a (:require ...) dep is a prefix list rather than a libspec.
   A libspec is a symbol, or a vector whose second element is absent or a
   keyword; any other sequential dep is a prefix list."
  [dep-zloc]
  (case (z/tag dep-zloc)
    :list   true
    :vector (boolean (when-let [snd (some-> dep-zloc z/down z/right)]
                       (not (keyword? (tokens/safe-sexpr snd)))))
    false))

(defn expand-require-dep
  "Expand one (:require ...) dep zloc into dep maps, resolving prefix lists
   in either the (prefix a [b :as c]) or [prefix a [b :as c]] spelling,
   nested to any depth.

   Input:  dep-zloc — zipper at a child inside (:require ...)
   Output: [{:ns str :as str|nil :refer [str]|nil}] — [] when unrecognised"
  [dep-zloc]
  (if (prefix-list-dep? dep-zloc)
    (let [prefix (some-> dep-zloc z/down tokens/safe-sexpr)]
      (into []
            (comp (mapcat expand-require-dep)
                  (map #(update % :ns (fn [n] (str prefix "." n)))))
            (pzip/zloc-siblings (some-> dep-zloc z/down z/right))))
    (if-let [dep (parse-require-dep dep-zloc)] [dep] [])))

(defn parse-require-clause
  "Parse a (:require ...) list zloc into a vec of dep maps. Bare-symbol
   libspecs and prefix lists are expanded.

   Input:  req-zloc — zipper at (:require [a.b :as b] c.d (e [f :as f]))
   Output: [{:ns \"a.b\" :as \"b\" :refer nil} {:ns \"c.d\" :as nil :refer nil}
            {:ns \"e.f\" :as \"f\" :refer nil}]"
  [req-zloc]
  (into []
        (mapcat expand-require-dep)
        (pzip/zloc-siblings (z/right (z/down req-zloc)))))

(defn parse-import-clause
  "Parse a (:import ...) list zloc into a vec of import strings.

   Input:  imp-zloc — zipper at (:import java.util.Date ...)
   Output: [\"java.util.Date\" ...]"
  [imp-zloc]
  (->> (pzip/zloc-siblings (z/right (z/down imp-zloc)))
       (map z/string)
       vec))

(defn clause-of-type?
  "True if zloc is a list form whose first child sexprs to kw."
  [kw zloc]
  (and (= :list (z/tag zloc))
       (= kw (tokens/safe-sexpr (z/down zloc)))))

(defn find-ns-clauses
  "Walk sibling zlocs extracting :require and :import clauses.

   Input:  rest-locs — seq of zlocs (ns-form children after the name)
   Output: {:requires [{:ns :as :refer}] :imports [str]}"
  [rest-locs]
  {:requires (into [] (mapcat parse-require-clause)
                   (filter (partial clause-of-type? :require) rest-locs))
   :imports  (into [] (mapcat parse-import-clause)
                   (filter (partial clause-of-type? :import) rest-locs))})

(malli.core/=> clause-of-type? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> find-ns-clauses [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :map])

(malli.core/=> parse-require-dep [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :map :nil]])

(malli.core/=> private-name? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> symbol-name-loc? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> vector-arity [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :map])

(malli.core/=> unwrap-meta-name
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/FormName])

(malli.core/=> extract-arities-from
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/Arities])

(malli.core/=> extract-arities
               [:=> [:cat :any meta-schema/MaybeZloc] meta-schema/Arities])

(malli.core/=> extract-docstring-from
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/Docstring])

(malli.core/=> extract-docstring
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/Docstring])

(malli.core/=> extract-form-name
               [:=> [:cat meta-schema/MaybeZloc meta-schema/FormType] meta-schema/FormName])

(malli.core/=> extract-dispatch-val
               [:=> [:cat meta-schema/MaybeZloc meta-schema/FormType] meta-schema/DispatchVal])

(malli.core/=> extract-keyword-form-name
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/KeywordFormName])

(malli.core/=> extract-ns-form-name
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/FormName])

(malli.core/=> parse-require-clause
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/RequireDeps])

(malli.core/=> expand-require-dep
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/RequireDeps])

(malli.core/=> parse-import-clause
               [:=> [:cat meta-schema/MaybeZloc] meta-schema/ImportNames])

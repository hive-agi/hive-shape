;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.tokens
  "Token / symbol classification for top-level forms.

   Pure, no zipper traversal — just constant sets and pure
   classification functions used by the rest of the parse pipeline.

   Semipublic: siblings in hive-shape.parse.* require these; no
   external namespace should depend on them directly."
  (:require [hive-shape.schema.zip :as zs]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :refer [rescue]]
            [clojure.string :as str]
            [malli.core]))

(def cljel-def-forms
  "Elisp / ClojureElisp definition macros that name a top-level form in
   2nd position (like `def`/`defn`). Lets carto index cl-defun/defvar/…
   in .cljel sources. These heads do not occur in .clj/.cljs core, so
   membership is dialect-safe across the shared classifier."
  #{'cl-defun 'cl-defmacro 'cl-defsubst 'cl-defgeneric 'cl-defmethod
    'cl-defstruct 'defvar 'defvar-local 'defconst 'defcustom 'defface
    'defgroup 'defalias 'define-minor-mode 'define-derived-mode
    'define-globalized-minor-mode 'define-global-minor-mode})

(def def-forms
  "Set of symbols that define named top-level forms."
  (into #{'defn 'defn- 'def 'defonce 'defprotocol 'defrecord 'deftype
          'defmulti 'defmethod 'defmacro 'defmacro- 'deftest}
        cljel-def-forms))

(def descend-wrappers
  "Wrappers whose bodies may contain reload-safety-guarded def forms.
   When the file outline walker encounters one of these as a top-level
   form, it recurses into the body and surfaces any nested def-forms
   (e.g. `(when (compare-and-set! ...) (defprotocol ...))`).
   Without this, protocols/multimethods nested under a `when`/`do` guard
   are invisible to carto scan, leaving them off the KG."
  #{'when 'when-not 'when-let 'cond 'do 'comment})

(def defn-like
  "Forms that have arglists."
  #{'defn 'defn- 'defmacro 'defmacro-})

(defn def-form?
  "True when `sym` is a def-shaped head: a member of `def-forms`, or any
   SIMPLE (non-namespaced) `def`-prefixed symbol (defspec, custom def*
   macros). Head-only test — a hit outside `def-forms` does not by itself
   make the form a definition; callers that name forms must also check
   that the 2nd position names one (symbol or keyword). Namespaced heads
   (e.g. `s/def`) are excluded — they name by keyword."
  [sym]
  (boolean
   (or (def-forms sym)
       (and (simple-symbol? sym) (str/starts-with? (name sym) "def")))))

(defn classify-form-type
  "Classify a top-level list form by its first child symbol.
   Returns a keyword like :defn, :defprotocol, :ns, :comment, :other.

   Unknown SIMPLE (non-namespaced) `def`-prefixed heads (defspec,
   deftrifecta, custom def* macros) classify as the keyword of their own
   name so they stay outline-visible and qn-addressable rather than
   collapsing to :other. Head-only and therefore provisional for those
   open heads: the outline layer (forms/top-level-form-meta) demotes a
   def-prefixed head back to :other when its 2nd position names nothing
   (neither symbol nor keyword). Namespaced heads (e.g. `s/def`,
   `rf/reg-event-db`) are left :other so the keyword-form-name path can
   name them."
  [first-sym]
  (case first-sym
    defn         :defn
    defn-        :defn-
    def          :def
    defonce      :defonce
    defprotocol  :defprotocol
    defrecord    :defrecord
    deftype      :deftype
    defmulti     :defmulti
    defmethod    :defmethod
    defmacro     :defmacro
    defmacro-    :defmacro-
    deftest      :deftest
    ns           :ns
    in-ns        :ns
    comment      :comment
    (cond
      (not (symbol? first-sym))                    :other
      (cljel-def-forms first-sym)                  (keyword (name first-sym))
      (and (simple-symbol? first-sym)
           (str/starts-with? (name first-sym) "def")) (keyword (name first-sym))
      :else                                        :other)))

(defn safe-sexpr
  "Get sexpr from zloc, returning nil on failure."
  [zloc]
  (rescue nil
    (z/sexpr zloc)))

(malli.core/=> def-form? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

;; Total over ANY first-symbol, including nil: an unrecognised head is :other,
;; never an error, which is what lets the outline describe a file full of
;; macros it has never heard of.
(malli.core/=> classify-form-type [:=> [:cat :any] :keyword])
(malli.core/=> safe-sexpr [:=> [:cat [:maybe zs/Zloc]] :any])

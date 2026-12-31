;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.code
  "Non-qualifying quasiquote over emitted form data. `~x` and `~@xs` are honoured
   by the reader in any form, so `code` walks its own body: plain symbols stay
   UNQUALIFIED (clojure's ` cannot), ~x evaluates, ~@xs splices, and a ::kw
   written in the emitting ns becomes an auto-resolved keyword in the emitted ns."
  (:require [hive-shape.emit.render :as render]
            [malli.core]))

(defn- unquote-form? [x]
  (and (seq? x) (= 'clojure.core/unquote (first x))))

(defn- splice-form? [x]
  (and (seq? x) (= 'clojure.core/unquote-splicing (first x))))

(declare template)

(defn- template-items
  "Expansion for the ELEMENTS of a collection, honouring ~@ splices."
  [items]
  (let [groups (partition-by splice-form? items)]
    (if (and (= 1 (count groups)) (not (splice-form? (ffirst groups))))
      (list (cons 'list (map template items)))
      (map (fn [g]
             (if (splice-form? (first g))
               (if (= 1 (count g))
                 (second (first g))
                 (cons 'concat (map second g)))
               (cons 'list (map template g))))
           groups))))

(defn- self-kw?
  "True for a ::kw written in the EMITTING ns; the reader already qualified it."
  [x ns-str]
  (and (keyword? x) (= (namespace x) ns-str)))

(defn- template [form]
  (let [ns-str (str (ns-name *ns*))]
    (cond
      (unquote-form? form) (second form)
      (splice-form? form)
      (throw (ex-info "unquote-splicing outside a collection" {:form form}))
      (self-kw? form ns-str) `(render/auto-kw ~(name form))
      (seq? form) (let [parts (template-items form)]
                    (if (= 1 (count parts)) (first parts) (cons 'concat parts)))
      (vector? form) (list 'vec (cons 'concat (template-items form)))
      (set? form) (list 'set (cons 'concat (template-items form)))
      (map? form) (cons 'array-map
                        (mapcat (fn [[k v]] [(template k) (template v)]) form))
      (symbol? form) (list 'quote form)
      :else form)))

(defmacro code
  "Build emitted Clojure form DATA from a template.

   Plain symbols stay unqualified; `~x` splices an evaluated value; `~@xs`
   splices a sequence into the enclosing collection; `::x` becomes a keyword
   auto-resolved in the EMITTED namespace. Templates nest."
  [form]
  (template form))

(malli.core/=> self-kw? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] :boolean])

(malli.core/=> splice-form? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> unquote-form? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

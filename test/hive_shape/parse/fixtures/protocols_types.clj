;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.fixtures.protocols-types
  "READ-SIDE GOLDEN FIXTURE. Not loaded by the runner; read as a source string.
   Covers the type-defining heads: defprotocol, defrecord, deftype, reify,
   extend-type, extend-protocol, and a protocol method that shares its name
   with a top-level defn."
  (:require [clojure.string :as str]))

(defprotocol Shaped
  "Two methods, one multi-arity, both with docstrings."
  (shape-of [this] [this opts] "Return the shape descriptor.")
  (reshape [this k] "Return a reshaped copy."))

(defprotocol Named
  (name-of [this]))

(defrecord Box [w h contents]
  Shaped
  (shape-of [this] {:w w :h h})
  (shape-of [this opts] (merge {:w w :h h} opts))
  (reshape [this k] (assoc this :w (* w k)))
  Named
  (name-of [_] (str "box-" w "x" h)))

(defrecord Empty [])

(deftype Counter [^:volatile-mutable n]
  Named
  (name-of [_] (str "counter@" n)))

(defn boxed-reify
  "A reify inside a defn body — a NESTED type, not a top-level one."
  [label]
  (reify
    Named
    (name-of [_] label)
    Shaped
    (shape-of [_] {:label label})
    (shape-of [_ opts] (assoc opts :label label))
    (reshape [this _] this)))

(extend-type String
  Named
  (name-of [s] s))

(extend-protocol Shaped
  nil
  (shape-of [_] nil)
  (shape-of [_ opts] opts)
  (reshape [_ _] nil)

  clojure.lang.IPersistentVector
  (shape-of [v] {:count (count v)})
  (shape-of [v opts] (assoc opts :count (count v)))
  (reshape [v _] v))

(defn shape-of-string
  "Top-level defn whose name PREFIXES a protocol method name — the outliner
   must not confuse the two."
  [s]
  (str/trim s))

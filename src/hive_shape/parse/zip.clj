;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.zip
  "Small kit of rewrite-clj zipper primitives reused across the
   hive-shape.parse submodules — position lookups, sibling walks.

   Semipublic: siblings in hive-shape.parse.* require these."
  (:require [rewrite-clj.zip :as z]
            [malli.core]
            [hive-shape.schema.zip :as zs]
            [hive-shape.schema.parse-address :as pas]))

(defn zloc->position
  "Extract {:line int :col int} from a zipper location."
  [zloc]
  (let [[line col] (z/position zloc)]
    {:line line :col col}))

(defn- count-newlines
  "Newlines in `s`, over primitive chars. `(count (filter #(= \\newline %) s))`
   boxes a Character per character of every form in the file."
  ^long [^String s]
  (let [n (.length s)]
    (loop [i 0 acc 0]
      (if (< i n)
        (recur (unchecked-inc i)
               (if (= \newline (.charAt s i)) (unchecked-inc acc) acc))
        acc))))

(defn zloc->end-position
  "Estimate end line by counting newlines in the node string.

   The 2-arity takes an ALREADY RENDERED `(z/string zloc)`. Rendering a form
   walks and concatenates its whole subtree, and callers that build a source
   value need that string anyway, so the 1-arity is the convenience and the
   2-arity is what the outline path uses."
  ([zloc]
   (zloc->end-position zloc (z/string zloc)))
  ([zloc source-str]
   (+ (:line (zloc->position zloc)) (count-newlines source-str))))

(defn zloc-siblings
  "Lazy seq of zloc followed by all its right siblings."
  [zloc]
  (->> zloc (iterate z/right) (take-while some?)))

;; Contracts. These were `[:cat :any] :map`, inferred statically and true of
;; almost anything. Zloc carries :gen/elements, so naming it makes the inputs
;; GENERATABLE and the contracts checkable rather than merely documentary.

;; Contracts. These were `[:cat :any] :map`, inferred statically and true of
;; almost every function in the library. Naming the real input types makes them
;; GENERATABLE and therefore checkable.
;;
;; The input type is the point: `z/position` THROWS on an untracked zipper, so
;; the position functions require a TrackedZloc, while zloc-siblings is happy
;; with either. Contracting the first two as plain Zloc looked right and was
;; caught by generative checking within a dozen cases.

(malli.core/=> zloc->position [:=> [:cat zs/TrackedZloc] pas/Position])

(malli.core/=> zloc->end-position
               [:function
                [:=> [:cat zs/TrackedZloc] :int]
                [:=> [:cat zs/TrackedZloc :string] :int]])

(malli.core/=> zloc-siblings [:=> [:cat zs/Zloc] [:sequential zs/Zloc]])

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.fixtures.duplicate-names
  "READ-SIDE GOLDEN FIXTURE. Not loaded by the runner; read as a source string.
   Every name in this file collides with another form in the same file, which
   is what makes a name-keyed reader ambiguous: a redefined defn, a def that
   shadows a defn, a defmethod sharing its multi's name, and a protocol method
   whose name equals a top-level defn's.")

(defn twice
  "First definition — a name-based extract must pick a defined side, and the
   golden is what pins WHICH."
  [x]
  (* 2 x))

(defn twice
  "Second definition of the SAME name, later in the file."
  [x]
  (+ x x))

(defmulti thrice :kind)

(defmethod thrice :a [m] (* 3 (:n m)))

(defmethod thrice :b [m] (+ (:n m) (:n m) (:n m)))

(defprotocol Doubler
  (twice-it [this]))

(defn twice-it
  "Top-level defn colliding with the protocol method name above."
  [x]
  (* 2 x))

(def thrice-const
  "A def whose name PREFIXES the multi's name."
  3)

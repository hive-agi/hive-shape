;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.fixtures.dispatch-foreign
  "READ-SIDE GOLDEN FIXTURE. Not loaded by the runner; read as a source string.
   The `defmethod ACROSS namespaces` case: every method here extends a multi
   that is DEFINED ELSEWHERE, addressed through an alias, through the fully
   qualified name, and through a refer. No defmulti in this file at all."
  (:require [hive-shape.parse.fixtures.dispatch :as d :refer [coerce]]))

(defmethod d/render :aliased [m] (str "aliased:" (:w m)))

(defmethod hive-shape.parse.fixtures.dispatch/render :fully-qualified [m]
  (str "fq:" (:w m)))

(defmethod coerce [:kw :str] [_ _] name)

(defn local-helper
  "A local defn so the outline is not made only of foreign methods."
  [x]
  (d/render x))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.zip-forms
  "Shared rewrite-clj zipper helpers + try/catch/finally form predicates.
   Single source of truth for hive-shape.rewrite.try-catch and
   hive-shape.rewrite.try-finally, which depend on it downward."
  (:require [rewrite-clj.zip :as z]
            [malli.core]
            [hive-shape.schema.zip :as zs]
            [hive-dsl.result :as r]))

(defn safe-sexpr
  "Best-effort z/sexpr; nil on failure."
  [zloc]
  (r/rescue nil (z/sexpr zloc)))

(defn zloc-children
  "Seq of child zlocs under a container zloc (first child + right-siblings)."
  [zloc]
  (when zloc
    (->> (z/down zloc)
         (iterate z/right)
         (take-while some?))))

(defn try-form?
  "True if zloc is a list beginning with the symbol `try`."
  [zloc]
  (and zloc
       (= :list (z/tag zloc))
       (= 'try (safe-sexpr (z/down zloc)))))

(defn catch-form?
  "True if zloc is a list beginning with the symbol `catch`."
  [zloc]
  (and zloc
       (= :list (z/tag zloc))
       (= 'catch (safe-sexpr (z/down zloc)))))

(defn finally-form?
  "True if zloc is a list beginning with the symbol `finally`."
  [zloc]
  (and zloc
       (= :list (z/tag zloc))
       (= 'finally (safe-sexpr (z/down zloc)))))

;; =============================================================================
;; Contracts
;;
;; The three predicates answer [:maybe :boolean], not :boolean, and that is not
;; sloppiness being papered over: each is `(and zloc ...)`, so a nil location
;; answers nil rather than false. Callers use them in `when`/`if`, where the
;; two are interchangeable, and narrowing the contract to :boolean would make
;; every nil-zloc call a contract violation.
;; =============================================================================

(malli.core/=> safe-sexpr [:=> [:cat [:maybe zs/Zloc]] :any])
(malli.core/=> zloc-children [:=> [:cat [:maybe zs/Zloc]] [:maybe [:sequential zs/Zloc]]])
(malli.core/=> try-form? [:=> [:cat [:maybe zs/Zloc]] [:maybe :boolean]])
(malli.core/=> catch-form? [:=> [:cat [:maybe zs/Zloc]] [:maybe :boolean]])
(malli.core/=> finally-form? [:=> [:cat [:maybe zs/Zloc]] [:maybe :boolean]])

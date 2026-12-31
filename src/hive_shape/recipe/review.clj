;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.recipe.review
  "Pluggable review stage for recipe pipeline.

   Protocol IReviewer + rule-based and composite implementations.
   hive-mcp provides DroneReviewer (LLM-backed) at runtime via injection."
  (:require [hive-dsl.result :as r]))

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol IReviewer
  (review-cases [this cases]
    "Review a seq of cases, returning Result<[{:case case :verdict kw :reason str}]>.
     Verdicts: :approved, :rejected, :ambiguous (delegate to next reviewer)."))

;; =============================================================================
;; RuleReviewer — auto-approve by confidence threshold
;; =============================================================================

(defrecord RuleReviewer [threshold]
  IReviewer
  (review-cases [_ cases]
    (r/ok
      (mapv (fn [{:keys [confidence] :as case}]
              (let [conf (or confidence 0.0)]
                {:case    case
                 :verdict (if (>= conf threshold) :approved :ambiguous)
                 :reason  (str "conf " conf
                               (if (>= conf threshold) " >= " " < ")
                               "threshold " threshold)}))
            cases))))

;; =============================================================================
;; CompositeReviewer — chain primary + fallback for ambiguous cases
;; =============================================================================

(defrecord CompositeReviewer [primary fallback]
  IReviewer
  (review-cases [_ cases]
    (r/let-ok [primary-reviews (review-cases primary cases)]
      (let [{resolved true ambiguous false}
            (group-by #(not= :ambiguous (:verdict %)) primary-reviews)]
        (if (or (nil? ambiguous) (empty? ambiguous))
          (r/ok (vec resolved))
          (if fallback
            (r/let-ok [fallback-reviews (review-cases fallback (mapv :case ambiguous))]
              (r/ok (vec (concat resolved fallback-reviews))))
            ;; No fallback — reject ambiguous
            (r/ok (vec (concat resolved
                               (mapv #(assoc % :verdict :rejected
                                               :reason "no fallback reviewer")
                                     ambiguous))))))))))

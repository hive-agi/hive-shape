;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.recipe.pipeline
  "Recipe pipeline orchestrator: scan → group → review → filter → apply.

   Pure data pipeline with protocol-based extension points.
   Each stage returns Result — any failure short-circuits via r/let-ok."
  (:require [malli.core]
            [hive-dsl.result :as r]
            [hive-shape.recipe.review :as review]
            [hive-shape.recipe.apply :as rapply]
            [clojure.string :as str]))

;; =============================================================================
;; Case Grouping (scan matches → grouped cases)
;; =============================================================================

(defn group-cases
  "Group scan matches by classification :kind into cases.
   Each case: {:kind kw :confidence float :matches [match...]}.
   Confidence = minimum across matches in the group (conservative)."
  [matches]
  (if (empty? matches)
    []
    (->> matches
         (group-by (comp :kind :classification))
         (mapv (fn [[kind ms]]
                 {:kind       kind
                  :confidence (reduce min
                                (map #(get-in % [:classification :confidence] 0.0) ms))
                  :matches    (vec ms)})))))

;; =============================================================================
;; Filtering
;; =============================================================================

(defn filter-approved
  "Select only :approved verdicts, flatten back to individual matches."
  [reviews]
  (->> reviews
       (filter #(= :approved (:verdict %)))
       (mapcat (comp :matches :case))
       vec))

(defn- reindent-new-body
  "Re-indent continuation lines of `body-str` so they align under col `col`.

   The recipe scanner emits :new-body as a column-0 multi-line template
   (e.g. `(rescue nil\\n  (edn/read-string …))`). When `splice-sexp-at`
   pastes this verbatim at col 7, the first line lands correctly but every
   continuation stays at its template column. This prepends (col - 1)
   spaces to every line after the first so the relative indent of the
   template is preserved against the splice site.

   Returns body-str unchanged when col ≤ 1 or there are no newlines."
  [body-str col]
  (if (or (nil? body-str) (nil? col) (<= col 1) (not (re-find #"\n" body-str)))
    body-str
    (let [pad (apply str (repeat (dec col) \space))]
      (str/replace body-str #"\n" (str "\n" pad)))))

;; =============================================================================
;; Match → Patch Conversion
;; =============================================================================

(defn- matches->patches
  "Convert approved matches to patches for the applicator.
   Drops matches without :new-body in suggestion (e.g. :needs-review).

   `:col` is forwarded so the applicator can use `splice-sexp-at`
   (inner-sexp replace) instead of `splice-form-at` (top-level replace,
   loses defn wrapper). Pinned by the recipe-apply trifecta.

   `:new-body` continuation lines are re-indented to the splice column
   so the body of multi-line templates aligns naturally without a
   separate cljfmt pass."
  [matches]
  (vec
    (keep (fn [{:keys [file line col suggestion]}]
            (when-let [new-body (:new-body suggestion)]
              {:file     file
               :line     line
               :col      col
               :new-body (reindent-new-body new-body col)}))
          matches)))

;; =============================================================================
;; Pipeline Orchestrator
;; =============================================================================

(defn recipe-apply!
  "Full recipe pipeline: scan results → group → review → approve → apply.

   Inputs:
     scan-results  — vec of match maps from recipe scan phase
     reviewer      — satisfies IReviewer protocol
     applicator    — satisfies IApplicator protocol
     opts          — {:require-by-kind {kind {:ns str :as str|nil :refer [str]|nil}}}
                     Optional. After patches apply, ensure-require is called
                     per (file × kind) pair for every kind whose suggestion
                     landed in `file`. Idempotent — no-op if require already
                     present. Skipped for DryRunApplicator (preview mode).

   Returns Result<{:scanned int :grouped int :approved int
                    :applied int :failed int :requires-added int? :details map}>"
  ([scan-results reviewer applicator]
   (recipe-apply! scan-results reviewer applicator nil))
  ([scan-results reviewer applicator {:keys [require-by-kind]}]
   (r/let-ok [cases    (r/ok (group-cases scan-results))
              reviews  (review/review-cases reviewer cases)
              approved (r/ok (filter-approved reviews))
              patches  (r/ok (matches->patches approved))
              results  (if (empty? patches)
                         (r/ok {:applied [] :failed [] :total 0})
                         (rapply/batch-apply! applicator patches))
              requires (r/ok (when (and (seq require-by-kind)
                                        (rapply/mutates? applicator)
                                        (seq (:applied results)))
                               (rapply/apply-requires!
                                applicator approved require-by-kind)))]
     (r/ok (cond-> {:scanned  (count scan-results)
                    :grouped  (count cases)
                    :approved (count approved)
                    :applied  (count (:applied results))
                    :failed   (count (:failed results))
                    :details  {:cases    cases
                               :reviews  reviews
                               :patches  patches
                               :results  results
                               :requires requires}}
             requires (assoc :requires-added (count requires)))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(malli.core/=> group-cases [:=> [:cat [:maybe [:sequential :map]]] [:sequential :map]])

;; Only :approved verdicts survive, flattened back to individual matches, so an
;; unreviewed or rejected case cannot reach the applicator.
(malli.core/=> filter-approved [:=> [:cat [:maybe [:sequential :map]]] [:sequential :map]])

(malli.core/=> recipe-apply!
               [:function
                [:=> [:cat :any :any :any] :map]
                [:=> [:cat :any :any :any [:maybe :map]] :map]])

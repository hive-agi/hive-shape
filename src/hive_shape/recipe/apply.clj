;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.recipe.apply
  "Pluggable apply stage for recipe pipeline.

   Protocol IApplicator + carto and dry-run implementations.
   Patches are line-based (from scanner output), applied via splice-form-at."
  (:require [hive-dsl.result :as r]
            [hive-shape.core :as structural]
            [hive-weave.parallel :as weave]
            [hive-shape.fs.ops :as file-ops]
            [malli.core]
            [hive-shape.schema.recipe-apply :as apply-schema]))

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol IApplicator
  (apply-patch! [this patch]
    "Apply a single patch {:file :line :col :new-body}.
     `:line`+`:col` point at the inner sexp the recipe scanner matched
     (e.g. an inner `(try ...)` form), NOT the enclosing top-level
     defn — applicators must preserve the surrounding defn wrapper.
     Returns Result<{:file :replaced-lines :applied? bool}>.")
  (mutates? [this]
    "True iff apply-patch! actually writes to disk. Pipeline gates the
     post-apply ensure-require step on this — preview/dry-run skips it."))

;; =============================================================================
;; DryRunApplicator — preview without mutation
;; =============================================================================

(defrecord DryRunApplicator []
  IApplicator
  (apply-patch! [_ patch]
    (r/ok (assoc patch :applied? false :preview? true)))
  (mutates? [_] false))

;; =============================================================================
;; CartoApplicator — real file writes via splice-sexp-at
;; =============================================================================
;; Pinned by hive-carto.cartography.recipes.try-catch-apply-trifecta-test —
;; the `:splice-form-at` strategy is exercised as a mutation sentinel there
;; (it loses the enclosing `(defn ...)` wrapper) and MUST stay out of the
;; production path.

(defrecord CartoApplicator []
  IApplicator
  (apply-patch! [_ {:keys [file line col new-body]}]
    (r/try-effect* :apply/write-failed
      (let [result (structural/splice-sexp-at
                    {:file        file
                     :target-line line
                     :target-col  col
                     :new-body    new-body})]
        (when-let [err (:error result)]
          (throw (ex-info (str "splice-sexp-at failed: " err)
                          {:file file :line line :col col})))
        (spit file (:new-content result))
        (assoc result :applied? true :file file))))
  (mutates? [_] true))

;; =============================================================================
;; Batch Apply — parallel across files, sequential within (descending line)
;; =============================================================================

(defn batch-apply!
  "Apply patches grouped by file. Parallel across files, sequential within.
   Patches within each file sorted descending by :line to prevent offset drift.

   Returns Result<{:applied [ok-results] :failed [err-results] :total int}>."
  [applicator patches]
  (if (empty? patches)
    (r/ok {:applied [] :failed [] :total 0})
    (let [by-file (group-by :file patches)
          sorted  (into {} (map (fn [[f ps]] [f (sort-by :line > ps)]) by-file))
          results (weave/bounded-pmap
                    {:concurrency 4 :timeout-ms 30000 :fallback nil}
                    (fn [[_file file-patches]]
                      (mapv #(apply-patch! applicator %) file-patches))
                    (vec sorted))
          flat    (vec (remove nil? (mapcat identity results)))
          {ok true fail false} (group-by r/ok? flat)]
      (r/ok {:applied (vec (map :ok (or ok [])))
             :failed  (vec (or fail []))
             :total   (count flat)}))))

(defn apply-requires!
  "After a successful patch batch, walk approved matches by file, derive
   distinct suggestion :kind values per file, and call ensure-require for
   each (file, kind→spec) pair. `require-by-kind` maps kind → spec map
   {:ns str :as str|nil :refer [str]|nil}.

   Idempotent: ensure-require-in-file is a no-op when the require is
   already present.

   When a spec carries :refer, also merges those symbols idempotently via
   :add-refer (CARTO 1b8cc6bd).

   Returns vec of result maps, one per (file, kind) pair:
     {:file str :ns str :changed? bool :reason str
      :refer-changed? bool :refer-reason str} on success
     {:file str :ns str :error str}           on failure"
  [_applicator approved-matches require-by-kind]
  (let [pairs (->> approved-matches
                   (map (fn [m]
                          [(:file m)
                           (or (get-in m [:suggestion :kind])
                               (get-in m [:classification :kind]))]))
                   distinct
                   (filter (fn [[f k]] (and f k (get require-by-kind k)))))]
    (vec
      (for [[file kind] pairs
            :let [spec  (get require-by-kind kind)
                  req   (file-ops/ensure-require-in-file
                         {:file  file
                          :ns    (:ns spec)
                          :as    (:as spec)
                          :refer (:refer spec)})
                  refer (when (and (not (:error req)) (seq (:refer spec)))
                          (file-ops/ns-edit-file
                           {:file  file
                            :op    :add-refer
                            :ns    (:ns spec)
                            :refer (:refer spec)}))
                  base  (assoc (select-keys req [:changed? :reason :error])
                               :file file :ns (:ns spec) :kind kind)]]
        (if refer
          (assoc base
                 :changed?       (boolean (or (:changed? req) (:changed? refer)))
                 :refer-changed? (boolean (:changed? refer))
                 :refer-reason   (or (:reason refer) (:error refer)))
          base)))))

(malli.core/=> apply-patch!
               [:=> [:cat apply-schema/Applicator apply-schema/Patch]
                apply-schema/PatchResult])

(malli.core/=> batch-apply!
               [:=> [:cat apply-schema/Applicator
                     [:maybe [:sequential apply-schema/Patch]]]
                apply-schema/BatchResult])

(malli.core/=> apply-requires!
               [:=> [:cat :any
                     [:maybe [:sequential [:maybe :map]]]
                     [:maybe apply-schema/RequireByKind]]
                apply-schema/RequireResults])

(malli.core/=> mutates?
               [:=> [:cat apply-schema/Applicator] :boolean])

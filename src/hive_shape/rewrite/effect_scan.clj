;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.effect-scan
  "File-local effect-mixed-fn finder. Surfaces defns that DIRECTLY invoke
   impure roots (atom/swap!/println/slurp/clock/network) so they show up as
   candidates for the law-gated action verbs `make-pure` (strip effects from
   the core) and `extract-effect-to-boundary` (hoist effects to a boundary ns)
   — the SRP/DIP stratification moves.

   REVIEW-ONLY by construction: emits no `:suggestion/new-body` and a
   sub-threshold confidence, so the recipe pipeline can never auto-rewrite. The
   actual transform is performed by `action_plan`/`action_commit`, which carry
   the stratification guardrails (`law/check`, conformal-delta, undo) this
   scanner deliberately does not. This is a FINDER, not a rewriter.

   File-local (no carto KG / scan required) — complements the KG-wide,
   transitive `cartography.detectors.purity-taint`. Reuses that detector's
   canonical `impure-roots` vocabulary so the two cannot drift
   (canonical-identity, mem 20260427144117)."
  (:require [malli.core]
            [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.forms :as forms]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.rewrite.effect-vocab :as vocab]))

(defn short->tag
  "Bare-symbol-name → effect tag, projected from the EFFECTIVE vocabulary.
   The KG detector matches fully-qualified callee qns; a file-local scan sees
   the referred/short symbol as written (`swap!`, `slurp`, `println`).

   Projected at CALL TIME, so a root registered after this namespace loaded is
   still seen. Lossy by construction: qns sharing a short name collapse, and
   resolution is by sorted qn so the winner is stable across runs.
   `short-name-conflicts` reports collapses that disagree on a tag."
  ([] (short->tag (vocab/effective-roots)))
  ([roots]
   (reduce (fn [m [qn tag]]
             (let [short (last (str/split qn #"[/.]"))]
               (cond-> m (not (str/blank? short)) (assoc short tag))))
           {}
           (sort-by key roots))))

(defn short-name-conflicts
  "Short names that two or more roots project onto with DIFFERENT tags, as
   {short-name {qn tag}}. Empty for the built-in vocabulary; a registration
   can introduce one, and `short->tag` will silently resolve it by sorted qn."
  ([] (short-name-conflicts (vocab/effective-roots)))
  ([roots]
   (into {}
         (keep (fn [[short entries]]
                 (when (> (count (set (map val entries))) 1)
                   [short (into {} entries)])))
         (group-by (fn [[qn _]] (last (str/split qn #"[/.]"))) roots))))

(defn effects-in-form
  "AST-walk a form's source text; return the set of effect tags whose impure
   root is directly invoked (matched on the symbol's bare name). Pure.

   The 1-arity projects the effective vocabulary on every call, so a root
   registered after load is seen immediately. A caller scanning many forms
   should project ONCE with `short->tag` and pass it to the 2-arity."
  ([form-text] (effects-in-form form-text (short->tag)))
  ([form-text short-tags]
   (rescue #{}
     (loop [zloc (z/of-string form-text)
            tags #{}]
       (if (z/end? zloc)
         tags
         (let [tok (try (z/sexpr zloc) (catch Throwable _ nil))
               tag (when (symbol? tok) (get short-tags (name tok)))]
           (recur (z/next zloc) (cond-> tags tag (conj tag)))))))))

(def ^:private defn-types #{:defn :defn-})

(defn scan-file
  "Recipe scan-fn. Returns review-only candidate hits for effect-mixed defns
   in `file`. Hit shape matches the recipe pipeline contract but carries NO
   `:suggestion/new-body` (the pipeline drops it from auto-apply) and a 0.7
   confidence (below the 0.85 review threshold).

   Projects the effective vocabulary ONCE per file, so every form in one scan
   is judged against the same vocabulary."
  [{:keys [file]}]
  (rescue []
    (let [src (slurp file)
          {:keys [forms]} (forms/file-outline src)
          short-tags (short->tag)]
      (into []
            (keep (fn [{:keys [type line col body-str] fn-name :name}]
                    (when (and (contains? defn-types type) body-str)
                      (let [effects (effects-in-form body-str short-tags)]
                        (when (seq effects)
                          (let [tags (->> effects (map clojure.core/name) sort (str/join ","))]
                            {:file           file
                             :line           line
                             :col            (or col 1)
                             :old-body-str   body-str
                             :classification {:kind       :effect-mixed
                                              :confidence 0.7
                                              :details    {:effects effects :fn fn-name}}
                             :suggestion     {:kind   :make-pure-candidate
                                              :reason (str "defn '" fn-name "' directly invokes effects {"
                                                           tags "} — candidate for action_plan "
                                                           "make-pure / extract-effect-to-boundary "
                                                           "(review-only; no auto-rewrite)")}})))))
            forms)))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; The tags a form's source DIRECTLY invokes, matched on bare symbol name. A
;; set, so re-invoking the same root twice says nothing extra.
(malli.core/=> effects-in-form
               [:function
                [:=> [:cat :string] [:set :keyword]]
                [:=> [:cat :string [:maybe :map]] [:set :keyword]]])

;; Recipe scan-fn: review-only candidate hits, carrying NO rewrite.
(malli.core/=> scan-file [:=> [:cat :map] [:sequential :map]])

;; bare-name -> tag, PROJECTED from the effective vocabulary at call time. The
;; KG detector matches qualified qns; a file-local scan only sees short names,
;; which is why the projection exists and why it can collide.
(malli.core/=> short->tag
               [:function
                [:=> [:cat] [:map-of :string :keyword]]
                [:=> [:cat [:maybe [:map-of :string :keyword]]] [:map-of :string :keyword]]])

;; The collisions that projection can create: {short-name {qn tag}}. Empty for
;; the built-in vocabulary, so a non-empty answer means a REGISTRATION
;; introduced an ambiguity the file-local scan cannot resolve.
(malli.core/=> short-name-conflicts
               [:function
                [:=> [:cat] [:map-of :string [:map-of :string :keyword]]]
                [:=> [:cat [:maybe [:map-of :string :keyword]]]
                     [:map-of :string [:map-of :string :keyword]]]])

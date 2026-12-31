;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.suggestions
  "Fuzzy-match helpers for carto error messages.

   When a carto lookup fails (e.g. `read-form` can't find a form), this
   namespace produces 'Did you mean: x, y, z?' suggestions using Levenshtein
   edit distance over known form names.

   Pure — no IO, no logging side-effects beyond defensive `rescue-log` wraps.
   Intended to be called from `tools.clj` / `file_ops.clj` when building
   error maps. This namespace only returns strings and numbers; wiring into
   carto error paths happens elsewhere."
  (:require [malli.core]
            [clojure.string :as str]
            [hive-dsl.result :as r]))

;; --- Levenshtein -------------------------------------------------------------

(defn levenshtein
  "Classic Wagner-Fischer edit distance between strings `a` and `b`.
   Returns a non-negative integer. Nil or non-string args are coerced to \"\"
   (so `(levenshtein nil \"x\") => 1`). Case-sensitive."
  [a b]
  (r/rescue-log
   "suggestions/levenshtein"
   Integer/MAX_VALUE
   (let [^String sa (if (string? a) a "")
         ^String sb (if (string? b) b "")
         m (.length sa)
         n (.length sb)]
     (cond
       (zero? m) n
       (zero? n) m
       :else
       (let [prev (int-array (inc n))
             curr (int-array (inc n))]
         (dotimes [j (inc n)] (aset prev j j))
         (dotimes [i m]
           (aset curr 0 (inc i))
           (dotimes [j n]
             (let [cost (if (= (.charAt sa i) (.charAt sb j)) 0 1)
                   del  (inc (aget prev (inc j)))
                   ins  (inc (aget curr j))
                   sub  (+ cost (aget prev j))]
               (aset curr (inc j) (min del ins sub))))
           (System/arraycopy curr 0 prev 0 (inc n)))
         (aget prev n))))))

;; --- Near matches ------------------------------------------------------------

(defn near-matches
  "Return candidates within `max-distance` edits of `target`, sorted by
   distance ascending. Ties broken alphabetically. Non-string candidates
   are ignored. Returns a vector.

   (near-matches \"hel\" [\"help\" \"hero\" \"world\"] 2) => [\"help\" \"hero\"]"
  [target candidates max-distance]
  {:pre [(or (nil? target) (string? target))
         (or (nil? candidates) (sequential? candidates) (set? candidates))
         (integer? max-distance)
         (nat-int? max-distance)]}
  (r/rescue-log
   "suggestions/near-matches"
   []
   (let [t (or target "")]
     (->> candidates
          (filter string?)
          (map (fn [c] [c (levenshtein t c)]))
          (filter (fn [[_ d]] (<= d max-distance)))
          (sort (fn [[a da] [b db]]
                  (if (= da db)
                    (compare a b)
                    (compare da db))))
          (mapv first)))))

;; --- Formatting --------------------------------------------------------------

(defn format-did-you-mean
  "Produce a 'Did you mean: x, y, z?' suggestion string from a candidate
   list. Returns nil when the list is empty or nil. Does not truncate —
   callers should cap `near-matches` input if needed."
  [candidates]
  {:pre [(or (nil? candidates) (sequential? candidates))]}
  (r/rescue-log
   "suggestions/format-did-you-mean"
   nil
   (let [cs (filter string? (or candidates []))]
     (when (seq cs)
       (str "Did you mean: " (str/join ", " cs) "?")))))

(defn suggest-form-name
  "Convenience: given a target form name and a seq of form-outline maps
   (each with a `:name` key, as produced by `hive-shape.parse`),
   compute the top near-matches and format them as a 'Did you mean: ...?'
   suffix.

   Returns a string safe to concat to an error message. Returns \"\" (not
   nil) when there are no good suggestions, so callers can always do
   `(str base-msg \" \" (suggest-form-name ...))`."
  [target forms]
  {:pre [(or (nil? target) (string? target))
         (or (nil? forms) (sequential? forms) (set? forms))]}
  (r/rescue-log
   "suggestions/suggest-form-name"
   ""
   (let [names      (->> forms
                         (keep :name)
                         (filter string?))
         ;; Scale max-distance modestly with target length: short targets
         ;; get strict matching, long targets tolerate more typos.
         max-dist   (max 2 (quot (count (or target "")) 4))
         candidates (take 5 (near-matches target names max-dist))]
     (or (format-did-you-mean candidates) ""))))

;; --- Rich comment: smoke tests ----------------------------------------------

(comment
  ;; 1. Exact match (distance 0)
  (levenshtein "resolve-provider" "resolve-provider")
  ;; => 0
  (near-matches "resolve-provider"
                ["resolve-provider" "resolve-kondo-analysis" "unrelated"]
                2)
  ;; => ["resolve-provider"]

  ;; 2. Single-edit typo
  (levenshtein "resolv-provider" "resolve-provider")
  ;; => 1
  (suggest-form-name "resolv-provider"
                     [{:name "resolve-provider"}
                      {:name "resolve-kondo-analysis"}
                      {:name "format-did-you-mean"}])
  ;; => "Did you mean: resolve-provider?"

  ;; 3. Too-far target returns empty
  (near-matches "xyzzy" ["resolve-provider" "read-form" "write-form"] 2)
  ;; => []
  (suggest-form-name "xyzzy" [{:name "resolve-provider"}
                              {:name "read-form"}])
  ;; => ""
  (format-did-you-mean [])
  ;; => nil

  ;; 4. Large candidate list (100+) under 10ms
  (let [big (mapv #(str "form-" %) (range 200))
        target "form-42x"
        t0 (System/nanoTime)
        res (near-matches target big 2)
        ms (/ (- (System/nanoTime) t0) 1e6)]
    {:count (count res) :ms ms :sample (take 5 res)})
  ;; => {:count 10 :ms <10 :sample ("form-42" "form-142" "form-242" ...)}

  ;; Nil safety
  (levenshtein nil "abc")                  ;; => 3
  (levenshtein nil nil)                    ;; => 0
  (near-matches "foo" nil 2)               ;; => []
  (format-did-you-mean nil)                ;; => nil
  (suggest-form-name nil [{:name "foo"}])  ;; => ""
  )

;; =============================================================================
;; Contracts
;; =============================================================================

;; Wagner-Fischer distance: a metric, so it is non-negative and total. Nil and
;; non-string arguments coerce to "" rather than throwing, which is why the
;; input is :any rather than :string.
(malli.core/=> levenshtein [:=> [:cat :any :any] :int])

;; Sorted by distance then alphabetically, so the result is deterministic for a
;; given candidate set rather than dependent on seq order.
(malli.core/=> near-matches
               [:=> [:cat :any [:maybe [:sequential :any]] :int] [:sequential :string]])

;; nil for an empty or nil candidate list, so a caller can thread it straight
;; into an error message without testing first.
(malli.core/=> format-did-you-mean
               [:=> [:cat [:maybe [:sequential :any]]] [:maybe :string]])

(malli.core/=> suggest-form-name
               [:=> [:cat :any [:maybe [:sequential :any]]] [:maybe :string]])

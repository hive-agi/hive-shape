;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.outline-cache
  "L2 mechanism: a content-addressed bounded memo for whole-file parses.

   Outlining a source string is pure and expensive, and its callers ask for it
   once PER FORM: resolving one form by name runs the whole-file outline, the
   protocol-member scan and the registered-member scan, so a hundred-form file
   costs four hundred whole-file parses per detector pass. One parse with N
   projections is the shape; this namespace is what makes the parse reusable.

   The key is the SOURCE STRING itself, never a digest, so a hash collision
   cannot serve one file's outline for another. That also makes staleness
   structurally impossible: edited source is a different key, so no
   invalidation hook is needed and none exists.

   Eviction is a two-generation clock. At capacity the hot generation becomes
   cold and a fresh hot generation starts, so a full sweep keeps at most
   2 * capacity entries and anything touched during the last cycle survives.
   Concurrent misses on one key may both compute; the function is pure, so the
   duplicate work is wasted, never wrong.

   Shared deliberately across every agent in the JVM: they outline the same
   files, and the value depends only on the key."
  (:require [malli.core]))

(def ^:private capacity
  "Entries per generation. Two generations are live, so this is half the
   worst-case residency."
  128)

(defonce ^:private generations
  (atom {:hot {} :cold {}}))

(defn cached
  "Value of `(thunk)` for `source-str` under `kind`, computed at most once per
   distinct source while the entry stays resident.

   `kind` scopes the key. Several projections of one file (its outline, its
   protocol members, its addressable forms) share the same source string and
   are DIFFERENT values, so the source alone is not a key.

   A nil `source-str` is not cached: it costs nothing to recompute and would
   spend an entry. A nil RESULT is cached, since `nil` is a legitimate answer
   for source that does not parse and is as expensive to rediscover."
  [kind source-str thunk]
  (if (nil? source-str)
    (thunk)
    (let [k                  [kind source-str]
          {:keys [hot cold]} @generations]
      (if-let [e (find hot k)]
        (val e)
        (if-let [e (find cold k)]
          (let [v (val e)]
            (swap! generations update :hot assoc k v)
            v)
          (let [v (thunk)]
            (swap! generations
                   (fn [{:keys [hot cold]}]
                     (if (>= (count hot) capacity)
                       {:hot {k v} :cold hot}
                       {:hot (assoc hot k v) :cold cold})))
            v))))))

(defn stats
  "Resident entry counts, for diagnostics."
  []
  (let [{:keys [hot cold]} @generations]
    {:hot (count hot) :cold (count cold) :capacity capacity}))

(defn clear!
  "Drop every entry. Correctness never requires this (the key is the content);
   it exists so a benchmark can measure a cold parse."
  []
  (reset! generations {:hot {} :cold {}})
  nil)

(malli.core/=> cached [:=> [:cat :keyword [:maybe :string] fn?] :any])
(malli.core/=> stats [:=> [:cat] [:map [:hot :int] [:cold :int] [:capacity :int]]])
(malli.core/=> clear! [:=> [:cat] :nil])

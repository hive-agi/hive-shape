;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.auto-refer
  "Which namespaces a compilation unit reaches WITHOUT declaring a `:require`.

   Every Clojure dialect refers one namespace into each unit implicitly
   (`clojure.core`, `cljs.core`, `basilisp.core`). A reference to one of those
   is satisfied with no libspec, so an analysis that reads a file's `:require`
   clauses and asks \"is this callee declared?\" must exclude them or it reports
   a fault no edit can clear.

   The fact is declared per dialect as `:dialect/core-ns` and projected here;
   dialects are an open set, so a newly registered dialect brings its own."
  (:require [clojure.string :as str]
            [hive-shape.fs.dialect.registry :as reg]
            [malli.core :as m]))

(def registry
  "The dialect registry every value in this namespace is derived from."
  reg/default-registry)

(def implicitly-referred
  "Namespaces referred into every compilation unit of some registered dialect
   without a `:require`.

   Membership asserts that no libspec is needed; absence asserts nothing."
  (reg/core-nses registry))

(def ImplicitlyReferredNs
  "A namespace some registered dialect refers implicitly.

   Derived from `implicitly-referred`, so the schema cannot drift from the
   registry it describes — registering a dialect that declares a core namespace
   widens both at once."
  (into [:enum] (sort implicitly-referred)))

(defn implicitly-referred?
  "True when `ns-name` is reachable without a `:require`. nil and blank are
   false — an unknown namespace is not a known-implicit one."
  [ns-name]
  (boolean (and ns-name (contains? implicitly-referred (str ns-name)))))

(defn require-needed?
  "True when a reference from `caller-ns` to `callee-ns` must be declared by a
   `:require` in the caller's ns form.

   False for a self-reference, for an implicitly-referred callee, and whenever
   either namespace is unknown — a missing name is missing evidence, and a
   require fault asserted on no evidence cannot be cleared by any edit."
  [caller-ns callee-ns]
  (let [caller (some-> caller-ns str not-empty)
        callee (some-> callee-ns str not-empty)]
    (boolean (and caller
                  callee
                  (not (str/blank? caller))
                  (not (str/blank? callee))
                  (not= caller callee)
                  (not (implicitly-referred? callee))))))

(m/=> implicitly-referred? [:=> [:cat [:maybe [:or :string :symbol]]] :boolean])
(m/=> require-needed? [:=> [:cat [:maybe [:or :string :symbol]]
                            [:maybe [:or :string :symbol]]]
                       :boolean])

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.auto-refer-test
  "Coverage for the implicitly-referred-namespace projection.

   Facets:
     (1) hive-schemas `deftrifecta-predicate` — `implicitly-referred?` driven by
         the src schema, positive over generated members and negative over
         schema corruptions.
     (2) inventory + `malli.instrument/check` — every public fn is contracted or
         exempted with a reason, and the contracts are checked generatively.
     (3) plain deftest — the derivation is the registry's (no second list), the
         set is open to a newly registered dialect, and `require-needed?` states
         the rule the iso gate depends on."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.set :as set]
            [malli.core :as m]
            [malli.instrument :as mi]
            [hive-schemas.test :as hst]
            [hive-shape.parse.auto-refer :as ar]
            [hive-shape.fs.dialect.registry :as reg]
            [hive-shape.fs.dialect.schema :as schema]))

;; =============================================================================
;; (1) schema-derived free coverage
;; =============================================================================

;; `deftrifecta-predicate` is deliberately NOT used here: its negative facet
;; needs schema corruptions, and an [:enum ...] admits none — every corruption
;; of a closed enumeration is just "some other string", which the schema cannot
;; synthesize. The generative half therefore runs as a relation oracle over the
;; src schema, and the negative half is the explicit table below.
(hst/deftrifecta-from-schema implicitly-referred-membership
  hive-shape.parse.auto-refer/implicitly-referred?
  {:in       ar/ImplicitlyReferredNs
   :out      :boolean
   :rel      (fn [_in out] (true? out))
   :mutation false})

;; =============================================================================
;; (2) contract inventory + generative check
;; =============================================================================

(def ^:private uncontracted-by-design
  "Public vars with no `m/=>`, and the reason each one carries none."
  {'hive-shape.parse.auto-refer/registry
   "a data var, not a function — it is the dialect registry this namespace
    projects, pinned by schema/Registry in registry-conforms-to-schema."
   'hive-shape.parse.auto-refer/implicitly-referred
   "a data var, not a function — its shape is pinned by ImplicitlyReferredNs."
   'hive-shape.parse.auto-refer/ImplicitlyReferredNs
   "a malli schema, not a function."})

(defn- public-fn-syms
  [ns-sym]
  (->> (ns-publics ns-sym)
       (filter (fn [[_ v]] (fn? @v)))
       (map (fn [[s _]] (symbol (name ns-sym) (name s))))
       set))

(deftest every-public-fn-is-contracted-or-exempt
  (let [nss      '[hive-shape.parse.auto-refer]
        _        (run! require nss)
        declared (into #{} (mapcat (fn [n]
                                     (map #(symbol (name n) (name %))
                                          (keys (get (m/function-schemas) n)))))
                       nss)
        publics  (into #{} (mapcat public-fn-syms) nss)
        exempt   (set (keys uncontracted-by-design))]
    (testing "no public fn is silently uncontracted"
      (is (empty? (set/difference publics declared exempt))))
    (testing "the namespace is non-vacuously contracted"
      (is (contains? declared 'hive-shape.parse.auto-refer/require-needed?)))))

(deftest contracts-hold-generatively
  (let [results (mi/check {:filters [(mi/-filter-ns 'hive-shape.parse.auto-refer)]})]
    (is (nil? results) (str "malli.instrument/check failures: " (pr-str results)))))

;; =============================================================================
;; (3) the derivation, its openness, and the rule the gate depends on
;; =============================================================================

(deftest the-set-is-the-registry-projection-not-a-second-list
  (testing "membership is exactly the registry's declared core namespaces"
    (is (= ar/implicitly-referred (reg/core-nses reg/default-registry))))
  (testing "a dialect declaring no core ns contributes nothing"
    (is (nil? (reg/core-ns-of reg/default-registry :edn)))
    (is (nil? (reg/core-ns-of reg/default-registry :nonesuch))))
  (testing "the schema enumerates the same set"
    (is (= ar/implicitly-referred
           (set (rest ar/ImplicitlyReferredNs))))))

(deftest clojure-core-is-implicit-because-no-ns-form-declares-it
  (testing "the namespaces every Clojure ns reaches without a libspec"
    (is (ar/implicitly-referred? "clojure.core"))
    (is (ar/implicitly-referred? 'clojure.core))
    (is (ar/implicitly-referred? "cljs.core")))
  (testing "an ordinary namespace is not implicit"
    (is (not (ar/implicitly-referred? "acme.orders.util")))
    (is (not (ar/implicitly-referred? nil)))
    (is (not (ar/implicitly-referred? "")))))

(deftest registering-a-dialect-widens-the-set
  (testing "OCP — a new dialect brings its own core ns, no edit here"
    (let [clj-entry (reg/dialect reg/default-registry :clj)
          acme      (assoc clj-entry
                           :dialect/id :acme
                           :dialect/label "Acme Lisp"
                           :dialect/exts #{".acme"}
                           :dialect/reads #{".acme"}
                           :dialect/core-ns "acme.core")
          extended  (reg/register reg/default-registry acme)]
      (is (m/validate schema/Registry extended))
      (is (contains? (reg/core-nses extended) "acme.core"))
      (is (= "acme.core" (reg/core-ns-of extended :acme)))
      (testing "and the base registry is untouched"
        (is (not (contains? (reg/core-nses reg/default-registry) "acme.core")))))))

(deftest require-needed-is-the-rule-the-iso-gate-applies
  (testing "an ordinary cross-namespace reference needs a require"
    (is (ar/require-needed? "acme.orders.pipeline" "acme.orders.util")))
  (testing "an implicitly-referred callee never does"
    (is (not (ar/require-needed? "acme.orders.pipeline" "clojure.core")))
    (is (not (ar/require-needed? "acme.orders.pipeline" "cljs.core"))))
  (testing "a self-reference never does"
    (is (not (ar/require-needed? "acme.orders.util" "acme.orders.util"))))
  (testing "missing evidence raises no fault — a fault asserted on no evidence
            cannot be cleared by any edit"
    (is (not (ar/require-needed? nil "acme.orders.util")))
    (is (not (ar/require-needed? "acme.orders.util" nil)))
    (is (not (ar/require-needed? "" "acme.orders.util")))
    (is (not (ar/require-needed? "acme.orders.util" "")))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.ns-edit-refer-trifecta-test
  "Trifecta contract for `structural.core/ns-edit` refer ops — the pure
   source-string transform for :add-refer / :remove-refer.

   Guards the 2026-06-03 fix: refer ops accept a :refer VECTOR (the param
   the MCP ns-edit schema advertises) as well as the legacy single :symbol.

   Facets:
     - Golden: snapshots the edited source per refer op (vec + symbol forms,
       plus noop and add-require for breadth).
     - Property: totality + shape — every result is a map carrying either
       {:new-content + boolean :changed?} or {:error}.
     - Mutation: flip :changed?, drop :new-content, or echo the source
       unchanged — each must disagree with the golden."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.core :as sc]))

(def ^:private base
  "(ns foo.bar\n  (:require [clojure.string :as str]))\n\n(defn f [] :x)\n")

(def ^:private with-refers
  "(ns foo.bar\n  (:require [clojure.string :as str :refer [trim join split]]))\n\n(defn f [] :x)\n")

(def ^:private gen-input
  (gen/let [op   (gen/elements [:add-refer :remove-refer])
            src  (gen/elements [base with-refers])
            syms (gen/vector (gen/elements ["trim" "join" "split" "blank?" "lower-case"]) 1 3)]
    {:source src :op op :ns "clojure.string" :refer (vec (distinct syms))}))

(defn- result-shape-ok?
  "Totality: a well-formed ns-edit result — either an edit or an error."
  [r]
  (and (map? r)
       (or (and (contains? r :new-content) (boolean? (:changed? r)))
           (contains? r :error))))

(deftrifecta ns-edit-refer-contract
  hive-shape.core/ns-edit
  {:golden-path "test/golden/structural/ns-edit-refer.edn"
   :cases
   {:add-refer-vec     {:source base :op :add-refer :ns "clojure.string" :refer ["trim" "join"]}
    :add-refer-symbol  {:source base :op :add-refer :ns "clojure.string" :symbol "trim"}
    :add-refer-noop    {:source with-refers :op :add-refer :ns "clojure.string" :refer ["trim"]}
    :remove-refer-vec  {:source with-refers :op :remove-refer :ns "clojure.string" :refer ["trim" "split"]}
    :remove-refer-all  {:source with-refers :op :remove-refer :ns "clojure.string" :refer ["trim" "join" "split"]}
    :remove-refer-noop {:source base :op :remove-refer :ns "clojure.string" :refer ["nope"]}
    :add-require       {:source base :op :add-require :ns "a.b" :as "b"}}
   :gen           gen-input
   :pred          result-shape-ok?
   :property-type :pred
   :num-tests     150
   :mutations
   [["flip-changed"  (fn [input] (let [r (sc/ns-edit input)]
                                   (assoc r :changed? (not (:changed? r)))))]
    ["drop-content"  (fn [input] (dissoc (sc/ns-edit input) :new-content))]
    ["echo-source"   (fn [input] (assoc (sc/ns-edit input)
                                        :new-content (:source input)
                                        :changed? true))]]})

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.core-facade-test
  "The public façade follows the current implementation Var after a reload."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.core :as core]
            [hive-shape.edit :as edit]))

(defn observed-edit
  "Simulate replacing the implementation Var without reloading the façade."
  [marker]
  (with-redefs [edit/splice-form-at (fn [& args] {:marker marker :args (vec args)})]
    (core/splice-form-at {:source "(def x 1)" :new-body "(def x 2)"})))

(deftrifecta facade-follows-edit-var
  observed-edit
  {:golden-path "test/golden/structural/core-facade-edit-var.edn"
   :cases {:first :first :reloaded :reloaded}
   :gen (gen/elements [:first :reloaded :another])
   :pred (fn [result] (and (contains? #{:first :reloaded :another} (:marker result))
                           (= [{:source "(def x 1)" :new-body "(def x 2)"}]
                              (:args result))))
   :num-tests 40
   :mutations [["stale-captured-value" (fn [_] {:marker :stale :args []})]]})

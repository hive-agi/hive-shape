;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.edit.operation-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.edit.operation :as edit-op]))

(def ^:private raw-ops
  [{:op :write-form :file "/tmp/a.clj" :qn "demo/x" :new-body "(def x 2)"}
   {:op :insert-form :file "/tmp/a.clj" :new-body "(def y 3)"}
   {:op :delete-form :file "/tmp/a.clj" :qn "demo/x"}
   {:op :ensure-require :file "/tmp/a.clj" :ns "clojure.set" :as "set"}
   {:op :ns-edit :file "/tmp/a.clj" :ns-op :add-import
    :class "java.time.Instant"}])

(deftest supported-boundary-maps-promote-and-round-trip
  (doseq [raw raw-ops]
    (let [op (edit-op/promote raw)]
      (testing (str (:op raw))
        (is (edit-op/edit-op? op))
        (is (= (keyword "edit-op" (name (:op raw)))
               (:adt/variant op)))
        (is (= (:op raw) (edit-op/kind op)))
        (is (= (dissoc raw :op) (edit-op/arguments op)))
        (is (= raw (edit-op/op-map op)))
        (is (= (:file raw) (edit-op/target-file op)))))))

(deftest boundary-noise-does-not-enter-the-domain
  (doseq [raw [nil 42 "write-form" {} {:op :unknown}]]
    (is (nil? (edit-op/promote raw))))
  (is (false? (edit-op/supported-kind? :unknown))))
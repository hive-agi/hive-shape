;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.ns-edit-test
  "Tests for ns-edit: add/remove/rename require + import + refer.

   Pure source-string tests via :source key — no IO."
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [hive-shape.core :as sc]))

(def src-basic
  "(ns foo.bar
  (:require [clojure.string :as str]
            [clojure.set :as set]))

(defn x [] :x)")

(def src-with-import
  "(ns foo.bar
  (:require [clojure.string :as str])
  (:import (java.util Date Calendar)
           java.io.File))

(defn x [] :x)")

(def src-no-require
  "(ns foo.bar)\n\n(defn x [] :x)")

;; ----- add-require -----------------------------------------------------------

(deftest add-require-new-ns
  (let [r (sc/ns-edit {:source src-basic :op :add-require
                       :ns "clojure.walk" :as "walk"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) "[clojure.walk :as walk]"))))

(deftest add-require-noop-when-present
  (let [r (sc/ns-edit {:source src-basic :op :add-require
                       :ns "clojure.string" :as "str"})]
    (is (false? (:changed? r)))
    (is (re-find #"already required" (:reason r)))))

(deftest add-require-creates-clause
  (let [r (sc/ns-edit {:source src-no-require :op :add-require
                       :ns "clojure.set" :as "set"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) "(:require [clojure.set :as set])"))))

;; ----- remove-require --------------------------------------------------------

(deftest remove-require-removes-spec
  (let [r (sc/ns-edit {:source src-basic :op :remove-require
                       :ns "clojure.set"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) "clojure.set")))))

(deftest remove-require-noop-when-absent
  (let [r (sc/ns-edit {:source src-basic :op :remove-require
                       :ns "no.such.ns"})]
    (is (false? (:changed? r)))))

(deftest remove-require-drops-empty-clause
  (let [r (sc/ns-edit {:source "(ns d (:require [a.b :as b]))\n\n(defn f [] :x)\n"
                       :op :remove-require :ns "a.b"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) ":require")))
    (is (str/includes? (:new-content r) "(ns d)"))))

(deftest remove-require-keeps-clause-with-siblings
  (let [r (sc/ns-edit {:source "(ns d (:require [a.b :as b]\n                 [c.d :as e]))\n"
                       :op :remove-require :ns "a.b"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) "[c.d :as e]"))
    (is (str/includes? (:new-content r) ":require"))))

;; ----- rename-require --------------------------------------------------------

(deftest rename-require-changes-ns-and-alias
  (let [r (sc/ns-edit {:source src-basic :op :rename-require
                       :ns "clojure.set" :new-ns "clojure.set2" :new-as "s2"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) "[clojure.set2 :as s2]"))
    (is (not (str/includes? (:new-content r) "clojure.set :as set"))))) ; old gone

(deftest rename-require-error-when-absent
  (let [r (sc/ns-edit {:source src-basic :op :rename-require
                       :ns "no.such" :new-ns "x"})]
    (is (:error r))))

;; ----- add-refer / remove-refer ---------------------------------------------

(deftest add-refer-adds-symbol
  (let [r (sc/ns-edit {:source src-basic :op :add-refer
                       :ns "clojure.string" :symbol "trim"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) ":refer [trim]"))))

(deftest add-refer-noop-when-present
  (let [step1 (sc/ns-edit {:source src-basic :op :add-refer
                           :ns "clojure.string" :symbol "trim"})
        step2 (sc/ns-edit {:source (:new-content step1) :op :add-refer
                           :ns "clojure.string" :symbol "trim"})]
    (is (false? (:changed? step2)))))

(deftest remove-refer-drops-symbol-and-clears-empty
  (let [s1 (sc/ns-edit {:source src-basic :op :add-refer
                        :ns "clojure.string" :symbol "trim"})
        s2 (sc/ns-edit {:source (:new-content s1) :op :remove-refer
                        :ns "clojure.string" :symbol "trim"})]
    (is (:changed? s2))
    (is (not (str/includes? (:new-content s2) ":refer")))))

(deftest add-refer-accepts-refer-vec
  (let [r (sc/ns-edit {:source src-basic :op :add-refer
                       :ns "clojure.string" :refer ["trim" "join"]})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) ":refer [trim join]"))))

(deftest remove-refer-accepts-refer-vec
  (let [s1 (sc/ns-edit {:source src-basic :op :add-refer
                        :ns "clojure.string" :refer ["trim" "join" "split"]})
        s2 (sc/ns-edit {:source (:new-content s1) :op :remove-refer
                        :ns "clojure.string" :refer ["trim" "split"]})]
    (is (:changed? s2))
    (is (str/includes? (:new-content s2) ":refer [join]"))))

;; ----- add-import / remove-import -------------------------------------------

(deftest add-import-creates-clause
  (let [r (sc/ns-edit {:source src-basic :op :add-import
                       :class "java.util.Date"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) "[java.util Date]"))))

(deftest add-import-appends-to-existing
  (let [r (sc/ns-edit {:source src-with-import :op :add-import
                       :class "java.util.UUID"})]
    (is (:changed? r))
    (is (str/includes? (:new-content r) "UUID"))))

(deftest add-import-noop-when-present
  (let [r (sc/ns-edit {:source src-with-import :op :add-import
                       :class "java.io.File"})]
    (is (false? (:changed? r)))))

(deftest remove-import-token-form
  (let [r (sc/ns-edit {:source src-with-import :op :remove-import
                       :class "java.io.File"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) "java.io.File")))))

(deftest remove-import-from-pkg-list
  (let [r (sc/ns-edit {:source src-with-import :op :remove-import
                       :class "java.util.Calendar"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) "Calendar")))
    (is (str/includes? (:new-content r) "Date"))))

(def src-vector-import
  "(ns foo.bar
  (:import [java.time LocalDate ZoneId]
           [java.util Date UUID]))

(defn x [] :x)")

(deftest remove-import-from-vector-group-fq
  (let [r (sc/ns-edit {:source src-vector-import :op :remove-import
                       :class "java.time.LocalDate"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) "LocalDate")))
    (is (str/includes? (:new-content r) "[java.time ZoneId]"))
    (is (str/includes? (:new-content r) "[java.util Date UUID]"))))

(deftest remove-import-from-vector-group-bare
  (let [r (sc/ns-edit {:source src-vector-import :op :remove-import
                       :class "LocalDate"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) "LocalDate")))
    (is (str/includes? (:new-content r) "ZoneId"))))

(deftest remove-import-drops-empty-group
  (let [src "(ns foo.bar\n  (:import [java.io File]\n           [java.util Date]))\n\n(defn x [] :x)"
        r   (sc/ns-edit {:source src :op :remove-import :class "File"})]
    (is (:changed? r))
    (is (not (str/includes? (:new-content r) "java.io")))
    (is (str/includes? (:new-content r) "[java.util Date]"))))

(deftest remove-import-noop-when-class-absent
  (let [r (sc/ns-edit {:source src-vector-import :op :remove-import
                       :class "NoSuchClass"})]
    (is (false? (:changed? r)))))

;; ----- error paths -----------------------------------------------------------

(deftest unknown-op-returns-error
  (let [r (sc/ns-edit {:source src-basic :op :bogus :ns "x"})]
    (is (:error r))))

(deftest missing-op-returns-error
  (let [r (sc/ns-edit {:source src-basic})]
    (is (:error r))))

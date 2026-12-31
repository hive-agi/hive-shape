;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse-property-test
  "Property-based tests for structural analysis via rewrite-clj.

   Uses hive-test generators and property macros to verify algebraic
   properties: totality, invariant preservation, roundtrip, idempotency."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-test.properties :as props]
            [hive-shape.parse :as parse]))

;; =============================================================================
;; Domain Generators — Clojure source strings
;; =============================================================================

(def gen-fn-name
  "Generator for valid Clojure function names."
  (gen/fmap #(str "fn-" %) (gen/choose 1 9999)))

(def gen-args
  "Generator for an argument vector."
  (gen/let [n (gen/choose 0 5)]
    (mapv #(str "arg" %) (range n))))

(def gen-defn-form
  "Generator for a defn source string."
  (gen/let [name    gen-fn-name
            args    gen-args
            has-doc gen/boolean
            depth   (gen/choose 0 2)]
    (str "(defn " name "\n"
         (when has-doc (str "  \"Doc for " name ".\"\n"))
         "  [" (str/join " " args) "]\n"
         (apply str (repeat depth "  (let [x 1]\n"))
         "  :ok"
         (apply str (repeat depth ")"))
         ")")))

(def gen-def-form
  "Generator for a def source string."
  (gen/let [name gen-fn-name]
    (str "(def " name " {:key :val})")))

(def gen-defn-private-form
  "Generator for a defn- source string."
  (gen/let [name gen-fn-name
            args gen-args]
    (str "(defn- " name " [" (str/join " " args) "] nil)")))

(def gen-ns-form
  "Generator for a ns source string."
  (gen/let [ns-name (gen/elements ["test.alpha" "test.beta" "test.gamma" "test.delta"])]
    (str "(ns " ns-name "\n  (:require [clojure.string :as str]))")))

(def gen-source-str
  "Generator for a multi-form Clojure source string."
  (gen/let [ns-form gen-ns-form
            defns   (gen/vector gen-defn-form 1 5)
            defs    (gen/vector gen-def-form 0 2)
            privs   (gen/vector gen-defn-private-form 0 2)]
    (str/join "\n\n" (concat [ns-form] defns defs privs))))

;; =============================================================================
;; Totality Properties — functions never throw on generated input
;; =============================================================================

(props/defprop-total file-outline-total
  parse/file-outline
  gen-source-str
  {:num-tests 100 :pred map?})

(defspec extract-form-at-line-total 100
  (prop/for-all [source gen-source-str]
                (let [result (parse/extract-form-at-line source 1)]
                  ;; Can be nil or map — just must not throw
                  (or (nil? result) (map? result)))))

(props/defprop-total extract-ns-declaration-total
  parse/extract-ns-declaration
  gen-source-str
  {:num-tests 100})

(defspec find-forms-matching-total 100
  (prop/for-all [source gen-source-str]
                (let [result (parse/find-forms-matching source {:type :defn})]
                  (or (nil? result) (vector? result)))))

;; =============================================================================
;; Invariant Properties
;; =============================================================================

(defspec outline-has-ns-form 100
  (prop/for-all [source gen-source-str]
                (let [{:keys [forms]} (parse/file-outline source)]
                  (some #(= :ns (:type %)) forms))))

(defspec outline-lines-monotonic 100
  (prop/for-all [source gen-source-str]
                (let [{:keys [forms]} (parse/file-outline source)]
                  (= (map :line forms) (sort (map :line forms))))))

(defspec nesting-depth-non-negative 100
  (prop/for-all [source gen-source-str]
                (let [{:keys [forms]} (parse/file-outline source)]
                  (every? #(nat-int? (:nesting-depth %)) forms))))

(defspec let-bindings-non-negative 100
  (prop/for-all [source gen-source-str]
                (let [{:keys [forms]} (parse/file-outline source)]
                  (every? #(nat-int? (:let-bindings %)) forms))))

(defspec summary-total-consistent 100
  (prop/for-all [source gen-source-str]
                (let [{:keys [forms summary]} (parse/file-outline source)]
                  (= (:total-forms summary) (count forms)))))

(defspec extract-form-shape 100
  (prop/for-all [source gen-source-str
                 name   gen-fn-name]
                (let [result (parse/extract-form-by-name source name)]
                  (or (nil? result)
                      (and (string? (:form-str result))
                           (keyword? (:type result)))))))

;; =============================================================================
;; Roundtrip Property — extract by name succeeds for every named form in outline
;; =============================================================================

(defspec extract-roundtrip 100
  (prop/for-all [source gen-source-str]
                (let [{:keys [forms]} (parse/file-outline source)]
                  (every? (fn [form]
                            (if (:name form)
                              (some? (parse/extract-form-by-name source (:name form)))
                              true))
                          forms))))

;; =============================================================================
;; Idempotency — file-outline on same input produces same output
;; =============================================================================

(defspec outline-deterministic 100
  (prop/for-all [source gen-source-str]
                (= (parse/file-outline source)
                   (parse/file-outline source))))

;; =============================================================================
;; Diff Properties
;; =============================================================================

(defspec diff-identity 50
  (prop/for-all [source gen-source-str]
                (let [{:keys [added removed changed]} (parse/forms-diff source source)]
                  (and (empty? added)
                       (empty? removed)
                       (empty? changed)))))

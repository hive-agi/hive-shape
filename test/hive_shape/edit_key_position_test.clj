;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.edit-key-position-test
  "Contract: an inline splice coordinate that lands on a map literal's KEY is
   REFUSED with :reason :key-position, and the refusal names the key plus the
   value coordinate the caller almost certainly meant. Value-position and
   non-map coordinates still splice, and a successful splice reports the source
   of the node it overwrote as :old-sub-str."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-shape.core :as sc]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-registry
  "Line map: `(def reg` 1, `{:alpha` 2, `:beta` 3, `:gamma` 4.
   Cols: keys at 4, values at 11."
  (str "(def reg\n"
       "  {:alpha [:map [:a :int]]\n"
       "   :beta  [:map [:b :int]]\n"
       "   :gamma [:map [:c :int]]})\n"))

(def ^:private src-vector
  (str "(def xs\n"
       "  [:alpha :beta :gamma])\n"))

(defn- splice
  [source line col body]
  (sc/splice-sexp-at {:source source :target-line line :target-col col
                      :new-body body}))

;; =============================================================================
;; k1 — the refusal
;; =============================================================================

(deftest key-position-splice-is-refused
  (let [res (splice src-registry 3 4 "[:map [:b :string]]")]
    (testing "refused, not silently applied"
      (is (= :key-position (:reason res)))
      (is (nil? (:new-content res)))
      (is (string? (:error res))))
    (testing "the refusal names the clobbered key"
      (is (= ":beta" (:key res)))
      (is (str/includes? (:error res) ":beta")))
    (testing "and hands back the coordinate the caller meant"
      (is (= {:target-line 3 :target-col 11} (:value-target res))))))

(deftest refusal-holds-for-every-key-in-the-map
  (doseq [[line k] [[2 ":alpha"] [3 ":beta"] [4 ":gamma"]]]
    (let [res (splice src-registry line 4 "{:replacement true}")]
      (is (= :key-position (:reason res)) (str "line " line))
      (is (= k (:key res)) (str "line " line)))))

(deftest a-trailing-key-with-no-value-is-still-refused
  (testing "a map mid-edit has no value sibling; the guard must not need one"
    (let [res (splice "(def m\n  {:only})\n" 2 4 ":other")]
      (is (= :key-position (:reason res)))
      (is (= ":only" (:key res)))
      (is (nil? (:value-target res))))))

;; =============================================================================
;; k2 — the guard is narrow: values, vectors and whole forms still splice
;; =============================================================================

(deftest value-position-still-splices
  (let [res (splice src-registry 3 11 "[:map [:b :string]]")]
    (is (nil? (:error res)))
    (is (str/includes? (:new-content res) ":beta  [:map [:b :string]]"))
    (testing "the key survives untouched"
      (is (str/includes? (:new-content res) ":alpha"))
      (is (str/includes? (:new-content res) ":gamma")))))

(deftest even-indexed-vector-elements-are-not-keys
  (testing "index parity only means key-position inside a :map"
    (let [res (splice src-vector 2 4 ":omega")]
      (is (nil? (:error res)))
      (is (str/includes? (:new-content res) "[:omega :beta :gamma]")))))

(deftest the-map-itself-is-not-a-key
  (testing "targeting the enclosing map literal is a value replacement"
    (let [res (splice src-registry 2 3 "{:only [:map]}")]
      (is (nil? (:error res)))
      (is (str/includes? (:new-content res) "{:only [:map]}")))))

;; =============================================================================
;; k3 — the echo that would have surfaced the clobber
;; =============================================================================

(deftest a-successful-splice-reports-what-it-overwrote
  (let [res (splice src-registry 3 11 "[:map [:b :string]]")]
    (is (= "[:map [:b :int]]" (:old-sub-str res)))
    (is (= "[:map [:b :string]]" (:new-sub-str res)))))

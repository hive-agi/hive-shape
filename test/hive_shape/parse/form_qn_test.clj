;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.form-qn-test
  "form-qn is the ONE place the ns/name fallback is spelled.

   hive-carto.cartography.scan.digest/form->qn carried its own copy of
   `(or (primary-form-address ns form) (str ns \"/\" (:name form)))`, and
   artisan/apply/propagation had drifted to a hand-rolled `(str ns \"/\" name)`
   with no primary-address branch at all. Two spellings of one address is how a
   qn stops matching the KG entry it was minted for, so the fallback belongs to
   the library that owns the address, not to each caller.

   What is asserted here is TOTALITY plus AGREEMENT: form-qn never answers nil,
   and whenever primary-form-address has an answer, form-qn is that answer."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse :as parse]
            [hive-shape.parse.forms :as forms]
            [clojure.string :as str]))

(def ^:private outlined
  "Forms as file-outline emits them, one per addressing regime."
  [{:label "a plain defn"
    :form  {:type :defn :name "handle" :private? false}}
   {:label "a private defn"
    :form  {:type :defn- :name "helper" :private? true}}
   {:label "a defmethod, which carries a dispatch"
    :form  {:type :defmethod :name "render" :dispatch ":html"}}
   {:label "a def"
    :form  {:type :def :name "config"}}
   {:label "a form type nothing special is registered for"
    :form  {:type :deftest :name "round-trips"}}])

(deftest form-qn-agrees-with-the-primary-address-whenever-there-is-one
  (doseq [{:keys [label form]} outlined]
    (testing label
      (let [primary (forms/primary-form-address "acme.core" form)
            qn      (forms/form-qn "acme.core" form)]
        (is (string? qn) "form-qn is total: every outlined form gets a name")
        (if primary
          (is (= primary qn)
              "form-qn must not invent a spelling the address layer already has")
          (is (= (str "acme.core/" (:name form)) qn)
              "and falls back to ns/name only when there is no primary address"))))))

(deftest the-fallback-is-reached-only-when-a-form-has-no-name
  ;; Measured 2026-08-31, not assumed: an UNREGISTERED head does not reach the
  ;; fallback. The anchor layer still addresses it, by its typed spelling.
  (testing "an unregistered head is addressed, typed, by the anchor layer"
    (let [form {:type :unknown-head :name "orphan"}]
      (is (= "acme.core/unknown-head:orphan"
             (forms/primary-form-address "acme.core" form)))
      (is (= "acme.core/unknown-head:orphan" (forms/form-qn "acme.core" form))
          "form-qn passes the typed address through untouched")))
  (testing "the fallback is reached exactly when the form carries no :name"
    (doseq [form [{:type :comment} {:type :defn} {:type :defn :name nil} {} nil]]
      (testing (pr-str form)
        (is (nil? (forms/primary-form-address "acme.core" form)))
        (is (= "acme.core/" (forms/form-qn "acme.core" form))
            "DEGENERATE but total: a nameless form yields the bare ns prefix.
             This is the behaviour hive-carto's own copy of the fallback has
             today, reproduced deliberately so the move changes no qn. See the
             follow-up card before tightening it: a qn is a KG identity, and
             changing this spelling orphans every edge minted under it")))))

(deftest the-facade-re-exports-the-same-function
  (is (= (forms/form-qn "acme.core" {:type :defn :name "handle"})
         (parse/form-qn "acme.core" {:type :defn :name "handle"}))))

(defspec form-qn-is-total-over-arbitrary-outlined-forms 200
  (prop/for-all [ns-name (gen/not-empty gen/string-alphanumeric)
                 nm      (gen/one-of [(gen/not-empty gen/string-alphanumeric)
                                      (gen/return nil)])
                 t       (gen/elements [:defn :defn- :def :defmethod :deftest
                                        :defprotocol :unknown-head])]
    (let [qn (forms/form-qn ns-name (cond-> {:type t} nm (assoc :name nm)))]
      (and (string? qn)
           (not (str/blank? qn))
           (str/starts-with? qn ns-name)))))

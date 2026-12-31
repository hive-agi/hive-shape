;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape.parse.addressable-handles-test
  "Contracts for index handles and semantic form addresses."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as forms]))

(def ^:private src
  (str "(ns demo.subs\n  (:require [re-frame.core :as rf]))\n"
       "(defn helper [x] x)\n"
       "(def answer 42)\n"
       "(rf/reg-sub :items (fn [db _] (:items db)))\n"
       "(rf/reg-event-db ::open-modal (fn [db _] db))\n"
       "(s/def ::parcela int?)\n"
       "(defevent ::baz {:a 1})\n"
       "(println \"names nothing\")\n"))

(deftest handles-cover-every-naming-path
  (let [handles (forms/addressable-handles src)]
    (testing "def-like heads"
      (is (contains? handles [:defn "helper"]))
      (is (contains? handles [:def "answer"])))
    (testing "keyword-registered call forms are addressable by head + keyword"
      (is (contains? handles [:reg-sub "items"]))
      (is (contains? handles [:reg-event-db "open-modal"]))
      (is (contains? handles [:def "parcela"]) "namespaced s/def head")
      (is (contains? handles [:defevent "baz"])))
    (testing "the ns form is addressable despite file-outline hoisting its name"
      (is (contains? handles [:ns "demo.subs"])))
    (testing "a call that names nothing is NOT addressable"
      (is (not-any? #(= :println (first %)) handles)))))

(deftest semantic-address-space-is-derived-from-forms
  (let [addresses (forms/addressable-anchors src)]
    (testing "ordinary names have short, qualified, and uniform type:name forms"
      (is (contains? addresses (anchor/parse-anchor "helper")))
      (is (contains? addresses (anchor/parse-anchor "demo.subs/helper")))
      (is (contains? addresses (anchor/parse-anchor "demo.subs/defn:helper"))))
    (testing "keyword registrations use the same type:name rule"
      (is (contains? addresses (anchor/parse-anchor "demo.subs/reg-sub:items")))
      (is (= :reg-sub
             (:type (forms/resolve-addressable-form
                     src "demo.subs/reg-sub:items")))))
    (testing "namespace convenience is emitted by the ns form policy"
      (is (contains? addresses (anchor/parse-anchor "demo.subs/ns"))))))

(deftest preferred-address-policy-is-shared
  (let [{:keys [ns forms]} (forms/file-outline src)
        by-type (fn [type]
                  (some #(when (= type (:type %)) %) forms))]
    (is (= "demo.subs/ns"
           (forms/primary-form-address ns (by-type :ns))))
    (is (= "demo.subs/helper"
           (forms/primary-form-address ns (by-type :defn))))
    (is (= "demo.subs/reg-sub:items"
           (forms/primary-form-address ns (by-type :reg-sub))))
    (is (= "demo.subs/defevent:baz"
           (forms/primary-form-address ns (by-type :defevent)))))
  (let [source (str "(ns payments)\n"
                    "(defmulti price :kind)\n"
                    "(defmethod price :premium [_] 2)\n"
                    "(defprotocol Processor (pay [this]))\n")
        {:keys [ns forms]} (forms/file-outline source)
        method (some #(when (= :defmethod (:type %)) %) forms)
        member (first (forms/protocol-method-forms source))]
    (is (= "payments/price::premium"
           (forms/primary-form-address ns method)))
    (is (= "payments/Processor::pay"
           (forms/primary-form-address ns member)))))

(deftest a-defmethod-is-owned-by-the-extending-namespace
  (let [source  (str "(ns ext.core (:require [base.core :as base]))\n"
                     "(defmethod base/run :carto [_] :old)\n"
                     "(defmethod base/run :other [_] :other)\n")
        {:keys [ns forms]} (forms/file-outline source)
        methods (filter #(= :defmethod (:type %)) forms)]
    (testing "the multifn symbol is a reference, not the address"
      (is (= ["ext.core/run::carto" "ext.core/run::other"]
             (mapv #(forms/primary-form-address ns %) methods))))
    (testing "sibling dispatches do not collapse onto one address"
      (is (= 2 (count (into #{} (map #(forms/primary-form-address ns %))
                            methods)))))
    (testing "the extension resolves under the extender's address"
      (let [hit (forms/extract-form-by-name source "ext.core/run::carto")]
        (is (= :defmethod (:type hit)))
        (is (= 2 (:start-line hit)))))
    (testing "the spelling written on the form stays addressable too"
      (is (contains? (forms/addressable-anchors source)
                     (anchor/parse-anchor "base/run::carto"))))))

(deftest a-keyword-named-def-addresses-by-its-keyword
  (let [source  (str "(ns app.domain)\n"
                     "(s/def ::parcela int?)\n"
                     "(rf/reg-event-db ::parcela (fn [db _] db))\n"
                     "(rf/reg-sub ::parcela (fn [db _] db))\n")
        {:keys [ns forms]} (forms/file-outline source)
        address (fn [type]
                  (some #(when (= type (:type %))
                           (forms/primary-form-address ns %))
                        forms))]
    (testing "s/def is named by its keyword, not by its head"
      (is (= "app.domain/parcela" (address :def))))
    (testing "registries still keep two kinds on one keyword apart"
      (is (= "app.domain/reg-event-db:parcela" (address :reg-event-db)))
      (is (= "app.domain/reg-sub:parcela" (address :reg-sub))))))

(deftest protocol-members-publish-composed-addresses
  (let [source (str "(ns payments)\n"
                    "(defprotocol PaymentProcessor\n"
                    "  (process-payment [this amount]))\n")
        addresses (forms/addressable-anchors source)
        member    (forms/resolve-addressable-form
                   source "payments/PaymentProcessor::process-payment")]
    (is (contains? addresses
                   (anchor/parse-anchor
                    "payments/PaymentProcessor::process-payment")))
    (is (contains? addresses
                   (anchor/parse-anchor "payments/process-payment")))
    (is (= :defprotocol-method (:type member)))
    (is (= "PaymentProcessor" (:parent member)))
    (is (true? (:member? member)))))

(deftest empty-and-blank-sources
  (is (= #{} (forms/addressable-handles "")))
  (is (= #{} (forms/addressable-handles "   \n"))))

(defspec handles-never-carry-a-nil-name 100
  (prop/for-all [forms* (gen/vector
                         (gen/elements
                          ["(defn f [x] x)" "(def d 1)" "(comment :c)"
                           "(rf/reg-sub :s (fn [_ _] nil))" "(println :p)"
                           "(when true (defprotocol IG (g [this])))"])
                         0 6)]
    (let [src* (apply str "(ns t.n)\n" (interpose "\n" forms*))]
      (every? (fn [[t n]] (and (keyword? t) (string? n)))
              (forms/addressable-handles src*)))))

;; ── the (ns ...) form is addressable ────────

(def ^:private ns-src
  (str "(ns demo.subs\n  \"Doc.\"\n  (:require [re-frame.core :as rf]))\n"
       "(defn helper [x] x)\n"))

(deftest ns-form-is-extractable-by-name
  (testing "by the namespace name itself"
    (let [hit (forms/extract-form-by-name ns-src "demo.subs")]
      (is (some? hit) "the ns form used to be the one unaddressable top-level form")
      (is (= :ns (:type hit)))
      (is (= "demo.subs" (:name hit)))
      (is (= 1 (:start-line hit)))
      (is (= 3 (:end-line hit)))
      (is (str/starts-with? (:form-str hit) "(ns demo.subs"))))
  (testing "by the explicit <ns>/ns spelling"
    (is (= (forms/extract-form-by-name ns-src "demo.subs")
           (forms/extract-form-by-name ns-src "demo.subs/ns"))))
  (testing "ordinary forms still resolve, and a miss is still nil"
    (is (= :defn (:type (forms/extract-form-by-name ns-src "helper"))))
    (is (nil? (forms/extract-form-by-name ns-src "nope")))))

(deftest real-form-named-ns-wins-over-the-ns-form
  (let [src "(ns demo.core)\n(def ns \"shadowing name\")\n"
        hit (forms/extract-form-by-name src "ns")]
    (is (= :def (:type hit))
        "the ns-form clause resolves LAST, so it must not shadow a real form")
    (is (= 2 (:start-line hit)))))

(deftest source-without-ns-form
  (is (nil? (forms/extract-form-by-name "(defn f [x] x)\n" "whatever.ns"))))

;; ── the ns form is an ORDINARY named form ───

(deftest ns-form-is-named-in-the-outline
  (testing "it names itself in 2nd position like a def does"
    (let [{:keys [ns forms]} (forms/file-outline ns-src)
          ns-entry (first (filter #(= :ns (:type %)) forms))]
      (is (= "demo.subs" (:name ns-entry))
          "was nil — the one top-level form every consumer had to special-case")
      (is (= "demo.subs" ns)
          ":ns is now a projection of that name, not a second source of truth")))
  (testing "(in-ns 'foo.bar) names a namespace too — the quote is not part of the name"
    (let [{:keys [ns forms]} (forms/file-outline "(in-ns 'foo.bar)\n(def x 1)\n")
          ns-entry (first (filter #(= :ns (:type %)) forms))]
      (is (= "foo.bar" (:name ns-entry)))
      (is (= "foo.bar" ns))
      (is (contains? (forms/addressable-handles "(in-ns 'foo.bar)\n") [:ns "foo.bar"]))))
  (testing "an ns head that names nothing stays nameless and unaddressable"
    (let [handles (forms/addressable-handles "(ns)\n")]
      (is (not-any? #(= :ns (first %)) handles)))))

(deftest ns-form-needs-no-special-case-to-be-addressable
  (testing "the plain by-name pass finds it — no ns-specific clause involved"
    (let [hit (forms/extract-form-by-name ns-src "demo.subs")]
      (is (= :ns (:type hit)))
      (is (= "demo.subs" (:name hit)))))
  (testing "a docstring-only ns form still resolves"
    (let [src "(ns solo.core \"Just a doc.\")\n"
          hit (forms/extract-form-by-name src "solo.core")]
      (is (= :ns (:type hit)))
      (is (= 1 (:start-line hit))))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape.parse.primary-address-contract-test
  "Schema-driven + mutation coverage for `primary-form-address`, the projection
   every consumer keys its index by.

   hive-shape OWNS these contracts. They were previously pinned only downstream
   in hive-carto's suite, so a change here surfaced as a mysterious failure in
   another repo. Pinned at the owner:

     1. A defmethod is addressed by the namespace that EXTENDS the multimethod.
        The symbol written on the form (`base/run`, possibly an alias) names
        what is being extended; it is a reference, not an address. Addressing by
        it produces an address resolving to another namespace's file.

     2. A keyword-named `def` — the namespaced `s/def` shape — is named by its
        keyword (`ns/parcela`), not head-qualified (`ns/def:parcela`).
        `tokens/def-form?` already documents namespaced heads as naming by
        keyword; this pins that the address layer agrees.

     3. Registration heads (`reg-sub`, `reg-event-db`, `defevent`) DO stay
        head-qualified, so two registries never collapse on one keyword. This is
        the contract rule 2 must not erode."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-schemas.test :as schemas-test]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.forms :as forms]
            [hive-test.mutation :as mut]))

;; ── 1. a defmethod belongs to its extender ──────────────────────────────────

(def DefmethodAddressInput
  [:cat
   [:enum "ext.core" "plugin.layer" "payments"]
   [:map
    [:type [:enum :defmethod]]
    [:name [:enum "run" "base/run" "base.core/run"]]
    [:dispatch [:enum ":carto" "::carto" ":cmd/create" ":default"]]]])

(defn- expected-defmethod-address
  "Reference projection: extending namespace + unqualified multifn name +
   canonical dispatch. Written without the anchor API on purpose."
  [[ns-name {:keys [name dispatch]}]]
  (str ns-name "/"
       (last (str/split name #"/"))
       "::"
       (-> dispatch str/trim (str/replace #"^\"|\"$" "") (str/replace #"^:+" ""))))

(schemas-test/deftrifecta-from-schema defmethod-address-contract
  hive-shape.parse.forms/primary-form-address
  {:in       DefmethodAddressInput
   :out      [:string {:min 1}]
   :rel      (fn [input output] (= (expected-defmethod-address input) output))
   :mutation false
   :num-tests 60})

(mut/deftest-mutations defmethod-address-mutants-caught
  hive-shape.parse.forms/primary-form-address
  [["the multifn's namespace owns the extension (the pre-0.2.46 defect)"
    (fn [_ns form]
      (str (or (namespace (symbol (:name form))) "base")
           "/" (last (str/split (:name form) #"/"))
           "::" (str/replace (:dispatch form) #"^:+" "")))]
   ["the alias written on the form leaks into the address"
    (fn [ns-name form]
      (str ns-name "/" (:name form)
           "::" (str/replace (:dispatch form) #"^:+" "")))]
   ["the dispatch is dropped, collapsing sibling extensions"
    (fn [ns-name form]
      (str ns-name "/" (last (str/split (:name form) #"/"))))]]
  (fn []
    (is (= "ext.core/run::carto"
           (forms/primary-form-address
            "ext.core" {:type :defmethod :name "base/run" :dispatch ":carto"})))
    (is (= "plugin.layer/run::cmd/create"
           (forms/primary-form-address
            "plugin.layer"
            {:type :defmethod :name "base.core/run" :dispatch ":cmd/create"})))))

(defspec an-extension-address-is-always-owned-by-the-extending-ns 200
  (prop/for-all [ns*  (gen/elements ["ext.core" "plugin.layer" "a.b"])
                 nm   (gen/elements ["run" "base/run" "base.core/run"])
                 disc (gen/elements [":carto" ":other" ":cmd/create"])]
    (let [addr (forms/primary-form-address
                ns* {:type :defmethod :name nm :dispatch disc})]
      (and (str/starts-with? addr (str ns* "/"))
           ;; the multifn's own namespace never appears as the owner
           (= ns* (anchor/anchor->ns (anchor/parse-anchor addr)))
           (some? (anchor/anchor->discriminator (anchor/parse-anchor addr)))))))

;; ── 2 + 3. keyword-named def vs keyword-named registry ──────────────────────

(defn- address-of-type
  [source type]
  (let [{:keys [ns forms]} (forms/file-outline source)]
    (some #(when (= type (:type %)) (forms/primary-form-address ns %)) forms)))

(defspec a-keyword-named-def-is-named-by-its-keyword-registries-are-not 150
  (prop/for-all [nm (gen/elements ["parcela" "user-id" "total"])]
    (let [src (str "(ns app.domain)\n"
                   "(s/def ::" nm " int?)\n"
                   "(rf/reg-event-db ::" nm " (fn [db _] db))\n"
                   "(rf/reg-sub ::" nm " (fn [db _] db))\n")]
      (and (= (str "app.domain/" nm)               (address-of-type src :def))
           (= (str "app.domain/reg-event-db:" nm)  (address-of-type src :reg-event-db))
           (= (str "app.domain/reg-sub:" nm)       (address-of-type src :reg-sub))))))

(deftest one-keyword-two-registries-never-collapse
  (testing "the property head-qualification exists to protect"
    (let [src (str "(ns a.b)\n"
                   "(rf/reg-event-db ::k (fn [db _] db))\n"
                   "(rf/reg-sub ::k (fn [db _] db))\n")]
      (is (not= (address-of-type src :reg-event-db)
                (address-of-type src :reg-sub))))))

(deftest a-def-prefixed-symbol-head-keeps-its-plain-name
  (testing "defspec/deftest name by symbol, so they are not head-qualified"
    (let [src "(ns my.prop-test)\n(defspec round-trips 50 true)\n(deftest a-unit (is true))\n"]
      (is (= "my.prop-test/round-trips" (address-of-type src :defspec)))
      (is (= "my.prop-test/a-unit" (address-of-type src :deftest))))))

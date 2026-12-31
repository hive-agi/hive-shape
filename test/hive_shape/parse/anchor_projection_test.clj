;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape.parse.anchor-projection-test
  "The two local-name projections are NOT interchangeable, and picking the wrong
   one is silent.

     anchor->short-name    ns/fn::disp -> fn            (discriminator DROPPED)
     unqualified-anchor    ns/fn::disp -> fn::disp      (discriminator KEPT)

   A caller that wants 'the form's local name' wants the second: sibling
   defmethods share a short name and differ only by discriminator, so the first
   collapses them onto one string. A caller that wants 'the multifn being
   extended' wants the first. Both are correct functions; only the choice is
   wrong, and no arity or type error marks it.

   These properties exist because that choice was made wrongly in hive-carto and
   only one pinned assertion caught it."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse.anchor :as anchor]))

(def ^:private gen-ns
  (gen/elements ["a" "a.b" "my.app.core" "ext.core" "payment-flow.auth"]))

(def ^:private gen-name
  (gen/elements ["run" "calc" "alpha" "handle-method" "->Record"]))

;; nil = no dispatch; the slash-bearing entries are the ones a naive
;; last-slash split mis-parses.
(def ^:private gen-discriminator
  (gen/elements [nil "carto" "premium" "default" "cmd/create" "tools/call"]))

(defn- qn-of [ns* nm disc]
  (str ns* "/" nm (when disc (str "::" disc))))

(defn- unqualified-of [qn]
  (some-> (anchor/parse-anchor qn)
          anchor/unqualified-anchor
          anchor/anchor->string))

(defspec unqualified-keeps-the-discriminator-and-short-name-drops-it 300
  (prop/for-all [ns* gen-ns nm gen-name disc gen-discriminator]
    (let [qn (qn-of ns* nm disc)]
      (and (= nm (anchor/->short-name qn))
           (= (str nm (when disc (str "::" disc))) (unqualified-of qn))))))

(defspec a-qn-is-its-namespace-plus-its-unqualified-projection 300
  (prop/for-all [ns* gen-ns nm gen-name disc gen-discriminator]
    (let [qn (qn-of ns* nm disc)]
      (= qn (str ns* "/" (unqualified-of qn))))))

(defspec the-unqualified-projection-is-idempotent 200
  (prop/for-all [ns* gen-ns nm gen-name disc gen-discriminator]
    (let [once (unqualified-of (qn-of ns* nm disc))]
      (= once (unqualified-of once)))))

(defspec neither-projection-ever-yields-a-blank 300
  (prop/for-all [ns* gen-ns nm gen-name disc gen-discriminator]
    (let [qn (qn-of ns* nm disc)]
      (and (not (str/blank? (anchor/->short-name qn)))
           (not (str/blank? (unqualified-of qn)))))))

(defspec sibling-dispatches-keep-distinct-unqualified-names 200
  (prop/for-all [ns* gen-ns nm gen-name
                 d1 (gen/elements ["carto" "premium" "cmd/create"])
                 d2 (gen/elements ["other" "basic" "cmd/delete"])]
    ;; The property the short-name projection violates: two extensions of one
    ;; multifn must not share a local name.
    (not= (unqualified-of (qn-of ns* nm d1))
          (unqualified-of (qn-of ns* nm d2)))))

(deftest a-slash-bearing-dispatch-defeats-a-last-slash-split
  (testing "the case that motivates parsing instead of splitting"
    (let [qn "ext.core/run::cmd/create"]
      (is (= "run::cmd/create" (unqualified-of qn))
          "the namespace goes, the whole dispatch stays")
      (is (= "run" (anchor/->short-name qn))
          "short-name reaches the multifn name, discriminator and all, dropped")
      (is (= "create" (peek (str/split qn #"/")))
          "a last-slash split returns DISPATCH TEXT — this is the bug the
           anchor grammar exists to prevent, pinned here so it stays visible"))))

(deftest degenerate-inputs-are-total
  (testing "neither projection throws on nil, blank or namespace-free input"
    (doseq [qn [nil "" "   " "plain" "plain::disp"]]
      (is (or (nil? (anchor/->short-name qn)) (string? (anchor/->short-name qn))))
      (is (or (nil? (unqualified-of qn)) (string? (unqualified-of qn))))))
  (testing "a namespace-free qn is already its own local name"
    (is (= "plain" (unqualified-of "plain")))
    (is (= "plain::disp" (unqualified-of "plain::disp")))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.kind-test
  "The classifier is OPEN, and the load-bearing test is the last one:
   `a-new-syntax-family-is-two-registrations-and-no-edits`.

   Everything else here is the supporting contract. That one is the claim: a
   consumer adds a family without touching hive-shape source, and an existing
   family keeps classifying exactly as before while it does (OCP, and LSP for
   the families already there).

   Before this namespace the decision lived in a `cond` inside syntax-kind's
   own dispatch fn, so the multimethod was open at the tail and closed at the
   head: you could add a method and nothing could ever reach it. That is the
   regression this suite exists to catch."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.address :as address]
            [hive-shape.parse.kind :as kind]
            [clojure.set :as set]))

(defn- restoring-rules
  [f]
  (try (f) (finally (kind/reset-rules!))))

(use-fixtures :each restoring-rules)

(defn- node
  "A classification input for the first form of `source`."
  ([source] (node source nil))
  ([source semantic-form]
   {:zloc (z/of-string source {:track-position? true})
    :semantic-form semantic-form}))

;; ---------------------------------------------------------------------------
;; The built-in chain reproduces what the cond decided
;; ---------------------------------------------------------------------------

(deftest built-in-families-classify-as-they-always-did
  (testing "each family, by the input that used to select its cond branch"
    (is (= :list       (kind/classify (node "(defn f [x] x)"))))
    (is (= :collection (kind/classify (node "[1 2 3]"))))
    (is (= :collection (kind/classify (node "{:a 1}"))))
    (is (= :collection (kind/classify (node "#{1 2}"))))
    (is (= :reader     (kind/classify (node "'sym"))))
    (is (= :reader     (kind/classify (node "@a"))))
    (is (= :reader     (kind/classify (node "#'v"))))
    (is (= :literal    (kind/classify (node "42"))))
    (is (= :literal    (kind/classify (node "\"s\""))))
    (is (= :literal    (kind/classify (node ":kw")))))
  (testing "ORDER: a semantic projection beats the tag the node also has"
    (is (= :list     (kind/classify (node "(my.dsl/defroute ::x)"))))
    (is (= :semantic (kind/classify (node "(my.dsl/defroute ::x)" {:type :defroute})))
        "semantic is first in the chain, so it wins over the :list tag")))

(deftest a-comment-is-its-own-family-through-the-real-walk
  ;; NOT via the `node` helper: z/of-string skips comment nodes entirely, so a
  ;; hand-built zloc can never reach the :comment rule. Only the walk that
  ;; addressable-syntax performs yields one, which is exactly why the assertion
  ;; belongs at that level.
  (let [kinds (->> (address/addressable-syntax ";; hello\n(def a 1)")
                   (map (comp :adt/variant :kind))
                   set)]
    (is (contains? kinds :form-kind/comment))
    (is (contains? kinds :form-kind/declaration)
        "and the def alongside it still classifies as it did")))

(deftest list-is-not-a-collection-because-list-votes-first
  (testing "the tag sets are disjoint by construction, not by luck"
    (is (not (contains? kind/collection-tags :list))
        "the old cond relied on :list being TESTED first while the set still
         contained it; the set now means what it says")
    (is (empty? (set/intersection kind/collection-tags kind/reader-tags)))))

;; ---------------------------------------------------------------------------
;; The chain is data, and the fold over it is pure
;; ---------------------------------------------------------------------------

(deftest the-chain-is-ordered-data-and-classify-with-is-pure
  (let [chain (kind/rules)]
    (testing "sorted by :kind-rule/order, semantic first and literal last"
      (is (= [:semantic :comment :list :collection :reader :literal]
             (mapv :kind-rule/id chain)))
      (is (= (sort (map :kind-rule/order chain))
             (map :kind-rule/order chain))))
    (testing "classify-with takes the chain as an ARGUMENT, touching no state"
      (is (= :list (kind/classify-with chain (node "(f)")))))
    (testing "a chain with no catch-all abstains rather than guessing"
      (let [narrow (filterv #(= :list (:kind-rule/id %)) chain)]
        (is (= :list (kind/classify-with narrow (node "(f)"))))
        (is (nil? (kind/classify-with narrow (node "42"))))))))

(deftest classify-is-total-and-says-so-loudly
  (testing "removing the catch-all makes classify THROW, not answer wrong"
    (kind/unregister-rule! :literal)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No kind rule claimed"
                          (kind/classify (node "42"))))
    (testing "and a family that still has a rule is unaffected"
      (is (= :list (kind/classify (node "(f)")))))))

(deftest a-rule-is-validated-before-it-can-poison-the-chain
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a keyword"
                        (kind/register-rule! {:kind-rule/id "str"
                                              :kind-rule/order 1
                                              :kind-rule/match? (constantly true)})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be a function"
                        (kind/register-rule! {:kind-rule/id :x
                                              :kind-rule/order 1
                                              :kind-rule/match? :not-a-fn})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"must be an integer"
                        (kind/register-rule! {:kind-rule/id :x
                                              :kind-rule/order :first
                                              :kind-rule/match? (constantly true)})))
  (is (= [:semantic :comment :list :collection :reader :literal]
         (mapv :kind-rule/id (kind/rules)))
      "a refused rule leaves the chain untouched"))

(deftest re-registering-an-id-replaces-rather-than-stacks
  (let [before (count (kind/rules))]
    (kind/register-rule! {:kind-rule/id :list :kind-rule/order 300
                          :kind-rule/match? (constantly false)})
    (kind/register-rule! {:kind-rule/id :list :kind-rule/order 300
                          :kind-rule/match? (constantly false)})
    (is (= before (count (kind/rules)))
        "a namespace reloading its registration must not stack duplicates")))

;; ---------------------------------------------------------------------------
;; The claim
;; ---------------------------------------------------------------------------

(deftest a-new-syntax-family-is-two-registrations-and-no-edits
  ;; A consumer wants regex literals to stop being lumped in with :literal. It
  ;; registers a rule and a defmethod. No hive-shape source is touched.
  (testing "before registering, a regex is just a literal"
    (is (= :literal (kind/classify (node "#\"ab+\"")))))
  (kind/register-rule!
   {:kind-rule/id     ::regex
    ;; ahead of :literal (1000), behind every structural family
    :kind-rule/order  900
    :kind-rule/match? (fn [{:keys [zloc]}]
                        (and zloc (= :regex (z/tag zloc))))})
  (defmethod address/syntax-kind ::regex
    [zloc _]
    (address/form-kind :form-kind/literal {:tag (z/tag zloc)}))
  (try
    (testing "the new family now claims the node"
      (is (= ::regex (kind/classify (node "#\"ab+\"")))))
    (testing "and the multimethod dispatches to the new method rather than
              throwing on an unknown dispatch value"
      (let [entries (address/addressable-syntax "#\"ab+\"")]
        (is (seq entries))
        (is (every? address/form-kind? (map :kind entries)))))
    (testing "every family that existed before is UNCHANGED (LSP)"
      (is (= :list       (kind/classify (node "(f)"))))
      (is (= :collection (kind/classify (node "[1]"))))
      (is (= :reader     (kind/classify (node "'s"))))
      (is (= :literal    (kind/classify (node "42"))))
      (is (contains? (->> (address/addressable-syntax ";; c\n(def a 1)")
                          (map (comp :adt/variant :kind)) set)
                     :form-kind/comment)))
    (finally
      (remove-method address/syntax-kind ::regex))))

(deftest a-consumer-can-replace-the-whole-strategy-not-just-extend-it
  ;; The DIP seam: reify IKindClassifier when the rule chain is the wrong
  ;; abstraction entirely, e.g. a parser that already knows the family.
  (let [always-literal (reify kind/IKindClassifier
                         (-classify [_ _] :literal))]
    (is (= :literal (kind/-classify always-literal (node "(defn f [])"))))
    (testing "and the record over an explicit chain is the default strategy"
      (let [c (kind/rule-chain-classifier)]
        (is (= :list (kind/-classify c (node "(defn f [])"))))))))

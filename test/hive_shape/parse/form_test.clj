(ns hive-shape.parse.form-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.parse :as parse]
            [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.form :as form]
            [hive-shape.parse.forms :as forms]))

(deftest descriptor-composes-independent-form-facets
  (let [identity   (form/form-identity :defmethod "calculate" "::premium")
        signature  (form/form-signature [{:args ["amount"]}] "Compute." false)
        source      (form/form-source
                     (form/source-span 3 8 1)
                     "(defmethod calculate ::premium [amount] amount)")
        complexity  (form/form-complexity
                     {:nesting-depth 2
                      :let-bindings 1
                      :cond-branches 3
                      :total-nodes 12
                      :interop-calls 0})
        descriptor  (form/descriptor identity signature source complexity)]
    (testing "the domain value preserves independently useful facets"
      (is (form/descriptor? descriptor))
      (is (= identity (:identity descriptor)))
      (is (= signature (:signature descriptor)))
      (is (= source (:source descriptor)))
      (is (= complexity (:complexity descriptor))))

    (testing "identity reuses the canonical Anchor abstraction"
      (is (= "calculate::premium"
             (some-> identity form/identity-anchor anchor/anchor->string))))

    (testing "flat maps exist only as the outline boundary projection"
      (is (= {:type :defmethod
              :name "calculate"
              :dispatch "::premium"
              :arities [{:args ["amount"]}]
              :docstring "Compute."
              :private? false
              :line 3
              :end-line 8
              :col 1
              :body-str "(defmethod calculate ::premium [amount] amount)"
              :nesting-depth 2
              :let-bindings 1
              :cond-branches 3
              :total-nodes 12
              :interop-calls 0}
             (form/descriptor->outline descriptor))))))

(deftest member-descriptor-composes-containment
  (let [identity   (form/form-identity :defprotocol-method "run")
        membership (form/form-membership "Runner")
        source      (form/form-source
                     (form/source-span 4 4 3)
                     "(run [this])")
        descriptor  (form/member-descriptor identity membership source)]
    (is (form/member-descriptor? descriptor))
    (is (= {:type :defprotocol-method
            :name "run"
            :parent "Runner"
            :member? true
            :line 4
            :end-line 4
            :col 3
            :body-str "(run [this])"}
           (form/project-outline descriptor)))))

(deftest protocol-methods-reuse-list-syntax-and-member-descriptors
  (let [source  (str "(defprotocol Runner\n"
                     "  \"Runs work.\"\n"
                     "  (run [this])\n"
                     "  (stop [this reason]))\n")
        methods (forms/protocol-method-forms source)
        public-keys #{:type :name :parent :member?
                      :line :col :end-line :body-str}]
    (is (= ["run" "stop"] (mapv :name methods)))
    (is (= #{"Runner"} (set (map :parent methods))))
    (is (every? :member? methods))
    (is (= ["(run [this])" "(stop [this reason])"]
           (mapv :body-str methods)))
    (is (every? #(= public-keys (set (keys %))) methods))))

(deftest protocol-method-signatures-stay-semantic
  (let [source (str "(defprotocol Runner\n"
                    "  (run \"Run one job.\" [this])\n"
                    "  (stop ([this]) ([this reason])))\n")
        descriptors (forms/protocol-method-descriptors source)
        signatures (mapv :signature descriptors)]
    (is (every? form/member-descriptor? descriptors))
    (is (= [[["this"]]
            [["this"] ["this" "reason"]]]
           (mapv (fn [signature]
                   (mapv :args (:arities signature)))
                 signatures)))
    (is (= ["Run one job." nil] (mapv :docstring signatures)))
    (is (every? (comp false? :private?) signatures))
    (is (= (forms/protocol-method-forms source)
           (mapv form/project-outline descriptors)))))

(defn- wrap-definition
  [wrapper body]
  (case wrapper
    :do      (str "(do " body ")")
    :when    (str "(when true " body ")")
    :comment (str "(comment " body ")")))

(def wrapper-kind-gen
  (gen/elements [:do :when :comment]))

(defspec nested-wrapper-descent-is-depth-independent 100
  (prop/for-all [wrappers (gen/vector wrapper-kind-gen 1 6)]
    (let [definition "(defn nested [x] x)"
          source (reduce (fn [body wrapper]
                           (wrap-definition wrapper body))
                         definition
                         wrappers)
          nested (->> (:forms (forms/file-outline source))
                      (filter #(= "nested" (:name %)))
                      (mapv (fn [outlined]
                              [(:type outlined)
                               (:name outlined)
                               (mapv :args (:arities outlined))
                               (:body-str outlined)])))]
      (= [[:defn "nested" [["x"]] definition]]
         nested))))

(deftest atomic-complexity-is-a-semantic-neutral-value
  (let [descriptor (form/descriptor
                    (form/form-identity :other)
                    (form/form-signature)
                    (form/form-source (form/source-span 1 1 1) "42")
                    form/atomic-complexity)]
    (is (= {:type :other
            :name nil
            :dispatch nil
            :arities []
            :docstring nil
            :private? false
            :line 1
            :end-line 1
            :col 1
            :body-str "42"
            :nesting-depth 0
            :let-bindings 0
            :cond-branches 0
            :total-nodes 1
            :interop-calls 0}
           (form/descriptor->outline descriptor)))))

(deftest file-outline-projects-semantic-descriptors
  (let [atomic (-> (parse/file-outline "42") :forms first)
        method (-> (parse/file-outline
                    "(defmethod calculate ::premium [amount] amount)")
                   :forms
                   first)]
    (testing "non-list forms use the atomic descriptor method"
      (is (= :other (:type atomic)))
      (is (= 1 (:total-nodes atomic)))
      (is (contains? atomic :dispatch)))

    (testing "list forms retain raw source spelling at the compatibility edge"
      (is (= :defmethod (:type method)))
      (is (= "calculate" (:name method)))
      (is (= "::premium" (:dispatch method))))))

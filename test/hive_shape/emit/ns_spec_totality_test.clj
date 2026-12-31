;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.ns-spec-totality-test
  "`spec->str` is TOTAL over a libspec map, and the ns-editing boundary is
   still what refuses source that does not parse."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.emit.ns-spec :as ns-spec]
            [hive-shape.validate :as validate]
            [rewrite-clj.zip :as z]
            [hive-shape.schema.emit-ns-spec :as ns-spec-schema]
            [malli.core :as m]))

(deftest spec->str-renders-well-formed-libspecs
  (is (= "[c.d]" (ns-spec/spec->str {:ns "c.d"})))
  (is (= "[clojure.string :as s]" (ns-spec/spec->str {:ns "clojure.string" :as "s"})))
  (is (= "[c.d :refer [q z]]" (ns-spec/spec->str {:ns "c.d" :refer ["q" "z"]}))))

(deftest spec->str-is-total-under-delimiter-injection
  (testing "an alias smuggling a delimiter yields a string, not an exception"
    (is (= "[clojure.string :as s]]"
           (ns-spec/spec->str {:ns "clojure.string" :as "s]"}))))
  (testing "an ns smuggling a delimiter is total too"
    (is (= "[a) :as b]" (ns-spec/spec->str {:ns "a)" :as "b"}))))
  (testing "a refer name smuggling a delimiter is total too"
    (is (string? (ns-spec/spec->str {:ns "c.d" :refer ["q]"]})))))

(deftest the-editing-boundary-still-refuses-an-injected-alias
  (testing "a well-formed alias edits the ns form"
    (is (= "(ns x (:require [a.b :as b]\n                [c.d :as cd]))"
           (:new-content (validate/ensure-require
                          {:source "(ns x (:require [a.b :as b]))" :ns "c.d" :as "cd"})))))
  (testing "totality moved the refusal to the caller — it did not remove it"
    (let [result (validate/ensure-require
                  {:source "(ns x (:require [a.b :as b]))" :ns "c.d" :as "cd]"})]
      (is (:error result))
      (is (nil? (:new-content result))))))

(defn- libspec-loc-in
  "Zloc at the libspec for `ns-name` inside `source`'s :require clause."
  [source ns-name]
  (-> (z/of-string source)
      ns-spec/zloc->ns-form
      (ns-spec/clause-loc :require)
      (ns-spec/libspec-loc ns-name)))

(deftest libspec->map-is-total-over-refer-all
  (testing ":refer :all parses to the :all keyword, not a name list"
    (let [parsed (-> (libspec-loc-in "(ns foo (:require [clojure.set :refer :all]))" "clojure.set")
                     ns-spec/libspec->map)]
      (is (= {:ns "clojure.set" :refer :all} parsed))
      (is (m/validate ns-spec-schema/LibspecMap parsed))))
  (testing "a name vector still parses to strings, distinct from :all"
    (is (= {:ns "clojure.set" :refer ["union"]}
           (-> (libspec-loc-in "(ns foo (:require [clojure.set :refer [union]]))" "clojure.set")
               ns-spec/libspec->map))))
  (testing "parse -> render round-trips every refer spelling"
    (doseq [src ["(ns foo (:require [clojure.set :refer :all]))"
                 "(ns foo (:require [clojure.set :refer [union difference]]))"
                 "(ns foo (:require [clojure.set :as set]))"]]
      (let [loc (libspec-loc-in src "clojure.set")]
        (is (= (z/string loc) (ns-spec/spec->str (ns-spec/libspec->map loc))) src)))))

(deftest spec->str-renders-refer-all
  (is (= "[clojure.set :refer :all]" (ns-spec/spec->str {:ns "clojure.set" :refer :all})))
  (is (= "[clojure.set :as set :refer :all]"
         (ns-spec/spec->str {:ns "clojure.set" :as "set" :refer :all}))))

(deftest zloc-primitives-refuse-nil
  (testing "replace-spec throws rather than returning a detached [node path] pair"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"replace-spec: nil loc"
                          (ns-spec/replace-spec nil {:ns "a.b"}))))
  (testing "remove-with-prev-whitespace refuses nil the same way"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"remove-with-prev-whitespace: nil loc"
                          (ns-spec/remove-with-prev-whitespace nil)))))

(deftest refer-ops-refuse-a-refer-all-libspec
  (let [src "(ns foo (:require [clojure.set :refer :all]))"]
    (testing "adding a refer to :refer :all is a noop, not an exception"
      (let [r (validate/ns-edit {:source src :op :add-refer :ns "clojure.set" :symbol "union"})]
        (is (false? (:changed? r)))
        (is (= src (:new-content r)))))
    (testing "removing a name from :refer :all is refused, not an exception"
      (is (:error (validate/ns-edit {:source src :op :remove-refer :ns "clojure.set" :symbol "union"}))))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.ns-spec-loss-test
  "The ns-form spec-loss guard: `validate/ns-spec-loss` as a pure diff, and
   `fs.ops/write-form-file`'s positional refusal built on it."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.fs.ops :as ops]
            [hive-shape.validate :as validate]))

(def ^:private full-ns
  "(ns probe.target\n  \"Old docstring.\"\n  (:require [clojure.string :as str]\n            [clojure.set :as set])\n  (:import (java.io File Writer)))")

(defn- with-temp-file
  "Write `content` to a fresh temp .clj file, call (f path), delete it."
  [content f]
  (let [tmp (java.io.File/createTempFile "hive-shape-ns-guard" ".clj")]
    (try
      (spit tmp content)
      (f (.getAbsolutePath tmp))
      (finally (.delete tmp)))))

;; ---------------------------------------------------------------------------
;; pure diff
;; ---------------------------------------------------------------------------

(deftest ns-form-specs-expands-every-spec-shape
  (testing "prefix lists expand to fully-qualified names"
    (is (= #{'clojure.string 'clojure.set}
           (:require (validate/ns-form-specs
                      "(ns a (:require (clojure string [set :as s])))")))))
  (testing "grouped imports expand to fully-qualified classes"
    (is (= #{'java.io.File 'java.io.Writer}
           (:import (validate/ns-form-specs full-ns)))))
  (testing ":use is merged into :require"
    (is (= #{'clojure.walk}
           (:require (validate/ns-form-specs "(ns a (:use clojure.walk))")))))
  (testing "a non-ns form yields nil, not an empty map"
    (is (nil? (validate/ns-form-specs "(defn f [x] x)")))))

(deftest ns-form-specs-expands-both-prefix-list-spellings
  (testing "the VECTOR spelling expands, not just the list spelling"
    (is (= {:require '#{clojure.string clojure.set} :alias '#{s st}}
           (select-keys (validate/ns-form-specs
                         "(ns a (:require [clojure [string :as s] [set :as st]]))")
                        [:require :alias]))))
  (testing "nesting to any depth"
    (is (= '#{a.b.c}
           (:require (validate/ns-form-specs "(ns a (:require [a [b [c :as cc]]]))")))))
  (testing ":as-alias is an alias — dropping one is a spec loss"
    (is (= '#{fb}
           (:alias (validate/ns-form-specs "(ns a (:require [foo.bar :as-alias fb]))")))))
  (testing ":use's :only names are refers"
    (is (= '#{union}
           (:refer (validate/ns-form-specs "(ns a (:use [clojure.set :only [union]]))")))))
  (testing "a keyword second element still reads as a libspec, not a prefix"
    (is (= '#{c.d}
           (:require (validate/ns-form-specs "(ns a (:require [c.d :refer [q]]))"))))))

(deftest ns-spec-loss-reports-only-what-disappears
  (testing "each dropped spec kind is named with the symbols lost"
    (is (= {:require '[clojure.set] :alias '[set] :import '[java.io.Writer]}
           (validate/ns-spec-loss
            full-ns
            "(ns probe.target (:require [clojure.string :as str]) (:import (java.io File)))"))))
  (testing "a :refer name is tracked too"
    (is (= {:refer '[y]}
           (validate/ns-spec-loss "(ns a (:require [b :refer [x y]]))"
                                  "(ns a (:require [b :refer [x]]))"))))
  (testing "an identical form loses nothing"
    (is (nil? (validate/ns-spec-loss full-ns full-ns))))
  (testing "the diff is directional — additions are not losses"
    (is (nil? (validate/ns-spec-loss "(ns a (:require [b :as b]))"
                                     "(ns a (:require [b :as b] [c :as c]))"))))
  (testing "an unreadable side yields nil rather than a false positive"
    (is (nil? (validate/ns-spec-loss full-ns "(defn f [] 1)")))))

;; ---------------------------------------------------------------------------
;; the write-form refusal
;; ---------------------------------------------------------------------------

(def ^:private source
  (str full-ns "\n\n(defn f [x] (str/upper-case x))\n\n(defn g [x] (set/union x #{1}))\n"))

(deftest positional-ns-rewrite-refuses-to-drop-a-spec
  (with-temp-file source
    (fn [path]
      (let [res (ops/write-form-file
                 {:file path :target-line 1 :preview? true
                  :new-body "(ns probe.target\n  \"New.\"\n  (:require [clojure.string :as str])\n  (:import (java.io File Writer)))"})]
        (testing "the refusal names the reason and the exact specs lost"
          (is (= :ns-spec-loss (:reason res)))
          (is (= {:require '[clojure.set] :alias '[set]} (:lost res)))
          (is (nil? (:ok res))))
        (testing "nothing was written"
          (is (= source (slurp (io/file path)))))))))

(deftest positional-ns-rewrite-allows-a-lossless-edit
  (with-temp-file source
    (fn [path]
      (let [res (ops/write-form-file
                 {:file path :target-line 1 :preview? true
                  :new-body "(ns probe.target\n  \"New docstring.\"\n  (:require [clojure.string :as str]\n            [clojure.set :as set])\n  (:import (java.io File Writer)))"})]
        (is (true? (:ok res)))
        (is (nil? (:reason res)))))))

(deftest declared-loss-is-permitted
  (with-temp-file source
    (fn [path]
      (let [res (ops/write-form-file
                 {:file path :target-line 1 :preview? true :allow-ns-spec-loss? true
                  :new-body "(ns probe.target (:require [clojure.string :as str]))"})]
        (is (true? (:ok res)))
        (is (nil? (:reason res)))))))

(deftest the-guard-is-inert-for-non-ns-forms
  (with-temp-file source
    (fn [path]
      (let [res (ops/write-form-file
                 {:file path :target-line 7 :preview? true
                  :new-body "(defn f [x] (str/lower-case x))"})]
        (is (true? (:ok res)))
        (is (nil? (:reason res)))
        (is (= "(defn f [x] (str/lower-case x))" (:new-form-str res)))))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.emit.ns-form-meta-test
  "`zloc->ns-form` finds an ns form that carries reader metadata (Clerk's
   `^{...} (ns ...)`, stacked `^:a ^:b (ns ...)`), so every caller above it
   (validate/ns-edit, validate/ensure-require) edits such a namespace instead
   of answering \"No ns form found\"."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-shape.emit.ns-spec :as ns-spec]
            [hive-shape.validate :as validate]
            [rewrite-clj.zip :as z]))

(def ^:private sources
  ["(ns plain.a (:require [clojure.string :as str]))"
   "^{:nextjournal.clerk/visibility {:code :hide}} (ns notebooks.demo (:require [clojure.string :as str]))"
   "^:a ^:b (ns app.old (:require [clojure.string :as str]))"
   ";; header\n#_(ns not.this)\n^:no-doc (ns app.meta)"
   "^{:doc \"x\"} #_ignored (ns app.uneval-in-meta)"
   "(def x 1)\n^:a (def y 2)"
   "^:a [1 2 3]"])

(def ^:private Source (into [:enum] sources))

(defn ns-name-of
  "Subject: source text -> the ns name `zloc->ns-form` lands on, or nil."
  [source]
  (some-> (z/of-string source) ns-spec/zloc->ns-form z/down z/right z/sexpr str))

(defn- expected-name
  "The live (not discarded) ns name the source declares, by text."
  [source]
  (let [live (str/replace source #"#_\([^)]*\)" "")
        idx  (str/index-of live "(ns ")]
    (when idx
      (first (str/split (subs live (+ idx 4)) #"[\s)]")))))

(defn- finds-the-live-ns? [source out] (= (expected-name source) out))

(hst/deftrifecta-from-schema zloc->ns-form-sees-through-reader-metadata
  #'ns-name-of
  {:in Source
   :out [:maybe :string]
   :rel finds-the-live-ns?
   :num-tests 40
   :seed 0
   :n-cases 7})

(deftest ns-edit-works-beneath-metadata
  (testing "the card's measured Clerk case now edits, and keeps the metadata"
    (let [src "^{:nextjournal.clerk/visibility {:code :hide}} (ns notebooks.demo (:require [clojure.string :as str]))"
          out (validate/ns-edit {:source src :op :add-require :ns "clojure.set" :as "set"})]
      (is (nil? (:error out)) (pr-str out))
      (is (str/starts-with? (:new-content out) "^{:nextjournal.clerk/visibility {:code :hide}} (ns notebooks.demo"))
      (is (str/includes? (:new-content out) "[clojure.set :as set]"))))
  (testing "stacked shorthand metadata"
    (let [out (validate/ensure-require {:source "^:a ^:b (ns app.old (:require [clojure.string :as str]))"
                                        :ns "clojure.set" :as "set"})]
      (is (nil? (:error out)) (pr-str out))
      (is (str/starts-with? (:new-content out) "^:a ^:b (ns app.old"))
      (is (str/includes? (:new-content out) "[clojure.set :as set]")))))

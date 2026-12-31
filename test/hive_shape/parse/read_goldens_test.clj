;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.read-goldens-test
  "Golden locks for the READ side: parse.forms/file-outline, parse.edn/edn-outline
   and nav.match/extract-form, over the fixture corpus in parse/fixtures.

   These goldens characterize CURRENT behaviour. A diff is a report that the
   read shape moved, not a verdict that the move is wrong; regenerate with
   UPDATE_GOLDEN=true once the move is intended."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-shape.parse.forms :as forms]
            [hive-shape.parse.edn :as pedn]
            [hive-shape.nav.match :as match]))

(def ^:private corpus
  "Fixture key -> CLASSPATH resource. Classpath rather than a filesystem path so
   the corpus resolves identically from any cwd, and so no absolute path can
   leak into a golden."
  {:protocols-types      "hive_shape/parse/fixtures/protocols_types.clj"
   :dispatch             "hive_shape/parse/fixtures/dispatch.clj"
   :dispatch-foreign     "hive_shape/parse/fixtures/dispatch_foreign.clj"
   :duplicate-names      "hive_shape/parse/fixtures/duplicate_names.clj"
   :reader-conditionals  "hive_shape/parse/fixtures/reader_conditionals.cljc"
   :dependency-semantics "hive_shape/parse/fixtures/dependency_semantics.clj"
   :malformed            "hive_shape/parse/fixtures/malformed.txt"
   :partial-parse        "hive_shape/parse/fixtures/partial_parse.txt"})

(def ^:private edn-fixture "hive_shape/parse/fixtures/sample_deps.edn")

(defn- source
  "Fixture source as a string, or nil when the resource is absent."
  [k]
  (some-> (io/resource (get corpus k)) slurp))

(deftest corpus-resolves-and-is-non-empty
  (testing "the goldens below are only meaningful if the corpus actually loaded"
    (is (= 8 (count corpus)) "corpus shrank — a golden may now be locking less")
    (doseq [[k path] corpus]
      (is (some? (io/resource path)) (str "fixture not on classpath: " k))
      (is (pos? (count (or (source k) ""))) (str "fixture empty: " k)))
    (is (some? (io/resource edn-fixture)) "edn fixture not on classpath")))

(deftest corpus-covers-every-shape-the-card-named
  (testing "each required shape is present in at least one fixture"
    (let [all (apply str (keep source (keys corpus)))]
      (doseq [head ["defprotocol" "defrecord" "deftype" "reify" "extend-type"
                    "extend-protocol" "defmulti" "defmethod" "#?(" "#?@("]]
        (is (.contains all head) (str "corpus covers no " head)))))
  (testing "the .cljc and the two unreadable fixtures are distinct members"
    (is (.endsWith (get corpus :reader-conditionals) ".cljc"))
    (is (nil? (:ns (forms/file-outline (source :malformed))))
        "malformed fixture parsed cleanly — it is no longer adversarial"))
  (testing "partial-parse isolates ONE bad token, so the top level still parses"
    (let [outline (forms/file-outline (source :partial-parse))
          names   (set (map :name (:forms outline)))]
      (is (some? (:ns outline)) "partial-parse should parse at the top level")
      (is (contains? names "before") "neighbour before the bad token was dropped")
      (is (contains? names "after") "neighbour after the bad token was dropped")
      (is (not (contains? names "bad-token"))
          "the unreadable form survived — the fixture is no longer adversarial"))))

(deftest defs-inside-a-reader-conditional-are-addressable
  (testing "a whole-form #?(...) no longer hides the definition it wraps"
    (let [src (source :reader-conditionals)]
      (doseq [n ["slurp-it" "fetch-it"]]
        (let [r (match/extract-form {:source src :name n})]
          (is (nil? (:error r)) (str n " is unreachable by name"))
          (is (= :defn (:type r)))
          (is (= n (:name r)))))
      (testing "both platform branches, not just the first"
        (is (not= (:start-line (match/extract-form {:source src :name "slurp-it"}))
                  (:start-line (match/extract-form {:source src :name "fetch-it"})))))
      (testing "the outline surfaces them too — addressing projects from it"
        (let [names (set (map :name (:forms (forms/file-outline src))))]
          (is (contains? names "slurp-it"))
          (is (contains? names "fetch-it"))))
      (testing "a conditional INSIDE a body was never affected and still works"
        (is (= :defn (:type (match/extract-form {:source src :name "parse-it"}))))))))

(deftest-golden file-outline-over-the-corpus
  "test/golden/structural/read-file-outline.edn"
  (into (sorted-map)
        (map (fn [k] [k (forms/file-outline (source k))]))
        (sort (keys corpus))))

(deftest-golden edn-outline-over-the-corpus
  "test/golden/structural/read-edn-outline.edn"
  (pedn/edn-outline (slurp (io/resource edn-fixture))))

(def ^:private extract-cases
  "Query key -> {:src fixture-key, plus extract-form's own :name / :line}.
   Each names an anchor shape the read side has to keep answering the same way:
   a duplicated name, a protocol method, a defmethod, a defmethod on a FOREIGN
   multi, a line anchor, a miss, and two anchors inside unreadable source that
   only the :partial? fallback can reach."
  {:by-line                   {:src :dispatch :line 12}
   :duplicate-name            {:src :duplicate-names :name "twice"}
   :duplicate-name-collides   {:src :duplicate-names :name "twice-it"}
   :foreign-defmethod         {:src :dispatch-foreign :name "d/render"}
   :local-defmethod           {:src :dispatch :name "render"}
   :missing-name              {:src :dispatch :name "no-such-form-anywhere"}
   :partial-after-bad-form    {:src :malformed :name "truncated-at-eof"}
   :partial-before-bad-form   {:src :malformed :name "well-formed-before"}
   :protocol-method           {:src :protocols-types :name "shape-of"}
   :reader-conditional-branch {:src :reader-conditionals :name "slurp-it"}})

(deftest-golden extract-form-over-the-corpus
  "test/golden/structural/read-extract-form.edn"
  (into (sorted-map)
        (map (fn [k]
               (let [q (get extract-cases k)]
                 [k (match/extract-form
                     (-> q (dissoc :src) (assoc :source (source (:src q)))))])))
        (sort (keys extract-cases))))

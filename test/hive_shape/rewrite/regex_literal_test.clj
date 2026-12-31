;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.regex-literal-test
  "The regex-literal scanner pinned three ways.

     golden    the census's own examples, by hand, to the exact Shape
     property  DIFFERENTIAL: for generated sources the recogniser accepts, the
               Shape's meaning agrees with the regex on generated subjects. This
               proves classification and semantics together; hive-system's own
               tests prove each named predicate equals the Shape it stands for.
     mutation  plausible wrong classifiers, all caught by the golden table

   Then a whole file through `scan-file-for-regex-literals`: aliases, boolean
   positions, confidence grades and the new bodies."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.rewrite.regex-literal :as rl]
            [hive-test.mutation :as mut]))

;;; ===========================================================================
;;; Golden, by hand: the census examples
;;; ===========================================================================

(def ^:private golden
  "[source mode expected-shape-or-nil]"
  [["^claude-"                          :find    {:op :starts-with :args ["claude-"] :end? false}]
   [":free$"                            :find    {:op :ends-with :args [":free"] :end? true}]
   ["\\.(clj|cljc|cljs|bb)$"            :find    {:op :extension-in :args [["clj" "cljc" "cljs" "bb"]] :end? true}]
   ["^(gpt-5|gpt-6|o3|o4)"              :find    {:op :starts-with-any :args [["gpt-5" "gpt-6" "o3" "o4"]] :end? false}]
   ["secret|passwd|password"            :find    {:op :includes-any :args [["secret" "passwd" "password"]] :end? false}]
   ["^/w(/|$)"                          :find    {:op :under-path :args ["/w"] :end? true}]
   ["(?i)haiku"                         :find    {:op :includes-ci :args ["haiku"] :end? false}]
   ["^Metaspace$"                       :find    {:op :equals :args ["Metaspace"] :end? true}]
   ["is not in the password store"      :find    {:op :includes :args ["is not in the password store"] :end? false}]
   [":local/root"                       :find    {:op :includes :args [":local/root"] :end? false}]
   ["^\\./"                             :find    {:op :starts-with :args ["./"] :end? false}]
   ["^[0-9a-f]{64}$"                    :find    {:op :catalog :args [:hive.pattern/hex64] :end? true}]
   ["\\d+"                              :matches {:op :catalog :args [:hive.pattern/digits] :end? true}]
   ["abc"                               :matches {:op :equals :args ["abc"] :end? true}]
   ["(a|b)"                             :matches {:op :one-of :args [["a" "b"]] :end? true}]
   ["\\.clj[cs]?$"                      :find    nil]
   ["\\[ref:([^\\]]+)\\]"               :find    nil]
   ["^a|b"                              :find    nil]
   ["\\s+"                              :find    nil]
   [""                                  :find    nil]
   ["(?i)^x"                            :find    nil]])

(deftest classify-pins-the-census-examples
  (doseq [[src mode expected] golden]
    (is (= expected (rl/classify src mode)) (str (pr-str src) " " mode))))

;;; ===========================================================================
;;; Differential property
;;; ===========================================================================

(defn- ascii-lower [s]
  (apply str (map #(if (<= 65 (int %) 90) (char (+ (int %) 32)) %) s)))

(defn- holds?
  "What `shape` claims about subject `s`, from its own definition."
  [{:keys [op args]} s]
  (let [[x] args]
    (case op
      :equals          (= s x)
      :one-of          (contains? (set x) s)
      :starts-with     (str/starts-with? s x)
      :ends-with       (str/ends-with? s x)
      :includes        (str/includes? s x)
      :starts-with-any (boolean (some #(str/starts-with? s %) x))
      :ends-with-any   (boolean (some #(str/ends-with? s %) x))
      :includes-any    (boolean (some #(str/includes? s %) x))
      :extension-in    (boolean (some #(str/ends-with? s (str "." %)) x))
      :under-path      (or (= s x) (str/starts-with? s (str x "/")))
      :includes-ci     (str/includes? (ascii-lower s) (ascii-lower x))
      :catalog         (boolean (re-find (re-pattern (some (fn [[src id]] (when (= id x) src))
                                                            rl/catalog-sources))
                                         s)))))

(def ^:private lit-pieces ["a" "b" "x" "-" ":" "/" "\\." "\\-" "\\/" "\\:" "ab"])

(def ^:private gen-literal (gen/fmap str/join (gen/vector (gen/elements lit-pieces) 1 4)))

(def ^:private gen-source
  (gen/let [kind  (gen/elements [:lit :group :ncgroup :bare :under :ci :ext])
            lit   gen-literal
            alts  (gen/vector gen-literal 2 3)
            start gen/boolean
            end   gen/boolean]
    (let [anchor (fn [body] (str (when start "^") body (when end "$")))]
      (case kind
        :lit     (anchor lit)
        :group   (anchor (str lit "(" (str/join "|" alts) ")"))
        :ncgroup (anchor (str "(?:" (str/join "|" alts) ")"))
        :bare    (str/join "|" alts)
        :under   (str "^" lit "(/|$)")
        :ci      (str "(?i)" lit)
        :ext     (str "\\.(" (str/join "|" alts) ")$")))))

(def ^:private gen-subject
  (gen/fmap str/join (gen/vector (gen/elements ["a" "b" "x" "-" ":" "/" "." "ab" "A" "B" "X"]) 0 8)))

(defspec a-recognised-shape-means-what-the-regex-means 600
  (prop/for-all [src gen-source s gen-subject mode (gen/elements [:find :matches])]
    (let [shape (rl/classify src mode)]
      (or (nil? shape)
          (= (holds? shape s)
             (boolean (if (= :find mode)
                        (re-find (re-pattern src) s)
                        (re-matches (re-pattern src) s))))))))

(defspec classify-is-total 300
  (prop/for-all [src (gen/one-of [gen/string gen/string-ascii gen-source]) mode (gen/elements [:find :matches])]
    (let [shape (rl/classify src mode)]
      (or (nil? shape) (and (keyword? (:op shape)) (vector? (:args shape)))))))

;;; ===========================================================================
;;; Mutation
;;; ===========================================================================

(mut/deftest-mutations classify-mutants-are-caught
  hive-shape.rewrite.regex-literal/classify
  [["anchors collapse to includes" (fn [src mode] (some-> (rl/classify src mode)
                                                          (update :op #(get {:starts-with :includes :ends-with :includes} % %))))]
   ["re-matches read as re-find"   (fn [src _] (rl/classify src :find))]
   ["case-insensitivity dropped"   (fn [src mode] (rl/classify (str/replace src "(?i)" "") mode))]
   ["anchored bare alternation accepted"
    (fn [src mode] (or (rl/classify src mode)
                       (when (str/starts-with? src "^")
                         {:op :includes-any :args [(str/split (subs src 1) #"\|")] :end? false})))]]
  (fn []
    (doseq [[src mode expected] golden]
      (is (= expected (rl/classify src mode))))))

;;; ===========================================================================
;;; A whole file
;;; ===========================================================================

(def ^:private fixture
  "(ns acme.x
  (:require [clojure.string :as s]))

(defn route [x fs n out]
  (if (re-find #\"^claude-\" x) :claude :other)
  (re-find #\"bar\" x)
  (is (re-find #\"boom\" out))
  (filter #(re-find #\"\\.(clj|cljs)$\" %) fs)
  (when (re-matches #\"\\d+\" n) :id)
  (when (re-find #\"(\\d+)\\.(\\d+)\" x) :ver)
  (when (and (re-find #\"^[0-9a-f]{64}$\" x) (not (re-find #\":free$\" x))) :ok))
")

(defn- scan [src]
  (let [f (java.io.File/createTempFile "regex-literal" ".clj")]
    (spit f src)
    (rl/scan-file-for-regex-literals {:file (str f)})))

(deftest a-whole-file
  (let [ms (scan fixture)
        by (into {} (map (juxt :old-body-str identity)) ms)
        sug #(get-in by [% :suggestion])]
    (testing "an if test: automatic, through the file's own clojure.string alias"
      (is (= "(s/starts-with? x \"claude-\")" (:new-body (sug "(re-find #\"^claude-\" x)"))))
      (is (= :none (:kind (sug "(re-find #\"^claude-\" x)"))))
      (is (<= rl/auto-threshold (:confidence (sug "(re-find #\"^claude-\" x)")))))
    (testing "a value used as a string: review, no body"
      (is (nil? (:new-body (sug "(re-find #\"bar\" x)"))))
      (is (zero? (:confidence (sug "(re-find #\"bar\" x)")))))
    (testing "is is a truth position"
      (is (= "(s/includes? out \"boom\")" (:new-body (sug "(re-find #\"boom\" out)")))))
    (testing "a filter predicate written as #(...): hive-system.text, required under its default alias"
      (is (= "#(text/extension-in? % [\"clj\" \"cljs\"])" (:new-body (sug "#(re-find #\"\\.(clj|cljs)$\" %)"))))
      (is (= :text (:kind (sug "#(re-find #\"\\.(clj|cljs)$\" %)"))))
      (is (> rl/auto-threshold (:confidence (sug "#(re-find #\"\\.(clj|cljs)$\" %)")))
          "end-anchored under re-find: below the automatic threshold"))
    (testing "re-matches of a catalog validator"
      (is (= "(pc/matches? :hive.pattern/digits n)" (:new-body (sug "(re-matches #\"\\d+\" n)"))))
      (is (= :catalog (:kind (sug "(re-matches #\"\\d+\" n)")))))
    (testing "and/or inside a truth position pass it down; a catalog id keeps re-find's own $"
      (is (= "(pc/matches? :hive.pattern/hex64 x)" (:new-body (sug "(re-find #\"^[0-9a-f]{64}$\" x)"))))
      (is (<= rl/auto-threshold (:confidence (sug "(re-find #\"^[0-9a-f]{64}$\" x)"))))
      (is (= "(s/ends-with? x \":free\")" (:new-body (sug "(re-find #\":free$\" x)")))))
    (testing "a regex with captures is not a named shape"
      (is (nil? (get by "(re-find #\"(\\d+)\\.(\\d+)\" x)"))))
    (is (= 7 (count ms)))))

(deftest a-missing-file-is-an-error-not-a-throw
  (is (contains? (rl/scan-file-for-regex-literals {:file "/nonexistent/x.clj"}) :error)))

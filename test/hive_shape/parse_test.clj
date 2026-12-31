;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse-test
  "Pure function tests for structural analysis via rewrite-clj.

   All tests use inline source strings. No IO, no files — pure computation only."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-shape.parse :as parse]
            [clojure.string]
            [hive-shape.parse.tokens :as tokens]))

;; =============================================================================
;; Mock Source Strings
;; =============================================================================

(def ^:private sample-ns
  "(ns my.example
  \"A sample namespace.\"
  (:require [clojure.string :as str]
            [clojure.set :refer [union intersection]])
  (:import [java.util Date UUID]))")

(def ^:private sample-defn
  "(defn greet
  \"Says hello.\"
  [name]
  (str \"Hello, \" name))")

(def ^:private sample-defn-private
  "(defn- helper [x] (inc x))")

(def ^:private sample-def
  "(def config {:port 8080 :host \"localhost\"})")

(def ^:private sample-protocol
  "(defprotocol IProcessor
  (run [this input])
  (reset [this]))")

(def ^:private sample-record
  "(defrecord FastProcessor [speed]
  IProcessor
  (run [this input] (* speed input))
  (reset [this] (->FastProcessor 0)))")

(def ^:private sample-multi-arity
  "(defn multi
  \"Multi-arity fn.\"
  ([x] (multi x 1))
  ([x y] (+ x y))
  ([x y z] (+ x y z)))")

(def ^:private sample-complex
  "(defn complex-fn
  [data]
  (let [x (first data)
        y (second data)]
    (if (pos? x)
      (let [z (* x y)]
        (cond
          (> z 100) :big
          (> z 10)  :medium
          :else     :small))
      (when-let [fallback (get data :fallback)]
        (.toString fallback)))))")

(def ^:private full-source
  (clojure.string/join "\n\n"
                       [sample-ns sample-defn sample-defn-private sample-def
                        sample-protocol sample-record sample-multi-arity sample-complex]))

;; =============================================================================
;; file-outline tests
;; =============================================================================

(deftest file-outline-basic
  (testing "Parses full source with all form types"
    (let [result (parse/file-outline full-source)]
      (is (some? result))
      (is (= "my.example" (:ns result)))
      (is (= 8 (count (:forms result))))

      (testing "Summary counts"
        (let [{:keys [total-forms defn-count def-count protocol-count]} (:summary result)]
          (is (= 8 total-forms))
          (is (= 4 defn-count))  ;; greet, helper, multi, complex-fn
          (is (= 1 def-count))
          (is (= 1 protocol-count))))))

  (testing "Returns nil for blank/nil input"
    (is (nil? (parse/file-outline "")))
    (is (nil? (parse/file-outline "   ")))
    (is (nil? (parse/file-outline nil))))

  (testing "Single form without ns"
    (let [result (parse/file-outline sample-defn)]
      (is (some? result))
      (is (nil? (:ns result)))
      (is (= 1 (count (:forms result))))
      (is (= :defn (:type (first (:forms result)))))
      (is (= "greet" (:name (first (:forms result))))))))

(deftest file-outline-form-types
  (let [{:keys [forms]} (parse/file-outline full-source)
        by-name (into {} (keep (fn [f] (when (:name f) [(:name f) f]))) forms)]
    (testing "ns form"
      (let [ns-form (first (filter #(= :ns (:type %)) forms))]
        (is (some? ns-form))
        (is (= :ns (:type ns-form)))))

    (testing "defn form has name, docstring, arities"
      (let [greet (by-name "greet")]
        (is (= :defn (:type greet)))
        (is (= "Says hello." (:docstring greet)))
        (is (= 1 (count (:arities greet))))
        (is (= ["name"] (:args (first (:arities greet)))))
        (is (false? (:private? greet)))))

    (testing "defn- is private"
      (let [helper (by-name "helper")]
        (is (= :defn- (:type helper)))
        (is (true? (:private? helper)))))

    (testing "def form"
      (let [cfg (by-name "config")]
        (is (= :def (:type cfg)))))

    (testing "defprotocol"
      (let [proto (by-name "IProcessor")]
        (is (= :defprotocol (:type proto)))))

    (testing "defrecord"
      (let [rec (by-name "FastProcessor")]
        (is (= :defrecord (:type rec)))))

    (testing "Multi-arity defn"
      (let [m (by-name "multi")]
        (is (= :defn (:type m)))
        (is (= "Multi-arity fn." (:docstring m)))
        (is (= 3 (count (:arities m))))
        (is (= 1 (count (:args (first (:arities m))))))
        (is (= 3 (count (:args (last (:arities m))))))))))

;; =============================================================================
;; Complexity metric tests
;; =============================================================================

(deftest complexity-metrics
  (let [{:keys [forms]} (parse/file-outline full-source)
        by-name (into {} (keep (fn [f] (when (:name f) [(:name f) f]))) forms)]

    (testing "simple function has low nesting"
      (let [greet (by-name "greet")]
        (is (<= (:nesting-depth greet) 3))))

    (testing "complex function has higher nesting + let bindings + cond branches"
      (let [cfn (by-name "complex-fn")]
        (is (>= (:nesting-depth cfn) 3))
        (is (>= (:let-bindings cfn) 2))    ;; let [x y], let [z], when-let [fallback]
        (is (>= (:cond-branches cfn) 1)))) ;; cond with 3 branches

    (testing "all forms have non-negative metrics"
      (doseq [f forms]
        (is (nat-int? (:nesting-depth f)) (str "nesting for " (:name f)))
        (is (nat-int? (:let-bindings f)) (str "let-bindings for " (:name f)))
        (is (nat-int? (:cond-branches f)) (str "cond-branches for " (:name f)))))))

;; =============================================================================
;; Form extraction tests
;; =============================================================================

(deftest extract-form-by-name-test
  (testing "Extracts existing form"
    (let [result (parse/extract-form-by-name full-source "greet")]
      (is (some? result))
      (is (= :defn (:type result)))
      (is (= "greet" (:name result)))
      (is (clojure.string/includes? (:form-str result) "Says hello."))))

  (testing "Returns nil for missing form"
    (is (nil? (parse/extract-form-by-name full-source "nonexistent"))))

  (testing "Extracts protocol"
    (let [result (parse/extract-form-by-name full-source "IProcessor")]
      (is (some? result))
      (is (= :defprotocol (:type result))))))

(deftest extract-keyword-named-form-test
  (let [src (str "(ns app.events)\n"
                 "(re-frame/reg-event-db\n"
                 " ::open-modal\n"
                 " (fn [db [_ id]] db))\n"
                 "(rf/reg-sub :app/loading? (fn [db _] (:loading? db)))\n"
                 "(s/def ::parcela map?)\n"
                 "(comment :scratch)\n")]
    (testing "auto-resolved keyword registration is named and typed by head sym"
      (let [result (parse/extract-form-by-name src "open-modal")]
        (is (some? result))
        (is (= :reg-event-db (:type result)))
        (is (= "open-modal" (:name result)))))

    (testing "qualified-keyword registration matches on name part"
      (let [result (parse/extract-form-by-name src "loading?")]
        (is (some? result))
        (is (= :reg-sub (:type result)))))

    (testing "spec registration is addressable"
      (let [result (parse/extract-form-by-name src "parcela")]
        (is (some? result))
        (is (= :def (:type result)))))

    (testing "comment forms stay unnamed"
      (is (nil? (parse/extract-form-by-name src "scratch"))))))

(deftest defspec-and-def-macros-are-outline-visible-test
  ;; Regression: clojure.test.check
  ;; `defspec` — and any simple `def`-prefixed macro — must be classified,
  ;; named, and addressable, not collapsed to {:type :other :name nil}.
  (let [src (str "(ns my.prop-test)\n\n"
                 "(def gen-thing 1)\n\n"
                 "(defspec round-trips 50 (prop/for-all [x gen-thing] true))\n\n"
                 "(deftest a-unit-test (is true))\n\n"
                 "(deftrifecta my-trifecta {:a 1})\n")]
    (testing "classify-form-type keys simple def-prefixed heads by their own name"
      (is (= :defspec (tokens/classify-form-type 'defspec)))
      (is (= :deftrifecta (tokens/classify-form-type 'deftrifecta))))
    (testing "def-form? admits simple def-prefixed heads, rejects non-def + namespaced"
      (is (true?  (tokens/def-form? 'defspec)))
      (is (true?  (tokens/def-form? 'defn)))
      (is (false? (tokens/def-form? 'gen-thing)))
      (is (false? (tokens/def-form? 's/def))))
    (testing "file-outline surfaces the defspec with type + name"
      (let [forms (:forms (parse/file-outline src))
            spec  (first (filter #(= "round-trips" (:name %)) forms))]
        (is (some? spec))
        (is (= :defspec (:type spec)))))
    (testing "extract-form-by-name resolves the defspec"
      (let [result (parse/extract-form-by-name src "round-trips")]
        (is (some? result))
        (is (= :defspec (:type result)))
        (is (= "round-trips" (:name result)))))
    (testing "def*-macro families name by 2nd-position symbol"
      (doseq [[macro-src etype ename]
              [["(defadt Shape (Circle [r]) (Square [s]))" :defadt "Shape"]
               ["(defconfig x {:a 1})"                     :defconfig "x"]
               ["(defrecipe r {:steps []})"                :defrecipe "r"]]]
        (let [f (first (:forms (parse/file-outline macro-src)))]
          (is (= etype (:type f)) macro-src)
          (is (= ename (:name f)) macro-src))))
    (testing "meta-wrapped 2nd-position symbol still names the def* form"
      (let [f (first (:forms (parse/file-outline "(defspec ^:private props 10 x)")))]
        (is (= :defspec (:type f)))
        (is (= "props" (:name f)))))
    (testing "nested def* under a reload-safety wrapper stays visible"
      (let [forms (:forms (parse/file-outline "(when x (defspec guarded 10 x))"))]
        (is (some #(and (= :defspec (:type %)) (= "guarded" (:name %))) forms))))))

(deftest def-prefix-heads-that-name-nothing-stay-other-test
  ;; Tightening regression (defspec-fix follow-up): the open def*-head
  ;; branch must not swallow keyword-named def macros nor bare
  ;; def-prefixed calls — those keep their pre-defspec-fix behavior.
  (testing "keyword-named def macros name by keyword, colon-free"
    (let [f (first (:forms (parse/file-outline "(defevent ::my-event {:handler inc})")))]
      (is (= :defevent (:type f)))
      (is (= "my-event" (:name f))))
    (let [f (first (:forms (parse/file-outline "(defflow :app/login (step1))")))]
      (is (= :defflow (:type f)))
      (is (= "login" (:name f)))))
  (testing "keyword-named def macros stay extractable by short name"
    (let [result (parse/extract-form-by-name
                  "(defevent ::my-event {:handler inc})" "my-event")]
      (is (some? result))
      (is (= :defevent (:type result)))
      (is (= "my-event" (:name result)))))
  (testing "def-prefixed heads with unnameable 2nd position are :other/nil"
    (doseq [src ["(default-thing 1 2 3)" "(defer (foo))"]]
      (let [f (first (:forms (parse/file-outline src)))]
        (is (= :other (:type f)) src)
        (is (nil? (:name f)) src))))
  (testing "namespaced-head keyword path unchanged"
    (let [f (first (:forms (parse/file-outline "(s/def ::parcela string?)")))]
      (is (= :def (:type f)))
      (is (= "parcela" (:name f)))))
  (testing "meta-wrapped defn name unchanged"
    (let [f (first (:forms (parse/file-outline "(defn ^:private foo [x] x)")))]
      (is (= :defn (:type f)))
      (is (= "foo" (:name f)))
      (is (true? (:private? f)))))
  (testing "plain calls stay :other/nil"
    (let [f (first (:forms (parse/file-outline "(foo bar)")))]
      (is (= :other (:type f)))
      (is (nil? (:name f)))))
  (testing "nested def-prefixed junk under a wrapper stays invisible"
    (let [forms (:forms (parse/file-outline "(when x (default-thing 1 2 3))"))]
      (is (= 1 (count forms)))
      (is (= [:other nil] ((juxt :type :name) (first forms)))))))

(deftest extract-form-at-line-test
  (testing "Extracts form containing target line"
    (let [;; Find the line of greet
          {:keys [forms]} (parse/file-outline full-source)
          greet-line (:line (first (filter #(= "greet" (:name %)) forms)))
          result (parse/extract-form-at-line full-source greet-line)]
      (is (some? result))
      (is (= "greet" (:name result)))))

  (testing "Returns nil for line 999"
    (is (nil? (parse/extract-form-at-line full-source 999)))))

(deftest unreadable-form-is-isolated-not-fatal-to-the-file
  (testing "a top-level form the tools.reader backend rejects (the multi-slash
            symbol a/b/c) drops ONLY itself — every other form still outlines,
            with file line numbers preserved"
    (let [src (str "(ns fake.rough)\n"           ; line 1
                   "\n"                            ; line 2
                   "(defn good [] 1)\n"            ; line 3
                   "\n"                            ; line 4
                   "(defn bad [] (name 'a/b/c))\n" ; line 5 — reader rejects
                   "\n"                            ; line 6
                   "(defn also-good [] 2)\n")      ; line 7
          names (mapv :name (:forms (parse/file-outline src)))]
      (is (= ["fake.rough" "good" "also-good"] names)
          "the unreadable form is gone; the readable ones remain")
      (is (= "good" (:name (parse/extract-form-at-line src 3))))
      (is (nil? (parse/extract-form-at-line src 5))
          "the unreadable form yields nothing, not a throw")
      (is (= "also-good" (:name (parse/extract-form-at-line src 7)))
          "a form AFTER the unreadable one still extracts")
      (is (= 7 (:start-line (parse/extract-form-at-line src 7)))
          "absolute line numbers are preserved by blank-line substitution"))))

;; =============================================================================
;; Structural pattern search tests
;; =============================================================================

(deftest find-forms-matching-test
  (testing "Filter by type"
    (let [defns (parse/find-forms-matching full-source {:type :defn})]
      (is (= 3 (count defns)))  ;; greet, multi, complex-fn (not defn-)
      (is (every? #(= :defn (:type %)) defns))))

  (testing "Filter by type set"
    (let [all-fns (parse/find-forms-matching full-source {:type #{:defn :defn-}})]
      (is (= 4 (count all-fns)))))

  (testing "Filter by private?"
    (let [privates (parse/find-forms-matching full-source {:private? true})]
      (is (pos? (count privates)))
      (is (every? :private? privates))))

  (testing "Filter by has-docstring?"
    (let [documented (parse/find-forms-matching full-source {:has-docstring? true})]
      (is (pos? (count documented)))
      (is (every? :docstring documented))))

  (testing "Filter by multi-arity"
    (let [multi (parse/find-forms-matching full-source {:multi-arity? true})]
      (is (= 1 (count multi)))
      (is (= "multi" (:name (first multi))))))

  (testing "Filter by name pattern"
    (let [matches (parse/find-forms-matching full-source {:name-pattern "^g"})]
      (is (= 1 (count matches)))
      (is (= "greet" (:name (first matches)))))))

;; =============================================================================
;; Namespace parsing tests
;; =============================================================================

(deftest extract-ns-declaration-test
  (testing "Extracts ns name and requires"
    (let [result (parse/extract-ns-declaration full-source)]
      (is (some? result))
      (is (= "my.example" (:ns-name result)))
      (is (pos? (count (:requires result))))
      (is (some #(= "clojure.string" (:ns %)) (:requires result)))
      (is (some #(= "str" (:as %)) (:requires result)))))

  (testing "Returns nil for source without ns"
    (is (nil? (parse/extract-ns-declaration sample-defn)))))

(deftest source-ns-test
  (testing "reads the name from an ordinary ns form"
    (is (= "my.example" (parse/source-ns sample-ns))))
  (testing "an in-ns form declares a namespace too, and the quote is not part of the name"
    (is (= "demo.subs" (parse/source-ns "(in-ns 'demo.subs)\n(defn a [] 1)"))))
  (testing "metadata on the name is stripped"
    (is (= "my.app.core" (parse/source-ns "(ns ^:no-doc my.app.core)")))
    (is (= "my.app.core" (parse/source-ns "(ns ^{:author \"x\"} my.app.core)")))
    (is (= "my.app.core" (parse/source-ns "(ns ^:no-doc ^{:author \"x\"} my.app.core)"))))
  (testing "the declaration need not be the first form"
    (is (= "later.ns"
           (parse/source-ns ";; a banner\n#_(ns decoy.ns)\n(ns later.ns)"))))
  (testing "nothing to declare"
    (is (nil? (parse/source-ns sample-defn)))
    (is (nil? (parse/source-ns "")))
    (is (nil? (parse/source-ns "   \n\n")))
    (is (nil? (parse/source-ns nil))))
  (testing "never throws — unbalanced input is nil, not an exception"
    (is (nil? (parse/source-ns "(ns broken.ns")))
    (is (nil? (parse/source-ns "(((")))) 
  (testing "agrees with file-outline wherever file-outline has an answer"
    (doseq [src [sample-ns sample-defn "(ns a.b)\n(defn c [] 1)" "(defn d [] 2)"]]
      (when-let [outlined (:ns (parse/file-outline src))]
        (is (= outlined (parse/source-ns src))
            (str "disagreement on " (pr-str src)))))))

;; =============================================================================
;; Structural diff tests
;; =============================================================================

(deftest forms-diff-test
  (let [old-source "(ns my.app)\n\n(defn foo [x] x)\n\n(defn bar [y] y)"
        new-source "(ns my.app)\n\n(defn foo [x y] (+ x y))\n\n(defn baz [z] z)"]
    (testing "Detects added, removed, and changed forms"
      (let [{:keys [added removed changed]} (parse/forms-diff old-source new-source)]
        (is (= 1 (count added)))
        (is (= "baz" (:name (first added))))
        (is (= 1 (count removed)))
        (is (= "bar" (:name (first removed))))
        (is (= 1 (count changed)))
        (is (= "foo" (:name (first changed))))))))
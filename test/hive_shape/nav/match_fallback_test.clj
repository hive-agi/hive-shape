;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav.match-fallback-test
  "Tests for extract-form's broken-source fallback
   (hive-shape.nav.match/extract-form-by-name-fallback, reached through
   hive-shape.core/extract-form).

   Contracts pinned here:
   - a named form is still extractable when a LATER form leaves the file
     unbalanced; the result carries :partial? true and intact line coordinates
   - a qualified :name projects to its short-name candidate on the fallback
     path, and :name in the result is the candidate that actually matched
   - name matching is whitespace-bounded — a form whose name merely extends
     the requested name never wins, whatever its position in the file
   - a fallback miss surfaces {:error \"Extract failed (file has reader
     errors): ...\"} with no :partial? / :form-str
   - parseable source routes through the normal rewrite-clj path (no
     :partial? key), and the fallback mirrors that path's
     :start-line / :end-line / :type / :name on broken/fixed twin fixtures
   - :line lookups get no fallback on broken source"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-shape.core :as sc]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-fx-body
  "Shared twin prefix. Line map: ns 1, item-count 3-4, item 6-7, wounded opens 9."
  (str "(ns my.fx)\n\n"
       "(defn item-count [xs]\n  (count xs))\n\n"
       "(defn item [i]\n  {:id i})\n\n"
       "(defn wounded [z]\n"))

(def ^:private src-broken-later
  "wounded never closes — the whole file fails to parse."
  (str src-fx-body "  (str z\n"))

(def ^:private src-good-later
  "src-broken-later with wounded closed — identical line numbers."
  (str src-fx-body "  (str z))\n"))

(defn- live-form-count
  "Number of top-level forms the Clojure reader still sees in `s`. Comments and
   whitespace do not count; unbalanced source makes the reader throw."
  [s]
  (with-open [r (java.io.PushbackReader. (java.io.StringReader. s))]
    (binding [*read-eval* false]
      (loop [n 0]
        (if (= ::eof (read {:eof ::eof :read-cond :allow} r))
          n
          (recur (inc n)))))))

;; =============================================================================
;; Fixture sanity — the twins really are broken / fixed under an
;; independent clojure.core/read scan
;; =============================================================================

(deftest fixtures-really-break-the-reader
  (testing "the broken twin fails an independent clojure.core/read scan"
    (is (thrown? Exception (live-form-count src-broken-later))))
  (testing "the fixed twin reads whole"
    (is (= 4 (live-form-count src-good-later)))))

;; =============================================================================
;; extract-form — the fallback still serves forms ahead of the breakage
;; =============================================================================

(deftest fallback-extracts-target-despite-later-breakage
  (testing "a form BEFORE the breakage is fully extractable"
    (let [r (sc/extract-form {:source src-broken-later :name "item-count"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (true? (:partial? r)))
      (is (= 3 (:start-line r)))
      (is (= 4 (:end-line r)))
      (is (= :defn (:type r)))
      (is (= "item-count" (:name r)))
      (is (str/includes? (:form-str r) "(count xs)"))))
  (testing "the broken form itself stays addressable, end-line clamped to EOF"
    (let [r (sc/extract-form {:source src-broken-later :name "wounded"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (true? (:partial? r)))
      (is (= 9 (:start-line r)))
      (is (= 10 (:end-line r)))
      (is (str/includes? (:form-str r) "(str z")))))

(deftest fallback-projects-qualified-anchor
  (testing "a qualified :name resolves via its short-name projection"
    (doseq [[n expected-name expected-line]
            [["my.fx/item"       "item"       6]
             ["my.fx/item-count" "item-count" 3]]]
      (let [r (sc/extract-form {:source src-broken-later :name n})]
        (is (nil? (:error r)) n)
        (is (true? (:partial? r)) n)
        (is (= expected-name (:name r)) n)
        (is (= expected-line (:start-line r)) n)))))

(deftest fallback-name-match-is-whitespace-bounded
  (testing "the shorter of two prefix-sharing names never grabs the longer form"
    (let [r (sc/extract-form {:source src-broken-later :name "item"})]
      (is (= 6 (:start-line r)))
      (is (= 7 (:end-line r)))
      (is (= "item" (:name r)))
      (is (str/includes? (:form-str r) "{:id i}"))
      (is (not (str/includes? (:form-str r) "item-count"))
          "the earlier item-count form must not be returned for 'item'")))
  (testing "the longer name still resolves to its own form"
    (let [r (sc/extract-form {:source src-broken-later :name "item-count"})]
      (is (= 3 (:start-line r)))
      (is (= "item-count" (:name r))))))

(deftest fallback-miss-surfaces-reader-error
  (testing "an absent name errors with the reader-errors message, nothing partial"
    (doseq [n ["ghost" "my.fx/ghost" "itemx" "ite"]]
      (let [r (sc/extract-form {:source src-broken-later :name n})]
        (is (str/starts-with? (str (:error r))
                              "Extract failed (file has reader errors):")
            n)
        (is (nil? (:partial? r)) n)
        (is (nil? (:form-str r)) n)))))

;; =============================================================================
;; extract-form — parseable source keeps the rewrite-clj route
;; =============================================================================

(deftest happy-path-keeps-qualified-anchor-on-parser-route
  (testing "parseable source resolves a qualified anchor with no :partial? marker"
    (let [r (sc/extract-form {:source src-good-later :name "my.fx/item"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (not (contains? r :partial?))
          "the rewrite-clj path must not carry the fallback marker")
      (is (= 6 (:start-line r)))
      (is (= 7 (:end-line r)))
      (is (= :defn (:type r)))
      (is (= "item" (:name r))))))

(deftest fallback-mirrors-happy-path-on-twin-fixtures
  (testing "broken and fixed twins agree on the shared contract keys"
    (doseq [n ["item" "item-count" "my.fx/item" "wounded"]]
      (let [ks   [:start-line :end-line :type :name]
            good (select-keys (sc/extract-form {:source src-good-later :name n}) ks)
            bad  (select-keys (sc/extract-form {:source src-broken-later :name n}) ks)]
        (is (seq good) (str n " — twin lookup must actually hit"))
        (is (= good bad) n)))))

(deftest line-lookup-gets-no-fallback
  (testing ":line addressing on broken source errors without the fallback marker"
    (let [r (sc/extract-form {:source src-broken-later :line 3})]
      (is (str/starts-with? (str (:error r)) "Extract failed: "))
      (is (nil? (:partial? r)))
      (is (nil? (:form-str r))))))

;; =============================================================================
;; Generative — the fallback contract holds over arbitrary ns / fn names
;; =============================================================================

(def gen-symbol-segment
  "A non-empty alpha-only segment usable in ns parts or symbol names."
  (gen/let [n (gen/choose 1 8)
            cs (gen/vector gen/char-alpha n)]
    (apply str cs)))

(def gen-ns
  "Generator for a Clojure-shaped namespace string (1-4 dot-separated segments)."
  (gen/let [n (gen/choose 1 4)
            segs (gen/vector gen-symbol-segment n)]
    (str/join "." segs)))

(def gen-sym
  "Generator for a non-blank short symbol string (alpha + optional ?/!/-)."
  (gen/let [head gen-symbol-segment
            tail (gen/elements ["" "?" "!" "-x" "-fn"])]
    (str head tail)))

(defspec fallback-qualified-projection-generative 100
  (prop/for-all [ns-str gen-ns
                 fn-str gen-sym]
    (let [broken (str "(ns " ns-str ")\n\n(defn " fn-str " [x]\n  (inc x)\n")
          r      (sc/extract-form {:source broken
                                   :name   (str ns-str "/" fn-str)})]
      (and (nil? (:error r))
           (true? (:partial? r))
           (= fn-str (:name r))
           (= 3 (:start-line r))
           (str/includes? (:form-str r) (str "(defn " fn-str " "))))))

(defspec fallback-mirrors-happy-path-generative 100
  (prop/for-all [ns-str gen-ns
                 fn-str gen-sym]
    (let [good   (str "(ns " ns-str ")\n\n(defn " fn-str " [x]\n  (inc x))\n")
          broken (str "(ns " ns-str ")\n\n(defn " fn-str " [x]\n  (inc x)\n")
          ks     [:start-line :end-line :type :name]
          g      (select-keys (sc/extract-form {:source good :name fn-str}) ks)
          b      (select-keys (sc/extract-form {:source broken :name fn-str}) ks)]
      (and (boolean (seq g))
           (= g b)))))

(deftest extract-form-resolves-head-qualified-registration-qn
  (let [src (str "(ns payment-flow.auth)\n"
                 "(re-frame/reg-event-db ::redirect-login\n"
                 "  (fn [_ [return-url]] {:db {}}))\n"
                 "(rf/reg-sub ::user\n"
                 "  (fn [db _] (:user db)))\n")]
    (testing "reg-fx/reg-event-db head-qualified qn resolves to the registration form"
      (let [r (sc/extract-form {:source src :name "payment-flow.auth/reg-event-db:redirect-login"})]
        (is (nil? (:error r)))
        (is (= "redirect-login" (:name r)))
        (is (= :reg-event-db (:type r)))
        (is (= 2 (:start-line r)))))
    (testing "reg-sub head-qualified qn"
      (let [r (sc/extract-form {:source src :name "payment-flow.auth/reg-sub:user"})]
        (is (nil? (:error r)))
        (is (= "user" (:name r)))
        (is (= :reg-sub (:type r)))))
    (testing "a head-qualified qn whose HEAD does not match misses (no collapse)"
      (is (some? (:error (sc/extract-form {:source src :name "payment-flow.auth/reg-event-db:user"})))))))

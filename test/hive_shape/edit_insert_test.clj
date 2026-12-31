;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.edit-insert-test
  "Happy-path contract tests for insert-form's three insertion branches
   (:after / :before / EOF), pure :source mode only — no disk.

   Contracts pinned here:
   - the inserted block lands between the anchor and its successor (:after)
     or between the predecessor and the anchor (:before), with one blank
     separator line on the anchor side
   - :insert-line is the blank separator line for :after and EOF appends,
     and the first body line for :before
   - a successful result carries exactly :new-content :new-form-str
     :insert-line :form-count :multi-form?
   - :new-form-str strips only edge newlines, never spaces
   - every top-level form of a multi-form body stays visible to the Clojure
     reader, and comment-flanked bodies never swallow a neighbouring form
   - a source whose last line lacks a trailing newline inserts on all three
     branches and comes back WITHOUT one on EVERY branch: the source's
     trailing-newline state is preserved, which is what lets an install and
     its inverse round-trip byte-exactly

   The refusal guards (:unparseable-source, anchor-not-found, blank body,
   after+before) live in hive-shape.edit-guards-test and are not repeated."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.string :as str]
            [hive-shape.core :as sc]))

;; =============================================================================
;; Fixtures + oracle
;; =============================================================================

(def ^:private src-ok
  "Five-line fixture: ns line 1, alpha line 3, beta line 5."
  (str "(ns my.example)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta [x y] (+ x y))\n"))

(def ^:private src-tight
  "No blank lines between forms — each successor sits directly under its anchor."
  "(ns d)\n(def x 1)\n(def y 2)\n")

(def ^:private src-no-newline
  "Three-line fixture whose last line lacks a trailing newline."
  "(ns demo)\n\n(def x 1)")

(def ^:private result-keys
  "Exact key set of a successful insert-form result."
  #{:new-content :new-form-str :insert-line :form-count :multi-form?})

(defn- live-form-count
  "Number of top-level forms the Clojure reader still sees in `s`. Comments and
   whitespace do not count, so a form swallowed by a line comment is missing."
  [s]
  (with-open [r (java.io.PushbackReader. (java.io.StringReader. s))]
    (binding [*read-eval* false]
      (loop [n 0]
        (if (= ::eof (read {:eof ::eof :read-cond :allow} r))
          n
          (recur (inc n)))))))

;; =============================================================================
;; :after — body lands between anchor and successor
;; =============================================================================

(deftest insert-after-lands-between-anchor-and-successor
  (testing ":after body sits after alpha and before beta, one blank line apart"
    (let [r  (sc/insert-form {:source   src-ok
                              :after    "alpha"
                              :new-body "(defn between [] :mid)"})
          nc (:new-content r)
          ls (vec (str/split-lines nc))]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (< (str/index-of nc "(defn alpha")
             (str/index-of nc "(defn between")
             (str/index-of nc "(defn beta [")))
      (is (= 4 (:insert-line r)))
      (is (= "" (nth ls (dec (:insert-line r))))
          ":insert-line for :after is the blank separator line")
      (is (= "(defn between [] :mid)" (nth ls (:insert-line r)))
          "the body starts on the line after :insert-line")
      (is (= 4 (live-form-count nc))))))

(deftest insert-after-tight-successor-stays-live
  (testing "a successor directly under the anchor survives the splice"
    (let [r  (sc/insert-form {:source src-tight :after "x" :new-body "(def a 9)"})
          nc (:new-content r)]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (< (str/index-of nc "(def x ")
             (str/index-of nc "(def a ")
             (str/index-of nc "(def y ")))
      (is (= 3 (:insert-line r)))
      (is (= 4 (live-form-count nc))))))

;; =============================================================================
;; :before — body lands between predecessor and anchor
;; =============================================================================

(deftest insert-before-lands-between-predecessor-and-anchor
  (testing ":before body sits after alpha and before beta"
    (let [r  (sc/insert-form {:source   src-ok
                              :before   "beta"
                              :new-body "(defn mid [] :m)"})
          nc (:new-content r)
          ls (vec (str/split-lines nc))]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (< (str/index-of nc "(defn alpha")
             (str/index-of nc "(defn mid")
             (str/index-of nc "(defn beta [")))
      (is (= 5 (:insert-line r)))
      (is (= "(defn mid [] :m)" (nth ls (dec (:insert-line r))))
          ":insert-line for :before is the first body line itself")
      (is (= "" (nth ls (:insert-line r)))
          "the blank separator follows the body")
      (is (= 4 (live-form-count nc))))))

(deftest insert-before-first-def-exact-content
  (testing ":before the first def splices body + blank ahead of it, verbatim"
    (let [r (sc/insert-form {:source src-tight :before "x" :new-body "(def a 9)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= "(ns d)\n(def a 9)\n\n(def x 1)\n(def y 2)\n" (:new-content r)))
      (is (= 2 (:insert-line r)))
      (is (= 4 (live-form-count (:new-content r)))))))

(deftest insert-preserves-source-trailing-newline-state
  (testing "a POSIX-terminated source comes back terminated on every branch"
    (doseq [[label params] [["EOF"     {:source src-tight :new-body "(def a 9)"}]
                            [":after"  {:source src-tight :new-body "(def a 9)" :after "x"}]
                            [":before" {:source src-tight :new-body "(def a 9)" :before "x"}]]]
      (let [r (sc/insert-form params)]
        (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
        (is (str/ends-with? (:new-content r) "\n")
            (str label " dropped the source's trailing newline"))
        (is (= 4 (live-form-count (:new-content r))) label))))
  (testing "an unterminated source stays unterminated — no gratuitous newline"
    (doseq [[label params] [[":after"  {:source src-no-newline :new-body "(def a 1)" :after "x"}]
                            [":before" {:source src-no-newline :new-body "(def a 1)" :before "x"}]]]
      (let [r (sc/insert-form params)]
        (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
        (is (not (str/ends-with? (:new-content r) "\n")) label)))))

;; =============================================================================
;; EOF — no anchor appends at end of file
;; =============================================================================

(deftest eof-append-exact-content
  (testing "EOF append emits trimmed source + blank line + body + newline"
    (let [r  (sc/insert-form {:source src-ok :new-body "(def z 9)"})
          nc (:new-content r)
          ls (vec (str/split-lines nc))]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= (str "(ns my.example)\n\n"
                  "(defn alpha [x] (inc x))\n\n"
                  "(defn beta [x y] (+ x y))\n\n"
                  "(def z 9)\n")
             nc))
      (is (= 6 (:insert-line r)))
      (is (= "" (nth ls (dec (:insert-line r))))
          ":insert-line for EOF is the blank separator line")
      (is (= "(def z 9)" (nth ls (:insert-line r))))
      (is (= 4 (live-form-count nc))))))

;; =============================================================================
;; Multi-form body — reported whole, landed whole, on every branch
;; =============================================================================

(deftest multi-form-body-lands-whole-on-every-branch
  (testing "a 3-form body reports :form-count 3 and every form stays live"
    (let [body "(def a 1)\n(def b 2)\n(defn c [] (+ a b))"]
      (doseq [[label params expected-line]
              [["EOF"     {:source src-ok :new-body body} 6]
               [":after"  {:source src-ok :new-body body :after "alpha"} 4]
               [":before" {:source src-ok :new-body body :before "beta"} 5]]]
        (let [r (sc/insert-form params)]
          (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
          (is (= 3 (:form-count r)) label)
          (is (true? (:multi-form? r)) label)
          (is (= expected-line (:insert-line r)) label)
          (is (str/includes? (:new-form-str r) "(defn c [] (+ a b))") label)
          (is (str/includes? (:new-content r) "(def a 1)") label)
          (is (str/includes? (:new-content r) "(def b 2)") label)
          (is (= 6 (live-form-count (:new-content r)))
              (str label ": ns + alpha + beta + 3 inserted forms")))))))

;; =============================================================================
;; Comment-flanked body — comments intact, neighbours never swallowed
;; =============================================================================

(deftest comment-flanked-body-keeps-neighbours-live
  (testing "leading + trailing comments land verbatim without eating a form"
    (let [body ";; pre\n(def a 1)\n;; post"]
      (doseq [[label params]
              [["EOF"     {:source src-tight :new-body body}]
               [":after"  {:source src-tight :new-body body :after "x"}]
               [":before" {:source src-tight :new-body body :before "y"}]]]
        (let [r (sc/insert-form params)]
          (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
          (is (= 1 (:form-count r)) label)
          (is (false? (:multi-form? r)) label)
          (is (str/includes? (:new-content r) ";; pre") label)
          (is (str/includes? (:new-content r) ";; post") label)
          (is (= 4 (live-form-count (:new-content r)))
              (str label ": ns + x + y + a all still read")))))))

;; =============================================================================
;; Result-shape contract
;; =============================================================================

(deftest result-keys-are-exactly-the-contract
  (testing "success carries exactly the five documented keys on every branch"
    (doseq [[label params]
            [["EOF"     {:source src-ok :new-body "(def a 1)"}]
             [":after"  {:source src-ok :new-body "(def a 1)" :after "alpha"}]
             [":before" {:source src-ok :new-body "(def a 1)" :before "beta"}]]]
      (let [r (sc/insert-form params)]
        (is (= result-keys (set (keys r))) label)))))

(deftest new-form-str-strips-only-edge-newlines
  (testing "edge newlines are trimmed; interior and edge spaces survive"
    (let [r (sc/insert-form {:source   src-tight
                             :new-body "\n\n  (def a 1)  \n\n"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= "  (def a 1)  " (:new-form-str r)))
      (is (= 1 (:form-count r)))
      (is (str/includes? (:new-content r) "  (def a 1)  "))
      (is (= 4 (live-form-count (:new-content r)))))))

;; =============================================================================
;; Source whose last line lacks a trailing newline
;; =============================================================================

(deftest source-without-trailing-newline-inserts-on-every-branch
  (testing "missing final newline never breaks insertion; content pinned verbatim,
            and NO branch adds a terminator the source did not have"
    (doseq [[label params expected-line expected-content]
            [["EOF"     {:source src-no-newline :new-body "(def a 1)"}
              4 "(ns demo)\n\n(def x 1)\n\n(def a 1)"]
             [":after"  {:source src-no-newline :new-body "(def a 1)" :after "x"}
              4 "(ns demo)\n\n(def x 1)\n\n(def a 1)"]
             [":before" {:source src-no-newline :new-body "(def a 1)" :before "x"}
              3 "(ns demo)\n\n(def a 1)\n\n(def x 1)"]]]
      (let [r (sc/insert-form params)]
        (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
        (is (= expected-content (:new-content r)) label)
        (is (= expected-line (:insert-line r)) label)
        (is (= 3 (live-form-count (:new-content r))) label)))))

;; =============================================================================
;; Properties
;; =============================================================================

(def gen-symbol-segment
  "A non-empty alpha-only segment usable in ns parts or symbol names."
  (gen/let [n (gen/choose 1 8)
            cs (gen/vector gen/char-alpha n)]
    (apply str cs)))

(def gen-ns
  "Generator for a Clojure-shaped namespace string (1–4 dot-separated segments)."
  (gen/let [n (gen/choose 1 4)
            segs (gen/vector gen-symbol-segment n)]
    (str/join "." segs)))

(defspec insert-form-eof-append-reports-and-lands-every-form 100
  (prop/for-all [[ns-str src-names body-names]
                 (gen/let [ns-str     gen-ns
                           k          (gen/choose 1 4)
                           m          (gen/choose 1 4)
                           src-names  (gen/vector gen-symbol-segment k)
                           body-names (gen/vector gen-symbol-segment m)]
                   [ns-str src-names body-names])]
    (let [source (str "(ns " ns-str ")\n\n"
                      (str/join "\n" (map #(str "(def " % " 1)") src-names))
                      "\n")
          body   (str/join "\n" (map #(str "(def " % " 2)") body-names))
          m      (count body-names)
          r      (sc/insert-form {:source source :new-body body})]
      (and (nil? (:error r))
           (= result-keys (set (keys r)))
           (= m (:form-count r))
           (= (> m 1) (:multi-form? r))
           (str/ends-with? (:new-content r) "\n")
           (= (+ 1 (count src-names) m)
              (live-form-count (:new-content r)))))))

(defspec insert-form-after-anchor-lands-between-neighbours 100
  (prop/for-all [[ns-str names idx]
                 (gen/let [ns-str gen-ns
                           k      (gen/choose 2 5)
                           names  (gen/vector-distinct gen-symbol-segment
                                                       {:num-elements k})
                           idx    (gen/choose 0 (dec k))]
                   [ns-str names idx])]
    (let [source    (str "(ns " ns-str ")\n\n"
                         (str/join "\n" (map #(str "(def " % " 1)") names))
                         "\n")
          anchor    (nth names idx)
          body-name (str anchor "9")
          r         (sc/insert-form {:source   source
                                     :after    anchor
                                     :new-body (str "(def " body-name " 2)")})
          nc        (:new-content r)
          pos       #(some-> nc (str/index-of (str "(def " % " ")))
          a-pos     (pos anchor)
          b-pos     (pos body-name)
          succ      (when (< (inc idx) (count names)) (nth names (inc idx)))
          s-pos     (some-> succ pos)]
      (and (nil? (:error r))
           (= (+ 4 idx) (:insert-line r))
           (some? a-pos)
           (some? b-pos)
           (< a-pos b-pos)
           (or (nil? succ) (and (some? s-pos) (< b-pos s-pos)))
           (= (+ 2 (count names)) (live-form-count nc))))))

(deftest eof-append-preserves-the-trailing-newline-state
  (testing "insert-form's docstring promises this; the EOF branch used to
            append a newline unconditionally"
    (let [unterminated "(ns t)\n\n(defn f [a] a)"
          terminated   "(ns t)\n\n(defn f [a] a)\n"]
      (testing "an unterminated source comes back unterminated"
        (let [out (:new-content (sc/insert-form {:source unterminated
                                                 :new-body "(defn g [b] b)"}))]
          (is (not (str/ends-with? out "\n"))
              "EOF append terminated a file that was not terminated")
          (is (str/ends-with? out "(defn g [b] b)"))))
      (testing "a terminated source comes back terminated"
        (let [out (:new-content (sc/insert-form {:source terminated
                                                 :new-body "(defn g [b] b)"}))]
          (is (str/ends-with? out "(defn g [b] b)\n"))))
      (testing "the anchored branches were never affected, and still are not"
        (doseq [[label opts] [[":after"  {:after "f"}]
                              [":before" {:before "f"}]]]
          (let [out (:new-content (sc/insert-form
                                   (merge {:source unterminated
                                           :new-body "(defn g [b] b)"} opts)))]
            (is (not (str/ends-with? out "\n"))
                (str label " terminated an unterminated source"))))))))

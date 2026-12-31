;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.edit-guards-test
  "Regression tests for the four editing-primitive defects diagnosed from the
   2026-07-21 carto battle-test batch.

   Contracts pinned here:
   - insert-form reports every top-level form it writes, via :form-count /
     :multi-form? and a whole :new-form-str
   - insert-form refuses an unparseable SOURCE on all three branches with
     :reason :unparseable-source, while .cljel elisp tokens still append and
     are never rewritten on disk
   - splice-form-at preserves comment trivia — leading, trailing and
     interleaved — without disturbing :form-count, :replaced-lines or :col
   - extract-form's broken-source fallback accepts qualified names and honours
     a ::dispatch discriminator, while keeping source-qualified defmethods
     addressable by their verbatim name"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-shape.core :as sc]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src-ok
  (str "(ns my.example)\n\n"
       "(defn alpha [x] (inc x))\n\n"
       "(defn beta [x y] (+ x y))\n"))

(def ^:private src-broken
  "Unbalanced on purpose: alpha is missing its closing paren."
  (str "(ns my.example)\n\n"
       "(defn alpha [x] (inc x)\n"))

(def ^:private src-broken-mm
  "Multimethod family whose trailing defn leaves a string open on purpose.
   Line map: defmulti 3, :basic 5, :premium 9, print-method 13, tail 17."
  (str "(ns my.mm)\n\n"
       "(defmulti calc :kind)\n\n"
       "(defmethod calc :basic\n  [m]\n  (:v m))\n\n"
       "(defmethod calc :premium\n  [m]\n  (* 2 (:v m)))\n\n"
       "(defmethod clojure.core/print-method Long\n  [x w]\n  (.write w \"L\"))\n\n"
       "(defn tail [z]\n  (str z \"unterminated\n"))

(def ^:private src-good-mm
  "src-broken-mm with the dangling string closed — same line numbers."
  (str src-broken-mm "ok\"))\n"))

(def ^:private src-demo
  "Three-line fixture pinning insert-line arithmetic: 4 (EOF), 4 (:after x), 3 (:before x)."
  "(ns demo)\n\n(def x 1)\n")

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
;; insert-form — a multi-form :new-body is refused
;; =============================================================================

(deftest insert-form-multi-form-reports-every-form
  (testing "a multi-form :new-body is written whole AND reported whole"
    (doseq [[label params expected-line]
            [["EOF"     {:source src-demo :new-body "(def a 1)\n(def b 2)"} 4]
             [":after"  {:source src-demo :new-body "(def a 1)\n(def b 2)" :after "x"} 4]
             [":before" {:source src-demo :new-body "(def a 1)\n(def b 2)" :before "x"} 3]]]
      (let [r (sc/insert-form params)]
        (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
        (is (= 2 (:form-count r)) label)
        (is (true? (:multi-form? r)) label)
        (is (str/includes? (:new-form-str r) "(def b 2)") label)
        (is (str/includes? (:new-content r) "(def a 1)") label)
        (is (str/includes? (:new-content r) "(def b 2)") label)
        (is (= expected-line (:insert-line r)) label)))))

(deftest insert-form-single-form-metadata-stable
  (testing "single-form inserts keep byte-identical legacy metadata"
    (doseq [[label params expected-line]
            [["EOF"     {:source src-demo :new-body "(def a 1)"} 4]
             [":after"  {:source src-demo :new-body "(def a 1)" :after "x"} 4]
             [":before" {:source src-demo :new-body "(def a 1)" :before "x"} 3]]]
      (let [r (sc/insert-form params)]
        (is (nil? (:error r)) label)
        (is (= "(def a 1)" (:new-form-str r)) label)
        (is (= 1 (:form-count r)) label)
        (is (false? (:multi-form? r)) label)
        (is (= expected-line (:insert-line r)) label)))))

(deftest insert-form-leading-comment-reported
  (testing "a comment ahead of the form is written AND reported"
    (let [r (sc/insert-form {:source src-demo :new-body ";; doc\n(def a 1)"})]
      (is (nil? (:error r)))
      (is (= 1 (:form-count r)))
      (is (str/includes? (:new-form-str r) ";; doc"))
      (is (str/includes? (:new-content r) ";; doc")))))

(deftest insert-form-uneval-counts-as-form
  (testing "#_ uneval counts as a form and the trailing real def is reported"
    (let [r (sc/insert-form {:source src-demo :new-body "#_(def a 1) (def b 2)"})]
      (is (= 2 (:form-count r)))
      (is (str/includes? (:new-form-str r) "(def b 2)")))))

(deftest insert-form-comment-only-still-succeeds
  (testing "comment-only content is legal top-level content with :form-count 0"
    (let [r (sc/insert-form {:source src-demo :new-body ";; banner"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= 0 (:form-count r)))
      (is (false? (:multi-form? r)))
      (is (str/includes? (:new-content r) ";; banner")))))

(deftest insert-form-error-paths-unchanged
  (testing "legacy guard messages are preserved"
    (is (= "insert-form requires :new-body"
           (:error (sc/insert-form {:source src-demo :new-body "   "}))))
    (is (= "Specify :after or :before, not both"
           (:error (sc/insert-form {:source   src-demo :new-body "(def a 1)"
                                    :after    "x" :before "x"}))))
    (is (= "Anchor form 'nope' not found"
           (:error (sc/insert-form {:source src-demo :new-body "(def a 1)" :after "nope"})))))
  (testing "an unbalanced :new-body is enriched with a delimiter-count hint,
            not the bare \"Insert failed: Unexpected EOF\" (SHAPE-PAREN-HINT)"
    (let [r (sc/insert-form {:source src-demo :new-body "(def a"})]
      (is (= :unbalanced-body (:reason r)))
      (is (str/starts-with? (:error r) "new-body is unbalanced:"))
      (is (= {:paren 1} (:missing r)))
      (is (nil? (:new-content r)) "nothing is inserted on an unbalanced body"))))

(deftest insert-form-single-form-still-appends
  (testing "the guard does not regress an ordinary single-form EOF append"
    (let [r (sc/insert-form {:source   src-ok
                             :new-body "(defn gamma [] :done)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (str/includes? (:new-content r) "(defn gamma [] :done)"))
      (is (str/includes? (:new-content r) "(defn alpha")))))

(deftest insert-form-after-anchor-still-works
  (testing ":after anchoring is unaffected by the new guards"
    (let [r (sc/insert-form {:source   src-ok
                             :after    "alpha"
                             :new-body "(defn between [] :mid)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (str/includes? (:new-content r) "(defn between [] :mid)")))))

;; =============================================================================
;; insert-form — an unparseable RESULT is refused
;; =============================================================================

(deftest insert-form-refuses-unparseable-source
  (testing "EOF append onto a broken file is refused, not written"
    (let [r (sc/insert-form {:source   src-broken
                             :new-body "(defn beta [] :b)"})]
      (is (some? (:error r)))
      (is (= :unparseable-source (:reason r)))
      (is (nil? (:new-content r))))))

(deftest insert-form-refuses-dangling-uneval
  (testing "source with a dangling #_ is refused though the result would parse"
    (let [r (sc/insert-form {:source "(ns foo)\n\n#_\n" :new-body "(defn b [y] y)"})]
      (is (some? (:error r)))
      (is (= :unparseable-source (:reason r)))
      (is (nil? (:new-content r))))))

(deftest insert-form-anchor-branches-fail-fast-uniformly
  (testing ":after and :before share the EOF branch's unparseable-source contract"
    (doseq [k [:after :before]]
      (let [r (sc/insert-form (assoc {:source   src-broken
                                      :new-body "(defn beta [] :b)"}
                                     k "alpha"))]
        (is (some? (:error r)) (str k))
        (is (= :unparseable-source (:reason r)) (str k))
        (is (nil? (:new-content r)) (str k))))))

(deftest insert-form-cljel-append-not-rejected
  (testing "elisp tokens clear the guard via normalisation but are not rewritten"
    (let [r (sc/insert-form {:file     "/x/y.cljel"
                             :source   "(defun foo ()\n  (1+ 41))\n"
                             :new-body "(defun bar () 1)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (str/includes? (:new-content r) "(1+ 41)"))
      (is (str/includes? (:new-content r) "(defun bar () 1)")))))

(deftest insert-form-empty-source-still-appends
  (testing "empty and whitespace-only sources parse, so an append still lands"
    (doseq [s ["" "\n\n  \n"]]
      (let [r (sc/insert-form {:source s :new-body "(def a 1)"})]
        (is (nil? (:error r)) (pr-str s))
        (is (str/includes? (:new-content r) "(def a 1)") (pr-str s))))))

(deftest insert-form-exotic-clojure-not-rejected
  (testing "valid-but-exotic reader forms are not false-positived by the guard"
    (doseq [s ["#=(+ 1 2)\n" "#inst \"2020-01-01\"\n" "#js {:a 1}\n"
               "(ns a)\n#?@(:clj [1 2])\n" "#_#_ a b\n" "#::foo{:a 1}\n"
               "#\"[a-z]+\"\n" "(list \\a \\space \\newline)\n"]]
      (let [r (sc/insert-form {:source s :new-body "(def zz 1)"})]
        (is (nil? (:error r)) (str "false positive on " (pr-str s)))))))

;; =============================================================================
;; splice-form-at — leading comment trivia survives
;; =============================================================================

(deftest splice-preserves-leading-comment
  (testing "a comment ahead of the replacement form is not dropped"
    (let [r (sc/splice-form-at {:source   src-ok
                                :line     3
                                :new-body ";; doubles x\n(defn alpha [x] (* x 2))"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (str/includes? (:new-content r) ";; doubles x"))
      (is (str/includes? (:new-content r) "(* x 2)"))
      (is (not (str/includes? (:new-content r) "(inc x)")))
      (is (= 1 (:form-count r)))
      (is (false? (:multi-form? r)))
      (is (not= src-ok (:new-content r))
          "content must actually change, else callers see a false :unchanged? true"))))

(deftest splice-no-comment-uses-zipper-path
  (testing "comment-free single-form splices keep their existing behaviour"
    (let [r (sc/splice-form-at {:source   src-ok
                                :line     3
                                :new-body "(defn alpha [x] (* x 3))"})]
      (is (nil? (:error r)))
      (is (= 1 (:form-count r)))
      (is (false? (:multi-form? r)))
      (is (str/includes? (:new-content r) "(* x 3)")))))

(deftest splice-preserves-trailing-comment
  (testing "trailing comments survive, same-line and own-line"
    (doseq [[label body needle]
            [["same-line" "(defn alpha [x] (* x 2)) ;; tail"   ";; tail"]
             ["own-line"  "(defn alpha [x] (* x 2))\n;; after" ";; after"]]]
      (let [r (sc/splice-form-at {:source src-ok :line 3 :new-body body})]
        (is (nil? (:error r)) label)
        (is (str/includes? (:new-content r) needle) label)
        (is (str/includes? (:new-content r) "(* x 2)") label)
        (is (= 3 (live-form-count src-ok)) "fixture sanity")
        (is (= 3 (live-form-count (:new-content r)))
            (str label " — no top-level form may be commented out, got: "
                 (pr-str (:new-content r)))))))
  (testing "with no same-line successor the comment is not newline-terminated"
    (let [r (sc/splice-form-at {:source   src-ok :line 3
                                :new-body "(defn alpha [x] (* x 2)) ;; tail"})]
      (is (str/includes? (:new-content r) ";; tail\n\n(defn beta")
          (str "layout drift: " (pr-str (:new-content r)))))))

(deftest splice-trailing-comment-preserves-same-line-sibling
  (testing "a trailing-comment body never comments out a same-line successor"
    (let [src "(ns demo)\n\n(m/=> foo :any) (s/fdef foo :ret any?)\n\n(defn foo [] 1)\n"]
      (is (= 4 (live-form-count src)) "fixture sanity")
      (doseq [[label params]
              [["col given"        {:source src :line 3 :col 1
                                    :new-body "(m/=> foo :int) ;; note"}]
               ["col omitted"      {:source src :line 3
                                    :new-body "(m/=> foo :int) ;; note"}]
               ["own-line comment" {:source src :line 3 :col 1
                                    :new-body "(m/=> foo :int)\n;; note"}]]]
        (let [r       (sc/splice-form-at params)
              content (:new-content r)]
          (is (nil? (:error r)) label)
          (is (= 4 (live-form-count content))
              (str label " — the same-line satellite must stay live code, got: "
                   (pr-str content)))
          (is (str/includes? content "(s/fdef foo :ret any?)") label)
          (is (str/includes? content ";; note") label)
          (is (nil? (re-find #";;[^\n]*\(s/fdef" content))
              (str label " — s/fdef must not sit inside a line comment")))))))

(deftest splice-trailing-comment-preserves-sibling-on-last-line
  (testing "a successor sharing the target's LAST physical line survives"
    (let [src "(ns demo)\n\n(defn foo []\n  1) (def bar 2)\n\n(def z 3)\n"
          r   (sc/splice-form-at {:source src :line 3 :col 1
                                  :new-body "(defn foo [] 2) ;; c"})]
      (is (nil? (:error r)))
      (is (= 4 (live-form-count src)) "fixture sanity")
      (is (= 4 (live-form-count (:new-content r)))
          (str "sibling lost: " (pr-str (:new-content r))))
      (is (str/includes? (:new-content r) "(def bar 2)")))))

(deftest splice-comment-body-replaced-lines-stable
  (testing ":replaced-lines stays the OLD form span on the single-form path"
    (let [src "(ns demo)\n\n(defn foo\n  []\n  1)\n\n(defn bar [] 2)\n"
          r   (sc/splice-form-at {:source src :line 3 :new-body ";; note\n(defn foo [] 9)"})]
      (is (nil? (:error r)))
      (is (= [3 5] (:replaced-lines r)))
      (is (= 1 (:form-count r))))))

(deftest splice-comment-body-respects-col
  (testing ":col disambiguation survives a comment-carrying body"
    (let [src     "(m/=> foo :any) (s/fdef foo :ret any?)\n(defn bar [] 2)\n"
          r       (sc/splice-form-at {:source   src :line 1 :col 17
                                      :new-body ";; spec\n(s/fdef foo :ret nil?)"})
          content (:new-content r)]
      (is (nil? (:error r)))
      (is (str/includes? content "m/=>"))
      (is (str/includes? content ";; spec"))
      (is (not (str/includes? content ":ret any?"))))))

(deftest splice-comment-only-body-still-errors
  (testing "a body carrying comments but no form is still refused"
    (let [r (sc/splice-form-at {:source src-ok :line 3 :new-body ";; just a comment"})]
      (is (some? (:error r))))))

;; =============================================================================
;; splice-form-at — :col and same-line survival hold for every :new-body size
;; =============================================================================

(def ^:private src-satellite
  "SCHEMA-AA-7 layout: two top-level forms sharing physical line 1."
  "(m/=> foo :any) (s/fdef foo :ret any?)\n(defn bar [] 2)\n")

(def ^:private src-last-line-sibling
  "A successor sharing the target's LAST physical line, not its first."
  "(ns demo)\n\n(defn foo []\n  1) (def bar 2)\n\n(def z 3)\n")

(deftest splice-multi-form-honours-col
  (testing ":col selects the target whatever :new-body's form count"
    (is (= 3 (live-form-count src-satellite)) "fixture sanity")
    (doseq [[label body expected-live]
            [["single" "(s/fdef foo :ret nil?)"                  3]
             ["multi"  "(s/fdef foo :ret nil?)\n(def helper 1)"  4]]]
      (let [r       (sc/splice-form-at {:source   src-satellite
                                        :line     1 :col 17
                                        :new-body body})
            content (:new-content r)]
        (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
        (is (= "(s/fdef foo :ret any?)" (:old-form-str r))
            (str label " — :col must report the form it replaced"))
        (is (str/includes? content "(m/=> foo :any)")
            (str label " — the col-1 satellite must survive, got: " (pr-str content)))
        (is (not (str/includes? content ":ret any?")) label)
        (is (= expected-live (live-form-count content))
            (str label " — form annihilated, got: " (pr-str content)))))))

(deftest splice-multi-form-bogus-col-refuses
  (testing ":col matching no top-level form start never splices over a neighbour"
    (doseq [[label body]
            [["single" "(s/fdef foo :ret nil?)"]
             ["multi"  "(s/fdef foo :ret nil?)\n(def helper 1)"]]]
      (let [r (sc/splice-form-at {:source src-satellite :line 1 :col 9
                                  :new-body body})]
        (is (some? (:error r)) (str label " — a stale :col must be refused"))
        (is (nil? (:new-content r))
            (str label " — a refusal must not carry content, got: "
                 (pr-str (:new-content r))))))))

(deftest splice-multi-form-keeps-sibling-on-last-line
  (testing "a multi-form body never deletes a form sharing the target's lines"
    (is (= 4 (live-form-count src-last-line-sibling)) "fixture sanity")
    (let [r       (sc/splice-form-at {:source   src-last-line-sibling
                                      :line     3
                                      :new-body "(defn foo [] 2)\n(def extra 4)"})
          content (:new-content r)]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (str/includes? content "(def bar 2)")
          (str "sibling lost: " (pr-str content)))
      (is (str/includes? content "(def extra 4)"))
      (is (= 5 (live-form-count content))
          (str "one form replaced by two must grow the file, got: " (pr-str content))))))

(deftest splice-multi-form-trailing-comment-keeps-successor-live
  (testing "a multi-form body ending in a comment does not swallow the successor"
    (let [src "(ns demo)\n\n(m/=> foo :any) (s/fdef foo :ret any?)\n\n(defn foo [] 1)\n"]
      (is (= 4 (live-form-count src)) "fixture sanity")
      (doseq [[label params]
              [["col given"   {:source src :line 3 :col 1
                               :new-body "(def h 1)\n(m/=> foo :int) ;; note"}]
               ["col omitted" {:source src :line 3
                               :new-body "(def h 1)\n(m/=> foo :int) ;; note"}]]]
        (let [r       (sc/splice-form-at params)
              content (:new-content r)]
          (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
          (is (nil? (re-find #";;[^\n]*\(s/fdef" content))
              (str label " — s/fdef must not sit inside a line comment, got: "
                   (pr-str content)))
          (is (str/includes? content "(s/fdef foo :ret any?)") label)
          (is (= 5 (live-form-count content))
              (str label " — the same-line satellite must stay live code, got: "
                   (pr-str content))))))))

(deftest splice-trailing-comment-preserves-multiline-successor
  (testing "a same-line successor spanning several lines is not absorbed"
    (let [src "(ns demo)\n\n(m/=> foo :any) (s/fdef foo\n  :ret any?)\n\n(defn foo [] 1)\n"]
      (is (= 4 (live-form-count src)) "fixture sanity")
      (doseq [[label body expected-live]
              [["single" "(m/=> foo :int) ;; note"                  4]
               ["multi"  "(def h 1)\n(m/=> foo :int) ;; note"       5]]]
        (let [r       (sc/splice-form-at {:source src :line 3 :col 1 :new-body body})
              content (:new-content r)]
          (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
          (is (nil? (re-find #";;[^\n]*\(s/fdef" content))
              (str label " — s/fdef must not sit inside a line comment, got: "
                   (pr-str content)))
          (is (= expected-live (live-form-count content))
              (str label " — multiline successor absorbed, got: " (pr-str content))))))))

(deftest splice-multi-form-replaced-lines-is-old-span
  (testing ":replaced-lines is the OLD form span whatever the body's form count"
    (let [src "(ns demo)\n\n(defn foo\n  []\n  1)\n\n(defn bar [] 2)\n"]
      (doseq [[label body]
              [["single" "(defn foo [] 9)"]
               ["multi"  "(def k 1)\n(defn foo [] 9)"]]]
        (let [r (sc/splice-form-at {:source src :line 3 :new-body body})]
          (is (nil? (:error r)) (str label " unexpected error: " (:error r)))
          (is (= [3 5] (:replaced-lines r)) label))))))

(deftest splice-col-resolves-on-both-anchors
  (testing "an interior :line with the containing form's own col still resolves"
    (let [r (sc/splice-form-at {:source   src-last-line-sibling
                                :line     4 :col 1
                                :new-body "(defn foo [] 9)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= "(defn foo []\n  1)" (:old-form-str r)))
      (is (= 4 (live-form-count (:new-content r))))))
  (testing "a satellite addressed by its own (line, col) resolves too"
    (let [r (sc/splice-form-at {:source   src-last-line-sibling
                                :line     4 :col 6
                                :new-body "(def bar 99)"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (= "(def bar 2)" (:old-form-str r)))
      (is (= [4 4] (:replaced-lines r)))
      (is (str/includes? (:new-content r) "(defn foo []"))
      (is (= 4 (live-form-count (:new-content r)))))))

(deftest splice-degenerate-source-refuses
  (testing "a source holding no top-level form is refused, not overwritten"
    (doseq [[label src] [["comment-only" ";; only a comment\n"]
                         ["blank"        "\n\n   \n"]
                         ["empty"        ""]]]
      (let [r (sc/splice-form-at {:source src :line 1 :new-body "(def q 1)"})]
        (is (some? (:error r)) (str label " — nothing to target"))
        (is (nil? (:new-content r))
            (str label " — a refusal must not carry content, got: "
                 (pr-str (:new-content r))))))))

;; =============================================================================
;; extract-form — a qualified name resolves through the broken-source fallback
;; =============================================================================

(deftest extract-form-fallback-projects-qualified-name
  (testing "a qualified :name reaches the string-scan fallback on broken source"
    (let [r (sc/extract-form {:source src-broken :name "my.example/alpha"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (true? (:partial? r)))
      (is (= "alpha" (:name r)))
      (is (str/includes? (:form-str r) "(defn alpha")))))

(deftest extract-form-bare-name-fallback-unregressed
  (testing "the bare-name fallback still works"
    (let [r (sc/extract-form {:source src-broken :name "alpha"})]
      (is (nil? (:error r)) (str "unexpected error: " (:error r)))
      (is (true? (:partial? r)))
      (is (= "alpha" (:name r))))))

(deftest fallback-fixtures-really-exercise-the-fallback
  (testing "both broken fixtures genuinely fail the parseable path"
    (is (some? (:error (sc/extract-form {:source src-broken    :name "no-such-form"}))))
    (is (some? (:error (sc/extract-form {:source src-broken-mm :name "no-such-form"}))))))

(deftest fallback-honours-dispatch-discriminator
  (testing "a ::dispatch suffix selects the defmethod, never the defmulti"
    (doseq [[n expected] [["my.mm/calc::premium" 9]
                          ["calc::premium"       9]
                          ["my.mm/calc::basic"   5]]]
      (let [r (sc/extract-form {:source src-broken-mm :name n})]
        (is (= expected (:start-line r)) n)
        (is (= :defmethod (:type r)) n)
        (is (not= 3 (:start-line r)) n)))))

(deftest fallback-keeps-source-literal-qualified-defmethod
  (testing "a source-qualified defmethod stays addressable by its verbatim name"
    (let [r (sc/extract-form {:source src-broken-mm :name "clojure.core/print-method"})]
      (is (= 13 (:start-line r)))
      (is (= :defmethod (:type r)))
      (is (= "clojure.core/print-method" (:name r))))))

(deftest fallback-short-names-unchanged
  (testing "bare short names keep working and unknown names still error"
    (let [r (sc/extract-form {:source src-broken-mm :name "calc"})]
      (is (= 3 (:start-line r)))
      (is (= :defmulti (:type r))))
    (doseq [n ["my.mm/nope" "nope"]]
      (is (some? (:error (sc/extract-form {:source src-broken-mm :name n}))) n))))

(deftest fallback-mirrors-happy-path-contract
  (testing "the fallback is a faithful degraded mode of the parseable path"
    (doseq [n ["my.mm/calc::premium" "calc::premium" "my.mm/calc" "calc"]]
      (let [ks   [:start-line :end-line :type :name]
            good (select-keys (sc/extract-form {:source src-good-mm   :name n}) ks)
            bad  (select-keys (sc/extract-form {:source src-broken-mm :name n}) ks)]
        (is (= good bad) n)))))
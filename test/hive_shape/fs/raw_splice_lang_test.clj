;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.raw-splice-lang-test
  "raw-splice on a file a FOREIGN tier claims.

   The verb writes arbitrary text into a file and then asks whether the result
   is still a program. Asking `clojure.tools.reader` that question about a
   `.py` file did not make the write safe, it made it UNREACHABLE: correct
   source was rolled back as `:post-splice-invalid`, so the one general write
   verb served one language however many tiers existed.

   The subject here is hive-shape's OWN reference tier, which ships in the
   artifact and claims `.ref`. That is deliberate: hive-shape must not name a
   tier library to test the chain, and a test that reached for the Python tier
   would be asserting a dependency the registry exists to avoid."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-shape.fs.ops :as ops]
            [hive-shape.lang.reference :as reference]
            [hive-shape.lang.registry :as registry]))

(defn- with-reference-tier
  "Register the reference tier for the duration, then put the registry back.

   The registry is a defonce atom, so a test that registered and walked away
   would be handing every later test a tier it never asked for."
  [f]
  (let [before (registry/tier :reference)]
    (registry/register! reference/descriptor {:replace? true})
    (try (f)
         (finally
           (registry/unregister! :reference)
           (when before (registry/register! before {:replace? true}))))))

(use-fixtures :each with-reference-tier)

(defn- temp-file
  [suffix content]
  (let [f (java.io.File/createTempFile "hive-shape-lang-splice-" suffix)]
    (.deleteOnExit f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- splice!
  [file range new-text]
  (ops/transactional-write!
   [{:op :raw-splice :file file :line-range range :new-text new-text}]))

;; `reference/sample` is:
;;   1  # greet is the entry point.
;;   2  def greet
;;   3    print hello
;;   4
;;   5  def farewell
;;   6    print bye
(def ^:private hello-range
  "`hello` on line 3, end-exclusive."
  {:start {:line 3 :col 9}
   :end   {:line 3 :col 14}})

(def ^:private reference-but-not-clojure
  "Canonical reference source that the Clojure reader REFUSES.

   The unbalanced `(` is the whole point: it makes the two judges disagree, so
   a test can tell which one actually ran. Reference source without it is
   accepted by both -- `diagnose-source` checks delimiter balance, and prose
   with no delimiters balances trivially -- which proves nothing about
   routing."
  "def greet\n  print (hello\n")

(def ^:private paren-hello-range
  "`hello` on line 2 of `reference-but-not-clojure`, end-exclusive."
  {:start {:line 2 :col 10}
   :end   {:line 2 :col 15}})

(deftest a-file-a-foreign-tier-claims-is-gated-by-that-tier
  ;; The whole point. This exact splice was refused before the edit path
  ;; consulted the registry, because reference-language source is not Clojure
  ;; and the Clojure reader was the only judge on offer.
  ;;
  ;; The expectation is DERIVED from the sample rather than restated, so a
  ;; declaration added to the sample for another law does not turn this
  ;; test into a second copy of the fixture that rots.
  (let [file (temp-file ".ref" reference/sample)
        result (splice! file hello-range "HELLO")]
    (is (nil? (:error result))
        (str "refused: " (pr-str result)))
    (is (= (clojure.string/replace-first reference/sample "print hello" "print HELLO")
           (slurp file)))))

(deftest the-tier-refuses-what-the-tier-thinks-is-wrong
  ;; Routing to the tier is only half of it: the tier must still be able to
  ;; REFUSE. A gate that always says yes is not a gate, and swapping a strict
  ;; wrong judge for a permissive one would be the easy wrong fix here.
  ;;
  ;; `def  greet` parses to the same declaration and renders back with one
  ;; space, so the file is legible, means the same thing, and is still not
  ;; canonical -- which is exactly what the reference tier's `verify` exists
  ;; to catch.
  (let [file (temp-file ".ref" reference/sample)
        before (slurp file)
        result (splice! file {:start {:line 2 :col 5} :end {:line 2 :col 5}} " ")]
    (is (= :post-splice-invalid (:reason result))
        "the refusal callers already match on is unchanged")
    (testing "and the diagnostic says WHO refused, and why"
      (is (= :reference (get-in result [:diagnostic :lang/language])))
      (is (= :not-formatted (get-in result [:diagnostic :lang/reason]))))
    (testing "restored byte-identical"
      (is (true? (:rollback-ok? result)))
      (is (= before (slurp file))))))

(deftest a-verify-that-throws-is-a-refusal-not-a-crash
  ;; A tier is third-party code reached by a symbol hive-shape resolves at
  ;; call time. It can throw, and the reference tier genuinely does: its
  ;; `parse` takes `(subs head 4)` of every chunk's first line, so a doubled
  ;; blank line hands it an empty string and it dies with an index error.
  ;;
  ;; That must be a REFUSAL, not an escape. A throw propagating out of the
  ;; gate would abandon the write half-applied, having already written the
  ;; candidate to disk and not yet decided whether to keep it -- the one
  ;; state the transaction exists to make unreachable.
  (let [file (temp-file ".ref" reference/sample)
        before (slurp file)
        result (splice! file {:start {:line 4 :col 1} :end {:line 4 :col 1}} "\n")]
    (is (= :post-splice-invalid (:reason result)))
    (is (= :reference (get-in result [:diagnostic :lang/language])))
    (is (= :verify-threw (get-in result [:diagnostic :lang/reason]))
        "the tier threw, and the throw was turned into a verdict")
    (testing "and the file is exactly as it was"
      (is (true? (:rollback-ok? result)))
      (is (= before (slurp file))))))

(deftest the-clojure-path-is-untouched
  ;; The same bytes in a `.clj` file are claimed by no tier, so they fall
  ;; through to the Clojure reader and are refused there. Widening the gate
  ;; for foreign files must not widen it for Clojure ones.
  (let [file (temp-file ".clj" reference-but-not-clojure)
        before (slurp file)
        result (splice! file paren-hello-range "HELLO")]
    (is (= :post-splice-invalid (:reason result)))
    (is (nil? (get-in result [:diagnostic :lang/language]))
        "no tier claims .clj, so no tier is named in the diagnostic")
    (is (= before (slurp file)))))

(deftest routing-follows-REGISTRATION-not-the-extension
  ;; `.ref` is not special-cased anywhere. The SAME file and the SAME splice
  ;; are refused with the tier registered and accepted without it, which is
  ;; what makes this an extension point rather than a list of blessed
  ;; suffixes -- and is the property that makes it worth anything to the Go,
  ;; Zig, Rust and Python tiers, none of which hive-shape has heard of.
  ;;
  ;; The splice doubles a space (`def  greet`): legible, and not canonical,
  ;; so only the tier has a reason to refuse it.
  (let [double-space {:start {:line 1 :col 4} :end {:line 1 :col 4}}]
    (testing "registered: the tier judges, and refuses"
      (let [file (temp-file ".ref" reference-but-not-clojure)
            before (slurp file)
            result (splice! file double-space " ")]
        (is (= :post-splice-invalid (:reason result)))
        (is (= :reference (get-in result [:diagnostic :lang/language])))
        (is (= before (slurp file)))))

    (testing "unregistered: no syntax judge covers .ref, so the write lands as text"
      ;; Before the :text arm the Clojure reader judged every unclaimed file,
      ;; and refused this one for its unbalanced `(`: the README / CHANGELOG
      ;; / PHP refusals the frictions recorded.
      (registry/unregister! :reference)
      (let [file (temp-file ".ref" reference-but-not-clojure)
            result (splice! file double-space " ")]
        (is (nil? (:error result)) (str "refused: " (pr-str result)))
        (is (= :text (get-in result [:results 0 :diagnostic :lang/language])))
        (is (= "def  greet\n  print (hello\n" (slurp file)))))))

(deftest files-no-judge-covers-are-written-as-text
  ;; The bytes of the recorded refusals: a backtick the Clojure reader reads
  ;; as a syntax-quote, and a PHP docblock whose `*/` it reads as a symbol.
  (doseq [[suffix source range new-text]
          [[".md" "# T\n\nUse `foo` here.\n" {:start {:line 2 :col 1} :end {:line 2 :col 1}} "Inserted.\n"]
           [".php" "<?php\n/** doc */\n$a = \"x\" . \"y\";\n" {:start {:line 3 :col 1} :end {:line 3 :col 1}} "$b = 1;\n"]
           [".sh" "#!/bin/sh\necho `date`\n" {:start {:line 2 :col 1} :end {:line 2 :col 1}} "set -e\n"]]]
    (testing suffix
      (let [file (temp-file suffix source)
            result (splice! file range new-text)]
        (is (nil? (:error result)) (str "refused: " (pr-str result)))
        (is (= :text (get-in result [:results 0 :diagnostic :lang/language])))
        (is (clojure.string/includes? (slurp file) new-text)))))
  (testing "a Clojure-family file with the same bytes is still judged by the reader"
    (let [file (temp-file ".edn" "{:a `}\n")
          before (slurp file)
          result (splice! file {:start {:line 1 :col 1} :end {:line 1 :col 1}} " ")]
      (is (= :post-splice-invalid (:reason result)))
      (is (= before (slurp file))))))

(deftest phel-interop-in-portable-source-does-not-block-repair
  (let [source "(ns demo)\n#?(:phel (php/ :hello) :clj (identity :hello))\n(def x 1)\n"
        file (temp-file ".cljc" source)
        range {:start {:line 3 :col 8} :end {:line 3 :col 9}}
        result (splice! file range "2")]
    (is (nil? (:error result)) (pr-str result))
    (is (= "(ns demo)\n#?(:phel (php/ :hello) :clj (identity :hello))\n(def x 2)\n"
           (slurp file))))
  (let [source "(ns demo)\n#?(:phel (php/ :hello) :clj (identity :hello))\n(def x 1)\n"
        file (temp-file ".cljc" source)
        range {:start {:line 3 :col 8} :end {:line 3 :col 9}}
        result (splice! file range "(")]
    (is (= :post-splice-invalid (:reason result)))
    (is (= source (slurp file))))
  (let [source "(ns demo)\n#?(:phel (php/ :hello) :clj (identity :hello))\n(def x 1)\n"
        file (temp-file ".cljc" source)
        range {:start {:line 3 :col 8} :end {:line 3 :col 9}}
        result (splice! file range "php/")]
    (is (= :post-splice-invalid (:reason result)))
    (is (= source (slurp file)))))

(def ^:private verify-opts-seen (atom nil))

(defn recording-verify
  "A two-arity `:verify` that accepts everything and records its opts."
  [source opts]
  (reset! verify-opts-seen opts)
  source)

(deftest a-foreign-verify-is-told-the-path-it-judges
  ;; A tier whose verdict depends on project context (rustfmt reads the
  ;; crate's edition and rustfmt.toml) can only find that context from the
  ;; file's real location.
  (let [before (registry/tier :path-probe)]
    (registry/register! (assoc reference/descriptor
                               :language :path-probe
                               :extensions #{"pprobe"}
                               :verify 'hive-shape.fs.raw-splice-lang-test/recording-verify)
                        {:replace? true})
    (try
      (let [file (temp-file ".pprobe" "anything")]
        (reset! verify-opts-seen nil)
        (is (:valid? (ops/source-verdict file "anything" {:input "old"})))
        (is (= file (:path @verify-opts-seen)))
        (is (= "old" (:input @verify-opts-seen)) "the caller's opts still arrive")
        (reset! verify-opts-seen nil)
        (is (:valid? (ops/source-verdict file "anything")))
        (is (= file (:path @verify-opts-seen))
            "the path arrives even when the caller passed no opts"))
      (finally
        (registry/unregister! :path-probe)
        (when before (registry/register! before {:replace? true}))))))

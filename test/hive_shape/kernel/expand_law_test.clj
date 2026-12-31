;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.expand-law-test
  "Laws of the expand kernel, plus the cross-runtime arm.

   The laws are the ones macro expansion itself obeys, restated for a table
   that is a value rather than a namespace. Where a law here differs from
   Clojure's, the difference is the point and the test says which."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.emit.generate :as gen]
            [hive-shape.emit.render :as render]
            [hive-shape.kernel.emit :as emit]
            [hive-shape.kernel.expand :as expand]
            [hive-shape.kernel.expand-check :as ec]
            [hive-shape.kernel.runtime-arm :as arm]))

(def ^:private terminator "EXPAND-CHECK-DONE")

(defn- jvm-replay []
  (with-out-str (ec/report)))

;; =============================================================================
;; Laws
;; =============================================================================

(deftest expansion-reaches-a-fixpoint
  (testing "no head of a fully expanded term is still an expander"
    (doseq [f ec/corpus]
      (is (not (expand/expands? ec/algebra (expand/expand ec/algebra f)))
          (pr-str f)))))

(deftest expand-agrees-with-the-last-step-of-expansion
  (testing "the traced and untraced drivers are two loops; they must not drift"
    (doseq [f ec/corpus]
      (is (= (expand/expand ec/algebra f)
             (peek (expand/expansion ec/algebra f)))
          (pr-str f)))))

(deftest expansion-starts-at-the-term-itself
  (testing "the chain is auditable end to end — the input is its first element"
    (doseq [f ec/corpus]
      (is (= f (first (expand/expansion ec/algebra f)))))))

(deftest the-empty-table-is-the-identity
  (testing "the base case of compose: no expanders, no rewriting, anywhere"
    (doseq [f ec/corpus]
      (is (= f (expand/expand-all {} f)) (pr-str f)))))

(deftest quote-is-a-barrier
  (testing "data the generator chose to EMIT is not data it asked to rewrite"
    (is (= '(quote (defport P [f [this]]))
           (expand/expand-all ec/algebra '(quote (defport P [f [this]])))))
    (testing "and the barrier is local — a sibling of the quote still expands"
      (is (= '(do (quote (defconst a 1)) (def b 2))
             (expand/expand-all ec/algebra
                                '(do (quote (defconst a 1)) (defconst b 2))))))))

(deftest expansion-is-outside-in
  ;; The discriminating case. Outside-in, `outer` receives `(inner)` unexpanded
  ;; and quotes it, so `inner` never fires. Bottom-up would have produced
  ;; (quote :expanded). Clojure's own expander is outside-in for the same
  ;; reason: an expander decides what its arguments mean.
  (let [table {'outer (fn [x] (list 'quote x))
               'inner (fn [] :expanded)}]
    (is (= '(quote (inner)) (expand/expand-all table '(outer (inner)))))
    (testing "and an unquoted argument DOES expand"
      (is (= '(do :expanded)
             (expand/expand-all (assoc table 'outer (fn [x] (list 'do x)))
                                '(outer (inner))))))))

(deftest expand-does-not-descend
  (testing "expand rewrites the head only — that is what makes it the
            primitive expand-all walks with"
    (is (= '(when true (defconst a 1))
           (expand/expand ec/algebra '(guarded true (defconst a 1)))))
    (testing "while expand-all finishes the job"
      (is (= '(when true (def a 1))
             (expand/expand-all ec/algebra '(guarded true (defconst a 1))))))))

(deftest collection-type-and-map-order-are-conserved
  (testing "the renderer treats authored order as the author's; expansion may
            not quietly re-key or re-type a literal"
    (let [m (array-map :b '(defconst x 1) :a '(defconst y 2))
          out (expand/expand-all ec/algebra m)]
      (is (map? out))
      (is (= [:b :a] (vec (keys out))))
      (is (= '(def x 1) (get out :b))))
    (is (vector? (expand/expand-all ec/algebra '[(defconst a 1)])))
    (is (set? (expand/expand-all ec/algebra '#{(defconst a 1)})))
    (is (seq? (expand/expand-all ec/algebra '((defconst a 1)))))))

(deftest icodeatom-leaves-survive-the-walk
  (testing "a Raw leaf owns its source text; the walk must not treat the record
            as a map and rebuild it"
    (let [leaf (emit/raw ";; hand-written\n(def x 1)")
          out  (expand/expand-all ec/algebra (list 'do leaf))]
      (is (= leaf (second out)))
      (is (str/includes? (render/render-form out) "hand-written")))))

(deftest divergence-raises-and-names-the-head
  (testing "a looping algebra is a reported error, not a hung process —
            and the report says which head kept firing"
    (let [table {'spin (fn [& args] (apply list 'spin args))}
          ex    (try (expand/expand table '(spin 1) 8)
                     (catch clojure.lang.ExceptionInfo e e))]
      (is (instance? clojure.lang.ExceptionInfo ex))
      (is (= ::expand/diverged (:reason (ex-data ex))))
      (is (= 'spin (:head (ex-data ex))))
      (is (= 8 (:steps (ex-data ex)))))))

(deftest compose-is-ordered
  (testing "later tables win a contested head — that ORDER is the override
            mechanism, so it is a law and not an implementation detail"
    (let [house {'p (fn [] :house)}
          local {'p (fn [] :local)}]
      (is (= :local (expand/expand-all (expand/compose house local) '(p))))
      (is (= :house (expand/expand-all (expand/compose local house) '(p))))
      (is (= #{'p} (expand/heads (expand/compose house local)))))))

(deftest only-symbol-heads-dispatch
  (testing "a computed operator position is an application, not a rewrite site"
    (is (= '((defconst a 1) 2)
           (expand/expand ec/algebra '((defconst a 1) 2))))
    (testing "though expand-all still descends into it"
      (is (= '((def a 1) 2)
             (expand/expand-all ec/algebra '((defconst a 1) 2)))))))

;; =============================================================================
;; The composed pipeline
;; =============================================================================

(deftest generate-is-render-after-expand-all
  (testing "the seam adds nothing of its own"
    (doseq [f ec/corpus]
      (is (= (render/render-form (expand/expand-all ec/algebra f))
             (gen/generate ec/algebra f))
          (pr-str f)))))

(deftest generated-source-reads-back-as-the-expanded-form
  (testing "round-trip: what the generator wrote is what the reader gets"
    (doseq [f ec/corpus
            :let [expanded (expand/expand-all ec/algebra f)]
            ;; `defport` alone renders as a bare symbol; read-string of a
            ;; multi-form string is out of scope for the law.
            :when (not= f 'defport)]
      (is (= expanded (read-string (gen/generate ec/algebra f)))
          (pr-str f)))))

(deftest explain-renders-every-intermediate
  (testing "the audit trail a reader of generated source cannot reconstruct"
    (let [steps (gen/explain ec/algebra '(defstore Cache [get* [this k]]))]
      (is (= 3 (count steps)))
      (is (str/starts-with? (first steps) "(defstore"))
      (is (str/starts-with? (second steps) "(defport"))
      (is (str/starts-with? (nth steps 2) "(defprotocol")))))

;; =============================================================================
;; Cross-runtime arm
;; =============================================================================

(deftest jvm-arm-is-complete
  (testing "the reference replay covers the whole corpus and terminates"
    ;; Leading newline so case 0's header, which starts the string, matches the
    ;; same delimited pattern as every other case.
    (let [replay (str "\n" (jvm-replay))]
      (is (str/includes? replay terminator))
      (doseq [i (range (count ec/corpus))]
        (is (str/includes? replay (str "\n" i "|\n"))
            (str "corpus case " i " missing from the replay"))))))

(deftest ^:integration cljw-arm-agrees
  (arm/check-arm :cljw "HIVE_CLJW_BIN"
                 ["-cp" "src:test" "-m" "hive-shape.kernel.expand-check"]
                 (jvm-replay) terminator))

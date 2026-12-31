;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.expand-check
  "Replay runner for the expand kernel's cross-runtime contract.

   Renders the WHOLE pipeline, not expansion alone: every case goes
   term -> expand-all -> render-form, and the arms are compared as source text.
   That is the claim worth gating — a generator algebra produces the same file
   on every runtime — and it is strictly stronger than comparing expanded data,
   because two runtimes can agree on a set's contents and disagree on its
   printed order.

   It drives the composed seam `hive-shape.emit.generate`, not the two kernels
   separately, so the cljw arm gates the function a real generator calls.
   `generate` is portable for one reason: it requires the KERNELS and not the
   `emit.render` facade, which would drag malli onto the load path.

   Portability contract: same three rules as the kernels it drives — no :require
   beyond them and the seam, no host interop, no clojure.string.

   Entry points:
   - report — print the replay to stdout
   - -main  — report, for `cljw -m`"
  (:require [hive-shape.emit.generate :as gen]
            [hive-shape.kernel.expand :as expand]))

;; =============================================================================
;; A generator algebra, as a value
;; =============================================================================

(defn- sig->method
  [[nm args]]
  (list nm args))

(def algebra
  "A small port/store algebra. Deliberately includes a CHAINED head (defstore
   rewrites to defport, which rewrites again) so the corpus exercises the
   fixpoint rather than a single step, and heads that appear in ARGUMENT
   position so it exercises the outside-in walk rather than the head alone."
  {'defport
   (fn [pname & sigs]
     (apply list 'defprotocol pname (map sig->method sigs)))

   'defstore
   (fn [pname & sigs]
     (apply list 'defport pname (concat sigs [['close! '[this]]])))

   'defconst
   (fn [nm v]
     (list 'def nm v))

   'ns-decl
   (fn [nm & reqs]
     (list 'ns nm (apply list :require (mapv (fn [[n a]] [n :as a]) reqs))))

   'guarded
   (fn [pred & body]
     (apply list 'when pred body))})

(def corpus
  "Cases chosen to exercise every expansion decision: a single step, a chain,
   an expander nested in argument position, expanders inside each collection
   type, the quote barrier, and a term with no expander at all."
  ['(defport Store [save! [this x]] [load [this id]])
   '(defstore Cache [get* [this k]])
   '(defconst limit 80)
   '(ns-decl acme.store [clojure.string str] [clojure.set set])
   '(guarded (seq xs) (defconst n 1) (defconst m 2))
   '(defn run [xs] (guarded (seq xs) (defconst inner 3)))
   '[(defconst a 1) (defconst b 2)]
   '{:decl (defconst c 3) (defconst d 4) :key}
   '#{(defconst e 5)}
   '(quote (defport NotRewritten [x [this]]))
   '(defn plain [x] (+ x 1))
   'defport
   nil])

;; =============================================================================
;; Replay
;; =============================================================================

(defn- line
  [label value]
  (println (str label "|" (pr-str value))))

(defn report
  "Print one `idx|` header plus the generated source per corpus case, then the
   structural invariants, then a terminator so a truncated run cannot be
   mistaken for a passing one."
  []
  (loop [i 0]
    (when (< i (count corpus))
      (println (str i "|"))
      (println (gen/generate algebra (nth corpus i)))
      (recur (inc i))))

  ;; Chain lengths: how many rewrites each head took to settle. A runtime that
  ;; agreed on the output but not on these would be reaching the same place by
  ;; a different route, which the source comparison alone cannot see.
  (loop [i 0]
    (when (< i (count corpus))
      (line (str "steps " i)
            (dec (count (expand/expansion algebra (nth corpus i)))))
      (recur (inc i))))

  ;; The empty table is the identity — the base case of composing algebras.
  (line "identity"
        (every? (fn [f] (= f (expand/expand-all {} f))) corpus))

  ;; Nothing under (quote ...) is rewritten, whatever the table holds.
  (line "barrier"
        (= '(quote (defport NotRewritten [x [this]]))
           (expand/expand-all algebra '(quote (defport NotRewritten [x [this]])))))

  ;; No head of a fully expanded term is still an expander.
  (line "fixpoint"
        (not-any? (fn [f] (expand/expands? algebra (expand/expand algebra f)))
                  corpus))

  (line "heads" (sort (map str (expand/heads algebra))))
  (line "compose" (sort (map str (expand/heads (expand/compose algebra {'extra identity})))))

  (println "EXPAND-CHECK-DONE"))

(defn -main [& _]
  (report))

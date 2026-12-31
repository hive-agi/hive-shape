;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.emit-check
  "Replay runner for the emit kernel's cross-runtime contract.

   The same corpus is rendered by hive-shape.kernel.emit under every runtime
   that claims to host the kernel; `report` prints one `idx|rendered` block per
   case and the arms are compared as text. A runtime whose output differs by one
   byte is not a substitutable host for the emitter.

   Cases are separated by a sentinel line rather than being rendered on one line,
   because the thing under test IS the line breaking — collapsing it would hide
   exactly the divergence this gate exists to catch.

   Portability contract: same three rules as the kernel — no :require beyond the
   kernel, no host interop, no clojure.string.

   Entry points:
   - report — print the replay to stdout
   - -main  — report, for `cljw -m` / a cljrs entry file"
  (:require [hive-shape.kernel.emit :as emit]))

(def corpus
  "Cases chosen to exercise every layout decision: each indent kind ([:inner],
   [:block n] matched and unmatched, list-align, bare-head), the binding-vec and
   pair-opts paths, reader macros, empty collections at depth, and the width
   boundary itself."
  ['(defn f [x] (+ x 1))
   '(defn process-order
      [{:keys [id items customer] :as order}]
      (let [total (reduce + (map :price items))
            tax (* total 0.08)]
        {:order-id id :customer customer :total total :tax tax
         :grand-total (+ total tax)}))
   '(let [a 1 b 2] (+ a b))
   '(do (side-effect-one!) (side-effect-two!) (side-effect-three!) (side-effect-four!))
   '(some-function argument-number-one argument-number-two argument-number-three arg-four)
   '(when predicate-expression (body-form-one) (body-form-two) (body-form-three) (x))
   '(if (some-long-predicate-call x y) (then-branch-value x) (else-branch-value y))
   '(ns acme.core (:require [clojure.string :as str] [clojure.set :as set]))
   '(defrecord Point [x y] IProto (method [_] (do-something-lengthy x y (+ x y))))
   '(defprotocol IThing (one [this]) (two [this that]) (three [this that other]))
   '(defmulti area :shape :hierarchy #'my-hierarchy :default ::rectangle-fallback)
   '(defmethod area ::circle [{:keys [radius]}] (* Math/PI radius radius radius))
   '(try (risky-operation-one) (risky-operation-two) (catch Exception e (handle e)))
   '(fn [x y z] (reduce-kv (fn [acc k v] (assoc acc k (inc v))) {} (merge x y z)))
   '(loop [i 0 acc []] (if (< i 10) (recur (inc i) (conj acc i)) (persistent! acc)))
   '(doseq [x (range 100) y (range 100)] (println "pair" x y (+ x y) (* x y)))
   ;; bare head — nothing on the head line, so the body takes a single column
   '(a-function-whose-name-is-long-enough-to-force-the-break (nested-call-one arg))
   ;; non-symbol head
   '([:alpha :beta :gamma] first-argument second-argument third-argument fourth)
   ;; multi-element set — ordered by rendered text, so every arm emits one
   ;; spelling despite hash iteration order differing between hosts
   '(outer-call #{:gamma :alpha :beta} another-argument-here and-one-more okay)
   ;; reader macros
   '(quote some-symbol)
   '(fn [x] @x)
   '(var some-var)
   ;; empty collections nested deep enough to overflow the budget
   '(outer-function-with-a-long-name (inner-function-also-long () [] {} #{} ()) ())
   ;; leaves
   '[1 2 3]
   '{:a 1 :b 2}
   '#{:x}
   '()
   '[]
   '{}
   nil
   '"a string"
   ;; width boundary: exactly at, and one past, the 80-column budget
   '(aaaaaaaaaa bbbbbbbbbb cccccccccc dddddddddd eeeeeeeeee ffffffffff gggggg)
   '(aaaaaaaaaa bbbbbbbbbb cccccccccc dddddddddd eeeeeeeeee ffffffffff ggggggg)])

(defn report
  "Print one `idx|` header plus the rendered block per corpus case, then a
   terminator so a truncated run cannot be mistaken for a passing one."
  []
  (loop [i 0]
    (when (< i (count corpus))
      (println (str i "|"))
      (println (emit/render-form (nth corpus i)))
      (recur (inc i))))
  (println "EMIT-CHECK-DONE"))

(defn -main [& _]
  (report))

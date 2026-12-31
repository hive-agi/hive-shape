;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.portable-check
  "Replay runner for the kernel's cross-runtime LSP contract.

   The same corpus is scanned by hive-shape.kernel.balance under every runtime
   that claims to host the kernel; `report` prints one `idx|rendered` line per
   case and the arms are compared as text. A runtime whose output differs by one
   byte is not a substitutable host for the kernel.

   Rendering is hand-rolled rather than pr-str because map print order is not
   guaranteed to agree across runtimes — a diff must mean a behaviour
   difference, not a printer difference.

   Portability contract: same three rules as the kernel — no :require beyond the
   kernel, no host interop, no clojure.string.

   Entry points:
   - report — print the replay lines to stdout
   - -main  — report, for `cljw -m` / a cljrs entry file"
  (:require [hive-shape.kernel.balance :as balance]))

(def corpus
  "Cases chosen to exercise every branch of the scanner: each mode transition,
   each imbalance kind, and the precedence order between them."
  ["(defn f [x] (+ x 1))"
   "(defn f [x] (+ x 1)"
   "(defn f [x] (+ x 1)))"
   "[1 2 3]"
   "{:a 1 :b 2}"
   "(let [a 1] {:b [2 3]})"
   "(f \"a (b\" )"
   "(f \"unterminated"
   "(f \\( )"
   "(f \\) )"
   "(f ;; comment )\n)"
   "(f ;; comment )"
   "(a [b)"
   "(a {b]"
   "[)"
   ""
   "   "
   "\n\n\n"
   "((((("
   ")))))"
   "(f #\"re(gex\")"
   "(str \"escaped \\\" quote (\" )"
   "(a\n [b\n  {c\n   1}])"
   "(a (b (c (d (e))))))"
   "{:s \"}\" :v [\"]\"]}"
   "(f \\\\)"
   "(f \\; )"
   "(f \\\" )"
   ";; only a comment"
   "(f) ;; trailing"
   "(f]"
   "[a)"
   "{a]"
   "(\"\")"
   "(\"\\\\\")"
   "(a b] c)"])

(declare render)

(defn- render-entry [m k]
  (str k " " (render (get m (keyword (subs k 1))))))

(defn- render-map
  "Render a map with keys in sorted string order, so two runtimes that disagree
   on hash order still produce the same text."
  [m]
  (str "{"
       (apply str (interpose ", " (map #(render-entry m %)
                                       (sort (map #(str (key %)) m)))))
       "}"))

(defn render
  [v]
  (cond
    (map? v)     (render-map v)
    (string? v)  (pr-str v)
    (keyword? v) (str v)
    (nil? v)     "nil"
    :else        (pr-str v)))

(defn report
  "Print one `idx|rendered` line per corpus case, then a terminator so a
   truncated run cannot be mistaken for a passing one."
  []
  (loop [i 0]
    (when (< i (count corpus))
      (println (str i "|" (render (balance/scan-balance (nth corpus i)))))
      (recur (inc i))))
  (println "PORTABLE-CHECK-DONE"))

(defn -main [& _]
  (report))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.bench
  "End-to-end scan harness for the runtime crossover measurement.

   Scans a file N times and prints a checksum. The checksum MUST equal N; a
   run that prints anything else did not do the work, which is the failure mode
   that made an earlier measurement of this kernel meaningless (an unsupported
   host-interop parse silently yielded zero iterations and the timings looked
   spectacular).

   Timing is deliberately the SHELL's, measured around the whole process, so
   process startup is inside the number being compared. That is the quantity
   that decides JVM-vs-cljw for a short-lived process.

   Portability contract: same three rules as the kernel, plus `parse-long`
   rather than any host parser (`Long/parseLong` is an unbound symbol on cljrs).

   Usage: <runtime> bench.cljc <file> <iters>"
  (:require [hive-shape.kernel.balance :as balance]))

(defn run
  "Scan `body` `iters` times, folding a checksum so the loop cannot be elided."
  [body iters]
  (loop [i 0 acc 0]
    (if (< i iters)
      (recur (inc i) (+ acc (if (:balanced? (balance/scan-balance body)) 1 0)))
      acc)))

(defn -main [& args]
  (let [body  (slurp (first args))
        iters (parse-long (second args))]
    (println "checksum" (run body iters))))

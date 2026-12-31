;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.balance
  "Delimiter-balance scanning for candidate edit bodies — the JVM boundary over
   hive-shape.kernel.balance.

   This namespace owns the CONTRACT (the malli function schema) and the name the
   rest of hive-shape calls. The scan itself lives one layer down in the kernel,
   which carries no dependency and therefore also runs on ClojureWasm and
   clojurust. Callers see one function and never learn which layer ran it.

   Contract: rewrite-clj's parser stays the authority for a real edit. This
   scanner only enriches the failure path with a delimiter-count hint; a body it
   calls :balanced? may still be rejected by the parser for non-delimiter
   reasons.

   Public API:
   - scan-balance — string -> Balance"
  (:require [malli.core :as m]
            [hive-shape.kernel.balance :as kernel]
            [hive-shape.schema.balance :as sb]))

(defn scan-balance
  "Scan `s` for delimiter balance, returning a Balance value object. Never
   throws; total over every string. String / regex / comment / char-literal
   context is respected, so delimiters inside those do not count."
  [s]
  (kernel/scan-balance s))

(m/=> scan-balance [:=> [:cat :string] sb/Balance])


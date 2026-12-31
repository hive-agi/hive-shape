;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.effect-vocab-concurrency-trifecta-test
  "Trifecta for the :concurrency and :dynamic tiers of the built-in
   impure-root vocabulary (Kanban CARTO-SCAN-6).

   Measured 2026-08-24: carto records a callee edge for the VAR
   `clojure.core/future`, so a purity-taint consumer such as
   portability-frontier only sees threaded or dynamically resolved work when
   these qns carry a tag. Without them a caller of `future` or
   `requiring-resolve` is scored with an incomplete effect set and can be
   admitted as kernel-extractable."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.rewrite.effect-vocab :as vocab]))

(def ^:private concurrency-qns
  ["clojure.core/future" "clojure.core/future-call" "clojure.core/promise"
   "clojure.core/deliver" "clojure.core/agent" "clojure.core/send"
   "clojure.core/send-off" "clojure.core/pmap" "clojure.core/pcalls"
   "clojure.core/pvalues"])

(def ^:private dynamic-qns
  ["clojure.core/requiring-resolve" "clojure.core/resolve"
   "clojure.core/ns-resolve" "clojure.core/find-var" "clojure.core/eval"
   "clojure.core/intern"])

(def ^:private gen-new-tier-qn
  (gen/elements (into concurrency-qns dynamic-qns)))

(defn- expected-tag
  [qn]
  (cond (some #{qn} concurrency-qns) :concurrency
        (some #{qn} dynamic-qns)     :dynamic))

(deftrifecta concurrency-and-dynamic-roots
  hive-shape.rewrite.effect-vocab/effect-of-callee
  {:golden-path "test/golden/structural/effect-vocab-concurrency-dynamic.edn"
   :cases       {:future            "clojure.core/future"
                 :pmap              "clojure.core/pmap"
                 :send-off          "clojure.core/send-off"
                 :requiring-resolve "clojure.core/requiring-resolve"
                 :eval              "clojure.core/eval"
                 :still-state       "clojure.core/swap!"
                 :pure-core-fn      "clojure.core/map"
                 :interop-thread    "java.lang.Thread/."}
   :gen         gen-new-tier-qn
   :pred        #{:concurrency :dynamic}
   :num-tests   60
   :mutations   [["new-tiers-absent" (fn [_] nil)]
                 ["everything-is-state" (fn [_] :state)]
                 ["tiers-swapped"
                  (fn [qn] ({:concurrency :dynamic :dynamic :concurrency}
                            (expected-tag qn)))]]})

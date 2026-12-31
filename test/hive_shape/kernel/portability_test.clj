;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.portability-test
  "Cross-runtime substitutability gate for hive-shape.kernel.balance.

   The kernel's reason to exist is that it runs off the JVM. That claim is only
   true while every runtime returns the SAME Balance for the same input, so the
   JVM arm freezes the expected replay text and each native arm must reproduce it
   byte for byte.

   Binary resolution and arm driving live in hive-shape.kernel.runtime-arm, which
   every kernel's portability gate shares.

   The cljrs arm is opt-in behind HIVE_CLJRS_ARM=1: driving cljrs costs minutes of
   CPU where cljw costs a fraction of a second, so it is not paid on every run."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.kernel.portable-check :as pc]
            [hive-shape.kernel.runtime-arm :as arm]))

(def ^:private terminator "PORTABLE-CHECK-DONE")

(defn- jvm-replay
  "The reference replay text, produced in-process by the JVM arm."
  []
  (with-out-str (pc/report)))

(deftest jvm-arm-is-complete
  (testing "the reference replay covers the whole corpus and terminates"
    (let [replay (jvm-replay)]
      (is (str/includes? replay terminator))
      (is (= (count pc/corpus)
             (count (remove #(= % terminator) (str/split-lines replay))))))))

(deftest ^:integration cljw-arm-agrees
  (arm/check-arm :cljw "HIVE_CLJW_BIN"
                 ["-cp" "src:test" "-m" "hive-shape.kernel.portable-check"]
                 (jvm-replay) terminator))

(deftest ^:integration cljrs-arm-agrees
  (if (System/getenv "HIVE_CLJRS_ARM")
    (let [entry (doto (java.io.File/createTempFile "portable-check" ".cljc")
                  (.deleteOnExit))]
      (spit entry "(require '[hive-shape.kernel.portable-check :as pc])\n(pc/report)\n")
      (arm/check-arm :cljrs "HIVE_CLJRS_BIN"
                     ["run" "--src-path" "src" "--src-path" "test" (.getAbsolutePath entry)]
                     (jvm-replay) terminator))
    (println "SKIP cljrs arm - set HIVE_CLJRS_ARM=1 (costs minutes of CPU)")))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.project-edn
  "Read .hive-project.edn maps up the filesystem parent chain (HCR resolution)."
  (:require [malli.core]
            [clojure.edn :as edn]
            [hive-dsl.result :refer [rescue]]))

(defn- read-project-edn
  "Read .hive-project.edn at dir. Returns parsed EDN map or nil.
   Malformed files are treated as absent."
  [^String dir]
  (let [f (java.io.File. dir ".hive-project.edn")]
    (when (.exists f)
      (rescue nil
        (edn/read-string (slurp f))))))

(defn- parent-path
  "Absolute path string of dir's parent directory, or nil at filesystem root."
  [^String dir]
  (when-let [p (.getParentFile (java.io.File. dir))]
    (.getAbsolutePath p)))

(defn walk-parent-chain
  "Walk from start-dir up the filesystem, collecting .hive-project.edn maps.
   Returns a seq ROOT-FIRST (child last = highest HCR priority). Stops at
   the filesystem root."
  [start-dir]
  (loop [dir   (str start-dir)
         chain []]
    (if (nil? dir)
      chain
      (let [edn (read-project-edn dir)]
        (recur (parent-path dir)
               (if edn (cons edn chain) chain))))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; ROOT-FIRST, so the child comes last and therefore carries the highest HCR
;; priority. The ORDER is the contract; a reversed seq would silently invert
;; precedence rather than fail.
(malli.core/=> walk-parent-chain [:=> [:cat :any] [:sequential :map]])

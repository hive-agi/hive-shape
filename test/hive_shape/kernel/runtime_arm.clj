;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.kernel.runtime-arm
  "Shared resolution and driving of the native runtime arms.

   Every kernel gets the same cross-runtime treatment — freeze a replay on the
   JVM, reproduce it byte for byte under cljw / cljrs — so the machinery to find
   and drive a binary is defined ONCE here rather than per kernel.

   Binaries are machine-local: they resolve from HIVE_CLJW_BIN / HIVE_CLJRS_BIN,
   else from [:runtimes <rt> :binary] in ~/.config/hive-mcp/config.edn — the same
   key hive-emacs reads. An unresolvable binary SKIPS; set HIVE_REQUIRE_NATIVE_ARMS=1
   to turn a skip into a failure, so a run meant to cover all runtimes cannot pass
   by silently covering one."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [is]]))

(def config-file
  (io/file (System/getProperty "user.home") ".config/hive-mcp/config.edn"))

(defn- expand-home [path]
  (if (str/starts-with? path "~")
    (str (System/getProperty "user.home") (subs path 1))
    path))

(defn- configured-binary
  "Path configured for `runtime` under [:runtimes <runtime> :binary], or nil."
  [runtime]
  (when (.exists config-file)
    (some-> (try (edn/read-string (slurp config-file))
                 (catch Exception _ nil))
            (get-in [:runtimes runtime :binary])
            expand-home)))

(defn resolve-binary
  "An executable path for `runtime`, or nil. Env var wins over config."
  [runtime env-var]
  (->> [(System/getenv env-var) (configured-binary runtime)]
       (keep identity)
       (filter #(.canExecute (io/file %)))
       first))

(defn native-replay
  "Run `argv` under `bin` and return its stdout+stderr."
  [bin argv]
  (let [{:keys [out err]} (apply shell/sh (concat [bin] argv))]
    (str out err)))

(defn first-divergence
  "The first line where `actual` departs from `expected`, or nil when the arms
   agree. Reported as a line pair so a failure names the corpus case."
  [expected actual]
  (let [el (str/split-lines expected)
        al (str/split-lines actual)]
    (->> (map vector (range) el (concat al (repeat "<missing>")))
         (some (fn [[i e a]] (when-not (= e a) {:line i :expected e :actual a}))))))

(defn check-arm
  "Assert `runtime` reproduces `expected` exactly, and that the run reached
   `terminator` (so a truncated run cannot pass as an agreeing one)."
  [runtime env-var argv expected terminator]
  (if-let [bin (resolve-binary runtime env-var)]
    (let [actual (native-replay bin argv)]
      (is (str/includes? actual terminator)
          (str (name runtime) " run did not complete:\n" actual))
      (is (nil? (first-divergence expected actual))
          (str (name runtime) " diverged from the JVM arm: "
               (pr-str (first-divergence expected actual)))))
    (let [msg (str "no " (name runtime) " binary: set " env-var
                   " or [:runtimes " runtime " :binary] in " config-file)]
      (if (System/getenv "HIVE_REQUIRE_NATIVE_ARMS")
        (is false msg)
        (println "SKIP" (name runtime) "arm -" msg)))))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.toolchain-host
  "The operator's config.edn behind the toolchain's config port.

   Two stores and their order: a running hive-mcp, which owns the file and its
   cache, then the file itself, so a tier also works where hive-mcp is absent.
   Loading this namespace makes that order the process default, unless a host
   installed its own first.

   hive-mcp is reached through `requiring-resolve` at CALL time: hive-shape
   must load in a process that has never heard of it."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [hive-shape.lang.toolchain.config :as config]
            [malli.core :as m]))

;; =============================================================================
;; hive-mcp, when it is on the classpath
;; =============================================================================

(defrecord HostConfig []
  config/ToolConfig
  (read-value [_ path]
    ((requiring-resolve 'hive-mcp.config.core/get-in-config) path))
  (write-value! [_ path value]
    ((requiring-resolve 'hive-mcp.config.core/set-config-value!) path value)
    true))

;; =============================================================================
;; A config file
;; =============================================================================

(defn- read-config
  "The map `file` holds, or nil when there is no such file."
  [file]
  (when (.isFile (io/file file))
    (edn/read-string (slurp file))))

(defn- replace-file!
  "Write `text` beside `file`, then rename it over `file`, so a reader never
   sees half a config. True when the rename landed."
  [file text]
  (let [tmp (io/file (.getParentFile (io/file file))
                     (str ".config.edn." (System/nanoTime)))]
    (spit tmp text)
    (.renameTo tmp (io/file file))))

(defrecord FileConfig [locate]
  config/ToolConfig
  (read-value [_ path]
    (get-in (read-config (locate)) path))
  (write-value! [_ path value]
    (let [file (locate)]
      (if (.isFile (io/file file))
        (replace-file! file (with-out-str
                              (pp/pprint (assoc-in (read-config file) path value))))
        false))))

(defn file-config
  "A config kept in `file`. A write keeps every other key but not comments or
   layout, and is refused when the file does not exist."
  [file]
  (->FileConfig (constantly (io/file file))))

;; =============================================================================
;; Order
;; =============================================================================

(defn- attempt
  "`(f)`, or nil when it throws: a store that cannot answer has no answer."
  [f]
  (try (f) (catch Throwable _ nil)))

(defrecord FirstConfig [configs]
  config/ToolConfig
  (read-value [_ path]
    (some #(attempt (fn [] (config/read-value % path))) configs))
  (write-value! [_ path value]
    (boolean (some #(attempt (fn [] (config/write-value! % path value))) configs))))

(defn first-config
  "The first of `configs` that answers a read, or accepts a write."
  [& configs]
  (->FirstConfig (vec configs)))

;; =============================================================================
;; The process default
;; =============================================================================

(defn operator-file
  "The operator's config.edn under the `user.home` in force at the call."
  []
  (io/file (System/getProperty "user.home") ".config" "hive-mcp" "config.edn"))

(defn host-then-file
  "hive-mcp first, the operator's file second."
  []
  (first-config (->HostConfig) (->FileConfig operator-file)))

(defn install-default!
  "Install `host-then-file` unless a host already installed a config.
   True when it did."
  []
  (boolean
   (when (= (config/->NoConfig) (.getRawRoot #'config/*config*))
     (config/install! (host-then-file)))))

(install-default!)

(m/=> file-config [:=> [:cat :any] config/Config])
(m/=> first-config [:=> [:cat [:* config/Config]] config/Config])
(m/=> operator-file [:=> [:cat] [:fn #(instance? java.io.File %)]])
(m/=> host-then-file [:=> [:cat] config/Config])
(m/=> install-default! [:=> [:cat] :boolean])

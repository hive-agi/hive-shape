;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.port
  "The filesystem seam under hive-shape's on-disk read/edit path.

   Every byte that reaches or leaves disk from hive-shape.fs.ops passes through
   `read-file` / `write-file!` / `exists?`, which resolve through `*fs*` at CALL
   time. Rebind `*fs*` to substitute an in-memory or recording implementation.

   Method names carry the `-` prefix the house stores use (hive-test.golden.store)
   so a protocol method never collides with the facade fn that calls it."
  (:require [clojure.java.io :as io]
            [malli.core]))

(defprotocol IFilesystem
  "Byte-level file access. Three methods, because that is all the edit path uses."
  (-read [this path]
    "Contents of `path` as a string. Throws when unreadable, as slurp does.")
  (-write! [this path content]
    "Write `content` to `path`. Returns nil, as spit does.")
  (-exists? [this path]
    "True when `path` names something that exists on disk."))

(defrecord JvmFilesystem []
  IFilesystem
  (-read [_ path] (slurp path))
  (-write! [_ path content] (spit path content) nil)
  (-exists? [_ path] (.exists (io/file path))))

(def ^:dynamic *fs*
  "The filesystem in force. Read at CALL time, so a binding reaches every
   downstream caller without growing an argument they have no opinion about."
  (->JvmFilesystem))

(defn read-file
  "Contents of `path` as a string, through the filesystem in force."
  [path]
  (-read *fs* path))

(defn write-file!
  "Write `content` to `path`, through the filesystem in force. Returns nil."
  [path content]
  (-write! *fs* path content))

(defn exists?
  "True when `path` exists, according to the filesystem in force."
  [path]
  (-exists? *fs* path))

;; The three facade contracts. The PROTOCOL's own laws are not stated here:
;; they belong to every adapter, not to the facade, so they live in
;; test/hive_shape/fs/port_contract_test.clj as a hive-schemas port suite run
;; against two independent adapters.
(malli.core/=> read-file [:=> [:cat :string] :string])
(malli.core/=> write-file! [:=> [:cat :string :string] :nil])
(malli.core/=> exists? [:=> [:cat :string] :boolean])

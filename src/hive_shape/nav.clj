;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav
  "Read-only navigation layer — file outline + ns declaration extraction.

   Shared IO boundary: read-source reads :file or :source, returning the
   source string. All structural submodules (match, edit, validate)
   reuse this helper for uniform error handling.

   Pure inspection APIs:
   - outline         — file structure via parse/file-outline
   - ns-declaration  — ns form parsed to {:ns-name :requires :imports}"
  (:require [hive-shape.parse :as parse]
            [hive-shape.parse.edn :as edn]
            [hive-shape.log :as log]
            [malli.core]
            [hive-shape.schema.nav :as nav-schema]
            [hive-shape.fs.port :as fs-port]
            [hive-shape.nav.dialect :as dialect]))

;; =============================================================================
;; IO Boundary
;; =============================================================================

(defn read-source
  "Read source from :file or :source key. Returns source string or nil.

   Public (not private) so sibling structural namespaces can share the
   exact IO semantics used by the façade. Reads through the hive-shape.fs.port
   filesystem seam, so a rebound *fs* reaches every structural read. Never
   throws: FileNotFound and other IO exceptions are logged and return nil."
  [{:keys [file source]}]
  (or source
      (when file
        (try
          (fs-port/read-file file)
          (catch java.io.FileNotFoundException _
            (log/warn "File not found:" file)
            nil)
          (catch Exception e
            (log/warn "Failed to read file:" file (ex-message e))
            nil)))))

;; =============================================================================
;; Registry Wrappers (:sa/*)
;; =============================================================================

(defn outline
  "Structural outline of a source file.
   Registry key: :sa/outline

   Input:  {:file str} or {:source str}
   Output: {:ns str|nil :forms [node-map ...] :summary {...}} or {:error str}

   The outline is DIALECT-DEPENDENT — an .edn :file takes the EDN branch and
   returns a different :summary and node shape than Clojure source:

     Clojure  :summary {:total-forms :defn-count :def-count :protocol-count
                        :record-count :schema-count :max-nesting :loc}
              nodes carry :end-line, :arities, :nesting-depth and the
              complexity metrics.
     EDN      :ns is always nil; :summary {:total-forms :coordinate-count
                        :map-count :max-nesting :loc}
              nodes carry :line/:col but NO :end-line and no arity or
              complexity keys.

   Callers that read :end-line or a Clojure-only :summary key must branch on
   the file's extension. A file whose extension has a registered dialect
   (`hive-shape.nav.dialect`, .cljel built in) is outlined as Clojure over the
   reader-normalised source, and each node's :body-str is sliced back out of
   the RAW file so it is what the file holds rather than what the reader saw.
   A node whose span could not be recovered carries :normalised? true.

   Only :body-str is restored. A node's other text-bearing keys — :docstring
   above all — remain the reader's view, so read them from :body-str when the
   distinction matters."
  [{:keys [file] :as params}]
  (if-let [source0 (read-source params)]
    (if (edn/edn-path? file)
      (try
        (edn/edn-outline source0)
        (catch Exception e
          (log/error "EDN outline failed for" (or file "<source>") ":" (ex-message e))
          {:error (str "EDN outline failed: " (ex-message e))}))
      (let [source (dialect/normalize file source0)]
        (try
          (let [result (parse/file-outline source)]
            (cond-> result
              (:forms result)
              (update :forms dialect/denormalise-spans source0 source :body-str :line)))
          (catch Exception e
            (log/error "Outline failed for" (or file "<source>") ":" (ex-message e))
            {:error (str "Outline failed: " (ex-message e))}))))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

(defn ns-declaration
  "Parse namespace declaration from a file.
   Registry key: :sa/ns

   Input:  {:file str} or {:source str}
   Output: {:ns-name str :requires [...] :imports [...]} or {:error str}

   A file whose extension has a registered dialect (hive-shape.nav.dialect) is
   read through that dialect's normaliser. Nothing is carried back: every value
   here is a parsed name, not a source span. Without the normaliser the reader
   fails on the whole file and this reports \"No ns declaration found\" for a
   file that has one — a false negative, not an error the caller can see."
  [{:keys [file] :as params}]
  (if-let [raw (read-source params)]
    (try
      (or (parse/extract-ns-declaration (dialect/normalize file raw))
          {:error "No ns declaration found"})
      (catch Exception e
        (log/error "NS parsing failed:" (ex-message e))
        {:error (str "NS parsing failed: " (ex-message e))}))
    {:error (str "Cannot read source" (when file (str ": " file)))}))

(malli.core/=> outline
               [:=> [:cat nav-schema/SourceRef] nav-schema/OutlineResult])

(malli.core/=> ns-declaration
               [:=> [:cat nav-schema/SourceRef] nav-schema/NsDeclarationResult])

(malli.core/=> read-source
               [:=> [:cat nav-schema/SourceRef] [:maybe :string]])

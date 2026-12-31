;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.roots
  "Source-root discovery and namespace-to-file resolution.

   Answers two questions: which directories under a project hold Clojure
   sources (deps.edn :paths plus every alias :extra-paths, .lsp/config.edn
   :source-paths, the HCR-declared .hive-project.edn :carto :source-roots, and
   the on-disk fallbacks), and which file a namespace resolves to under them.

   Reads go through hive-shape.fs.port. Directory traversal in `expand-root`
   does not: listing is a different protocol from reading.

   hive-shape.fs.ops re-exports every public name here, so both the static
   requires and the by-symbol resolves its consumers use keep working."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as result]
            [hive-shape.fs.port :as fs-port]
            [hive-shape.fs.project-edn :as pcfg]
            [hive-shape.fs.source-exts :as ext]
            [hive-shape.schema.fs :as fs-schema]
            [hive-shape.schema.index-roots :as idx-schema]
            [malli.core :as m]))

(declare ns->file-candidates deps-edn->roots read-manifest read-deps-edn project-dir-of carto-source-roots lsp-source-paths expand-root expand-roots merge-index-roots resolve-index-roots discover-source-roots resolve-ns-to-file guess-project-dir)

(defn ns->file-candidates
  "Candidate relative paths for `ns-str`, munged and unmunged, across roots and
   every Clojure-syntax extension.

   Arity 1: defaults roots to `source-exts/literal-source-roots`.
   Arity 2: pass `roots` (e.g. discovered from deps.edn :paths) — empty
   roots fall back to the default to keep behavior compatible when discovery
   yields nothing. Glob roots are dropped: this arity is pure and cannot
   expand a `*` against disk."
  ([ns-str]
   (ns->file-candidates ns-str ext/literal-source-roots))
  ([ns-str roots]
   (let [roots'       (remove ext/glob-root?
                              (if (seq roots) roots ext/literal-source-roots))
         ns-path-std  (-> ns-str
                          (str/replace "." "/")
                          (str/replace "-" "_"))
         ns-path-dash (str/replace ns-str "." "/")
         paths        (distinct [ns-path-std ns-path-dash])]
     (for [root roots'
           p    paths
           ext  ext/clojure-syntax-exts-ordered]
       (str root "/" p ext)))))

(defn deps-edn->roots
  "Pure: extract ordered, de-duplicated source roots from a PARSED deps.edn map.

   `:paths` first (declared order), then the `:extra-paths` of EVERY alias
   ordered by alias-key string (`:aliases` is a hash-map → sort for a
   deterministic result across runs). No filesystem access — does NOT filter to
   existing dirs (that is the caller's job). Non-string members are dropped;
   nil / non-map input yields []."
  [parsed]
  (if (map? parsed)
    (let [paths   (filter string? (:paths parsed))
          aliases (:aliases parsed)
          extras  (when (map? aliases)
                    (mapcat (fn [k]
                              (let [am (get aliases k)]
                                (when (map? am) (filter string? (:extra-paths am)))))
                            (sort-by str (keys aliases))))]
      (vec (distinct (concat paths extras))))
    []))

(def project-markers
  "Manifest file names that make a directory a project root, in the order
   `project-dir-of` checks them."
  ["deps.edn" ".hive-project.edn"])

(defn read-manifest
  "Parse the EDN manifest <project-dir>/<file-name> (deps.edn, local.deps.edn,
   bb.edn, ...) to a map, or nil (missing / malformed / not a map / no dir).
   Never throws. The one EDN manifest reader: packages read project config
   through this instead of carrying their own slurp + edn/read-string."
  [project-dir file-name]
  (let [path (when (and project-dir file-name) (str project-dir "/" file-name))]
    (when (and path (fs-port/exists? path))
      (let [v (result/rescue nil (edn/read-string (fs-port/read-file path)))]
        (when (map? v) v)))))

(defn read-deps-edn
  "Parse <project-dir>/deps.edn to a map, or nil (missing / malformed / no dir).
   Never throws."
  [project-dir]
  (read-manifest project-dir "deps.edn"))

(defn project-dir-of
  "Nearest ancestor directory of `path` holding one of `markers` (default
   `project-markers`), as a canonical path string, or nil. A directory `path`
   is its own first candidate; a file starts at its parent. Never throws.

   Arity 2 takes the marker names, e.g. [\"deps.edn\"] for deps-only roots."
  ([path] (project-dir-of path project-markers))
  ([path markers]
   (when path
     (result/rescue nil
       (let [f (.getCanonicalFile (java.io.File. (str path)))]
         (loop [^java.io.File dir (if (.isDirectory f) f (.getParentFile f))]
           (when dir
             (if (some #(.isFile (java.io.File. dir ^String %)) markers)
               (.getPath dir)
               (recur (.getParentFile dir))))))))))

(defn carto-source-roots
  "HCR-merged `:carto :source-roots` relative-path strings from the
   .hive-project.edn walk-up chain rooted at project-dir (ancestor + child).
   Inclusion twin of cartography.config/carto-ignore-patterns. Deduped vec of
   non-blank strings; [] on any error."
  [project-dir]
  (result/rescue []
    (->> (pcfg/walk-parent-chain project-dir)
         (mapcat #(get-in % [:carto :source-roots]))
         (filter string?)
         (remove str/blank?)
         distinct
         vec)))

(defn lsp-source-paths
  "Existing `:source-paths` strings from <project-dir>/.lsp/config.edn — the
   hand-set / previously-widened clojure-lsp roots. Deduped vec of non-blank
   strings; [] when the file is absent, malformed, or declares none. Never
   throws. The single reader shared by [[resolve-index-roots]] and
   cartography.source-paths/ensure-source-paths!."
  [project-dir]
  (result/rescue []
    (let [path (when project-dir (str project-dir "/.lsp/config.edn"))]
      (if (and path (fs-port/exists? path))
        (->> (:source-paths (edn/read-string (fs-port/read-file path)))
             (filter string?)
             (remove str/blank?)
             distinct
             vec)
        []))))

(defn expand-root
  "Project-relative roots `root` denotes that EXIST as directories under
   `project-dir`. A globless root yields itself or nothing; a `*` segment
   expands one directory level (\"crates/*/src\" -> every crates/<x>/src that
   is a directory). Returns a vec; never throws."
  [project-dir root]
  (result/rescue []
    (if (or (nil? project-dir) (str/blank? (str project-dir))
            (not (string? root)) (str/blank? root))
      []
      (let [dir?  (fn [rel] (.isDirectory (java.io.File. ^String (str project-dir "/" rel))))
            join  (fn [prefix seg] (if (str/blank? prefix) seg (str prefix "/" seg)))
            step  (fn step [prefix segs]
                    (cond
                      (empty? segs) (when (dir? prefix) [prefix])
                      (= "*" (first segs))
                      (let [d (java.io.File. ^String (if (str/blank? prefix)
                                                       (str project-dir)
                                                       (str project-dir "/" prefix)))]
                        (when (.isDirectory d)
                          (->> (.listFiles d)
                               (filter (fn [^java.io.File f] (.isDirectory f)))
                               (sort-by (fn [^java.io.File f] (.getName f)))
                               (mapcat (fn [^java.io.File f]
                                         (step (join prefix (.getName f)) (rest segs)))))))
                      :else (step (join prefix (first segs)) (rest segs))))]
        (vec (step "" (str/split root #"/")))))))

(defn expand-roots
  "`expand-root` over a collection, deduped, order-preserving."
  [project-dir roots]
  (into [] (comp (mapcat #(expand-root project-dir %)) (distinct)) roots))

(defn merge-index-roots
  "Pure. The additive union of index roots from a RootSources map, in source
   order: :deps-roots, :lsp-roots (existing .lsp/config.edn :source-paths),
   :hcr-roots (declared :carto :source-roots), then :fallback-roots — the
   fallback is folded in UNCONDITIONALLY (grow-only), which keeps an undeclared
   on-disk root (e.g. dev/) from being masked once any root is declared. No
   source replaces another. Members that are nil, non-string, or blank are
   dropped; the result is DISTINCT (first occurrence wins) and, when `:ignore?`
   is supplied, excludes every root for which it returns true. An absent OR nil
   `:ignore?` prunes nothing. Returns a vec of non-blank relative path strings."
  [{:keys [deps-roots lsp-roots hcr-roots fallback-roots ignore?]}]
  (->> (concat deps-roots lsp-roots hcr-roots fallback-roots)
       (filter string?)
       (remove str/blank?)
       distinct
       (remove (or ignore? (constantly false)))
       vec))

(defn resolve-index-roots
  "Carto index roots for `project-dir`: the additive union of deps.edn roots,
   `.lsp/config.edn` `:source-paths`, the HCR-declared `.hive-project.edn`
   `:carto :source-roots`, and the on-disk fallback roots; each expanded
   against disk (a `*` segment matches one directory level) and filtered to
   dirs that exist under project-dir, minus any matching `:ignore?`. Never
   throws.

   opts:
     :lsp-roots  seq of existing clojure-lsp roots (default: [[lsp-source-paths]])
     :hcr-roots  seq of extra declared roots (default: [[carto-source-roots]])
     :ignore?    (fn [rel-path] -> bool) dropping matched roots (default: none)
     :fallback   always-folded fallback roots
                 (default `source-exts/default-source-roots`, the union of every
                 tracked dialect's `:dialect/source-roots`)

   Returns a vec of relative path strings under project-dir; order: deps, then
   .lsp roots, then declared, then fallback (first occurrence wins).

   Degraded case — when nothing on disk matches (including a nil/blank
   project-dir), `:fallback` is returned WITHOUT the existence filter, so the
   result may name dirs that do not exist. Glob roots are dropped there, since
   an unexpanded `*` names nothing. `:ignore?` and the blank/duplicate hygiene
   still apply, so an explicitly ignored root is never returned."
  ([project-dir] (resolve-index-roots project-dir {}))
  ([project-dir {:keys [lsp-roots hcr-roots ignore? fallback]
                 :or   {fallback ext/default-source-roots}}]
   (result/rescue []
     (let [expand   (fn [roots] (expand-roots project-dir roots))
           ignore?  (or ignore? (constantly false))
           merged   (merge-index-roots
                     {:deps-roots     (expand (deps-edn->roots (read-deps-edn project-dir)))
                      :lsp-roots      (expand (or lsp-roots (lsp-source-paths project-dir)))
                      :hcr-roots      (expand (or hcr-roots (carto-source-roots project-dir)))
                      :fallback-roots (expand fallback)
                      :ignore?        ignore?})]
       (if (seq merged)
         merged
         (merge-index-roots {:fallback-roots (remove ext/glob-root? fallback)
                             :ignore?        ignore?}))))))

(defn discover-source-roots
  "Carto index/source roots for `project-dir`: the additive union of deps.edn
   roots (`:paths` + every alias `:extra-paths`), the HCR-declared
   `.hive-project.edn` `:carto :source-roots`, and the on-disk fallback roots
   (src/test/dev), each filtered to dirs that exist on disk. Never throws.

   Delegates to [[resolve-index-roots]] with no ignore predicate — the single
   funnel every source-root consumer shares (LSP source-paths widener, carto
   file-search bounding, qn->file edit resolution). Returns a vec of relative
   path strings; order: deps, then declared, then fallback."
  [project-dir]
  (resolve-index-roots project-dir))

(defn resolve-ns-to-file
  "Resolve namespace to an existing file on disk.
   project-dir: absolute path to project root (contains src/, test/).

   Arity 2: discovers source roots from project-dir/deps.edn (with src+test
   fallback).
   Arity 3: pass explicit `roots` to skip discovery.

   Returns absolute file path or nil."
  ([ns-str project-dir]
   (resolve-ns-to-file ns-str project-dir (discover-source-roots project-dir)))
  ([ns-str project-dir roots]
   (some (fn [candidate]
           (let [full (str project-dir "/" candidate)]
             (when (fs-port/exists? ^String full)
               full)))
         (ns->file-candidates ns-str roots))))

(defn guess-project-dir
  "Best-effort project dir from scope string.
   Falls back to HIVE_ROOT/scope or ~/PP/hive/scope."
  [scope]
  (let [hive-root (or (System/getenv "HIVE_ROOT")
                      (str (System/getProperty "user.home") "/PP/hive"))]
    (str hive-root "/" (or scope "hive-mcp"))))

(m/=> carto-source-roots
      [:=> [:cat [:maybe :string]] fs-schema/SourceRoots])

(m/=> deps-edn->roots
      [:=> [:cat [:maybe :map]] fs-schema/SourceRoots])

(m/=> read-manifest
      [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe :map]])

(m/=> project-dir-of
      [:function
       [:=> [:cat :any] [:maybe :string]]
       [:=> [:cat :any [:sequential :string]] [:maybe :string]]])

(m/=> discover-source-roots
      [:=> [:cat [:maybe :string]] fs-schema/SourceRoots])

(m/=> lsp-source-paths
      [:=> [:cat [:maybe :string]] fs-schema/SourceRoots])

(m/=> expand-root
      [:=> [:cat [:maybe :string] [:maybe :string]] fs-schema/SourceRoots])

(m/=> expand-roots
      [:=> [:cat [:maybe :string] [:maybe [:sequential [:maybe :string]]]] fs-schema/SourceRoots])

(m/=> merge-index-roots
      [:=> [:cat idx-schema/RootSources] idx-schema/IndexRoots])

(m/=> ns->file-candidates
      [:function
       [:=> [:cat [:maybe :string]] fs-schema/CandidatePaths]
       [:=> [:cat [:maybe :string] [:maybe [:sequential [:maybe :string]]]] fs-schema/CandidatePaths]])

(m/=> resolve-index-roots
      [:function
       [:=> [:cat [:maybe :string]] fs-schema/SourceRoots]
       [:=> [:cat [:maybe :string] [:maybe fs-schema/RootOpts]] fs-schema/SourceRoots]])

(m/=> resolve-ns-to-file
      [:function
       [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe :string]]
       [:=> [:cat [:maybe :string] [:maybe :string] [:maybe [:sequential :string]]] [:maybe :string]]])

(m/=> guess-project-dir
      [:=> [:cat [:maybe :string]] [:maybe :string]])

;; NEVER THROWS: a missing, malformed or absent deps.edn is nil, not an error.
;; Root discovery runs against arbitrary directories and must not die on one.
(malli.core/=> read-deps-edn [:=> [:cat :any] [:maybe :map]])

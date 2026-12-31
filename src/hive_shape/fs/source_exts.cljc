;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.fs.source-exts
  "Canonical file-extension predicates for carto/codebase-map.

   Every value here is derived from `hive-shape.fs.dialect.registry`; adding a
   dialect is one entry there, never an edit here.

   Three distinct concerns:

   1. `clojure-source-ext?` — Clojure compilation targets (dialects whose
      `:dialect/compile-target?` is true).
      Use this for: namespace materialization (extract-namespace target paths,
      ns->path → src/.../foo.clj), AST rewriting that depends on Clojure
      semantics (defn / defmacro / etc.).

   2. `clojure-syntax-ext?` — All files written in Clojure-flavoured syntax
      (`:dialect/syntax?`), including .cljel. Use this for: surface-level
      read/write/parse via rewrite-clj, file navigation that doesn't depend on
      a specific runtime's semantics.

   3. `tracked-source-ext?` — files carto INDEXES (`:dialect/tracked?`).
      EDN is structural data (deps.edn, .hive-project.edn, config.edn) parsed
      by `clojure.edn/read`. .phel is registered but NOT tracked — Phel is
      PHP-hosted and its surface is not Clojure syntax.

   When in doubt prefer `tracked-source-ext?` — over-indexing is cheaper than
   missing a config file the user wants navigable."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-shape.fs.dialect.registry :as reg]
            [hive-shape.fs.dialect.schema :as schema]))

(def registry
  "The dialect registry every value in this namespace is derived from."
  reg/default-registry)

(def clojure-source-exts
  "Extensions that are Clojure compilation targets — files a Clojure dialect's
   compiler actually consumes. Excludes .cljel (no compilation target) and
   .phel (not Clojure syntax)."
  (set (reg/exts-where registry :dialect/compile-target?)))

(def clojure-syntax-exts
  "Extensions whose surface syntax is Clojure (parseable by rewrite-clj):
   compilation targets PLUS .cljel."
  (set (reg/exts-where registry :dialect/syntax?)))

(def tracked-source-exts
  "Extensions carto indexes (Clojure syntax + EDN data files)."
  (set (reg/exts-where registry :dialect/tracked?)))

(defn- bare
  [exts]
  (into #{} (map #(subs % 1)) exts))

(def clojure-source-exts-bare
  "Same as clojure-source-exts but without the leading dot — for code that
   matches against `(.getName file)` ext substrings or hashmaps keyed by
   bare ext."
  (bare clojure-source-exts))

(def clojure-syntax-exts-bare
  "Same as clojure-syntax-exts but without the leading dot."
  (bare clojure-syntax-exts))

(def tracked-source-exts-bare
  "Same as tracked-source-exts but without the leading dot."
  (bare tracked-source-exts))

(def clojure-syntax-exts-ordered
  "Ordered vec of Clojure-syntax extensions for first-hit-wins file-resolution
   probes (e.g. ns->file candidate generation), in registry order."
  (reg/exts-where registry :dialect/syntax?))

(def lsp-source-exts
  "Tracked extensions clojure-lsp / clj-kondo surface var-defs for. A scan can
   take these off the analyzer output."
  (set (reg/exts-where registry #(and (:dialect/tracked? %) (:dialect/lsp? %)))))

(def fs-walked-source-exts
  "Tracked CODE extensions no analyzer surfaces — a scan must fs-walk these and
   derive each namespace off disk. Excludes the `:data` kinds, which carto
   discovers on their own path."
  (set (reg/exts-where registry #(and (:dialect/tracked? %)
                                      (not (:dialect/lsp? %))
                                      (not= :data (:dialect/kind %))))))

(def provenance-dialect-ids
  "Dialect ids that can appear as `:lang` provenance on an indexed entry — the
   tracked dialects owning at least one extension. A dialect that is untracked
   (phel) or owns no extension can never tag a file, so it is not selectable."
  (into [] (comp (filter #(and (:dialect/tracked? %) (seq (:dialect/exts %))))
                 (map :dialect/id))
        registry))

(def tracked-ext->dialect
  "Map of tracked extension -> owning dialect id. The value set is exactly
   `provenance-dialect-ids`."
  (into {} (comp (filter :dialect/tracked?)
                 (mapcat (fn [d] (map (fn [e] [e (:dialect/id d)])
                                      (:dialect/exts d)))))
        registry))

(def default-source-roots
  "Project-relative roots to probe when nothing else declares any — the deduped
   union of every tracked dialect's `:dialect/source-roots`, in registry order.
   A `*` segment is a single-level glob (\"crates/*/src\"); callers that touch
   the filesystem expand it, callers that only build candidate paths do not."
  (reg/source-roots registry :dialect/tracked?))

(def literal-source-roots
  "`default-source-roots` minus the glob entries — for pure path construction
   that never touches the filesystem and so cannot expand a `*`."
  (into [] (remove #(str/includes? % "*")) default-source-roots))

(defn glob-root?
  "True when `root` carries a `*` segment and must be expanded against disk."
  [root]
  (boolean (and root (str/includes? (str root) "*"))))

(defn source-roots-for
  "Conventional source roots of a single dialect — for a caller that knows
   which dialect it is resolving and must not inherit the others' roots."
  [id]
  (reg/source-roots-of registry id))

(def ^:private exts-by-specificity
  (vec (sort-by (comp - count) (reg/exts-where registry (constantly true)))))

(def ^:private ext->dialect-id
  (reg/ext->id registry))

(def ^:private default-features
  (reg/features-of registry :clj))

(defn- ext-of
  [path]
  (when path
    (let [s (str path)]
      (first (filter #(str/ends-with? s %) exts-by-specificity)))))

(defn- ext-in?
  [exts path]
  (when path
    (let [s (str path)]
      (boolean (some #(str/ends-with? s %) exts)))))

(defn clojure-source-ext?
  "True when path ends in a Clojure compilation target extension.

   Use for: ns-materialization targets, AST refactors that depend on Clojure
   semantics. NOT for scan / index / enrichment gates — those want
   `tracked-source-ext?`. NOT for surface-syntax-only operations that should
   also accept .cljel — use `clojure-syntax-ext?` there."
  [path]
  (ext-in? clojure-source-exts path))

(defn clojure-syntax-ext?
  "True when path ends in any Clojure-syntax-flavoured extension.

   Use for: rewrite-clj parsing, structural-grep, form-level navigation —
   anywhere the operation only needs Clojure surface syntax, not a specific
   runtime's compile semantics."
  [path]
  (ext-in? clojure-syntax-exts path))

(defn tracked-source-ext?
  "True when path ends in any extension carto indexes.

   Use for: scan eligibility, vector index, event-chain gates
   (carto-resolve/propagate/enrich), churn detection, recipe enumeration,
   smart-read enrichment."
  [path]
  (ext-in? tracked-source-exts path))

(defn lsp-source-ext?
  "True when path ends in an extension the analyzer surfaces var-defs for.

   Use for: deciding whether a scan takes a file's definitions off the
   clojure-lsp / clj-kondo output rather than fs-walking it. Over tracked CODE
   files this is the exact complement of `fs-walked-source-exts`, so a file
   that answers false here must be fs-walked or nothing indexes it."
  [path]
  (ext-in? lsp-source-exts path))

(defn strip-source-ext
  "`path` with its Clojure-syntax extension removed, or unchanged when it ends
   in none.

   The extension set is `clojure-syntax-exts`, so every dialect is stripped —
   not just the three a `#\"\\.clj[cs]?$\" literal happens to spell. Deriving a
   namespace with such a literal does not fail loudly: it yields a well-formed
   symbol carrying the extension (`foo.bar.cljd`), which names nothing."
  [path]
  (if-let [e (and path (ext-of (str path)))]
    (if (contains? clojure-syntax-exts e)
      (subs (str path) 0 (- (count (str path)) (count e)))
      (str path))
    (some-> path str)))

(defn dialect-of-path
  "Return the dialect keyword owning a path's extension, or nil.

   Ownership is the registry's `ext->id` table — one extension, one owning
   dialect — not an enumeration maintained here.

   A non-nil dialect does NOT imply `tracked-source-ext?`: a registered but
   untracked dialect (`:phel`) still answers here.

   Use to derive `:lang` provenance for KG entries and to pick reader
   `:features` for portable files."
  [path]
  (some-> (ext-of path) ext->dialect-id))

(defn features-for-path
  "Return the SINGLE-PASS `:features` set for a path — the owning dialect's
   platform features, or `#{:clj}` when the extension is portable, data, or
   unknown.

   For .cljc the reader resolves only ONE branch per pass; use
   `reader-passes-for-path` when you need every branch."
  [path]
  (let [fs (reg/features-of registry (dialect-of-path path))]
    (if (seq fs) fs default-features)))

(defn reader-passes-for-path
  "Return a vector of feature-sets to iterate over for multi-branch indexing.

   1-arity: portable extensions expand to `[#{:clj} #{:cljs}]`; every other
   extension yields a single pass equal to `features-for-path`.

   2-arity: portable extensions expand to one pass per id in `dialect-ids`,
   in the order given, skipping ids with no platform features.

   Callers should read the file ONCE per feature-set and union the results —
   `#?(...)` picks the FIRST matching feature, so a single pass with the union
   surfaces only one branch."
  ([path]
   (reader-passes-for-path path [:clj :cljs]))
  ([path dialect-ids]
   (if (= :portable (:dialect/kind (reg/dialect registry (dialect-of-path path))))
     (let [passes (into [] (comp (map #(reg/features-of registry %))
                                 (filter seq))
                        dialect-ids)]
       (if (seq passes) passes [default-features]))
     [(features-for-path path)])))

(defn dialects-reading
  "Ids of every registered dialect that consumes `path`'s extension, in
   registry order."
  [path]
  (if-let [e (ext-of path)]
    (reg/readers-of registry e)
    []))

(defn all-reader-passes-for-path
  "`reader-passes-for-path` fanned out over every dialect that actually reads
   the path's extension — the exhaustive multi-dialect indexing pass."
  [path]
  (reader-passes-for-path path (dialects-reading path)))

(defn native-ext
  "The extension owned by dialect `id`, or nil when it owns none."
  [id]
  (first (sort (:dialect/exts (reg/dialect registry id)))))

(m/=> clojure-source-ext? [:=> [:cat :any] [:or :boolean :nil]])
(m/=> clojure-syntax-ext? [:=> [:cat :any] [:or :boolean :nil]])
(m/=> tracked-source-ext? [:=> [:cat :any] [:or :boolean :nil]])

(m/=> lsp-source-ext? [:=> [:cat :any] [:or :boolean :nil]])

(m/=> strip-source-ext [:=> [:cat :any] [:maybe :string]])
(m/=> dialect-of-path [:=> [:cat :any] [:maybe schema/DialectId]])
(m/=> features-for-path [:=> [:cat :any] [:set schema/Feature]])
(m/=> dialects-reading [:=> [:cat :any] [:vector schema/DialectId]])
(m/=> all-reader-passes-for-path [:=> [:cat :any] [:vector [:set schema/Feature]]])
(m/=> native-ext [:=> [:cat [:maybe schema/DialectId]] [:maybe schema/Ext]])

;; A glob root carries a `*` segment and must be expanded against disk;
;; everything else is a literal path. Total over any root, including nil.
(m/=> glob-root? [:=> [:cat :any] :boolean])

(m/=> reader-passes-for-path
      [:function
       [:=> [:cat :any] [:sequential [:set :keyword]]]
       [:=> [:cat :any [:maybe [:sequential :keyword]]] [:sequential [:set :keyword]]]])

;; One dialect's OWN roots, never the union: a caller that knows which dialect
;; it is resolving must not inherit the others'.
(m/=> source-roots-for [:=> [:cat [:maybe :keyword]] [:vector :string]])

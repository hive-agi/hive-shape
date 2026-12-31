;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.nav.dialect
  "Which source dialects the reader must be shown a NORMALISED view of, and
   how. An OPEN set, resolved at call time.

   A dialect entry is `extension-string -> (fn [source] normalised-source)`.
   The normaliser is applied to the READ view only and never written to disk,
   so it must be pure and idempotent; length-preserving normalisers also keep
   source coordinates valid, which is why the built-in one is.

   `built-in-dialects` is the BASELINE, not the effective set. Consumers add
   their own with `register!` and read the result through `normalize` or
   `effective-dialects`; a value read from the baseline var is frozen at load
   time and cannot see a registration.

   SCOPED exactly like `hive-shape.rewrite.effect-vocab`: registrations are
   keyed by scope, distinct scopes never conflict, a scope shadows ::global,
   and only a same-scope disagreement is refused. Idempotence is by FUNCTION
   IDENTITY — re-registering a freshly built but equivalent closure counts as
   a conflict rather than a silent swap, because two opaque fns cannot be
   compared for behaviour and refusing is the recoverable direction.

   Extensions are matched CASE-SENSITIVELY, preserving what `cljel-path?` did."
  (:require [clojure.string :as str]
            [malli.core]
            [hive-shape.nav.cljel :as cljel]))

(def built-in-dialects
  "BUILT-IN BASELINE: extension -> normaliser.

   Held here rather than self-registered by each dialect namespace at load,
   so a built-in dialect can never go missing because nothing happened to
   require its namespace. Registration is for CONSUMERS, not for built-ins."
  {"cljel" cljel/normalize-source})

(def ^:dynamic *scope*
  "Scope key the zero-arg readers and `normalize` consult. ::global is the
   baseline every scope inherits."
  ::global)

(defonce ^:private registry
  ;; scope-key -> {extension -> normaliser-fn}
  (atom {}))

(defn- assert-registration
  [ext f]
  (when-not (and (string? ext) (not (str/blank? ext)))
    (throw (ex-info "Dialect extension must be a non-blank string"
                    {:type :dialect/invalid-extension :extension ext})))
  (when (str/starts-with? ext ".")
    (throw (ex-info "Dialect extension must not include the leading dot"
                    {:type :dialect/invalid-extension :extension ext})))
  (when-not (ifn? f)
    (throw (ex-info "Dialect normaliser must be a function"
                    {:type :dialect/invalid-normaliser :extension ext :normaliser f})))
  nil)

(defn register!
  "Register `normaliser` as the reader-normalisation for files ending in
   `.ext`. `ext` carries no leading dot.

   Re-registering the IDENTICAL fn in the same scope is idempotent. A
   different fn in the same scope is refused unless :replace? is true. A
   different fn in a different scope is never a conflict.

   opts: {:scope scope-key, :replace? bool}. Returns normaliser."
  ([ext normaliser] (register! ext normaliser {}))
  ([ext normaliser {:keys [scope replace?] :or {scope ::global replace? false}}]
   (assert-registration ext normaliser)
   (swap! registry
          (fn [scopes]
            (let [entries (get scopes scope)]
              (cond
                (not (contains? entries ext))
                (assoc-in scopes [scope ext] normaliser)

                (= normaliser (get entries ext))
                scopes

                replace?
                (assoc-in scopes [scope ext] normaliser)

                :else
                (throw (ex-info "Dialect registration conflict"
                                {:type       :dialect/conflict
                                 :extension  ext
                                 :scope      scope}))))))
   normaliser))

(defn unregister!
  "Remove the dialect registered for `ext` in `scope`. Returns the former
   normaliser, or nil. Never removes a built-in."
  ([ext] (unregister! ext ::global))
  ([ext scope]
   (let [former (get-in @registry [scope ext])]
     (swap! registry update scope dissoc ext)
     former)))

(defn registered
  "Normaliser registered for `ext` in `scope`, ignoring built-ins and ::global
   inheritance. Nil when the scope itself does not register it."
  ([ext] (registered ext *scope*))
  ([ext scope] (get-in @registry [scope ext])))

(defn registrations
  "Snapshot of the registry as {scope-key {extension normaliser}}. Built-ins
   excluded."
  []
  @registry)

(defn effective-dialects
  "The dialect table a read should actually use: `built-in-dialects`, then
   ::global registrations, then `scope`'s own — later layers win.

   Resolved at CALL TIME."
  ([] (effective-dialects *scope*))
  ([scope]
   (let [scopes @registry]
     (cond-> (merge built-in-dialects (get scopes ::global))
       (not= scope ::global) (merge (get scopes scope))))))

(defn extension
  "Extension of `path` without the dot, or nil. Case-sensitive. Considers only
   the basename, so a dot in a parent directory name is not an extension, and
   a leading-dot file (.bashrc) has none."
  [path]
  (when (some? path)
    (let [s    (str path)
          cut  (max (long (or (str/last-index-of s "/") -1))
                    (long (or (str/last-index-of s "\\") -1)))
          base (subs s (inc cut))
          i    (str/last-index-of base ".")]
      (when (and i (pos? i) (< (inc i) (count base)))
        (subs base (inc i))))))

(defn normalizer-for
  "The normaliser `path` resolves to, or nil."
  ([path] (normalizer-for path *scope*))
  ([path scope]
   (when-let [ext (extension path)]
     (get (effective-dialects scope) ext))))

(defn normalize
  "`source` as the reader should see it for `path`. Returns `source` UNCHANGED
   when the path resolves to no dialect, so it is safe to call on every path
   and replaces the per-dialect `(cond-> src (x-path? f) x/normalize)` idiom."
  ([path source] (normalize path source *scope*))
  ([path source scope]
   (if-let [f (normalizer-for path scope)]
     (f source)
     source)))

(defn line-offset
  "Zero-based character offset at which 1-based `line` begins in `s`."
  [s line]
  (loop [i 0
         n (dec (max 1 line))]
    (if (or (zero? n) (>= i (count s)))
      i
      (if-let [j (str/index-of s "\n" i)]
        (recur (inc j) (dec n))
        i))))

(defn offset-of
  "Zero-based character offset of 1-based [`line` `col`] in `s`."
  [s line col]
  (+ (line-offset s line) (dec (max 1 col))))

(defn span-recoverable?
  "True when a span located in the normalised `view` addresses the same
   characters in `raw`.

   Holds when no normalisation happened at all, or when it preserved length.
   Normalisers SHOULD be length-preserving, which is what keeps source
   coordinates valid; this is the runtime check that a given one actually was,
   so a caller can refuse rather than splice at shifted offsets."
  [raw view]
  (or (identical? raw view)
      (= (count raw) (count view))))

(defn- common-prefix-length
  [^String a ^String b]
  (let [n (min (count a) (count b))]
    (loop [i 0]
      (if (and (< i n) (= (.charAt a i) (.charAt b i)))
        (recur (inc i))
        i))))

(defn- common-suffix-length
  [^String a ^String b limit]
  (let [n (min limit (count a) (count b))]
    (loop [i 0]
      (if (and (< i n)
               (= (.charAt a (- (count a) 1 i))
                  (.charAt b (- (count b) 1 i))))
        (recur (inc i))
        i))))

(defn reproject
  "Apply to `raw` the edit that turned `view` into `new-view`.

   An editor must parse the NORMALISED view, but must write the RAW text, or
   it rewrites every dialect token in the file rather than the one region it
   was asked to change. `raw` and `view` are aligned character for character
   (span-recoverable?), so the edit is located as the single contiguous region
   between their common prefix and common suffix, and the same region of `raw`
   is replaced with `new-view`'s.

   Returns nil when the alignment does not hold, so a caller REFUSES rather
   than writing at shifted offsets.

   Sound for ONE contiguous edit, which is what a single z/replace or z/remove
   produces. Two separated edits would make the covering region span the
   unchanged text between them, and that text would come back from `new-view`
   in normalised form. Do not carry a multi-region rewrite through this."
  [raw view new-view]
  (when (span-recoverable? raw view)
    (let [pre      (common-prefix-length view new-view)
          max-suf  (- (min (count view) (count new-view)) pre)
          suf      (common-suffix-length view new-view max-suf)
          view-end (- (count view) suf)
          new-end  (- (count new-view) suf)]
      (str (subs raw 0 pre)
           (subs new-view pre new-end)
           (subs raw view-end)))))

(defn denormalise-span
  "Restore `m`'s `text-key` to the RAW file text when the read went through a
   normaliser.

   The parse layer must be handed the NORMALISED source, because the reader
   cannot read a raw dialect. But the caller asked for what is in the FILE: a
   normaliser rewrites its tokens wherever they appear, INCLUDING inside string
   literals, so handing back the normalised span means a round trip (read a
   form, edit it, write it back) silently corrupts the file.

   `line-key` holds the 1-based line the span starts on. It only narrows the
   search, so a missing or stale value costs a wider scan, never a wrong slice.

   Returns `m` unchanged when nothing was normalised. When the normaliser did
   not preserve length the span cannot be addressed in `raw` at all, and `m`
   comes back flagged :normalised? true so a caller can tell a raw span from a
   rewritten one instead of guessing."
  [m raw view text-key line-key]
  (if (or (not (map? m))
          (:error m)
          (identical? raw view)
          (not (string? (get m text-key))))
    m
    (if-not (span-recoverable? raw view)
      (assoc m :normalised? true)
      (let [text (get m text-key)
            from (line-offset view (or (get m line-key) 1))
            idx  (str/index-of view text from)]
        (if idx
          (assoc m text-key (subs raw idx (+ idx (count text))))
          (assoc m :normalised? true))))))

(defn denormalise-spans
  "`denormalise-span` over each map in `ms`, each located from its own
   `line-key`. Returns `ms` identical when nothing was normalised, so the
   non-dialect path allocates nothing."
  [ms raw view text-key line-key]
  (if (or (identical? raw view) (not (sequential? ms)))
    ms
    (mapv #(denormalise-span % raw view text-key line-key) ms)))

(defn reproject-result
  "Carry a WHOLE-FILE rewrite computed over the normalised `view` back onto
   `raw`, under key `k` of `result`.

   `result` came from an editor that parsed `view` and re-emitted the entire
   tree, so its text is normalised throughout. Only the region the editor
   actually changed may be taken from it; the rest must come from `raw`, or an
   edit to one clause rewrites every dialect token in the file.

   Returns `result` unchanged when nothing was normalised, and an error with
   :reason :dialect-not-length-preserving when raw and view are not aligned, so
   the caller refuses rather than writing at shifted offsets.

   Carries ONE contiguous edit; see `reproject` for why that bound is real."
  [result k raw view]
  (if (or (identical? raw view)
          (not (map? result))
          (:error result)
          (not (string? (get result k))))
    result
    (if-let [out (reproject raw view (get result k))]
      (assoc result k out)
      {:error  (str "Dialect normaliser did not preserve length; refusing to"
                    " write at shifted offsets")
       :reason :dialect-not-length-preserving})))

;; =============================================================================
;; Contracts
;;
;; INPUTS ARE PERMISSIVE WHERE THE FUNCTION ITSELF VALIDATES. `register!`
;; throws :dialect/invalid-extension on a blank or dotted extension, and that
;; refusal is behaviour worth testing; a strict :in schema would reject those
;; arguments before the function could throw, making its own error path
;; unreachable under instrumentation. So the constraint lives in
;; `assert-registration` and the docstring, and the contract states shape only.
;; =============================================================================

(def Extension
  "A dialect extension as stored: no leading dot, matched case-sensitively."
  [:string {:gen/elements ["cljel" "clj" "phel" "cljd"]}])

(def Normaliser
  "source -> normalised source. Opaque: only its callability is checkable, and
   the properties that matter (pure, idempotent, length-preserving) are laws
   `span-recoverable?` checks at runtime rather than things a schema can hold."
  [:fn {:error/message "must be callable"} ifn?])

(def ScopeKey
  "Any value may key a scope. Deliberately unconstrained, as in
   parse.semantics: a consumer's scope key is its own business."
  :any)

(def DialectTable
  "extension -> normaliser, as `effective-dialects` returns."
  [:map-of Extension Normaliser])

(malli.core/=> register!
               [:function
                [:=> [:cat :any :any] :any]
                [:=> [:cat :any :any [:maybe :map]] :any]])

(malli.core/=> unregister!
               [:function
                [:=> [:cat :any] [:maybe Normaliser]]
                [:=> [:cat :any ScopeKey] [:maybe Normaliser]]])

(malli.core/=> registered
               [:function
                [:=> [:cat :any] [:maybe Normaliser]]
                [:=> [:cat :any ScopeKey] [:maybe Normaliser]]])

(malli.core/=> registrations [:=> [:cat] [:map-of ScopeKey DialectTable]])

(malli.core/=> effective-dialects
               [:function
                [:=> [:cat] DialectTable]
                [:=> [:cat ScopeKey] DialectTable]])

(malli.core/=> extension [:=> [:cat :any] [:maybe :string]])

(malli.core/=> normalizer-for
               [:function
                [:=> [:cat :any] [:maybe Normaliser]]
                [:=> [:cat :any ScopeKey] [:maybe Normaliser]]])

(malli.core/=> normalize
               [:function
                [:=> [:cat :any :string] :string]
                [:=> [:cat :any :string ScopeKey] :string]])

(malli.core/=> line-offset [:=> [:cat :string :int] :int])
(malli.core/=> offset-of [:=> [:cat :string :int :int] :int])
(malli.core/=> span-recoverable? [:=> [:cat :string :string] :boolean])

;; `reproject` answers nil rather than throwing when the alignment does not
;; hold, which is the whole point: the caller refuses instead of writing at
;; shifted offsets.
(malli.core/=> reproject [:=> [:cat :string :string :string] [:maybe :string]])

(malli.core/=> denormalise-span
               [:=> [:cat :any :string :string :any :any] :any])

(malli.core/=> denormalise-spans
               [:=> [:cat :any :string :string :any :any] :any])

(malli.core/=> reproject-result
               [:=> [:cat :any :any :string :string] :any])

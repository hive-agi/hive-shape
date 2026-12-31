;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.rewrite.effect-vocab
  "Canonical impure-root vocabulary + pure effect lookup. Host-side (no carto
   deps): the single source of truth shared by the file-local
   `hive-shape.rewrite.effect-scan` finder and the KG-wide
   `cartography.detectors.purity-taint` detector, so the two cannot drift.

   OPEN SET. `impure-roots` is the BUILT-IN BASELINE, not the effective
   vocabulary: a consumer analysing its own code declares its own roots
   (`datomic.api/transact` is :io) through `register!` / `register-provider!`.
   Read the effective set with `effective-roots`, never from `impure-roots`
   directly — a value read from that var is frozen at load time and will not
   see a later registration.

   SCOPED. Registrations live under a scope key, defaulting to ::global.
   hive-shape loads once inside a shared long-lived image, so two projects
   registering different tags for the same qn is NORMAL, not a conflict:
   distinct scopes never collide, and a scope shadows ::global. Only a
   same-scope disagreement is refused."
  (:require [clojure.string :as str]
            [malli.core]))

(def impure-roots
  "BUILT-IN baseline: map qn-string → effect-keyword. Direct calls to these
   vars taint the calling defn with the corresponding effect tag.

   Vocabulary:
     :state       — mutable references (atoms, refs, vars, volatiles)
     :io          — file/console/shell side effects
     :clock       — wall-clock + sleep
     :network     — sockets / HTTP / URL host resolution
     :concurrency — work scheduled on another thread (futures, promises,
                    agents, pmap). Unschedulable on cljw/cljrs, so it is the
                    disqualifier for kernel extraction.
     :dynamic     — run-time var resolution and evaluation (requiring-resolve,
                    resolve, eval, intern): the callee is not knowable from
                    the source.

   VAR and macro references fire. Static host interop fires too, now that the
   carto scanner projects clj-kondo's :java-class-usages (only :call true
   method usages) into callee edges. kondo names the class FULLY QUALIFIED
   (`java.lang.System/nanoTime`), so every interop key must be spelled that way
   to match; the bare `System/...` and `Thread/sleep` spellings are kept only
   for producers that report the short class name. Constructor keys
   (`java.net.URL/.`) stay inert: kondo reports no method and :call nil for
   `(URL. ...)`, so no edge exists for them.

   NOT the effective vocabulary. Consumers extend it through `register!` /
   `register-provider!` and read the result with `effective-roots`; a value
   read from THIS var is frozen at load time and cannot see a registration."
  {;; :state — mutable references
   "clojure.core/atom"               :state
   "clojure.core/swap!"              :state
   "clojure.core/reset!"             :state
   "clojure.core/deref"              :state
   "clojure.core/vreset!"            :state
   "clojure.core/vswap!"             :state
   "clojure.core/ref-set"            :state
   "clojure.core/alter"              :state
   "clojure.core/swap-vals!"         :state
   "clojure.core/reset-vals!"        :state
   ;; :io — file / console / shell
   "clojure.core/println"            :io
   "clojure.core/print"              :io
   "clojure.core/printf"             :io
   "clojure.core/slurp"              :io
   "clojure.core/spit"               :io
   "clojure.java.io/file"            :io
   "clojure.java.io/reader"          :io
   "clojure.java.io/writer"          :io
   "clojure.java.io/copy"            :io
   "clojure.java.io/delete-file"     :io
   "clojure.java.io/make-parents"    :io
   "clojure.java.shell/sh"           :io
   ;; :clock — time + sleep
   "java.lang.System/currentTimeMillis" :clock
   "java.lang.System/nanoTime"       :clock
   "System/currentTimeMillis"        :clock
   "System/nanoTime"                 :clock
   "java.time.Instant/now"           :clock
   "java.time.LocalDate/now"         :clock
   "java.time.LocalDateTime/now"     :clock
   "java.time.ZonedDateTime/now"     :clock
   "java.time.OffsetDateTime/now"    :clock
   "java.lang.Thread/sleep"          :clock
   "Thread/sleep"                    :clock
   ;; :network — sockets / HTTP / URL
   "java.net.URL/."                  :network
   "java.net.Socket/."               :network
   "java.net.HttpURLConnection/."    :network
   "java.net.InetAddress/getByName"  :network
   ;; :concurrency — work on another thread (vars and macros only; Thread. and
   ;; java.util.concurrent.* are interop and would be inert here)
   "clojure.core/future"             :concurrency
   "clojure.core/future-call"        :concurrency
   "clojure.core/promise"            :concurrency
   "clojure.core/deliver"            :concurrency
   "clojure.core/agent"              :concurrency
   "clojure.core/send"               :concurrency
   "clojure.core/send-off"           :concurrency
   "clojure.core/pmap"               :concurrency
   "clojure.core/pcalls"             :concurrency
   "clojure.core/pvalues"            :concurrency
   ;; :dynamic — run-time resolution / evaluation
   "clojure.core/requiring-resolve" :dynamic
   "clojure.core/resolve"           :dynamic
   "clojure.core/ns-resolve"        :dynamic
   "clojure.core/find-var"          :dynamic
   "clojure.core/eval"              :dynamic
   "clojure.core/intern"            :dynamic})

(def ^:dynamic *scope*
  "Scope key `effective-roots` and the zero-arg registry readers consult.
   ::global is the baseline every scope inherits. Bind it around an analysis
   to select one project's vocabulary."
  ::global)

(defonce ^:private registry
  ;; scope-key -> {qn-string -> effect-keyword}
  (atom {}))

(defn- assert-registration
  [qn tag]
  (when-not (and (string? qn) (not (str/blank? qn)))
    (throw (ex-info "Impure-root qn must be a non-blank string"
                    {:type :effect-vocab/invalid-qn :qn qn})))
  (when-not (keyword? tag)
    (throw (ex-info "Effect tag must be a keyword"
                    {:type :effect-vocab/invalid-tag :qn qn :tag tag})))
  nil)

(defn register!
  "Register `qn` as an impure root tagged `tag`.

   Re-registering an equal tag in the same scope is idempotent. A DIFFERENT tag
   in the same scope is refused unless :replace? is true. A different tag in a
   different scope is never a conflict.

   opts: {:scope scope-key, :replace? bool}. Returns tag."
  ([qn tag] (register! qn tag {}))
  ([qn tag {:keys [scope replace?] :or {scope ::global replace? false}}]
   (assert-registration qn tag)
   (swap! registry
          (fn [scopes]
            (let [entries (get scopes scope)]
              (cond
                (not (contains? entries qn))
                (assoc-in scopes [scope qn] tag)

                (= tag (get entries qn))
                scopes

                replace?
                (assoc-in scopes [scope qn] tag)

                :else
                (throw (ex-info "Impure-root registration conflict"
                                {:type  :effect-vocab/conflict
                                 :qn    qn
                                 :scope scope
                                 :registered (get entries qn)
                                 :offered    tag}))))))
   tag))

(defn register-provider!
  "Atomically register every {qn tag} entry in `roots`. Installs all or none:
   a conflict on any entry leaves the registry untouched.

   opts: {:scope scope-key, :replace? bool}. Returns roots."
  ([roots] (register-provider! roots {}))
  ([roots {:keys [scope replace?] :or {scope ::global replace? false}}]
   (doseq [[qn tag] roots] (assert-registration qn tag))
   (swap! registry
          (fn [scopes]
            (let [entries (get scopes scope)]
              (when-not replace?
                (doseq [[qn tag] roots]
                  (when (and (contains? entries qn)
                             (not= tag (get entries qn)))
                    (throw (ex-info "Impure-root registration conflict"
                                    {:type  :effect-vocab/conflict
                                     :qn    qn
                                     :scope scope
                                     :registered (get entries qn)
                                     :offered    tag})))))
              (update scopes scope merge roots))))
   roots))

(defn unregister!
  "Remove `qn` from `scope`. Returns the former tag, or nil."
  ([qn] (unregister! qn ::global))
  ([qn scope]
   (let [former (get-in @registry [scope qn])]
     (swap! registry update scope dissoc qn)
     former)))

(defn unregister-provider!
  "Remove every entry of `roots` from `scope` that STILL equals its registered
   tag. Entries another provider has since replaced are left alone."
  ([roots] (unregister-provider! roots ::global))
  ([roots scope]
   (swap! registry update scope
          (fn [entries]
            (reduce (fn [acc [qn tag]]
                      (cond-> acc (= tag (get acc qn)) (dissoc qn)))
                    (or entries {})
                    roots)))
   roots))

(defn registered
  "Tag registered for `qn` in `scope`, ignoring built-ins and ::global
   inheritance. Nil when the scope itself does not register it."
  ([qn] (registered qn *scope*))
  ([qn scope] (get-in @registry [scope qn])))

(defn registrations
  "Snapshot of the registry as {scope-key {qn tag}}. Built-ins excluded."
  []
  @registry)

(defn effective-roots
  "The vocabulary a scan should actually use: built-in `impure-roots`, then
   ::global registrations, then `scope`'s own — later layers win.

   Resolved at CALL TIME. Read this rather than `impure-roots`, which is the
   frozen baseline and cannot see a registration."
  ([] (effective-roots *scope*))
  ([scope]
   (let [scopes @registry]
     (cond-> (merge impure-roots (get scopes ::global))
       (not= scope ::global) (merge (get scopes scope))))))

(defn effect-of-callee
  "Return the effect-keyword for `qn` if it matches an impure root, else nil.
   No graph walking.

   Resolves the EFFECTIVE vocabulary at call time, so a consumer that
   re-exports this var still observes later registrations — re-exporting a
   FUNCTION keeps the seam live, where re-exporting `impure-roots` freezes it."
  ([qn] (effect-of-callee qn *scope*))
  ([qn scope] (when (string? qn) (get (effective-roots scope) qn))))

;; =============================================================================
;; Contracts
;;
;; Inputs stay permissive because `assert-registration` is the validator and
;; THROWS: a strict :in would reject the arguments whose refusal is the
;; behaviour worth testing. Outputs are exact.
;; =============================================================================

(def EffectTag
  "An effect the vocabulary can carry. OPEN: :state, :io, :clock and :network
   are the built-in tags, but a consumer registering its own vocabulary may
   name its own, so this is not an enum. :concurrency and :dynamic are built in
   as well (see `impure-roots`)."
  :keyword)

(def RootTable
  "qn-string -> effect tag, as `effective-roots` returns."
  [:map-of :string EffectTag])

(def ScopeKey
  "Any value may key a scope. Unconstrained on purpose, as in nav.dialect and
   parse.semantics: a consumer's scope key is its own business."
  :any)

(malli.core/=> register!
               [:function
                [:=> [:cat :any :any] :any]
                [:=> [:cat :any :any [:maybe :map]] :any]])

(malli.core/=> register-provider!
               [:function
                [:=> [:cat :any] :any]
                [:=> [:cat :any [:maybe :map]] :any]])

(malli.core/=> unregister!
               [:function
                [:=> [:cat :any] [:maybe EffectTag]]
                [:=> [:cat :any ScopeKey] [:maybe EffectTag]]])

(malli.core/=> unregister-provider!
               [:function
                [:=> [:cat :any] :any]
                [:=> [:cat :any ScopeKey] :any]])

(malli.core/=> registered
               [:function
                [:=> [:cat :any] [:maybe EffectTag]]
                [:=> [:cat :any ScopeKey] [:maybe EffectTag]]])

(malli.core/=> registrations [:=> [:cat] [:map-of ScopeKey RootTable]])

(malli.core/=> effective-roots
               [:function
                [:=> [:cat] RootTable]
                [:=> [:cat ScopeKey] RootTable]])

;; Total over ANY input: a non-string qn is not an error, it simply matches no
;; root, which is what lets a caller hand it whatever a callee position held.
(malli.core/=> effect-of-callee
               [:function
                [:=> [:cat :any] [:maybe EffectTag]]
                [:=> [:cat :any ScopeKey] [:maybe EffectTag]]])

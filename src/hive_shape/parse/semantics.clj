(ns hive-shape.parse.semantics
  "Open semantic projections for project- and dependency-defined Clojure forms.

   Parsing never depends on registration: unknown forms remain structural syntax.
   Registration only promotes additional identity/signature/member facts.

   SCOPED. Registrations live under a scope key, defaulting to ::global.
   hive-shape loads once inside a shared long-lived image, so two projects
   registering different semantics for the same macro head is NORMAL, not a
   conflict: distinct scopes never collide, and a scope layers over ::global.
   Only a same-scope disagreement is refused. Bind `*scope*` around a parse to
   select one project's vocabulary.

   The READERS are effective by default, on purpose. `registrations` and
   `registered` answer what a parse in the current scope will actually resolve,
   ::global inheritance included, because their consumer asks `what grammar
   applies here` and `is this head bound by anyone`. `all-registrations`,
   `scope-registrations` and `scope-registered` are the scope-own views, for
   asking WHO declared something. rewrite.effect-vocab draws that line one
   function earlier; the divergence is deliberate and documented at
   `registered`."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [hive-shape.parse.tokens :as tokens]
            [hive-shape.parse.outline-cache :as ocache]
            [malli.core]
            [hive-shape.schema.parse-semantics :as psx]))

(defprotocol SyntaxSemantics
  "Extension point implemented by macro-aware semantic projectors."
  (project-syntax [semantics syntax]
    "Return a semantic projection map or nil.

     Supported keys:
       :type           keyword
       :name           string
       :dispatch       source spelling
       :address-style  :typed or :qualified
       :signature      {:arities [] :docstring nil :private? false}
       :members        compatibility member maps"))

(defprotocol MacroHeadResolver
  "Resolve source-written macro heads to canonical dependency symbols."
  (resolve-macro-head [resolver head]
    "Return a canonical symbol for head, or head when no mapping applies."))

(defrecord NamespaceMacroHeadResolver [aliases refers]
  MacroHeadResolver
  (resolve-macro-head [_ head]
    (if-not (symbol? head)
      head
      (let [head-ns (namespace head)
            local   (name head)]
        (cond
          (and head-ns (get aliases head-ns))
          (symbol (get aliases head-ns) local)

          (and (nil? head-ns) (get refers local))
          (symbol (get refers local) local)

          :else
          head)))))

(defn namespace-head-resolver
  "Build a macro-head resolver from extract-ns-declaration :requires entries."
  [requires]
  (let [{:keys [aliases refers]}
        (reduce (fn [acc {:keys [ns as refer]}]
                  (let [acc (if (seq as)
                              (assoc-in acc [:aliases as] ns)
                              acc)]
                    (reduce (fn [m referred]
                              (assoc-in m [:refers (str referred)] ns))
                            acc
                            (or refer []))))
                {:aliases {} :refers {}}
                (or requires []))]
    (->NamespaceMacroHeadResolver aliases refers)))

(def identity-head-resolver
  "Macro-head resolver with no namespace aliases or refers."
  (->NamespaceMacroHeadResolver {} {}))

(defn- child-at
  [list-loc index]
  (nth (->> (z/down list-loc)
            (iterate z/right)
            (take-while some?))
       index
       nil))

(defn- keyword-name
  [loc]
  (let [source (some-> loc z/string str/trim)
        bare (some-> source (str/replace #"^:+" ""))
        slash (some-> bare (str/last-index-of "/"))]
    (when-not (str/blank? bare)
      (if slash
        (subs bare (inc slash))
        bare))))

(defn- projected-name
  [style loc]
  (case style
    :keyword (keyword-name loc)
    :symbol (let [value (some-> loc tokens/safe-sexpr)]
              (when (symbol? value)
                (str value)))
    :string (let [value (some-> loc tokens/safe-sexpr)]
              (when (string? value)
                value))
    :source (some-> loc z/string str/trim not-empty)
    nil))

(defrecord PositionalSemantics
  [type name-index name-style dispatch-index address-style signature members]
  SyntaxSemantics
  (project-syntax [_ {:keys [location]}]
    (let [name-loc (child-at location name-index)
          dispatch-loc (when (some? dispatch-index)
                         (child-at location dispatch-index))
          projected-members (cond
                              (fn? members) (members location)
                              (sequential? members) members
                              :else nil)]
      (cond-> {:type type
               :name (projected-name name-style name-loc)
               :address-style address-style}
        dispatch-loc
        (assoc :dispatch (str/trim (z/string dispatch-loc)))

        signature
        (assoc :signature
               (if (fn? signature)
                 (signature location)
                 signature))

        (seq projected-members)
        (assoc :members (vec projected-members))))))

(defrecord FunctionSemantics [project]
  SyntaxSemantics
  (project-syntax [_ syntax]
    (project syntax)))

(defprotocol SyntaxSemanticsProvider
  "Dependency boundary supplying canonical macro-head semantics."
  (semantics-registrations [provider]
    "Return a map of canonical macro-head symbols to SyntaxSemantics values."))

(defrecord MapSemanticsProvider [entries]
  SyntaxSemanticsProvider
  (semantics-registrations [_] entries))

(defn provider
  "Build a dependency semantics provider from a macro-head map."
  [entries]
  (when-not (map? entries)
    (throw (ex-info "Semantics provider requires a map"
                    {:type :form-semantics/invalid-provider
                     :value entries})))
  (->MapSemanticsProvider entries))

(defn positional
  "Build data-driven positional semantics for common macro grammars.

   Required: :type, :name-index, :name-style.
   Optional :address-style is :typed (default), :qualified, or :reference.
   A :reference form NAMES a definition it does not introduce, so it is
   addressable only by its typed spelling and never claims the subject's
   own address."
  [{:keys [type name-index name-style dispatch-index address-style
           signature members]
    :or {address-style :typed}}]
  (when-not (keyword? type)
    (throw (ex-info "Positional semantics requires keyword :type"
                    {:type :form-semantics/invalid-type
                     :value type})))
  (when-not (and (nat-int? name-index)
                 (#{:symbol :keyword :string :source} name-style))
    (throw (ex-info "Positional semantics requires an index and name style"
                    {:type :form-semantics/invalid-name-selector
                     :name-index name-index
                     :name-style name-style})))
  (when-not (#{:typed :qualified :reference} address-style)
    (throw (ex-info "Unsupported semantic address style"
                    {:type :form-semantics/invalid-address-style
                     :address-style address-style})))
  (->PositionalSemantics type name-index name-style dispatch-index
                         address-style signature members))

(defn projector
  "Adapt an arbitrary syntax -> semantic-map function to SyntaxSemantics."
  [f]
  (when-not (fn? f)
    (throw (ex-info "Semantic projector must be a function"
                    {:type :form-semantics/invalid-projector
                     :value f})))
  (->FunctionSemantics f))

(def ^:dynamic *scope*
  "Scope key the zero-arity registry readers and `project` consult. ::global is
   the baseline every other scope inherits. Bind it around a parse to select one
   project's macro vocabulary."
  ::global)

(defonce ^:private registry
  ;; scope-key -> {canonical-macro-head-symbol -> SyntaxSemantics}
  (atom {}))

;; This registry is a HIDDEN INPUT to every outline: the same source outlines
;; differently once a head is registered. parse.forms memoizes outlines on the
;; source content alone, so the memo has to be dropped whenever the vocabulary
;; moves. A watch rather than a call in each mutating fn: it covers register!,
;; register-provider!, unregister!, unregister-provider! and anything added
;; later, which a per-call-site invalidation would not.
(add-watch registry ::invalidate-outline-cache
           (fn [_ _ old new]
             (when (not= old new)
               (ocache/clear!))))

(defn- assert-registration
  [head semantics]
  (when-not (symbol? head)
    (throw (ex-info "Macro head must be a symbol"
                    {:type :form-semantics/invalid-head
                     :value head})))
  (when-not (satisfies? SyntaxSemantics semantics)
    (throw (ex-info "Semantics must satisfy SyntaxSemantics"
                    {:type :form-semantics/invalid-semantics
                     :value semantics})))
  [head semantics])

(defn- conflicting-heads
  "The heads `offered` binds to a value `entries` already binds differently.
   Empty when every offered head is absent or registered to an equal value.
   Pure: decides the conflict, touches no registry."
  [entries offered]
  (->> offered
       (keep (fn [[head semantics]]
               (when (and (contains? entries head)
                          (not= semantics (get entries head)))
                 head)))
       vec))

(defn- merged-registrations
  "`scopes` with every entry of `offered` installed under `scope`.

   Absent heads are added, equal heads are a no-op, and a head the same scope
   already binds differently is a conflict unless :replace?. A different scope
   binding the same head is never a conflict. All or none: the throw happens
   before any entry is installed.

   Pure, so the registration policy is testable without an atom."
  [scopes scope offered {:keys [replace? error-type]}]
  (let [entries (get scopes scope)
        clashes (if replace? [] (conflicting-heads entries offered))]
    (when (seq clashes)
      (throw (ex-info "Macro semantics registration conflict"
                      {:type  error-type
                       :scope scope
                       :heads clashes})))
    (update scopes scope merge offered)))

(defn register!
  "Register semantics for an exact macro head, in `scope`.

   Re-registering an equal value in the same scope is idempotent. A conflicting
   value in the same scope is refused unless :replace? is true. The same head
   carrying DIFFERENT semantics in a different scope is never a conflict.

   opts: {:scope scope-key, :replace? bool}. Returns semantics."
  ([head semantics]
   (register! head semantics {}))
  ([head semantics {:keys [scope replace?] :or {scope ::global replace? false}}]
   (assert-registration head semantics)
   (swap! registry merged-registrations scope {head semantics}
          {:replace? replace? :error-type :form-semantics/conflict})
   semantics))

(defn register-provider!
  "Atomically register every macro semantics entry supplied by provider, in
   `scope`. Installs all or none: a conflict on any entry leaves the registry
   untouched.

   opts: {:scope scope-key, :replace? bool}. Returns provider."
  ([provider]
   (register-provider! provider {}))
  ([provider {:keys [scope replace?] :or {scope ::global replace? false}}]
   (when-not (satisfies? SyntaxSemanticsProvider provider)
     (throw (ex-info "Provider must satisfy SyntaxSemanticsProvider"
                     {:type :form-semantics/invalid-provider
                      :value provider})))
   (let [provided (semantics-registrations provider)]
     (doseq [[head semantics] provided]
       (assert-registration head semantics))
     (swap! registry merged-registrations scope provided
            {:replace? replace? :error-type :form-semantics/provider-conflict}))
   provider))

(defn unregister-provider!
  "Remove every entry of `provider` from `scope` that STILL equals its
   registered value. Entries another provider has since replaced are left
   alone. Returns provider."
  ([provider]
   (unregister-provider! provider ::global))
  ([provider scope]
   (when-not (satisfies? SyntaxSemanticsProvider provider)
     (throw (ex-info "Provider must satisfy SyntaxSemanticsProvider"
                     {:type :form-semantics/invalid-provider
                      :value provider})))
   (let [provided (semantics-registrations provider)]
     (swap! registry update scope
            (fn [entries]
              (reduce-kv (fn [acc head semantics]
                           (if (= semantics (get acc head))
                             (dissoc acc head)
                             acc))
                         (or entries {})
                         provided))))
   provider))

(defn unregister!
  "Remove exact macro-head semantics from `scope`. Returns the former value,
   or nil when that scope did not register the head."
  ([head]
   (unregister! head ::global))
  ([head scope]
   (let [former (get-in @registry [scope head])]
     (swap! registry update scope dissoc head)
     former)))

(defn registrations
  "The macro vocabulary a parse in `scope` actually resolves against: the
   ::global layer, then `scope`'s own, later layers winning. A flat
   {macro-head semantics} map, which is the shape this has always returned and
   the shape psx/SemanticsRegistry describes.

   Resolved at CALL TIME. A consumer that re-exports this FUNCTION keeps the
   seam live and observes later registrations; one that re-exports a snapshot
   freezes it at wiring time.

   Ask `all-registrations` for the scope-partitioned view."
  ([]
   (registrations *scope*))
  ([scope]
   (let [scopes @registry]
     (cond-> (get scopes ::global {})
       (not= scope ::global) (merge (get scopes scope))))))

(defn all-registrations
  "Snapshot the whole registry as {scope-key {macro-head semantics}}.

   The STORED shape, for inspection and for save/restore around a test. What a
   parse resolves against is `registrations`."
  []
  @registry)

(defn scope-registrations
  "The entries `scope` itself registers, WITHOUT ::global inheritance. Empty
   when that scope has registered nothing."
  [scope]
  (get @registry scope {}))

(defn scope-registered
  "The projector `scope` itself registers for `head`, WITHOUT ::global
   inheritance. Nil when the scope does not register it, even if ::global does.
   Use it to ask WHO declared a grammar; use `registered` to ask what a parse
   in that scope will actually resolve."
  [head scope]
  (get (scope-registrations scope) head))

(defn registered
  "The projector `head` resolves to in `scope`: the scope's own entry when it
   has one, else the ::global entry it inherits.

   DELIBERATE DIVERGENCE from rewrite.effect-vocab/registered, which reports a
   scope's own entry ONLY. This one is EFFECTIVE because its consumer asks a
   different question: hive-carto's ShapeGrammarRegistry uses it as `is this
   head bound by anyone` to decide whether to install over an existing grammar.
   Narrowing it to scope-own would answer nil for a head ::global already binds,
   and carto would install straight over that binding. Ask `scope-registered`
   for the scope-own reading."
  ([head]
   (registered head *scope*))
  ([head scope]
   (get (registrations scope) head)))

(defn- unique-qualified-registration
  "The one head in `effective` whose short name is `head`'s, when a bare head
   names exactly one registered qualified head. Nil when zero or many match:
   an ambiguous short name is not resolved by guessing.

   Pure over the vocabulary passed in, so the caller derefs the registry once."
  [effective head]
  (when (and (symbol? head) (nil? (namespace head)))
    (let [matches (->> (keys effective)
                       (filter #(= (name head) (name %)))
                       vec)]
      (when (= 1 (count matches))
        (first matches)))))

(defn project
  "Project registered semantics for inspected ListFormSyntax, or nil.

   Resolves against the vocabulary of `*scope*`, read once per call, so a
   registration made after this namespace loaded is still seen."
  [{:keys [head-symbol head-resolver] :as syntax}]
  (let [effective  (registrations)
        resolver   (or head-resolver identity-head-resolver)
        canonical  (resolve-macro-head resolver head-symbol)
        candidates (->> [canonical
                         head-symbol
                         (unique-qualified-registration effective head-symbol)]
                        (remove nil?)
                        distinct)]
    (some (fn [head]
            (when-let [semantics (get effective head)]
              (some-> (project-syntax semantics syntax)
                      (assoc :semantic-head head))))
          candidates)))

(malli.core/=> assert-registration [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] [:vector :any]])

(malli.core/=> positional
               [:=> [:cat psx/PositionalSpec] psx/PositionalProjector])

(malli.core/=> provider
               [:=> [:cat psx/ProviderEntries] psx/MapProvider])

(malli.core/=> projector
               [:=> [:cat fn?] psx/FunctionProjector])

(malli.core/=> namespace-head-resolver
               [:=> [:cat psx/NsRequires] psx/HeadResolver])

(malli.core/=> register!
               [:function
                [:=> [:cat :symbol [:and psx/Semantics [:fn #(satisfies? SyntaxSemantics %)]]] psx/Semantics]
                [:=> [:cat :symbol [:and psx/Semantics [:fn #(satisfies? SyntaxSemantics %)]] psx/RegisterOpts] psx/Semantics]])

(malli.core/=> register-provider!
               [:function
                [:=> [:cat [:and psx/Provider [:fn #(satisfies? SyntaxSemanticsProvider %)]]] psx/Provider]
                [:=> [:cat [:and psx/Provider [:fn #(satisfies? SyntaxSemanticsProvider %)]] psx/RegisterOpts] psx/Provider]])

(malli.core/=> unregister-provider!
               [:function
                [:=> [:cat [:and psx/Provider [:fn #(satisfies? SyntaxSemanticsProvider %)]]] psx/Provider]
                [:=> [:cat [:and psx/Provider [:fn #(satisfies? SyntaxSemanticsProvider %)]] psx/ScopeKey] psx/Provider]])

(malli.core/=> unregister!
               [:function
                [:=> [:cat :symbol] [:maybe psx/Semantics]]
                [:=> [:cat :symbol psx/ScopeKey] [:maybe psx/Semantics]]])

(malli.core/=> registrations
               [:function
                [:=> [:cat] psx/SemanticsRegistry]
                [:=> [:cat psx/ScopeKey] psx/SemanticsRegistry]])

(malli.core/=> all-registrations
               [:=> [:cat] psx/ScopedSemanticsRegistry])

(malli.core/=> scope-registrations
               [:=> [:cat psx/ScopeKey] psx/SemanticsRegistry])

(malli.core/=> scope-registered
               [:=> [:cat :symbol psx/ScopeKey] [:maybe psx/Semantics]])

(malli.core/=> registered
               [:function
                [:=> [:cat :symbol] [:maybe psx/Semantics]]
                [:=> [:cat :symbol psx/ScopeKey] [:maybe psx/Semantics]]])

(malli.core/=> project
               [:=> [:cat psx/InspectedSyntax] psx/ProjectionResult])

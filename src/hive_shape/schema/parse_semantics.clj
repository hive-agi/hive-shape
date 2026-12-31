(ns hive-shape.schema.parse-semantics
  "Malli value-objects for `hive-shape.parse.semantics` — the open macro-semantics
   registry, its projectors, and what a projection answers.

   Requires NOTHING from hive-shape.parse.semantics: the implementation requires
   this. That is why Semantics and Provider are opaque `some?` here and are
   :and-composed with a local `satisfies?` guard AT the contract site, where the
   protocols are in scope.")

(def NsRequire
  "One :requires entry of an extracted ns declaration, as
   parse.meta/find-ns-clauses emits it: :ns, :as and :refer are STRINGS, never
   symbols. Every key optional and nilable — a malformed require clause still
   yields an entry, and namespace-head-resolver skips what it cannot use."
  [:map
   [:ns    {:optional true} [:maybe :string]]
   [:as    {:optional true} [:maybe :string]]
   [:refer {:optional true} [:maybe [:sequential :string]]]])

(def NsRequires
  "The :requires seq a head resolver is built from. nil, [], and entries that are
   nil or {} are all ACCEPTED input — parse.forms/source-requires answers nil for
   a source with no ns form."
  [:maybe [:sequential [:maybe NsRequire]]])

(def HeadResolver
  "A NamespaceMacroHeadResolver value. Both keys always present, never nil: the
   empty resolver is {:aliases {} :refers {}}. Keys and values are STRINGS —
   resolve-macro-head looks up by (namespace head) and rebuilds with the 2-arity
   `symbol`, both string-typed. :aliases maps alias -> namespace; :refers maps
   referred name -> namespace."
  [:map
   [:aliases [:map-of :string :string]]
   [:refers  [:map-of :string :string]]])

(def Semantics
  "A value implementing parse.semantics/SyntaxSemantics. Opaque here — protocol
   satisfaction is asserted at the contract site inside the implementation
   namespace, the only place the protocol is in scope.

   NOT a generator source: a synthesized value will not satisfy the protocol."
  [:fn {:error/message "must satisfy hive-shape.parse.semantics/SyntaxSemantics"} some?])

(def Provider
  "A value implementing parse.semantics/SyntaxSemanticsProvider. Opaque here for
   the same reason as Semantics. NOT a generator source."
  [:fn {:error/message "must satisfy hive-shape.parse.semantics/SyntaxSemanticsProvider"} some?])

(def ProviderEntries
  "The macro-head map a provider is built from: canonical macro-head SYMBOLS to
   SyntaxSemantics values. Empty is legal. `provider` itself checks only map-ness;
   the per-entry symbol/protocol check happens on registration."
  [:map-of :symbol Semantics])

(def MapProvider
  "A MapSemanticsProvider value: the entries map it was built from, verbatim."
  [:map [:entries ProviderEntries]])

(def PositionalSpec
  "Input to `positional`: the data-driven grammar of one macro head. :type,
   :name-index and :name-style are REQUIRED and guarded — a spec missing any is
   refused with ex-info. :address-style defaults to :typed only when the key is
   ABSENT; an explicit nil is refused. :signature and :members are each either a
   literal value or a (fn [location] …) invoked at projection time."
  [:map
   [:type           :keyword]
   [:name-index     nat-int?]
   [:name-style     [:enum :symbol :keyword :string :source]]
   [:dispatch-index {:optional true} [:maybe :int]]
   [:address-style  {:optional true} [:enum :typed :qualified :reference]]
   [:signature      {:optional true} [:maybe [:or :map fn?]]]
   [:members        {:optional true} [:maybe [:or [:sequential :map] fn?]]]])

(def PositionalProjector
  "A PositionalSemantics value. Every field is present — it is a record — so the
   optional keys of PositionalSpec appear here as required-and-nilable, and
   :address-style carries the resolved :typed default."
  [:map
   [:type           :keyword]
   [:name-index     nat-int?]
   [:name-style     [:enum :symbol :keyword :string :source]]
   [:dispatch-index [:maybe :int]]
   [:address-style  [:enum :typed :qualified :reference]]
   [:signature      [:maybe [:or :map fn?]]]
   [:members        [:maybe [:or [:sequential :map] fn?]]]])

(def FunctionProjector
  "A FunctionSemantics value: the adapted syntax -> semantic-map function under
   :project. `fn?`, not `ifn?` — `projector` refuses anything fn? rejects."
  [:map [:project fn?]])

(def ScopeKey
  "A registry scope key.

   Deliberately unconstrained: a scope is an identity the CONSUMER supplies,
   not a vocabulary this library owns. hive-carto passes a :project-dir string,
   tests pass namespaced keywords, and ::semantics/global is the baseline every
   scope inherits."
  :any)

(def RegisterOpts
  "Options to register!. :replace? defaults to false; without it a conflicting
   re-registration is refused and an equal one is idempotent. :scope defaults
   to the baseline, and two DIFFERENT scopes never conflict with each other."
  [:map
   [:replace? {:optional true} :boolean]
   [:scope    {:optional true} ScopeKey]])

(def SemanticsRegistry
  "The EFFECTIVE macro vocabulary of one scope: canonical macro-head SYMBOLS to
   SyntaxSemantics values. What `effective-registrations` answers, and what
   `project` reads. Empty on a fresh image. Keys are symbols by construction:
   every write path passes assert-registration."
  [:map-of :symbol Semantics])

(def ScopedSemanticsRegistry
  "The registry as it is actually stored, and what `registrations` snapshots:
   one SemanticsRegistry per ScopeKey. A scope absent from the map registers
   nothing; ::semantics/global is the layer every other scope inherits.

   Two scopes binding the same head to different semantics is NORMAL in a
   shared long-lived image, not a conflict."
  [:map-of ScopeKey SemanticsRegistry])

(def InspectedSyntax
  "The inspected list form `project` reads — in practice a
   parse.forms/ListFormSyntax record, of which it reads :head-symbol and
   :head-resolver. nil and a map carrying neither key are ACCEPTED input and
   answer nil."
  [:maybe :map])

(def SemanticProjection
  "A projected semantic map. :semantic-head is the registry key the projection was
   found under and is ALWAYS present and a symbol — the registry holds only symbol
   keys. Every other key is contributed by the projector. :name is nil when the
   configured name style does not match the source at :name-index."
  [:map
   [:semantic-head :symbol]
   [:type          {:optional true} [:maybe :keyword]]
   [:name          {:optional true} [:maybe :string]]
   [:address-style {:optional true} [:maybe :keyword]]
   [:dispatch      {:optional true} [:maybe :string]]
   [:signature     {:optional true} [:maybe :map]]
   [:members       {:optional true} [:maybe [:sequential :map]]]])

(def ProjectionResult
  "The answer of `project`: a semantic projection, or nil when no candidate head is
   registered. nil is the normal answer for an unregistered form, not a failure."
  [:maybe SemanticProjection])

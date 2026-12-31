(ns hive-shape.schema.parse
  "Malli value-objects for the `hive-shape.parse` FACADE.

   Every public name in hive-shape.parse is a plain (def x delegate/x) re-export,
   so the value is frozen at load time and instrumenting the DELEGATE var does
   not protect a callsite that went through the facade. Contracting the facade is
   the only way facade callsites get checked — which is why a few shapes here
   duplicate contracts that already exist one layer down.

   Satellite value objects are REUSED from hive-shape.schema.satellite rather
   than re-minted."
  (:require [hive-shape.parse.anchor :as anchor]
            [hive-shape.parse.address :as address]
            [hive-shape.parse.semantics :as semantics]
            [hive-shape.schema.satellite :as sat-schema]
            [hive-shape.schema.zip :as zip-schema]))

(def Source
  "Clojure source text, or nil. Every reader in this facade accepts nil and blank
   text and answers with its empty value rather than throwing."
  [:maybe :string])

(def SourceId
  "Opaque identity bound to a parsed source — a file path, a buffer id, anything.
   Compared only for equality, and nil in the source-id-less arities."
  :any)

(def Zloc
  "A rewrite-clj zipper location. Defined once in hive-shape.schema.zip; both the
   [node path] vector and the :track-position? map qualify."
  zip-schema/Zloc)

(def ComplexityMetrics
  "Form-level complexity. Every count is non-negative; an atomic form yields all
   zeros."
  [:map
   [:nesting-depth :int]
   [:let-bindings  :int]
   [:cond-branches :int]
   [:total-nodes   :int]
   [:interop-calls :int]])

(def Arity
  "One arity of a definition: its argument vector rendered as strings, and the
   line it opens on."
  [:map
   [:args [:vector :string]]
   [:line :int]])

(def OutlineForm
  "One top-level or nested definition as file-outline projects it. :type is OPEN —
   registered macro semantics contribute new type keywords. :name is nil for a
   form that names nothing. :schema rides only on a form that owns a :local
   function-schema satellite."
  [:map
   [:type          :keyword]
   [:name          [:maybe :string]]
   [:dispatch      [:maybe :string]]
   [:body-str      :string]
   [:line          :int]
   [:col           :int]
   [:end-line      :int]
   [:arities       [:vector Arity]]
   [:docstring     [:maybe :string]]
   [:private?      :boolean]
   [:nesting-depth :int]
   [:let-bindings  :int]
   [:cond-branches :int]
   [:total-nodes   :int]
   [:interop-calls :int]
   [:schema {:optional true} [:vector sat-schema/LinkedSatellite]]])

(def MemberForm
  "A nested member as the addressing projections carry it. Identity and source
   extent only: no arity, docstring, visibility or complexity keys."
  [:map
   [:type     :keyword]
   [:name     :string]
   [:parent   [:maybe :string]]
   [:member?  :boolean]
   [:line     :int]
   [:col      :int]
   [:end-line :int]
   [:body-str :string]])

(def ParsedForm
  "What the addressing projections resolve to. The two variants are disjoint — a
   member carries :parent/:member? and no complexity keys, an outline form the
   reverse."
  [:or OutlineForm MemberForm])

(def OutlineSummary
  "Counts over one outlined source. :schema-count counts function-schema
   satellites, not forms."
  [:map
   [:total-forms    :int]
   [:defn-count     :int]
   [:def-count      :int]
   [:protocol-count :int]
   [:record-count   :int]
   [:schema-count   :int]
   [:max-nesting    :int]
   [:loc            :int]])

(def FileOutline
  "A structural outline of one Clojure source string. :forms holds ONLY outline
   forms — protocol methods and registered members reach a caller through the
   addressing projections, never here."
  [:map
   [:ns         [:maybe :string]]
   [:forms      [:vector OutlineForm]]
   [:satellites [:vector sat-schema/LinkedSatellite]]
   [:summary    OutlineSummary]])

(def ExtractedForm
  "One extracted form body with its source extent. :dispatch rides on a
   dispatch-carrying top-level form; :parent and :member? ride on a nested member
   instead — never both."
  [:map
   [:form-str   :string]
   [:start-line :int]
   [:end-line   :int]
   [:type       :keyword]
   [:name       [:maybe :string]]
   [:dispatch {:optional true} [:maybe :string]]
   [:parent   {:optional true} [:maybe :string]]
   [:member?  {:optional true} :boolean]])

(def FormPredicates
  "Structural filter for find-forms-matching, nil selecting everything.
   Deliberately an untyped open map — the pred-map arrives from a JSON boundary
   and an unrecognised or wrongly-typed key is IGNORED, not refused."
  [:maybe :map])

(def NsDeclaration
  "A parsed ns declaration. :requires are libspec maps with prefix lists expanded;
   :imports are the import clauses exactly as written."
  [:map
   [:ns-name  [:maybe :string]]
   [:requires [:vector sat-schema/Require]]
   [:imports  [:vector :string]]
   [:meta     [:maybe :map]]])

(def FormRef
  "A form named in a diff by identity and position only."
  [:map
   [:name [:maybe :string]]
   [:type :keyword]
   [:line :int]])

(def ChangedForm
  "A form present in both sources whose body differs, with the signed complexity
   movement between them."
  [:map
   [:name     [:maybe :string]]
   [:type     :keyword]
   [:old-line :int]
   [:new-line :int]
   [:complexity-delta [:map
                       [:nesting-depth :int]
                       [:let-bindings  :int]]]])

(def FormsDiff
  "Structural difference between two sources. All three lanes are VECTORS, empty
   when nothing moved — never nil, so a diff is always destructurable."
  [:map
   [:added   [:vector FormRef]]
   [:removed [:vector FormRef]]
   [:changed [:vector ChangedForm]]])

(def Handle
  "The [form-type name] pair a form is addressable by. Both halves always present
   — an entry that names nothing is dropped before it becomes a handle."
  [:tuple :keyword :string])

(def HandleSet
  "Every handle a source exposes. Empty set for nil, blank or unparseable source."
  [:set Handle])

(def Anchor
  "A canonical Anchor value object from hive-shape.parse.anchor."
  [:fn anchor/anchor?])

(def AnchorSet
  "Canonical Anchors. Empty set for nil, blank or unparseable source."
  [:set Anchor])

(def AddressableForm
  "One parsed form paired with every canonical Anchor that addresses it. The
   anchor set is NEVER empty — a form with no anchor is not addressable."
  [:map
   [:form    ParsedForm]
   [:anchors [:and AnchorSet [:fn seq]]]])

(def SemanticAddress
  "A form address in its semantic spelling, or an Anchor. nil resolves to nothing
   rather than throwing."
  [:maybe [:or :string Anchor]])

(def AddressRequest
  "Anything the address resolvers and editors accept: an address string (semantic
   or structural @path~fingerprint), an Anchor, a SyntaxAddress, or a whole
   FormAddress. nil resolves to nothing rather than throwing."
  [:maybe [:or :string
           Anchor
           [:fn address/syntax-address?]
           [:fn address/form-address?]]])

(def FormAddress
  "A FormAddress value object: the semantic Anchors and the structural
   SyntaxAddress of one form."
  [:fn address/form-address?])

(def AddressedForm
  "A resolved AddressedForm value object: address, syntax kind, and body text."
  [:fn address/addressed-form?])

(def Cursor
  "A 1-based line/column position."
  [:map [:line :int] [:col :int]])

(def CursorSpan
  "A 1-based line/column span, END-EXCLUSIVE: :end is the position just past the
   last character of the span."
  [:map [:start Cursor] [:end Cursor]])

(def AddressEditOk
  "A completed address-targeted edit. :source is the WHOLE rewritten source,
   :deleted-text the syntax that was replaced or removed."
  [:map
   [:ok           [:= true]]
   [:source       :string]
   [:deleted-text :string]
   [:line-range   CursorSpan]
   [:address      FormAddress]
   [:kind         [:fn address/form-kind?]]
   [:body-str     :string]])

(def AddressEditErr
  "A refused address-targeted edit — unknown address, or a stale structural
   fingerprint. :reason is OPEN: guards are added as new refusal causes appear."
  [:map
   [:error     :string]
   [:reason    :keyword]
   [:requested :any]])

(def AddressEditResult
  "The two variants of an address-targeted edit. A caller must branch on :ok
   before reading :source — the source is ABSENT from the refusal, not empty."
  [:or AddressEditOk AddressEditErr])

(def SubjectResolution
  "How one satellite's subject spelling reaches the var it names. :subject-qn is
   nil exactly when :link is :unresolved."
  [:map
   [:subject-qn [:maybe :string]]
   [:link       sat-schema/Link]])

(def SatellitesBySubject
  "Satellites grouped by resolved subject qn, source order preserved within each
   group. Unresolved satellites group under the nil key. Every group is
   non-empty."
  [:map-of [:maybe :string] [:and [:vector sat-schema/LinkedSatellite] [:fn seq]]])

(def LocalSatellites
  "Satellites whose subject resolves into the source's own namespace, keyed by
   bare subject name, source order preserved. Every group is non-empty."
  [:map-of :string [:and [:vector sat-schema/LinkedSatellite] [:fn seq]]])

(def SatelliteTargets
  "Names a satellite may be bound to — bare or qualified — in any seqable
   container, set or vector alike. nil selects nothing."
  [:seqable :string])

(def Semantics
  "A value satisfying hive-shape.parse.semantics/SyntaxSemantics."
  [:fn {:error/message "does not satisfy SyntaxSemantics"}
   (fn [x] (satisfies? semantics/SyntaxSemantics x))])

(def SemanticsProvider
  "A value satisfying hive-shape.parse.semantics/SyntaxSemanticsProvider."
  [:fn {:error/message "does not satisfy SyntaxSemanticsProvider"}
   (fn [x] (satisfies? semantics/SyntaxSemanticsProvider x))])

(def RegisterOpts
  "Options for registering macro semantics. :replace? true lets a conflicting
   value overwrite the registered one; absent means refuse the conflict."
  [:map [:replace? {:optional true} :boolean]])

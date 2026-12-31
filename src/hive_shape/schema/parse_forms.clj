(ns hive-shape.schema.parse-forms
  "Malli value-objects for `hive-shape.parse.forms` — outlining a source, the
   addressable projections over it, and extraction by address or line.

   Requires parse.anchor (acyclic: it reaches only clojure.string, hive-dsl.adt
   and malli.core) and schema.zip. It does NOT require parse.semantics — the
   MacroHeadResolver protocol is resolved through the var at validation time, so
   no cycle can form."
  (:require [hive-shape.parse.anchor :as anchor]
            [hive-shape.schema.zip :as zip-schema]))

(def SourceString
  "Clojure source text, or nil. Every projection over source here is total on nil
   and on blank input — it answers an empty/nil result rather than throwing."
  [:maybe :string])

(def NamespaceName
  "A declared namespace name. Non-empty: a source with no readable ns name yields
   nil, never the empty string."
  [:string {:min 1}])

(def Arity
  "One arity of a form's signature: argument names as written, plus the line the
   argument vector starts on."
  [:map [:args [:vector :string]] [:line :int]])

(def OutlineForm
  "One entry of file-outline's :forms. All fifteen base keys are always present.
   :schema rides along only on a form a LOCAL function-schema satellite resolves
   to; :address-style only on a form a registered macro semantics projected."
  [:map
   [:type          :keyword]
   [:name          [:maybe :string]]
   [:line          :int]
   [:col           :int]
   [:end-line      :int]
   [:body-str      :string]
   [:docstring     [:maybe :string]]
   [:private?      :boolean]
   [:dispatch      [:maybe :string]]
   [:arities       [:vector Arity]]
   [:nesting-depth :int]
   [:let-bindings  :int]
   [:cond-branches :int]
   [:interop-calls :int]
   [:total-nodes   :int]
   [:schema        {:optional true} [:vector :map]]
   [:address-style {:optional true} [:maybe :keyword]]])

(def MemberForm
  "A member projection — a defprotocol method, or a member contributed by
   registered macro semantics. Carries the established compatibility key set, NOT
   the outline's complexity keys; :member? is always literally true."
  [:map
   [:type     :keyword]
   [:name     :string]
   [:parent   [:maybe :string]]
   [:member?  [:= true]]
   [:line     :int]
   [:col      :int]
   [:end-line :int]
   [:body-str :string]])

(def ParsedForm
  "A form that carries a semantic address. Only the keys all variants share are
   pinned; :name is a string because a form with no readable name exposes no
   Anchor and never reaches this projection."
  [:map
   [:type     :keyword]
   [:name     :string]
   [:line     :int]
   [:end-line :int]
   [:body-str :string]])

(def Anchor
  "A canonical semantic address: a FormRef plus an optional discriminator.
   Structural rather than anchor/anchor? — the record validates as this map, and
   not requiring record identity keeps the schema generatable."
  [:map
   [:form-ref      anchor/FormRefMalli]
   [:discriminator [:maybe :string]]])

(def AnchorSet
  "A SET of canonical Anchors — empty when the form or source names nothing."
  [:set Anchor])

(def Address
  "A requested semantic address: string-like syntax (name, ns/name, type:name,
   ns/type:name, name::discriminator, ns/Protocol::member) or an Anchor. nil
   resolves to nothing."
  [:maybe [:or :string :symbol Anchor]])

(def AddressableForm
  "One parsed form paired with every canonical Anchor it answers to. The anchor
   set is NEVER empty — a form with no Anchor is dropped from the projection."
  [:map
   [:form    ParsedForm]
   [:anchors [:set {:min 1} Anchor]]])

(def AddressableFormsResult
  "The addressable projection of a source, or nil when the source is nil/blank."
  [:maybe [:vector AddressableForm]])

(def AddressableHandles
  "The [form-type name] handles a source exposes, as a SET. :other entries and
   entries with a nil :name are dropped, so every name is a string. Empty set for
   nil, blank or unparseable source."
  [:set [:tuple :keyword :string]])

(def ExtractionMember
  "An extracted protocol/registered member: the established extraction map plus
   :parent and :member?, and never :dispatch."
  [:map
   [:form-str   :string]
   [:start-line :int]
   [:end-line   :int]
   [:type       :keyword]
   [:name       [:maybe :string]]
   [:parent     [:maybe :string]]
   [:member?    [:= true]]])

(def ExtractionTopLevel
  "An extracted top-level form: the established extraction map plus :dispatch, and
   never :parent/:member?."
  [:map
   [:form-str   :string]
   [:start-line :int]
   [:end-line   :int]
   [:type       :keyword]
   [:name       [:maybe :string]]
   [:dispatch   [:maybe :string]]])

(def Extraction
  "The result of a by-address extraction. The two variants are distinguished by
   which extra key they carry, so a caller must branch rather than read both."
  [:or ExtractionMember ExtractionTopLevel])

(def LineExtraction
  "A form extracted by line number. Carries neither :dispatch nor
   :parent/:member? — it is the outline entry's span and identity only."
  [:map
   [:form-str   :string]
   [:start-line :int]
   [:end-line   :int]
   [:type       :keyword]
   [:name       [:maybe :string]]])

(def RegexPattern
  "A compiled java.util.regex.Pattern."
  [:fn {:error/message "should be a compiled regex Pattern"
        :gen/elements  [#"helper" #"^handle" #"-impl$"]}
   (fn [x] (instance? java.util.regex.Pattern x))])

(def PredMap
  "Structural filter criteria for find-forms-matching. Every key optional and
   every key admits nil, meaning do not filter on this. :type accepts one keyword
   or a set of them; :name-pattern accepts a regex or a string compiled with
   re-pattern. Open: unknown keys are ignored.

   The :name-pattern string branch carries :gen/elements on purpose — a raw
   generated string reaches re-pattern, and a payload like an open bracket throws
   PatternSyntaxException."
  [:map
   [:type             {:optional true} [:maybe [:or :keyword [:set :keyword]]]]
   [:min-arity        {:optional true} [:maybe :int]]
   [:max-arity        {:optional true} [:maybe :int]]
   [:multi-arity?     {:optional true} [:maybe :boolean]]
   [:min-nesting      {:optional true} [:maybe :int]]
   [:min-let-bindings {:optional true} [:maybe :int]]
   [:has-docstring?   {:optional true} [:maybe :boolean]]
   [:private?         {:optional true} [:maybe :boolean]]
   [:name-pattern     {:optional true}
    [:maybe [:or [:string {:gen/elements ["helper" "^handle" "-impl$"]}]
             RegexPattern]]]])

(def NsRequire
  "One parsed libspec of an ns declaration. :as and :refer are always PRESENT and
   nil when the libspec declares none."
  [:map
   [:ns    :string]
   [:as    [:maybe :string]]
   [:refer [:maybe [:vector :string]]]])

(def NsDeclaration
  "A parsed ns declaration. All four keys always present; :requires and :imports
   are vectors, empty when the form declares none. An import is the source text as
   written, so a grouped import stays one entry."
  [:map
   [:ns-name  [:maybe :string]]
   [:requires [:vector NsRequire]]
   [:imports  [:vector :string]]
   [:meta     [:maybe :map]]])

(def AliasMap
  "Alias-or-full-ns string to ns string for a file's requires. Every required ns
   maps to itself and each :as alias maps to its target. Empty map when the file
   has no ns form or none of it parses."
  [:map-of :string :string])

(def SourceSpan
  "The source region one descriptor covers."
  [:map
   [:line     :int]
   [:end-line :int]
   [:col      :int]])

(def ProtocolMemberDescriptor
  "The semantic descriptor of one defprotocol member — identity, signature,
   membership and source, kept separate from the compatibility MemberForm
   projection. Structural: a parse.form.MemberDescriptor record validates."
  [:map
   [:identity   [:map [:type          :keyword]
                 [:name          :string]
                 [:dispatch      [:maybe :string]]
                 [:address-style [:maybe :keyword]]]]
   [:signature  [:map [:arities   [:vector Arity]]
                 [:docstring [:maybe :string]]
                 [:private?  :boolean]]]
   [:membership [:map [:parent [:maybe :string]]]]
   [:source     [:map [:span     SourceSpan]
                 [:body-str :string]]]])

(def ImplementationSymbols
  "Protocol/interface symbols a defrecord, deftype or reify names, in source order
   and exactly as written. Empty vector for blank, unrelated or unparseable input."
  [:vector :string])

(def Zloc
  "A rewrite-clj zipper location. Defined once in hive-shape.schema.zip."
  zip-schema/Zloc)

(def MacroHeadResolver
  "A value satisfying parse.semantics/MacroHeadResolver. A record, not a function
   — it is never ifn?. The protocol is resolved THROUGH THE VAR at validation
   time so this namespace never requires parse.semantics; falls back to some?
   while that namespace is mid-load."
  [:fn {:error/message "should satisfy hive-shape.parse.semantics/MacroHeadResolver"}
   (fn [x]
     (boolean
      (if-some [p (some-> (resolve 'hive-shape.parse.semantics/MacroHeadResolver) deref)]
        (satisfies? p x)
        (some? x))))])

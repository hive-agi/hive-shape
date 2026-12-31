(ns hive-shape.schema.parse-address
  "Malli value-objects for `hive-shape.parse.address` — semantic Anchors,
   structural SyntaxAddresses, and the address-targeted editors.

   Requires nothing from hive-shape.parse.address: the implementation requires
   THIS, so the dependency runs one way only.")

(def Anchor
  "One semantic spelling of a form: a parse.anchor/Anchor record — a FormRef ADT
   value plus an optional discriminator suffix. Both keys always present;
   :discriminator is nil for undispatched forms."
  [:map
   [:form-ref      :map]
   [:discriminator [:maybe :string]]])

(def SyntaxAddress
  "Source-local, fingerprint-guarded coordinates of one CST node. :path is the
   zero-based child-index path from the top level, :fingerprint a sha256 prefix of
   the node's own text, :tag the rewrite-clj node tag (:invalid on the degraded
   node). Positions are 1-based; :end-col is END-EXCLUSIVE. :source-id is the
   opaque caller identity, nil under the source-id-less arity."
  [:map
   [:source-id   :any]
   [:path        [:vector :int]]
   [:line        :int]
   [:col         :int]
   [:end-line    :int]
   [:end-col     :int]
   [:tag         :keyword]
   [:fingerprint :string]])

(def FormKind
  "ADT ENVELOPE of a parse.address/FormKind value. The closed variant set has
   exactly one definition — the defadt, projected as
   parse.address/FormKindMalli. This namespace cannot reference it without a
   cycle, so this schema asserts only that a value IS a FormKind and never
   restates the variants. For the full closed check, reference FormKindMalli from
   inside address.clj where it is in scope."
  [:map
   [:adt/type    [:= :FormKind]]
   [:adt/variant :keyword]])

(def FormAddress
  "Every address one CST node answers to. :anchors is a SET, empty for anonymous,
   nested and unknown-macro syntax; :syntax is always present."
  [:map
   [:anchors [:set Anchor]]
   [:syntax  SyntaxAddress]])

(def AddressedForm
  "One addressed CST node. :body-str is the node's verbatim source text."
  [:map
   [:address  FormAddress]
   [:kind     FormKind]
   [:body-str :string]])

(def AddressableSyntax
  "Every non-whitespace CST node of one source, in source order: a VECTOR. [] for
   nil or blank source; exactly one :form-kind/invalid node for non-blank
   malformed source. This enumeration never throws."
  [:vector AddressedForm])

(def SourceId
  "Opaque source/file identity stamped onto every SyntaxAddress. Never interpreted
   or parsed; nil under the source-id-less arity."
  :any)

(def SourceText
  "Clojure source to address. nil and blank are legal and answer the empty
   enumeration; malformed source answers the degraded :invalid node."
  [:maybe :string])

(def AddressRequest
  "What a caller may hand the resolvers: a FormAddress, a SyntaxAddress, an
   Anchor, or a string/symbol spelling — @path~fingerprint structurally, or
   [ns/]name[::discriminator] semantically. Unresolvable and nil input answer nil
   rather than throwing."
  [:maybe [:or :string :symbol Anchor SyntaxAddress FormAddress]])

(def SyntaxAddressArg
  "Permissive input to structural-id: a SyntaxAddress renders an id, any other map
   or nil answers nil."
  [:maybe :map])

(def FormAddressArg
  "Permissive input to the spelling renderers: they destructure :anchors and
   :syntax only, and degrade to nil for a map carrying neither."
  [:maybe :map])

(def AddressStrings
  "All user-facing spellings of one FormAddress: the structural id first, then the
   deduped, sorted, non-blank semantic Anchor spellings. NEVER empty — the
   structural slot is always occupied, and holds nil only when the argument
   carries no SyntaxAddress."
  [:and [:vector [:maybe :string]] [:fn seq]])

(def Position
  "A 1-based line/col cursor."
  [:map [:line :int] [:col :int]])

(def SpliceOk
  "An applied address-targeted splice, computed WITHOUT filesystem IO. :source is
   the whole candidate source; :deleted-text and :body-str are both the replaced
   node's old text."
  [:map
   [:ok           [:= true]]
   [:source       :string]
   [:deleted-text :string]
   [:line-range   [:map [:start Position] [:end Position]]]
   [:address      FormAddress]
   [:kind         FormKind]
   [:body-str     :string]])

(def SpliceErr
  "A refused splice. :reason is an OPEN keyword vocabulary — :address-not-found
   here, :invalid-source / :invalid-replacement / :invalid-range from
   edit.raw-splice. :requested appears only on the address-not-found refusal."
  [:map
   [:error      :string]
   [:reason     :keyword]
   [:requested  {:optional true} :any]
   [:address    {:optional true} FormAddress]
   [:kind       {:optional true} FormKind]
   [:body-str   {:optional true} :any]
   [:line-range {:optional true} :any]
   [:byte-range {:optional true} :any]])

(def SpliceResult
  "Either an applied splice or a refusal — these editors never throw and never
   touch the filesystem."
  [:or SpliceOk SpliceErr])

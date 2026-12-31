(ns hive-shape.schema.parse-form
  "Malli value-objects for `hive-shape.parse.form` — the semantic values a parsed
   Clojure form composes into, and the flat outline maps they project to at the
   boundary.

   Requires parse.anchor, which reaches only clojure.string / hive-dsl.adt /
   malli.core, so form -> schema.parse-form -> anchor is acyclic."
  (:require [hive-shape.parse.anchor :as anchor]))

(def FormType
  "Semantic kind a parsed form declares: :defn, :defmethod, :ns, :comment, :other,
   :defprotocol-method, or any keyword a registered macro semantics contributes.
   OPEN set — the semantics registry mints new members, so never an :enum."
  :keyword)

(def AddressStyle
  "How a form's preferred semantic address reads. :typed and :qualified are the
   established values; the semantics registry may contribute others. OPEN set."
  :keyword)

(def Arity
  "One argument list of a callable form. :args is the RAW SOURCE spelling of each
   parameter — \"&\", \"{:keys [a b]}\" and \"[c d]\" all appear verbatim. :line is
   absent in hand-built signatures."
  [:map
   [:args [:vector :string]]
   [:line {:optional true} :int]])

(def NamedIdentity
  "The identity fields identity-anchor reads. Both keys optional and nilable — the
   projection is total and answers nil for an unnamed identity."
  [:map
   [:name     {:optional true} [:maybe :string]]
   [:dispatch {:optional true} [:maybe :string]]])

(def Anchor
  "Source-local canonical anchor: a FormRef plus the CANONICALISED discriminator
   (\"::premium\" and :premium both canonicalise to \"premium\"), nil when the
   identity carries no dispatch."
  [:map
   [:form-ref      anchor/FormRefMalli]
   [:discriminator [:maybe :string]]])

(def FormIdentity
  "What a form declares: semantic type, declared name (nil for anonymous forms),
   the RAW SOURCE spelling of a dispatch value, and the preferred address style
   (nil when the plain name addresses it). All four keys always present."
  [:map
   [:type          FormType]
   [:name          [:maybe :string]]
   [:dispatch      [:maybe :string]]
   [:address-style [:maybe AddressStyle]]])

(def FormSignature
  "A form's callable/documentation surface. :arities is ALWAYS a vector — [] for a
   non-callable form, never nil. :private? is ALWAYS a boolean; the constructor
   coerces with `boolean`."
  [:map
   [:arities   [:vector Arity]]
   [:docstring [:maybe :string]]
   [:private?  :boolean]])

(def SourceSpan
  "A form's source extent: 1-based start line, end line and column, from a
   position-tracking zipper."
  [:map
   [:line     :int]
   [:end-line :int]
   [:col      :int]])

(def FormSource
  "A source span paired with the exact source text of the form."
  [:map
   [:span     SourceSpan]
   [:body-str :string]])

(def FormComplexity
  "Structural complexity counts for one form. Same shape in both roles: the raw
   metric map form-complexity promotes, and the semantic value it returns."
  [:map
   [:nesting-depth :int]
   [:let-bindings  :int]
   [:cond-branches :int]
   [:total-nodes   :int]
   [:interop-calls :int]])

(def FormMembership
  "The containing declaration of a nested member form; nil when the container
   declares no name."
  [:map [:parent [:maybe :string]]])

(def FormDescriptor
  "The composed product for one parsed top-level form."
  [:map
   [:identity   FormIdentity]
   [:signature  FormSignature]
   [:source     FormSource]
   [:complexity FormComplexity]])

(def MemberDescriptor
  "The composed product for one nested member form. Carries containment where
   FormDescriptor carries complexity; the signature is always present — the
   3-arity constructor supplies an empty one."
  [:map
   [:identity   FormIdentity]
   [:signature  FormSignature]
   [:membership FormMembership]
   [:source     FormSource]])

(def IdentityOutline
  "Identity fields at the outline boundary. :address-style appears ONLY when the
   identity declares one."
  [:map
   [:type          FormType]
   [:name          [:maybe :string]]
   [:address-style {:optional true} AddressStyle]])

(def SourceOutline
  "Source fields at the outline boundary: the span flattened alongside the body."
  [:map
   [:line     :int]
   [:end-line :int]
   [:col      :int]
   [:body-str :string]])

(def FormOutline
  "The flat boundary projection of a FormDescriptor. :dispatch is always assoc'd
   here even when nil; :address-style only when declared."
  [:map
   [:type          FormType]
   [:name          [:maybe :string]]
   [:address-style {:optional true} AddressStyle]
   [:dispatch      [:maybe :string]]
   [:arities       [:vector Arity]]
   [:docstring     [:maybe :string]]
   [:private?      :boolean]
   [:line          :int]
   [:end-line      :int]
   [:col           :int]
   [:body-str      :string]
   [:nesting-depth :int]
   [:let-bindings  :int]
   [:cond-branches :int]
   [:total-nodes   :int]
   [:interop-calls :int]])

(def MemberOutline
  "The flat boundary projection of a MemberDescriptor. Carries NO :dispatch and no
   signature or complexity fields — the member projection deliberately drops the
   signature."
  [:map
   [:type          FormType]
   [:name          [:maybe :string]]
   [:address-style {:optional true} AddressStyle]
   [:parent        [:maybe :string]]
   [:member?       [:= true]]
   [:line          :int]
   [:end-line      :int]
   [:col           :int]
   [:body-str      :string]])

(def OutlineProjection
  "The outline map any semantic form aggregate projects to. OutlineProjectable is
   an OPEN boundary, so only the identity + source core is guaranteed; FormOutline
   and MemberOutline are the two shipped refinements and both satisfy this."
  [:map
   [:type     FormType]
   [:name     [:maybe :string]]
   [:line     :int]
   [:end-line :int]
   [:col      :int]
   [:body-str :string]])

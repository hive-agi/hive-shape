(ns hive-shape.parse.form
  "Semantic value objects for parsed Clojure forms.

   A FormDescriptor is a composed product: identity, signature, source, and
   complexity remain independently meaningful and reusable. Flat outline maps
   are a boundary projection, not the domain model."
  (:require [hive-shape.parse.anchor :as anchor]
            [malli.core]
            [hive-shape.schema.parse-form :as form-schema]))

(defrecord FormIdentity [type name dispatch address-style])
(defrecord FormSignature [arities docstring private?])
(defrecord SourceSpan [line end-line col])
(defrecord FormSource [span body-str])
(defrecord FormComplexity
  [nesting-depth let-bindings cond-branches total-nodes interop-calls])
(defrecord FormDescriptor [identity signature source complexity])

(defrecord FormMembership [parent])

(defrecord MemberDescriptor [identity signature membership source])

(defn form-identity
  "Describe what a form declares and how its preferred semantic address reads."
  ([type]
   (form-identity type nil nil nil))
  ([type name]
   (form-identity type name nil nil))
  ([type name dispatch]
   (form-identity type name dispatch nil))
  ([type name dispatch address-style]
   (->FormIdentity type name dispatch address-style)))

(defn identity-anchor
  "Project a named identity to its source-local canonical Anchor."
  [identity]
  (some-> (:name identity)
          anchor/parse-anchor
          (anchor/with-discriminator (:dispatch identity))))

(defn form-signature
  "Describe a form's callable/documentation surface."
  ([]
   (form-signature [] nil false))
  ([arities docstring private?]
   (->FormSignature (vec (or arities []))
                    docstring
                    (boolean private?))))

(defn source-span
  "Describe a form's source extent."
  [line end-line col]
  (->SourceSpan line end-line col))

(defn form-source
  "Pair a source span with the exact source text."
  [span body-str]
  (->FormSource span body-str))

(defn form-complexity
  "Promote complexity metric fields to a semantic value."
  [{:keys [nesting-depth let-bindings cond-branches total-nodes interop-calls]}]
  (->FormComplexity nesting-depth
                    let-bindings
                    cond-branches
                    total-nodes
                    interop-calls))

(def atomic-complexity
  "Complexity of one non-collection top-level syntax node."
  (->FormComplexity 0 0 0 1 0))

(defn descriptor
  "Compose the independent facts known about one parsed form."
  [identity signature source complexity]
  (->FormDescriptor identity signature source complexity))

(defn form-membership
  "Describe the containing declaration of a nested member form."
  [parent]
  (->FormMembership parent))

(defn member-descriptor
  "Compose the identity, signature, membership, and source of a nested member
   form. The three-argument arity preserves callers that have no member
   signature to promote."
  ([identity membership source]
   (member-descriptor identity (form-signature) membership source))
  ([identity signature membership source]
   (->MemberDescriptor identity signature membership source)))

(defn member-descriptor?
  "True when x is a semantic nested-member descriptor."
  [x]
  (instance? MemberDescriptor x))

(defn descriptor?
  "True when x is a semantic parsed-form descriptor."
  [x]
  (instance? FormDescriptor x))

(defn identity->outline
  "Project identity fields to the public outline representation."
  [identity]
  (cond-> (select-keys identity [:type :name])
    (:address-style identity)
    (assoc :address-style (:address-style identity))))

(defn membership->outline
  "Project containment as the established parent/member marker pair."
  [{:keys [parent]}]
  {:parent parent
   :member? true})

(defn signature->outline
  "Project signature fields to the established outline representation."
  [signature]
  (select-keys signature [:arities :docstring :private?]))

(defn source->outline
  "Project source fields to the established outline representation."
  [{:keys [span body-str]}]
  (assoc (select-keys span [:line :end-line :col])
         :body-str body-str))

(defn complexity->outline
  "Project complexity fields to the established outline representation."
  [complexity]
  (select-keys complexity
               [:nesting-depth
                :let-bindings
                :cond-branches
                :total-nodes
                :interop-calls]))

(defprotocol OutlineProjectable
  "Open projection boundary for semantic form aggregates."
  (project-outline [descriptor]
    "Project a semantic form aggregate to its public outline map."))

(defn descriptor->outline
  "Project any semantic form descriptor through the open outline protocol."
  [descriptor]
  (project-outline descriptor))

(extend-protocol OutlineProjectable
  FormDescriptor
  (project-outline [{:keys [identity signature source complexity]}]
    (merge (assoc (identity->outline identity)
                  :dispatch (:dispatch identity))
           (signature->outline signature)
           (source->outline source)
           (complexity->outline complexity)))

  MemberDescriptor
  (project-outline [{:keys [identity membership source]}]
    (merge (identity->outline identity)
           (membership->outline membership)
           (source->outline source))))

(malli.core/=> descriptor? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> member-descriptor? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> membership->outline [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :map] :map])

(malli.core/=> form-identity
               [:function
                [:=> [:cat form-schema/FormType] form-schema/FormIdentity]
                [:=> [:cat form-schema/FormType [:maybe :string]] form-schema/FormIdentity]
                [:=> [:cat form-schema/FormType [:maybe :string] [:maybe :string]] form-schema/FormIdentity]
                [:=> [:cat form-schema/FormType [:maybe :string] [:maybe :string] [:maybe form-schema/AddressStyle]] form-schema/FormIdentity]])

(malli.core/=> form-signature
               [:function
                [:=> [:cat] form-schema/FormSignature]
                [:=> [:cat [:maybe [:sequential form-schema/Arity]] [:maybe :string] :any] form-schema/FormSignature]])

(malli.core/=> identity-anchor
               [:=> [:cat [:maybe form-schema/NamedIdentity]] [:maybe form-schema/Anchor]])

(malli.core/=> source-span
               [:=> [:cat :int :int :int] form-schema/SourceSpan])

(malli.core/=> form-source
               [:=> [:cat form-schema/SourceSpan :string] form-schema/FormSource])

(malli.core/=> form-complexity
               [:=> [:cat [:maybe form-schema/FormComplexity]] form-schema/FormComplexity])

(malli.core/=> descriptor
               [:=> [:cat form-schema/FormIdentity form-schema/FormSignature form-schema/FormSource form-schema/FormComplexity] form-schema/FormDescriptor])

(malli.core/=> form-membership
               [:=> [:cat [:maybe :string]] form-schema/FormMembership])

(malli.core/=> member-descriptor
               [:function
                [:=> [:cat form-schema/FormIdentity form-schema/FormMembership form-schema/FormSource] form-schema/MemberDescriptor]
                [:=> [:cat form-schema/FormIdentity form-schema/FormSignature form-schema/FormMembership form-schema/FormSource] form-schema/MemberDescriptor]])

(malli.core/=> identity->outline
               [:=> [:cat form-schema/FormIdentity] form-schema/IdentityOutline])

(malli.core/=> signature->outline
               [:=> [:cat form-schema/FormSignature] form-schema/FormSignature])

(malli.core/=> source->outline
               [:=> [:cat form-schema/FormSource] form-schema/SourceOutline])

(malli.core/=> complexity->outline
               [:=> [:cat form-schema/FormComplexity] form-schema/FormComplexity])

(malli.core/=> descriptor->outline
               [:=> [:cat :map] form-schema/OutlineProjection])

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape.parse.anchor
  "Semantic value objects for addressing Clojure forms.

   A FormRef models qualified versus short names. An Anchor composes that
   reference with an optional discriminator used by forms with nested or
   repeated identities, such as defmethod implementations and defprotocol
   members. Parsing is the boundary from string syntax into these values."
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [defadt adt-case]]
            [malli.core]
            [hive-shape.schema.parse-anchor :as anchor-schema]))

;; =============================================================================
;; ADT
;; =============================================================================

(defadt FormRef
  "Closed form-name reference.

   Qualified and short references resolve differently, so they remain explicit
   variants. Orthogonal address dimensions belong on Anchor, not in either
   variant."
  [:form-ref/qualified {:namespace string? :name string?}]
  [:form-ref/short     {:name string?}])

;; =============================================================================
;; Constructors
;; =============================================================================

(defn- required-text
  [field x]
  (let [s (str x)]
    (when (str/blank? s)
      (throw (ex-info (str (name field) " must be non-blank")
                      {:type :anchor/invalid-field
                       :field field
                       :value x})))
    s))

(defn- nonblank-text
  [x]
  (let [s (str x)]
    (when-not (str/blank? s)
      s)))

(defn qualified-form-ref
  "Construct a qualified FormRef and enforce its value-object invariants."
  [namespace form-name]
  (form-ref :form-ref/qualified
            {:namespace (required-text :namespace namespace)
             :name      (required-text :name form-name)}))

(defn short-form-ref
  "Construct an unqualified FormRef and enforce its name invariant."
  [form-name]
  (form-ref :form-ref/short
            {:name (required-text :name form-name)}))

(defn form-ref->name
  "Project a FormRef to its local form name."
  [ref]
  (adt-case FormRef ref
    :form-ref/qualified (:name ref)
    :form-ref/short     (:name ref)))

(defn form-ref->namespace
  "Project a FormRef to its namespace when qualified, else nil."
  [ref]
  (adt-case FormRef ref
    :form-ref/qualified (:namespace ref)
    :form-ref/short     nil))

(defn form-ref->qn
  "Project a qualified FormRef to namespace/name, else nil."
  [ref]
  (when-let [namespace (form-ref->namespace ref)]
    (str namespace "/" (form-ref->name ref))))

(defrecord Anchor [form-ref discriminator])

(defn anchor?
  "True when x is an Anchor value object."
  [x]
  (instance? Anchor x))

(defn canonical-discriminator
  "Canonical identity for an address discriminator.

   String and keyword spellings intentionally converge: :premium, ::premium,
   and a stored string literal all address the same semantic discriminator."
  [x]
  (some-> x
          nonblank-text
          str/trim
          (str/replace #"^\"|\"$" "")
          (str/replace #"^:+" "")
          nonblank-text))

(defn anchor
  "Compose a FormRef with an optional discriminator."
  ([ref]
   (anchor ref nil))
  ([ref discriminator]
   (when-not (form-ref? ref)
     (throw (ex-info "Anchor requires a FormRef"
                     {:type :anchor/invalid-form-ref
                      :value ref})))
   (->Anchor ref (canonical-discriminator discriminator))))

(defn qn-anchor
  "Build a qualified Anchor. Optional third argument adds a discriminator."
  ([namespace form-name]
   (qn-anchor namespace form-name nil))
  ([namespace form-name discriminator]
   (anchor (qualified-form-ref namespace form-name) discriminator)))

(defn short-anchor
  "Build an unqualified Anchor. Optional second argument adds a discriminator."
  ([form-name]
   (short-anchor form-name nil))
  ([form-name discriminator]
   (anchor (short-form-ref form-name) discriminator)))

(defn- split-once
  [s token]
  (if-let [idx (str/index-of s token)]
    [(subs s 0 idx) (subs s (+ idx (count token)))]
    [s nil]))

(defn anchor-parts
  "Lexically split string-like address syntax without enforcing FormRef invariants.

   This is the Collect layer shared by semantic Anchor promotion and legacy tuple
   projections. Empty namespace/name segments remain visible to boundary
   adapters; parse-anchor rejects them during promotion."
  [x]
  (when-let [s (nonblank-text x)]
    (let [[base discriminator] (split-once s "::")
          slash                (str/last-index-of base "/")]
      {:text          s
       :base          base
       :qualified?    (some? slash)
       :namespace     (when slash (subs base 0 slash))
       :name          (if slash (subs base (inc slash)) base)
       :discriminator (nonblank-text discriminator)})))

(defn- parts->form-ref
  [{:keys [qualified? namespace name]}]
  (if qualified?
    (let [namespace (nonblank-text namespace)
          form-name (nonblank-text name)]
      (when (and namespace form-name)
        (qualified-form-ref namespace form-name)))
    (some-> name nonblank-text short-form-ref)))

(defn parse-form-ref
  "Promote a name string into a valid FormRef, or nil when malformed."
  [base]
  (some-> base
          anchor-parts
          parts->form-ref))

(defn- parts->anchor
  [{:keys [discriminator] :as parts}]
  (when-let [ref (parts->form-ref parts)]
    (anchor ref discriminator)))

(defn parse-anchor
  "Promote string-like address syntax into an Anchor value object.

   Grammar:
     [namespace/]name[::discriminator]

   Lexical collection is delegated to anchor-parts; this function only promotes
   valid FormRef parts. nil, blank input, and malformed qualified names return
   nil. Existing Anchor values pass through unchanged."
  [x]
  (cond
    (nil? x)    nil
    (anchor? x) x
    :else
    (some-> x
            anchor-parts
            parts->anchor)))

;; =============================================================================
;; Projections (pure)
;; =============================================================================

(defn anchor->form-ref
  "Project Anchor to its FormRef."
  [a]
  (:form-ref a))

(defn anchor->variant
  "Compatibility projection for the former Anchor ADT variants."
  [a]
  (adt-case FormRef (anchor->form-ref a)
    :form-ref/qualified :anchor/qn
    :form-ref/short     :anchor/short))

(defn anchor->short-name
  "Project Anchor to its local form name."
  [a]
  (some-> a anchor->form-ref form-ref->name))

(defn anchor->qn
  "Project Anchor to namespace/name when qualified, else nil."
  [a]
  (some-> a anchor->form-ref form-ref->qn))

(defn anchor->ns
  "Project Anchor to its namespace when qualified, else nil."
  [a]
  (some-> a anchor->form-ref form-ref->namespace))

(defn anchor->discriminator
  "Project Anchor to its optional syntax-neutral discriminator."
  [a]
  (:discriminator a))

(defn with-discriminator
  "Return Anchor with discriminator replaced and canonicalised."
  [a discriminator]
  (when a
    (anchor (anchor->form-ref a) discriminator)))

(defn unqualified-anchor
  "Project Anchor to the same local name and discriminator without namespace."
  [a]
  (when a
    (short-anchor (anchor->short-name a)
                  (anchor->discriminator a))))

(defn anchor->dispatch
  "Compatibility name for anchor->discriminator."
  [a]
  (anchor->discriminator a))

;; =============================================================================
;; Convenience
;; =============================================================================

(defn anchor->string
  "Render Anchor in canonical address syntax."
  [a]
  (when a
    (str (or (anchor->qn a) (anchor->short-name a))
         (when-let [discriminator (anchor->discriminator a)]
           (str "::" discriminator)))))

(defn ->short-name
  "Convenience: accept string OR Anchor, project to short-name. Pure.

   Useful for legacy entry points that historically took a raw string and
   need to keep accepting both shapes during the migration."
  [x]
  (some-> (parse-anchor x) anchor->short-name))

(malli.core/=> anchor-parts [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] [:or :map :nil]])

(malli.core/=> anchor? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(malli.core/=> split-once [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any :any] [:vector :any]])

(malli.core/=> qualified-form-ref
               [:=> [:cat anchor-schema/NameText anchor-schema/NameText] anchor-schema/QualifiedFormRef])

(malli.core/=> short-form-ref
               [:=> [:cat anchor-schema/NameText] anchor-schema/ShortFormRef])

(malli.core/=> form-ref->name
               [:=> [:cat anchor-schema/FormRef] anchor-schema/NonBlankString])

(malli.core/=> form-ref->namespace
               [:=> [:cat anchor-schema/FormRef] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> form-ref->qn
               [:=> [:cat anchor-schema/FormRef] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> parse-form-ref
               [:=> [:cat anchor-schema/NameLike] [:maybe anchor-schema/FormRef]])

(malli.core/=> anchor
               [:function
                [:=> [:cat anchor-schema/FormRef] anchor-schema/Anchor]
                [:=> [:cat anchor-schema/FormRef :any] anchor-schema/Anchor]])

(malli.core/=> qn-anchor
               [:function
                [:=> [:cat anchor-schema/NameText anchor-schema/NameText] anchor-schema/QualifiedAnchor]
                [:=> [:cat anchor-schema/NameText anchor-schema/NameText :any] anchor-schema/QualifiedAnchor]])

(malli.core/=> short-anchor
               [:function
                [:=> [:cat anchor-schema/NameText] anchor-schema/ShortAnchor]
                [:=> [:cat anchor-schema/NameText :any] anchor-schema/ShortAnchor]])

(malli.core/=> parse-anchor
               [:=> [:cat anchor-schema/AddressLike] [:maybe anchor-schema/Anchor]])

(malli.core/=> anchor->string
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> anchor->qn
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> anchor->ns
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> anchor->short-name
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> anchor->discriminator
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> anchor->dispatch
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/NonBlankString]])

(malli.core/=> anchor->form-ref
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/FormRef]])

(malli.core/=> anchor->variant
               [:=> [:cat anchor-schema/Anchor] [:enum :anchor/qn :anchor/short]])

(malli.core/=> unqualified-anchor
               [:=> [:cat [:maybe anchor-schema/Anchor]] [:maybe anchor-schema/ShortAnchor]])

(malli.core/=> with-discriminator
               [:=> [:cat [:maybe anchor-schema/Anchor] :any] [:maybe anchor-schema/Anchor]])

(malli.core/=> ->short-name
               [:=> [:cat anchor-schema/AddressLike] [:maybe anchor-schema/NonBlankString]])

;; Canonical identity of an address discriminator: a keyword, symbol or string
;; all collapse to their name, and nil stays nil.
(malli.core/=> canonical-discriminator [:=> [:cat :any] [:maybe :string]])

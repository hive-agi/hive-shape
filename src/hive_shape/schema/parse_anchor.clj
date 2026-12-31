(ns hive-shape.schema.parse-anchor
  "Malli value-objects for `hive-shape.parse.anchor` — the closed FormRef ADT and
   the Anchor address value built on it.

   Requires NOTHING from hive-shape.parse.anchor: the implementation requires
   this. Anchor is therefore defined STRUCTURALLY rather than via anchor? or
   (instance? Anchor). A real record validates (records are maps in malli); so
   does a hand-rolled plain map with the same keys. That is deliberate — a
   record? conjunct cannot be generated from, and every projection here is
   keyword lookup plus adt-case, so a generated plain map works end to end."
  (:require [clojure.string :as str]))

(def NonBlankString
  "A string with at least one non-whitespace character. Every name, namespace, qn
   and discriminator this namespace emits satisfies it."
  [:and {:gen/elements ["foo" "my.ns" "calc" "defn:foo" "cmd/create"]}
   :string
   [:fn {:error/message "must be a non-blank string"}
    (fn [s] (not (str/blank? s)))]])

(def NameText
  "Constructor input for a form name or namespace: any value whose `str`
   projection is non-blank. nil, \"\" and whitespace-only are rejected — the
   constructors throw ExceptionInfo {:type :anchor/invalid-field} on exactly
   those, and malli's own failure is also an ExceptionInfo, so the committed
   (thrown? ExceptionInfo …) assertions still hold under instrumentation."
  [:and {:gen/elements ["foo" "my.ns" "handle-method" "->Record"]}
   :some
   [:fn {:error/message "must stringify to non-blank text"}
    (fn [x] (not (str/blank? (str x))))]])

(def NameLike
  "String-like spelling of a form name: string, symbol or keyword. nil admitted —
   promotion returns nil rather than throwing."
  [:maybe [:or :string :symbol :keyword]])

(def QualifiedFormRef
  "The :form-ref/qualified variant of the closed FormRef ADT."
  [:map
   [:adt/type    [:= :FormRef]]
   [:adt/variant [:= :form-ref/qualified]]
   [:namespace   NonBlankString]
   [:name        NonBlankString]])

(def ShortFormRef
  "The :form-ref/short variant: a non-blank name and no namespace."
  [:map
   [:adt/type    [:= :FormRef]]
   [:adt/variant [:= :form-ref/short]]
   [:name        NonBlankString]])

(def FormRef
  "Closed form-name reference, dispatched on :adt/variant. Exactly two variants.
   The closure is correct rather than premature: FormRef is a defadt, and if a
   third variant were added, adt-case throws before the schema would need
   loosening."
  [:multi {:dispatch :adt/variant}
   [:form-ref/qualified QualifiedFormRef]
   [:form-ref/short     ShortFormRef]])

(def Anchor
  "Address value object: a FormRef plus an optional canonicalised discriminator.
   Both keys always present; :discriminator is nil or non-blank, never \"\".

   :discriminator is deliberately NOT an enum — it is open, caller-supplied text."
  [:map
   [:form-ref      FormRef]
   [:discriminator [:maybe NonBlankString]]])

(def QualifiedAnchor
  "Anchor whose FormRef is the qualified variant. anchor->qn and anchor->ns are
   non-nil on it."
  [:map
   [:form-ref      QualifiedFormRef]
   [:discriminator [:maybe NonBlankString]]])

(def ShortAnchor
  "Anchor whose FormRef is the short variant. anchor->qn and anchor->ns are nil
   on it."
  [:map
   [:form-ref      ShortFormRef]
   [:discriminator [:maybe NonBlankString]]])

(def AddressLike
  "Anything the address parser promotes: [namespace/]name[::discriminator] spelled
   as a string, symbol or keyword, an existing Anchor (passed through), or nil
   (promotes to nil)."
  [:maybe [:or :string :symbol :keyword Anchor]])

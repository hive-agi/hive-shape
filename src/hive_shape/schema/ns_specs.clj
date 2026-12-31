(ns hive-shape.schema.ns-specs
  "Malli value-objects for NS-FORM SPEC editing — the shapes
   `hive-shape.validate` accepts and returns.")

(def SpecKey
  "A load-bearing spec kind an (ns ...) form can declare."
  [:enum :require :alias :refer :import])

(def NsSpecs
  "The specs an (ns ...) form declares, each kind fully expanded: prefix lists
   flattened, :use merged into :require, grouped imports split. Every key is
   present; an absent kind is the empty set."
  [:map
   [:require [:set :symbol]]
   [:alias   [:set :symbol]]
   [:refer   [:set :symbol]]
   [:import  [:set :symbol]]])

(def NsSpecLoss
  "Specs an old ns form declares that a new one does not, keyed by kind with
   sorted values. Never empty: `nil` is the no-loss answer, so an empty map
   would be a third state for the same fact."
  [:and
   [:map-of SpecKey [:vector :symbol]]
   [:fn {:error/message "ns-spec-loss map is never empty — nil means no loss"}
    seq]])

(def NsEditParams
  "Input to an ns-form edit. Every key optional: the fns validate their own
   requirements and answer a refusal as data rather than throwing, so a map
   missing :op or :ns is ACCEPTED input with an :error result.

   :op is :keyword, not an enum — `hive-shape.validate/apply-ns-op` is a
   multimethod, so the op set is open."
  [:map
   [:op     {:optional true} [:maybe :keyword]]
   [:file   {:optional true} [:maybe :string]]
   [:source {:optional true} [:maybe :string]]
   [:ns     {:optional true} [:maybe :string]]
   [:as     {:optional true} [:maybe :string]]
   [:refer  {:optional true} [:maybe [:sequential :string]]]
   [:new-ns {:optional true} [:maybe :string]]
   [:new-as {:optional true} [:maybe :string]]
   [:symbol {:optional true} [:maybe :string]]
   [:class  {:optional true} [:maybe :string]]])

(def NsEditOk
  "A completed ns-form edit. :changed? false is a no-op, not a failure — the
   form already satisfied the requested shape."
  [:map
   [:new-content :string]
   [:changed?    :boolean]
   [:reason      {:optional true} [:maybe :string]]])

(def NsEditErr
  "A refused ns-form edit: unreadable source, no ns form, a missing required
   key, or a rescued throw."
  [:map [:error :string]])

(def NsEditResult
  "Closed two-variant result of an ns-form edit. Discriminated by :error."
  [:or NsEditOk NsEditErr])

(ns hive-shape.schema.emit-ns-spec
  "Malli value-objects for `hive-shape.emit.ns-spec` — zipper-level navigation and
   rendering of (ns ...) clause specs."
  (:require [hive-shape.schema.zip :as zip-schema]))

(def Zloc
  "A rewrite-clj zipper location. Re-exported from hive-shape.schema.zip so this
   namespace's readers find it where they expect; the definition lives there."
  zip-schema/Zloc)

(def ClauseKey
  "The head keyword of an (ns ...) clause — :require, :import, :refer-clojure,
   :gen-class, and whatever else an ns form carries. Open: matched by equality
   against the clause head, never enumerated."
  :keyword)

(def NsName
  "A namespace named for lookup inside an ns form. Coerced with `symbol` before
   matching, so a string or a symbol — never nil, never a keyword."
  [:or :string :symbol])

(def LibspecMap
  "A libspec parsed out of a (:require ...) clause: {:ns :as :refer}. :ns and :as
   are strings; :refer is either the keyword :all (for `:refer :all`) or a VECTOR
   of name strings. All keys optional — a loc that is neither a token nor a vector
   parses to {}."
  [:map
   [:ns    {:optional true} :string]
   [:as    {:optional true} :string]
   [:refer {:optional true} [:or [:= :all] [:vector :string]]]])

(def LibspecSpec
  "A libspec to render back into source: :ns required, :as and :refer optional and
   nilable. :refer is either the keyword :all or a sequence of names. Every part
   is stringified before it is symbolised."
  [:map
   [:ns    [:or :string :symbol]]
   [:as    {:optional true} [:maybe [:or :string :symbol]]]
   [:refer {:optional true} [:maybe [:or [:= :all] [:sequential [:or :string :symbol]]]]]])

(def MergeLibspecResult
  "Result of merging a requested require shape into an existing libspec map.
   Success either returns a replacement :map, or :noop when the existing shape
   already satisfies the request. Refusals return :error plus a machine reason."
  [:or
   [:map [:map LibspecMap] [:reason :string]]
   [:map [:noop :string]]
   [:map [:error :string] [:reason [:enum :alias-conflict :unmergeable-libspec]]]])

(def ImportSpecHit
  "A matched spec inside an (:import ...) clause: the zloc holding it, the class
   symbol, the package symbol, and the shape it was written in. :pkg is nil when a
   bare class name matched a flat token. :hit — the zloc of the matched class token
   inside a grouped spec — is present only when :form is :list or :vector."
  [:map
   [:loc   Zloc]
   [:class :symbol]
   [:pkg   [:maybe :symbol]]
   [:form  [:enum :token :list :vector]]
   [:hit   {:optional true} Zloc]])

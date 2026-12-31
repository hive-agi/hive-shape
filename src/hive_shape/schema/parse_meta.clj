(ns hive-shape.schema.parse-meta
  "Malli value-objects for `hive-shape.parse.meta` — the zipper-level extractors
   that read a form's name, arities, docstring, dispatch value and ns clauses."
  (:require [clojure.string :as str]
            [hive-shape.schema.zip :as zip-schema]))

(def Zloc
  "A rewrite-clj zipper location. Defined once in hive-shape.schema.zip."
  zip-schema/Zloc)

(def MaybeZloc
  "A zipper location or nil. Every extractor here accepts nil and answers its
   empty value (nil or []) rather than throwing."
  [:maybe Zloc])

(def FormType
  "Semantic type of a list form, or nil. :keyword, NOT an enum — the set is open:
   parse.forms/declared-form-type mints one from any head symbol via
   (keyword (name head-symbol))."
  [:maybe :keyword])

(def NonBlankString
  "A string carrying at least one non-whitespace character."
  [:and :string [:fn {:error/message "must be non-blank"} (complement str/blank?)]])

(def Arity
  "One callable arity: the argument vector's children as raw source strings, and
   the 1-based line of the clause that owns them.

   :line is :int, not nilable, because reading it requires a :track-position?
   zipper — on an untracked one rewrite-clj THROWS before any value is returned,
   so the nil case never reaches a caller."
  [:map
   [:args [:vector :string]]
   [:line :int]])

(def Arities
  "A form's callable arities in source order. A VECTOR — [] when the node is not
   a signature (nil zloc, no argument vector, unrecognised tail)."
  [:vector Arity])

(def Docstring
  "A form's docstring, or nil when the signature-tail node is not a string. MAY be
   the empty string — (defn foo \"\" [a] a) has a docstring."
  [:maybe :string])

(def FormName
  "A form's declared name as its raw source string with any :meta / :meta* wrapper
   stripped, or nil when no name node follows the head. Not constrained to a
   symbol shape: whatever sits in name position is returned verbatim."
  [:maybe :string])

(def KeywordFormName
  "The name part of a keyword-registered form's keyword (::open-modal ->
   \"open-modal\", ::al/parcela -> \"parcela\"), or nil when 2nd position is not a
   keyword token. Never blank."
  [:maybe NonBlankString])

(def DispatchVal
  "A defmethod dispatch value as its raw, trimmed source string — \":premium\",
   \":default\", \"[:a :b]\", \"::cmd/create\". Never blank. nil for every
   non-defmethod form and when no dispatch node follows the multifn name."
  [:maybe NonBlankString])

(def RequireDep
  "One resolved :require libspec. :ns is the namespace as a string, prefix lists
   already joined; it is present even when degenerate (the empty string for []).
   All three keys are ALWAYS present; :as and :refer are nil when undeclared."
  [:map
   [:ns    :string]
   [:as    [:maybe :string]]
   [:refer [:maybe [:vector :string]]]])

(def RequireDeps
  "Resolved :require deps in source order. A VECTOR — [] for nil, a non-clause
   zloc, or an unrecognised dep; these parsers never throw."
  [:vector RequireDep])

(def ImportNames
  "Raw source strings of an (:import ...) clause's children. A grouped import
   stays ONE unexpanded string (\"[java.io File Reader]\"). A VECTOR — [] for nil
   or a non-clause zloc."
  [:vector :string])

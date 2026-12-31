(ns hive-shape.schema.nav
  "Malli value-objects for the READ side of the facade — `hive-shape.nav`
   (outline, ns-declaration, read-source) and `hive-shape.nav.match`
   (extract-form, search-forms, complexity).

   Every operation is pure and reads from :file or :source."
  (:require [hive-shape.schema.parse :as parse-schema]))

(def SourceRef
  "Where a read takes its source. All-optional: each fn answers a refusal as
   data when neither key resolves."
  [:map
   [:file   {:optional true} [:maybe :string]]
   [:source {:optional true} [:maybe :string]]])

(def NavErr
  "A refused read: the source could not be read, or the reader threw."
  [:map [:error :string]])

(def OutlineSummaryClj
  "Outline summary over Clojure source. Alias of the parse-layer definition,
   which `hive-shape.parse.forms/file-outline` produces. :schema-count is
   REQUIRED here: file-outline emits it unconditionally."
  parse-schema/OutlineSummary)

(def OutlineSummaryEdn
  "Outline summary over EDN. Carries :coordinate-count / :map-count where the
   Clojure branch carries the def/defn counts."
  [:map
   [:total-forms      :int]
   [:coordinate-count :int]
   [:map-count        :int]
   [:max-nesting      :int]
   [:loc              :int]])

(def OutlineOk
  "A structural outline. DIALECT-DEPENDENT: an .edn source takes the EDN branch,
   whose :ns is always nil and whose nodes carry no :end-line, arity or
   complexity keys. The :summary union is the branch a caller must make."
  [:map
   [:ns      [:maybe :string]]
   [:forms   [:sequential :map]]
   [:summary [:or OutlineSummaryClj OutlineSummaryEdn]]])

(def OutlineResult [:or OutlineOk NavErr])

(def NsDeclarationOk
  "A parsed namespace declaration."
  [:map
   [:ns-name  [:maybe :string]]
   [:requires [:sequential :any]]
   [:imports  [:sequential :any]]])

(def NsDeclarationResult [:or NsDeclarationOk NavErr])

(def ExtractParams
  "Input to extract-form: address by :name or by :line."
  [:map
   [:file   {:optional true} [:maybe :string]]
   [:source {:optional true} [:maybe :string]]
   [:name   {:optional true} [:maybe :string]]
   [:line   {:optional true} [:maybe :int]]])

(def ExtractOk
  "An extracted form: the parse-layer shape plus two nav-only keys. :partial?
   true marks a result recovered by the string-scan + paren-balance fallback
   taken when the source does not parse. :normalised? true marks a :form-str
   that could NOT be sliced back out of the raw source because the dialect
   normaliser did not preserve length, so it is the reader's view rather than
   the file's text. The parse layer sets neither."
  (-> parse-schema/ExtractedForm
      (conj [:partial?    {:optional true} :boolean])
      (conj [:normalised? {:optional true} :boolean])))

(def ExtractResult [:or ExtractOk NavErr])

(def SearchParams
  "Input to search-forms."
  [:map
   [:file     {:optional true} [:maybe :string]]
   [:source   {:optional true} [:maybe :string]]
   [:pred-map {:optional true} [:maybe :map]]])

(def SearchResult
  "Matching forms as a VECTOR — empty when nothing matched — or a refusal MAP.
   A caller threading this as a seq must check for the map first; the two
   variants are different container types, not a present/absent value."
  [:or [:sequential :map] NavErr])

(def ComplexityOk
  "Complexity over the NAMED forms of a file. A file of only anonymous forms
   yields zeroed averages, not a refusal."
  [:map
   [:forms   [:sequential :map]]
   [:summary :map]])

(def ComplexityResult [:or ComplexityOk NavErr])

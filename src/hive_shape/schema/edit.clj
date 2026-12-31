(ns hive-shape.schema.edit
  "Malli value-objects for the four top-level EDIT operations in
   `hive-shape.edit` — insert-form, delete-form, splice-form-at, splice-sexp-at.

   Every operation is pure: it takes a params map naming its source and its
   coordinates, and returns either a success map or a refusal. None writes to
   disk.")

(def LineSpan
  "A 1-based inclusive [start end] line range."
  [:tuple :int :int])

(def EditErr
  "A refused edit. :reason is :keyword rather than an enum — the refusal set is
   open and grows as new guards are added (:unparseable-source, :form-not-found,
   :unbalanced-body, :key-position, …)."
  [:map
   [:error  :string]
   [:reason {:optional true} [:maybe :keyword]]])

;; Params are all-optional: each op validates its own requirements and answers
;; a refusal as data, so a map missing a key is accepted input with an :error
;; result rather than a schema violation.

(def InsertParams
  "Input to insert-form. Exactly one of :after / :before may be given; neither
   means append at end of file."
  [:map
   [:file     {:optional true} [:maybe :string]]
   [:source   {:optional true} [:maybe :string]]
   [:new-body {:optional true} [:maybe :string]]
   [:after    {:optional true} [:maybe :string]]
   [:before   {:optional true} [:maybe :string]]])

(def InsertOk
  "A completed insert. :form-count is the number of PARSEABLE top-level forms
   inserted, so comment-only content lands with 0."
  [:map
   [:new-content  :string]
   [:new-form-str :string]
   [:insert-line  :int]
   [:form-count   :int]
   [:multi-form?  :boolean]])

(def InsertResult [:or InsertOk EditErr])

(def DeleteParams
  "Input to delete-form. :target-line disambiguates duplicate same-named forms
   by covering span."
  [:map
   [:file        {:optional true} [:maybe :string]]
   [:source      {:optional true} [:maybe :string]]
   [:name        {:optional true} [:maybe :string]]
   [:target-line {:optional true} [:maybe :int]]])

(def DeleteOk
  "A completed delete. :deleted-source is the removed form's text verbatim."
  [:map
   [:new-content    :string]
   [:deleted-source :string]
   [:deleted-lines  LineSpan]
   [:type           :keyword]
   [:name           :string]])

(def DeleteResult [:or DeleteOk EditErr])

(def SpliceFormParams
  "Input to splice-form-at. :col disambiguates two top-level forms sharing one
   physical line; nil :col keeps first-form-at-line matching."
  [:map
   [:file     {:optional true} [:maybe :string]]
   [:source   {:optional true} [:maybe :string]]
   [:line     {:optional true} [:maybe :int]]
   [:col      {:optional true} [:maybe :int]]
   [:new-body {:optional true} [:maybe :string]]])

(def SpliceFormOk
  "A completed top-level splice. :replaced-lines is the OLD form's span."
  [:map
   [:new-content    :string]
   [:old-form-str   :string]
   [:new-form-str   :string]
   [:replaced-lines LineSpan]
   [:form-count     :int]
   [:multi-form?    :boolean]])

(def SpliceFormResult [:or SpliceFormOk EditErr])

(def SpliceSexpParams
  "Input to splice-sexp-at. :new-body must hold exactly one form."
  [:map
   [:file        {:optional true} [:maybe :string]]
   [:source      {:optional true} [:maybe :string]]
   [:target-line {:optional true} [:maybe :int]]
   [:target-col  {:optional true} [:maybe :int]]
   [:new-body    {:optional true} [:maybe :string]]])

(def SpliceSexpOk
  "A completed inner-sexp splice. :new-form-str falls back to :old-form-str when
   the re-parse cannot re-locate the top-level form, so equal :old-form-str and
   :new-form-str do NOT prove no splice occurred — diff :old-sub-str against
   :new-sub-str for that."
  [:map
   [:new-content    :string]
   [:old-form-str   :string]
   [:new-form-str   :string]
   [:old-sub-str    :string]
   [:new-sub-str    :string]
   [:replaced-lines LineSpan]
   [:target-line    :int]
   [:target-col     :int]
   [:sub-form?      :boolean]])

(def SpliceSexpResult [:or SpliceSexpOk EditErr])

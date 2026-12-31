(ns hive-shape.schema.fs-io
  "Malli value-objects for the six ON-DISK edit operations of `hive-shape.fs.ops`.
   Reuses hive-shape.schema.edit's LineSpan and EditErr rather than redefining
   them."
  (:require [hive-shape.schema.edit :as edit]))

(def FormCandidate
  "One same-named top-level form reported by the ambiguity guard. :type is
   :keyword, not an enum — the form-type vocabulary is open. :dispatch is the
   defmethod discriminator as a string, nil for every other form type."
  [:map
   [:type     :keyword]
   [:name     :string]
   [:line     :int]
   [:end-line :int]
   [:dispatch [:maybe :string]]])

(def NestedMember
  "The defprotocol method a whole-form write/delete was refused on, carrying the
   coordinate a caller re-issues the edit at as an inline patch."
  [:map
   [:type   :keyword]
   [:name   :string]
   [:parent [:maybe :string]]
   [:line   :int]])

(def ValueTarget
  "The value coordinate offered when an inline patch landed on a map KEY."
  [:map
   [:target-line :int]
   [:target-col  :int]])

(def RenderedResult
  "Whatever a caller-supplied :render-fn returned. Its documented contract is
   (fn splice base -> map), so map-ness is the only guarantee."
  [:map])

(def WriteFormFileParams
  "Input to write-form-file. Every key optional: a missing or blank :file / :qn /
   :new-body is accepted input answered with an {:error …} map.

   Mode selection: :target-line + :target-col => inline patch; :target-line with a
   blank/absent :qn => positional whole-form replace; neither => top-level replace
   by :qn. :render-fn is `ifn?`, not `fn?`."
  [:map
   [:file                {:optional true} [:maybe :string]]
   [:qn                  {:optional true} [:maybe :string]]
   [:new-body            {:optional true} [:maybe :string]]
   [:preview?            {:optional true} [:maybe :boolean]]
   [:render-fn           {:optional true} [:maybe ifn?]]
   [:target-line         {:optional true} [:maybe :int]]
   [:target-col          {:optional true} [:maybe :int]]
   [:allow-ns-spec-loss? {:optional true} [:maybe :boolean]]])

(def WriteFormFileOk
  "A completed write. :unchanged? true means the splice was byte-identical and NO
   spit happened — a caller counting writes must not count these.

   :form-count / :multi-form? appear on the whole-form modes only; :sub-form? /
   :target-line / :target-col / :replaced on inline patch only; the :new-content
   block under :preview? true with no :render-fn."
  [:map
   [:ok             [:= true]]
   [:qn             [:maybe :string]]
   [:file           :string]
   [:replaced-lines edit/LineSpan]
   [:mode           [:= :single-file]]
   [:form-count   {:optional true} :int]
   [:multi-form?  {:optional true} :boolean]
   [:sub-form?    {:optional true} :boolean]
   [:target-line  {:optional true} :int]
   [:target-col   {:optional true} :int]
   [:replaced     {:optional true} :string]
   [:unchanged?   {:optional true} [:= true]]
   [:preview?     {:optional true} [:= true]]
   [:new-content  {:optional true} :string]
   [:old-form-str {:optional true} :string]
   [:new-form-str {:optional true} :string]
   [:old-sub-str  {:optional true} :string]
   [:new-sub-str  {:optional true} :string]])

(def WriteFormFileErr
  "A refused write. :reason is OPTIONAL and :keyword — plain argument refusals
   carry :error alone, and the refusal set grows with each new guard.

   :member rides :nested-member, :lost rides :ns-spec-loss, :candidates rides
   :ambiguous-form, :key + :value-target ride :key-position."
  [:map
   [:error :string]
   [:reason       {:optional true} [:maybe :keyword]]
   [:member       {:optional true} NestedMember]
   [:lost         {:optional true} [:map-of :keyword [:sequential :symbol]]]
   [:candidates   {:optional true} [:sequential FormCandidate]]
   [:key          {:optional true} :string]
   [:value-target {:optional true} ValueTarget]])

(def WriteFormFileResult
  "A completed write, a refusal, or — only when :render-fn was supplied under
   :preview? — that projection's own map."
  [:or WriteFormFileOk WriteFormFileErr RenderedResult])

(def InsertFormFileParams
  "Input to insert-form-file. All keys optional. At most one of :after / :before is
   meaningful; neither means append at end of file. :render-fn is `ifn?`."
  [:map
   [:file      {:optional true} [:maybe :string]]
   [:new-body  {:optional true} [:maybe :string]]
   [:after     {:optional true} [:maybe :string]]
   [:before    {:optional true} [:maybe :string]]
   [:preview?  {:optional true} [:maybe :boolean]]
   [:render-fn {:optional true} [:maybe ifn?]]])

(def InsertFormFileOk
  "A completed insert. :form-count counts PARSEABLE top-level forms, so
   comment-only content lands with 0 and :multi-form? false."
  [:map
   [:ok           [:= true]]
   [:file         :string]
   [:insert-line  :int]
   [:new-form-str :string]
   [:form-count   :int]
   [:multi-form?  :boolean]
   [:mode         [:= :single-file]]
   [:preview?    {:optional true} [:= true]]
   [:new-content {:optional true} :string]])

(def InsertFormFileResult
  "A completed insert, the underlying refusal passed through verbatim, or the
   :render-fn projection's own map."
  [:or InsertFormFileOk edit/EditErr RenderedResult])

(def DeleteFormFileParams
  "Input to delete-form-file. All keys optional. :target-line with a :qn is
   coordinate mode (bypasses the ambiguity guard); :target-line with a blank or
   absent :qn is positional mode, the only path to a NAMELESS form."
  [:map
   [:file        {:optional true} [:maybe :string]]
   [:qn          {:optional true} [:maybe :string]]
   [:preview?    {:optional true} [:maybe :boolean]]
   [:target-line {:optional true} [:maybe :int]]])

(def DeleteFormFileOk
  "A completed delete. :qn and :name are BOTH nilable: positional mode deletes
   nameless forms — a bare (m/=> subj …) satellite reports :type :other :name nil.
   :type is :keyword, not an enum."
  [:map
   [:ok             [:= true]]
   [:qn             [:maybe :string]]
   [:file           :string]
   [:deleted-source :string]
   [:deleted-lines  edit/LineSpan]
   [:type           :keyword]
   [:name           [:maybe :string]]
   [:mode           [:= :single-file]]
   [:preview?    {:optional true} [:= true]]
   [:new-content {:optional true} :string]])

(def DeleteFormFileErr
  "A refused delete. Unlike write-form-file, EVERY refusal names a :reason. It is
   :keyword, not an enum: the set grows with each new guard. Deleting a
   non-existent form is :form-not-found and never throws."
  [:map
   [:error  :string]
   [:reason [:maybe :keyword]]
   [:name       {:optional true} [:maybe :string]]
   [:candidates {:optional true} [:sequential FormCandidate]]])

(def DeleteFormFileResult
  "A completed delete or a refusal. No :render-fn seam here."
  [:or DeleteFormFileOk DeleteFormFileErr])

(def NsEditFileParams
  "Input to ns-edit-file: ns-edit's params plus :preview?. :op is :keyword, NOT an
   enum — it dispatches a defmulti, so the operation set is open and an
   unregistered :op is a documented {:error …}."
  [:map
   [:file     {:optional true} [:maybe :string]]
   [:op       {:optional true} [:maybe :keyword]]
   [:ns       {:optional true} [:maybe :string]]
   [:as       {:optional true} [:maybe :string]]
   [:refer    {:optional true} [:maybe [:sequential :string]]]
   [:new-ns   {:optional true} [:maybe :string]]
   [:new-as   {:optional true} [:maybe :string]]
   [:symbol   {:optional true} [:maybe :string]]
   [:class    {:optional true} [:maybe :string]]
   [:preview? {:optional true} [:maybe :boolean]]])

(def NsEditFileOk
  "A completed ns edit. :changed? false is a no-op and no spit happened.
   :new-content is present ONLY under :preview? — contrary to the fn's own
   docstring, a non-preview :changed? true result does NOT carry it."
  [:map
   [:ok       [:= true]]
   [:file     :string]
   [:op       :keyword]
   [:changed? :boolean]
   [:reason   [:maybe :string]]
   [:preview?    {:optional true} [:= true]]
   [:new-content {:optional true} [:maybe :string]]])

(def NsEditFileResult
  "A completed ns edit or the underlying refusal passed through verbatim."
  [:or NsEditFileOk edit/EditErr])

(def EnsureRequireParams
  "Input to ensure-require-in-file. :refer is a sequence of symbol-name STRINGS."
  [:map
   [:file  {:optional true} [:maybe :string]]
   [:ns    {:optional true} [:maybe :string]]
   [:as    {:optional true} [:maybe :string]]
   [:refer {:optional true} [:maybe [:sequential :string]]]])

(def EnsureRequireOk
  "A completed (possibly no-op) require. Carries :ns, which the fn's own docstring
   omits. :changed? false means already required and no spit happened."
  [:map
   [:ok       [:= true]]
   [:file     :string]
   [:ns       :string]
   [:changed? :boolean]
   [:reason   [:maybe :string]]])

(def EnsureRequireResult
  "A completed require or the underlying refusal passed through verbatim."
  [:or EnsureRequireOk edit/EditErr])

(def TxnOp
  "One RAW boundary op map for transactional-write!, before promotion to EditOp.

   Deliberately just `:map`. A malformed op is documented INPUT with a documented
   refusal — `txn-op-error` answers an unknown :op, a missing/blank/NON-STRING
   :file, an absent target file or a missing op-specific key with
   {:error … :reason :invalid-op :failed-op op}. Typing the keys here would
   pre-empt that guard and turn a tested refusal into a schema throw; the
   committed suite passes `{:op :insert-form :file 42 …}` on purpose.

   Op-specific keys, for readers rather than for the validator:
     :write-form     :qn / :new-body / :target-line / :target-col
     :insert-form    :new-body / :after / :before
     :delete-form    :qn / :target-line
     :ensure-require :ns / :as / :refer
     :ns-edit        :ns-op plus ns-edit's own keys
     :raw-splice     :new-text with exactly one of :line-range / :byte-range"
  :map)

(def TxnOps
  "The op sequence handed to transactional-write!. nil and an empty sequence are
   legal input and answer {:ok true :results [] :files-touched #{}}."
  [:maybe [:sequential TxnOp]])

(def TxnOpResult
  "One per-op success inside a transaction. The six interpreters return different
   shapes; :ok true and :file are what every one of them carries."
  [:map
   [:ok   [:= true]]
   [:file :string]])

(def TxnOk
  "A transaction in which every op succeeded. :results is a VECTOR in submission
   order; :files-touched is a SET of the distinct paths written."
  [:map
   [:ok            [:= true]]
   [:results       [:vector TxnOpResult]]
   [:files-touched [:set :string]]])

(def TxnInvalidOp
  "Pre-flight refusal: an op failed structural validation. Nothing was written and
   no snapshot was taken."
  [:map
   [:error     :string]
   [:reason    [:= :invalid-op]]
   [:failed-op :map]])

(def TxnSnapshotFailed
  "Pre-flight refusal: a target file could not be read into the rollback snapshot.
   Nothing was written."
  [:map
   [:error        :string]
   [:reason       [:= :snapshot-failed]]
   [:failed-files [:vector :string]]])

(def TxnExecFailed
  "Execution refusal: an op failed after writes had begun. :rollback-ok? reports
   whether every written target was restored from the snapshot."
  [:map
   [:error           :string]
   [:failed-op       :map]
   [:rollback-ok?    :boolean]
   [:partial-results [:vector TxnOpResult]]
   [:reason     {:optional true} [:maybe :keyword]]
   [:diagnostic {:optional true} [:maybe :map]]])

(def TxnResult
  "All-or-nothing outcome of transactional-write!: full success, one of the two
   pre-flight refusals, or an execution failure with rollback."
  [:or TxnOk TxnInvalidOp TxnSnapshotFailed TxnExecFailed])

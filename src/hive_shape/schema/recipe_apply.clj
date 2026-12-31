(ns hive-shape.schema.recipe-apply
  "Malli value-objects for `hive-shape.recipe.apply` — applying scanner-derived
   patches through an IApplicator, and ensuring the requires a recipe needs.")

(def Applicator
  "Anything satisfying `hive-shape.recipe.apply/IApplicator` — the two records in
   that ns, plus any `reify`. The protocol is resolved THROUGH THE VAR at
   validation time, so this ns never requires the implementation ns. Falls back
   to `some?` while the implementation ns is mid-load."
  [:fn {:error/message "must satisfy hive-shape.recipe.apply/IApplicator"}
   (fn [x]
     (boolean
      (if-some [p (some-> (resolve 'hive-shape.recipe.apply/IApplicator) deref)]
        (satisfies? p x)
        (some? x))))])

(def Patch
  "One scanner-derived edit. :line/:col address the INNER sexp the recipe scanner
   matched, not the enclosing top-level form. :col is optional and :line nilable
   — callers omit them and an applicator answers a missing address with an error
   Result rather than throwing. :file and :new-body are what make a patch a patch."
  [:map
   [:file     :string]
   [:new-body :string]
   [:line {:optional true} [:maybe :int]]
   [:col  {:optional true} [:maybe :int]]])

(def PatchOk
  "Success payload of apply-patch! — the value inside {:ok …}. Only :file and
   :applied? are common to both implementations: DryRunApplicator echoes the
   patch with :applied? false :preview? true and produces NO :replaced-lines,
   despite the protocol docstring promising one. The rest are CartoApplicator's
   splice-sexp-at pass-through."
  [:map
   [:file     :string]
   [:applied? :boolean]
   [:preview?       {:optional true} :boolean]
   [:line           {:optional true} [:maybe :int]]
   [:col            {:optional true} [:maybe :int]]
   [:new-body       {:optional true} :string]
   [:replaced-lines {:optional true} [:vector :int]]
   [:new-content    {:optional true} [:maybe :string]]
   [:old-form-str   {:optional true} [:maybe :string]]
   [:new-form-str   {:optional true} [:maybe :string]]
   [:old-sub-str    {:optional true} [:maybe :string]]
   [:new-sub-str    {:optional true} [:maybe :string]]
   [:sub-form?      {:optional true} :boolean]
   [:target-line    {:optional true} [:maybe :int]]
   [:target-col     {:optional true} [:maybe :int]]])

(def ApplyError
  "Error Result of apply-patch!, as produced by hive-dsl.result/try-effect*.
   :error is the effect TAG — a keyword, kept open: new guards mint new tags."
  [:map
   [:error :keyword]
   [:class   {:optional true} :string]
   [:message {:optional true} [:maybe :string]]])

(def PatchResult
  "Result of apply-patch!: {:ok PatchOk} or an ApplyError map. The variants are
   disjoint — :ok and :error are each required in exactly one."
  [:or [:map [:ok PatchOk]] ApplyError])

(def BatchOk
  "Payload of batch-apply!. :applied holds UNWRAPPED ok payloads (:ok already
   stripped); :failed holds WHOLE error Results — an asymmetry the docstring
   hides. Both are vectors, never nil, and :total counts every Result returned."
  [:and
   [:map
    [:applied [:vector PatchOk]]
    [:failed  [:vector ApplyError]]
    [:total   :int]]
   [:fn {:error/message ":total must equal (count :applied) + (count :failed)"}
    (fn [{:keys [applied failed total]}]
      (= total (+ (count applied) (count failed))))]])

(def BatchResult
  "batch-apply! ALWAYS answers {:ok BatchOk} — per-patch failures ride inside
   :failed and are never lifted into an error Result. Empty or nil patch input
   yields {:ok {:applied [] :failed [] :total 0}}."
  [:map [:ok BatchOk]])

(def RequireSpec
  "One require-by-kind entry: the libspec to ensure. :ns is nilable — a blank or
   missing namespace is answered with a RequireErr entry, not an exception."
  [:map
   [:ns [:maybe :string]]
   [:as    {:optional true} [:maybe :string]]
   [:refer {:optional true} [:maybe [:sequential :string]]]])

(def RequireByKind
  "Suggestion :kind -> RequireSpec. Keys are the OPEN set of recipe kinds, so
   :keyword, never an :enum."
  [:map-of :keyword RequireSpec])

(def RequireOk
  "Successful apply-requires! entry for one (file, kind) pair. Carries :kind,
   which the docstring does not mention. :refer-changed?/:refer-reason appear
   only when the spec carried :refer."
  [:map
   [:file     :string]
   [:ns       [:maybe :string]]
   [:kind     :keyword]
   [:changed? :boolean]
   [:reason         {:optional true} [:maybe :string]]
   [:refer-changed? {:optional true} :boolean]
   [:refer-reason   {:optional true} [:maybe :string]]])

(def RequireErr
  "Failed apply-requires! entry. :error is the fs-ops message STRING — unlike
   ApplyError, whose :error is an effect keyword."
  [:map
   [:file  :string]
   [:ns    [:maybe :string]]
   [:kind  :keyword]
   [:error :string]])

(def RequireResults
  "apply-requires! output: a VECTOR, one entry per resolved (file, kind) pair,
   order-preserving. [] when nothing resolves — nil inputs, no matching kind, or
   matches lacking :file or :kind."
  [:vector [:or RequireOk RequireErr]])

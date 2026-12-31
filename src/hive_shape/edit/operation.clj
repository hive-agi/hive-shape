(ns hive-shape.edit.operation
  "Closed edit-operation values shared by planners and effect interpreters.

   Raw op maps belong at API boundaries. promote turns a supported map into an
   explicit EditOp; execution, preview, validation, and serialization can then
   interpret the same value independently."
  (:require [hive-dsl.adt :refer [defadt]]
            [malli.core]))

(defadt EditOp
  "A structural transformation command.

   The variants close hive-shape's edit vocabulary. Arguments remain a map so
   each interpreter can consume only the fields it owns without coupling this
   pure value namespace to filesystem effects."
  [:edit-op/write-form     {:arguments map?}]
  [:edit-op/insert-form    {:arguments map?}]
  [:edit-op/delete-form    {:arguments map?}]
  [:edit-op/ensure-require {:arguments map?}]
  [:edit-op/ns-edit        {:arguments map?}]
  [:edit-op/raw-splice     {:arguments map?}])

(def ^:private variant-by-kind
  {:write-form     :edit-op/write-form
   :insert-form    :edit-op/insert-form
   :delete-form    :edit-op/delete-form
   :ensure-require :edit-op/ensure-require
   :ns-edit        :edit-op/ns-edit
   :raw-splice     :edit-op/raw-splice})

(defn supported-kind?
  "True when kind names a closed EditOp variant."
  [kind]
  (contains? variant-by-kind kind))

(defn promote
  "Promote a supported raw op map to EditOp, or nil for boundary noise.

   The external :op discriminator becomes the ADT variant and is removed from
   :arguments, preventing discriminator/payload disagreement."
  [raw]
  (when (map? raw)
    (when-let [variant (get variant-by-kind (:op raw))]
      (edit-op variant {:arguments (dissoc raw :op)}))))

(defn kind
  "Project EditOp back to its public, unqualified operation keyword."
  [op]
  (some-> op :adt/variant name keyword))

(defn arguments
  "Return the operation-specific argument map."
  [op]
  (:arguments op))

(defn op-map
  "Project EditOp back to its boundary map representation."
  [op]
  (when (edit-op? op)
    (assoc (arguments op) :op (kind op))))

(defn target-file
  "Return the file targeted by EditOp."
  [op]
  (:file (arguments op)))

(malli.core/=> supported-kind? [:=> #:provenance{:kind :inferred-static, :source "hive-carto.candidate.mallify.static"} [:cat :any] :boolean])

(def OpKind
  "The public, unqualified edit-operation keyword carried under :op at API
   boundaries. DERIVED from the EditOp variant set — a seventh variant extends
   this without a second edit."
  (into [:enum] (map (comp keyword name)) (sort (:variants EditOp))))

(def Arguments
  "An EditOp's operation-specific argument map. Open by construction — each
   interpreter reads only the keys it owns."
  :map)

(def PromotedArguments
  "Arguments as produced by promote: an open map that NEVER carries the :op
   discriminator, which promote lifts into the ADT variant."
  [:and :map
   [:fn {:error/message ":arguments must not carry the :op discriminator"}
    (fn [m] (not (contains? m :op)))]])

(def PromotedShape
  "Overlay conjoined with the EditOp ADT schema to describe a promote result:
   the ADT value holds PromotedArguments under :arguments."
  [:map [:arguments PromotedArguments]])

(def OpMap
  "The boundary map representation of an EditOp: its arguments plus the :op
   discriminator. Round-trips with promote — (op-map (promote raw)) = raw."
  [:map [:op OpKind]])

(def TargetFile
  "The file an EditOp targets: the :file entry of its arguments, or nil when the
   promoted boundary map carried none."
  [:maybe :string])

(malli.core/=> promote
               [:=> [:cat :any] [:maybe [:and EditOpMalli PromotedShape]]])

(malli.core/=> kind
               [:=> [:cat [:maybe EditOpMalli]] [:maybe OpKind]])

(malli.core/=> arguments
               [:=> [:cat [:maybe EditOpMalli]] [:maybe Arguments]])

(malli.core/=> op-map
               [:=> [:cat [:maybe EditOpMalli]] [:maybe OpMap]])

(malli.core/=> target-file
               [:=> [:cat [:maybe EditOpMalli]] TargetFile])

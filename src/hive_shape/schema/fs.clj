(ns hive-shape.schema.fs
  "Malli value-objects for `hive-shape.fs.ops` — source-root resolution and the
   on-disk edit operations.")

(def SourceRoots
  "Project-relative source roots: a VECTOR, deduped, order-preserving, every
   entry non-blank. `[]` on any error — these resolvers never throw."
  [:vector :string])

(def CandidatePaths
  "Candidate relative paths for a namespace. A SEQUENCE, not a vector — unlike
   every sibling resolver here, this one is lazy."
  [:sequential :string])

(def RootOpts
  "Options to resolve-index-roots.

   :ignore? is `ifn?`, not `fn?` — a SET is the idiomatic predicate here
   (`{:ignore? #{\"scratch\"}}`) and `fn?` is false for a set.

   The root collections admit blank and nil entries: hygiene is the resolver's
   job, not the caller's. Permissive in, strict out — what comes back is
   `SourceRoots`, deduped and non-blank."
  [:map
   [:lsp-roots {:optional true} [:maybe [:sequential [:maybe :string]]]]
   [:hcr-roots {:optional true} [:maybe [:sequential [:maybe :string]]]]
   [:ignore?   {:optional true} [:maybe ifn?]]
   [:fallback  {:optional true} [:maybe [:sequential [:maybe :string]]]]])

(def QnParts
  "Lexical projection of a qualified name: [namespace name], optionally followed
   by the raw discriminator. `nil` for non-string or unqualified input."
  [:vector :string])

# Form addressing

Hive Shape exposes two composed address layers for every non-whitespace
rewrite-clj node.

## Address forms

- Semantic: `name`, `ns/name`, `ns/type:name`,
  `ns/name::dispatch`, or `ns/Parent::member`.
- Structural: `@0.2.1~<fingerprint>`.
- `FormAddress` carries all semantic aliases plus one `SyntaxAddress`.
- Unknown or anonymous syntax always has a structural address.

`hive-shape.parse/addressable-syntax` enumerates nodes.
`hive-shape.parse/resolve-form-address` resolves either layer.

## Stability contract

Semantic addresses ignore formatting and body changes. Renaming a declaration,
moving it to another namespace, or changing its discriminator changes its
semantic address.

Structural addresses are source-local snapshot selectors:

- whitespace, newlines, and commas do not occupy path segments;
- comments and all reader/CST forms do occupy path segments;
- inserting, removing, or reordering a sibling can change later paths;
- the fingerprint rejects content that no longer matches the selected path;
- callers own the opaque `source-id` used to distinguish files.

Persist semantic addresses when available. Use structural addresses for
unnamed syntax and exact edit preconditions.

## Macro semantics

Dependencies provide canonical macro-head registrations through
`SyntaxSemanticsProvider`. Namespace aliases and explicit `:refer` entries
resolve to canonical registered heads. An unqualified head without an explicit
mapping resolves by local name only when exactly one qualified registration
matches.

Equal registrations are idempotent. Conflicting single registrations throw
`:form-semantics/conflict` unless `:replace? true` is explicit. Provider
registration is atomic and throws `:form-semantics/provider-conflict` without
installing a partial provider.

Positional semantics default to typed addresses. Set
`:address-style :qualified` when a macro should prefer `ns/name`.

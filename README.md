# hive-shape

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape.svg)](https://clojars.org/io.github.hive-agi/hive-shape)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape)](https://cljdoc.org/d/io.github.hive-agi/hive-shape/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

Structural code substrate for the hive ecosystem: rewrite-clj–based parsing,
AST/CST navigation and editing, file-ops, ns-editing, effect scanning, and
structural recipes.

A shared **leaf**: `hive-knowledge` and `hive-carto` both depend on it, and it
depends on neither.

## Install

```clojure
io.github.hive-agi/hive-shape {:mvn/version "0.6.1"}
```

## Namespaces

`hive-shape.*` — `parse.*`, `edit`, `nav`, `match`, `anchor`, `ns-spec`,
`file-ops`, `source-exts`, `validate`, `effect-scan`, `recipe-*`, `project-edn`, …

## Foreign language tiers

hive-shape mounts as the `hive.shape` IAddon. It contributes no tool; what it
contributes is the extension point.

`hive-shape.lang.registry` maps a language keyword to a `LangTier`
(`hive-shape.lang.schema`), the value a non-Clojure tier library publishes to
say what it can do and by which name. A tier library registers from its own
addon and the consumer asks hive-shape:

```clojure
(hive-shape.lang.registry/tier :go)
(hive-shape.lang.registry/tier-for-path "cmd/main.go")
```

Entry points in a tier are SYMBOLS, not vars, so reading one costs a deref and
nothing loads until the consumer resolves at call time.

Clojure is deliberately **not** an entry. hive-shape *is* the Clojure tier and
is reached by direct call; a registry entry is a tier hive-shape can only
address as text plus an external formatter oracle. `hive-shape-go` is the first
one (`hive.shape.go`).

An entry belongs to the addon that registered it: `hive.shape` never clears the
registry on shutdown, and a tier addon retracts only its own.

## Deps

Leaf deps only: `rewrite-clj`, `malli`, `hive-dsl`, `hive-weave`, `hive-addon`.
No dependency on `hive-knowledge` or `hive-carto`.

## Test

    clojure -M:test

<!-- addon-links:start -->
## Connected addons

These addons build on it:

- [hive-shape-bash](https://github.com/hive-agi/hive-shape-bash): Shell as data: a pure Clojure parser for POSIX sh and bash, and an analysis of what a command runs, reads, writes and leaves in the background.
- [hive-shape-dart](https://github.com/hive-agi/hive-shape-dart): Dart as data: a form vocabulary, value objects and edits verified by dart format, for hive-shape.
- [hive-shape-elm](https://github.com/hive-agi/hive-shape-elm): Elm as data: a form vocabulary, value objects and an elm-format-verified renderer for hive-shape.
- [hive-shape-go](https://github.com/hive-agi/hive-shape-go): Go as data: a form vocabulary, value objects and a gofmt-verified renderer for hive-shape.
- [hive-shape-js](https://github.com/hive-agi/hive-shape-js): JavaScript and TypeScript as data: two language tiers for hive-shape.
- [hive-shape-python](https://github.com/hive-agi/hive-shape-python): Python as data: a form vocabulary and value objects for hive-shape.
- [hive-shape-rust](https://github.com/hive-agi/hive-shape-rust): Rust as data: a form vocabulary, value objects and a rustfmt-verified renderer for hive-shape.
- [hive-shape-zig](https://github.com/hive-agi/hive-shape-zig): Zig as data: a form vocabulary, value objects and a zig-fmt-verified renderer for hive-shape.

The [whole graph](https://github.com/hive-agi/.github/blob/main/skills/hive-addons/references/graph.md) shows how all hive addons connect.
<!-- addon-links:end -->

## License

[MIT + No Capture License 1.1](LICENSE) (`LicenseRef-MITNC-1.1`). Source-available,
not OSI open source.

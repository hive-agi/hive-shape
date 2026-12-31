# Writing a language tier for hive-shape

hive-shape is the Clojure structural substrate. For every other language it
opens ONE seam: a **language tier**, a value that names the entry points
hive-shape calls to parse, render, address, edit and verify source it cannot
read itself.

This document is the `:extension/docs` resource of the `:shape/lang-tier`
extension point declared in `META-INF/hive-addons/hive-shape.edn`. It travels
with the version of hive-shape that declares it.

You need three things:

| what | where |
|---|---|
| the contract, as malli value objects | `hive-shape.lang.schema` |
| a complete worked implementation | `hive-shape.lang.reference` |
| the laws your tier must satisfy | `hive-shape.lang.tck` |

Read the reference tier first. It is a whole tier for a two-construct
language, about two hundred lines including its prose, and it ships in the
artifact precisely so you can `:require` it, run it, and copy its shape.

## 1. The descriptor

A tier is a map, validated by `hive-shape.lang.schema/LangTier`. Entry points
are **symbols, never vars**: a var loads the namespace behind it the moment
the descriptor is merely read, and a consumer that lists available tiers would
then load every tier on the classpath. Reading a tier costs one deref;
resolution happens at call time, in the consumer.

```clojure
(def descriptor
  {:language   :mylang
   :extensions #{"ml"}                       ; no leading dot
   :comment    {:line "#" :block ["#|" "|#"]}
   :render     {:file 'my.tier/render-file
                :node 'my.tier/render}
   :extent     'my.tier/extent
   :edit       {:replace-decl      'my.tier/replace-decl
                :replace-decl-with 'my.tier/replace-decl-with
                :insert-decl-after 'my.tier/insert-decl-after
                :delete-decl       'my.tier/delete-decl}   ; optional
   :verify     'my.tier/verify
   :validate   'my.tier/node?
   :formatter  nil                            ; or {:command "gofmt" :role :oracle}
   :parse      'my.tier/parse})               ; nilable, not omittable
```

`:formatter` and `:parse` are **nilable but required keys**. Write `nil`; do
not drop the key. Every other required key must be present. `:index`, `:refs`,
`:check`, `:pattern` and `:imports` are genuinely optional: omit one and the
consumer asks `contains?` before offering that verb, and the conformance kit
skips its laws rather than failing them.

## 2. The signatures

Every entry point, at the arity the contract is spelled at. The table lives as
data in `hive-shape.lang.tck/contract-arities`, and the kit checks your tier
against it.

| entry | call | answers |
|---|---|---|
| `:render :file` | `(f file)` | source string |
| `:render :node` | `(f node)` | source string |
| `:parse` | `(f source)` / `(f source opts)` | file value, or `{:error ...}` |
| `:extent` | `(f source start-line)` / `(f source start-line opts)` | `{:start-line n :end-line n}` |
| `:edit :replace-decl` | `(f source start-line new-text [opts])` | `{:ok true :source ... :deleted-text ...}` |
| `:edit :replace-decl-with` | `(f source start-line node)` | as above |
| `:edit :insert-decl-after` | `(f source start-line new-text [opts])` | as above |
| `:edit :delete-decl` | `(f source start-line [opts])` | as above |
| `:verify` | `(f source)` | `{:ok source}` |
| `:validate` | `(f x)` | boolean |
| `:imports` | `(f source ops)` | `{:ok source}` |
| `:index` | `(f root opts)` | `IndexAnswer`, or `{:available? bool}` under `{:probe? true}` |
| `:refs` | `(f root id opts)` | `RefsAnswer` |
| `:check` | `(f root files opts)` | `CheckAnswer` |
| `:pattern` | `(f snippet opts)` | `PatternAnswer` |

One convention across all of them: **a refusal is a map carrying `:error`**,
with a `:reason` keyword beside it. Throwing is not how an entry point says
no. A caller planning a multi-file edit needs to see a refusal as a value it
can collect, not as an exception that unwinds the plan.

## 3. The laws

Shape is not behaviour. A descriptor naming `identity` at every entry conforms
to `LangTier` and edits nothing. `hive-shape.lang.tck/conform` runs your tier
against the laws its answers must satisfy, and returns a report.

```clojure
(require '[hive-shape.lang.tck :as tck])

(tck/conform my.tier/descriptor
             {:source        "...canonical source..."
              :decl-line     12
              :new-text      "...a replacement declaration..."
              :absent-import "a/path/the/source/does/not/declare"
              :root          "test/golden/mymodule"
              :ref-id        "pkg/SomeName"})
```

Run `(run! println (tck/explain report))` for a CI-readable rendering.

Three rungs, and the report names the rung every result came from:

- **`:rung/descriptor`** is static. The value conforms, its symbols resolve,
  its arities match, it carries no vars, its language is not one hive-shape
  implements itself. No entry point is called, so this rung needs no fixture.
- **`:rung/behaviour`** needs `:source` and `:decl-line`. Round-trip, extent,
  edit and import laws, run in memory.
- **`:rung/module`** needs `:root`. Index, refs and check laws, which shell
  out to your language's own toolchain.

The laws worth knowing before you write any code, because they constrain the
design rather than the polish:

- **`:render/parse-round-trips`.** Rendering what `parse` produced returns the
  source it was given. Anything your parser drops is DELETED by the next
  rewrite that passes through it. Doc comments are the usual casualty.
- **`:edit/replacing-a-declaration-with-itself-is-identity`.** An edit that is
  not idempotent cannot be retried.
- **`:extent/refuses-a-line-outside-the-source`.** Refuse an out-of-range
  address; never clamp it. Clamping turns a caller's bug into an edit at a
  line the caller never named.
- **`:refs/a-site-slice-is-exactly-the-name`.** For each site, `[col, end-col)`
  on that line must be exactly the declaration's name. `:end-col` is
  END-EXCLUSIVE. This is the single cheapest way to catch the off-by-one that
  makes a rename corrupt every call site.
- **`:index/edge-sources-resolve-to-nodes`.** An edge's `:to` may be external;
  its `:from` may not.
- **`:validate/refuses-a-value-that-is-not-a-node`.** A validate that accepts
  everything gates nothing.

A law whose entry your tier omits, or whose fixture input you did not supply,
is **skipped and itemised** in `:skips` with the reason. It never counts as a
pass. Read `:rungs` and `:skips` before believing a green report: a tier that
ran six descriptor laws and reports `:ok true` has been measured at the
descriptor rung and nowhere else.

### Adding laws of your own

The law set is open. A law your language can state and the contract cannot:

```clojure
(tck/register-law!
 {:law/id      :mylang/exports-are-capitalised
  :law/rung    :rung/behaviour
  :law/inputs  #{:source}
  :law/summary "Exported declarations begin with a capital."
  :law/check   (fn [{:keys [fixture]}] ...)})   ; -> true | {:detail "..."}
```

Registering an id that already exists REPLACES it, so you may sharpen a
built-in law rather than run beside it.

## 4. The addon

A tier library is an adapter and nothing else. `initialize!` puts your
descriptor into hive-shape's registry, `shutdown!` takes it back out, and a
consumer then reaches your language through hive-shape without ever naming
your library.

`resources/META-INF/hive-addons/my-tier.edn`:

```clojure
{:addon/id           "my.tier"
 :addon/kind         :addon
 :addon/type         :native
 :addon/init-ns      "my.tier.init"
 :addon/init-fn      "addon-ctor"
 :addon/dependencies #{"hive.shape"}
 :addon/requires-capabilities #{:shape/lang-tiers}
 :addon/capabilities #{:shape/lang-tier :health-reporting}
 :addon/description  "The MyLang language tier, registered into hive-shape's tier registry"
 :addon/maturity     :alpha
 :addon/trust-class  :foss}
```

`:shape/lang-tier` in `:addon/capabilities` is the join key. It is what makes
`hive-addon.extension/tenants` see your library as filling hive-shape's seam;
without it your addon is reported as `:unconsumed`, a capability nothing in
the system can reach.

In `initialize!`, register and report rather than throw:

```clojure
(initialize! [_ _config]
  (try
    (tiers/register! descriptor)
    {:success? true :errors [] :metadata {:language (:language descriptor)}}
    (catch clojure.lang.ExceptionInfo e
      {:success? false :errors [(ex-message e)] :metadata (ex-data e)})))
```

In `shutdown!`, retract **only what you put there**. A tier someone else
registered with `:replace?` is not yours to remove.

`hive-shape-go` is the reference addon for a tier with an external analyzer
behind it, and `hive-shape.lang.reference` for one that is pure Clojure.

## 5. What hive-shape will not do for you

- **Register your tier.** hive-shape holds the door open; a tier addon walks
  through it. hive-shape never self-registers a language and never clears the
  registry on shutdown, because entries belong to the addons that made them.
- **Resolve your symbols.** The registry stores symbols and answers symbols.
  Only a caller that intends to exercise an entry pays for loading the
  namespace behind it.
- **Arbitrate a contested extension.** Two tiers claiming `"ml"` resolve by
  lowest language name, deterministically, so the answer does not depend on
  registration order. If you need to win, register with `:replace? true` and
  own that decision.
- **Parse your language.** hive-shape's `rewrite-clj` substrate is for
  Clojure. Your tier owns its own reader, whether that is a Clojure parser, a
  subprocess speaking EDN, or a tree-sitter grammar.

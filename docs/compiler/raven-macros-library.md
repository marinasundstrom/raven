# Raven Macro Library

`Raven.Macros` is the standard compiler-plugin library distributed with Raven.
It contains reusable macros such as `quote`, `compile`, `stopwatch`, `json`, `xml`, and the
attached `Error` macro without making them intrinsic compiler declarations or
members of `Raven.Core`. These macros demonstrate the broader purpose of the
feature: concise forms can hide repetitive or domain-specific expansion code
and grow into DSLs that integrate naturally with Raven.

The standard library is also a proving ground rather than a permanent home for
every useful DSL. A macro family can move into its own package when it needs an
independent API, dependency set, compatibility policy, or release cadence;
Raven's carrier and application model remains the same.

Applications opt into the short aliases by importing the macro namespace:

```raven
import Raven.Macros.*

let syntax = quote! {
    left + right
}
```

The canonical names `Raven.Macros.Quote!` and `Raven.Macros.Compile!` remain
available when an alias is shadowed or the wildcard namespace is not imported.
Merely referencing the standard library does not place its aliases in lexical
scope.

`#[Error]` derives Raven's ordinary `System.IError` interface for a union. Its name is independent of the `Result.Failure` case; the Result rename does not rename `#[Error]` or `#[ErrorMessage]`. It
adds default `Message` and `Cause` properties only when the union does not
already declare them:

```raven
import Raven.Macros.*

#[Error]
union ParseError {
    #[ErrorMessage("Invalid value: $value")]
    case InvalidValue(value: string)

    #[ErrorMessage("A value is required")]
    case MissingValue
}
```

`ErrorMessage` accepts Raven expression syntax. In the common string form,
ordinary Raven interpolation can refer to the payload names of that case; no
macro-specific formatting language is involved. A case without
`ErrorMessage` falls back to the union's normal case-aware string
representation. Its validation is implemented in Raven: the attached macro
inspects the authored expression and containing union, reports diagnostics for
invalid use, and returns an empty expansion because `Error` consumes the
annotation when it derives the union implementation.

Conceptually, the macros above expand to ordinary Raven code:

```raven
union ParseError: System.IError {
    case InvalidValue(value: string)
    case MissingValue

    val Message: string => self match {
        InvalidValue(let value) => "Invalid value: $value"
        MissingValue => "A value is required"
        _ => self.ToString()
    }

    val Cause: System.IError? => null
}
```

The expansion shown here explains the behavior rather than promising an exact
lowered syntax-tree shape. `Error` adds `Message` or `Cause` only when the union
does not already declare that property, so an authored implementation always
takes precedence. `ErrorMessage` is valid only on a case nested in an
`#[Error]` union and accepts a string literal or interpolated string.

## Source locations in expansions

`SyntaxNode.GetLocation()` and `SyntaxToken.GetLocation()` use an authored
origin when it points into the same source file. When the original and
expanded node have equal lengths, a token keeps its offset within the
node. When their lengths differ, the location covers the entire authored
fragment. The node's `Span` still describes its position in the expansion.
Detached syntax returns `Location.None`.

## `stopwatch!`

This standard macro targets .NET. For neoCLR, the framework's
`Raven.Macros.NeoClr` project provides a demo with the same invocation syntax.
The host compiler runs both macros on .NET; the generated code uses the target
platform's `System.Diagnostics.Stopwatch`.


`stopwatch!` removes the usual `Stopwatch` setup and cleanup around a block of Raven
statements:

```raven
import Raven.Macros.*

stopwatch! {
    let index = LoadIndex()
    Rebuild(index)
    Save(index)
}
```

An expression-header form accepts an optional message template:

```raven
let indexName = "products"
stopwatch! "$indexName index rebuilt in {time}" {
    RebuildIndex(indexName)
}
```

`$indexName` and `${expression}` retain Raven's ordinary caller-scope string
interpolation. `{time}` is deliberately a separate stopwatch placeholder so it
cannot capture a caller variable named `time`.

Conceptually, it expands to the following boilerplate:

```raven
{
    let __stopwatch = System.Diagnostics.Stopwatch.StartNew()
    try {
        {
            let index = LoadIndex()
            Rebuild(index)
            Save(index)
        }
    }
    finally {
        __stopwatch.Stop()
        System.Console.WriteLine(__stopwatch.Elapsed)
    }
}
```

The macro parses its token body as an ordinary Raven block, preserves that
block's lexical scope, and emits the elapsed duration after the body finishes.
It also publishes the body as a block fragment, so hover and other ordinary
Raven editor features remain available within the braces.
It uses `try`/`finally` so timing also stops when control leaves the body early.
The actual stopwatch name is generated to avoid collisions; this expansion is
illustrative rather than an exact syntax-tree contract. Release builds report
`STOPWATCH002` to make accidental instrumentation visible.

## `query!`

`query!` is a small LINQ-style token-tree DSL included in `Raven.Macros`. It
supports one `from` clause, an optional `where` clause, and one `select` clause:

```raven
import Raven.Macros.*

let projected = query! {
    from value in [1, 2, 3, 4]
    where value > 2
    select value * 10
}
```

The macro expands to ordinary `Where` and `Select` calls with Raven lambdas.
The source, predicate, and projection are parsed as ordinary Raven expression
fragments. The range variable is projected into those fragments for completion
and hover, so editor support does not depend on a query-specific syntax tree.

The current query macro is intentionally small. It demonstrates how a reusable
DSL can combine custom tokens, Raven expression fragments, introduced locals,
diagnostics, and ordinary generated code without adding query syntax to the
language grammar.

## `json!` and `xml!`

The standard data-literal macros embed JSON- and XML-shaped bodies while
producing the platform's ordinary in-memory models:

```raven
let payload = json! {
    "name": "$name",
    "age": $age,
    "nextAge": ${age + 1}
}

let element = xml! {
    <person age="$age">
        <name>$name</name>
        $statusElement
    </person>
}
```

`json!` promises `JsonObject`; its carrier braces are also the object's braces.
`xml!` promises `XElement` and accepts one root element. `$identifier` and
`${expression}` are ordinary Raven interpolation/splice forms rather than a
second macro-specific expression syntax. JSON value splices use
`JsonSerializer`; XML content is passed through LINQ to XML so text is escaped
and an inserted `XElement` remains a node. JSON formatting whitespace is
discarded by parsing. XML indentation-only text is likewise omitted from the
constructed value; meaningful inline text remains content.

Both macros report each embedded expression as a Raven fragment and expose a
position-preserving `json` or `xml` projection for editor hosts. Caller-scope
hover, completion, navigation, and diagnostics therefore own splice positions,
while an embedded-language service can own the surrounding data syntax. The
macros validate the masked literal with the platform JSON/XML parser during
compilation, so malformed escapes, entities, delimiters, and nesting are
reported at the authored body. An unknown identifier in a JSON or XML splice is highlighted
where you wrote it, including inside an XML attribute or nested element.

`xml!` resolves names against literal `xmlns` declarations on the element and
its ancestors. The default namespace applies to unprefixed element names.
Unprefixed attributes keep the empty namespace. LINQ to XML preserves the
declarations, so you can also look up a prefix with `GetNamespaceOfPrefix`.

JSON property names such as `"$schema"` are literal. In XML text or attribute
values, write `&#36;name` for the literal text `$name` and `$name` to splice
the Raven variable.

## Authoring model

The project under `src/Raven.Macros` is written in Raven. Each public macro has
its own source file, uses `macro`, and carries Markdown documentation
comments. `AssemblyInfo.rvn` marks the output as a compiler plugin:

```raven
[assembly: RavenCompilerPlugin]
```

Standard macro implementations move into this Raven project incrementally
instead of depending indefinitely on implementation helpers in the compiler.
Each port is deliberate language and API dogfooding: awkward
syntax construction, missing semantic operations, hidden compiler hooks, or a
required C# escape hatch should be treated as evidence of a Raven compiler or
macro-authoring problem to diagnose and improve. `stopwatch` is implemented wholly
in `Raven.Macros`. `embedFileContent` also runs wholly from Raven and uses the
public dependency-tracked file-reading API. `sha256Digest` consumes the public
constant information already carried by its `MacroArgument`. The `Error` and
`ErrorMessage` pair also run wholly from Raven: they inspect attached syntax,
report diagnostics, rewrite a base list, and introduce generated properties.
The JSON and XML macros are likewise Raven-authored and exercise typed result
contracts, private DSL parsing, expression fragments, and embedded-language
projections. The remaining older standard macros are migration work.

When a marked Raven library contains macro declarations, emission
lowers those declarations into reusable provider types and includes them in the
plugin assembly. This is the same general assembly-plugin mechanism available
to other Raven macro libraries; the standard macros do not require a built-in
macro category.

## Dependency and compatibility model

Macro implementations program against `Raven.CodeAnalysis`, so a macro library
has an ordinary dependency on a particular compiler-contract version. The
compiler loads the macro provider with its dependency closure and the consuming
compilation receives metadata references from that closure. Runtime
dependencies are copied only when the emitted application actually references
them.

Macro authors are responsible for building against a `Raven.CodeAnalysis`
version compatible with the compiler host that loads the plugin. The loader
must reject incompatible contracts with a diagnostic rather than allowing a
late type-load or invocation failure.

## Current implementation boundary

`Quote.rvn` owns expression parsing, splice recognition, source-mapped
diagnostics, and syntax-factory rendering through public macro and syntax APIs.
`Compile.rvn` reuses that Raven-authored quote operation before constructing
the runtime-compilation call. `Error.rvn`, `ErrorMessage.rvn`, and the other
standard macros are likewise implemented wholly in Raven. The compiler owns
the reusable contracts—position-preserving projected parsing, source-aware
diagnostics, and `RavenQuoter`—rather than the policy of individual standard
macros.

## Documentation publishing

The Raven.Macros project emits both XML documentation and Markdown documentation
artifacts. The documentation build publishes the standalone
[Raven.Macros API reference](../libraries/raven-macros/)
generated by RavenDoc alongside the
[Raven.Core API reference](../libraries/raven-core/).
These remain independent RavenDoc sites within the same published Pages
artifact as the language documentation and Playground.

Macro authors may cross the boundary into `Raven.CodeAnalysis`. Use the
[macro authoring guide](../macro-authoring.md) for the supported public
workflow. Compiler API implementation material remains in the repository's
development documentation.

## Macro implementation names

Compact declarations emit suffixed implementation types such as
`Raven.Macros.ErrorMacro`, while tooling presents the declared macro name `Error`.
Attached calls accept `#[Error]` and `#[ErrorMacro]` (also namespace-qualified).
Aliases keep their exact names. Lookup uses exported macro names, so previously
compiled provider libraries can resolve the new spelling without recompilation.
Rebuild code that directly references the former generated implementation types.
The Error/ErrorMessage cooperation also accepts both spellings in newly built
Raven.Macros; older library code may still inspect only the unsuffixed spelling.

Arrow-bodied macro consumers preserve source mappings after lowering and constant
folding, so portable PDB sequence points retain the authored fragment or invocation.

Validation (2026-10-23): on main with .NET 11, 95 focused macro checks, 90
debugger/expression-body/naming checks, and 65 language-server macro checks pass.
Three lookup checks also pass against the saved pre-change Raven.Macros assembly,
including coexistence with a type named System.Error. The same changes are carried
to codex/neoclr; these results do not establish neoCLR runtime execution.

## Token-tree context implementation boundary

`TokenTreeMacroContext` keeps parsing, source spans, diagnostic mapping, token
metadata, file dependencies and fragment construction in a shared core, translated
alongside the C# source. Internal `MacroFragmentServices` supplies invocation-scoped
expression types, type/symbol information, macro argument services and canonical
sequence identities. The core retains the invocation syntax and passes it with
each fragment query. Syntax-only parsing does not request semantic binding.

The C# host partial preserves the public `Compilation`/`SemanticModel`
constructors and properties. Its adapter delegates to the existing semantic model
and compilation, including configured runtime sequence contracts; it does not
cache or approximate semantic results. Service-only construction is internal.
Such internally constructed contexts cannot expose a concrete semantic-model
host through those compatibility properties. All public constructors install
the host adapter.

The Raven core currently uses the internal service constructor. The host partial
must be translated when `Compilation` and `SemanticModel` are ported; this slice
does not claim complete public host API parity. C# tests share the parsing and
service-contract cases across implementations. Real semantic-model integration
cases remain in the C# host test project until those dependencies are translated.

### Literal construction and inspection

`MacroSyntax.StringLiteral(value)` preserves the input value and produces source
that reparses as an ordinary string literal. It escapes quotes, backslashes,
control characters and dollar signs (as `\u0024`) so interpolation-looking text
is not evaluated. The C# and Raven implementations share round-trip tests,
including shorthand/braced interpolation text and non-ASCII content.
`GetStructure` and `GetFactoryForm` delegate to the existing syntax printer and
quoter, preserving caller options and null validation.

### Expansion result ownership

`MacroExpansionResult` and `FreestandingMacroExpansionResult` remain sealed,
mutable reference objects in both compiler sources. Their builder accumulates
contributions in execution order and returns immutable-array snapshots; later
contributions do not change an earlier snapshot. The latest node/member-list
selection wins, and an explicitly empty member list remains distinct from no
expansion. Existing shared empty-result objects retain their current identity.

`FreestandingMacroExpansionCacheEntry` remains a positional record wrapping the
result identity. It checks the result's observed file dependencies for freshness;
it does not deep-copy or structurally compare mutable result objects. Shared
C# tests cover result selection, snapshots, cache invalidation, record metadata
and the private member-selection setter against both implementations.

### Executor metadata parity

`MacroExecutorMetadata` reads non-inherited executor attributes and orders type
parameters by ordinal and parameters by declaration ordinal. The C# and Raven
implementations retain a `ConditionalWeakTable<Type, ...>` cache, so the helper
does not keep executor types alive through ordinary strong dictionary keys.
Creation helpers copy the supplied arrays into immutable arrays.

`MacroExecutorParameter` is an immutable sealed record class in both sources.
Negative invocation ordinals normalize to null before value equality; otherwise
its constructor and getter-only properties remain unchanged. Attribute types
remain ordinary classes. Shared tests cover ordering, normalization, cache
reuse, non-inheritance, array isolation, null guards and parameter equality.

### Execution value wrappers

`MacroExecutionArgument` and `MacroExecutionResult` are sealed record wrappers
in both sources. An argument wrapper compares its ordinal and authored argument
identity. A result wrapper compares its selected attached/freestanding result
identity. The underlying argument and expansion result objects retain reference
equality; changing their state does not change a wrapper's stored identity.

Result factories still normalize null to the corresponding existing empty result
and leave the other result alternative null. Constructors retain their original
internal/private visibility and public stored properties remain getter-only.
Reading an argument wrapper's name does not trigger semantic evaluation.

### Base definition defaults

`IMacroDefinition` is translated with its default interface implementations.
Default identity uses the implementing runtime type: generic arity is removed,
and a trailing `Macro` suffix is removed only when a nonempty name remains.
Namespace, optional documentation/alias/result constraints and expression-position
compatibility defaults are unchanged. Carrier flags and body requirements keep
their existing numeric values. C# implementations of the emitted Raven interface
exercise these default members directly in shared tests.

### Editor provider contracts

The token-kind, token-classification, token-symbol, fragment, embedded-language
and completion provider interfaces are translated alongside the expansion-metadata
marker. Providers receive the same token-tree context and authored body-relative
positions; optional names, symbols and projections retain nullable results.

`MacroCompletionItem` remains a positional record with init-only properties.
Its replacement span is body-relative, while fragment regions expose both
body-relative and absolute authored spans. Shared C# implementations exercise
the Raven provider interfaces and completion-record copy/value behavior.
The Raven compilation and semantic model expose token, fragment, snapshot
and projection queries for expression, declaration and member invocations.
Nested queries retain the outer resolution context so fragment syntax can
resolve imports from the authored tree.

### Input snapshot lookup

`MacroInputSnapshot` is an immutable record containing the authored body span,
token metadata and fragment regions. Its array fields retain `ImmutableArray`
equality semantics; the record does not introduce deep sequence comparison.

The body starts immediately after the opening brace and ends just before
the closing brace. During editing, a missing closing brace leaves the end
at the end of the body token. An invocation without a token tree has an
empty span at the end of the invocation. Compilation and semantic model
queries for the same invocation in the same model share one snapshot.

Token lookup excludes a nonempty token's end position. A zero-width token can
match its exact position, including the body end. Fragment lookup includes both
ends and chooses the shortest matching region; equally short regions retain
provider order. Positions outside the authored body are rejected before either
search. The C# and Raven implementations share boundary and ordering tests.

## Managed plugin image lifetime

The .NET compiler host loads file and in-memory macro plugins into collectible
assembly load contexts. Each `MacroReference` publishes one lazy immutable
snapshot and retains its provider instances; separate references create fresh
instances even when they share cached export types. File export cache identity
includes file content and explicitly supplied dependency content.

File loads read current bytes through a stream. Creating a new context and
calling `LoadFromAssemblyPath` alone can reuse a CLR path-based PE image after
atomic replacement, despite a changed content hash. Stream loading lets new
references observe replaced plugins and explicitly listed dependencies while
existing references retain their snapshots. Dependency resolution still uses
the original main-assembly path, adjacent files and supplied dependency paths.

Consequently, a provider's `Assembly.Location` is empty for both file and image
references. Use `MacroReference.Display` for the original file path or supplied
label, and `SourceProjectFilePath` for source-project provenance. In-memory
contexts start with an empty dependency list, so an unresolved dependency falls
through to ordinary missing-assembly reporting rather than failing while
enumerating an uninitialized immutable array.

### Compiler validation boundary

Macro validation consumes the internal `MacroResolutionServices` contract for
imported descriptors and local declaration kind/ambiguity. `Compilation` retains
registry ownership and real local-symbol lookup. This boundary is shared by the
C# bootstrap and Raven validator; it does not change public macro APIs or target
semantics. Validation preserves authored context, generic arity and the existing
carrier/body/target rules. Argument rejection uses a parenthesized argument-list
location when present, otherwise the expression-header argument location, with
the invocation as a recovery fallback.

Expansion uses the internal `MacroExpansionServices` host contract for context
creation, type arguments, instrumentation and generated-tree registration. The
existing compilation/semantic-model entry points retain their behavior through
a host adapter. Execution, category validation, diagnostics and contextualization
remain shared compiler logic. Statement and namespace-member position checks use
immutable syntax identity and position; callers need not retain a particular red
wrapper returned by a traversal or property getter.

Fragment-region discovery uses `MacroToolingServices` for freestanding resolution,
token-context creation and cached expansion lookup. The semantic-model adapter
retains the existing public query path. The shared C#/Raven core prefers an
explicit fragment provider over expansion metadata, filters null entries, sorts
by source start and length, and isolates optional-provider failures. Requested
cancellation still propagates. This boundary does not bypass semantic-model
caches or introduce a separate source of semantic truth.

Macro completion uses the same tooling host contract for resolution and context
creation, without expanding the macro. The core accepts both body boundaries,
maps body-relative replacement spans to authored source positions, filters invalid
entries, deduplicates by completion value and applies deterministic case-insensitive
then ordinal ordering. An available provider owns the position even when it returns
no items or fails; requested cancellation propagates. `CompletionItem` is an open
record in both implementations, preserving .NET record copying and derived records.

Token information uses `MacroTokenInfoServices` to retain semantic-model fragment
cache lookup and source-local creation in the host adapter. The shared core owns
contributed-token validation, authored-span matching, ordering, token streaming,
optional provider fallbacks, keyword classification and declaration-span lookup.
Provider symbols take precedence over fragment-local fallback symbols. A nested
resolution context uses the fragment service instead of the owning-tree cache.
Both contributed and streamed snapshots check cancellation before returning;
optional-provider error isolation must not publish a canceled successful snapshot.


### Embedded-language projection host boundary

`MacroEmbeddedLanguageProjectionService` is maintained in C# and Raven. Its core
owns projection-provider selection, validation of language ID/body span/text
length, inclusive body-position lookup and nested fragment traversal (bounded to
16 iterations). The authored outer invocation remains the resolution context
while nested syntax comes from parsed fragments. Calling the projection provider does not itself request macro expansion.
Nested lookup may use expansion-provided fragment metadata through the existing
snapshot or fragment-region service.

`MacroProjectionServices` supplies the host syntax tree, cached input-fragment
regions and fragment parser contexts, extending the shared macro tooling service
contract. The semantic-model adapter retains snapshot/cache ownership and existing
public entry points. Native hosts must eventually provide equivalent services;
this abstraction alone does not establish native macro execution. Requested
cancellation propagates; optional provider failures return no projection.


### Signature-help host boundary

`MacroSignatureHelpService` is maintained in C# and Raven. `MacroSignatureServices`
provides the syntax tree, loaded-macro resolution and invocation-specific local
parameter bindings. The semantic-model adapter checks declaration kind and
constructs local macro symbols using the invocation's type arguments; local
bindings take precedence over loaded definitions. The shared core filters and
orders invocation parameters, retains token-body information, formats local types
and loaded generic metadata, and selects named or positional active arguments.

Both `Compilation.GetMacroSignatureHelp` and `SemanticModel.GetMacroSignatureHelp`
accept positions through the end of the tree. Lookup checks the innermost
argument list at the caret first, then the previous character if no list
was found. An ordinary nested call keeps its own argument context. The
outer macro signature is available again after the nested argument list.

Missing loaded definitions are represented explicitly as nullable results in
both sources. Carrier selection dispatches directly to signature construction,
avoiding partially initialized routing state. These local cleanups preserve the
public signature-help API and do not execute macros. Native hosting must supply
compatible resolution/construction services separately from the output target.


### Macro-lowering syntax helpers

`MacroLoweringSyntax` separates syntax-only source rewriting from semantic macro
analysis. Both C# and Raven implementations preserve attribute recognition,
namespace composition, generated-name reservation, type-parameter token erasure,
string escaping, capability forwarding, target binding and contribution rewriting.
Contributions are replaced from right to left so earlier authored spans remain
valid; terminal `expand` contributions retain their result-building return.
The internal contribution descriptor remains a readonly record struct.

`MacroLowering` currently supplies semantic parameter and result-type analysis
and calls these helpers. Its existing alias/carrier entry points remain available
to compiler callers. The extraction preserves generated source; it does not
replace the remaining semantic lowering or establish native macro execution.

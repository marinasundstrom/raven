# Compiler API performance guidance

Raven's compiler API is Roslyn-like: `Compilation`, `SyntaxTree`, `SemanticModel`,
symbols, diagnostics, and operations are the public boundary for analyzers, source
generators, refactorings, and language-server features. These APIs are safe to
use, but some calls intentionally widen the amount of compiler work. Use the
narrowest API that answers the question.

The compiler's live-editing architecture connects compiler-owned semantic
state, workspace analyzer scheduling, and language-server request lanes.

This is especially important for code that runs repeatedly while the user types,
or for generators and analyzers that visit many nodes.

## Comparing the compiler implementations

See the [January 2027 measurements and parity results](compiler-rebuild.md).

The performance goal is for the Raven-written compiler to rebuild itself
about as fast as the C# implementation builds the same Raven sources. Compare
elapsed time, CPU time and peak memory for identical work. A driver build
with analyzers and a direct API self-build measure different workloads.

Use the two Debug parity binaries and one unchanged `inputs.json` from the
[bootstrap procedure](../architecture/bootstrap-procedure.md#rebuild-the-compiler-library-with-itself-net-only).
Keep the checkout, generated files and targeting pack fixed. The manifest
contains paths, so archiving it alone does not freeze its inputs.

Set `run` to the self-build directory. Use Python 3.9 or later.

```bash
python3 scripts/benchmark-compiler-self-build.py "$run/inputs.json" --rounds 2
```

The default is one pair. Use `--raven-first` to start with Raven. Each round
reverses the order. The script runs fresh processes sequentially, checks
the compiler copies and verifies the input content hash after each run.
Both hosts use portable async, embed core types, include resources and emit
to memory before writing a new file. Use an idle machine for comparisons.

Each directory under `artifacts/compiler-parity/benchmark.*` includes the
manifest, environment and compiler hashes, emitted libraries and
`summary.json`. The ratio divides median Raven process time by median C#
process time. A ratio of 1 means equal elapsed time. The summary includes
process startup, compiler-only elapsed and CPU seconds, managed bytes
allocated across threads, peak working set and full binding passes.
On macOS and Linux, child resource usage supplies peak RSS and separate
user and system CPU time. Use the summary for these values because .NET
can report zero peak working set on macOS.

Parsing includes file reads. Setup includes creating references and the
compilation. Binding and emission share one timer around `Emit` because
binding is lazy. Output time includes writing and flushing the image.
Keep the [incremental benchmark](../../../tools/IncrementalDiagnosticsProbe/README.md)
and parity tests separate. Successful emission does not verify behavior.

## Named type lookups during analyzer runs

The Raven-written compiler took 8,688 seconds to compile in a Debug .NET 11
parity run. Stack samples during unused-import analysis showed
`GetSymbolInfo` walking the entire file in `TryLookupAvailableNamedType`
and probing metadata through `PENamespaceSymbol.LookupType`. Later samples
showed operation analysis and emission. These samples identify work to measure
but cannot assign a fraction of the build time to any one phase.

After a declared-symbol miss, each semantic model now indexes local type
declarations by ordinal name on first use. Multiple candidates retain source
order. Arity, binding and import fallback are evaluated for each query. The
index contains syntax only, so a failed binding cannot poison a later query.
A new model builds its own index. Analyzers continue to call `GetSymbolInfo`.

### Focused measurement

Use a fresh .NET 11 library compilation with targeting-pack references and
one file importing `System.*` and `System.Text.*`. In a class named `Example`,
repeat the following method with distinct names from `Read0` to `Read239`.

```raven
func Read0(value: String) -> String => String.Concat(value, value)
```

Measure each workload in a separate process with the Debug C# compiler.
Warm up with five methods, then cycle through 40, 120 and 240 methods
three times. Before measurement parse the tree and check syntax diagnostics.
For the symbol workload, collect all `IdentifierNameSyntax` nodes spelled
`String` before timing. Query each once. For the analyzer workload, materialize
`new UnusedImportDirectiveAnalyzer().Analyze(compilation, tree)` without
requesting semantic diagnostics first. Record elapsed time and the delta of
`GC.GetTotalAllocatedBytes(true)`. The table shows medians at 240 methods
against the pre-change compiler. MB uses decimal units.

| Workload | Allocated before | Allocated after | Elapsed before | Elapsed after |
| --- | ---: | ---: | ---: | ---: |
| 720 symbol queries | 2,456 MB | 986 MB | 3.07 s | 1.80 s |
| Unused imports | 2,304 MB | 1,569 MB | 4.77 s | 3.20 s |

Both versions resolved all 720 identifiers and reported one unused import.
Wall times varied substantially under concurrent builds. These results cover
the synthetic workloads only. Measure repeated reflection misses and the
operation traversal separately before estimating full bootstrap savings.

## Mixed arities in metadata namespaces

A simple name such as `Action` may denote many declarations. Once two
different arities are visible, only zero-arity types can win simple lookup.
Both implementations discard nonzero arities at that point. Same-arity
ties still go through candidate selection. Selection remains live for
each lookup, including after late registrations. An explicit generic
lookup still has access to every declaration.

For the .NET 11 probe, resolve `System.String` in a library compilation
with the targeting pack, take its containing PE namespace and materialize
all 282 members. Call `LookupType` 20,000 times per round for each of
`String`, `NotARealName` and `Action`, checking identity against the first
lookup. Measure current-thread allocations and elapsed time. Discard round
zero and report the median of the next five rounds in separate processes
for each version. The 40-byte timer is included.

| Action lookup | Before | After | Allocated before | Allocated after |
| --- | ---: | ---: | ---: | ---: |
| C# | 1,090.74 ms | 64.18 ms | 865,120,040 B | 40 B |
| Raven | 542.17 ms | 38.32 ms | 863,360,040 B | 40 B |

[Raw rounds](namespace-arity-measurements.csv) also show unchanged
allocations for single declarations and missing names. Machine load
varied, so use allocation counts as the primary evidence. This probe
does not measure whole-build savings or eliminate the namespace scan.

## Repeated PE namespace misses

A selective load already constructs the qualified name to probe for a
child namespace. Both compilers now retain that spelling instead of just
marking the simple name as loaded. After a full load, fallback names are
created on demand. The namespace can retain an entry per distinct probe
for its lifetime. Only the name is reused. Each lookup still checks for
late registrations, current declaration selection and assembly fallback.
A failed load remains retryable.

Repeating the mixed-arity probe above on .NET 11, 20,000 warmed misses
allocated 1,280,040 bytes before and 40 bytes after in C#, and 2,080,040
bytes before and 40 bytes after in Raven. The timer accounts for 40 bytes.
See [raw measurements](namespace-lookup-measurements.csv). The baseline
is `1923de8ba` and `names` includes the qualified name change.

## Indexing PE namespace members

After the first named query with at least two registered members, an ordinal index
maps each name to its members in registration order. Late registrations
update the same index under the member lock. Types and namespaces register
after initializing the fields used by `Name`. Whole-namespace enumeration
still uses the original ordered list. Named queries evaluate selection
against the current provider, including when a type and child namespace
share a name. The index retains an additional list per distinct member name.

The `indexed` rows in the [lookup probe](namespace-lookup-measurements.csv)
include this change. A second [scan probe](namespace-scan-measurements.csv)
ran the indexed version first, then `162e787d9`, using the same 282-member
namespace and the same round sizes. Each round checks the lookup result
against the materialized members. Missing queries cycle through 32 names
from `Absent0` to `Absent31`. Values are median milliseconds for 20,000
queries after one warmup round.

| Query | C# before | C# indexed | Raven before | Raven indexed |
| --- | ---: | ---: | ---: | ---: |
| `LookupType`, alternating misses | 71.01 | 9.87 | 18.48 | 11.49 |
| `LookupType("String")` | 59.71 | 2.39 | 13.49 | 3.57 |
| `LookupNamespace("Collections")` | 48.56 | 1.95 | 6.82 | 2.76 |
| `IsMemberDefined("String")` | 1.52 | 2.21 | 1.99 | 2.64 |
| `GetMembers`, alternating misses | 48.52 | 1.84 | 9.74 | 2.22 |

The early-exit definition query was slower by about 35 ns per call.
First-round allocations for alternating misses rose from 48,584 bytes
to 125,384 in C# and 92,480 in Raven. Subsequent rounds for every query
allocated only the 40-byte timer. The first round includes setup and
cannot isolate retained index size. These results measure lookup cost
and do not establish an end-to-end build speedup.

### Incremental cross-check

The 32-file incremental diagnostics probe compared `1923de8ba` with both
changes applied. All 24 correctness checks passed in each run. See the
[normal](incremental-diagnostics/namespace-lookup/normal/rounds.csv) and
[reverse](incremental-diagnostics/namespace-lookup/reverse/rounds.csv)
orders. The six cases include cached queries, syntax, trivia, method
bodies, unresolved names and an API rename. Edit latency varied by run.
For example, the C# body edit rose from 5.06 to 5.79 ms in the first
run and from 5.04 to 5.09 ms in reverse order. No general improvement
in edit latency is established.

The unknown-name edit consistently allocated about 23 KB more in C# and
28 KB more in Raven per edit, under 1% in both. The API rename added
about 17 KB and 10 KB respectively. The follow-up below measures index construction during these edits.

### Namespace setup and release checkpoint

Temporary instrumentation in the C# compiler at `33b5ba182` counted 580
index constructions in the 32-file unknown-name replay including warmup.
550 started with one registered member and 30 with two. The trivia replay
created none. Both implementations now check the name directly when only
one member is present. A later registration promotes the namespace on its
next named lookup. Larger indexes start with capacity for the current
members. Multiple arities can share a key, so capacity can exceed key count.

In the [282-member scan](incremental-diagnostics/namespace-setup/scan.csv),
first-round allocations for alternating misses fell from 87,648 to 73,672
bytes in C# and from 129,320 to 78,504 in Raven. The first round includes
warmup. The `indexed` rows use the previous implementation and `compact`
uses the singleton check and initial capacity.

For the 32-file edit probe, both [normal](incremental-diagnostics/namespace-setup/normal/rounds.csv)
and [reverse](incremental-diagnostics/namespace-setup/reverse/rounds.csv)
orders passed all 16 checks each. Median allocated bytes per unknown-name
edit fell by 14,892 and 16,204 in C# and 14,336 and 15,312 in Raven.
No general latency improvement is established. C# unknown-name latency
rose from 9.91 to 10.41 ms and 10.37 to 12.40 ms. Raven measured 7.89 to
7.58 ms and 7.27 to 8.06 ms. The machine was under memory pressure.
In one Raven API rename run, 47.29 ms elapsed with 13.63 ms of CPU time.
Recheck latency on an idle host before attributing these changes to index
setup. The 603-test selection and a separate overlapping 124-test selection
passed against both implementations on .NET 11.

After release, profile repeated child traversal during documentation
lookup and local macro classification. The baseline C# trivia trace
(32 files, five rounds of 20 edits plus warmup) sampled child list items
and arrays under `GetLeadingTrivia` and `GetTopLevelMacroDeclarations`.
Check whether declarations without leading trivia can skip documentation
traversal and whether unchanged syntax trees can reuse classification.
Preserve documentation attachment and projection identity across edits.

## Reflection misses during binding

A PE module remembers an unsuccessful `Assembly.GetType` probe in its existing
assembly identity and metadata name table. A concrete type can replace the
missing entry. Namespace checks and declaration selection still run. Dynamic
assemblies can define types after a lookup, so misses there remain uncached.
This covers reflection-backed references. Native metadata readers have their
own lookup policy.

In a Debug .NET 11 compilation, take the containing namespace of the special
type `System_String` and call `LookupType` with `missing0` through `missing31`
in rotation. After 500 warmup calls, the median of three 50,000-call rounds
fell from 139.5 ms and 32.15 MB allocated to 23.8 ms and 2.80 MB. This
measures repeated misses. Distinct misses retain a key per module for its
lifetime, so measure retained memory separately on large compilations.

## Invocation analyzer traversal

When an analyzer registers only for invocation operations, the operation
enumerator skips roots directly under import directives, type annotations
and return type clauses. Asking for an operation on these names can trigger
binding even though they cannot contribute a call. Mixed registrations still
visit them, including requests for invalid operations. Executable expressions
retain the same preorder traversal and duplicate checks.

To measure the workspace case, use the .NET 11 setup above with just
`import System.*` and 80 methods in the following form, numbered from zero.

```raven
func Read0(value: String, a: String, b: String, c: String) -> String => value.Trim().Trim()
```

For each fresh compilation, finish `GetDiagnostics()` before timing
`new UnsafeUnwrapAnalyzer().Analyze(compilation, tree).ToArray()`. This matches
the workspace's ordering. Both builds include the reflection miss cache.
Run the old and new builds in order, then reverse the order. Each process
warms up with three methods and measures three 80-method compilations.

| Debug C# implementation | Median elapsed | Median allocated |
| --- | ---: | ---: |
| Before filtering roots | 13.7 ms | 8.03 MB |
| After filtering roots | 7.8 ms | 3.65 MB |

Both returned zero diagnostics. In a separate cold run with 60 single-parameter
methods and no prior semantic diagnostics, allocations fell from 62.96 MB to
61.57 MB while median time rose from 510 to 771 ms in three samples. Repeating
the cold workload in both orders without a preceding metadata benchmark gave
medians of 571 ms before and 577 ms after across six samples per version.
The ranges overlapped substantially. These results establish no clear cold
latency change. See the [full rebuild measurements](compiler-rebuild.md).

## Known method-group lookup

Once binding identifies a method group, collecting its overloads skips the final
lexical type search: that result could only be a type and would be discarded.
Ordinary symbol lookup still includes lexical types. Imports, local/static scope
boundaries, inherited members, namespace/global members and overload filtering
retain their existing order. Method/type lookup identity keys remain distinct.

This is a local shared-binder optimization, not a new cache or a general method-only
lookup implementation. It does not change target policy or metadata reader/writer
contracts. Repeated-call allocation probes are evidence for this path only; they
do not establish an end-to-end compiler speedup. Preserve this optimization in both
binders.

## General rules

- Start with syntax. Use `SyntaxKind`, node shape, names, modifiers, and trivia
  to reject most candidates before asking semantic questions.
- Register analyzer actions narrowly and let the workspace/analyzer driver own
  traversal, caching, and invalidation. A cold pass may walk a document once;
  after edits the driver should be free to rerun only invalidated syntax or
  symbol scopes.
- Reuse the `SemanticModel` supplied by the current analyzer, document, or
  generator context. Raven caches per-tree semantic models, but asking for a
  model is still a semantic boundary and may force compilation setup.
- Query semantics at the smallest useful node. Prefer one semantic query on the
  declaration, invocation, member access, or type syntax that matters over many
  queries on all descendants.
- Do not query broad diagnostics from inside analyzers, code fixes, refactorings,
  or other live-tooling callbacks unless that callback was explicitly created to
  compute diagnostics. Syntax diagnostics are acceptable as a malformed-source
  guard; semantic diagnostics can force binding and analyzer execution.
- Cache results for the duration of the current pass. Metadata symbols,
  frequently used special types, and expensive per-declaration answers should
  usually be computed once.
- Keep generated syntax deterministic and incremental-friendly. Do not rebuild a
  compilation or reparse unchanged generated text just to inspect data that is
  already available from symbols or syntax.
- Thread through `CancellationToken` where the API accepts it. Live tooling
  should be able to abandon stale work quickly.
- Keep analyzers stateless. Do not store mutable semantic results in analyzer
  instance fields or static fields; keep per-run state local to callbacks or
  future explicit start-analysis contexts.
- Compare symbols with `SymbolEqualityComparer.Default`. Equivalent symbols can
  be returned as different object instances from lazy binding, diagnostic
  binding, operations, metadata loading, or later incremental snapshots.

## Expensive operations and alternatives

| Instead of | Prefer | Why |
| --- | --- | --- |
| Calling `Compilation.Create`, `AddSyntaxTrees`, `AddReferences`, or `WithAssemblyName` repeatedly inside an analyzer or generator loop. | Build or update the compilation once per project snapshot, then reuse that instance for all queries in the pass. | Compilations are immutable. A new compilation can reuse some state, but it still creates a new semantic universe and can bypass work already done for the current snapshot. |
| Calling `compilation.GetSemanticModel(tree)` from every visited node. | Capture the model once per syntax tree, or use the model passed by the analyzer/refactoring/document context. | Raven caches semantic models by tree, unlike Roslyn's `GetSemanticModel` wording of returning a new model, but the call still crosses into compilation setup and obscures where semantic work is paid. |
| Calling `Compilation.GetDiagnostics()` to decide whether a node is interesting. | Use syntax filters first; if diagnostics are truly needed, ask for diagnostics at the current analysis boundary once. | Full compilation diagnostics walks syntax trees, binds semantic diagnostics, consults macro and entry-point diagnostics, applies suppression, and sorts results. |
| Calling `Compilation.GetDiagnostics(tree)` repeatedly for the same tree. | Compute it once per tree and reuse the immutable result, or use `SyntaxTree.GetDiagnostics()` when parser diagnostics are all you need. | Tree diagnostics still bind that tree's semantic model and include compilation-level diagnostics that belong to the tree. |
| Calling `SemanticModel.GetDiagnostics()` from a per-node callback. | Use targeted `GetSymbolInfo`, `GetTypeInfo`, `GetDeclaredSymbol`, or `GetOperation` calls for the node being analyzed. | Semantic diagnostics intentionally complete diagnostic binding for the tree; that is broader than most node-level checks need. |
| Calling workspace diagnostic APIs from a code-fix provider to discover other diagnostics. | Use the diagnostics supplied by the code-fix context, or let the LSP/workspace diagnostic lane compute diagnostics separately. | Code actions run interactively and should not trigger analyzer or compiler diagnostic recomputation. |
| Calling `Compilation.Emit(...)` or using emit-only behavior as an analysis shortcut. | Query symbols, operations, diagnostics, or metadata shape directly. | Emit first ensures setup and diagnostics, then runs code generation. It is a build step, not a cheap semantic query. |
| Calling `GetEntryPoint()` or entry-point diagnostics from general analyzers. | Inspect top-level declarations or method symbols only if your rule is actually about entry-point shape. | Entry-point resolution can require cross-tree program-shape checks that are unrelated to ordinary node analysis. |
| Calling `SemanticModel.GetOperation(node)` for every statement or expression in a file. | Use syntax to select likely candidates, then call `GetOperation` on the topmost relevant statement or expression. | `GetOperation` may complete diagnostic binding before creating and caching the operation view. It is useful, but it is heavier than syntax and many simple symbol/type queries. |
| Calling `GetSymbolInfo` or `GetTypeInfo` on every identifier while searching for one pattern. | Filter by syntax kind and token text first; query the containing invocation, member access, assignment, pattern, or declaration once. | Symbol and type queries can bind expressions, run overload resolution, infer target types, and populate caches. |
| Calling `GetDeclaredSymbol` for every declaration in every tree before applying a rule. | Apply syntax filters first, then get the declared symbol only for matching declarations. | Declaration symbols are cheaper than full expression binding, but they still require declaration tables and member signatures to be available. |
| Walking `compilation.SyntaxTrees.SelectMany(t => t.GetRoot().DescendantNodes())` for each generated file or analyzer rule. | Use targeted syntax registration/provider-style filtering, or maintain incremental candidate sets keyed by syntax tree. | Whole-compilation syntax walks multiply quickly across rules and edits. Syntax is cheap relative to binding, but not free at solution scale. |
| Repeatedly calling `GetTypeByMetadataName` or resolving the same special type inside a per-node loop. | Resolve well-known symbols once per pass and compare with `SymbolEqualityComparer.Default`. | Metadata lookup is cached, but repeated string-based lookup still adds noise and makes the hot path harder to reason about. |
| Comparing symbols by display string, metadata-name string, or reference identity. | Use `SymbolEqualityComparer.Default` unless the API documents a different comparer. | String formatting can allocate and can hide generic/nullability distinctions. Reference equality can fail across equivalent constructed or reused symbols. |
| Generating source by inspecting formatted source text from semantic nodes. | Generate from syntax facts and symbol facts, then format the generated output once. | Converting semantic answers back into source text usually forces extra formatting, display-string, or traversal work. |

## Common scenarios

### Find declarations with a specific name

Do a syntax pass first:

```raven
for candidate in root.DescendantNodes().OfType<MethodDeclarationSyntax>() {
    if (candidate.Identifier.Text != "Configure")
        continue

    let symbol = semanticModel.GetDeclaredSymbol(candidate)
    // Inspect symbol only after the cheap name test passes.
}
```

Avoid resolving every method symbol and then filtering by `symbol.Name`.

### Find calls to a specific method

Filter by invocation shape and textual name first, then ask for the invoked
symbol:

```raven
if let invocation: InvocationExpressionSyntax = node {
    if let memberAccess: MemberAccessExpressionSyntax = invocation.Expression {
        if memberAccess.Name.Identifier.Text == "Add" {
            let method = semanticModel.GetSymbolInfo(invocation).Symbol as MethodSymbol
            // Compare containing type and method identity here.
        }
    }
}
```

Avoid calling `GetSymbolInfo` for every identifier named `Add`; the invocation is
the semantic unit that owns overload resolution.

### Check a type relationship

Resolve the well-known target type once:

```raven
let disposableType = compilation.GetTypeByMetadataName("System.IDisposable")

// Later, inside the filtered analysis path:
if disposableType is not null &&
    SemanticFacts.ImplementsInterface(type, disposableType, SymbolEqualityComparer.Default) {
    // Report or generate.
}
```

Avoid repeated metadata lookups and string comparisons against
`type.ToDisplayString()`.

### Generate code from source symbols

Collect a compact model from syntax and symbols, then generate from that model:

```raven
let declaration = GeneratedMember(
    ContainingType: typeSymbol,
    Name: methodSymbol.Name,
    ReturnType: methodSymbol.ReturnType)
```

Avoid keeping syntax nodes, semantic models, or compilations in long-lived
generator state. Keep only stable, comparable data needed for the generated
output.

## API owner expectations

Consumers should avoid broad compiler work in hot paths, but Raven API owners
should still keep the public compiler API responsible for correctness and cache
selection. Do not expose cache-specific or incremental-state helper APIs to
analyzers, source generators, refactorings, completion, hover, or LSP code.

If a public API such as `GetTypeInfo`, `GetSymbolInfo`, `GetDeclaredSymbol`, or
`GetOperation` is too expensive for an important live-tooling scenario, improve
that API's implementation or add a Roslyn-like public abstraction that preserves
the semantic boundary.

## Text processing allocations

Source edits concatenate spans of the immutable source into the new snapshot's
string, avoiding intermediate prefix and suffix strings. Multiline literal
indentation trimming appends spans to the value builder without materializing
each line. Identifier and keyword scanning materializes and interns token text
once, then reuses it for classification and token construction.

These are compiler-host optimizations shared by main and `codex/neoclr`.
Public API signatures, snapshot ownership, token values, newline handling,
Runtime Contract configuration, and emitted metadata are unchanged. No source
buffer slices are retained in syntax tokens.

The allocation probe in `tools/CompilerTextAllocationProbe` measures complete
`SourceText.WithChange` and `SyntaxTree.ParseText` calls. It preconstructs inputs,
warms each workload for 100 operations, then reports thread-local allocated bytes
per operation for three batches of 500 operations. Repeated inputs also warm
string interning; the figures do not describe cold unique-input retention.
Build the compiler first, then run the probe against that configuration:

```sh
dotnet build src/Raven.CodeAnalysis/Raven.CodeAnalysis.csproj -f net11.0 -c Debug --property WarningLevel=0
dotnet run --project tools/CompilerTextAllocationProbe -c Release -p:CompilerConfiguration=Debug
```

Use the same SDK, compiler configuration, probe and inputs before and after a
change. Debug parser measurements include debug/instrumentation overhead; do
not extrapolate their percentages to Release compilation or execution on a
target runtime. This probe measures allocations, not elapsed-time speedup.

### Measurement on 2026-10-26

Measured with SDK `11.0.100-rc.1.26425.128`, a Release probe and Debug/net11.0
compiler assemblies. Values below are median bytes allocated per operation
across the three batches (integer bytes/op). Baselines were main `f8a27dd82`
and `codex/neoclr` `aa7406718`; after measurements include the changes described
above. The edit workload replaces one character in a 55,296-character source.

| Workload | main before | main after | neoCLR branch before | neoCLR branch after | Reduction |
| --- | ---: | ---: | ---: | ---: | ---: |
| Mid-file source edit | 254,424 | 143,784 | 254,424 | 143,784 | 43.49% |
| Parse 256 identifier declarations | 2,925,109 | 2,826,176 | 2,925,203 | 2,826,267 | 3.38% |
| Parse 256 indented string lines | 692,578 | 653,095 | 692,601 | 653,117 | 5.70% |

The first post-change identifier batch varied slightly (up to 2,828,175 bytes/op);
subsequent batches stabilized at the table values. Inputs and measured API calls
were identical before and after.

Validation on each branch: 120 focused tests passed before the changes and 131
passed afterward, covering source text, lexing, string literals and interpolation.
The 11 added cases check edit boundaries/snapshot preservation and six newline
forms with matching and nonmatching indentation. Compiler builds passed for
net10.0 and net11.0; tests and allocation measurements ran on .NET 11. These
results do not establish execution on neoCLR, .NET Framework or NanoFramework.

## Workspace syntax diagnostics

On 2026-12-29, the first syntax query for a valid file in a 32-file project
allocated **99% less** in C# after the workspace stopped building the project
compilation for that query. The first implementation increased allocations
on repeated queries for a malformed file from 512 to 1,128 bytes. Reusing
default options and tree-local pragma information and skipping sorting for
a single diagnostic brought that down to **64 bytes**. The same fix reduced
the Raven component's allocations from **1,232 to 88 bytes**. A cached valid
query still allocated 24 bytes in Raven. Its cause has yet to be isolated.

Each cell gives median **bytes per query** followed by median **microseconds**
in parentheses. Compare revisions within one implementation. The first row
predates the syntax-only path introduced in `44787a967`. Raven had no equivalent
workspace query at that baseline. [Raw measurements](workspace-syntax-measurements.csv)
include all rounds.

| Implementation and revision | First valid | First malformed | Cached valid | Cached malformed |
| --- | ---: | ---: | ---: | ---: |
| C# `281dd5325` | 1,470,220 (2,720.787) | 1,494,060 (2,798.042) | 272 (0.956) | 512 (1.375) |
| C# `e4183b7f6` | 14,504 (37.079) | 27,240 (61.700) | 0 (0.323) | 1,128 (1.328) |
| C# `44103d102` | 14,504 (38.938) | 26,176 (60.587) | 0 (0.327) | 64 (0.495) |
| Raven `e4183b7f6` | 11,520 (16.067) | 24,144 (28.371) | 24 (0.142) | 1,232 (0.861) |
| Raven `44103d102` | 11,520 (15.825) | 23,000 (27.337) | 24 (0.143) | 88 (0.239) |

### Repeating the measurement

Build each compiler separately. From the checkout containing the probe, point
`CompilerPath` at the chosen C# Debug/net11.0 assembly.

```sh
dotnet build tools/CompilerTextAllocationProbe -c Release -p:WarningLevel=0 \
  -p:CompilerPath="$PWD/src/Raven.CodeAnalysis/bin/Debug/net11.0/Raven.CodeAnalysis.dll"
DOTNET_PROCESSOR_COUNT=2 DOTNET_gcServer=0 DOTNET_TieredCompilation=0 \
  dotnet tools/CompilerTextAllocationProbe/bin/Release/net11.0/CompilerTextAllocationProbe.dll --workspace-syntax
```

The recorded run used an Apple M1, arm64, .NET SDK 11.0.100 and runtime
11.0.0. Each implementation used the same Release probe source across
revisions. For Raven, the probe referenced the 45-source workspace component
and the self-built library from `0b8c9fe37`. As in the parity tests, duplicate
workspace definitions were excluded from the compile-time reference and the
unmodified library was loaded at runtime. This measures a component, not a
fresh self-build of the complete library.

- Prebuild an open project with 31 unrelated classes and one valid or malformed
  document. Check that `GetDocumentSyntaxDiagnostics` returns diagnostics only
  for the malformed input. Project setup and forced collections are outside
  the measured interval.
- Warm each input with 10 fresh workspaces and 250 queries on a reused workspace.
  Each of seven rounds measures 12 first queries on distinct workspaces and
  2,000 queries on the reused workspace. A first query has a warm process.
- Run all five configurations in table order, then reverse order in fresh
  processes. Take the median of 14 batch averages per cell. The probe divides
  current-thread allocated bytes by batch size using integer division.
  Timings use `Stopwatch` and are indicative under concurrent machine load.

All 8,337 shared cases passed on both implementations on .NET 11. These
measurements do not establish end-to-end compile times or native neoCLR
performance.

## Post-bootstrap incremental diagnostics

On 2026-12-30 we replayed [the pricing and invoice edits](../../../tools/IncrementalDiagnosticsProbe/README.md)
on .NET 11.0.0, SDK 11.0.100, Apple M1, macOS arm64. The C# seed
(Debug) and the self-built Raven library compile Raven source. Roslyn 5.9.0
compiles equivalent C# source. The Roslyn package, language semantics and
document APIs differ, so use it as an editor workload reference. These are
compiler measurements. They exclude LSP scheduling and publication, CLI
startup, analyzers and neoCLR execution.

The baseline binaries came from the integrated bootstrap at `033f4ed77`.
Compiler sources were unchanged through the branch point at `1c710c192`.
The updated libraries include lazy macro caches (`7ee780df2`), reuse of
explicit .NET metadata images within a validated session (`dff70ca0f`)
and missing operand diagnostics (`439dffb37`). The existing Raven host
rebuilt the updated Raven sources. See the [matrix inputs](incremental-diagnostics/matrix/inputs.json)
and [comparison inputs](incremental-diagnostics/comparison/inputs.json)
for binary and reference hashes. The probe revision was `2722c045f`.

### Correctness before timing

An unfinished `return units *` before a closing brace originally passed
syntax checks on both a fresh parse and an incremental edit. Comparing
those paths alone would have missed the bug. The explicit expectation
of `RAV1000` stopped the old seed before timing. The before/after comparison
therefore uses only a valid method body edit, alternating the multiplier
between two and three.

Both implementations passed the same 1,516 focused .NET tests with
matching names and outcomes, including parser, incremental reuse, macro,
metadata and diagnostics coverage. The [36 checks](incremental-diagnostics/matrix/checks.jsonl)
cover six workloads at two sizes on three compilers. Each checked the
original, edited and repaired states against fresh compilations and
expected diagnostics, emission and execution where valid. Both Raven
libraries agreed, including the diagnostic in the unchanged caller.

### Cost per operation

Each entry is the median of five round averages after six warmup operations
in a separate Release probe process per compiler, size and case. A round
has six alternating edits or 500 cached queries. The probe used workstation
GC, four logical processors and disabled tiered compilation. Timings include
the edit, workspace update where applicable, query and diagnostic check.
Fresh verification, execution and forced collections were outside timing.

For 32 files, each cell shows **wall ms / process CPU ms / allocated bytes**
per operation across all managed threads. See [all rounds at both sizes](incremental-diagnostics/matrix/rounds.csv).

| Workload | C# seed | Self-built Raven | Roslyn |
|---|---:|---:|---:|
| Cached query | 0.0047 / 0.0049 / 936 | 0.0043 / 0.0045 / 1,144 | 0.0105 / 0.0175 / 3,740 |
| Syntax error | 0.233 / 0.251 / 112,567 | 0.132 / 0.149 / 98,339 | 0.060 / 0.132 / 19,512 |
| Add a space | 31.94 / 31.67 / 16,018,065 | 29.21 / 29.16 / 16,044,081 | 0.378 / 0.613 / 81,103 |
| Change multiplier | 32.85 / 32.78 / 17,691,081 | 31.82 / 31.66 / 17,752,169 | 0.418 / 0.643 / 81,040 |
| Unknown name | 37.57 / 37.20 / 18,798,180 | 38.83 / 38.06 / 18,864,891 | 0.427 / 0.641 / 83,620 |
| Rename method | 37.08 / 36.90 / 19,259,648 | 36.58 / 36.41 / 19,472,491 | 0.379 / 0.563 / 85,761 |

A cached result is cheap. Adding just one space still allocated about
16 MB even though both Raven implementations recorded zero binding passes.
Each multiplier and unknown-name edit recorded one incremental pass,
while renaming the method recorded a full pass. Binding counters alone
cannot tell us whether interactive requests are cheap.

Across 30 multiplier edits the post-collection managed heap grew by 960
bytes in each Raven process. Working set grew by 5.3 MB for the seed and
3.2 MB for the self-build. These short runs measure allocation pressure
and endpoint differences. They cannot establish long-term retention.

### Baseline comparison

We ran the same body workload in [baseline-first order](incremental-diagnostics/comparison/rounds.csv)
within each implementation, then [reversed the compiler order](incremental-diagnostics/reverse/rounds.csv).
Both runs showed about 7.95 MB less allocation per edit at 32 files and
7.92 MB less at two files. MB here means one million bytes.

| 32 files | MB before → after | Wall ms before → after | Reverse order wall ms before → after |
|---|---:|---:|---:|
| Seed | 25.64 → 17.69 | 45.80 → 33.29 | 40.20 → 32.03 |
| Self-built | 25.71 → 17.75 | 36.58 → 32.35 | 38.92 → 30.04 |

The allocation reduction of about 31% reproduced in both orders. Other
builds and background services were active. The two-file seed baseline
varied from 84.36 to 37.30 ms between runs. Treat the lower median
latencies as directional evidence until repeated on an isolated machine.

### Isolating macro cache costs

A separate [allocation probe](incremental-diagnostics/macro-allocations.csv)
used 32 one-method classes without macros and the same reference pack.
After compilation diagnostics, it warmed each action 50 times and measured
current-thread bytes across seven rounds of 500 calls. The C# comparison
stopped at `7ee780df2` (`seed-lazy`). The self-built comparison includes
all three fixes. Median bytes per call were as follows.

| Action | Seed before | Seed after | Self before | Self after |
|---|---:|---:|---:|---:|
| Create a transient semantic model | 22,024 | 20,856 | 22,016 | 20,848 |
| Get cached model diagnostics | 200 | 136 | 200 | 136 |
| Get observed macro paths across the compilation | 4,984 | 376 | 10,184 | 456 |
| Get compilation diagnostics | 7,256 | 5,208 | 8,160 | 6,112 |

The compilation still collects results across trees. The shared regression
test measures the narrower operation on one warmed model, which allocated
zero bytes across 1,000 observations in both implementations.

### Locating the runtime assembly scans

Two separate C# seed allocation traces of the 32-file body case included
startup, warmup and five rounds of ten edits. In the baseline, 29.7% of
sampled bytes were attributed to the metadata path load via
`LoadMetadataAssembly`. After the changes, stacks containing
`DotNetHostRuntime.FindLoadedAssembly` accounted for 52.1% of 1.04 GB
sampled, up from 35.5% of 1.49 GB. That is roughly the same absolute volume.
These are inclusive allocation samples from `dotnet-trace --profile gc-verbose`,
not CPU shares. See the [baseline](incremental-diagnostics/before.txt)
and [updated](incremental-diagnostics/after.txt) summaries. The first line
is sampled bytes, followed by allocated types, inclusive frames and call paths.

### Reusing loaded assembly names on .NET

Even a whitespace edit with zero binding passes ran compilation setup.
Each reference lookup scanned loaded assemblies, repeatedly constructing
their reflection identities. Both hosts now remember the simple name on a
weak key for each assembly. The [lookup contract](../metadata-import.md)
preserves load order, framework isolation and collectible contexts.
The shared warm scan test measured zero managed bytes for 1,000 pairs of
hits and misses on a supplied array. Acquiring the array still allocates.

The benchmark isolates the change against the pre-rebase `417c9011b`
sources. The inputs exclude the subsequent desktop and repeatability fixes.
Use the [probe](../../../tools/IncrementalDiagnosticsProbe/README.md) with
`--no-roslyn --cases trivia body` and the four libraries recorded in the
[input manifest](incremental-diagnostics/assembly-lookup/normal/inputs.json).
The seed is the C# implementation and self is the Raven-built library.
The `old-` prefix identifies the baseline. Both use the same 176 references.
Figures are medians of five rounds of six edits after warmup. MB denotes
one million allocated bytes per operation.

| 32 files | Compiler | Allocated MB before → after | Wall ms before → after | CPU ms before → after |
| --- | --- | ---: | ---: | ---: |
| Trivia | C# | 16.02 → 6.61 | 32.33 → 21.19 | 32.34 → 21.21 |
| Trivia | Raven | 16.05 → 6.63 | 31.06 → 19.56 | 31.06 → 19.56 |
| Body | C# | 17.69 → 8.28 | 31.65 → 23.07 | 31.66 → 23.09 |
| Body | Raven | 17.76 → 8.34 | 29.65 → 21.14 | 29.67 → 21.15 |

Reversing compiler order for trivia confirmed the roughly 59% allocation
reduction at 32 files. Wall time fell from 29.11 to 20.41 ms for C# and
28.20 to 20.12 ms for Raven in that pass. Both sizes saved about 9.4 MB
per edit. Timing and resident memory depend on machine load. These
measurements cover workspace diagnostics, excluding editor rendering.
All trivia edits recorded zero binding passes. Body edits recorded one
incremental pass apiece. The [first checks](incremental-diagnostics/assembly-lookup/normal/checks.jsonl)
and [reverse checks](incremental-diagnostics/assembly-lookup/reverse/checks.jsonl)
agreed across all four binaries. See the [first rounds](incremental-diagnostics/assembly-lookup/normal/rounds.csv)
and [reverse rounds](incremental-diagnostics/assembly-lookup/reverse/rounds.csv)
for both project sizes, retained bytes and resident memory.

The two lookup candidates passed the same 195 focused tests and 657
neoCLR-targeted tests on .NET 11. Both emitted identical native consumer
images against an existing System.Runtime. The consumer verified and
returned 42 on the neoCLR interpreter and JIT.

### Reusing plugin marker checks on .NET

The [assembly lookup trace](incremental-diagnostics/assembly-lookup/after.txt)
attributed 20.7% of sampled bytes to checking for compiler plugins. Each
setup reopened ordinary references even after the metadata session had
validated and loaded their images. Both compilers now remember successful
negative probes in that session. See the [invalidation rules and file stamp
limitation](../metadata-import.md#reusing-compiler-plugin-marker-checks).

At 32 files, trivia edits allocated about **1.5 MB less per edit** in both
implementations, a reduction of roughly 23%. The reversed order reproduced
that reduction. Body edits saved about 18%. At two files, the savings
remained close to 1.5 MB. Each project used the same 176 references.

| 32 files, first run | Compiler | Allocated MB before → after | Wall ms before → after | CPU ms before → after |
| --- | --- | ---: | ---: | ---: |
| Trivia | C# | 6.61 → 5.09 | 25.86 → 18.77 | 25.32 → 18.40 |
| Trivia | Raven | 6.63 → 5.12 | 34.79 → 19.38 | 29.77 → 18.82 |
| Body | C# | 8.30 → 6.78 | 32.56 → 27.56 | 31.57 → 25.72 |
| Body | Raven | 8.34 → 6.84 | 22.36 → 17.92 | 22.34 → 17.93 |

These are medians of five round averages of six edits after warmup, with
decimal MB. Wall times varied with machine load. In reverse order, 32-file
trivia took 21.36 → 15.86 ms for C# and 20.34 → 15.46 ms for Raven.
Use allocation counts for the more reproducible comparison.

The [probe](../../../tools/IncrementalDiagnosticsProbe/README.md) ran with
`--no-roslyn --cases trivia body` and repeated trivia in reverse compiler order.
The [input hashes](incremental-diagnostics/plugin-markers/normal/inputs.json)
identify the candidates (`seed`, `self`) and baselines. The C# comparison
uses `63fcd1752` (`old-seed`). The earlier Raven binary (`old-self`) comes
from the assembly lookup run and predates the desktop and repeatability
updates. Its paired C# build (`prior-seed`) was included as a control.
The two C# baselines differed by less than 0.02 MB per operation across
both runs. The Raven comparison includes those intervening changes.

All [first-run checks](incremental-diagnostics/plugin-markers/normal/checks.jsonl)
and [reverse checks](incremental-diagnostics/plugin-markers/reverse/checks.jsonl)
agreed on diagnostics and execution. Across [100 first-run rounds](incremental-diagnostics/plugin-markers/normal/rounds.csv)
and [50 reversed rounds](incremental-diagnostics/plugin-markers/reverse/rounds.csv),
trivia edits recorded zero binding passes and body edits one incremental
pass each. Both compilers passed the same 280 focused tests and 658
neoCLR-targeted tests on the .NET host. The warmed session test measured
zero managed allocations for 100 checks of an unmarked image.

A separate C# allocation trace of 32-file trivia with warmup and 50
measured edits sampled 411 MB [before](incremental-diagnostics/plugin-markers/before.txt)
and 326 MB [after](incremental-diagnostics/plugin-markers/after.txt).
Plugin checks accounted for 20.9% of the earlier samples and fell out of
the largest frames.

### Reusing core and reference identities on .NET

Both compilers [reuse successful identity reads](../metadata-import.md#reusing-reference-identities)
when the ordered metadata inputs match. A previous failure before the
selected core still triggers discovery. Each loader registers the paths
with its own host and builds its own symbols.

The [probe](../../../tools/IncrementalDiagnosticsProbe/README.md) replayed
`--no-roslyn --cases trivia body` at two and 32 files with 176 references.
The [manifest](incremental-diagnostics/reference-identities/normal/inputs.json)
records the previous slice (`b627e3cff`, `old-seed` and `old-self`) and the
updated C# and Raven-built libraries (`seed` and `self`). Both baseline
hashes match the preceding plugin marker run. Each number is the median
of five round averages of six edits after warmup. MB is decimal.

| 32 files, first run | Compiler | Allocated MB before → after | Wall ms before → after | CPU ms before → after |
| --- | --- | ---: | ---: | ---: |
| Trivia | C# | 5.09 → 3.13 | 14.31 → 5.06 | 14.34 → 5.10 |
| Trivia | Raven | 5.12 → 3.17 | 14.31 → 4.47 | 14.30 → 4.50 |
| Body | C# | 6.78 → 4.81 | 17.24 → 7.22 | 17.23 → 7.24 |
| Body | Raven | 6.83 → 4.88 | 15.69 → 6.09 | 15.70 → 6.13 |

Both orders saved about 1.95 MB per edit at both sizes. At 32 files this
reduced allocations by about 38% for trivia and 29% for body edits. In
reverse order, 32-file trivia fell from 14.37 to 5.01 ms for C# and
13.64 to 4.57 ms for Raven. The timing covers workspace diagnostics and
excludes editor rendering. See the [first rounds](incremental-diagnostics/reference-identities/normal/rounds.csv)
and [reverse rounds](incremental-diagnostics/reference-identities/reverse/rounds.csv)
for CPU, live memory and resident size.

All [first-run checks](incremental-diagnostics/reference-identities/normal/checks.jsonl)
and [reverse checks](incremental-diagnostics/reference-identities/reverse/checks.jsonl)
agreed across the four binaries. Trivia needed no binding passes and body
edits needed one incremental pass each. Both implementations passed the
same 348 focused tests and 658 neoCLR-targeted tests on the .NET host.

A separate C# trace of 32-file trivia, including warmup and 50 measured
edits, sampled 326 MB [before](incremental-diagnostics/reference-identities/before.txt)
and 216 MB [after](incremental-diagnostics/reference-identities/after.txt).
Core discovery and reference name reads accounted for 18.2% and 16.7%
of the earlier samples. Both dropped out of the largest allocation paths.

### Reusing module references on .NET

Both compilers [reuse complete manifest resolutions](../metadata-import.md#reusing-module-references-on-net)
within a validated metadata session. Each compilation still binds its own
symbols. Attaching a module no longer forces its global namespace or its
four lookup tables into existence.

The [probe](../../../tools/IncrementalDiagnosticsProbe/README.md) replayed
trivia and method body edits at two and 32 files with 176 references on
.NET 11. The [first manifest](incremental-diagnostics/module-references/normal/inputs.json)
and [reverse manifest](incremental-diagnostics/module-references/reverse/inputs.json)
use the same binaries. Baseline hashes for `596b2cf32` match the updated
binaries from the preceding identity run. Values are per edit, using the
median of five round averages of six edits after warmup. MB is decimal.

| 32 files, first run | Compiler | Allocated MB before → after | Wall ms before → after | CPU ms before → after |
| --- | --- | ---: | ---: | ---: |
| Trivia | C# | 3.13 → 1.89 | 4.95 → 3.96 | 4.99 → 3.99 |
| Trivia | Raven | 3.17 → 1.90 | 4.94 → 3.56 | 4.97 → 3.59 |
| Body | C# | 4.81 → 3.88 | 7.26 → 6.47 | 7.30 → 6.51 |
| Body | Raven | 4.87 → 3.91 | 6.81 → 5.29 | 6.83 → 5.33 |

Across the [first rounds](incremental-diagnostics/module-references/normal/rounds.csv)
and [reverse rounds](incremental-diagnostics/module-references/reverse/rounds.csv),
both sizes saved about 1.24–1.27 MB per trivia edit and 0.93–0.96 MB per
body edit. In reverse order, 32-file trivia took 5.25 → 4.10 ms for C#
and 4.69 → 3.60 ms for Raven. The benchmark measures warm workspace
diagnostics. It excludes editor rendering and cold startup. The session
retains an ordered array of assembly references for each complete resolution.

All [first-run checks](incremental-diagnostics/module-references/normal/checks.jsonl)
and [reverse checks](incremental-diagnostics/module-references/reverse/checks.jsonl)
agreed on diagnostics and computed values. Across 160 rounds, trivia
required no binding passes and body changes required one incremental
pass per edit. No full passes occurred in the measured edits.

The C# allocation trace for 32-file trivia, including warmup and 50
measured edits, sampled 216 MB [before](incremental-diagnostics/module-references/before.txt)
and 143 MB [after](incremental-diagnostics/module-references/after.txt).
Module construction accounted for 36.7% of the earlier samples and
dropped out of the largest allocation paths. Runtime registration still
accounted for 21.2% of the later samples.

### Avoiding redundant host assembly enumeration on .NET

Both compilers [scan the current host assemblies](../metadata-import.md)
only when registration has neither a cached assembly nor a known path.
An earlier miss still allows a later in-memory load to succeed.

The [probe](../../../tools/IncrementalDiagnosticsProbe/README.md) measured
warm workspace diagnostics for two and 32 files with 176 references on
.NET 11. The [first manifest](incremental-diagnostics/host-registration/normal/inputs.json)
and [reverse manifest](incremental-diagnostics/host-registration/reverse/inputs.json)
use the same binaries. Baseline hashes for `64308c40b` match the updated
binaries from the module reference run. Values are per edit, using the
median of five round averages of six edits after warmup. MB is decimal.

| 32 files, first run | Compiler | Allocated MB before → after | Wall ms before → after | CPU ms before → after |
| --- | --- | ---: | ---: | ---: |
| Trivia | C# | 1.89 → 1.60 | 4.90 → 3.52 | 4.93 → 3.56 |
| Trivia | Raven | 1.90 → 1.61 | 3.64 → 2.70 | 3.68 → 2.70 |
| Body | C# | 3.88 → 3.57 | 7.64 → 5.21 | 7.62 → 5.24 |
| Body | Raven | 3.91 → 3.62 | 6.31 → 4.08 | 6.27 → 4.11 |

Both the [first rounds](incremental-diagnostics/host-registration/normal/rounds.csv)
and [reverse rounds](incremental-diagnostics/host-registration/reverse/rounds.csv)
saved about 0.30 MB per 32-file trivia edit. In reverse order, wall time
went from 4.61 to 2.94 ms for C# and 3.71 to 2.34 ms for Raven. The size
of the avoided array depends on the number of assemblies in the host.
These measurements exclude editor rendering and cold startup.

The [first checks](incremental-diagnostics/host-registration/normal/checks.jsonl)
and [reverse checks](incremental-diagnostics/host-registration/reverse/checks.jsonl)
agreed on diagnostics and computed values. Across 160 rounds, trivia
required no binding passes and body changes required one incremental
pass per edit. There were no full binding passes during measured edits.

The C# allocation trace for 32-file trivia, including warmup and 50
measured edits, sampled 143 MB [before](incremental-diagnostics/host-registration/before.txt)
and 127 MB [after](incremental-diagnostics/host-registration/after.txt).
Runtime assembly arrays accounted for 9.4% of samples before the change
and dropped out of the largest allocation sources. A remaining area
to investigate is child list construction during syntax token traversal.

## Instrumentation during compiler porting

PerformanceInstrumentation is maintained in C# and Raven, with separate Raven
files for the parent and its seven counter groups. Enabled owners keep independent
counters; Disabled is a reusable no-op owner. Existing conditional recorder/reset
methods retain Conditional("RAVEN_INSTRUMENTATION") metadata, so call-site symbol
selection remains significant. Function-parameter timing retains its existing
nonconditional entry points and runtime enabled check.

Updates retain Interlocked operations and reads retain Volatile.Read. Snapshot
records have value semantics, but a multi-field snapshot is not a transactional
read of all counters. Concurrent reset likewise does not establish a common epoch
across fields or dictionaries. Compare deltas over controlled intervals when a
coherent measurement is needed. Binder keys preserve kind, file path, span and
full span, rather than syntax-node reference identity. Summaries remain diagnostic
views and may observe concurrent changes.

Shared C# tests execute against both implementations, covering disabled paths,
record equality, deltas, concurrent increments, binder keys, resets, summaries and
conditional/readonly metadata. These are compiler-host tests on modern .NET;
native neoCLR atomic/timing APIs remain a future hosting requirement.

## LINQ code fix allocations

On 2026-12-29, applying the RAV9014 fix for `xs.ElementAt(0)` in a
16,447-character file saved **33,566 bytes per edit (4.3%)** in C#.
In the 63-character file the saving was **512 bytes (0.3%)**. These
are median allocated bytes per operation. This probe measures neither
elapsed time nor whole-compiler performance.

| Provider | 63 characters | 16,447 characters |
| --- | ---: | ---: |
| C# original, two edits | 162,218 | 773,372 |
| C# trial, one edit starting before the identifier | 169,708 | 713,934 |
| C# final, one edit starting after the identifier | 161,706 | 739,806 |
| Raven component, final | 158,492 | 666,172 |

The first trial saved more on the large file but regressed on the small
one. Leaving the original method name outside the edit avoided that
regression. An isolated comparison changed only the replacement start
and the matching replacement text. Small-file allocations fell from
169,708 to 161,650 bytes before adding the final name check. The experiment
isolates the effect of the edit range, without identifying which parser
or workspace allocations account for the difference.

[Raw samples](linq-fix-measurements.csv) include three rounds per case.
The first four runs follow the table order. The `isolated-` runs compiled
the provider separately in Debug against one compiler assembly. They
cover the original, the initial trial, a trial reducing token and separator
lookups, and the narrower edit respectively. The lookup trial saved only
480 bytes on the small file and did not resolve the regression.

The C# baseline used the provider from `8c7bafa0d` and the final run used
`66f5caf7d`. Both Debug builds included the in-progress workspace and
event fixes. The intermediate trial was uncommitted. The Raven run used
the 77-source component from the [LINQ port](../architecture/raven-port-progress.md#port-the-linq-error-and-optional-value-fixes-2026-12-29)
with the self-built library at `0b8c9fe37`, using the same reference
arrangement as the workspace syntax probe. There was no prior Raven
provider to benchmark. Compare the C# revisions for the measured change.

Run the Release probe on each .NET 11 compiler assembly. Measurements used
Apple M1 arm64, SDK 11.0.100 and runtime 11.0.0.

```sh
dotnet build tools/CompilerTextAllocationProbe -c Release -p:WarningLevel=0 \
  -p:CompilerPath="$PWD/src/Raven.CodeAnalysis/bin/Debug/net11.0/Raven.CodeAnalysis.dll"
DOTNET_PROCESSOR_COUNT=2 DOTNET_gcServer=0 DOTNET_TieredCompilation=0 \
  dotnet tools/CompilerTextAllocationProbe/bin/Release/net11.0/CompilerTextAllocationProbe.dll --linq-fix
```

The probe supplies the diagnostic, queries the fix and applies it to the
same original solution each time. It checks the resulting text before
warmup. The larger file adds 16,384 characters to a trailing comment.
Each workload warms up for 100 operations, then measures thread-local
allocation over three batches of 500, with forced collections outside
the batches. The 17 shared analyzer and action tests passed in both
implementations on .NET 11.

## Built-in analyzer registration

On .NET 11, registering the 11 default analyzers on a project with one
existing type-based analyzer reference constructed that existing analyzer
**11 times** in the C# implementation at `b828777fd`. Both updated
implementations construct it **once**. The registration pass collects
the concrete types from the existing references on the first eligible
addition and adds each new type to the same set. All built-ins are
sealed. The set belongs to that call and holds no analyzer instances
across project snapshots.

This is a deterministic constructor count, with one registration per
test and no timing or memory measurement. The test resets its counter
after project setup. The original C# run failed with 11 actual calls
against one expected. Both updated implementations passed the same
assertion and the tests for registration order, categories, exclusions
and repeated registration. See the [port validation](../architecture/raven-port-progress.md#register-built-in-analyzers-2026-12-29).

Run the shared test in each .NET 11 Debug parity project with the
following filter. To reproduce the earlier count, use the same test
with the C# registry from `b828777fd`.

```sh
dotnet test test/CompilerParity/CSharp/Raven.CompilerParity.CSharp.Tests.csproj -p:WarningLevel=0 \
  --filter FullyQualifiedName~AddBuiltInAnalyzers_EnumeratesEachExistingReferenceOnce
dotnet test test/CompilerParity/Raven/Raven.CompilerParity.Raven.Tests.csproj -p:WarningLevel=0 \
  --filter FullyQualifiedName~AddBuiltInAnalyzers_EnumeratesEachExistingReferenceOnce
```

## Cached friend assembly access

`FriendAssemblyAccess.IsGranted` first finds the declaring assembly's weak
table, then looks up a lazy decision keyed by the requesting assembly.
Use `GetOrCreateValue` for the outer lookup. Its value has a parameterless
constructor. Supplying a factory lambda on every lookup allocated even on
cache hits in the Raven implementation. The inner factory still runs on
the miss path, where it needs both assembly identities.

[FriendAssemblyAccessTests](../../../test/Raven.CodeAnalysis.Tests/Semantics/Diagnostics/FriendAssemblyAccessTests.cs)
warms the cache, then measures current-thread allocated bytes across 100,000
calls per case. It also checks concurrent reads and distinct compilation
snapshots with the same assembly name.

| .NET 11 implementation | Granted | Denied |
| --- | ---: | ---: |
| C# before and after | 0 B | 0 B |
| Raven at `6e8be086a` | 8,000,000 B | 8,000,000 B |
| Updated Raven component | 0 B | 0 B |
| Raven whole library at `24711ed7b` | 0 B | 0 B |

Both full libraries at `24711ed7b` passed the two allocation assertions in
three fresh test processes per implementation on .NET 11. Each process
ran 1,000 warmup calls before measuring 100,000 lookups for each decision.
The Raven run loaded the standalone compiler library and reused the compiled
C# tests from an earlier parity build with unchanged test source. The earlier
component measurement used the same assertions.

To repeat after building both parity projects, run the following three
times for each test assembly.

```bash
dotnet vstest "$assembly" \
  --TestCaseFilter:FullyQualifiedName~RepeatedFriendDecisionsDoNotAllocateOrChangeAcrossThreads
```

These are current-thread allocations for warm cache hits. The measurements
exclude cache creation and misses. They establish neither an end-to-end
speedup nor a native neoCLR result.

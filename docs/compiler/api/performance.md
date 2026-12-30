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

## Known method-group lookup

Once binding identifies a method group, collecting its overloads skips the final
lexical type search: that result could only be a type and would be discarded.
Ordinary symbol lookup still includes lexical types. Imports, local/static scope
boundaries, inherited members, namespace/global members and overload filtering
retain their existing order. Method/type lookup identity keys remain distinct.

This is a local shared-binder optimization, not a new cache or a general method-only
lookup implementation. It does not change target policy or metadata reader/writer
contracts. Repeated-call allocation probes are evidence for this path only; they
do not establish an end-to-end compiler speedup. The optimization must accompany
the binder's eventual Raven translation.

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

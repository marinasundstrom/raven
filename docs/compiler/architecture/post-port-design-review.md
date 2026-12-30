# Post-port design review

These are proposals for the period after compiler parity. No removal or
language change is approved here. Keep .NET as the default. Review public
contracts before freezing the C# seed so the Raven compiler can still be
tested with the same C# consumers. Fix reproducible correctness bugs as
they surface during the port.

**Start with target selection, metadata ownership and macro identity.**
Each can silently change which types a program binds to. Next simplify the
API while both implementations can run the same tests. Decide on syntax
changes independently of the bootstrap schedule.

## First review before freezing the C# compiler

### 1. Remove implicit target selection by assembly name

[NeoClrCliCompatibility.UsesLegacyContract](../../../src/Raven.CodeAnalysis/Targets/NeoClrCliCompatibility.cs)
tests the core assembly name. [DotNetRuntimeContract](../../../src/Raven.CodeAnalysis/Targets/DotNetRuntimeContract.cs)
uses that result for tuples, async state machines, union interfaces and
delegate results. A reference configuration can therefore change language
or emission behavior even when the caller selected .NET.

Move callers to explicit target selection and an explicit bridge profile.
Test default .NET, .NET with a custom core, neoCLR over the CLI bridge and
native neoCLR metadata with the same source. Compare binding, diagnostics
and emitted signatures. Remove each fallback only after its callers migrate.
Track remaining encodings in the [bridge register](../neoclr-cli-bridge.md).
Keep the ability to select a custom .NET core.

### 2. Give metadata images a lifetime and identity

[MetadataReference.CreateFromImage](../../../src/Raven.CodeAnalysis/MetadataReference.cs)
writes the bytes to the supplied path or creates a temporary file. The
returned portable executable reference compares paths ignoring case.
Two snapshots of different bytes at the same path can compare equal, and
two files differing only by case can be distinct on the host.

Add an immutable image reference with a documented ownership policy.
Separate a diagnostic display path from a request to persist bytes.
Keep the existing file-writing overload during migration and audit callers
that reopen its FilePath. Define reference equality separately from metadata
cache invalidation. Test caller buffer mutation, replacement at the same
path, case-sensitive paths, concurrent snapshots and cleanup after failure.
Use a shared reference contract with format-specific readers. The native
neoCLR reader and writer remain a [separate project](neoclr-host-api-inventory.md#separate-assembly-library).

### 3. Make plugin contract selection explicit

The macro port reproduced a generic constraint failure and a successful
build that referenced the wrong compiler. The fixes in `533fa741d` and
`718aaa4ba` preserve explicit contracts and check the emitted plugin.
[MacroAssemblyMetadata](../../../src/Raven.CodeAnalysis/Macros/MacroAssemblyMetadata.cs)
still filters by two known filenames and the driver recognizes Raven.Macros.

Give plugin builds one explicit contract reference shared by project loading,
local macro partitioning and emission. Diagnose conflicting contract identities
before emission. Keep automatic host selection for ordinary builds. Retire the
filename and project-name exceptions when renamed files, reference assemblies,
third-party plugins, mixed-source macros and both parity hosts pass. Include
a negative test for a mismatched plugin and verify expansion in a fresh process.

## Compiler API design

| API | Proposed change and reason | Migration and evidence |
| --- | --- | --- |
| [Compilation.CoreAssembly, RuntimeCoreAssembly and GetType(Type)](../../../src/Raven.CodeAnalysis/Compilation.cs) | Move reflection access to an explicit .NET service. A native metadata session has no reflection core and CoreAssembly can throw. | Use GetAssemblyOrModuleSymbol and symbol queries for portable callers. Retain .NET forwarding members until consumers migrate. Check custom cores, missing references and same-named types in different assemblies. |
| [CompilationOptions](../../../src/Raven.CodeAnalysis/CompilationOptions.cs) | Group target contracts, language choices and instrumentation in immutable settings. Long positional copies in With methods make it easy to reset an unrelated option. | Keep current factories and named arguments. Test every With method against non-default values, incremental invalidation and equality. Keep host choice independent of output target. |
| [SemanticModel.TryGetTypeInfo](../../../src/Raven.CodeAnalysis/SemanticModel.TypeQueries.cs) and [TryGetSymbolInfo](../../../src/Raven.CodeAnalysis/SemanticModel.AvailableSymbolQueries.cs) | Define success by the information returned. TryGetTypeInfo calls GetTypeInfo and TryGetSymbolInfo can bind. Remove redundant wrappers only if callers gain nothing from the success flag. | Keep GetTypeInfo, GetSymbolInfo and GetDeclaredSymbol as primary queries. Compare missing, ambiguous, candidate-only and error cases, cold queries and edits. Keep caching private. Add consistent cancellation where work can block. |
| [Compilation.CreateStructuralUnionTypeSymbol and CreateIntersectionTypeSymbol](../../../src/Raven.CodeAnalysis/Compilation.TypeConstruction.cs) | Separate constructing a semantic shape from checking whether an output target supports it. A caller can construct a shape without proving it can be emitted. | Keep normalization and single-constituent collapse. Test structural unions on both targets, intersection types on neoCLR only and ordinary `where T: A & B` constraints on .NET. Expose a capability check only if a real consumer needs it. |
| [Workspace.CreateAnalysisCompilation](../../../src/Raven.CodeAnalysis/Workspaces/Objects/Workspace.cs) | Review why this is public alongside GetCompilation. The implementation uses a separate compilation cache. Callers need an isolation contract if that difference is observable. | Identify consumers and test snapshot identity, concurrent analysis, generated documents and edit invalidation. If only cache selection differs, internalize that choice and migrate callers to GetCompilation. |
| [Workspace.TryApplyChanges](../../../src/Raven.CodeAnalysis/Workspaces/Objects/Workspace.cs) | The method returns true for a no-op or update and throws for an unrelated workspace. Define an actual rejection case or offer an ApplyChanges operation with a clear outcome. | Decide how to handle stale snapshots. Preserve programmer-error checks. Test no-op notifications, stale edits, cross-workspace input and change events before deprecating the boolean form. |
| [MacroDefinitionDescriptor.AttachmentTargets](../../../src/Raven.CodeAnalysis/Macros/MacroDefinitionDescriptor.cs) | Retire the legacy projection after typed target parameters express every supported attachment. Two descriptions can disagree. | Derive the projection for older plugins during migration. Compare valid and rejected attachments, parameter order, overload selection and tooling displays. |
| [SemanticModel macro queries](../../../src/Raven.CodeAnalysis/SemanticModel.cs) | Evaluate a common invocation abstraction for expression, declaration and member snapshots. Repeating every overload makes new invocation forms costly. | Keep typed forwarding overloads and distinct results where they carry information. Test ownership, source offsets, incomplete input, cancellation and contextual fragments. Avoid accepting arbitrary syntax nodes. |
| [Compilation.Emit](../../../src/Raven.CodeAnalysis/Compilation.Emit.cs) | Keep the convenient .NET PE/PDB overloads. Define a portable emit request and outcome only for genuinely shared inputs, diagnostics and artifacts. | Keep PE/PDB and native assembly writers behind separate target contracts. Verify stream ownership, failed writes, diagnostics and round trips with each reader. |
| [Compiler result shapes](../api/result-shapes.md) | Pilot Optional for ordinary absence and Result for expected failures in one portable service. Preserve candidates, diagnostics and partial results when a lookup has several outcomes. | Use C# adapters while both compilers evolve. Check cancellation separately from failure, nullable annotations, C# consumption and allocation cost before expanding the change. |

### Preserve .NET source compatibility when changing compiler implementations

A metadata comparison of the C# library at `89bcbc712` and the self-built Raven
library at `b7d9263d9` found 19 parameter-name differences in public or protected
members. Repeat this comparison on matching revisions before freezing the seed.
Classify the impact by how a consumer calls the API.

- **Named arguments.** The seven outputs of `TypedConstant.Deconstruct` and
  `MacroParameterBinding.Deconstruct` originally used property casing in Raven.
  This broke named C# calls with CS1739. Explicit methods now preserve the C#
  names. The shared tests cover reordered named `out` arguments and positional
  deconstruction. Verify the complete libraries again before freezing the seed.
- **Extensions.** At `24711ed7b`, a C# consumer compiled all nine receiver
  calls and positional static calls against both libraries. Naming the
  receiver in static calls produced nine CS1739 errors in Raven. Explicit
  receiver parameters and `[Extension]` now preserve the C# names. Test
  this as a source contract whenever converting a class to an extension
  block. C# also accepts direct calls to the ten static getters on
  `SymbolExtensions`, including named arguments and calls through
  `using static`. Raven groups these properties by receiver. Keep the
  forwarding methods until both emitters can preserve the original
  container and signatures. Check receiver calls and static callers before
  removing them. The generated marker types still differ by compiler.
- **Generated members.** The same consumer could derive records from
  `CompletionItem` and `TypeInfo` in both libraries with positional base
  calls. Naming the argument `original` produced CS1739 because the Raven
  compiler synthesized `other`. Both compilers now use `original` for record
  classes. The regression includes a C# record deriving from an emitted
  Raven record. Verify derived calls against both compiler libraries before
  freezing the seed. The implicit conversion from `ChildSyntaxListItem` uses
  `childSyntaxListItem` versus `item`. Its parameter name can be observed
  through reflection.
- **Required members.** The C# constructors of `SyntaxNodeReflectionExtensions.Child`
  and `ChildGroup` carry an obsolete marker absent in Raven. With the .NET
  11 SDK compiler, both libraries accepted complete initializers and rejected
  omissions with CS9035 under both C# 10 and latest language settings.
  These settings do not exercise an older compiler binary. Check legacy
  callers separately before promising compatibility with those compilers.

## Legacy and experimental behavior

| Candidate | Recommendation and reason | Condition for changing it |
| --- | --- | --- |
| [Legacy .rav files](../../lang/spec/lexical-structure.md#source-files) | Standardize authored sources on .rvn. Dual discovery rules can make the SDK, CLI and editor see different files. | At `718aaa4ba`, 207 tracked .rav files included 202 samples. Rename deliberately, update docs, project globs and editor associations, and compare discovered projects. Keep recognition until external users have a migration path. |
| [Legacy implicit imports](../../../src/Raven.CodeAnalysis/Workspaces/ProjectSystem/ProjectSystemGeneratedDocumentHelper.cs) | Retire GenerateLegacyStandardImports once supported SDKs supply the prelude. Implicit names affect binding and ambiguities. | Compare SDK projects, older projects and single-file entry points with implicit imports on and off. Offer explicit imports before withdrawing the fallback. |
| [ResultFacts.LegacyErrorCaseName](../../../src/Raven.CodeAnalysis/ResultFacts.cs) | Prefer Failure for new Result contracts. Restrict Error compatibility to known older contracts. Broad recognition risks misclassifying user unions. | Check old producers, a union with both names, an unrelated Error case, propagation and synchronous and awaited [entry points](../../lang/spec/top-level-code-and-entry-points.md). Preserve support for published binaries until a compatibility decision. |
| [UnionFieldUtilities](../../../src/Raven.CodeAnalysis/UnionFieldUtilities.cs) | Isolate historical payload and tag spellings in metadata import. Prefer an explicit layout contract for new producers. A loose field match can select the wrong payload. | Round-trip old and current assemblies with similar field names, nested unions and empty cases. Retain target-specific layouts for structural unions. |
| [Generic union case projection](../../../src/Raven.CodeAnalysis/Symbols/Constructed/ConstructedNamedTypeSymbol.cs) | Remove the fallback that infers case parameters from matching names on the enclosing union. A parameter rename should not change substitution. | First make every construction path use the case's declared parameters and explicit substitutions. Test renamed, reordered, shadowed and unused parameters in source and imported unions on both targets. |
| Unicode scalar and grapheme character switches | Evaluate one target-owned character representation instead of independent UseUnicodeScalarChar and UseGraphemeChar switches. Combinations multiply literal, conversion and emission paths. | Inventory profiles first. Preserve .NET char behavior. Test supplementary scalars, combining sequences, indexing, arrays, conversions and metadata. Reject unsupported combinations explicitly. |
| EnableIsNotNullNarrowing | Decide whether to retire the opt-in rule or specify one consistent flow rule. Different settings can change accepted programs. | Compare direct guards, match arms, early exits, assignments and captured variables. Keep Raven's stricter null rules until the language decision. |
| Bootstrap adapters, probes and temporary tests | Remove translation-only adapters and duplicate scaffolding once callers disappear. Keep generators for both languages, the reproducible seed, shared tests and target-specific code generation. | Search generated and handwritten callers. Replace instruction-shape checks with observable diagnostics, metadata or execution. Prove a clean rebuild without the candidate and rerun parity. |

## Language decisions requiring separate proposals

- **Constant patterns.** Review RAV1617 for `nameof` in patterns. The
  [bound-tree printer port](raven-port-progress.md#port-bound-tree-child-discovery-2026-12-29)
  needed explicit comparisons. Check constant folding, shadowing and
  unreachable arms before broadening accepted patterns.
- **Unsigned literals.** The [enum port](raven-port-progress.md#port-enum-member-binding-and-implicit-constants-2026-12-20)
  needed metadata constants near the unsigned maximum. Compare explicit
  suffixes and contextual typing against the [integer literal rules](../../lang/spec/expressions-and-inference.md#integer-literals).
  Preserve overflow diagnostics and overload selection at signed boundaries.
- **Conditional access and propagation.** Decide newline parsing and carrier
  flattening separately. Both can change control flow or inferred types.
  Keep [issue 1290](https://github.com/marinasundstrom/raven/issues/1290) open
  for review. Test nested failures, side effects and standalone propagation.
- **Conditional statements and captures.** Compare mandatory `then` for
  expression statements, optional `do` for loop bodies and the deferred
  [binding-first pattern](post-port-raven-idioms.md#deferred-syntax-proposal-binding-first-patterns)
  with current guards and typed bindings. Drop proposals that only duplicate
  existing forms. Check parsing, recovery, scope and single evaluation.
- **Macro punctuation.** Keep adjacency significant. Preserve `if !foo()`,
  adjacent `foo!(...)` and `foo![...]`, and conditional `foo?(...)` and
  `foo?[...]`. Settle keyword names and escaped identifiers before adding
  invocation forms. Test with and without a same-named local in scope.

## Review warnings from the integrated compiler build

The Raven compiler library emitted 4,261 warnings at `033f4ed77`. Triage
by consequence before applying stylistic fixes. Keep the analyzer suite
enabled and compare the same source sets when measuring changes.

- Review 320 RAV9006 and 289 RAV9032 initialization warnings alongside
  3,211 RAV0403 non-null assertions. Check constructor paths and intentional
  nulls in both implementations. Reduce false positives to tests before
  changing flow analysis. A blanket suppression would hide real defects.
- Check 98 RAV9015 comparisons for overloaded equality and 85 RAV2103
  catch-alls for genuinely unreachable cases. Preserve intentional fallback
  behavior across targets.
- Classify 114 RAV9034 unused results, 58 RAV9027 unused values, 18 RAV0168
  unused declarations, 12 RAV0919 accessor warnings and one RAV0908
  redundant modifier before mechanical cleanup.
- The three RAV2108 sites append to builders in documentation extraction,
  symbol display and lexing. The RAV2107 match consumes a comparison
  token. These use side effects. Test explicit discards and legitimate
  missing returns separately before changing the diagnostics.

## How to close a review item

Record the owner, active consumers, decision (keep, change, isolate or
remove), compatibility window, test evidence and commit. Lack of coverage
alone is insufficient evidence that a feature is unused. Include generated
code, SDK templates, samples, external plugin contracts and older metadata
in the search. Record a reason to retain each experiment or set a concrete
retirement condition.

Make one change per validated slice. Keep both maintained implementations
aligned. Run the same C# tests, test each affected target and identify the
host and emitted target separately. For breaking changes include a migration
example and changelog entry. Update the spec, grammar, website and editor
support for language changes. Record measured gains in the
[performance notes](../api/performance.md). Keep style and optimization
candidates in the [idiom review](post-port-raven-idioms.md).

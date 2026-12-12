# Raven compiler source port

The port follows [ADR-0004](decisions/0004-port-first-bootstrap.md) and the
[bootstrap procedure](bootstrap-procedure.md). C# remains maintained alongside
Raven. The initial compiler host and output target are .NET; neither self-hosting
nor neoCLR hosting is claimed by these component tests.

The port completion scope is the `Raven.CodeAnalysis` compiler library. Language
server and surrounding-project translation are deferred; those projects remain
eligible for fixes needed by compiler integration and stabilization. Preserve the
existing C# driver/tooling and generators while validating the library port.

Work proceeds on `codex/raven-compiler-port` in the separate
`Raven-compiler-port` worktree. Commit each validated slice; keep the C# compiler
alongside the Raven sources as the maintained reference and future bootstrap seed.

Record deferred proposals in the [post-port Raven idiom list](post-port-raven-idioms.md) as each slice reveals them.

## Checked conversion through propagation (2026-12-12)

Both versions of `PropagateLowering.WithConversion` reuse the generated
update method. They retain the original checked and nullable-suppression
flags on the conversion around the success operand. The shared fixture
checks all four flag combinations. The .NET regression covers block and
expression forms on both success and failure.

On .NET 11, 5,206 C# parity cases and 53 isolated Raven cases passed.
IL verification succeeded. The 107 propagation cases and 84 adjacent
checks passed on .NET, including the neoCLR profile tests. Native neoCLR
execution was not tested. The integration snapshot at `5f3302344`
predates the conversion fix.

## Propagation result construction and conversions (2026-12-12)

The two rewriters use selected output and residual methods when available.
For structural case extraction they look up the error property in Data,
Error, Value order. Synthesized residual conversions go through the ordinary
visitor so a union injection becomes a constructor call. A factory returning
the enclosing type already supplies the result. A case constructor may
require a further carrier constructor.

The host owns temporary symbols and classification. Exception capture is
selected at the host boundary. Empty errors do not require a catch local.
Raven uses a plain record class for the result because explicit `sealed`
would declare an abstract hierarchy. The nullable constructor returned via
`out` uses an explicit binding.

On .NET 11, 5,202 C# parity cases and 49 isolated Raven cases passed,
including six new shared cases. IL verification succeeded. The 95 focused
propagation tests and 40 adjacent cases passed on .NET, including neoCLR
profile validation without native execution. The full
integration snapshot at `5f3302344` predates this slice.

## Propagation control flow (2026-12-12)

Both implementations build the carrier declaration, optional catch boundary,
output call and early return. The host supplies the selected methods,
converted return value and optional handler. It no longer creates a catch
local under explicit runtime contracts. A shared failure path handles
union errors and contract residuals while retaining the target failure
marker for malformed carriers.

Four shared C# cases track operand evaluation, catch scope, output and
residual storage, and the two receiver conventions. On .NET 11, 5,196 C#
parity cases and 43 isolated Raven cases passed. IL verification succeeded.
All 89 propagation and accessor tests and 40 adjacent cases passed,
including async disposal and neoCLR profile checks hosted on .NET.
The integration snapshot at `5f3302344` predates this slice.

## Union propagation accessor lookup (2026-12-12)

Ported `PropagationAccessors` to Raven and shared its C# counterpart
between lowering and fallback emission. The search stops at an exact case
without materializing a candidate array. Explicit runtime contracts retain
priority. Removed the unused pre-async `PropagateLowerer` rewriter after
checking the [async lowering history](../../async-propagate-lowering-plan.md).
The active rewriter remains in `Lowerer.Propagate.cs`.

On .NET 11, 5,192 C# parity tests and 39 isolated Raven cases passed,
including four shared regressions. IL verification succeeded. Another
85 propagation and accessor cases and 34 adjacent carrier and neoCLR
profile cases passed on .NET without native neoCLR execution. The full
integration snapshot at `5f3302344` predates this slice.

## Closed generic union constructor lookup (2026-12-12)

Both symbol implementations compare complete parameter types before
falling back to open definitions. Pattern lookup uses the same open-member
test. Substitution runs once on the selected constructor. A shared
regression checks an incompatible overload before an open candidate and
the exact overload, then removes each applicable candidate in turn.

The .NET regression emits and reimports a union of `List<int>` and
`List<string>` and rejects `List<bool>`. On .NET 11, 5,188 C# parity cases
and 35 isolated Raven cases passed. IL verification succeeded. The full
integration build at `5f3302344` predates this correction.

## Union case construction and conversion lowering (2026-12-12)

UnionLowering handles direct cases, carrier construction and conversions in
both languages. Arguments are visited once, with a copy only on change.
The host owns expression tree conversion and classifies argument conversions
without user-defined operators. Bound carrier constructors bypass projection.
The Raven implementation explicitly captures nullable constructor outputs
because conditional flow attributes do not narrow them.

All 5,187 C# parity cases passed on .NET 11. The union suite passed 191
ordinary and 73 runtime cases. Another 61 focused cases covered conversion,
expression trees, union plans and portable target paths. The isolated Raven
port passed all 14 new shared cases. The combined assembly passed 325 cases
against a test-only friend copy of the `573ce6dd2` library. Both assemblies
passed IL verification. The combined run retained nine warnings in
exhaustiveness analysis. No native neoCLR execution is claimed.

## Full Raven library integration at `573ce6dd2` (2026-12-12)

The isolated .NET 11 build through lazy extension scope lookup finished
in 1h43m10s with 3,262 warnings and zero errors. All 5,139 Raven parity
cases passed without skips. The corresponding C# run passed 5,075 cases.
The Raven harness includes 64 additional checks. SHA-256 verification
matched the newly built assembly to the harness copy and the archived
C# seed and driver to their manifest entries. The logs and preserved
assemblies are under `artifacts/compiler-port/integration-573ce6dd2`.

This snapshot still uses C# services. It predates the subsequent lookup
and lowering ports and does not establish self-hosting or native execution.

## Match arm control flow (2026-12-12)

MatchLowering shares a single traversal between statement and expression
forms. It eliminates the intermediate array of rewritten arms, creates a
join label only when an arm needs one, and delegates abrupt exits to
BoundNodeFacts. Lowerer supplies compilation-specific symbols, conversions
and the non-exhaustive match failure. The runtime regression for a mutable
input modified by a guard covers both forms.

On .NET 11, 5,173 C# parity cases, 377 pattern tests and 82 focused cases passed. The focused
set includes portable neoCLR planning and lowering with host references.
The isolated Raven component passed 39 shared cases without warnings. The
combined lookup, exhaustiveness and lowering assembly passed 311 shared
cases with nine existing RAV0403 warnings in exhaustiveness analysis.
Both assemblies passed IL verification. These checks cover components
and do not establish native neoCLR execution or a self-hosted build.

## Match input evaluation (2026-12-12)

A .NET execution regression passes the mutable input as an out argument
to a failing guard. Subsequent arms see the original value and the local
retains its new value. The shared lowerer saves mutable inputs and reuses
immutable locals. Reference values are copied without cloning the object.

## Pattern rewriting for is and match (2026-12-12)

PatternLowering takes a bound tree visitor and the host null type. It handles
guards, logical combinations, ranges, empty property patterns, constants and
union extraction. The C# lowerer delegates both entry points to this component.
The match arm loop constructs it once. Match control flow remains in C#.

On .NET 11, 5,168 C# parity cases passed. The isolated Raven assembly passed
IL verification and 282 shared tests, including the new override filter.
The adjacent runs passed 377 pattern, 191 union, 443 overload and 27 runtime
cases. Two portable neoCLR union pattern tests ran on the .NET host. No native
execution or full bootstrap of this revision is claimed.

## Imported override identity (2026-12-12)

The PE method classifier in both languages recognizes covariant overrides
even when reflection reports a new slot. OverrideLookup tracks replacements
during one derived-to-base walk and uses the existing overload signature
comparer. Both C# binder entry points now use it. Its Raven counterpart is
ready for the corresponding binder port.

The shared tests exercise C#-compiled metadata and lookup with widened
reference nullability, different ref kinds and unrelated overloads. A .NET
producer/consumer regression also compiles client calls through an explicit
receiver and through the enclosing class. The CLI marker remains specific
to the PE reader. Native neoCLR override mapping remains unverified.

## Union pattern accessor selection (2026-12-12)

UnionPatternAccessors now checks the carrier before allocating search state
for secondary owners, follows constructed definitions with cycle detection
and prefers exact signatures to projections on each owner. Binding retains
open definition lookup. Lowering defers provider accessors to emission.
The next port can move declaration and constant pattern rewriting out of
Lowerer using these shared rules.

The new .NET regression failed before the fix and passed afterward. On .NET
11, all 5,154 C# parity cases, 254 isolated Raven cases, 303 focused cases,
377 pattern cases, 191 union cases, 12 runtime cases and two C# interop
cases passed. ILVerify accepted the isolated build. The nine existing
evaluator null assertion warnings remain. Two neoCLR portable union property
pattern checks passed on the .NET host. Native execution remains unverified.
The full build at `573ce6dd2` predates the slice.

## Union pattern targets (2026-12-12)

UnionPatternTargets now owns carrier and member comparisons, nullable constant
and declaration matching, lexical case membership and case arity in both
implementations. Carrier identity remains separate from reachability. C#
lowering folds matching members into the same left-associated pattern directly.
The next slice should compare TryGetValue selection in binding and lowering,
preserving provider handling and investigating the binding-only fallback for
original generic definitions.

All 5,147 C# parity cases and 247 isolated Raven cases passed on .NET 11.
The isolated build included the six exhaustiveness evaluator files and
passed ILVerify. Nine existing null assertion warnings remain in the evaluator.
Eight new shared tests cover these rules. All 377 pattern, 191 union, 296
focused and 11 runtime cases passed. The full build at `573ce6dd2` predates
this slice. Native neoCLR was not executed.

## Union case existence and ambiguity (2026-12-12)

The C# and Raven implementations now stop when an identifier or pattern has
a matching case, or when an invocation has two distinct candidates. Lookup
keeps those symbols directly, removing the hash set, builder and result array.
Five invocation paths now report ambiguity through the same BlockBinder
helper. The unused carrier scan was removed. The next comparison to share
is the union member pattern identity check duplicated in binding and lowering.

On .NET 11, all 5,139 C# parity cases and 206 isolated Raven cases passed.
Three new shared tests verify early exits, definition reads and an alias that
completes an ambiguity after arity filtering. ILVerify accepted the isolated
assembly. All 288 focused, 141 adjacent, 191 union and 68 import and namespace
tests passed. The full build at `573ce6dd2` predates this change. No native
neoCLR execution or metadata format change was involved.

## Unqualified union case lookup (2026-12-12)

UnionCaseLookup collects lexical and imported cases for BlockBinder calls and
patterns. Only wildcard imports open carriers. Aliases use the requested name
as a dictionary key. Both implementations defer the identity set and result
builder and preserve competing cases with missing original definitions.
No caller enabled namespace-wide type lookup, so the unused private switch
was removed. The next step is to review the repeated ambiguity checks and
the existence-only pattern and identifier queries.

On .NET 11, 5,136 C# parity cases and 203 isolated Raven cases passed, including
five new shared tests. ILVerify accepted the isolated build. The compiler passed
285 focused, 141 adjacent, 191 union and 67 import and namespace tests.
The full build at `573ce6dd2` predates the slice. No metadata format changed.
Native neoCLR execution remains unverified.

## Recover from rejected nested union types (2026-12-12)

The unions baseline failed on a nested class. Diagnostic traversal now skips
nested type and delegate declarations rejected during union member registration.
The C# semantic model owns this walk for both targets. There is no Raven
counterpart yet. The .NET 11 unions suite passed all 191 cases including a new
nested struct with an invalid method body.

## Imported values and static members (2026-12-12)

ImportMemberLookup preserves alias precedence, visible static factories beside local types, exact union case names, namespace members and same-named type imports. The host supplies configured namespace members and static extension lookup. The namespace-to-type helper now exposes a nullable result and the C# adapter annotates success. Both implementations defer sibling enumeration and avoid filtered enumerables on the type-scope path. Unqualified union case discovery in BlockBinder remains separate.

On .NET 11, 5,131 C# parity cases and 198 isolated Raven cases passed, including nine new shared cases. ILVerify accepted the isolated assembly. All 280 focused tests, 67 import and namespace cases, 146 extension cases and 141 adjacent tests passed. The full integration build at `573ce6dd2` predates the slice. Native neoCLR execution remains unverified.

## Namespace and import type lookup (2026-12-12)

NamespaceScopeLookup searches dotted declarations through the parent namespace boundary, preserving the nearest type family. ImportScopeLookup resolves aliases, local declarations, explicit type imports and open scopes in order. Both implementations retain the compilation’s indexed source lookup and metadata resolution. General binder lookup reads the current namespace once. Indexed list traversal avoids capturing a predicate on each direct type search. Imported value and static member discovery remain in ImportBinder for the next slice.

On .NET 11, all 5,122 C# parity cases and 189 isolated Raven cases passed, including 12 new shared cases. ILVerify accepted the Raven assembly. All 271 focused tests, 67 import and namespace cases and 141 adjacent tests passed. The full integration build at `573ce6dd2` predates these changes. Native neoCLR execution remains unverified.

## Scoped extension search and binder dispatch (2026-12-12)

ExtensionBinder validates requests and routes them to the appropriate search. ScopedExtensionSearch joins the cache and aggregation layers. Probing a cold scope allocates no search or caches and cannot return a parent hit. Seven shared cases exercise all member kinds, match modes, declaration readiness, name lookup, missing parents and invalid inputs. The next binder work is ordinary type and namespace lookup across dotted declarations and imports.

On .NET 11, 5,110 C# parity cases and 177 isolated Raven cases passed. ILVerify accepted the isolated assembly. All 235 focused cases, 146 extension suite cases, 67 import and namespace cases and 141 adjacent cases passed. The full integration build at `573ce6dd2` predates this slice. Native neoCLR execution remains unverified.

## Extension candidate aggregation (2026-12-12)

Both implementations combine local and inherited candidates through a single builder. Import scopes precede direct type imports. The parent search uses the requested member kind and match mode. Seven new shared cases cover ordering, overloads, root lookup and parent dispatch. The next step is to connect the ported caches and aggregation behind the same binder contract.

On .NET 11, 5,103 C# parity cases and 170 isolated Raven cases passed. ILVerify accepted the isolated assembly. All 228 focused tests, 146 extension suite cases, 141 adjacent cases and 45 generic code generation cases passed. The strengthened two-owner regression passed in a further eight-case run. The integration build at `573ce6dd2` predates this slice. Native neoCLR execution remains unverified.

## Generic calls on different source owners (2026-12-12)

The candidate aggregation port exposed a CLI builder lookup that conflated the declaring type and method arguments. A reduced two-owner example reproduced the failure on the previous host. The fix uses the original source method to obtain the builder and projects it onto each owner. Both symbol implementations already expose the required definition. Carry the change into the future Raven port of the CLI resolver. Native neoCLR emission uses separate machinery.

## Scoped extension cache policy (2026-12-12)

Receiver and name caches check declaration readiness on each enumeration. Missing or invalid input exits before reading scope state. The three new shared tests cover those guards, transitions between uncached and cached searches, and case-sensitive names. Candidate aggregation and parent ordering remain in the C# binders for the next slice.

On .NET 11, 5,096 C# parity cases and 163 isolated Raven cases passed. ILVerify accepted the Raven assembly. All 221 focused cases, 146 extension suite cases and 141 adjacent cases passed, including compiler checks for both targets. The full integration run at `573ce6dd2` predates these changes. Native neoCLR execution remains unverified.

## Generic class iterator entry points (2026-12-12)

The extension cache port exposed an open generic call in the C# iterator lowerer. Both entry points now reset and return the same machine directly. The lowerer still awaits translation. All 29 focused .NET 11 iterator tests passed, including repeated enumeration through different interfaces. The triggering Raven assembly passed ILVerify and the failing cache test passed unchanged. Native neoCLR execution remains unverified.

## Lazy extension receiver facts (2026-12-12)

Both compilers use the same classification rules for methods and property accessors. Each classification resolves a method receiver at most once. The shared first-parameter query distinguishes an empty signature from an unavailable one, including during discovery of static properties. This keeps provider decisions behind the existing metadata interfaces without changing the image format. A later pass can carry the receiver fact from discovery into applicability, where independent queries are still possible.

On .NET 11, 5,093 C# parity cases and 160 isolated Raven cases passed, including 18 new shared tests. All 218 focused tests, 146 extension suite cases and 141 adjacent cases passed, including .NET and neoCLR compiler checks. ILVerify accepted the isolated assembly. The full integration run at `573ce6dd2` predates this slice. Native neoCLR execution remains untested here.

## Extension scope lookup (2026-12-12)

The C# and Raven scope iterators combine discovery, receiver matching, accessibility and generic construction. Name-only searches leave methods open. Static method lookup filters framework projection adapters. Global lookup avoids a forwarding iterator for each of the five entry points. The next step is to remove repeated receiver resolution during classification and respect lazy metadata parameter providers there.

On .NET 11, 5,075 C# parity cases and 126 isolated Raven cases passed. Seven new shared tests cover deferred lookup, early termination, invalid receivers, accessibility order, both property kinds and projection adapters. ILVerify accepted the isolated assembly. All 200 focused tests, 146 extension suite cases and 141 adjacent cases passed, including compiler checks for both .NET and neoCLR. The full integration result at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Full Raven library integration at `94c018234` (2026-12-12)

The isolated .NET 11 build through synthesized method body dispatch finished
in 2h26m41s with 3,241 warnings and zero errors. All 4,965 Raven parity tests
passed with no skips. The corresponding C# run passed 4,901 tests. The Raven
harness adds 64 cases. Both harness assemblies matched their respective SHA-256
hashes for the newly built Raven library and frozen C# seed. Logs, the manifest
and preserved assemblies are under `artifacts/compiler-port/integration-94c018234`.

The library still uses C# services. This snapshot predates the declaration,
lookup and extension work and does not establish native neoCLR execution.

## Generic extension construction (2026-12-12)

ExtensionReceiverConstruction replaces the separate instance and static construction paths in the binder. The match retains receiver facts across the accessibility check. Construction still infers independently for partial matches, projected definitions and sibling accessors. Generic method arguments take precedence over container arguments. A missing argument or missing member leaves the input symbol intact. The next step is to port the scope iterators that combine discovery, matching, accessibility and construction.

All 5,068 C# parity cases and 119 isolated Raven cases passed on .NET 11, including 14 new shared cases. ILVerify accepted the isolated assembly. All 193 focused tests and 146 extension suite cases passed. The 126 adjacent cases include .NET and neoCLR compiler checks. The integration run at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Extension receiver applicability (2026-12-12)

ExtensionReceiverApplicability shares receiver matching and inferred constraint checks across instance and static methods and properties. The C# binder supplies source resolution, substitution, conversion and target conformance through ExtensionConstraintServices. Simple receivers avoid allocating a cycle guard. Required-count queries read the parameter list once. The next step is to share method and property construction and skip inference when neither the method nor its container is generic.

On .NET 11, 5,054 C# parity cases and 105 isolated Raven cases passed, including 19 new shared cases. ILVerify accepted the isolated assembly. All 179 focused tests, 146 extension suite cases and 126 adjacent tests passed, including compiler checks for both .NET and neoCLR receivers, constraints and metadata. The integration build at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Extension receiver inference (2026-12-12)

The binder and extension conversion lookup now share ExtensionReceiverInference. The Raven port uses explicit captures for nullable out arguments. Both implementations retain the conversion policy of each caller. Receiver eligibility and constraint checking remain in the C# binder. A follow-up can share those checks and avoid allocating a cycle guard for a simple receiver type.

On .NET 11, 5,035 C# parity cases and 67 isolated Raven cases passed, including 16 new shared receiver tests. All 141 focused tests, 146 extension suite cases and 503 overload-resolution cases passed. The overload filter included runtime cases beyond the 443-case fast baseline. ILVerify accepted the isolated Raven assembly. The integration build at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Extension scope discovery (2026-12-12)

ExtensionScopeDiscovery replaces four binder traversals. ExtensionScopeServices provides source declaration and index access. Instance method classification now uses MethodParameterQueries to honor provider parameter access, and the binder avoids repeating classification during receiver checks and adjustment. The C# binder still owns receiver inference, conversions and accessibility.

On .NET 11, 5,019 C# parity cases, 51 isolated Raven cases, 98 focused lookup and completion cases and 146 extension suite cases passed. Seven new discovery cases run against both implementations. ILVerify accepted the isolated assembly. The integration run at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Iterator pattern assignment emission (2026-12-12)

Extension discovery exposed an incorrect closure lookup when the iterator itself owned the field. The .NET emitter now shares capture owner selection across reads, assignments and pattern bindings. Two of four runtime regressions failed with the earlier compiler. All 55 focused iterator, pattern and closure cases passed on .NET 11 with the fix. ILVerify accepted the isolated Raven lookup assembly. No native neoCLR execution was performed.

## Ordered extension candidate collection (2026-12-12)

The C# and Raven implementations use a local ExtensionCandidateBuilder for streamed lookup. Ten binder paths now share first-match deduplication for instance and static methods and properties, including method lookup by name. Scope imports precede direct types and inherited results. The C# binder supplies the per-scope search and receiver checks. Import calls pass their state explicitly so the lookup callback needs no per-search closure. Keep this builder local to one search because copies can share mutable storage.

All 5,012 C# parity tests and 44 isolated Raven tests passed on .NET 11, including four new shared tests for order, snapshots, identity work and disposal on failure. ILVerify accepted the Raven assembly. All 91 focused tests passed, including a source-level import and inheritance regression. All 146 extension suite tests passed. The integration build at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Binder extension caches (2026-12-12)

The C# import and namespace binders use BinderExtensionCache for both instance and static methods and properties. Its Raven counterpart shares the readonly record key and lazy publication rules. The name-only method cache and live scope traversal remain in the C# binders. The next opportunity is to share the ordered collection of local and inherited candidates and avoid repeating shallow identity work.

All 5,008 C# parity and 40 isolated Raven tests passed on .NET 11, including six shared cache cases. ILVerify accepted the Raven assembly. Both new scope regressions failed before the host correction and passed in the 86 focused tests afterward. All 146 extension suite tests passed. The integration build at `94c018234` predates this slice. Native neoCLR execution remains untested here.

## Extension member lookup (2026-12-12)

Both implementations query the requested member kinds through ExtensionLookupServices. The C# binder retains responsibility for receiver applicability. The readonly result record keeps constructor argument names and normalizes empty storage. Streaming lookup disposes its enumerator, and cached lookup only copies an array when it encounters a duplicate.

On .NET 11, 5,002 C# parity tests, 34 isolated Raven lookup tests and 76 focused symbol and completion tests passed. All 146 extension suite tests passed. The lookup runs include 12 new shared cases. ILVerify accepted the isolated assembly. All 16 optional parameter tests passed, including neoCLR binding with host references. The full integration build at `94c018234` predates this slice. Native neoCLR execution was not tested here.

## Constrained generic argument emission (2026-12-12)

ILVerify rejected two calls in the Raven extension lookup translation. A reduced test reproduced the verifier failure even though both calls preserved object identity. After correcting the .NET emitter, all 28 focused code generation tests passed with ILVerify enabled and the isolated lookup assembly verified. Portable lowering already handles generic interface arguments explicitly. No native neoCLR execution was performed.

## Extension container lookup (2026-12-12)

Both compilation lookup implementations classify instance and static methods and properties, visit nested types without opening child namespaces and query imported method indexes without enumerating metadata namespaces. They reuse one declared-member snapshot per type during a search. Profile allocation costs of those snapshots on large source namespaces before introducing additional caches. The binder still owns receiver applicability and the public lookup result.

On .NET 11, 4,990 C# parity tests, 22 isolated Raven tests, 64 focused symbol and completion tests and all 146 extension suite tests passed. ILVerify accepted the Raven assembly. Six of the 22 shared lookup cases failed against the pre-change C# assembly. The integration build at `94c018234` predates this slice. Native neoCLR execution remains untested.

## Compilation symbol lookup (2026-12-12)

Both implementations now handle global member discovery, namespace merging, source-first and metadata-only lookup, simple type names and imported conversion containers through CompilationLookupServices. The C# host supplies setup, indexed declarations, canonical type selection and the module's typed assembly array. Shared code avoids repeated global declaration requests, skips deduplication for single namespace candidates and avoids a LINQ pipeline for simple type lookup. Member-specific extension container lookup remains in a separate C# partial for the next slice.

A .NET 11 reproduction returned StringBuilder from System.Runtime before and after source declaration with the old compiler. The new compiler resolves it from the consumer assembly once declared. All 4,980 C# parity cases, 12 isolated Raven cases and 155 focused cases passed. ILVerify accepted the Raven assembly. The focused run includes neoCLR semantic coverage. Native execution remains untested. The integration build at `94c018234` predates this slice.

## Namespace member expansion (2026-12-12)

The C# and Raven iterators share the same expansion rules for direct members, declaration macros and top-level expression statements. The semantic model supplies the typed expansion results. Enumeration preserves source order and distinguishes an explicit empty member list from an unavailable expansion.

On .NET 11, 4,968 C# parity tests and 270 isolated Raven tests passed, including 11 new shared cases. ILVerify accepted the Raven assembly. All 154 focused tests passed, including cancellation during an actual two-member expansion. The integration build at `94c018234` predates this slice. Native neoCLR execution remains untested.

## Source declaration lookup (2026-12-12)

Both compilers resolve stale declarations by path, span and syntax kind. A registered tree still takes priority. The host supplies model lookup and attribute binding. Failed lookups return null for both outputs. The shared policy keeps attribute deferral limited to neoCLR source-core compilations.

On .NET 11, 4,957 C# parity tests, 82 focused tests and 259 isolated Raven tests passed, including 13 new cases shared between the implementations. ILVerify accepted the lookup and attribute consumer assemblies. The full integration build at `94c018234` predates this slice. The neoCLR checks cover compiler options only. Native execution remains untested.

## Semantic model creation and tree ownership (2026-12-12)

The generic store owns source snapshots, generated registrations, transient lookup, bulk creation and projection matching. Both implementations serialize model creation on cache misses and preserve successful entries across a failed setup. Entry point discovery now uses the existing source snapshot directly. The concrete SemanticModel factory and public API adapters remain in the C# host.

Six shared tests cover ownership, concurrent and recursive setup, recovery, snapshots and split local macros. A public API regression reproduced a generated tree selecting an unrelated document with matching text and passed after the fix. On .NET 11, 4,944 C# parity tests and 246 isolated Raven tests passed. ILVerify accepted the probe. The focused semantic and macro run passed 65 tests. A second run passed 30 tests including entry points and the repeated regression. The full integration build at `94c018234` predates the store. Native neoCLR execution remains untested.

## Default constructor synthesis (2026-12-12)

The compilation combines constructor declarations across partial types and ignores static initializers when deciding whether to supply an instance constructor. The host resolves declarations per tree and supplies the selected runtime's special types. Synthesis reuses the Unit symbol within the pass, checks only declared constructor members and avoids building a separate constructor array.

Nine shared cases cover partial declarations in either order, initialization blocks, value types, repeated synthesis, Unit lookup and completion boundaries. Three integration cases check identity across signature binding and completion. On .NET 11, 4,938 C# parity tests, 240 isolated Raven tests and 113 focused tests passed. ILVerify accepted the Raven probe. Coverage includes .NET execution, portable lowering and neoCLR semantic binding. Native neoCLR execution remains untested. The full integration build at `94c018234` predates this slice.

## Source declaration phases (2026-12-12)

Both implementations coordinate types, signatures, declaration binders and sealed hierarchy completion through the declaration access lease. The host provides stable model snapshots, setup, source root selection and default constructor synthesis. The compiler takes a fresh snapshot after signatures and publishes completion only after all hierarchy checks. Individual semantic model callbacks remain C# host work.

On .NET 11, 57 focused tests and 4,929 C# parity tests passed. Seven new shared cases cover ordering, recursion, concurrent requests, partial progress and retries. All 231 isolated Raven cases passed both with and without `RAVEN_INSTRUMENTATION`. The counters follow the compilation symbol, so isolated builds must match the test configuration. ILVerify accepted both probes. The full integration build at `94c018234` predates the coordinator. Native neoCLR execution remains untested.

## Source declaration access (2026-12-12)

The Raven compilation now coordinates cross-document declaration access, including caller-owned ambient scopes after asynchronous acquisition. Both implementations check completion after waiting, clear the outermost ambient depth and release the semaphore only once. The existing C# semantic model triggers completion. Porting the declaration phases themselves remains separate.

On .NET 11, 26 focused tests, 4,922 C# parity tests and 224 isolated Raven tests passed. Four shared tests cover independent execution contexts, reentry, queued completion, repeated disposal and cancellation. Three additional runs of the four Raven cases passed. ILVerify accepted both the standalone implementation and the combined probe. The full integration build at `94c018234` predates this slice. Single-threaded browser workers and native neoCLR execution were not tested.

## Source-type classification and array shapes (2026-12-12)

The C# host supplies the selected runtime and existing type-construction services. Both implementations bypass source projections on .NET and check neoCLR async ownership, namespace and metadata name without allocating a joined name. The array provider checks rank, generic class shape and assembly before constructing the element-specific type. Raven explicitly binds the nullable lookup result with `let … else`.

Seven shared cases cover selection and rejection paths. On .NET 11, 137 focused tests, 4,918 C# parity tests and 220 isolated Raven tests passed. ILVerify accepted the probe and output hashes matched the tested binaries. The full integration build at `94c018234` predates these changes. Native neoCLR execution remains untested.

## Source Object selection and special type ownership (2026-12-12)

The shared implementation selects the source Object declaration, repairs provisional bases, and checks the public abstract fieldless root contract. The C# host still controls declaration completion and supplies the assembly and selected runtime. Both sources index the runtime's special type names on demand and reuse resolved ValueType and Enum bases.

On .NET 11, 96 focused tests, 4,911 C# parity tests and 213 isolated Raven tests passed. ILVerify accepted the Raven probe. Three shared tests cover the .NET default, concurrent neoCLR source-core lookup and ownership, and source base repair with an explicit base and invalid instance storage. The full build at `94c018234` predates this slice. Native neoCLR execution remains untested.

## Declared symbol registration and lookup (2026-12-12)

The Raven compilation now registers types, union cases, methods, constructors, functions, macros, properties and events by syntax tree, span and kind. Simple-name lookup distinguishes arity and rejects ambiguous registered types. The syntax-only index preserves tree order and publishes only a completed snapshot. The shared nullable out contracts use `NotNullWhen(true)`.

Seven declaration lookup tests run against both implementations, including concurrent cold queries, equal spans across distinct trees, overloaded members, snapshot isolation and generic registration before parameter initialization. On .NET 11 all 4,908 C# parity tests, 35 focused tests and 210 isolated Raven tests passed. ILVerify accepted the isolated assembly. The ongoing full library build at `94c018234` predates this slice. Native neoCLR execution was not tested.

## Synthesized method body dispatch (2026-12-12)

Both source trees now use a nullable body result for methods that have no synthesized implementation. MethodBodyFactoryServices combines the narrow body-builder services and the target-defined clone method name. The C# Compilation adapter supplies the runtime contract and lowering services. Wiring the full Raven compiler host remains separate work.

Eight shared tests cover a custom clone name and struct exclusion, parameterless deconstruction, explicit versus synthesized case display and the distinction between backing storage and synthesized accessors. On .NET 11, 4,901 C# parity tests, 185 focused tests and 203 isolated Raven tests passed. ILVerify accepted the isolated assembly. Native neoCLR execution was not tested.

## Full Raven library integration at `a2281bcff` (2026-12-12)

The isolated .NET 11 build finished in 2h45m08s with 3,227 warnings and zero
errors. All 4,833 Raven parity tests passed with no skips. The corresponding
C# suite passed 4,769 tests. The Raven harness includes additional contracts.
The harness copies of both the Raven assembly and C# seed matched the build
and frozen driver hashes. The manifest, logs and preserved assemblies are
under `artifacts/compiler-port/integration-a2281bcff`.

This snapshot includes nested type inference through `a2281bcff`. It predates
the recent method body synthesis, PE lookup and closure changes. The compiler
library still depends on the C# seed for unported services.

## Union and case ToString synthesis (2026-12-12)

Source binding creates only the one-parameter value formatter. The union semantic and runtime tests explicitly require the absence of the former display-name and friendly-type-name helpers. This resolves the reflection work listed below. Removed those unused bodies and the obsolete three-parameter formatter dispatch. The reserved metadata names remain available for recognition. No runtime reflection requirement was added to either target.

Both implementations walk the declared cases directly, use payload field order for unnamed alternatives, and return `<Uninitialized>` for an invalid tag. The same formatter handles direct and stored cases. It combines constant text and avoids looking up a property twice on the original definition. Raven uses an explicit pattern binding for the projected owner because ordinary null tests preserve the nullable static type.

On .NET 11, 117 focused tests, 4,893 C# parity tests and 195 isolated Raven tests passed. ILVerify accepted the isolated assembly. Three shared cases check payload order, labels, receiver selection, tags and fallback text. Native neoCLR execution remains unverified.

## Union payload display and quoting (2026-12-12)

Both implementations build enum prefixes, quote strings and characters, and handle null and ordinary objects. The compiler host supplies the string member provider and resolves concatenation overloads through UnionDisplayServices. The formatter reuses delimiter and object conversion expressions and avoids materializing a candidate array. Removed the unused three-argument formatter invocation and its obsolete type classifier.

.NET 11 validation passed 110 focused tests, 4,890 C# parity tests and 192 isolated Raven tests, including six new shared cases. ILVerify accepted the isolated assembly. Reflection-based formatting, friendly type names and the full union display orchestration remain in C#. Native neoCLR execution was not tested.

## Guarded catch verification (2026-12-12)

The C# statement emitter now checks the exception base type at filter entry. This emitter has no Raven counterpart yet. On .NET 11 all 27 focused exception tests and 4,884 C# parity tests passed. Recompiling the isolated Raven PE assembly and metadata state with this compiler cleared the original ILVerify failure. All 11 shared state tests passed against that Raven assembly. Native neoCLR exception dispatch remains unverified.

## PE assembly index reuse (2026-12-12)

The .NET reflection importer keeps one lazy index per assembly. Concurrent access through distinct symbols triggers a single scan. Native neoCLR image readers and writers are unchanged. On .NET 11, 81 focused tests and 4,884 C# parity tests passed. The same 11 assembly state tests passed against the isolated Raven implementation. IL verification exposed an independent exception filter issue in `ReadFriendAssemblyNames`, tracked in the following compiler fix.

## Nested function capture ownership (2026-12-12)

The PE metadata cache exposed a capture ownership bug in the shared C# binder. The binder has no Raven counterpart yet. A nested function can use its factory’s parameters and locals, while a reference from outside a static factory still fails. On .NET 11 all 99 focused tests and 4,883 C# parity tests passed. No native neoCLR execution was performed.

## Union value access and output initialization (2026-12-12)

The shared expression service supplies null and built-in operator types. Value iterates declared cases directly and falls back to payload order for structural carriers. TryGetValue initializes the output before testing the tag and checks nullable payloads through the same Value comparison as HasValue. The existing neoCLR bridge contract for default output stores remains unchanged.

On .NET 11, 104 focused tests and 4,883 C# parity cases passed. The isolated Raven build passed IL verification and 186 shared cases. Native neoCLR was not executed.

## Union carrier and case storage (2026-12-12)

Constructor synthesis initializes inactive instance fields, then assigns the selected tag and converted value. Lookup reuses the registered immutable payload fields, normalizes the requested type once and falls back to field discovery for incomplete declarations. Only a case owned by the carrier can supply its declared ordinal. TryGetValue uses the output element type for lookup. The shared body change does not change the native metadata format.

The .NET 11 baseline passed 95 focused tests. Afterward 99 focused tests and 4,878 C# parity cases passed. The isolated Raven build passed IL verification and 181 shared cases. Native neoCLR execution remains unverified.

## Synthesized record and union method signatures (2026-12-12)

Extracted the declaration check into SynthesizedMemberSignatures in C# and Raven. Ordinary generated methods require a non-generic signature with by-value inputs. Operator matching still strips nullable reference annotations. The binding and body paths share the inherited PrintMembers lookup. Review readonly metadata selection for overloaded PrintMembers on mutable structs separately.

Two .NET 11 runtime comparisons failed in emission before the fix and now match C#. All 102 focused tests and 4,874 C# parity cases passed. The isolated Raven build passed IL verification and 177 shared tests. The native backend was not executed.

## Record display synthesis (2026-12-12)

RecordDisplayServices supplies the selected builder type and optional execution stack check. Both implementations avoid re-resolving unprojected fields and properties. Constructed owners still project members. Only printable members trigger Append lookup in PrintMembers. Native neoCLR does not acquire a System.Text.StringBuilder dependency through this host service.

On .NET 11, 4,872 C# parity cases and 98 focused tests passed. The isolated Raven build passed IL verification and 175 shared cases. Native execution was not tested.

## Record Equals synthesis (2026-12-12)

Typed equality preserves the class null guard, base call or equality contract, followed by short-circuit field comparisons. Empty structs need no comparer. The host resolves the .NET comparer definition on demand. The generic invocation owner and binary operator helpers also serve union formatting.

The native neoCLR path compares components directly. Revisit its object member selection by arity, particularly when the selected core gains overloads. No native image or runtime change was made.

On .NET 11, 4,869 C# parity cases and 95 focused tests passed. The isolated Raven build passed IL verification and 172 shared cases, including six new equality cases.

## Synthesized method signature identity (2026-12-12)

When methods have no declaring syntax, member insertion compares the passing mode as well as the parameter type. It keeps a value signature distinct from a by-reference signature and still deduplicates by-reference variants. This shared source-symbol fix leaves native image encoding unchanged. The neoCLR reader maps Value, Ref and Out separately. This check does not imply support for additional native parameter modes.

Four new cases failed before the fix on both implementations. All 10 isolated Raven source-type tests passed afterward, with IL verification. The .NET 11 bootstrap passed all 4,863 C# parity cases and 94 focused tests. No native neoCLR execution was performed.

## Record equality and inequality operators (2026-12-12)

Both implementations share static and instance member matching. Record classes test reference identity and null before calling typed Equals, resolving ReferenceEquals once. Structs invoke typed Equals by address without either guard. Native neoCLR compares components directly and does not use this equality overload lookup.

On .NET 11, 4,859 C# parity cases and 89 focused cases passed. The isolated Raven build passed IL verification and 166 shared cases. Native neoCLR execution remains untested in this slice.

## Record hash synthesis (2026-12-12)

The host supplies System.HashCode through RecordHashServices. Both implementations add the base hash for a derived record, the equality contract for a root class, or no prefix for a struct, then add the projected instance fields in order. The mutable accumulator is passed by address. Native neoCLR uses its own Combine(int, int) path over record properties. Revisit stored-field coverage there independently of the .NET accumulator API.

On .NET 11, 4,856 C# parity cases and 86 focused tests passed. The isolated Raven slice passed IL verification and 163 shared tests, including the three new record shapes. No native neoCLR execution was performed.

## Record storage, cloning and copying (2026-12-12)

Both factories share the field selection rules used by copying, hashing and
equality. Only projected owners need another lookup. Base equality requires
a non-generic instance method with a by-value parameter. The shared tests
exercise private fields, constructed owners, clone construction, overloads
and cyclic declarations.

On .NET 11, 4,853 C# parity cases, 160 isolated Raven cases and 73 focused
record cases passed. IL verification passed for the isolated assembly.

## Record and union deconstruction and automatic accessors (2026-12-12)

Both factories build the bound assignments directly in an immutable array
builder and use the declared output parameter types. This removes temporary
expression lists and duplicate union property name conversion. Conversion
classification requires a typed operand and excludes user-defined operators.

The same source-level union test found an empty assignment list against the
previous compiler and passed with this change. On .NET 11, 4,848 C# parity
cases, 155 isolated Raven cases, 75 adjacent cases and 25 code generation
and runtime cases passed. IL verification passed for the isolated assembly.
These are shared synthesis changes. No native neoCLR execution was performed.

## Runtime members for synthesized record and union bodies (2026-12-12)

The shared factory scans members directly, avoiding a candidate array and
per-method parameter projections. Formatting the candidate list only happens
on a lookup failure. Shared tests cover overload filtering, inherited getters,
nullable reference parameters, value receivers and field-only properties.

On .NET 11, 4,844 C# parity cases, 151 isolated Raven cases, 70 adjacent cases
and 25 runtime and code generation cases passed. IL verification passed for
the isolated assembly. Native neoCLR execution was not tested.

## Synthesized method body lookup and lowering (2026-12-12)

Both implementations cache original and lowered bodies by method identity.
The SynthesizedMethodBodyServices contract separates body creation and
lowering from lookup. The C# host currently supplies the full factory and
lowerer. The new shared cases cover both request orders, missing bodies,
reentrant creation and invalid views. Record deconstruction reproduced the
invalid combined request before the fix with both cold and warm caches.

On .NET 11, 4,837 C# parity cases, 144 isolated Raven cases and 63 adjacent
cases passed, including record, union and portable declaration coverage.
IL verification passed for the isolated assembly. Native execution remains
untested.

## Entry-point resolution and bridge registration (2026-12-12)

Compilation now filters the member stream once and reuses EntryPointSignature
for validation. Top-level Main takes precedence over the synthesized program
regardless of order. Distinct valid candidates receive ambiguity diagnostics
after invalid signatures. Bridge lookup reuses the registered method. The
target entry-point contract can select an async method directly. C# still
owns semantic-model preparation and publishes the cached result and diagnostics
through a volatile completion flag.

On .NET 11, 4,831 C# parity cases, 138 isolated Raven cases and 117 entry-point
and top-level tests passed. IL verification passed for the isolated assembly.
The target-owned entry test exercises the service contract on .NET.

## Async and iterator state-machine reuse (2026-12-12)

Both Compilation implementations now allocate each state-machine cache on
first use. Method aliases point to an ordered set of creations held in a list.
Fallback scans avoid capturing predicates and visit each created type once
per pass. StateMachineServices continues to supply target policy.

Two .NET regressions reproduced duplicate entries before the fix. On .NET 11,
4,825 C# parity cases and 132 isolated Raven cases passed. IL verification
passed for the isolated assembly. Another 72 focused compiler cases and 54
code generation and neoCLR profile cases passed. The neoCLR emitter consumes
the same async list. Native neoCLR execution was not tested.

## Method reference delegates and signature identity (2026-12-12)

Compilation owns the nominal delegate cache in both implementations. The key
uses element-wise symbol equality and reference modes, computing its hash once.
Ordinary method references avoid a temporary array of reference modes. The
by-reference path transfers locally owned arrays to immutable signatures.
Structural functions retain their parameter modes without registering CLI types.

On .NET 11, 4,822 C# parity cases, 86 adjacent tests and 13 delegate emission
tests passed. The isolated Raven assembly passed 124 cases and IL verification.
Coverage includes structural signatures on the .NET host. No native execution
or change to the metadata format is claimed.

## Compilation type construction (2026-12-12)

Both implementations consume TypeConstructionServices for target-dependent
construction. Structural functions skip nominal lookup, and nominal delegates
allocate a single argument array after resolving the definition. Tuple storage
uses the existing logical projection for wide tuples. The C# host still supplies
setup, metadata lookup, runtime policy and synthesized delegate caching.

On .NET 11, 4,818 C# parity cases, 154 adjacent tests and 47 tuple metadata
tests passed. The isolated Raven assembly passed 120 tests and IL verification.
The first-use empty tuple probe now returns System_Unit. Coverage includes
neoCLR target semantics on the .NET host, without native execution.

## Source namespace creation and indexed functions (2026-12-12)

SourceNamespaceServices supplies the source root and lazy declaration index.
Both implementations reuse existing parents, register each new segment once,
and invalidate namespace lookup after creation. They collect locations and
references in one pass shared with System namespace creation. Existing source
children no longer require a filtered member array on the common path.

The two-file regression failed before the fix. On .NET 11, 4,804 C# parity
cases and 106 adjacent tests passed. The isolated Raven assembly passed 100
cases and IL verification, including parent reuse, declaration order, function
lookup and invalidation of a cached miss. No target representation changed.

## Namespace containers and lookup (2026-12-12)

The shared lookup visits the merged root before referenced assemblies. It
caches successful lookups and only retains misses after declarations complete.
Null and empty names both map to the global namespace. Raven normalizes the
key explicitly because conditional flow attributes do not narrow a nullable
argument. Repeated declarations compare tree and span without allocating a
capturing predicate. The host still supplies setup, roots and completion state.

On .NET 11, 4,803 C# parity cases, 101 adjacent cases and 99 isolated Raven
cases passed. The isolated assembly passed IL verification. The Raven target
contract probe selected CLI carrier identity on .NET and namespace identity
on neoCLR. Native execution remains untested.

## Unit representation and source registration (2026-12-12)

Both compilers select the first matching owner without a capturing predicate
and copy declaration locations and syntax references in one pass. The runtime
contract permits a source owner on neoCLR. The .NET default searches references.
Compilation setup and publication remain in the C# host.

On .NET 11, 4,799 C# parity cases and 75 adjacent tests passed, including the
previously failing .NET enumeration regression and neoCLR source-owner coverage.
The isolated Raven assembly passed 86 shared tests and IL verification. A separate
Raven runtime contract probe confirmed source ownership is disabled for .NET
and enabled for neoCLR. No native neoCLR execution or metadata encoding change.

## Top-level program selection and macro carriers (2026-12-12)

Both implementations scan files once, retaining the first eligible empty file as
a global fallback only if no runnable file exists. Explicit Main takes precedence
within its file. The existing registry resolves macro targets. Unresolved,
ambiguous and mixed expression/declaration invocations stay in the statement list.

On .NET 11, 4,795 C# parity cases and 176 adjacent tests passed. The isolated
Raven assembly passed all 64 shared cases and IL verification. These checks cover
file order, fallback and macro target selection without running a native runtime.

## Top-level program synthesis (2026-12-12)

Both sources construct a readonly record struct containing the program,
its main method and the optional asynchronous implementation. A single
loop checks for value returns and awaits outside nested functions.
The target supplies EntryPointServices. The C# host still selects input
trees, resolves macro carriers and supplies the source namespace.

Keep cache assignment after synthesis. The async bridge regression showed
that return-type resolution can re-enter synthesis for the same tree.
An insertion-only write threw on that path. The original assignment
semantics preserve the outer call's completed result. Revisiting redundant
work during re-entry requires checking symbol registration and ownership.

All 4,786 .NET 11 bootstrap parity cases and 87 adjacent tests passed,
including the async exit-code test and target entry-point policy test.
The isolated Raven assembly passed ILVerify and 55 shared tests. The
root must have a syntax tree for its location and reference. Raven reports
RAV0403 for the explicit non-null assertion on that internal precondition.
No native runtime or metadata persistence changes were made.

## Namespace member discovery (2026-12-12)

Compilation resolves the merged namespace and its synthesized container.
NamespaceMemberLookup collects direct functions and constants first, then
the synthesized members and eligible provider members in order. Both named
and unfiltered lookup use the same classification and identity rules.
Source attribute checks walk syntax directly without binding attributes.
Provider facts still come from INamespaceMemberContainer.

All 4,780 .NET 11 bootstrap parity tests and 179 adjacent tests passed.
The isolated Raven component passed ILVerify and 18 shared tests, including
both settings for native member identity. These exercise compiler contracts
without executing a native neoCLR program. No image representation changed.

## Generic inference through nested types (2026-12-12)

The source index now calls Freeze without explicit type arguments.
Both matchers collect exact bounds from the containing type as well as
the nested type's own arguments. The change is shared by target binders
and does not change metadata persistence.

All 4,769 .NET 11 bootstrap parity cases and 52 focused tests passed.
The isolated Raven matcher passed 16 contracts. Recompiling the index
with inferred calls passed all 44 shared cases. Both isolated assemblies
passed ILVerify. No native neoCLR execution was performed.

## Source declaration index (2026-12-12)

Both sources index nested and file-scoped namespaces, types, delegates,
namespace functions and extension candidates. The compilation supplies
effective members and the file-local function predicate during construction.
The index retains neither callback. C# still owns semantic macro expansion
and composition with the registry. A shared lookup key uses ordinal name
equality, and extension trees are deduplicated per namespace in source order.

The .NET 11 bootstrap passed 4,768 parity tests. The declaration and macro
suite passed 108 cases. The isolated Raven assembly passed ILVerify and 44
shared tests covering compilation inputs and declaration lookup. No target
metadata contracts changed.

Two differences surfaced during translation. Raven requires an explicit
non-null value after string.IsNullOrEmpty, so lookups normalize a missing
name to the empty string. Inference for T inside ImmutableArray<T>.Builder
reported RAV1501 on Freeze. The port currently supplies both type arguments
explicitly pending a focused inference regression.

## Constructor closure verification (2026-12-12)

The source index port exposed an invalid receiver capture. The reduced
regression now executes and verifies, and all 88 related .NET 11 tests
pass. The isolated Raven index assembly also passes ILVerify with the
corrected C# emitter. The portable constructor sequence already initializes
the base before lowering body captures.

## Formatting boundaries in expanded documents (2026-12-12)

The existing macro expansion failure and two new shared LF and CRLF cases
reproduced before the fix. Both implementations now preserve a formatting
scope's trailing line break without reindenting the following statement.

The .NET 11 bootstrap passed all 4,765 parity tests and 136 adjacent tests.
The isolated Raven normalizer passed all 18 boundary cases and ILVerify.
The macro document integration test runs through the C# semantic model.

## Full Raven library integration at `e8469fe4e` (2026-12-12)

The isolated .NET 11 build completed in 1h44m28s with 3,219 warnings and
zero errors. The test harness initially lacked the seed reference assembly.
Using the frozen seed DLL as its compile reference allowed the harness to
build against the original output without rerunning the library build.
Both harness DLLs matched the preserved implementation hashes.

All 4,747 Raven parity tests passed with no skips. The corresponding C#
suite passed 4,683 tests. The Raven harness adds implementation-specific
contracts. This snapshot covers the parser and array store corrections,
through `e8469fe4e`. Later compilation and declaration slices still need
full integration. Logs and hashes are in
`artifacts/compiler-port/integration-e8469fe4e`.

## File scope and function body classification (2026-12-12)

Both compiler sources now collect executable globals, non-global members,
top-level Main functions and potential macro carriers in one traversal of file
and namespace members. This avoids walking type and function bodies for file
classification. C# reuses the resulting list when there are no macro candidates.
When there are candidates, the binding phase still resolves them against the
current registry. No plugin result enters the syntax cache.

The await, yield and value-return queries share a recursive search that stops
at local functions and function expressions. The tests include await loops,
yield expressions, explicit unit returns, block and file-scoped namespaces,
nested functions and a macro statement that needs semantic classification.

All 4,763 .NET 11 bootstrap parity cases and 84 focused tests passed.
The isolated Raven assembly passes ILVerify and 41 C# tests, including 19 new
shared contracts. Registry activation and entry-point synthesis still run in
C#. These syntax decisions are shared across targets. No metadata format or
runtime contract changed.

## Declaration table publication and incremental reuse (2026-12-12)

Compilation publishes a single declaration table under a lock with a volatile
read on the hot path. The shared eligibility check covers target, import,
runtime contract and core identity settings. A late handoff cannot retain a
previous table after the current table has been published. C# still owns the
separate metadata-session handoff until target composition is ported.

Each snapshot indexes trees by identity and shares completed maps for unchanged
trees. The per-tree key contains only the span and syntax kind. A replacement
with the same path and span receives its own declaration keys. This trades an
extra dictionary lookup per query for avoiding an entry-by-entry copy of all
unchanged declarations during a rebuild.

A local .NET 11 allocation probe rebuilt a table 50 times from the same 20
trees with 100 classes each, checking key identity on every iteration. Per-thread
allocations over 50 rebuilds fell from about 17 MB in the previous C# version
to 106,800 bytes in both implementations. This measures unchanged rebuilds only.
Artifacts are in `artifacts/compiler-port/declarations-20261212`.

All 4,744 C# parity cases and 82 declaration and workspace reuse tests passed.
The isolated Raven assembly passed ILVerify and 22 shared C# tests, including
concurrent first access, late reuse, edits and target changes. The neoCLR
case checks rejection of .NET declaration reuse across a target change.
It does not load native images or exercise a native runtime.

## Macro reference selection (2026-12-12)

The original C# API replaced the entire explicit list with the latest batch.
The public regression observed one reference after adding two. Both sources
now append in order. The internal selection step retains explicit entries,
discovers marked .NET assemblies once per normalized path and appends the local
partition last. It allocates a builder and a path set only when needed.
The Raven port leaves the setup-dependent public MacroReferences getter for
the activation slice. No substitute getter exposes incomplete data.

Shared C# contracts cover empty and chained inputs, local ordering, a marked
PE, an unmarked PE, missing files, non-PE inputs and duplicate paths. They
run before plugin activation. The .NET 11 bootstrap parity suite passes 4,741
tests and the isolated Raven assembly passes 35 tests and ILVerify. All 73
focused and adjacent tests pass, including the public chained-reference
regression and the reusable plugin documentation test that failed earlier.
Discovery reads host PE attributes. It does not interpret native neoCLR images
as host plugins or change either target's metadata reader or writer.

Raven reports RAV0402 on direct access to a mutable nullable local after
`??=`. The explicit assertions immediately after initialization follow the
[static nullability model](../../lang/nullability.md). The five RAV0403
warnings are intentional here. General mutable flow narrowing remains outside
this port.

## Local macro inputs (2026-12-12)

Compilation now routes whole files and mixed declarations through the Raven
local macro classifier. The shared tests check tree order and identity, mixed
projections, preservation of submission inputs and adding the .NET contracts
assembly just once. Both classifiers reuse the declaration list, avoid scanning
for transitive helpers without a macro and check the plugin marker only once.
Both implementations scan references directly to avoid a capturing predicate.

The isolated Raven assembly passed ILVerify and 33 shared C# tests covering
classification and compilation inputs. All 4,739 .NET 11 bootstrap parity cases and 44 focused tests
passed. This covers input partitioning. Macro signature compilation, activation
and execution still require the remaining compilation services.

The .NET host contracts assembly is a PE reference. Native neoCLR metadata
requires semantic references exclusively. Before enabling mixed local macros
there, separate host macro compilation references from target consumer inputs
and test the full activation path. No new native image behavior is claimed.

## Optional parameter image checks (2026-12-12)

Rechecked the shared binder fix in `d98a278e7`. All 16 focused compiler tests
passed on .NET 11, including the neoCLR host-reference binding check. The six
constructor metadata contracts passed against each existing parity assembly.
This focused rerun does not certify a new full Raven library build.

Built the Raven driver at `fb4fa492f` with the neoCLR metadata project at
`91414f7ff`. The driver and the SDK tests loaded identical metadata assemblies.
Both `--parameter-defaults` and `--extended-parameter-defaults` passed, including
explicit null, exact floating-point bits and malformed metadata rejection.

Compiled the neoCLR `samples/metadata-forwarding/parameter-defaults` library
with `--extended-cli` and compiled the consumer separately against its image.
Using the nominal test core and seed from `tests/support/cli_nominal.rs` with
the image's CoreProbe identity, the debug interpreter returned 42 for Main
and for separate entry points calling `Read(17) + 25` and `Zero()`. This checks
omitted scalar arguments, explicit override and a nominal default. It does
not exercise a full core library or native primary constructor defaults.
The debug JIT host library was unavailable. No adapter change was needed.
Local artifacts are in `artifacts/compiler-port/optional-review-20261212`.

## Compilation inputs and submission chains (2026-12-12)

The partial Raven Compilation now owns input construction, ordinary and
macro tree partitions, references, generator diagnostics, renamed copies,
compilation references and ScriptCompilationInfo. The submission chain keeps
the nearest previous reference first, uses supplied images when available
and avoids adding duplicate predecessors. The previous-reference helper is
private to Compilation in Raven until the rest of SubmissionCompilationState
is ported. Explicit metadata settings suppress the host reference fallback.

This is the input portion of the constructor. Target service composition,
macro activation, binding, semantic setup and emission still require their
remaining compiler dependencies. The target and semantic routing fixtures now
use real Compilation.Create owners instead of uninitialized objects.

Six shared tests pass against C# and an isolated Raven build including the
incremental plan and CompilationReference. The harness uses assembly aliases
to select the new types and grants the probe internal access to a copy of the
earlier Raven library. ILVerify passes. On .NET 11, 4,737 C# parity cases and
41 focused script, configuration and routing tests pass. The neoCLR checks
cover input policy and semantic provider routing only.

The static factory now calls `ScriptCompilationInfo(...)` directly. The shared
binder resolves the type despite the same-named nullable instance property.
See [static factory lookup](syntactic-and-semantic-stabilization.md#static-factory-lookup-2026-12-12).

## EditorConfig diagnostic and generated-file options (2026-12-12)

Both implementations read severity and generated-file properties in a single
pass. Discovery results and section matchers are reused per source directory
within that call. A later call reads edited files again. An empty source set
still uses the project anchor for severity only. Ordered source deduplication
preserves the first occurrence and the last matching override wins.

The 21 shared contracts cover severity names, wildcard defaults, malformed
keys, glob expansion, root boundaries, override precedence, changes between
calls and single enumeration. All pass on .NET 11 against both implementations.
The isolated Raven component references the prior Raven library with friend
access for internal CompilationOptions members. ILVerify passes. C# parity
passes 4,731 tests and 67 focused diagnostics and workspace tests pass.
This host configuration change requires no new target metadata encoding.

A warmed local ApplyOptions probe using 128 source paths in one directory and
one two-extension glob measured 4,533,024 managed bytes on the calling thread
before the change, 114,280 in updated C# and 114,472 in Raven. These figures
describe that fixture only. Distinct directories can still share ancestors
whose files are parsed once per directory. Consider broader per-call reuse
if profiling identifies that cost.

## Compiler file extensions (2026-12-12)

Both sources compare the final extension as a span with ordinal case-insensitive
matching. The source extension array retains .rvn and .rav in order. Project
detection remains separate. Fourteen C# cases run against both versions,
including null argument names and non-source paths. C# parity passes 4,710 tests
and ILVerify accepts the isolated Raven assembly.

On .NET 11 a local probe warmed up both methods and measured zero current-thread
managed bytes for 100,000 pairs of successful legacy-source and project checks
in each implementation. This measurement excludes initialization. This is a
compiler host utility and does not change the target runtime contract.

## Analyzer selection by name and category (2026-12-12)

Both paths read the simple type name once. Wildcards and category selectors
only enable analyzers. The compatibility key UnusedVariableAnalyzer selects
UnusedLocalAnalyzer and UnusedParameterAnalyzer. The Raven source uses the
three configuration names directly until the analyzer classes are ported.
The C# source retains nameof references to those classes.

All 15 shared name-set tests pass against the original C# and isolated Raven
implementations. ILVerify passes. The refactored C# suite passes 4,696 parity
cases and 55 focused analyzer and project configuration cases on .NET 11.
This host policy is independent of the selected output runtime.

## Analyzer execution options (2026-12-12)

The Raven class stays open for existing subclasses. An explicit constructor
preserves the named optional arguments and getter-only properties. The three
shared C# tests pass against both implementations on .NET 11. ILVerify accepts
the isolated Raven assembly. C# parity passes 4,686 cases and 39 adjacent
diagnostic and workspace cases pass. These host settings do not change either
target's metadata format. This slice follows the e8469fe4e integration snapshot.

## Array store index preservation (2026-12-12)

Three .NET mutation regressions and the Raven parser attribute merge failed
with InvalidProgramException before the fix. On .NET 11, 121 array and mutation
tests and 4,683 C# parity cases now pass. All 68 expression contracts pass on
the isolated Raven expression and pattern parsers rebuilt with this seed.
ILVerify accepts the complete paired parser assembly, including ConcatSyntaxLists.
The earlier full library requires a rebuild to pick up the corrected emission.
The separate neoCLR portable path was inspected only.

## Parenthesized names at statement boundaries (2026-12-12)

Both parser implementations use the same cast lookahead for lambda detection
and parenthesized expressions. All four new boundary cases failed on the old
C# parser. C# parity passes 4,682 tests and 75 adjacent tests pass. The original
grouped prelude probe now emits. The 67 shared expression tests also pass with
the Raven expression and pattern parsers compiled together against the ported
library. The isolated test harness adds friend access to copies of the assemblies
and aliases the new expression parser. Pattern parsing checks its parent by
type identity, so both parser types must come from the same assembly.

ILVerify also found a separate stack underflow in ConcatSyntaxLists at an
array store with a postfix increment. It reproduces in the earlier full library.

## Default imports and Optional convention (2026-12-12)

The three shared contracts check the exact multiline constant, SourceText,
the parsed global block with ten imports and the Optional convention names.
All three pass in isolation against both implementations on .NET 11. ILVerify
accepts the emitted Raven component. The C# parity suite passes 4,678 tests.

The full integration snapshot at 6050944de separately passed 4,729 Raven
tests with no skips. The library built with 3,215 warnings and no errors.
Its SHA-256 matches the test copy
(`44683fbaecef640471dc57f12a253ff159dd3e919fef86b0c6ed82ccbfda0b14`).
That build predates the scripting and prelude slices.

## String constant binding (2026-12-12)

The original prelude probe failed with three RAV0171 diagnostics. The corrected
seed emits all three constants. The focused run passes 75 tests covering .NET 11
literal metadata, neoCLR semantic binding with host references, rejection of
runtime calls, copied constants and adjacent string behavior. Native execution
was not tested. A separate probe still reports RAV0103 on a parenthesized
unqualified field reference in a constant initializer.

## Script submission runtime (2026-12-12)

SubmissionRuntime uses AsyncLocal to restore the previous context on disposal.
The result flag distinguishes an explicit null from a submission without a result.
The shared tests exercise caller-owned storage, repeated disposal, async context
isolation and the public generic calls used by SubmissionCodeGenerator.

All five contracts passed against the emitted Raven component and all its methods
passed ILVerify. C# parity passed 4,675 tests and four existing code generation
tests executed against the C# runtime on .NET 11. The script compiler and execution
session still depend on the unported Compilation implementation. The full library
snapshot at 6050944de predates both scripting slices.

## Script reference discovery and options (2026-12-12)

Both resolvers track full paths using the existing ordinal case-insensitive
comparison and create a reference only on first insertion. Explicit appends
preserve caller order and duplicates. ScriptOptions retains reference identity,
a private constructor, and getter-only properties.

Five shared contracts passed against the emitted Raven component and C#
parity passed 4,670 tests. The .NET 11 component passed ILVerify. Inspection
confirmed the explicit constructor avoids a redundant primary parameter field.
The integration snapshot at 6050944de predates this slice. These .NET host
paths do not change native metadata readers or writers.

## Target framework resolver and utilities (2026-12-12)

TargetFrameworkResolver and TargetFrameworkUtil now use the ported reference
pack paths and framework monikers. Discovery shares root selection and wildcard
escaping with direct pack lookup. It streams directory names and builds each
filter once. The shared tests exposed two failures in the original C# scan.

On .NET 11, 30 framework tests and 4,665 C# parity cases passed. All 24 shared
framework cases passed against a standalone assembly compiled from the six
Raven framework sources using only framework references. ILVerify accepted
the complete component. This is host discovery and leaves neoCLR image APIs
unchanged.

## Reference pack discovery on .NET (2026-12-12)

ReferenceAssemblyPaths preserves root priority, exact version precedence,
prefix and wildcard filtering, stable version ranking and fallback to older
packs containing the requested framework. Both implementations build the
filter once per pack and rank framework names directly. The unused duplicate
version selector was removed from C#.

Eight shared C# filesystem tests passed against each implementation using
temporary pack directories. C# parity passed 4,658 tests. The emitted Raven
component passed ILVerify on .NET 11. Full library integration remains pending.
This host helper does not change neoCLR metadata discovery or persistence.

## Struct constructor initialization (2026-12-12)

The unported MethodBodyGenerator now shares the existing value initialization
path with synthesized value constructors. Two .NET verification regressions failed
before the fix. All 82 focused and adjacent tests now pass, including constructor
delegation, inherited record behavior and neoCLR-configured semantic checks.
ILVerify also accepted the entire emitted reference pack component. Native
neoCLR execution was not exercised.

## Method group input matching (2026-12-12)

The C# and Raven implementations now retain a fallback while checking for an
identity match on known inputs. The conversion-first regression and the .NET
LINQ execution test both failed before the fix. All 24 focused tests now pass,
along with 4,650 C# parity cases. The emitted Raven inference component passed
18 shared tests and IL verification against a friend-access copy of the Raven
library. The full reference pack resolver now emits and runs, with a separate
value constructor verification issue tracked during the port.

## Code generation debug helpers (2026-12-12)

CodeGenFlags reads both environment switches when initialized. DebugUtils keeps
the DEBUG conditional attribute and void return on both CLI overloads. A disabled
flag skips predicate evaluation. The tests isolate initialization in collectible
load contexts and restore process state after each check.

All ten .NET contracts passed against the emitted Raven component, which also
passed ILVerify. C# parity rose from 4,638 after declaration lookup to 4,648.
Both ports await the next full Raven library build.

## Symbol declaration lookup (2026-12-12)

Both implementations scan declaration references directly and stop at the first
match. Syntax lookup compares nodes. Span lookup requires the same tree and span.
Four shared tests pass against the emitted Raven component with the current Raven
library, including equal offsets in distinct trees and span-backed references.
ILVerify passed for the component.

The preceding full integration at `046536379` passed 4,698 Raven tests and
4,634 C# tests on .NET 11. The Raven build took 1:49:47 with 3,193 warnings
and zero errors. The library and harness DLL hashes matched. This run predates
the declaration helper and does not establish native neoCLR execution.

## Decimal value-contract port (2026-12-10)

Translated DecimalValueContracts with the same literal, constant-local, unary,
binary and conversion rewrite rules. Both implementations now use the existing
BinaryOperatorServices interface instead of requiring the whole Compilation.
The current caller already implements that service, so no adapter or allocation
is introduced. Target-selected decimal types and metadata symbols still supply
the constructor/operator contracts; native admission remains capability-owned.
No Reader/Writer API or persistence format changes are needed.

Eight shared C# contracts cover exact decimal bits (including negative zero,
scale 28 and maximum value), eligible/missing constructors, all eleven binary
operator mappings and checked variants, unary operations, constant locals,
small-integer widening, operand identity and missing/ineligible/user-defined
conversions. The actual Raven component uses compiled Raven symbols and bound
nodes from the last complete library. Its validation includes full ILVerify, not
only observable execution; earlier abrupt/null-block findings were fixed in
separate compiler commits before this port.

Production evidence is in `artifacts/compiler-port/decimal-production-20261210`.
The pre-change service/signature baseline passes 23 checks; the expanded focused
suite passes 31. C# parity passes 4,634 cases; all eight translated Raven contracts
and full component IL verification pass. Both core frameworks build, and
formatting/diff checks pass.
Modern .NET component execution does not establish native decimal execution,
complete Raven compiler integration or self-hosting.

Follow-up: measure decimal metadata member enumeration during larger compilations.
Any indexed lookup must preserve metadata-name matching and overload eligibility;
replacing it with source-name lookup without proving equivalence is unsafe.

## Null-valued block emission stabilization (2026-12-10)

Reconciled the queued null-block correction after abrupt-flow stabilization.
Statically null results no longer widen through object-typed temporaries before a
narrower reference return: evaluate once, discard the known-null value, perform
cleanup, then materialize null when requested. Existing typed/captured locals
retain their rules. This avoids a temporary and introduces no heap allocation.
The .NET expression emitter is still unported; native scoped value-block disposal
remains a separate admission gap, not a language restriction. No Reader/Writer or
image-format changes are involved.

Production baseline: four runtime-plus-verification regressions fail ILVerify,
while 13 adjacent tests pass. After the fix, all 23 focused/adjacent checks pass,
including abrupt blocks and interface coalescing; all 4,626 C# parity cases pass.
Both core frameworks build and formatting/diff checks pass. Evidence:
`artifacts/compiler-port/null-block-production-20261210`. Modern .NET only; the
next decimal helper component will exercise this correction in translated Raven.
Full Raven integration and native execution remain separate gates.

## Interface coalescing emission (2026-12-10)

The translated callable adapter exposed a CLI stack join selecting a different
shared interface from the bound result. The .NET emitter now stores each selected
operand into a local of the declared interface type before loading the result.
Single evaluation, lazy fallback and terminal fallback behavior remain intact.
No heap allocation, shared binding rule or metadata Reader/Writer API changes.
The emitter is an unported C# owner; native lowering remains independently owned.

Validation: 21 baseline coalescing checks pass; both reduced interface cases fail
IL verification before the fix. All 53 focused/adjacent checks now pass, including
source-interface runtime/verification and neoCLR host-reference inference. The
imported-interface adapter component passes full IL verification and three runtime
contracts. C# parity passes 4,626 cases with the pending adapter tests linked.
Core builds pass net10.0/net11.0. See [emission details](interface-coalescing-emission.md)
and `artifacts/compiler-port/interface-coalesce-20261210`. Complete Raven integration
and native execution are not claimed.

## Reflection.Emit adapter port (2026-12-10)

Translated ReflectionEmitTypeMapper, ReflectionEmitTypeDefinitionBuilder,
ReflectionEmitCallableDefinitionBuilder and ReflectionEmitCapabilities. The Raven
sources retain the C# object identities, primary constructors, caller-provided CLI
flags and bounded capability profile. Callback signatures use Raven function
types. Primitive, array, managed-reference, nominal and owner-parameter mapping
remain behind the shared emission contracts; Reflection.Emit handles remain owned
by the .NET adapter. Native neoCLR adapters continue to use their own handles and
admission policies. No metadata Reader/Writer API or persistence format changes.

The component is emitted against the last complete Raven library's collaborators,
including its EmissionType record struct, rather than recompiling those plans in
the test component. This exposed and led to the cross-assembly struct-copy fix.
Three C# contracts are linked into both parity projects and execute against the
translated adapters. They check all primitive mappings and failure behavior,
physical type/method signatures and flags, plus the bounded admission profile.

Evidence: `artifacts/compiler-port/reflection-emit-production-20261210`; the
pre-port targeted baseline passed 65 checks and the expanded focused run passed
68. The final C# parity passes 4,626 cases and all three emitted Raven contracts pass.
Full component IL verification also passes after the separate interface-coalescing
emitter correction (5b27f145e). Final component/parity evidence is in
`artifacts/compiler-port/interface-coalesce-20261210`.
This component validation is modern .NET only. Complete Raven library integration
and self-hosting remain future gates; no native execution or RavenDoc generation
is claimed.

## Imported struct copying and metadata signatures (2026-12-10)

The Reflection.Emit adapter translation exposed a cross-assembly `with` gap.
Nominal structs now use value copying independently of source-record identity,
without invoking copy constructors. Writable instance-member checks reject
readonly fields, inaccessible/getter-only setters and static members. The shared
binder/lowerer remain unported C# owners; their eventual ports must carry this fix.

Imported init-only setter calls additionally lost `IsExternalInit` return modifiers.
The .NET emitter routes these setters through metadata normalization; both C# and
Raven normalizers preserve imported signatures for direct and constructed PE
methods. Reader/Writer APIs and native image layouts remain unchanged. The native
CLI bridge document records the encoding and distinguishes native initialization
contracts from CLI modifiers. neoCLR host-reference semantics pass without a
claim of native record emission or execution.

Validation: initial runtime regressions failed in all three init-setter cases;
79 combined focused/adjacent checks now pass, including six Raven/C# producer and
Raven-consumer struct cases, rejected members and neoCLR-configured semantics.
Both core frameworks build; all 4,623 C# parity cases and nine translated Raven
normalizer contracts pass. The latter exposed the independently committed abrupt
block fix and now pass affected-method IL verification. Evidence:
`artifacts/compiler-port/record-value-copy-20261210`. Complete Raven integration
remains pending; no RavenDoc generation was run.

Follow-up: audit missing-WithX diagnostics before successful reference-type clone
fallbacks separately; that possible issue is not claimed fixed by struct copying.

## Abrupt block emission stabilization (2026-12-10)

The metadata-normalizer parity run exercised a translated method whose persisted
maximum stack was too small. Reconciled the queued abrupt-block correction:
.NET result bookkeeping stops after expressions that unconditionally transfer
control. Shared abrupt-flow facts already exist in C# and Raven; both emitter
owners remain unported C#. Native portable statement normalization already
handles these terminal blocks. No Reader/Writer API or image schema change.

Four production-baseline return/throw/resource cases failed with invalid IL;
the corrected emitter passes all four. Sixteen adjacent baseline checks passed.
The affected translated normalizer method changes from ILVerify stack overflow
to verification success, and all nine component contracts execute successfully.
See [emission details](abrupt-block-emission.md) and evidence in
`artifacts/compiler-port/record-value-copy-20261210`. This is modern .NET component
validation, not full Raven integration, self-hosting or native neoCLR execution.

## Known method-group lookup optimization (2026-12-10)

After the cold-query correctness fix, reconcile the local BlockBinder optimization:
collecting an already identified method group skips the final lexical type lookup,
whose result would be discarded by the method filter. The ordinary LookupSymbols
entry point retains the search. All other lookup stages and deduplication order
remain intact; method and type identity keys cannot suppress each other.

The 199-check production baseline covers cold/query-order collisions, overloads,
invocation operators, imports, lexical scope and semantic caching. All 199 checks
also pass after the change, as do all 4,622 C# parity cases. The C# library builds
for net10.0 and net11.0. Two repeated-call probe runs preserve diagnostics and
method selection at 1, 25 and 100 calls. At 100 calls current-thread allocations
fall from about 398.3 MB to 185.9 MB in both runs. These are local allocation
measurements, not a whole-compiler benchmark; elapsed times are noisy and do not
establish a throughput improvement. Evidence: `artifacts/compiler-port/method-group-production-20261210`.

BlockBinder remains an unported shared C# owner. Carry this local optimization
into its eventual Raven translation. No target mappings, metadata Reader/Writer
contracts, image encodings or CLI bridges change. Existing target-configured
semantic checks do not establish native neoCLR execution. Keep this commit separate
from the preceding semantic correctness change and following adapter port.

## Cold lexical invocation query stabilization (2026-12-10)

Reconciled the queued v2 SemanticModel correction with the current port branch.
Available invocation lookup now checks the lexical scope before constructor
shorthand. A containing or inherited method group causes the shortcut to decline
and leaves overload resolution to contextual binding. The scope probe retains
source-namespace declaration-completion suppression. This fixes cold query answers
without introducing a new semantic cache or changing target-specific policy.

The 24-case pre-change matrix passes 18 and fails six cold collision cases.
The 120 adjacent declaration-laziness, caching, node-interest and lexical-scope
checks pass before the change. The production matrix additionally asserts the
first invoked-name answer and has two neoCLR-configured host-reference checks.
All 146 post-change focused/adjacent checks pass, including the strengthened
first-query assertions, both neoCLR cases and the existing lazy-state contracts.
Both C# library targets (net10.0/net11.0) build and all 4,622 C# parity cases pass.

SemanticModel remains a shared unported C# owner, so no Raven counterpart is
claimed or fabricated for this slice. Carry the correction into its eventual
translation; the next full Raven batch uses this corrected C# seed. No grammar,
metadata Reader/Writer API, persistence encoding or CLI bridge changes are needed.
The neoCLR cases check shared semantics, not native execution. No RavenDoc site
generation was run. Evidence: `artifacts/compiler-port/cold-invocation-production-20261210`.
Keep the separate queued method-group allocation optimization in its own commit.

## Enum fallback reachability stabilization (2026-12-10)

The framework-moniker port exposed RAV2103 incorrectly treating declared enum
members as the complete runtime domain. Preserve declared-member exhaustiveness
for missing-case queries, but use underlying integral coverage for direct enum
reachability. Propagate the runtime-domain distinction through nullable inputs
and nested union/tuple coverage in both C# and Raven. Nested enum domains remain
conservative like other integral payloads. Only arms before a fallback can make
it unreachable; later arms retain their own unreachable-arm errors.

The shared C# binder selects the runtime coverage mode; it is not yet ported.
The paired evaluator and nested coverage helper are ported and validated against
shared C# tests. No syntax, target default, metadata image encoding or reader/writer
API changes are needed. Both target configurations use the shared semantic fix;
unknown underlying enum domains cannot justify a redundant-fallback warning.

Validation: the pre-change pattern suite passes 377 tests; six of eight new
semantic cases expose the defect. After the fix, 400 focused/adjacent checks,
181 remaining pattern checks, 4,622 C# parity cases and all 33 contracts against
the emitted Raven component pass. The C# library builds for net10.0 and net11.0.
A separate .NET 11 runtime test proves both named values and an unnamed value
reach their correct arms. The real Raven framework-moniker sources emit without
RAV2103. Two neoCLR-configured semantic cases use host references; no native
metadata persistence or neoCLR execution is claimed.

Evidence and hashes: `artifacts/compiler-port/enum-fallback-20261210`. The component
harness uses an isolated collaborator assembly with a test-only friend attribute;
it does not modify the complete Raven production assembly. The last full Raven
integration remains the optional-parameter batch; these evaluator changes join
the parser and framework types in the next full integration batch. No RavenDoc
site generation was run.

## Framework moniker and version records (2026-12-10)

Ported FrameworkId, TargetFrameworkMoniker and TargetFrameworkVersion with explicit
public type visibility, record value equality and static helper declarations.
The paired C# and Raven implementations fix compact .NET Framework versions,
whole-input regex anchoring, platform names without versions, netcoreapp prefixes
below .NET 5, revision/build preservation, and recursive fallback formatting for
unknown framework identities. Constructors remain qualified System.Version calls;
TryParse calls exercise the preceding same-name invocation correction.

The baseline passes eight cases and fails four; the known recursive no-Raw case
was excluded from baseline execution to avoid crashing the host, then enabled for
post-fix tests. All 13 focused/adjacent tests and 4,616 C# parity cases pass. Both
C# framework builds pass (.NET 10/.NET 11). All nine shared contracts pass against
the actual emitted Raven component using only framework references, including
public/sealed API shape, equality/hash/copy behavior, formatting and undefined enum
values. The final Raven source preserves Normalize/TrimVersion/Cap as static local
helpers; its emission and contracts were rerun. Runtime execution is .NET 11,
not .NET Framework, nanoFramework or native neoCLR execution. Full Raven library
integration of these new source files awaits the next batch.

This .NET framework-identity slice does not select neoCLR image persistence or
change metadata reader/writer APIs. Inspection found no direct use of these types
in the native metadata adapter; framework reference resolution remains separate
from target-owned metadata loading/emission. The compiler target guide records
that boundary. .NET remains the default. No RavenDoc generation was performed.

The runtime contracts exposed a false RAV2103 warning for defensive enum fallbacks.
The separate enum-reachability slice above fixes it while preserving those arms.
Evidence, compiler and component hashes: `artifacts/compiler-port/framework-moniker-production-20261210`.
Formatting and diff checks pass.

## Same-name method invocation stabilization (2026-12-10)

Framework-moniker translation exposed `Version.TryParse` when a Version property
is also in scope. Shared binding now retains static and instance candidates until
overload selection, then materializes a value receiver only for an instance call.
This preserves static getter non-evaluation, instance getter evaluation exactly
once, mutable struct storage, generics, accessibility and nullable/static-context
diagnostics. The target ABI contract governs nullable-reference normalization.
Binder remains an unported C# dependency; there is no duplicate Raven binder to
patch or target policy change.

Six of the initial ten regressions fail on the current baseline; all thirty
adjacent cases pass. The final suite passes all 42 focused/adjacent cases, including
two additional checks for struct mutation and neoCLR-configured semantic binding
with host references. Both C# framework builds pass (.NET 10/.NET 11), and all
4,607 C# parity cases pass. Runtime execution is .NET 11; the neoCLR case queries
semantic-model diagnostics and does not qualify native emission or execution.
Its initial compilation-wide diagnostic query correctly rejected missing native
core configuration; that failed harness check is retained in the evidence.

The language-reference source used by the website documents receiver identity and
selection, separately from constructor shorthand and function-value conversions.
Those paths remain to audit; this slice does not silently define their limitations
as language rules. Formatting/diff checks pass; no syntax/grammar/highlighting or
RavenDoc generation change. The next complete Raven library batch will consume this
corrected C# foundation. Evidence: `artifacts/compiler-port/same-name-production-20261210`.

## Predefined types in match-arm expressions (2026-12-10)

The framework-moniker port exposed match-arm recovery treating predefined type
keywords as a following pattern instead of an expression after `=>`. Both C# and
Raven expression parsers now recognize the same eighteen predefined type starters
already accepted by primary-expression parsing. Keyword-first/postfix forms,
single/multiline arms and missing-expression recovery retain the same contract.

The current baseline fails 68 of the 73 new shared parser cases; all 96 adjacent
cases pass. After the correction, all 169 focused/adjacent tests and 4,607 C# parity
tests pass. Both C# framework builds (.NET 10/.NET 11) pass. The actual translated
ExpressionSyntaxParser emits with the current C# compiler, and all 73 contracts
pass against that component on .NET 11. Its parser collaborators come from the
previous complete Raven library. An isolated reference copy adds only test friend
visibility for that harness; production assemblies are unchanged. This is component
validation; the updated parser awaits the next full Raven library integration batch.

The language reference clarifies existing expression syntax. No grammar production,
TextMate scope, target policy or language-service API changes. Syntax tests are
classified Shared; no native neoCLR execution is claimed. Formatting and diff checks
pass; no RavenDoc generation. Evidence:
`artifacts/compiler-port/match-predefined-production-20261210`.

## Optional-parameter metadata stabilization (2026-12-10)

Full-library integration exposed missing optional flags/default constants on six
ported constructor APIs. Document diagnostics could bind their default expressions
through declaration binders and cache error expressions before signature completion.
The shared C# foundation now gives parameter defaults an expression binder with
the declared parameter type as context. Binder and SemanticModel are not yet
ported; no Raven-source workaround or emitted-metadata patch is introduced.

The original compiler failed all six initial class/record query-order regressions.
Current validation passes 60 focused and adjacent tests, including diagnostics
followed directly by emission, optional metadata, reflective omitted-argument calls,
union-case defaults and neoCLR-configured semantic queries with host references.
The shared C# parity suite passes 4,534 cases, including six new constructor metadata
contracts. Test copies match the fixed compiler hash. These runtime checks execute
on .NET 11; they do not establish native neoCLR execution or metadata encoding.

The December 3 full Raven integration run was interrupted before producing a new
library. Its replacement builds the complete current Raven library in 1:14:55
with 3,193 warnings and no errors. The C# consumer harness now builds without the
previous missing-argument errors, and all 4,598 Raven parity tests pass with no
failures or skips. This validates the current ported library, including the pending
callable declaration batch; unported compiler services remain C# dependencies,
so it does not establish self-hosting or a bootstrap-stage transition.

The produced Raven DLL has SHA-256
`701ad20b2e5f38dc04f4ca27020a6b2397963657688799120ca4fba3225ee4e5`;
the fixed C# seed has SHA-256
`29d6f275be68f79b24b199a2d1639be8a83c81921c1f85f08a7fffd25910f834`.
Both match their parity-harness copies. Logs, preserved assemblies and the reviewed
manifest are retained in `artifacts/compiler-port/optional-metadata-20261210`.
Formatting and diff checks pass. No RavenDoc generation is involved.

## Callable declaration admission (2026-12-03)

Ported SourceCallablePlan's declaration/admission portion, EmissionOverrideKind and
ICallableDefinitionBuilder. Preserve source/physical ownership, namespace snapshots,
capability-specific visibility, record cloning, accessor bodies, constructor
initialization checks and bounded Object override classification. C# TryLowerBody
is extracted unchanged into SourceCallablePlan.Lowering.cs; that adapter remains
unported with Compilation/SemanticModel and LinearMethodBody. No body-lowering stub
or reduced target admission is introduced into Raven.

Both sources use a mutable namespace local and explicit initializer/union-anchor
captures. Raven additionally uses explicit nullable captures and assertions for
proven successful outputs, following its documented conditional-flow boundary.
The original clone-policy regression is consolidated into the new shared suite.

Nine contracts pass against original C#, the extracted C# candidate and emitted
Raven. They cover custom clone services, namespace/record snapshots, builder
identity and physical names, visibility rejection, authored methods/functions,
accessor bodies, invalid declarations, override depth limits, and constructor
initialization admission. Production validation builds .NET 10/.NET 11, passes
4,528 C# parity cases and 58 focused/adjacent .NET 11 tests. All nine contracts pass
against the promoted Raven declarations compiled with current source-container
services and the actual Raven assembly-symbol implementation. Compiler DLL hashes
match both test copies; formatting and diff checks pass. No native execution,
grammar/highlighting change or RavenDoc generation is involved.

Evidence: `artifacts/compiler-port/callable-declaration-plan` and
`/tmp/raven-callable-plan-production-*.log`. Full Raven library integration of this
batch remains pending; isolated component execution is not self-hosting.


## Callable-plan record policy boundary (2026-12-03)

Reviewing SourceCallablePlan identified a concrete Compilation dependency for the
record-clone name as well as its unported body-lowering method. SourceContainerServices
now declares RecordCloneMethodName in both C# and Raven. Compilation delegates to
the target Runtime Contract, and declaration admission reads the source assembly's
services directly. Existing target defaults and all admission predicates remain.
The callable plan itself is not yet translated; its lowering dependency remains
explicit rather than being replaced by a stub or a reduced admission subset.

The 24-case targeted baseline passes. Production validation builds both C#
frameworks, passes 25 focused .NET 11 cases and all 4,519 C# parity cases. The new
regression supplies custom source services without a Compilation, verifies admission
under its configured clone name, then verifies rejection after that name changes.
The shared source-container test implementation supplies the new contract member.
Raven's interface declaration is updated; no new full Raven library validation is
claimed. Formatting/diff checks pass; no native execution or RavenDoc generation.
Logs: `/tmp/raven-callable-plan-boundary-*.log`.


## Complete union declaration discovery (2026-12-03)

Ported SourceUnionDeclarationPlan and SourceUnionTypeDeclaration as records.
Discovery retains the entire owned graph before target admission: uncalled methods
and accessors, deduplicated methods/cases, nested ordinary types and immutable
member snapshots. Generic case companions precede their cases; parenthesized
alternatives do not invent companions. Metadata ownership remains distinct from
semantic carrier ownership. A nullable accessor uses an early-return capture in
both sources, preserving Raven's explicit nullability rules without suppression.

The current baseline passes all nine shared contracts and five existing
SourceUnionDeclarationPlan tests. Production validation passes both C# framework
builds (.NET 10/.NET 11), all 4,519 C# parity cases and 42 focused/adjacent .NET 11
tests. All nine shared contracts pass against the actual Raven source compiled in
isolation. Compiler DLL hashes match the production and parity test copies;
whitespace formatting and diff checks pass. No grammar, highlighting, Runtime
Contract configuration, native execution or RavenDoc changes are involved.
Evidence: `artifacts/compiler-port/union-declaration-plan` and
`/tmp/raven-union-plan-production-*.log`. Full Raven library integration remains
pending for this batch; these component results do not establish self-hosting.


## Portable admission and source plans (2026-12-03)

Ported EmissionCapabilities, EmissionDeclarationKind, CallableSignature,
SourceTypePlan, ITypeDefinitionBuilder, SourceInterfacePlan and its method/property
records. Logical admission remains separate from backend-owned physical metadata
and executable operations. Capability snapshots and defaults, generic/variance
constraints, interface ownership, managed-reference/out parameters and function
transport restrictions retain their C# behavior. All 64 Boolean capability
properties and all 31 declaration enum members match; enum order is unchanged.

Both sources now annotate failed callable-signature outputs as nullable with
NotNullWhen(true), and cache a repeated declaring-owner lookup. Raven uses an
explicit assertion after successful TryFunction because conditional flow metadata
deliberately does not refine Raven storage. This follows the documented language
boundary, not a new compiler workaround or a changed nullability rule. The porting
procedure records the distinction. Redundant translated loop blocks and punctuation
spacing were removed; primary constructors and local declarations are formatted.

The original 17 shared contracts pass on the prior compiler. Production builds
pass for .NET 10 and .NET 11. All 4,510 C# parity cases, 67 focused/adjacent admission
tests and 29 nullability tests pass on .NET 11. All 18 contracts pass against the
actual Raven declarations compiled in isolation, including the added nullable
metadata contract. Production and parity test compiler hashes match; formatting
and diff checks pass. No native neoCLR execution, new grammar/highlighting token,
Runtime Contract configuration or RavenDoc generation is involved.

Evidence: `artifacts/compiler-port/portable-admission` and
`/tmp/raven-portable-admission-production-*.log`, plus the nullability test log.
The next full Raven library batch must incorporate these declarations; this
isolated result does not replace the previous full integration checkpoint.


## Explicit integer/pointer conversion stabilization (2026-12-03)

Shared classification now admits explicit conversions between pointers and the ten
integer types, retaining implicit rejection and exclusion of Boolean, character,
floating-point and decimal types. General emission uses native-unsigned numeric
conversion semantics. Portable lowering retains type and instruction capability
checks and leaves managed-reference/address conversions on their existing paths.
The three implementation owners remain C# foundations awaiting translation; the
ported Conversion contract already carries IsPointer.

The production baseline passed 15 of 27 contracts: all ten runtime cases and both
target classification cases failed. Production validation now builds the compiler
for .NET 10 and .NET 11, passes 173 focused/adjacent .NET 11 tests (including 28 new
conversion contracts), and passes all 4,492 C# parity cases. Runtime cases compare
boundary values against compiled C# methods on this 64-bit host without memory
dereferences. Controlled neoCLR classification and portable capability denial are
covered; native execution and 32-bit behavior are not established. Compiler DLL
hashes match both test copies. Whitespace formatting and diff checks pass.

The checked-context audit confirms the existing RAV0373 lowering limitation;
checked support and pointer/null comparison remain separate stabilization work.
No new syntax, grammar token, runtime configuration or RavenDoc generation.
Evidence: `artifacts/compiler-port/pointer-conversions` and
`/tmp/raven-pointer-conversions-production-*.log`. The full Raven integration
checkpoint remains unchanged by this C# owner correction.


## Pointer comparison stabilization (2026-12-03)

The linear-emission baseline exposed missing shared pointer comparison binding.
C# and Raven operator lookup now preserve both pointer operands and select the
target Boolean result for all six comparisons. General .NET emission uses
unsigned native-address semantics; portable lowering requests its existing
unsigned comparison/equality operations and retains the final capability check.
ExpressionGenerator and LinearMethodBody remain unported C# owners.

Six direct operator contracts pass against isolated Raven source. The prepared
candidate previously passed 24 target/binding/runtime/capability regressions, all
of which failed on the original seed. Production validation additionally covers
void-pointer versus typed-pointer comparisons. Runtime checks use zero, one,
all-bits-set and high-bit addresses without dereferencing memory. neoCLR cases
exercise controlled binding and portable lowering, not configured native output
or execution. Production validation builds both C# frameworks, passes all 242
focused/adjacent .NET 11 tests (including the two prior failures), and passes all
4,492 C# parity cases. Compiler DLL hashes match the production and parity test
copies; whitespace and diff checks pass.

The language spec, runtime-contract and CLI-bridge notes record ownership and
validation limits. No new syntax or grammar token is involved. Integer/pointer
conversions and pointer/null comparisons remain separate stabilization work.
Evidence: `artifacts/compiler-port/pointer-comparisons` and
`/tmp/raven-pointer-comparison-production-*.log`. The full Raven library will
incorporate the operator correction in the next batch; no RavenDoc generation.

## Linear emission value contracts (2026-12-03)

Extracted LinearInstructionKind, LinearInstruction, ILinearMethodBuilder,
LinearBodyFailure and EmissionType from the C# lowering implementation and ported
the declarations to Raven. The remaining LinearMethodBody implementation is
byte-for-byte unchanged after whitespace formatting. Enum names and ordinal order
match. Backend metadata handles and lowering policy remain outside these shared
value contracts; this does not claim that LinearMethodBody itself is ported.

Ten shared contracts pass against isolated Raven declarations: defaults,
record copying/equality/deconstruction, source-node and symbol identity,
readonly/init-only metadata, sealed record metadata and builder API shape.
The current adjacent baseline passes 111 of 113 tests. The two existing
PortablePointerSignatureTests equality/inequality failures still report RAV0024;
they remain an explicit stabilization follow-up, not accepted target semantics.
Production validation builds both C# frameworks, passes all 4,486 C# parity cases,
and passes 121 of 123 focused/adjacent .NET 11 cases with only those same two
baseline pointer failures. All ten new contracts pass. Compiler DLL hashes match
the test copies; whitespace/diff checks pass. Evidence: `artifacts/compiler-port/linear-contracts`
and `/tmp/raven-linear-contracts-production-*.log`. The next full-library batch
will incorporate this slice; no native execution or RavenDoc generation occurred.

## Portable primitive signature foundations (2026-12-03)

Ported EmissionPrimitiveType/EmissionPrimitiveTypes/IEmissionTypeMapper,
PrimitiveCallableSignature and CallableReferenceTable. Logical compiler symbols
remain distinct from backend-owned physical handles. The Raven importer uses a
function type and explicit private dictionary. Both implementations retain the
canonical symbol comparer, forward-definition lookup and retry after failed
imports. C# uses a separate imported local to match Raven's immutable-local flow.

TryCreate now explicitly declares its nullable failure output with
NotNullWhen(true) in both sources. The C# ICallableDefinitionBuilder interface was
extracted without changing its SourceCallablePlan contract; that interface remains
with the later source-plan port rather than introducing a stub dependency.

The 24-case targeted baseline passes. Eighteen contracts pass against the actual
Raven sources compiled in isolation, covering primitive mappings, value/result
distinctions, callable admission, record equality/copy/deconstruction, nullable
metadata, handle identity, equivalent symbols, distinct owners, duplicate
definitions and failed-import retries. Production validation passes both C#
framework builds (.NET 10 and .NET 11), 42 focused/adjacent .NET 11 tests and all
4,476 C# parity cases. Compiler DLL hashes match the production and parity test
copies; whitespace and diff checks pass.
Evidence: `artifacts/compiler-port/portable-signatures` and
`/tmp/raven-portable-signatures-production-*.log`. The full Raven library has not
yet incorporated this slice; no self-hosting or native execution is claimed.
No grammar, highlighting or RavenDoc changes were needed.

## Primary-constructor member precedence (2026-12-03)

Porting EmissionCapabilities exposed a parameter/member collision: a constructor
parameter of IEnumerable type hid an explicitly declared ImmutableHashSet field
in ordinary member bodies. Initializers now receive primary parameter scope,
while explicit members suppress competing implicit capture storage. The member
scan includes constants and expanded macro members. Explicit fields/properties
initialized directly from a parameter retain their own semantic-model identity.

Cold partial-file queries first discover all type declarations and declare the
primary constructor through its owning part. Both C# and Raven source-type symbols
invalidate the cached primary-constructor syntax flag when declarations are added.
The binder/semantic-model owners are still C# foundations; the source-type symbol
has a matching Raven implementation. Shared rules remain target-independent and
.NET stays the default.

Isolated evidence: all 16 focused constructor regressions pass; the original
compiler fails the new cache-invalidation contract, while the candidate passes.
All six source-type contracts pass against the actual Raven sources compiled in
isolation. Adjacent candidate validation passes 192 of 193 tests; the remaining
macro line-break regression also fails on the original production baseline.
Evidence is under `artifacts/compiler-port/primary-member-precedence` and
`/tmp/raven-primary-member-*.log`. Production validation passes both C# compiler
framework builds (.NET 10 and .NET 11), 195 focused/adjacent .NET 11 tests and all
4,458 C# parity cases. Compiler DLL hashes match the production and parity test
copies. Whitespace/diff checks pass. The matching Raven cache fix is validated
in isolation; the full Raven library will incorporate it in the next batch.

Follow-up stabilization: `MacroExpandedDocumentTests.GetExpandedRoot_PreservesLineBreakAfterFreestandingMacro`
loses the newline between a generated initializer and the next statement. This
is a separately reproduced existing failure, not a reason to weaken its test.
The prior full-library integration predates this constructor/cache correction.
No native neoCLR execution or RavenDoc generation is claimed.

## Foundation integration with updated bootstrap seed (2026-12-03)

The full Raven library at compiler-source commit `2a47cf975` builds with the
updated C# bootstrap seed: 3,146 warnings, zero errors, 1h42m33s. The rebuilt Raven
parity harness passes all 4,521 tests, with no failures or skips. This integrates
the guard correction, cancellation helper, boundary-token fix and emission value
models described below. The corresponding C# parity result is 4,457; the harnesses
include additional Raven-specific contracts and therefore have different totals.

The produced library and the copy used by the parity harness both have SHA-256
`d1cd205e4c2684e5e8a6aff0763078b284adfbd1de335e8174ebdc18508194fe`.
The bootstrap seed remained unchanged, with SHA-256
`163cc4f4cd52c07795432c659c92706fd44e3368ba0adfedae57a7f0c54d34bb`.
Build, harness build and test commands all exited successfully; output freshness
and matching hashes were verified. Evidence is preserved under
`artifacts/compiler-port/foundation-integration-20261203`; logs are
`/tmp/raven-foundation-integration-{build,parity-build,raven-parity}.log`.

The build remains too slow for routine porting feedback. Its elapsed time alone
does not isolate the effect of the guard-query optimization. Further emission
ports and primary-constructor fixes remain separate, unintegrated work. This run
validates the ported library on modern .NET, not self-hosting or native neoCLR
execution. No RavenDoc generation was performed.

## Emission value models (2026-12-03)

Ported EmitInfo/EmitValueKind and EmitContext/EmitResultKind. EmitContext remains a
readonly record with its copy/deconstruction contracts and original static-field
metadata, including mutable RequiredValue. EmitInfo remains an ordinary readonly
struct: explicit IEquatable, object equality, hash and operators preserve the
original object-based payload comparison. A record draft had changed symbol
comparison to typed equality and was rejected by the preservation tests. Optional
payloads and the private constructor remain explicit in both languages.

Validation: the prior 30-case emitter baseline and fourteen original-C# preservation
contracts; both C# frameworks build; all 4,457 C# parity cases and 52 focused/adjacent
emitter cases pass. Eighteen contracts pass against the actual Raven sources
compiled in isolation, including typed/boxed/operator/hash-set equality, copy and
deconstruction behavior, payload identity, independent flags, and preset field
metadata. Whitespace/diff checks pass; no RavenDoc generation or native execution.

Evidence: `/tmp/raven-emission-values-production-*.log` and
`artifacts/compiler-port/emission-values`. This slice, the cancellation helper and
the boundary-token correction await a full Raven library batch with the updated
seed. That run should execute 4,521 Raven parity cases: 4,475 from the preceding
integration plus 19 cancellation, nine boundary-token and 18 emission-value cases.
The preceding integration does not validate these newly added sources. The
completed foundation integration above now validates all 4,521 cases.

## Boundary-token navigation correction (2026-12-03)

Corrected GetFirstToken/GetLastToken in both sources to skip absent optional slots
and filter zero-width tokens by Width, not FullWidth. Actual missing tokens still
participate when requested, preserving exterior trivia and recovery semantics.
GetLastToken retains the last eligible token during forward traversal, avoiding
Reverse's buffer. Ordinary bracket attributes no longer hide macro documentation;
absent trailing terminators no longer hide trailing trivia.

Validation: 49 pre-change focused baseline cases; both C# frameworks build; all
4,439 C# parity cases and 103 focused/adjacent syntax, trivia, span, documentation
and macro cases pass. The latter includes the previously failing reusable macro
library documentation regression. Nine shared API contracts previously reproduced
four failures in both original compiler implementations. Production compiler/test
DLL hashes match; whitespace and diff checks pass. No RavenDoc generation.

At the time of this slice, the Raven correction had not yet been compiled or run.
The completed foundation integration above now validates it. Its nine
shared contracts are linked for the next full-library batch, alongside the
cancellation helper. This is not a claim that the earlier 4,475-case integrated
Raven snapshot contains the fix. Evidence: `/tmp/raven-boundary-production-*.log`
and `artifacts/compiler-port/macro-doc-investigation`.

## Async cancellation protocol helper (2026-12-03)

Ported AsyncCancellationProtocol directly onto the existing Raven symbol API.
Both sources retain unique eligible-member lookup and explicit opt-in ownership;
.NET propagation still defaults to disabled. The private uniqueness helper now
uses a disposed enumerator and stops after two candidates instead of allocating a
temporary array. Static predicates make the absence of captured state explicit.

Validation: four existing policy baseline tests; both C# frameworks build; 23
focused production cases; all 4,430 C# parity cases; nineteen shared contracts
pass against the actual Raven source compiled in isolation with the updated seed.
The original C# implementation also passes those nineteen contracts. Coverage
includes Boolean instance getters, nongeneric parameterless void/unit setters,
accessibility, staticness, index/ordinary parameters, missing/ambiguous matches,
irrelevant candidates and symbol identity. Whitespace/diff checks pass.

This is modern .NET validation of shared symbol contracts, not native execution.
No grammar, highlighting or RavenDoc changes were required. Logs and replay
projects are under `/tmp/raven-cancellation-protocol-*` and
`artifacts/compiler-port/cancellation-protocol`. The new helper and linked tests
were subsequently validated by the completed foundation integration above; the
previous 4,475-case Raven integration does not include this slice.

## Guard scope and semantic-query stabilization (2026-12-03)

Promoted the reduced guard correction after the full code-generation integration.
Failed-match branches no longer see their own uninitialized captures; enclosing
field lookup remains available. Repeated local/parameter symbol queries use cached
canonical symbols before contextual import/method-group discovery. The binder and
semantic model remain C# foundations shared by the port, so there is no duplicate
Raven implementation to change yet.

Production validation: both C# compiler frameworks build; the rebuilt .NET 11 test
assembly passes 207 cases (20 new contracts plus 187 adjacent semantic-model,
guard and analyzer cases). All 20 new contracts fail against the original seed.
Tests explicitly exercise .NET and neoCLR binding configurations; native execution
is not claimed. Source and copied test compiler DLL hashes match. Whitespace and
diff checks pass; no RavenDoc generation. Evidence: `/tmp/raven-guard-fix-*.log`
and `artifacts/compiler-port/analyzer-query-investigation`.

The completed 4,475-case full Raven integration immediately below predates this
correction. It is not evidence that the full Raven library has been rebuilt with
the updated seed; the completed foundation integration above now provides that
validation.

## Code-generation foundation integration (2026-12-03)

The full Raven library at compiler-source commit `9a04def4e` builds successfully
with the C# bootstrap seed: 3,155 warnings, zero errors, 1h55m19s. The rebuilt Raven
parity harness passes all 4,475 cases, including the 33 new normalizer, projected
delegate, field-plan and IL-builder contracts. This closes the batched integration
gate described in those slice notes below. The corresponding C# parity result is
4,411; Raven-specific contracts account for the difference between harness totals.

The produced library and the DLL loaded by the parity harness both have SHA-256
`753c60badd6f8aaeff85568dd1350bc1f4b98ff66a5fffe85bb2fe04e3191f5b`.
The frozen bootstrap seed remained unchanged throughout compilation and validation.
Evidence is preserved under `artifacts/compiler-port/codegen-integration-20261203`;
build and parity logs are `/tmp/raven-codegen-integration-build.log` and
`/tmp/raven-codegen-integration-raven-parity.log`.

The long build progressed through diagnostic binding, analyzer execution and
emission. Reduced guard-query experiments identified a separately validated
semantic-query optimization and failed-match scope correction; these are not part
of this integrated snapshot. Boundary-token corrections and the next emission-value
port also remain separate prepared work. No self-hosting or native neoCLR execution
is established by this .NET integration run. No RavenDoc generation was performed.

## IL builder contracts and reflection emission adapter (2026-12-03)

Extracted ReflectionEmitILBuilder from the MethodGenerator-dependent factory and
ported it with IILBuilder, IILocal, ILLabel and ILabelTrackingILBuilder. The factory
remains a thin C# bootstrap adapter. Wrappers keep class identity and now use
primary constructors; labels and locals retain their owning builder explicitly.

New runtime contracts reproduced two C# defects before correction: repeated
MarkAllLabels threw for already finalized labels, and a foreign label could be
accepted by matching its numeric slot. Both sources now record finalized labels
and reject foreign labels/locals before touching the target IL stream. The ten
shared tests also execute branches, locals, scalar/string/field/constructor/method
operands and catch/filter/finally bodies; no opcode-sequence assertions were added.

Validation: 32 baseline cases; both compiler frameworks build; 4,411 C# parity
cases; 73 adjacent runtime/constructor/function/exception cases; all ten contracts
pass against the isolated Raven builder plus its projected-delegate dependency.
Two contracts failed on the pre-fix C# implementation; all pass after the correction.
Formatting/diff checks pass. Modern .NET only, no native execution or RavenDoc.
Evidence: `/tmp/raven-il-builder-*.log`; replay projects and source/output hashes are
under `artifacts/compiler-port/il-builder`.

The normalizer, delegate adapter, field planner and IL-builder additions now need
a batched full-library integration before moving further into emitter consumers.
This isolated validation does not replace that integration gate.

## Field initialization planning (2026-12-03)

Ported FieldInitializationPlan and removed its Compilation dependency: .NET,
portable and neoCLR callers supply their compilation-owned unit symbol explicitly.
Both sources capture the containing type and each bound initializer once, preserving
lazy enumeration, canonical field order, static/instance selection, parameter
ownership and same-type delegation/default-value-constructor rules. The unit
symbol is resolved once at the caller rather than once per yielded assignment;
no measured performance improvement is claimed. Raven uses bare return to end the
iterator and explicit non-null owner capture under its stricter nullable rules.

Validation: 35 baseline cases; both C# frameworks and Raven.CodeAnalysis.NeoClr
build; 4,401 C# parity cases; 59 constructor/runtime/portable adjacent cases;
eleven shared contracts pass against the isolated Raven planner. Tests cover order,
initializer and unit-symbol identity, class-before-base policy, primary-parameter
filtering, self delegation, default value construction and late initializer changes.
Whitespace/diff checks pass. No native neoCLR execution or RavenDoc generation.

Isolated tests use a scratch copy of the validated collection-slice Raven library
with an added friend-assembly attribute for the C# contract harness. Production
visibility is unchanged; reference hashes and the test-only Cecil patcher are
recorded under artifacts/compiler-port/field-plan and isolated-access. The standard
parity projects also include these contracts for the next full-library run. The
normalizer, delegate adapter and planner still await that batched integration.
Evidence: `/tmp/raven-field-plan-*.log`. The native project uses the existing
NeoCLR.Metadata.Experimental project explicitly, without changing its sources.
Next: IL-builder contracts and reflection emission adapters, before MethodGenerator
and the larger constructor/body drivers.

## Projected delegate reflection adapters (2026-12-03)

Ported ProjectedDelegateConstructorInfo and its private invoke/declaring-type/
definition adapters. Primary constructors, class identity and private helper
visibility are preserved. Reflection members forward to the retained definition;
projected owner types keep actual generic arguments. Eligible builder element-type
Invoke methods normalize, while ordinary/ineligible methods preserve identity.
Both sources rename the local invoke definition to avoid primary-parameter shadowing.
No runtime behavior change or public API expansion is intended.

Validation: 35 delegate/function/params baseline cases; both C# frameworks build;
4,390 C# parity cases pass; four shared contracts pass against the isolated Raven
adapter. The latter covers constructor forwarding, emitted vector/pointer metadata
shapes, generic definition/member identity and non-invocable wrappers. Pointer
coverage is metadata-only, not execution of generic pointers. Formatting/diff checks
pass. Evidence: `/tmp/raven-delegate-*.log`; source/output hashes and replay projects
are under `artifacts/compiler-port/delegate-projection`.

Modern .NET only; no native execution or RavenDoc generation. This adapter and the
normalizer await the next batched full-library build; isolated success is not a
claim that this larger integration has already run. Next inspect FieldInitializationPlan
and IL-builder contracts before their unported emitter/factory consumers.

## Assembly-reference normalizer (2026-12-03)

Ported the complete AssemblyReferenceNormalizer with shared C# metadata contracts.
The Raven source preserves pass ordering, method/field proxy replacement, generic
signature reconstruction, core/runtime scope policies, identity bytes and portable
symbols. It uses explicit nullable captures and function types; ProxyContext keeps
its reference-record representation and primary constructor. Both sources document
intentional null key/token assignments at the Cecil boundary and capture a token
once before copying. The separately committed array-spread correction preserves
independent copied metadata buffers.

Validation: 20 baseline cases; both C# compiler frameworks; 4,386 C# parity cases;
43 adjacent normalization/generic-proxy/unit/key cases; all eight shared metadata
contracts against the emitted Raven source group. Final Raven source also compiles
against the current full-library output from the collection slice. Runtime contracts
use the established isolated normalizer/helper source group against the previous
reconciled library because its consumer assembly needs helper internals access;
the attempted current-library consumer was rejected by C# accessibility checks.
No product accessibility was widened. The eight contracts are linked into both
standard parity projects for the next batched full-library build. That full build
has not yet included this normalizer. Modern .NET only; no native execution or
RavenDoc generation. Whitespace/diff checks pass.

Evidence: `/tmp/raven-normalizer-port-baseline.log`,
`/tmp/raven-normalizer-csharp-parity.log`, `/tmp/raven-normalizer-adjacent-tests.log`,
`/tmp/raven-normalizer-raven-final-source-contracts.log`, and
`/tmp/raven-normalizer-final-current-library-emit.log`.
Artifacts and source/output hashes: `artifacts/compiler-port/assembly-reference-normalizer`.
Next: dependency-order the remaining codegen resolver/runtime-type helpers before
porting their larger emitter consumers. Repeated scope scans are recorded for a
later measured optimization; the port does not introduce speculative caching.

## Single-array spread storage (2026-12-03)

The metadata-normalizer port exposed an invalid emission shortcut: a lone array
spread reused the source array instead of copying its elements. Removed that
shortcut from the shared CLI emitter; the existing allocation/copy path evaluates
the source once and preserves independent destination storage. The emitter has no
Raven counterpart yet. Portable lowering rejects ordinary spreads and contains no
corresponding aliasing shortcut; native implementation remains outstanding.

Replaced two legacy emitted-call assertions with four runtime cases covering array
and enumerable targets, empty/nonempty inputs, single evaluation and mutation
isolation. All four failed on the original emitter and pass after the correction.
The 48-case pre-change baseline and 108-case post-change collection/adjacent suite
pass. Both compiler frameworks build; whitespace and diff checks pass. Modern .NET
execution only. Evidence: `/tmp/raven-array-copy-*.log`. Resume normalizer integration
with the corrected compiler; no full Raven rebuild is needed for this emitter-only fix.

## Collection default migration (2026-12-03)

The author selected mutable .NET List/Dictionary defaults and readonly neoCLR
List/Map contracts, retaining contextual collection typing and removing the
special bang marker. Both parser sources and both generated syntax APIs now
remove the marker slot and authored mutability helpers. Target contracts own
exposed/construction metadata names; the shared binder retains element inference
and conversions. The binder itself is not yet ported.

The pre-change full baseline stopped on the existing
MacroReferenceTests.MacroLibrary_EmitsReusableCompilerPluginFromSingleSourceTree
missing-description assertion. It reproduced separately before candidate binaries
were installed. Evidence: /tmp/raven-collection-syntax-baseline.log and
/tmp/raven-collection-baseline-macro-recheck.log. This is not a passing full baseline.

The production collection and adjacent regression set passes 634 cases; all
4,373 existing C# parity cases pass. The updated LINQ sample passes analysis with
one existing unused-local warning. Both compiler frameworks and the required
build script pass with RavenDoc generation disabled. An isolated candidate also
passed 69 adapted syntax/semantic tests and five .NET runtime checks.

The full Raven library builds successfully (49m11s, 3,138 warnings, zero errors).
All 4,442 C#-authored parity cases pass against that fresh Raven library, including
the five new collection syntax contracts. Those five also pass against C#, in
addition to the 4,373 existing C# cases. The harness and library SHA-256 match:
`e6a108e51080001461ba72d4384d618d88701ec2fd710dafaed04545d6199f62`.
Build duration remains a performance concern; a process sample records allocation
and GC activity without establishing a specific root cause.
Native integration gaps are recorded in the CLI bridge notes; controlled provider
tests are not native execution evidence. Production evidence is in
`/tmp/raven-collection-production-final-suites.log`,
`/tmp/raven-collection-csharp-parity.log`, and
`/tmp/raven-collection-sample-check.log`,
`/tmp/raven-collection-port-build.log`, and
`/tmp/raven-collection-raven-parity.log`. The frozen host, manifest and preserved
output are under `artifacts/compiler-port/collection-defaults`.
Next: complete the assembly-reference normalizer port after correcting the
separately reproduced single-array-spread aliasing defect.

## Array property patterns (2026-12-03)

The metadata-normalizer port exposed array receivers being excluded from property
pattern inference and member lookup. Shared binding now resolves array members
through ordinary lookup and strips nullable wrappers for inferred receivers.
Successful captures preserve the non-null array type. CLI emission uses array
length only for an array receiver; a `System.Array` receiver retains property
access. Recovery branches discard a loaded receiver before failing a pattern.

Portable lowering represents array `Length` with its existing `ArrayLength`
operation and requires that capability. This applies to both target policies;
there is no new native metadata encoding. The binder and emission implementations
are not yet translated, so the Raven port will inherit these corrected bodies.
No syntax or highlighting change is required.

Validation: five new cases pass (three .NET runtime receiver forms and separate
.NET/neoCLR portable capability checks), along with the 91-case adjacent
property-pattern/portable-array suite, which includes those cases. Both compiler
framework builds succeed; touched C# files pass whitespace formatting. Execution
is .NET 11 only. Evidence: `/tmp/raven-array-pattern-focused-3.log`,
`/tmp/raven-array-pattern-adjacent.log`, `/tmp/raven-array-pattern-build-2.log`.

## Constant conversions in collection elements (2026-12-03)

The normalizer's public-key byte literal exposed type-only conversion checks in
collection binding. Scalar `byte` initialization accepted the in-range integer,
but collection elements lost their constant information. Arrays, spans,
Add-based collections, enumerable targets, inferred element conversion and
collection-builder arguments now use the existing expression-aware conversion
classifier. Spread checks remain type-based, so an int collection cannot narrow
implicitly to byte elements. The binder is not yet ported; its eventual Raven
translation must retain the corrected shared behavior. No target-specific rule
changed.

Six new runtime cases fail on the original compiler. Final validation passes all
13 new tests, 120 adjacent collection/constant/builder tests and 4,373 C# parity
cases. Tests cover decimal/hex literals, constant identifiers, readonly static
fields, arrays, spans, List, IEnumerable and ImmutableArray, and reject negative,
overflowing, nonconstant and spread integer inputs. Span readback uses ToArray;
Raven's documented spread contract still requires IEnumerable. Both compiler
framework builds and touched-file whitespace checks pass. Execution uses .NET 11;
native neoCLR execution is not claimed. Evidence: `/tmp/raven-collection-constant-*.log`.

With nullable captures and syntax adaptations completed, the full isolated Raven
normalizer draft now emits successfully using the original byte constants.
Its metadata parity, final formatting and production integration remain pending.
Evidence: `/tmp/raven-normalizer-port-emit-4.log`.

## Assembly-reference normalizer preparation (2026-12-03)

The first isolated translation exposed a generic pre-inference crash on malformed
block lambdas missing `=>`. Two reduced source/imported generic invocation cases
throw before the correction; both and an existing missing-argument form now
produce diagnostics. Pre-inference skips missing argument nodes/expressions and
callback discovery tolerates them, matching ordinary argument binding. Three new
regressions exercise both GetDiagnostics and Emit. All 124 focused recovery and
inference cases pass; .NET 10/11 compiler builds and touched-file whitespace checks
pass. The preceding 952-case generic/metadata run includes the pre-change recovery
baseline. No syntax rule or target policy changed. The binder is not yet ported;
retain this recovery contract in its eventual Raven translation.

The normalizer translation remains in isolated preparation: its block-lambda
syntax is corrected and it now reports ordinary translation diagnostics, including
nullable-capture adjustments. No normalizer Raven source is integrated yet.
Evidence: `/tmp/raven-normalizer-recovery-{before,after}.log`,
`/tmp/raven-generic-recovery-*.log`, and `/tmp/raven-normalizer-port-emit-2.log`.
Next: complete the normalizer translation and validate CLI metadata output against
the C# implementation, then integrate the slice with shared C# coverage.

## Metadata identity and proxy helpers (2026-12-03)

Extracted RuntimeTypeParameterKey, GenericSlot and MetadataMethodProxy from the C#
emitter and added corresponding Raven sources. The normalizer now consumes the
independent helper contracts. Private key construction, original owner
normalization/encoding, hash behavior and immutable alias snapshots are preserved.
Both key implementations expose matching value operators and read nullable owner
identities once while hashing. Existing records retain their class/struct category;
Raven's default-sealed record class matches the C# sealed proxy.

The 17-case pre-change baseline passes. Both C# compiler framework builds pass;
all 4,373 C# parity cases and 952 adjacent generic/metadata tests pass. Touched-file
whitespace formatting and diff checks pass. The nine shared C# helper contracts pass against an
isolated compilation of the exact Raven source files referencing the reconciled
Raven symbol library. Tests cover owner normalization, slot identity, dictionary
use, operators, private construction, readonly metadata, unknown enum values and
C# with-expressions preserving the original alias snapshot. SharedTests.props now
links these contracts for subsequent full-library runs. The full Raven library
result below predates this slice; isolated source validation does not replace
that next integration run. Runtime checks use .NET 11, not native neoCLR.

The Raven compiler reports RAV2103 on the enum catch-all under the documented
closed declared-member exhaustiveness rule, including imported enums. The
unknown-owner regression verifies that explicit recovery still executes for an
unnamed CLR value, as permitted by the enum specification. Preserve this fallback
during translation; do not remove it solely because of the warning.
Evidence: `/tmp/raven-metadata-helper-port-*.log`. Next dependency: the CLI assembly
reference normalizer, using its corrected scope-persistence behavior.

## Main reconciliation (2026-12-02; validated 2026-12-03)

The full Raven library rebuild with the canonical-constant, value-block and
generic-slot corrections succeeds in 36m25s (3,138 warnings, no errors). All
4,428 Raven parity tests and all 4,364 C# parity tests pass. The previous 13
integration failures are resolved. The Raven parity harness references the exact
new library, verified by matching SHA-256:
`a6e31cd98d2416378929db86fc9856f75979aab74f6a413187cbd5544bb2d529`.
The frozen compiler host and bootstrap reference use core SHA-256
`a5db119e1b8dd9d6e4698c4fe114b1778737564a2b010a44b84f76300b7b93d7`
from commit `2ee2a1ff0`. The later metadata-normalizer fix `33ed030f7` has its
separate focused evidence below and was not part of this frozen build.

This completes the main reconciliation gate and permits dependency-ordered
porting to resume. It does not complete the compiler port or demonstrate native
neoCLR execution. Tests ran on .NET 11; neoCLR contract cases validate policy and
metadata behavior on that host. Preserve the reconciled library under
`artifacts/compiler-port/main-reconciliation-20261202/reconciled-library`.
Logs: `/tmp/raven-port-generic-slot-fixed-{build,parity-build,raven-parity,csharp-parity}.log`.
The completed build also has `/tmp/raven-port-generic-slot-fixed-build.binlog`.
The following entries retain the investigation history; earlier failing runs are
superseded by this verified result.

Metadata-normalizer preparation (2026-12-03): a reduced fixture exposed dropped
scope replacements when no System.Private.CoreLib reference or separate identity
mapping was present. The resolver ran, but the unchanged-image fast path copied
the original bytes. Normalization now reports actual scope replacements before
choosing that path. Two focused C# regression cases prove persistence and preserve
byte-for-byte copying when the resolver finds no replacement. The replacement
case fails on the previous compiler and both pass in the isolated C# assertion
harness with the fix. All 40 adjacent metadata/runtime-contract tests pass against
the isolated .NET 11 compiler build; the initial ten-test normalizer baseline and
touched-file whitespace formatting also pass. The
normalizer has not yet been ported; carry this corrected contract into its Raven
translation. This is CLI persistence behavior, not a native neoCLR language rule.
The completed full Raven rebuild used its previously frozen host and does not
include this subsequent fix. Evidence: `/tmp/raven-normalizer-scope-*.log`.

Generic slot-kind stabilization (2026-12-03): preparation for the metadata-helper
port exposed a return-signature mismatch. Persisted method generic parameters
reported `IsGenericMethodParameter = true` while `DeclaringMethod` was not yet
available. The resolver incorrectly classified them as type slots, rejected the
correct constructed imported method and fell back to its unconstructed owner.
Runtime signature matching now uses the slot-kind property. A separately built
`Box<T>.Select<U>` fixture checks swapped caller slots, imported definition
signatures and runtime values; it also exercises a non-generic method on an open
owner. Ordinary .NET emission failed before the fix; explicit System.Runtime
metadata emission already passed. Both cases now pass, together with 969 adjacent
generic/metadata/lambda cases and all 4,364 C# parity cases. The original focused
baseline passed 28 cases. .NET 10/11 compiler builds and touched-file whitespace
formatting pass; runtime validation used .NET 11. The resolver is not Raven-ported
yet: preserve the corrected contract when translating it. No language rule or
native neoCLR policy changed. Logs: `/tmp/raven-generic-slot-kind-*.log`.

The full Raven rebuild using the constant and value-block fixes exited with code
1 at 09:44 CET on 2026-12-03, after approximately 27 minutes. Both compiler and
build processes are terminal; the captured log contains no failure diagnostic,
and the output assembly remains the previous SHA-256
`39eaea80aa67b0606b2d0752a2012479ea1690522d8a83da31ba7aae641659e4`.
System logs confirm exit but do not establish its cause. A stack attachment at
exit returned an end-of-stream error; no new crash report was found. This run
supplies no new integration/parity result. Preserve the failing build and system
logs, and enable a binary build log on the retry. The next host should include
the generic slot-kind correction as well. The reconciliation gate remained open at that point.
Logs: `/tmp/raven-port-value-block-fixed-build.log` and
`/tmp/raven-value-block-build-system-exit.log`; manifest and preserved prior
library are under the reconciliation artifact directory.


Value-block operation stabilization (2026-12-03): operation traversal of the
original nine Raven `SymbolExtensions` source files rebound an uncached trailing
expression statement after its lexical scope had exited. The `display` local
became an error expression; subsequent interpolation queries invalidated the
outer `string.Join` return, producing `A | ()` and null instead of grouped
intersection displays. `BlockBinder` now retains the value-bearing statement
when binding its expression block. The C# binder is not yet translated; preserve
this contract when porting it rather than copying the defect into Raven.
Two new .NET runtime/symbol regressions cover direct operation traversal and
`UnsafeUnwrapAnalyzer`, preserving local identity and output. Both fail before
the fix and pass afterward. The existing pre-change baseline passes 104 cases;
the expanded focused suite passes 268, and C# parity passes all 4,364. The
original Raven sources compile and execute both grouping cases correctly with
and without all built-in analyzers. Compiler/test builds and touched-file
whitespace formatting pass. This is shared binding behavior; no target policy
or language rule changed, and native neoCLR execution is not claimed.
The successful full rebuild recorded above now validates this correction and
the constant fix together. Logs: `/tmp/raven-value-block-{before,adjacent,csharp-parity,final-focused}.log`
and `/tmp/raven-value-statement-original-probe.log`.


Copied-constant stabilization (2026-12-03): a two-file reproduction shadowing
bootstrap metadata exposed an unresolved field created during signature binding.
Later binding evaluated the constant but created another symbol, leaving emission
on the original nonconstant field. Binding now completes the canonical field;
C# and Raven `SourceFieldSymbol` retain the resolved type, value and constant flag,
including intentional null values. Existing-field lookup uses a direct scan.
Three of eight new ordering/analyzer/inference cases failed before the fix; all
eight and 783 adjacent cases pass afterward. C# parity passes 4,364 cases. The
original three-file profile/compatibility source passes all four ordering/analyzer
combinations. An isolated build and runtime probe of the Raven symbol source also
passes string and null completion. The successful full Raven rebuild recorded above now validates
this correction in the integrated library.
Final validation after the direct-scan adjustment passes 27 focused binding/runtime
cases and all 4,364 C# parity cases. Targeted compiler/test builds, exact-file
whitespace formatting and `git diff --check` pass. The value-block correction
above addresses intersection display in the reduced source build.


Full rebuild after capture and nested-binder fixes (2026-12-03): the Raven library
build passes in 40m36s with 3,138 warnings and no errors. Its SHA-256 is
`39eaea80aa67b0606b2d0752a2012479ea1690522d8a83da31ba7aae641659e4`.
The rebuilt Raven parity harness passes 4,415 cases and fails 13 of 4,428; C#
parity passes all 4,364. The former merged-namespace, union-readonly,
constructed-constructor and return-inference failures now pass. The two
intersection-display failures remain. Eleven newly failing cases cover ten
runtime-target contracts and one terminal-fault contract. Diagnostic assembly
inspection shows `NeoClrCliCompatibility.CoreAssemblyName`, initialized from
`NeoClrCliProfile.CoreAssemblyName`, now emits as an uninitialized readonly field
rather than a constant; the profile's own literal remains correct. Investigate
constant initialization/recovery independently of target policy. At this stage the reconciliation
gate remained open; ordinary port slices were deferred until the successful
full rebuild recorded above.
Logs: `/tmp/raven-port-binder-fixed-{build,parity-build,raven-parity,csharp-parity}.log`.
The prior failing library is preserved separately; no full build remains running.


Capture-query stabilization (2026-12-03): a reduced reproduction identifies why
unused-local analysis corrupted the merged-namespace getters. `IsCapturedVariable`
visits lambdas, and capture lookup treated an empty capture list as grounds for
clearing and rebinding the enclosing owner. Capture lookup now reuses a valid
contextual lambda binding and no longer invalidates owners merely because they
capture nothing. Six new .NET runtime cases failed before the change and pass
after it, covering repeated direct capture queries and unused-local analysis over
`Any`, `All`, and `Select` getter bodies. The focused capture/analyzer/diagnostic
suite passes 66 cases after the fix; the pre-change existing baseline passed 56.
Another 142 adjacent inference/function/closure cases and all 4,363 C# parity cases
pass. The .NET 11 compiler and test harness builds, exact-file whitespace
formatting, and `git diff --check` pass.
The original merged-namespace sources also compile and execute correctly after
all built-in analyzers in both naming variants. This fixes shared C# compiler
logic not yet translated into the Raven semantic model; preserve the contract
when porting it. No language rule or target-specific representation changed.

Nested-type binder stabilization (2026-12-03): operation queries cached the
nested collector scope with source declaration completion suppressed. Later
recovery reused the outer class binder, so method rebinding lost the override.
Recovery now checks the canonical declared type before reusing a parent type
binder. The original collector/walker reproduction preserves override metadata
and returns the expected inferred type after operation queries and emission.
A focused runtime regression covers single and repeated nested-scope recovery,
checking declaration identity and virtual dispatch. Both new cases fail against
the preserved pre-fix compiler: the recovered owner is `Probe` instead of its
nested `Collector`. All 153 focused/adjacent
cases and 4,363 C# parity cases pass. The original source also passes emission
and inference after all built-in analyzers in both naming variants. Core and
test builds and exact-file whitespace formatting pass. This is shared compiler
logic not yet translated into the Raven semantic model; carry the ownership
contract into that port. Validation here targets modern .NET, not native neoCLR.
The full Raven library has since been rebuilt with these fixes; see the new
integration result above. Remaining and newly exposed failures still block the
reconciliation gate.


The full Raven library built successfully with the diagnostic-reuse driver from
`11a581472` in 41m56s (3,138 warnings, zero errors). Its SHA-256 is
`c39c285e261dfc7cef316b410a97845ec8199d9826afc8e107347f121725f3f6`.
The parity harness needed explicit seed reference-pack discovery and imported-type
fixture setup independent of the unported Compilation API. These are test setup
boundaries: the host-runtime, metadata and symbol implementations under test remain
owned by the selected C# or Raven assembly. C# passes 4,359 cases. Raven executes
4,423 cases, with 4,414 passing and nine failing; the counts differ because Raven
also runs ownership checks. Reconciliation is not accepted yet.

The nine Raven failures cover module replacement/merged namespace flags (three),
structural intersection display (two), union-case readonly state (one), and return
collection (three). The flag getters throw for reaching the end of a non-void member;
structural display returns empty/null text; return collection yields null. Several
failed getters contain lambdas in expression bodies, which is an investigation
lead rather than a proven common cause. Preserve these shared assertions while
reducing and fixing the compiler/port defects. Native neoCLR execution is not
claimed by structural-symbol tests on the .NET host.

Reduced compilation probes narrow the remaining failures but do not yet reproduce
them. The original merged-namespace source and generated partial execute the flag
getters correctly against either C# or Raven metadata dependencies. The original
return collector also works against C# dependencies, including when all Raven
`BoundTreeWalker` partials are compiled alongside it in either source-tree order.
However, the failing full-port assembly contains a nonvirtual
`Collector.VisitReturnStatement` despite its source `override` declaration. Its
base walker method is virtual. This explains the missing visitor dispatch in that
assembly; the cause of the lost modifier remains under investigation. Temporary
metadata inspection also confirms that the failing flag getters lack their source
expression bodies. Do not rewrite valid Raven bodies or relax parity assertions to
conceal these failures. No compiler fix or new parity acceptance is claimed by
these reductions.

Further parity triage found the same missing-body failure in
`ConstructedNamedTypeSymbol.Constructors` and `StaticConstructor`. Shared C# tests
now exercise present and absent constructors, exclude ordinary/static methods
from instance-constructor results, and check constructed ownership and cached
member identity. The focused class passed seven cases in each implementation
before adding coverage. It now passes all 11 C# cases; Raven passes the original
seven and fails the four new cases with the existing fallthrough exception. These
are deliberately retained failing regressions, not an accepted port slice or a
compiler fix. Exact-file whitespace formatting and `git diff --check` pass.

Full-source probes over 1,816 trees retain all four collector override flags both
when queried and when read directly after declaration completion, including a
probe using the exact evaluated MSBuild source order. With framework
projections disabled as in the port build, diagnostics for the four originally
affected files have no errors. Querying operations for their 11,090 syntax nodes
also retains the watched return-visitor override. A separate exact reduced
structural-display function produces both expected grouped strings. These probes
narrow the reproduction context; they do not prove the full build is correct.
Temporary inspection of that build shows its intersection-display branch returns
null directly, and five getters have only the non-void fallthrough failure body.
The earlier body probe accidentally enabled framework projections and produced
unrelated `TryGetValue`/`TryParse` overload errors; those are not full-build findings.

The two pre-existing framework-scope assertions were rechecked with the test
assembly at the expected repository-relative output depth. Both then failed on
private-runtime scope expectations, rather than a missing file. The current
runtime contract intentionally emits selected .NET reference-assembly scopes.
The tests now assert `System.Xml.XDocument` for `XElement` and `System.Collections`
for `List<T>`, retaining the selected .NET 10 assembly versions. They also execute
XML parsing and collection iteration, and are explicitly marked `Target=DotNet`.
This is test cleanup, not a compiler behavior change; execution uses the .NET 11
test host with .NET 10 target references, not native neoCLR or older runtimes.
All 40 focused emit/facade/normalizer cases pass after the cleanup; exact-file
whitespace formatting and `git diff --check` pass. The initial runtime assertions
needed `PEStreamOptions.LeaveOpen` so metadata inspection did not close the image
before execution. No production source changed in this slice.

One-shot driver diagnostics now reuse the emitting project/compilation snapshot
through an internal workspace entry point, preserving the existing analyzer
pipeline and option mapping. Public workspace diagnostics retain their separate
analysis lane; `Compilation.Emit` still validates its own compilation. A generated
source regression proves one generator execution and no repeated full diagnostic
passes at emit with reuse, versus two generator executions and a second pass for
each tree through the prior driver flow. Generated code returns the expected value,
analyzer diagnostics retain their generated-tree locations, and compiler/generator
errors prevent emission. Failure/cancellation recovery and cache retry are covered.
Workspace and driver sources are not yet Raven-ported; retain this ownership
contract when translating them. This is target-independent orchestration, validated
on .NET only, with no native neoCLR execution claim or whole-build speedup claim.

The 43-case analyzer baseline passed. A broader pre-change generator/emit run had
31 passes and two failures: an isolated-output-relative Raven.Core path resolved
outside the worktree, and a forwarded-framework-type assertion found no matching
reference. These are not treated as passing or attributed to this change.
The focused post-change suite passes 70 cases, all 4,359 C# parity cases pass,
.NET 10/11 core builds pass, and the .NET 11 driver compiles a smoke fixture
successfully. Exact-file whitespace formatting completed. No RavenDoc was generated.

The full Raven build using the preceding semantic-depth host (session 53378)
terminated with exit status 1 after roughly 90 minutes, without a compiler error
in its log. No new crash report or emitted assembly was found; Raven parity did
not run. The cause of termination is unproven. This is a failed/incomplete gate,
not a successful build or proof of a compiler hang.

Semantic access, query-binding and source-declaration depth scopes now clear
inactive `AsyncLocal` entries instead of retaining boxed zeros. A stack sample
from the full Raven build exposed execution-context map copying at query exit.
A probe of 1,000 access scopes grew from 520,000 to 59,208,000 allocated bytes after
visiting 500 models; with the fix it stays at 352,000 bytes before and after.
This is a scoped allocation measurement, not a whole-build timing claim.
Nullable depths retain nested/async ownership and idempotent disposal without
introducing mutable state shared across execution contexts. These SemanticModel
and Compilation components are not yet Raven-ported; preserve the absent-depth
contract when translating them. The logic is shared across compiler targets;
validation here uses .NET, with no native neoCLR execution claim.

The 45-case concurrency/analyzer baseline passed. Both new document/compilation
allocation-scaling regressions failed against the old host and passed with the
fix, alongside 174 adjacent tests (176 total). Both .NET 10/11 core builds and
4,359 C# parity cases passed; touched C# files were whitespace-formatted. The
full Raven build's earlier host lacks this fix and must be superseded before
claiming validation of the corrected host.


Invocation symbol queries now consult the existing invocation cache before
reconstructing available candidates. Pipeline handling remains first, and
provisional callback recovery and diagnostic/snapshot cache rules remain intact.
No new cache or analyzer-side workaround is introduced. SemanticModel is not yet
Raven-ported; preserve this ordering and its regression coverage when translating
it. The shared semantic service has no new target-specific branch; .NET remains
the default, and native neoCLR execution is not claimed.

A warmed probe of 100 queries returned the same method while allocations fell
from 351,760 to 131,928 bytes for invocation syntax and from 324,000 to 104,000
bytes for its identifier. These are isolated query measurements, not full-build
speedups. Both .NET 10/11 core builds, 4,359 C# parity cases and 580 focused/adjacent
semantic, incremental, overload and pipeline cases passed. The pre-change
adjacent baseline passed 261 cases. Exact-file whitespace formatting completed.
The long-running full Raven build uses its earlier isolated host, so it does not
validate this optimization.

Identifier binding now preserves local/parameter precedence over imported enum
constants before asking for the expected enum type. A reduced emitted example
returned the enum constant instead of both the local and parameter value; symbol
lookup reported the lexical symbol while operations exposed a field reference.
All ten initial regression cases failed on the old compiler. The final twelve
cases cover query/diagnostic ordering and operations on .NET and the explicit
neoCLR CLI core profile, plus emitted values with wildcard and specific imports
on .NET. All 89 focused/adjacent cases and 4,359 C# parity cases pass; net10.0 and
net11.0 compiler builds and exact-file whitespace formatting pass. The original
29-case enum baseline passed before the fix. Target core fixture configuration was
corrected before establishing the ten failing regressions. No native execution,
new syntax, grammar change or RavenDoc generation is claimed. Specs, compiler API
contracts and bridge notes record shared lexical precedence. BlockBinder is not
yet ported; its Raven translation must preserve this fix rather than the old enum
reselection. The ongoing indexed full-library run predates this isolated host fix
and has not been restarted. Evidence: /tmp/raven-enum-shadowing-*.log.

Generic-owner extraction preparation now covers parameter-name-independent slot
value equality and hashing, owner kind/ordinal/identity distinctions, original
parameter normalization, wrapped type/method owners and dictionary key use. All
five new contracts and 11 adjacent generic invocation runtime cases pass on .NET 11.
Production key identity and normalization are unchanged; this is preparation for
AssemblyReferenceNormalizer dependencies, not a completed extraction or port.

The full-library run using the earlier span-fix snapshot was deliberately stopped
after 1h34m23s. Two fresh managed stacks showed available declaration queries
repeating full syntax-tree walks during unused-import analysis; the validated
snapshot index supersedes that path. The run did not finish and supplies no full
Raven parity result. Its terminal exit follows explicit termination, not a reported
compiler diagnostic or an observation timeout. The next run uses current paired
sources and the compiler with all subsequent reconciliation fixes, including the
snapshot index. Preserve /tmp/raven-port-after-span-fix.log and stack samples 8/9.

Available type-declaration lookup now indexes syntax once per compilation snapshot,
instead of traversing every tree for each distinct queried name/arity. It retains
first-declaration traversal order, nested declarations, ordinal names and arities;
publication is synchronized and the table never binds declarations or records
misses. Three new contracts cover ordering/arity/nonbinding, new-snapshot misses
and concurrent cold queries. All three pass, along with the 120-case analyzer and
incremental baseline before and after the change. An initial test incorrectly
required red-node reference identity across traversals; it now verifies tree/span
and kind instead. Compiler builds pass on net10.0/net11.0 and whitespace formatting
passes. The 500-declaration probe with 100 distinct misses after an initial lookup
allocates 67,311,000 bytes before and 40 bytes after (including probe overhead).
This is a focused allocation result, not a whole-build timing claim.
Compilation.DeclaredSymbolState is not yet ported: retain this snapshot-owned index
and these tests in its later Raven translation. No target policy changes or native
execution are claimed. The live earlier full-library build has reached unused-import
analysis; its sampled per-name scans motivated this fix, but it does not contain it.
Evidence: /tmp/raven-declaration-index-{baseline,tests,tests-final,probe-before,probe-after}.log.

PE assembly metadata-name lookup now uses a direct first-match loop in both
sources instead of a capturing LINQ pipeline. Module order, replacement, empty
module sets and namespace/missing results are covered by the shared contract.
The 37-case pre-change metadata baseline passes; all 4,359 C# parity cases pass
after the change. Compiler builds pass for net10.0 and net11.0, and touched C#
files pass whitespace formatting. The exact extracted Raven member passes the same probe scenarios
over bootstrap module symbols. Across 10,000 warmed successful lookups, allocation
falls from 1,840,000 bytes in the old C# method to zero in both updated methods.
No result cache, forwarding policy or native target representation changes. This
is not full Raven-library parity or a whole-build speedup claim; the two ongoing
Raven compilation processes use their earlier source/host snapshots.

Independent reconciliation checks after the metadata-container cache change pass:
79 C# generator parity cases on .NET 11, 87 Raven.Core cases and four editor cases
on .NET 10. The C# generator tests use the latest isolated compiler build; the
Core tests use the existing Raven.Core assembly and the rebuilt C# compiler, so
this does not claim a fresh standard-library emission. The editor dependency
build also succeeds. Raven generator compilation with an isolated updated host
now succeeds, followed by 78 passing Raven generator parity cases on .NET 11.
The generator build used the metadata-container-cache host; its tests used the
later assembly-lookup host. Full compiler-library parity remains pending.
No RavenDoc ran and these checks do not establish native neoCLR execution. Logs are
/tmp/raven-generator-csharp-parity.log, /tmp/raven-reconciliation-core-tests.log
/tmp/raven-reconciliation-editor.log and /tmp/raven-generator-raven-parity.log.

PE namespace-container classification now caches each marker independently in both
compiler sources. Complete-negative and positive results are retained; incomplete
attribute enumeration and unresolved type names remain retryable. Early positives
still avoid later bad attributes. A nullable-returning helper distinguishes
recovery from a complete empty list and keeps both translations close without an
uninitialized immutable Raven local. Five added checks fail on the old compiler;
all 4,358 C# parity cases and 65 adjacent namespace/metadata cases now pass. Six
exact extracted Raven member cases pass over bootstrap services, not the full
ported library. Warmed 10,000-query probes drop from 10,000 attribute reads and
15,604,832 allocated bytes to zero reads/bytes in both implementations. Compiler
builds pass for net10.0 and net11.0; runtime checks used net11.0. No native runtime
execution or whole-build speedup is claimed. The existing reconciliation build
continues with its original compiler and does not cover this later optimization.


AssemblyReferenceNormalizer port preparation now protects nested generic calls
between same-name, same-arity, same-parameter-count overloads. The behavior test
uses List<T> in both bodies, crosses int/string method instantiations and checks a
direct value-type call. All 11 GenericInvocationCodeGenTests pass on .NET 11.
An inspection probe finds equal RuntimeTypeParameterKey values for these overloads,
but their scoped aliases execute correctly in this case. Do not treat the equal
keys alone as proof of an emission defect or freeze their representation in tests.
Keep this behavior guard when extracting the normalizer's nested helper types.
No extraction or new Raven port slice is claimed while reconciliation is pending.


Ordinary synchronous enumerator emission now resolves disposal through the existing
shared disposal service, creates a finally region only for exception-handling
policies, and disposes class/struct enumerators on completion and exits. Runtime
IDisposable checks apply to unsealed reference enumerators on the default .NET
path. Method-root labels are registered before emission, matching nested blocks,
so forward jumps out of cleanup regions emit a leave rather than an invalid branch.
The 12 original disposal regressions failed before the fix. All 22 final cases,
84 adjacent runtime/contract cases and 4,352 C# parity cases pass. Compiler builds
pass for net10.0 and net11.0; runtime checks used net11.0. A combined runtime run
lost decimal-range console output; that case passed alone and the original
40-case iteration group passed separately. The broader async group was also run
separately. This evidence does not establish a root cause for the combined failure.
StatementGenerator and MethodBodyGenerator have no Raven counterparts yet: preserve
this corrected lifetime behavior when porting them. UseDisposalUtilities already
exists in both sources and is unchanged. No-exception native cleanup policy and
its terminal-fault limitations are unchanged; no new native execution is claimed.
The ongoing full Raven reconciliation build still uses its earlier source snapshot.


SourceNamespaceSymbol.LookupTypeDeclared now scans under its existing member lock
and only allocates a candidate list after the second named match, in both sources.
Multiple matches retain TypeLookupUtilities selection and no lookup cache is added.
The isolated .NET 11 C# build passes all 4,352 shared parity cases. A Raven method
extracted unchanged from the port passes seven selection cases over bootstrap
symbols; this is member-body validation, not full Raven library parity. Warmed
10,000-query probes using real symbols allocate zero bytes for unique and missing
lookups in both implementations, versus 10,560,000 and 4,800,000 bytes respectively
in the original C# path. Mixed-arity lookups retain the existing selection path;
no whole-build speedup is claimed. The already-running full Raven reconciliation
build uses the earlier d95abf83c compiler/source snapshot, not this optimization.


Namespace lookup preparation adds four shared source/merged namespace contract
cases for non-named member filtering, duplicate registrations, late registrations
and arity-selection changes. The declared-only lookup must not trigger declaration
completion. All 25 focused C# namespace/container contract cases pass; these tests
are linked into both parity projects, but execution against the full Raven library
remains pending its reconciliation build. No lookup implementation or cache policy
changes are included in this coverage slice.


Reconcile main `9b3dabcfb` into port `56632bd18`, preserving both histories and
retaining the renamed symbol API, target-service boundaries and receiver-aware
portable lowering. Main's extended metadata, native finality, constructed explicit
property identity and portable emission changes remain part of the shared compiler.
Carry character-provider normalization into the Raven target contracts; PE special
type classification continues through the port's reflection service boundary.
Keep main's exact-owned `System.Runtime.Value` conversion admission during this
merge. Its direct neoCLR condition in Compilation.Conversions is a follow-up
architecture item: move that policy behind an explicit target contract after
reconciliation, preserving selected-owner checks, .NET exclusion and conversion
regressions. Do not mix that refactoring into the merge resolution.
Shared C# contract tests cover selected provider identity, fallback precedence,
.NET exclusion and source-character normalization against both implementations.
All 182 shared component tests pass against the emitted Raven implementation;
307 focused C# compiler tests pass. This is component parity, not a full Raven
compiler build or self-hosting claim.

The pre-merge baseline terminated with 4,469 passed and eight failed tests in
IncrementalCompilationReuseTests. Its metadata-context helper still looks for
_metadataSession directly on DotNetCompilationServices after metadata lifecycle
ownership moved to DotNetMetadataServices. Later baseline batches/projects did not
run. Update that test helper to follow the existing _metadata owner without
changing the lifetime assertions or adding a compiler API. The focused rerun
passes, including all incremental-reuse cases. Preserve this pre-existing failure
evidence separately from merged validation.
Evidence is under artifacts/compiler-port/main-reconciliation-20261202.
Both C# core framework builds pass (net10.0 and net11.0), as do the native adapter
and probe builds against the current metadata SDK. Exact-file C# whitespace
formatting completes. The native finality probe passes CLR controls, generic
projection, production property flags and final virtual call emission. Generic
final implementation calls (ordinary/constructed owners and interface dispatch)
and managed-resource rejection/provider-laziness probes also pass. Remaining
C# parity passes all 4,327 cases; broad baseline validation is still pending.
Native probe projects must use Library
output and explicit native references; an executable fixture correctly fails for
missing Main, and inheriting repository .NET language targets adds an invalid
Raven.Core reference. The isolated fixture retains the original native dependency
and ownership settings. These setup failures are preserved in the logs.
The fresh native-enabled driver compiles an imported ArrayList.Count provider and
consumer; both the neoCLR interpreter and JIT return 42. Inputs retain the qualified
extended core and runtime binaries, with fresh provider/consumer output hashes and
commands recorded under native-execution. This is a bounded native execution check,
not full class-library or bootstrap qualification. No Rust build was required.
The first post-merge baseline exposed a stale ownership fixture still declaring
System.Value after main moved the configured carrier to System.Runtime.Value.
Update the positive fixture and retain negative old-name, unrelated-name and
wrong-owner controls. Both imported/source CLI-special-type provider collections
must remain empty for this nominal carrier. All 29 focused ownership/profile cases
pass. Retain the 33 completed baseline batches (2,932 passing executions) and resume
the unchanged baseline filters/project loop from failed batch 34; only the affected
test fixture changed. The resumed run passes batches 34–90, giving 8,769 passing
executions across completed batches, then batch 91 passes 136 and fails
PersistenceFileWatcherTests.WatcherTracksFileChanges. Its two-second creation
observation also fails alone. Temporary assertion diagnostics show no document,
and standalone System.IO.FileSystemWatcher controls receive no events on either
net10.0 or net11.0 for temporary, canonical temporary and repository paths after
writes and a five-second observation window. This reproduces outside Raven; the
host/platform cause remains unresolved and no watcher behavior or timeout is
changed to hide it. Retain the failed check and logs; continue the original
remaining filters/project loop from batch 92. This is not a passing full baseline.
A longer standalone .NET 11 observation on 2026-12-03 receives the first batch
of callbacks at 34.51 seconds after startup, following a first verified write at
1.29 seconds. Eight callbacks arrive during 61 seconds of observation. Therefore
the shorter controls do not establish permanent event loss. A native FSEvents
control sees no callbacks in a 20-second run and four in a separate 60-second run;
its log does not establish exact native latency. The unchanged repository test
still fails its first two-second assertion afterward. Record delayed delivery as
an observed host condition, without claiming the underlying cause or changing
the test timeout, production implementation, service state or baseline gate.
All 132 compiler batches have now executed, with 12,159 passing test
executions and the one unresolved watcher failure. The original remaining-project
loop reaches full Raven parity after C# parity passes all 4,327 cases again.
Stop that build deliberately to resolve an independently confirmed missing
ClosedHierarchyAttribute dependency: the previous immutable full parity run
reported CS0246 in PEClosedHierarchyContractTests, and the counterpart remains
absent from current Raven sources. Add the direct primary-constructor translation,
preserving params metadata, array identity, a read-only property and public sealed
CLR class shape (ordinary Raven class syntax). All 15 focused C# hierarchy cases
and both shared attribute-contract cases against the emitted Raven component pass.
The contract includes class and interface hierarchies for neoCLR; CLI metadata
shape validation is not a claim of native .NET closed-interface support or neoCLR
execution. Full C# parity now passes 4,329 cases. Restart the original remaining
project loop from Raven parity with this counterpart included; its results remain
pending.

That full Raven build was deliberately interrupted after a timed trace identified
excessive semantic-query work during analysis. Nearly the entire 20-second sample
was in the unused-variable analyzer, with about 18.8 seconds inside contextual
argument function lookup. This is measured work in a sampled interval, not proof
that the process was blocked or that this path explains the entire build time.
The focused pre-change baseline passes 113 cases. Two new local/parameter argument
query tests fail because they force unrelated source declaration completion.
Move the existing visible-value lookup before contextual method-group lookup in
the shared semantic model; preserve the contextual fallback. This host component
is not yet translated, so there is no Raven counterpart to change at this stage.
All 162 focused/adjacent cases pass after the change, including the two new
regressions, node-interest queries, generic method inference, unused-variable
analysis and .NET/neoCLR pattern-scope configurations. A small repeated-query
probe drops from about 5,003 ms to 29 ms for 1,000 calls; source-declaration
completion calls drop from one to zero. This single local measurement is not a
full-build speedup claim. The full Raven parity rerun remains pending. Preserve
the interrupted run and trace separately from completed test results.

The corrected host builds for net10.0 and net11.0, and the net11.0 driver's
compiler DLL matches the rebuilt library. An early trace of the parity retry
shows project loading/parsing; a second 20-second trace shows declaration binding
with about 5.2 seconds in imported namespace metadata-name construction. Stop
that retry deliberately to address this measured repeated allocation, rather than
waiting for another long run. Both C# and Raven now compute this immutable name
once in the namespace constructor. The 57-test namespace baseline passes; added
shared cases cover nested identity through both constructors without member
loading. All 59 focused C# cases and all 13 shared cases against the newly emitted
Raven component pass. The net11.0 compiler and refreshed driver build successfully.
A 100,000-query microprobe measures about 42 ms and 20.8 MB allocated before,
versus 13 ms and 40 bytes after (including the stopwatch allocation). These are
local measurements, not full-build timing. All 4,331 full C# parity cases pass.
Full Raven parity remains pending.

A further early trace exposes source attribute binding through ordinary
`ToDisplayString` calls used to capture binder lifecycle keys. Union classification
was queried before checking whether union-member expansion was requested or the
symbol implemented the union contract. Move those cheap guards first in both
sources. The 130-test display/lifecycle baseline passes; both new ordinary-name
regressions fail before the fix. All 132 focused C# cases and all 46 shared display
contracts against the emitted Raven component pass afterward, including the two
regressions. Existing nominal/structural union display and binder lifecycle tests
remain green. Both net10.0 and net11.0 compiler builds and the refreshed net11.0
driver build succeed; all 4,333 full C# parity cases pass. The
full parity retry was deliberately stopped again; no full Raven pass is claimed.

Two subsequent traces consistently identify syntax-list equality boxing,
source-namespace name reconstruction and repeated parent-scope list copying.
Stop that retry and address these local operations together. `SyntaxList<TNode>`
already had typed equality but lacked `IEquatable<T>`; add the interface and route
nullable operators through typed equality in both sources. Preserve null versus
default-list behavior and the existing green-node/parent identity contract.
Compute source namespace names once per symbol in both sources. In the shared
binder, copy inherited scopes only when appending a missing scope, retaining
reference-identity deduplication, order, parent ownership and fresh lookup of
global roots under declaration suppression. The binder itself is not yet ported.

The focused baseline passes 37 cases. The new equality-contract test fails before
the change. Review catches an initialization-order issue in the first eager
source-name cache: the base constructor registers the symbol before the derived
constructor runs. A registration-time identity test fails against that attempt;
lazy name initialization preserves the original behavior in both sources.

Final validation passes 43 focused C# cases, four shared syntax-list tests against
Raven, nine Raven namespace contracts and all 4,340 C# parity cases. The adjacent
190-case import/alias/generic/incremental suite passes for the scope changes. Both
compiler frameworks build. Add the previously unlinked syntax-list contracts to
both regular parity projects. Warmed-up probes allocate zero bytes after the
changes: 100,000 syntax comparisons previously allocated 11.2 MB, 100,000 source
namespace-name queries 17.6 MB, and 5,000 lookups through 20 binder levels 17.6 MB.
These are local measurements, not whole-compilation timing. Record allocation
review explicitly in the porting procedure. Full Raven integration remains pending.

The next full-port retry was deliberately stopped after roughly nine minutes:
profiles showed every binder level enumerating all global namespace roots again.
The earlier scope microprobe supplied an already-complete parent scope list and
therefore did not represent this real declaration-suppressed path. A replacement
probe uses 177 reference/source roots and 20 actual binder levels. For 1,000
queries, the baseline takes 15,245.335 ms and allocates 6,616,000 bytes; a single
query-owned collector takes 82.808 ms and allocates 4,272,000 bytes. These local
measurements do not establish whole-build performance. Root enumeration also
uses the module's typed immutable array to avoid enumerable boxing. Import binders
contribute to the collector before parent scopes, preserving precedence and
reference-identity deduplication. No state persists across queries. Binder and
CompilationSymbolLookup are not yet translated; their eventual Raven port must
carry this shared implementation, with .NET still the default.

The pre-change run exposed a separate concurrent diagnostic/symbol-query stall
in DocumentDiagnosticsAndSymbolQueries_ForPatternLoop_DoNotCorruptBinderLocalState.
Captured stacks show diagnostics and source-declaration gate waits. The remaining
191 import/alias/generic/scope/incremental cases pass before the refactoring; the
stalled case remains an explicit stabilization item, not a passing baseline. The
same 191 cases pass after the change, along with all 4,340 C# parity cases and
both net10.0/net11.0 compiler builds. Exact-file whitespace formatting passes.
The isolated concurrency test passes on retry, confirming the stall is scheduling
dependent; retain the captured failing run for the next stabilization slice.

The concurrency investigation finds that internal document diagnostics omitted
EnterSemanticAccess, unlike ordinary semantic queries. It could hold the diagnostic
collection lock while waiting for source declaration access, while a symbol query
held declaration access and needed diagnostics. Acquire the existing semantic lease
before invalidating macro state or reading/collecting document diagnostics. A new
cached/uncached cancellation theory fails on the cached case before this fix. The
existing mixed diagnostic/symbol-query concurrency test remains enabled. SemanticModel
has not yet been ported, so the shared host fix must carry into its future Raven
translation; no native neoCLR execution is established by these .NET-hosted checks.
Validation passes all 65 focused cases, including cached/uncached cancellation,
mixed diagnostics and symbol queries, cross-document macro concurrency, document
scoping and diagnostic caching. The net11.0 compiler and refreshed driver build,
with matching compiler assembly hashes; exact-file whitespace formatting passes.

The next full-port retry with scope collection and diagnostic access fixes was
stopped deliberately after about ten minutes, still in declaration work. Besides
namespace hashing and imported attribute reads, later stacks show namespace binder
creation repeatedly walking every syntax tree for global imports. Index the ordered
global directives and their ordinal name set once per compilation snapshot, with
atomic publication. This is syntax-only: it neither consults the semantic declaration
index nor shares resolved symbols or diagnostics. Keep duplicate directives and
syntax identity; namespace binders copy the keys before adding inherited imports.
Macro-only trees remain outside the consumer import scope. These host components
have not yet been translated and must retain this behavior in their Raven port.

The 59-case pre-change import/alias/namespace/macro-concurrency baseline passes.
A warmed probe creating 1,000 namespace binders over 1,000 syntax trees improves
from 2,526.775 ms and 449,904,000 bytes to 29.319 ms and 15,272,000 bytes. It calls
the actual BinderFactory path, but is not a full-build performance measurement.
New contracts cover directive ordering, duplicates, ordinal names, concurrent reads,
macro-only tree exclusion and fresh diagnostics after adding source trees.
All 61 focused cases and all 4,340 C# parity cases pass. Both compiler frameworks
(net10.0/net11.0) build and exact-file whitespace formatting completes. The first
contract assertion incorrectly required stable red-wrapper identity; list traversal
recreates those wrappers. The corrected assertion checks shared green identity,
syntax tree and span. No compiler workaround was introduced for that test issue.
Host swap use was about 34 GB during validation, so treat probe timings as
host-dependent; allocated-byte counts provide the direct local cost comparison.
Full Raven integration remains unqualified after the deliberately stopped retry.

The subsequent full-port attempt was stopped after profiling showed property
arrow bodies binding during member-signature declaration. Register property,
accessor and indexer body binders without executing those bodies; retain initializer
and signature inference. Deferred accessor recovery now includes indexers and
`init`, using the declared containing-type registry for ordinary types, unions and
extensions, with exact declaration identity for overloaded indexers. These recovery gaps
were hidden by eager binding. Binder and SemanticModel have not yet been translated;
carry this corrected shared behavior into their Raven implementation rather than
copying the old defect. This changes neither target policy nor language syntax.

Validation: the original six property regressions failed against eager binding while
64 adjacent cases passed; three additional indexer regressions also reproduced the
problem. After the fix, all 94 focused semantic cases and 32 separately run property,
indexer, accessor-identity and explicit-forwarding runtime/metadata cases pass on
modern .NET. All 4,340 C# parity cases also pass. Both compiler frameworks
(net10.0/net11.0) build, and exact-file whitespace formatting completes.
Regression development exposed
missing indexer, init, union and
extension owner recovery; each remains covered. A union fixture initially used the
reserved name `Value` and was corrected to `Computed`. Full Raven parity remains
pending; these focused results do not qualify the full compiler port.

The full-port retry with deferred property bodies reached declaration binding,
but a later stack and five-second trace still showed namespace-member discovery
hashing ordinary types before rejecting them as containers. Stop this retry after
2m15s and classify first. Allocate the query-owned duplicate set only when a
container exists, retain synthesized-container precedence, and keep source
attribute classification lazy. Compilation has not yet been translated; its Raven
port must preserve this correction.

The 48-case namespace semantic/metadata/completion baseline passes. A warmed
probe of 1,000 actual member queries over 1,000 ordinary source types drops from
641,680,040 to 200,528,040 allocated bytes, and from 1,597.519 to 454.803 ms.
These are local probe results, not full-build timings. Strengthen the existing
marked-container regression with an unmarked type whose static members have the
same names, ensuring ordinary type members remain excluded. All 48 focused cases,
21 separately run namespace runtime/code-generation cases and 4,340 C# parity
cases pass. Both compiler frameworks (net10.0/net11.0) build. Exact-file whitespace
formatting completes. Full Raven parity remains
pending; these .NET results do not establish native neoCLR execution.

The next full build reached method-body diagnostics but was deliberately stopped
at 11m44s (9m46s CPU) while investigating a measured syntax-span allocation path.
A standalone Roslyn comparison exposed a correctness defect: a parenthesized node
with a missing opening token and text `  value)` reported Raven Span `[2..10]`
outside FullSpan `[0..8]`; Roslyn reports `[0..8)`. Do not preserve this defect in
the originally proposed zero-width fallback. Both C# and Raven now obtain Span
from green-tree trivia widths and include missing boundary tokens when retrieving
exterior trivia. Explicit first/last-token navigation keeps its existing options.

The 35-case existing syntax baseline passes. Four of eight new shared contracts
fail before the correction; all 4,348 C# parity cases pass afterward. Tests cover
both missing boundaries, interior trivia, trivia attached to missing tokens,
ordinary tokens, empty roots and trivia-only roots. The original smoke probe
agreed on 40 parsed nodes yet missed the malformed factory case, so it was not
sufficient parity evidence. All 75 focused/adjacent syntax and recovery cases pass.
Both core frameworks and the driver build, and exact-file whitespace formatting
completes. A warmed production probe reads Span 10,000 times on a 100-member
class with only the 40-byte Stopwatch allocation (0.688 ms on this host), down
from about 129.7 MB before the fix. Capture allocation counts before formatting
probe output; the initial figures included first-use formatting costs. This is
local query evidence, not a full-build speed claim. A targeted probe extracts the
three changed members unchanged from SyntaxNode.rvn, emits them as Raven code,
and passes all eight boundary/trivia cases. Its surrounding node/token services
are the C# bootstrap; this validates the changed Raven member bodies, not the full
ported syntax hierarchy. The full Raven build and parity run remain pending and
are still required for reconciliation.

No RavenDoc site generation ran. .NET remains the default. The .NET-hosted
component tests do not establish native execution for the whole compiler.

After reconciliation, resume dependency-ordered porting and semantic parity while
fixing encountered neoCLR extended-metadata gaps and keeping target behavior
consistent. The final integration is a merge of the port branch back into main
after porting, parity work and stabilization are complete and validated.

## Runtime-unit projection and metadata stabilization

Port RuntimeUnitProjection directly, including recursive signature mapping, unit
materialization, branch preservation, metadata ownership and rejection of unsupported
intermediate-carrier members. Use explicit nullable metadata locals in both sources;
Raven typed captures follow its stricter null rules. Rename the local fieldInfo in
both implementations to avoid Raven's contextual field keyword.

Shared tests exposed two pre-existing defects, now corrected in both sources:
nominal matching discarded pinned wrappers sharing the element's full name, and
event signatures retained the removed intermediate System.Unit type. Preserve
TypeSpecification wrappers before projecting their elements and map event types
alongside accessors. Reduced failures and PE metadata round trips cover both; the
suite also checks indexer parameters, generic/array/modifier/pointer shapes, scope
ownership, no-result void returns, rejection behavior and actual branch/unit-value
execution. No stable emitted-opcode assertions were added.

Validation: 30 pre-change configured-unit cases pass; both C# core frameworks build;
Raven emission succeeds and all 12 shared component tests pass. All 42 final
focused C# cases and all 4,315 C# parity cases pass. Exact C# whitespace formatting
completes and git diff --check is clean. Evidence: artifacts/compiler-port/unit-projection
and /tmp/raven-unit-projection-*.log, including pinned/events before-fix failures.
The initial scope-identity assertion was corrected to expect the existing imported
core reference. Record unmeasured lookup opportunities separately; no new cache,
generator input or language syntax was introduced and no RavenDoc ran. These tests
execute on modern .NET, not native neoCLR, .NET Framework or NanoFramework.

Next: the remaining final PE normalizer dependencies. The ff96759d4 full integration
remains active on its immutable earlier snapshot and does not validate this slice.

## Reference-assembly resolution for final PE writing

Port CompilationReferenceAssemblyResolver directly, preserving full assembly
identity lookup, case-insensitive matching, first-reference precedence for duplicate
identities, separate versions, per-resolver definition ownership and inherited
Cecil fallback search. Read the requested FullName once within each call in both
sources; do not extend cache lifetime or claim a measured speedup. A failed read
still leaves no successful cache entry, so restoring the input permits retry.
No compiler gap was exposed by this translation.

Validation: both existing external-enum default emission/runtime baseline cases
pass; all eight final focused C# cases pass; all 4,303 C# parity cases pass; and
all six new shared C# resolver contracts pass against the emitted Raven component.
The two C# core frameworks build, exact C# whitespace formatting completes, and
git diff --check is clean. The component uses actual Cecil definitions and the
ported metadata-reference API. Evidence: artifacts/compiler-port/assembly-resolver
and /tmp/raven-assembly-resolver-*.log. The end-to-end emission tests still execute
the C# compiler; full Raven emission is not claimed. No generator inputs or
language rules changed and no RavenDoc ran. Validation targets modern .NET only.

Next: RuntimeUnitProjection, then the remaining final PE normalizer dependencies.
The ff96759d4 integration remains active against its immutable earlier snapshot.

## Target composition and configuration diagnostics

Port the complete CompilationTarget implementation and its new internal
CompilationTargetServices contract. C# Compilation implements the contract through
an explicit partial adapter. Target composition consumes the existing reflection,
runtime-policy and emission services; semantic references still receive the same
Compilation identity for validation and symbol creation. Preserve .NET defaults,
neoCLR native-only reference rejection, native reflection-core rejection, lazy
metadata setup, ordered/short-circuit diagnostics and per-compilation reuse rules.
This is not a port of Compilation's full constructor/setup or native execution.

Validation: 45 focused baseline cases; 109 final focused C# cases including real
Compilation target/configuration fixtures; and all 4,297 C# parity cases pass.
Twelve new shared cases cover selection, identity, loading, ordering and reuse.
The two C# core frameworks build and exact C# formatting completes. Raven component
emission succeeds and all 170 shared component cases pass against the actual
translated runtime contracts, metadata and emitter components.
Routing fixture Compilation values are inert identity tokens, not a simulated
semantic compiler. Evidence: artifacts/compiler-port/target-composition and
/tmp/raven-target-composition-*.log. No new language syntax, generator inputs,
CLI encoding or default-target behavior changed; no RavenDoc ran.

Next: reference-assembly resolution for emission, then the remaining Compilation
dependencies and constructor/setup integration.
The immutable ff96759d4 full integration remains a separate earlier snapshot.

## .NET compilation-service composition

Port DotNetCompilationServices with its actual metadata lifecycle, host accessors,
reflection projector and emitter. Both versions now receive references, import
options, ReflectionTypeServices and DotNetEmissionServices explicitly instead of
capturing Compilation. CompilationTarget supplies the existing per-compilation
services and emission adapter; runtime policy selection and .NET defaults remain
unchanged. Preserve lazy reference enumeration and metadata-session creation,
metadata reuse with independently owned projectors/symbols, and emitter operation
without metadata initialization. No speculative caches or generator inputs changed.

Validation: 42 focused pre-change cases, 57 final focused C# cases, and all 4,285
C# parity cases pass. Four new shared contracts exercise the composition itself.
Both C# core target frameworks build and exact C# whitespace formatting completes.
All 96 Raven component contracts pass, including the four new shared cases and
adjacent metadata ownership/import tests, using the actual translated reflection
and metadata implementations. Raven emission succeeds; reference suppression
warnings retain the documented C#-compatible null-forgiving behavior. Evidence:
artifacts/compiler-port/compilation-services and /tmp/raven-composition-*.log.
No RavenDoc ran. These checks target modern .NET; they do not establish native
neoCLR, .NET Framework or NanoFramework execution. Next: CompilationTarget
composition and remaining Compilation internals.

## Semantic-reference routing and compilation references

Port ISemanticMetadataReference, CompositeSemanticDataLoader, NativeSemanticDataLoader
and CompilationReference directly. Split the existing C# loader/reference classes
into matching files without changing their APIs or behavior. Keep native rejection
before file access, composite CLI omission results, exact compilation forwarding,
provider exception propagation and fresh provider invocation. Validation remains
owned by target configuration. Preserve compilation-reference equality/hash behavior,
internal construction and private primary-constructor captures; a record conversion
would not add value to these identity-based contracts.

Validation: 27 reference/importer baseline cases; 38 final focused cases; all 4,281
C# parity cases; and 16 emitted Raven component contracts pass. Eleven new shared
cases exercise routing, failure/no-fallback behavior, per-compilation ownership,
repeat invocation, equality and metadata visibility. Compilation values are inert
identity tokens created solely for these boundary tests; no constructor, setup or
semantic API is stubbed or claimed complete. Both modern .NET core builds and exact
C# formatting pass. Raven files use primary constructors, typed captures and
multiline bodies with declaration spacing. Evidence:
artifacts/compiler-port/semantic-routing and /tmp/raven-semantic-routing-*.log.
No syntax/semantic rule, generator input or default target changed; no RavenDoc ran.

The external neoCLR reference adapter retains the same interface contract. These
are .NET-hosted boundary tests, not native execution. The immutable ff96759d4 full
integration remains active on its earlier snapshot. Next: DotNetCompilationServices
and CompilationTarget composition, followed by the remaining Compilation internals.

## Runtime contracts and target policies

Port the complete CliRuntimeContract partials, DotNetRuntimeContract and
NeoClrCliRuntimeContract, including configuration checks, special-type metadata
names, feature capabilities, successful-type normalization, nullable lookup,
source-member/pointer policy, slices and runtime introspection. Port the remaining
NeoClrCliCompatibility policies and use their shared core-name constant in the
already translated legacy fault helper. Move RuntimeRangeSliceMembers to matching
standalone record files; preserve its descriptor value semantics.

Replace concrete Compilation parameters with RuntimeContractServices in both
sources. Compilation implements the narrow semantic boundary, inheriting the
existing intrinsic-type operations and retaining lookup/source-completion ownership.
The contract implementations keep their distinct target policies and do not cache
snapshot symbols. No default target, configuration diagnostic or native capability
changes. Remaining native metadata/codegen and full Compilation composition ports
are still pending.

Correct translation artifacts before validation: virtual member spelling, primary
constructor forwarding, mutable local copies of immutable Raven parameters and
explicit nullable captures. Preserve lookup/evaluation order when introducing those
captures. The qualified-property-pattern compiler defect was fixed in its own slice
in both parsers; no source workaround was retained. Raven layout repairs after
normalization preserve identical token kind/text sequences and restore declaration
spacing and comment lines.

Validation: 61 configuration/target baseline tests and 32 separately run runtime baseline
cases; 89 configuration/new-contract cases; 53 adjacent nullable/source-root/failure/
Self policy cases; all 4,270 C# parity cases; and 158 emitted Raven component
contracts pass. The new shared target fixture contributes 28 cases, including
configuration-before-service-access, capabilities, legacy distinctions, tuple/task
names, unit normalization/validation, introspection uniqueness and slice policies.
Both modern .NET core builds and exact C# formatting pass. Evidence:
artifacts/compiler-port/runtime-contracts and /tmp/raven-runtime-contract-*.log.
No generator inputs changed and no RavenDoc generation ran. Record repeated
runtime-member enumeration as a profiling candidate without introducing caches.

These validate compiler policy on modern .NET; they do not establish native neoCLR
execution or full self-hosting. The immutable ff96759d4 integration remains active
on its earlier snapshot. Next: remaining semantic-loader and target-composition
dependencies before the full Compilation port.

## Qualified property patterns in control-flow headers

The pending runtime-contract port exposes a shared parser defect: a qualified
property pattern such as `if value is not Namespace.Type { Member: not null }`
was treated as a member-value constant followed by a statement block. Expression
bodies and grouped patterns already parsed. Both C# and Raven now redirect a
qualified member expression followed by a property clause to typed pattern parsing.
Reuse the parsed expression; preserve empty and identifier-only statement bodies.

Validation: 99 focused parser/property-pattern baseline cases; 214 final parser
and adjacent cases; two .NET execution cases; and 115 shared parser contracts
against emitted Raven pass. All current 4,270 C# parity cases pass, including the
pending runtime-contract fixture. The parser artifact uses the real translated
ExpressionSyntaxParser and PatternSyntaxParser with the existing syntax/lexer seed.
An initial harness alias typo was corrected before testing the emitted classes.
Both modern .NET core builds, exact C# whitespace formatting and diff checks pass.
Evidence: artifacts/compiler-port/qualified-property-pattern and
/tmp/raven-qualified-property-pattern-*.log; the reduced initial repro is under
artifacts/compiler-port/runtime-contracts/parse-probe. Specification, syntax API
notes and website Markdown are updated. Existing grammar and highlighting already
cover these tokens; no generator model change or RavenDoc generation is required.
This is shared parsing; the runtime checks execute on modern .NET only.

Commit this stabilization correction separately, then finish validating the full
runtime-contract translation behind RuntimeContractServices.

## Compilation options, presets and analyzer-name sets

Port CompilationOptions, OutputKind, ReportDiagnostic, FrameworkProjectionMode,
OptimizationLevel, RuntimeFailureContract and NeoClrCliProfile. Extract analyzer-name
parsing/formatting into matching partials and port that dependency; analyzer-type
participation policy remains in C# until the analyzer dependency port. Keep .NET
as the default, fresh preset identity, immutable copies, case-sensitive diagnostic
keys, case-insensitive analyzer names and explicit runtime-contract ownership.
Qualify MetadataImportOptions construction in Raven because its callable type-name
syntax shares expression lookup with the nullable property; C# uses explicit new.

The unit-contract regression first fails against C#: WithTargetCoreAssemblyName
ignored its second argument. Both sources now honor an explicit contract while
omitted/null arguments retain the old selection; WithRuntimeUnitContract(null)
remains the explicit clearing operation. Shared contracts lock that behavior.

The port also exposes static data lookup on a same-named type/property. Extend the
existing enum-constant binder rule to static fields/properties with matching type
identity, without evaluating the getter. A cold receiver query previously published
an available type even when a differently typed property should win; bind that
collision in its member context before caching the answer. Binder/SemanticModel
remain C# and their corrections must be retained when translated. Tests cover cold
and warm symbol queries, a differently typed control, .NET getter non-evaluation,
and neoCLR semantic selection with host references. Method-overload selection is
not broadened. No grammar/TextMate changes are needed; update the specification,
compiler API notes and website authoring Markdown without generating RavenDoc.

Validation: 54 options/configuration and 240 member/type-resolution baseline cases;
109 final options/configuration cases; 267 final focused/adjacent semantic cases;
three separate .NET execution cases; all 4,234 C# parity cases; and 130 emitted
Raven component contracts pass. The component includes the real metadata/host/PE
and instrumentation dependencies plus 29 new option/failure/name-set cases. Both
modern .NET core builds, exact-file C# whitespace formatting and diff checks pass.
The failure-policy fixture initially omitted ToMetadataName and was corrected;
there is no production workaround. Evidence: artifacts/compiler-port/compilation-options,
/tmp/raven-compilation-options-*.log and /tmp/raven-static-data-*.log. No generator
inputs changed. Record preset-copy allocation and name-lookup profiling candidates
without asserting measured speedups or introducing broader caches.

The full immutable ff96759d4 integration remains live on its earlier snapshot; it
does not include this slice. These checks do not establish full self-hosting or
native neoCLR execution. Next: CLI runtime-contract and target-composition
prerequisites before porting the remaining Compilation implementation.

## Performance instrumentation dependency port

Port PerformanceInstrumentation and its seven counter groups as separate Raven
files before CompilationOptions. Preserve enabled/disabled ownership, all 41
conditional attributes, 80 Interlocked operations and 67 Volatile reads. Keep
readonly snapshot records and the binder location-key record's factory and value
semantics. The translation helper initially omitted that nested factory; restore
it directly. No C# implementation changes or new language rules are required.

Validation: 32 focused binding/diagnostic-cache baseline cases and three adjacent
extension instrumentation cases pass. Nine new shared contracts pass against the
original C# implementation and emitted Raven; all 4,205 C# parity cases pass.
Coverage includes concurrent increments, disabled null-node calls, each counter
lane, snapshot equality/deltas, binder location identity, resets, summaries and
Conditional/IsReadOnly metadata. Exact-file C# test formatting and diff checks pass.
The component compiles successfully; the final constructor cleanup changes spacing
only. Evidence: artifacts/compiler-port/instrumentation and
/tmp/raven-instrumentation-*.log. The C# compiler implementation and generator inputs are unchanged,
so no additional C# core rebuild or generator run is required. No RavenDoc ran.

The full immutable ff96759d4 integration remains active on its earlier snapshot.
These are modern .NET compiler-host checks, not native neoCLR execution. Native
atomics, timestamps and conditional calls will need equivalent hosting support.
Next: remaining CompilationOptions dependencies and the options/preset port.

## .NET emitter validation and dispatch

Port DotNetCompilationEmitter through DotNetEmissionServices, with a C# compilation
adapter supplying semantic facts, selected metadata core identity and fresh
CodeGenerator dispatch. TargetPlatform and TargetDiagnostics are ported as
prerequisites. Preserve compatibility-check order, diagnostic identities, unchanged
options for default core selection, copied options for selected cores, resource
retention, stream ownership and generator exception propagation. CompilationTarget
still selects policy; the concrete generator/Compilation adapter remain C# pending
their dependency ports. No native backend capability is added.

Validation: 46 focused baseline cases; 59 adjacent C# backend/metadata-emission/
configuration and new contract cases; 4,196 C# parity cases; and 22 emitted Raven
component contracts pass. Both modern .NET core builds, exact-file whitespace
formatting and diff checks pass. Evidence: artifacts/compiler-port/dotnet-emitter
and /tmp/raven-dotnet-emitter-*.log. Shared tests check reject-before-write behavior,
repeated dispatch, options, streams, exceptions and target diagnostic identities.
No generator inputs changed and no RavenDoc generation ran. Native neoCLR execution
and full self-hosting are not claimed. The immutable ff96759d4 full integration is
still live and does not include these later emitter changes.

Next: remaining compilation configuration and concrete generator/composition
prerequisites, retaining the validated target boundaries.

## Emission options and backend contracts

Port EmitOptions, ICompilationEmissionBackend and internal ICompilationEmitter.
Keep the existing public backend signature and the ported Compilation declaration;
no concrete backend implementation or completed Compilation port is implied.
Retain reference identity for options/descriptors, defensive AssemblyName copies,
ordinal resource names, one-pass collection snapshots and lazy resource providers.
Move the resource-copy test from the runtime fixture into shared contract coverage.

A proposed direct identity-string copy avoided AssemblyName reconstruction but
skipped existing copy-time validation for incomplete identities. Retain the original
implementation in both sources, add an incomplete-identity regression and record
the optimization as a profiling/compatibility candidate. No C# option behavior was
changed. The standard .NET default and native backend capability checks remain.

Validation: 11 focused baseline cases; 26 adjacent C# option/resource/retargeting
cases; 4,183 C# parity cases; and nine emitted Raven option/resource contracts pass.
Both modern .NET core builds pass. The final behavior-bearing Raven sources emit
successfully; subsequent interface cleanup only removes duplicate blank lines.
Evidence: artifacts/compiler-port/emit-options and /tmp/raven-emit-options-*.log.
No generator inputs changed and no RavenDoc generation ran. Native neoCLR execution
and complete self-hosting are not claimed. The full immutable ff96759d4 integration
remains live on its earlier source snapshot.

Next: concrete emitter/composition dependencies and the remaining Compilation API.

## Metadata lifecycle composition

Extract DotNetMetadataServices from DotNetCompilationServices and port it to Raven.
The composition wrapper retains emitter construction; the lifecycle takes explicit
references/import options and ReflectionTypeServices. Construction and lazy projector
access do not enumerate references. BeginSetup seeds runtime handles; semantic setup
validates inputs before reuse, then creates a per-compilation semantic loader.
Nullable internal handles document the pre-setup state while compilation-facing
properties preserve their setup-before-use contract. Compilation assigns references
and options before constructing this composition, preserving initialization order.

Validation: 31 focused baseline cases, 34 adjacent C# lifecycle/host/metadata
cases, 4,177 C# parity cases and 92 emitted Raven component contracts pass. The
combined component compiles metadata services, the loader, PE symbols and host
runtime together against the earlier Raven dependency assembly. Both modern .NET
core builds and exact-file formatting pass. Evidence:
artifacts/compiler-port/metadata-services and /tmp/raven-metadata-services-*.log.
The full immutable ff96759d4 integration remains live and excludes this slice.
No generator inputs changed and no RavenDoc generation ran. Tests execute on modern
.NET; native neoCLR execution and complete self-hosting are not claimed.

Next: emission-options/backend and remaining compilation composition dependencies.

## Host runtime services port

Port DotNetHostRuntime with its explicit metadata-host implementation, per-host
maps, process-wide path/runtime maps, trusted-platform setup, runtime loading and
all type-resolution overloads. Snapshot the registration identity name once in both
sources and annotate the existing null-in/null-out registration contract. Preserve
fallback order and exception behavior. Keep platform scan/concurrency work in the
existing profiling list instead of changing global cache semantics during the port.

Extract host-only tests from the compilation-integration fixture and share them
with the Raven component. Add explicit interface dispatch, emit-core selection,
imported named-type resolution and invalid-input contracts. The new empty-name
assertion initially expected null; both sources correctly retained ArgumentException,
so correct the test rather than change the implementations.

Validation: 28 focused baseline cases; 34 adjacent C# host/metadata/type-name cases;
4,174 C# parity cases; and 16 emitted Raven host/path contracts pass. Both modern
.NET core builds and exact-file formatting pass. The final formatted Raven source
emits successfully. Evidence: artifacts/compiler-port/host-runtime and
/tmp/raven-host-*.log. Tests exercise the Raven host with C# metadata/symbol
dependencies, not a complete self-hosted compiler. No generator inputs changed and no
RavenDoc generation ran. Native neoCLR execution is not claimed. The CLI-backed
neoCLR path retains the shared host; native API provisioning remains future work.

The immutable ff96759d4 full integration remains live and excludes this slice.
Next: compilation-service composition and its dependency boundary, followed by
remaining semantic-loader composition required for a complete compiler host.

## Host runtime path resolver port

Port DotNetRuntimeAssemblyPathResolver before its DotNetHostRuntime consumer.
Reuse its C# filesystem tests against the emitted Raven implementation, adding
prerelease tie ordering and unparseable-major coverage. Both implementations compute
candidate filenames once and carry their derived sorting values in a named tuple,
preserving exact SDK/NuGet mappings, stable-first numeric versions and existing
fallback ordering. Keep filesystem results uncached. Record platform-assembly
snapshot costs and initialization concurrency as follow-up investigation items.

Validation: 12 focused baseline cases; 38 adjacent C# host/metadata/path cases;
4,168 C# parity cases; and all 10 shared resolver cases against emitted Raven pass.
Both modern .NET core builds and exact-file whitespace formatting pass. Initial
translation diagnostics required explicit nullable handling and correct lambda
syntax; no language rule was changed. The final formatted Raven source emits
successfully. Evidence: artifacts/compiler-port/runtime-path and
/tmp/raven-runtime-path-*.log. No generator inputs changed or RavenDoc ran.
These tests exercise modern .NET filesystem behavior, not native neoCLR execution.
The earlier full ff96759d4 integration is still live and excludes this slice.
Next: DotNetHostRuntime, retaining its target boundary and registration behavior.

## Semantic metadata loader and reference port

Port DotNetSemanticDataLoader and setup, its semantic-loader interface, target
initialization exception, and file/image MetadataReference API. DotNetMetadataHost
now isolates host path/runtime registration in both sources; DotNetHostRuntime
adapts the existing implementation. Preserve per-loader symbols, reusable input
snapshots, lazy transitive references and caller-owned temporary image files.
CompilationReference awaits the compilation port. Keep custom path equality rather
than replacing the reference class with a record that changes its semantics.

Both setup implementations use a local ordinal-ignore-case HashSet to avoid
repeated linear fallback-path membership checks, retaining the ordered list and
original explicit reference sequence. No measured speedup is claimed. Record
repeated runtime registration as a profiling candidate with retry/lifetime checks.

Validation: 24 targeted baseline cases; 31 adjacent metadata loader/session/resolver
cases; five original C# reference contracts; 4,158 final C# parity cases; and 89
emitted Raven component contracts pass. Both modern .NET core builds and exact-file
C# whitespace formatting pass. The first component compile identified the missing
reference API dependency; the second succeeds with that API ported. Evidence:
artifacts/compiler-port/semantic-loader and /tmp/raven-semantic-loader-*.log.
No generator inputs changed and no RavenDoc generation ran.

The CLI-backed neoCLR path continues to use the same .NET metadata host; native
semantic loading remains separate. These tests execute on modern .NET, not native
neoCLR. The full ff96759d4 integration is still running on its immutable earlier
snapshot and does not validate this slice. Next: port host runtime/composition
services without moving target policy into shared symbols.

## Reflection loader port

Port ReflectionTypeLoader through ReflectionTypeServices, plus its PE registration
extensions. Extract the already ported DotNetInterfaceDeclaration value record into
matching standalone C#/Raven files; retain one definition per source tree. Preserve
reflection caches, nullability locking, generic owners/arguments, tuple names,
fixed-array metadata, interface-reader callbacks and fallback behavior. Use a Raven
function type for the optional callback. Preserve explicit internal/private member
accessibility. Nullable reflection outputs now carry nullable annotations and
NotNullWhen(true) in both sources; Raven intentionally requires explicit captures
rather than flow narrowing from that attribute.

The shared callback tests exposed implemented interfaces being discarded after
an enclosing nullable context wrapped their roots. Both sources normalize the
root after applying flags, retaining nullable generic arguments. Keep raw runtime
array interning as a separate profiling candidate until completion/lifetime rules
are validated. The array allocation and return-conversion compiler gaps found by
this port were committed separately above the earlier in-progress records.

Validation: 4,146 C# parity cases, 100 adjacent metadata/framework cases and 77
emitted Raven component contracts pass (15 loader contracts plus 62 dependency
contracts). Coverage includes closed/nested identity, array rank, pointer/by-ref
reuse, nullable properties/elements, tuple names, interface-reader override/fallback
and nullable interface arguments. The callback regression failed before the shared
fix. Both modern .NET core builds, exact-file C# formatting and diff checks pass.
No generator inputs changed and no RavenDoc generation ran. The component's fifth
compile was deliberately stopped when the interface fix superseded it; the final
seventh compile and tests succeeded. Evidence: artifacts/compiler-port/reflection-loader
and /tmp/raven-loader-*.log. Native neoCLR execution is not claimed.

Next: DotNetSemanticDataLoader and its runtime-registration dependencies. The full
ff96759d4 integration run remains live on its immutable earlier source and does
not validate the later loader/compiler corrections.

## Reflection loader in progress: constant return conversion

Reduce the loader's `byte` return diagnostic to integer constants in return
positions. Both target selections incorrectly rejected 0 and 255; use the existing
expression-aware conversion classifier instead of type-only assignment checks in
return binding, method/local expression bodies, trailing-expression validation and
lambda return diagnostics. Preserve out-of-range and nonconstant rejection.
The expression classifier already has matching C#/Raven implementations; the
affected BlockBinder/MethodBodyBinder sources have not yet been ported.

Validation: 16 constant-argument baseline cases; four reduced failures before
fixing; 92 adjacent return/lambda/async/conversion cases and a final 34-case focused
run pass, including folded constants, nonconstant controls and .NET runtime/metadata
coverage. All 4,131 C# parity cases pass. Both core framework builds and exact-file
formatting pass. neoCLR coverage checks diagnostics, not native execution. Evidence:
/tmp/raven-byte-return-*.log. Commit this stabilization separately; the loader's
next component compile uses the corrected binder and remains pending.

## Reflection loader in progress: composite array allocation

The loader translation is in progress against ReflectionTypeServices, with eight
new shared loader contracts passing against C#. Its tuple-storage allocation
exposed a parser gap for `(string?, TypeSymbol)[](count)`. Fix both parsers and
commit that stabilization separately before completing the loader. Preserve tuple
element types (named/nested included) and existing rank-one allocation behavior.

Validation for the parser correction: 21 allocation baseline cases; two reduced
parser failures before fixing; 123 adjacent C# cases, 107 emitted Raven parser
contracts and 4,131 C# parity cases pass. Runtime coverage checks default tuple
storage and length on .NET. Targeted net10/net11 core builds and exact-file
formatting pass; no generator changes or RavenDoc generation. Evidence:
artifacts/compiler-port/tuple-allocation and /tmp/raven-tuple-*.log.
The loader has not yet emitted successfully: finish nullable-flow translations,
its remaining dependency harness, and investigate the byte-return diagnostic.
The full ff96759d4 integration build remains a separate earlier snapshot.

## Reflection loader compilation services

Introduce matching C#/Raven ReflectionTypeServices contracts. The C# loader no
longer depends on concrete Compilation, reads its options or reaches through its
host runtime. Compilation owns policy selection, host type resolution and shape
factories; structural function creation stays there because it needs source
declaration services. Retain loader-owned caches, locks, registrations and lazy
completion. Remove the unused Compilation accessor. Preserve .NET defaults and
the neoCLR CLI compatibility guards; no new native encoding is introduced.

Validation: 67 focused baseline cases; targeted core builds on net10/net11;
114 metadata/framework tests (including supplied policies without a Compilation)
and 4,128 C# parity cases pass. The Raven service contract emits successfully
against the existing ported dependencies. This is contract compilation evidence,
not Raven loader execution: the implementation translation is next. Exact-file
whitespace formatting and diff checks pass; no generator inputs changed and no
RavenDoc generation ran. Evidence: artifacts/compiler-port/reflection-services
and /tmp/raven-reflection-services-*.log. The independent full ff96759d4 build
continues on its immutable earlier source.

## Reflection identity and nested generic helpers

Extract MethodIdentity, ReflectionTypeExtensions, ReflectionGenericArgumentExtensions
and SymbolNestedLookupExtensions from the C# loader and port them to Raven. Retain
record value/display semantics, constructed-method normalization, nullable type
recognition and outer-to-inner generic argument ownership. Read each nested candidate
name once while preserving exact-arity preference and the name-only fallback.

Reduced regressions exposed a module cache collision between assembly versions and
missing reuse of successfully resolved closed nested types. ReflectionMetadataCacheKey
now retains full assembly identity and closed generic arguments in both sources;
the C# loader caches successful closed nested resolutions. The loader itself remains
to be ported. Remove its unused display-string computation. Open/context-dependent
types and error results are not newly cached by the nested path. Broader assembly
selection policy is unchanged; generic slice allocation remains a profiling candidate.

Validation: 45 metadata/module baseline cases and 4 nested-loader baseline cases;
two reduced failures before fixes; 18 focused cases, 4,128 C# parity cases, 67 adjacent
metadata cases and 62 emitted Raven component contracts pass on modern .NET.
The first Raven compile caught an incorrect `..<` translation; use Raven's `..`
exclusive range. Jagged array allocation and per-level slicing execute successfully.
Targeted core build, exact-file C# whitespace formatting and diff checks pass.
No generator inputs changed, no RavenDoc generation ran, and native neoCLR execution
is not claimed. Evidence: artifacts/compiler-port/pe-reflection and
/tmp/raven-reflection-*.log (plus /tmp/raven-pe-cache-*.log).

The immutable ff96759d4 integration build remains live on its earlier source;
its pending result does not validate this slice. Next: introduce the loader's
compilation services contract and port ReflectionTypeLoader itself.

## PE assembly/module ownership and friend access

Port PEAssemblySymbol, PEModuleSymbol and FriendAssemblyAccess. Introduce matching
ReflectionModuleTypeProvider contracts so module reference fallback uses a supplied
assembly view rather than concrete ReflectionTypeLoader/Compilation reach-through.
Retain module-owned type/namespace caches, locking, metadata identity and provider
selection. Generate both symbol visitor partials through the main Raven project.

Shared tests exposed stale global namespaces after AddModules and runtime-type
lookup stopping at the first module miss. Both sources now invalidate the composed
namespace and continue to the first resolved type. Keep nullable module entries
explicit. Remove unused private namespace/type lookup paths and dead commented
code; reuse TypeInfo.AsType once during creation and use span equality for key
bytes without mutating parameters. Record broader repeated identity work for later
profiling. Friend access retains weak per-pair decisions, metadata-only grant reads,
qualifier validation and strong-key checks. Its index-skipping scanner remains an
explicit while loop in Raven; range iteration would change escape handling.

Validation: 84 pre-change baseline cases; both reduced C# lookup failures before
fixing; 4,111 C# parity cases, 45 emitted Raven component contracts (23 new plus
22 adjacent named-type contracts), and 107 adjacent metadata/accessibility cases
pass. Project-generated assembly/module visitor partials match the tested component.
The first component harness generation omitted existing visitor partials; regenerating
the full component set resolved those TypeLoadExceptions. The required build with
SKIP_RAVEN_DOCS=1 and final formatting/diff checks pass. The build reports existing
MapEntry initialization warnings on both modern .NET frameworks, with zero errors.
Evidence: artifacts/compiler-port/pe-module and
/tmp/raven-pe-module-*. No RavenDoc generation; modern .NET execution only.

Next: ReflectionTypeLoader and its remaining dependencies. Audit its and the module's
simple-assembly-name metadata cache keys against full assembly identity matching
before adding further caching; reduce same-name/different-version cases first.

## Imported named types, arrays and unions

Port PENamedTypeSymbol and its array, extension-receiver and closed-hierarchy
partials together with PEArrayTypeSymbol and PEUnionSymbol/Case/Companion. Preserve
the reflection provider boundary, lazy signatures/member loading, generic origin
identity, target-owned array mappings and distinct semantic/physical union owners.
Register named-type and array visitor generation in the Raven project. The component
includes the real substitution, documentation and extension-property dependencies;
no placeholder symbol or resolver implementations replace compiler behavior.

Share ExtensionMemberFacts classification with the public C# extension-property
facade. Consolidate attribute retrieval behind one MemberInfo helper in both sources,
retaining lazy type-attribute enumeration and ArgumentException-only recovery. This
removes duplicated retrieval paths and an unreachable catch around local assignment.
Do not cache repeated metadata reads speculatively; record their lifecycle and
failure constraints in the profiling follow-up list.

The port exposed existing-target tuple assignment and discarded-indexer argument
bugs, fixed separately in bf201648d and 19447804c. The translated importer uses the
ordinary tuple assignment and postfix index syntax with those compiler fixes.
Shared contracts cover reflection shape, provider classification, nested generic
parameters, constructed definitions, generated visitor dispatch, completion,
deferred attribute reads/failures, extension classification short-circuiting,
array rank/lazy element resolution, repeated named-field identity, and union case
semantic versus metadata owners. Raven sources use explicit private state, function
types, typed nullable captures and same-line braces with separated declarations.

The 86-case pre-change baseline passes. The formatted Raven component emits and
passes 22 shared C# contracts. All 4,088 C# parity cases and 191 adjacent metadata/
extension cases pass. The required build with SKIP_RAVEN_DOCS=1, project-generated
symbol partials, exact C# whitespace formatting and diff checks pass. The generated
named-type/array partials match the tested component visitors. No RavenDoc generation.
Evidence:
artifacts/compiler-port/pe-named and /tmp/raven-pe-named-*. Modern .NET validation
is not native neoCLR execution or proof of full compiler self-hosting.
Next: PE module/assembly ownership and reflection-loader dependencies.

## Full integration snapshot aad66a280

The immutable aad66a280 snapshot completed its required build, 3,827 C# parity
cases, the full Raven project build (zero errors), and 3,891 Raven parity cases.
It predates the recent component slices and is not proof of full self-hosting.
Evidence: artifacts/compiler-port/integration-aad66a280. Earlier entries below
describe its historical in-flight state.

## Existing-target deconstruction stabilization

The named-type importer exposed field tuple assignments rejected during binding or
parsing. Both parser sources now accept writable member/indexer targets in assignment
context. Ordinary binder assignment rules validate readonly/accessibility/conversion
requirements; existing mutation stabilization captures locations before RHS evaluation,
then conversions precede stores. No backend-specific bound node is introduced.
Public data-flow analysis reports the original local writes without exposing temporary
locals; obsolete bound-shape assertions were removed while public API checks remain.

Validation: 67-case pre-change assignment baseline; targeted compiler builds;
4,066 C# parity cases; 104 shared tests against the emitted Raven parser component;
and 125 final focused semantic/data-flow/runtime/neoCLR-lowering cases pass.
The broader adjacent pass had 1,559 passes and one failure in an obsolete shape
assertion; retaining that test's data-flow checks exposed the missing writes, now
fixed and covered by the final 125-case pass. Formatting and diff checks pass.
The initial broader run stalled in a workspace concurrency test; both old and new
compiler versions pass it in isolation. Its captured lock-wait evidence is recorded
in the stabilization log for separate investigation, not counted as a suite pass.

Validation executes on modern .NET. The neoCLR case proves portable-body lowering,
not native execution. The binder/data-flow owners are not yet Raven-ported. No
RavenDoc generation. Evidence: artifacts/compiler-port/deconstruction-targets and
/tmp/raven-deconstruction-*. The PE named-type importer remains an uncommitted slice.

## Union import helpers

Port UnionFacts, UnionFieldUtilities and UnionCompanionSymbol as prerequisites for
the connected PE named-type/union importer. Preserve ordinal metadata-name and
backing-field recognition, legacy case-name compatibility, provider/factory shape
checks and standard-carrier-only widening. Use Raven's existing postfix increment
syntax directly for the span normalization loop; keep the stack allocation and
slicing behavior recognizable against C#.

Shared tests initially exposed InvalidProgramException in six normalization/payload
cases. The CLI indexer argument fix in 19447804c addresses the underlying discarded
value context; a reduced block-expression argument regression covers that failure.
The direct postfix form also failed before the emitter fix and passes afterward.

Validation: targeted compiler build; 4,060 C# parity cases and 29 shared contracts
against emitted Raven pass. The adjacent indexer fix passed 230 runtime cases after
219 baseline cases. Exact C# test whitespace formatting and Raven layout review are
complete. Evidence: artifacts/compiler-port/union-import-facts and
/tmp/raven-union-import-facts-*; no documentation generation. These shared contracts
run on modern .NET, not native neoCLR. The full named-type importer remains in progress;
its field tuple-assignment gap is reduced but not fixed by this slice.

## Named-type provider and special-type classification

Introduce ReflectionNamedTypeProvider in C# and Raven, separating named-type
imports from Compilation-owned intrinsic, interface, runtime iteration and
special-type policy. Port PESpecialTypeFacts with the original ordinal mapping,
including async-provider override precedence and the legacy task alias. Keep
neoCLR CLI tuple normalization and deferred array fallback at the loader boundary.
The full PENamedTypeSymbol body and its array/union implementations remain to be
ported; this slice establishes their provider dependency.

Read assembly identity once per classification, retain the lazy array fallback,
and record per-symbol classification caching as a profiling candidate. The porting
procedure already includes small computations on frequent paths, safe local changes
in both sources and documented validation requirements for deferred opportunities.

Validation: 76 targeted baseline cases, targeted compiler build, 4,031 C# parity
cases, 17 shared contracts against emitted Raven and 86 adjacent provider, array,
runtime-iteration, target special-type and union interoperability cases pass.
Provider tests verify reflection-read counts and CLI tuple assembly/value-type
guards. Exact C# whitespace formatting, Raven layout review and diff checks pass.
Evidence: artifacts/compiler-port/pe-type-provider and /tmp/raven-pe-type-provider-*.
No documentation generation. Modern .NET validation only; no native neoCLR execution
or full self-hosting claim. The immutable full compiler snapshot is still running.

## Closed-hierarchy reader dependency

Extract PEClosedHierarchyMetadata from PENamedTypeSymbol and port the complete
file/attribute reader through ReflectionAssemblySymbol. Preserve the framework
closed-type marker's direct-subclass discovery and the legacy compatibility
attribute, explicit path precedence, disposal and exception filtering. The full
named-type symbol remains to be ported; this isolates its metadata-reading
prerequisite without replacing its remaining symbol-resolution work.

Three regressions expose first-comma truncation of constructed generic and escaped
CLR names. The C# switch and Raven match scanners now preserve brackets and escaped
characters while removing only the outer assembly qualification. Public importer
coverage proves a generic permitted subtype retains its Int32 argument. Record
per-module subclass indexing as a profiling candidate with load-context lifetime
and incomplete-type-loading constraints.

Validation: six existing metadata baseline cases; three shared cases fail before
the fix; targeted compiler build, 4,014 C# parity cases, 13 shared contracts against
emitted Raven and 39 adjacent metadata/exhaustiveness/runtime cases pass. Exact
C# whitespace formatting, Raven layout review and diff checks pass. The focused
Raven harness includes MetadataLoadContext for its earlier port-assembly dependency.
Evidence: artifacts/compiler-port/pe-closed and /tmp/raven-pe-closed-*.
No documentation generation; modern .NET validation, no native neoCLR execution
or full compiler self-hosting claim. The immutable full snapshot remains live.

## Imported namespace lookup and retry recovery

Port PENamespaceSymbol through ReflectionNamespaceTypeProvider and
ReflectionNamespaceModule, retaining module-owned interning and indexed discovery.
Extend the reflection assembly contract with completion, register namespace visitor
partials, and explicitly annotate the optional stored module in both sources.
Keep module-declaration and primitive-provider policies at the loader boundary.

Two regressions establish that failed full/name loads were incorrectly marked
complete. Both implementations now mark only successful loads complete, release
waiters in finally, and permit retries. A later-completion failure test proves that
retry preserves already interned type identity without duplicate registration.
Compute the qualified namespace name once per load; record repeated member-list
scans as a profiling candidate with synchronization and partial-load constraints.

Validation: required generator/build script passed; 64 focused and 66 feature-suite
baseline cases; two failing
retry regressions before the fix; 4,001 C# parity cases, 11 shared contracts against
emitted Raven and 115 adjacent namespace/import/module cases pass. Exact C#
whitespace formatting, Raven layout review and diff checks are complete. Evidence:
artifacts/compiler-port/pe-namespace and /tmp/raven-pe-namespace-*.
The baseline feature script emitted macro documentation through build defaults;
subsequent required-build validation disables documentation generation. No
RavenDoc end-to-end tests were run. The component proves modern .NET behavior,
including the module-policy flag, not native neoCLR execution or full self-hosting.
Next: the remaining PE named-type, module and assembly importer dependencies.

## Imported methods and local reflection review

Port PEMethodSymbol and its conversion/overload-priority partials through
ReflectionMethodTypeProvider. Register generated method visitors. The contract
retains parameter/attribute resolution and adds registration, generic-parameter
resolution and reflected interface-method lookup; ReflectionTypeLoader keeps cache
ownership. Preserve constructor order, lazy signature/attribute caches, metadata
identity/count fast paths, error fallbacks, explicit interfaces and generic methods.
The nested metadata key remains a readonly record struct with value semantics.

The shared declaration-key test caught a translator loss of the GUID `N` format;
explicit formatting restores the C# spelling. Preserve the NotNullWhen output
annotation. Both sources reduce IsAsync to one reflected return-type read without
changing its Task/Task<T> rule. Record broader signature/key lookup optimizations
as profiling candidates rather than adding unproven caches during translation.

Validation: 51 method/metadata baseline cases and five async-shape baseline cases;
required generator/build script passed with RavenDoc generation disabled; 3,990 C#
parity cases, 22 shared contracts against emitted Raven and 162 adjacent cases pass.
The Raven component includes the method/parameter implementations and their ported
dependencies, using the earlier full port assembly for remaining dependencies.
Exact C# whitespace formatting, Raven layout review and diff checks are complete.
Evidence: artifacts/compiler-port/pe-method and /tmp/raven-pe-method-*.
This is modern .NET validation, not native neoCLR execution or full self-hosting.
The immutable aad66a280 full snapshot remains live. Next: remaining PE namespace,
module/type/assembly imports and their registration contracts.

## Lookup identity dependency

Extract the lookup-key helpers into matching C# and Raven SymbolExtensions partials
before porting PEMethodSymbol's shallow-key fallback. Preserve provider declaration
keys without reading signatures, definition-versus-view parameter selection,
generic arguments, alias unwrapping, nominal nesting and structural type shapes.
Raven uses required typed captures for intentionally nullable recursive inputs.
No language or target policy changes are introduced.

Validation: four existing method-lookup baseline cases pass; targeted C# build
passes; 3,968 C# parity cases, 13 shared contracts against emitted Raven and 17
focused/adjacent lookup cases pass. Exact C# whitespace formatting, Raven layout
review and diff checks are complete.
The Raven component is compiled against the earlier port assembly for dependencies;
this does not establish full compiler or native neoCLR execution. Evidence:
artifacts/compiler-port/lookup-identity and /tmp/raven-lookup-*. No RavenDoc generation.
The full PEMethodSymbol translation remains next, through explicit reflection and
method-registration contracts.

## PE method classification dependency

Before translating the full method importer, reconcile its two constructor paths.
The containing-type constructor omitted init-only detection present in the explicit-
owner constructor. Both now call PEMethodKind, maintained in C# and Raven, using
ordinal metadata-name tests and the full IsExternalInit required-modifier name.
The shared rule preserves conversion/operator/accessor/explicit-interface kinds;
an unrelated modifier with the same short name remains an ordinary setter.
This is a method-port dependency slice, not a claim that PEMethodSymbol is ported.

Validation: 85 focused baseline cases; one of the two constructor regressions fails
before the fix; targeted compiler build passed; 3,955 C# parity cases, 14 shared
contracts against emitted Raven and 115 adjacent metadata/init/readonly cases pass.
Exact C# whitespace formatting, Raven layout review and diff checks pass. Evidence:
artifacts/compiler-port/pe-method-kind and /tmp/raven-pe-method-kind-*.
No RavenDoc generation; modern .NET metadata validation, no native neoCLR execution.
Full snapshot aad66a280 remains live on its earlier immutable source. Next: port
PEMethodSymbol through method registration, generic parameter and reflection lookup
contracts, retaining lazy parameter metadata and unreadable-signature behavior.

## Imported parameters and compatible reference equality

Port PEParameterSymbol through ReflectionParameterTypeProvider. Keep lazy type and
binding-pattern lookup, ref/scoped/params flags, reflection identity, attributes,
explicit defaults, optional type defaults and Option.None handling. Shared
RefKindFacts supplies the previously unported by-reference convenience behavior;
the public C# extension continues to delegate to that rule. Register generated
parameter visitor dispatch. Use explicit unsigned casts and DateTime construction
where Raven's literal/default syntax differs from C#; preserve boxed runtime types.

The provider constructs reserved RuntimeServices structural callback signatures
without changing their target capability gate, owner/name checks, parameter
ref-kinds or Action no-result return. Six shared cases exercise enabled/disabled
projection and ordinary-owner exclusion against both implementations. Ordinary
Func/Action delegates remain nominal and .NET remains the default.

The port exposed object? != DBNull.Value being rejected by binary lookup. Both
operator implementations now admit standard reference conversions in either
direction after overload lookup. Four runtime and two shared cases fail before the
fix; two negative controls pass. A six-case type matrix covers classes/interfaces,
including unrelated sealed types that must remain invalid. Specs, metadata docs,
stabilization notes and native bridge notes record this shared semantic correction.

Validation: 227 parameter/metadata baseline cases and 30 operator baseline cases;
required generator/build script and targeted core rebuild passed; 129 focused
cases plus six type-matrix cases; 3,941 C# parity cases; 73 shared contracts against
emitted Raven (parameter/ref-kind and binary representation); 372 adjacent cases.
Raven harness aliases are scoped inside the test namespace so binary lookup calls
the newly emitted implementation, not the seed. Exact C# whitespace formatting,
Raven layout review and diff checks passed. Evidence: artifacts/compiler-port/
pe-parameter, /tmp/raven-pe-parameter-* and /tmp/raven-reference-equality-*.
No RavenDoc site generation. This validates modern .NET and target policy in the
CLI host, not native neoCLR execution. Full snapshot aad66a280 remains live on its
earlier immutable source. Next: PE method import and its declaration dependencies.

## Imported property symbols and inherited sequence members

Port PEPropertySymbol behind ReflectionPropertyTypeProvider, including accessor
references, indexer parameters, attributes, required flags, original identity,
explicit-interface matching and extension-marker lookup. Raven uses typed captures
and an if-let sequence/property pattern for the marker argument. Keep shared
property/member contracts and the new sequence-member lookup helper in both C#
and Raven, with generated property visitor dispatch registered in the project.

The translation exposed a real sequence-pattern gap: IList<T>'s inherited Count
was invisible when recognition inspected only one interface declaration. Eight
reduced runtime cases failed before the correction. SequenceCollectionMembers now
includes inherited interface properties in both binding paths and CLI emission,
while preserving concrete-class lookup. The binder/emitter owners themselves are
not yet ported. Native target code has no separate copy of this lookup; shared
binding receives the correction, while native collection execution remains
unverified. Specs, stabilization notes and CLI-bridge docs record the distinction.

Validation: 104 metadata baseline cases and ten existing collection-pattern cases;
required generator/build script and targeted compiler rebuild passed; 21 focused
sequence/helper cases; 3,899 C# parity cases; 18 shared contracts against emitted
Raven; 315 adjacent metadata, explicit-interface, extension-property and pattern
cases. Positive extension-marker metadata exercises the exact source pattern that
exposed the gap. C# exact-file formatting, Raven layout review and diff checks
passed. Evidence: artifacts/compiler-port/pe-property and /tmp/raven-pe-property-*
plus /tmp/raven-interface-sequence-*. No RavenDoc generation. Validation is modern
.NET, not native neoCLR execution. Full snapshot aad66a280 remains live on its
earlier immutable source. Next: imported parameters and contextual function-type
projection, followed by the dependent PE method/type importers.

## Imported event symbols

Port PEEventSymbol behind ReflectionEventTypeProvider, leaving CLR lookup in the
ReflectionTypeLoader adapter. Preserve identity, nullable accessor references,
name/type/accessibility caches and explicit-interface discovery. Both sources
split assignment and return for Raven's documented unit-valued assignments.
Raven uses required typed captures for declaring type/accessor guards and optional
captures for resolved event symbols. Register the generated event visitor partial.
Shared tests cover resolved/error type caching, ordinary instance/static flags,
constructed generic explicit-interface identity, cached unresolved interfaces,
accessor mutation and both visitor forms. No new language semantics or neoCLR
policy change is introduced; .NET remains the default.

Validation: 90 focused baseline cases; required generator/build script passed;
3,881 C# parity cases; nine shared C#
contracts against the emitted Raven implementation; and 162 adjacent metadata,
explicit-interface and event cases passed. C# exact-file whitespace formatting,
Raven declaration layout review and diff checks passed. Evidence is under
artifacts/compiler-port/pe-event and /tmp/raven-pe-event-*.log. No RavenDoc
site generation. These are modern .NET host results, not native neoCLR execution.
The earlier immutable full-port snapshot aad66a280 is still live; these component
results do not establish full self-hosting. Next: imported property symbols,
including their attribute-resolution dependency.

## Imported field symbols

Port PEFieldSymbol through ReflectionFieldTypeProvider, retaining the concrete
ReflectionTypeLoader adapter in C#. Both sources preserve lazy resolved/error type
caching, retry unsuccessful runtime-field resolution, cache successful resolution,
and expose the same metadata flags, constants and documentation IDs. Keep the
symbol as an open identity-bearing class and register its generated visitor
partial in the Raven project. Split assignment and return in both sources because
Raven deliberately gives assignments unit type; this is an existing documented
language difference, not a new compiler gap. The function-type preference is
already recorded in the bootstrap procedure; this boundary introduces no callable
parameters requiring adaptation.

Validation: 61 baseline cases; required generator/build script passed; 3,872 C#
parity cases, eight shared C# contracts against emitted Raven, and 69 focused
metadata cases passed. Exact C# whitespace formatting, Raven layout review and
diff checks passed. Evidence: artifacts/compiler-port/pe-field and
/tmp/raven-pe-field-*.log. No RavenDoc generation. Modern .NET host validation;
no native neoCLR execution. Full snapshot aad66a280 remains live on its earlier
immutable source; this slice is not a full self-hosting claim. Next: dependent PE
member symbols and their contextual reflection-resolution boundaries.

## PE symbol base and documentation adapter

Port PESymbol and ExternalDocumentationProvider.PE to Raven. ReflectionAssemblySymbol
and ReflectionModuleSymbol remove concrete host dependencies from the base. Move
documentation IDs to their owning PE symbols and retain the union-case lazy
physical fallback. The base keeps completion state, accessibility mapping and its
cached first documentation result, including null. Raven uses an optional function
type for the callback; C# retains the equivalent Func contract. These are internal
CLR host boundaries, with no change to shared language semantics or .NET defaults.

Validation: 60 metadata/accessibility baseline cases and 29 documentation baseline
cases; compiler builds; 3,864 C# parity cases; nine shared contracts against the
emitted Raven base/adapter; 341 adjacent metadata/documentation cases. Concrete
member-ID coverage and existing union-case metadata fallback tests pass. C# exact-
file whitespace formatting, Raven layout review and diff checks pass. Evidence:
artifacts/compiler-port/pe-base. Modern .NET host validation; no native neoCLR run.

The initial documentation baseline inadvertently included two documentation-e2e
cases that invoked RavenDoc with temporary output and cleaned it up. Subsequent
runs exclude that profile, and the bootstrap procedure now makes that exclusion
explicit for ad hoc filters. No repository site was regenerated. Full snapshot
aad66a280 remains live on its immutable earlier source. Next: port dependent PE
member symbols through similarly explicit contextual type-resolution contracts.

## Source type-parameter visitor parity

Confirm and fix the visitor discrepancy noted during the imported parameter port.
Both SourceTypeParameterSymbol implementations now dispatch both Accept overloads
to VisitTypeParameter. Default-only visitors still receive the original symbol
through the base callback, while specialized visitors work for method and type
owners. The change is shared semantic API behavior, independent of target encoding.

Validation: 173-case baseline; two specialized-dispatch regressions fail before
the fix while two fallback cases pass. Afterward all 3,855 C# parity cases, four
shared cases against emitted Raven and 270 adjacent type-parameter/visitor/display
cases pass. Compiler builds, exact-file whitespace formatting and diff checks pass.
Evidence: artifacts/compiler-port/source-typeparam-visitor. Modern .NET only;
no native neoCLR execution or RavenDoc generation. Integration aad66a280 is still
live on its earlier immutable source and predates this correction.

Next: separate PESymbol's assembly/module and documentation dependencies from
concrete PE implementations, retaining metadata-host ownership and lazy document
fallback, then port the base and dependent reflection symbols. The existing PE
assembly/module/named-type classes form a dependency cycle; preserve behavior
through explicit internal contracts rather than port-only placeholder types.

## Imported generic-parameter symbols

Port PETypeParameterSymbol to Raven with its generated visitor partial. Replace
dependence on concrete ReflectionTypeLoader and PEMethodSymbol with internal
ReflectionGenericParameterTypeProvider and ReflectionMethodSymbol contracts,
implemented by the existing C# adapters and declared in both source trees. Retain
method-context-aware constraint resolution, attributes, variance, flags, identity,
lazy caches and interface enumeration. Remove unused concrete PE assembly/module
accessors and stale commented code; annotate intentionally absent containing
assembly/module results. Keep the symbol as an identity-bearing class.

Validation: 185-case baseline; required generator/compiler build succeeds with
RavenDoc generation disabled; 3,851 C# parity cases and nine shared contracts
against the emitted Raven symbol pass. Generated visitor dispatch is exercised
for both visitor forms. All 204 adjacent PE/type-parameter/attribute cases pass.
The strict interface fixture explicitly supplies generic shape for equality/hash
lookup. Formatting and diff checks pass. Evidence: artifacts/compiler-port/pe-typeparam.
Modern .NET execution only; no native neoCLR execution or full bootstrap claim.

Integration aad66a280 remains live on its earlier immutable source. Next: reduce
and test the existing SourceTypeParameterSymbol visitor discrepancy: both C# and
Raven currently call DefaultVisit, while imported parameters call VisitTypeParameter.
Then continue the remaining PE symbol dependencies.

## PE assembly-state cache and extension indexes

Port the complete PEMetadataAssemblyState to Raven, retaining its weak cache
ownership, concurrent lazy indexes, partial type-load recovery, metadata scans,
reflection fallback and disposal. All 37 outer methods and the nested cache
implementation are translated; private members remain private. Use typed nullable
captures and shared local helpers in both sources. This identity-bearing host
component remains a class, with immutable type indexing delegated to PETypeIndex.

Shared tests exposed nested conversion containers missing from the file-backed
path. Both implementations now reconstruct the declaring-type chain; the original
file-backed case fails in both, while reflection fallback succeeds. The port also
drove the separately committed nameof-pattern and nested-closure corrections.

Validation: 108-case baseline; compiler builds; all 3,842 C# parity cases; 17
shared index/state contracts against emitted Raven, including 10 new state cases;
118 adjacent metadata/extension cases. C# whitespace formatting, Raven layout
review and diff checks pass. Evidence: artifacts/compiler-port/pe-state. Modern
.NET only, with no native neoCLR execution or RavenDoc generation. Full immutable
integration aad66a280 is still running and predates this slice. Next: continue the
remaining PE symbol dependencies and inspect that integration result when terminal.

## Nested closure receiver stabilization

PEMetadataAssemblyState's nested Lazy callbacks exposed two CLI capture defects.
A child activation copied the incoming closure carrier instead of its captured
source instance; an escaped `@self` parameter was mistaken for that instance.
Initialize existing captures from the incoming frame chain and treat declared
parameters as parameters. The emitter is still C#-owned; no port-only workaround
was added, and the shared CLI backend retains the same lexical semantics for
neoCLR bridge consumers.

Validation: 25-case baseline; all four added runtime regressions fail before the
fix; 29 focused and 463 broader lambda/closure/local-function cases pass afterward.
The emitted Raven PE component also passes all 17 contracts after this correction,
and the working port's C# parity set passes 3,842 cases. Modern .NET execution only;
no native neoCLR or RavenDoc run. Compiler builds, exact-file whitespace formatting
and diff checks pass. Full snapshot aad66a280 is still running and predates this fix.

## Nameof constant-pattern stabilization

The PEMetadataAssemblyState translation exposed a parser gap for
`typeName is nameof(ExtensionAttribute) or "ExtensionMarkerNameAttribute"`.
Both maintained parsers now accept nameof as a constant-pattern expression;
ordinary nameof binding and string comparison remain authoritative. Update the
pattern reference and grammar; existing TextMate nameof highlighting applies.

Validation: 63-case baseline; four added parser cases fail before the fix;
compiler builds, 77 focused parser/semantic/runtime cases, 1,030 adjacent parser
cases and 3,831 C# parity cases pass. All 49 shared pattern-parser contracts pass
against the emitted Raven PatternSyntaxParser, including the new cases. Evidence:
artifacts/compiler-port/nameof-pattern. This is modern .NET validation, not native
neoCLR execution. Exact-file whitespace formatting and diff checks pass.

PEMetadataAssemblyState remains the next port slice. Its 108-case baseline passed;
a direct translation and shared metadata/reflection tests are in progress. The
full integration snapshot aad66a280 is still running on its immutable earlier
source; it contains the override fix but predates this parser correction.

## Intermediate source-base override stabilization

Reduce the full Raven build's IsStatic override failure to a multi-file hierarchy.
Source member lookup now resolves an intermediate base header before traversing
its base chain, without eagerly completing member bodies. This prevents provisional
Object bases from invalidating inherited virtual getters. SemanticModel remains
C#-owned until its later port; no translated workaround or target policy was added.

Validation: 51-case baseline; three of twelve new query-order cases fail before
the fix; compiler builds and all 77 focused cases pass afterward. Broader validation
passes 277 inheritance, override, semantic-cache and incremental cases, 11 separate
.NET runtime cases (including root/interface dispatch), and all 3,827 C# parity
cases. Exact-file whitespace formatting and diff checks pass. The next full Raven
integration must run from a fresh immutable snapshot containing this fix; these
results do not establish full Raven parity or native neoCLR execution.

## Immutable PE type and namespace index

Extract PETypeIndex from PEMetadataAssemblyState and port it directly to Raven.
The assembly host retains loading/recovery, weak-cache lifetime and lazy extension
indexes. Both immutable index implementations preserve generic simple/metadata
names, own arity, nested-type participation, namespace parents/direct children,
ordinal comparisons, declaration ordering and reflection identity. Cache stripped
names once per input and use a local namespace traversal cursor in both sources.
Keep the index as an ordinary class rather than adding collection-backed record
equality. No compiler behavior change is intended.

Validation: 81-case baseline; compiler builds; 3,827 C# parity cases; six shared
reflection cases against emitted Raven; 88 adjacent cases, including host delegation
and weak-cache identity. The fixtures explicitly compare ImmutableArray contents;
Raven tuple iteration uses `for let`. Formatting/diff checks pass. Evidence:
artifacts/compiler-port/pe-type-index. Modern .NET only; no native neoCLR execution
or RavenDoc generation.

Integration snapshot a47e746a5 finished with exit 1 after 1h09m35s. Its C# baseline
passed, but the full Raven build reports RAV0307 at
Symbols/Synthesized/SynthesizedMainMethodSymbol.rvn:19 for overriding IsStatic.
That snapshot predates this index and recent parser fixes. No full Raven parity
run occurred. Next: reduce and fix the source override failure before starting a
new immutable integration snapshot; do not restart the failed revision unchanged.

## Function-type parameter-name recovery

Resolve the source-retention gap discovered by the reflection-helper port. The
specification already rejects names in function parameter positions. C# and Raven
now preserve invalid name-colon syntax/comments as skipped trivia, report RAV3600
at the original span, and retain names within tuple-valued parameters. Make the
width calculation explicitly tolerate nullable syntax-list slots in both sources.
The function-type syntax API and target semantics are unchanged.

Validation: 99-case baseline; four before-fix failures; both core builds; 3,821 C#
parity cases; 27 shared parser cases against emitted Raven; 722 adjacent cases.
Formatting and diff checks pass. Evidence: artifacts/compiler-port/function-type-names.
The spec, grammar note and stabilization record describe the enforced existing rule.
No native neoCLR execution or RavenDoc generation. Next: return to PE metadata
host dependencies; full integration snapshot a47e746a5 predates these fixes.

## Extension-property reflection grouping

Port ExtensionPropertyReflection and its nested reference-type record directly to
Raven. Preserve public API and grouping by name/prefix, generic arity, receiver and
index signatures and value type. Both sources avoid duplicate GetParameters calls.
Rename the C# Helpers.cs file to identify the component. The port required the
separately committed generic-lookahead parser fix; it uses the original long tuple
key without a syntax workaround.

Validation: 146-case extension baseline; compiler builds; 3,816 C# parity cases;
13 shared reflection/record cases against emitted Raven; 685 combined syntax and
extension-property cases. Coverage includes pairing, mismatched receivers/indexes/
value types/prefixes, arrays/byrefs, generic arity and owner, ordinal matching,
filtering and record equality/copying. Formatting and diff checks pass. Evidence:
artifacts/compiler-port/pe-extprops. Modern .NET only; no native neoCLR execution or
RavenDoc generation. Full integration a47e746a5 remains live and predates this slice.
Next: resolve the recorded function-type parameter source-retention issue, then
continue PE metadata host dependencies.

## Long generic-name parser stabilization

The extension-property reflection port exposed the name parser's 20-token
lookahead cutoff. Remove it in C# and Raven and retain the existing lexical stop
conditions. Add shared source/shape and recovery tests for long tuple/function
arguments and nested generics. Both core builds pass; 22 contracts execute against
the emitted Raven name parser, following a 633-case syntax baseline. Evidence:
artifacts/compiler-port/generic-lookahead. The parser is target-independent; native
execution is not claimed. A separate source-retention issue for names in function
parameter types is recorded in the stabilization log for the next parser slice.

## PE parameter-conversion shortcuts

Extract PEParameterConversions from the PE method adapter and translate the name
mapping and conversion table to Raven. Reflection parameter lookup stays in
PEMethodSymbol. Preserve positive identity/numeric/object scores; fix unmatched
pairs being treated as definitive rejection. They now return unavailable so the
semantic model can use full symbol conversion, including covariance, interface
relationships and compilation-specific character policy.

Validation: 33-case baseline; three regressions fail before the fix; compiler
builds; 3,797 C# parity cases; 42 shared cases against emitted Raven; 133 adjacent
conversion and semantic-model caching cases. One strict mock initially omitted its
IsNullable contract; completing the fixture made both implementations pass.
Formatting/diff checks pass. Evidence: artifacts/compiler-port/pe-conversions.
Modern .NET only, no native neoCLR execution or RavenDoc generation. Snapshot
a47e746a5 is still building and predates this slice. Next: continue the PE symbol
host dependencies and connect these helpers when porting the method symbol.

## PE overload-priority reading

Extract the reflection reader from PEMethodSymbol into PEOverloadPriority and port
it directly to Raven. Keep the method symbol as the IMethodOverloadPriority adapter.
Both implementations select virtual base definitions, preserve declared zero and
negative priorities, and return false/zero for missing or unavailable metadata.
The Raven translation uses typed captures and an explicit mutable definition local;
the C# implementation retains corresponding control flow and the same local.

Validation: 31-case baseline; compiler builds; 3,755 C# parity cases; nine shared
reflection cases against emitted Raven; 40 adjacent cases. Coverage includes
ordinary methods, virtual overrides, new slots, constructors, signed/zero values,
and MetadataLoadContext's successful new-slot and unsupported override paths.
Formatting and diff checks pass. Evidence: artifacts/compiler-port/pe-priority.
Modern .NET only; no native neoCLR execution or RavenDoc generation. The full
integration snapshot a47e746a5 remains live and predates this slice. Next: continue
PE method/type dependencies before connecting the full metadata symbol graph.

## PE accessibility mapping

Extract PESymbol's CLR visibility mapping into PEAccessibility and port it using
matching C# switch/Raven match expressions. Retain method, field, constructor and
type mappings. Correct property/event aggregate visibility in both implementations:
combine the accessors, preserving each accessor's restrictions. The nullable input
explicitly represents missing accessors. This is a CLR import boundary, not native
neoCLR descriptor policy.

Validation: 68-case baseline; six failures reproduce the previous accessor-selection
bug; compiler builds; 3,746 C# parity cases; 16 shared reflection cases against
emitted Raven; 86 adjacent/import cases. Tests cover all six CLR visibilities,
getter/setter asymmetry, add/remove combinations, one-accessor properties, nested
and top-level types, missing members and real compiler assignment through a public
setter with a private getter. Formatting/diff checks pass. Evidence:
`artifacts/compiler-port/pe-access/logs`. Modern .NET only; no native execution or
RavenDoc generation. Integration a47e746a5 remains live on its earlier snapshot.
Next: the remaining PE symbol foundations and explicit host-service dependencies.

## PE explicit-interface name formatting

Port PEExplicitInterfaceNames directly, retaining CLR names, actual constructed
arguments per nested generic segment, open generic parameter names, recursive
array ranks and nested-type separators. C# production code is unchanged. The
Raven loop preserves argument consumption and the invariant-culture span parse.

Validation: 53-case baseline; successful Raven component emit; 3,730 C# parity
cases; eight shared reflection cases against emitted Raven; 61 adjacent explicit-
interface and metadata-import cases. Coverage includes a non-generic nested leaf
inside a generic outer type, open nested generics, constructed dictionary arguments
and recursive arrays. Tests are Target=DotNet because they exercise System.Type
and CLI name spelling. Formatting and diff checks pass. Evidence:
`artifacts/compiler-port/pe-interface-names/logs`. Modern .NET only; no native neoCLR
execution or RavenDoc generation. Integration a47e746a5 remains live on its earlier
snapshot. Next: PE accessibility mapping, followed by the remaining PE symbol host
boundaries.

## Lazy documentation entry cache

Extract DocumentationEmissionEntryCache from the compilation adapter and port it
with matching primary constructors. Raven uses a function-type collection factory;
C# retains the equivalent Func contract. Keep the cache as a class with identity
semantics because it owns two independent lazy initialization states. Preserve
ExecutionAndPublication, immutable materialization, deferred enumeration, cached
exceptions and mode independence. Compilation retains only weak association,
source-root access and semantic macro lookup.

This port exposed two shared defects: incorrect initializer-lambda lexical
ownership (3052e5b47) and duplicate initializer lambda identities (419c1b831).
Fix the binder and both source-symbol implementations rather than rewriting the
cache to avoid lambdas or primary constructors. Both findings and their failed-
before regressions are recorded in the stabilization log.

Validation: 48-case baseline; compiler builds; 3,722 C# parity cases; all six cache
contracts pass against emitted Raven after both fixes; 54 adjacent documentation
cases pass with the corrected compiler. Tests cover independent modes, immutable
snapshots, factory/enumeration failures, concurrent readers and separate instances.
The identity fix also passes 12 emitted-Raven symbol cases and 112 focused compiler
cases. Formatting and diff checks pass. Evidence:
`artifacts/compiler-port/doc-entry-cache/logs` and
`artifacts/compiler-port/initializer-names/logs`. Modern .NET only; no native neoCLR
execution or RavenDoc generation. Integration a47e746a5 remains live on its earlier
snapshot. Next: PE explicit-interface name formatting and remaining PE foundations.

## Documentation symbol entry collection

Port the collector behind explicit source-namespace and additional-symbol inputs.
The C# host adapter lazily supplies semantic macro symbols after source traversal;
per-compilation caches remain host-owned. Preserve recursive namespace/nested-type
order, accessor and implicit-symbol filtering, XML-looking Markdown inclusion,
ordinal ID deduplication and source-before-macro precedence. Each enumeration owns
its duplicate set. Annotate failed TryCreateEntry outputs as nullable in C# and
Raven; Raven captures the successful entry explicitly. Its exhaustive match adds
an empty fallback for the C# switch's ignored member kinds.

Validation: 52-case baseline; compiler build; 3,714 C# parity cases; seven collection
contracts against emitted Raven; 59 adjacent identity/sidecar cases. A combined
Raven assembly containing collection, output, ID builders and documentation models
passes all 15 collection/writer contracts. Coverage includes lazy source/additional
ordering, repeated enumeration, implicit containers with documented children,
filtered duplicates, case-sensitive IDs, macros and unsupported symbols. Formatting
and diff checks pass. Evidence: `artifacts/compiler-port/doc-collect/logs`.
Modern .NET only; no native neoCLR execution or RavenDoc generation. Integration
a47e746a5 remains live on its earlier snapshot. Next: port the lazy entry cache
behind a function-type factory, retaining compilation/semantic lookup adapters.

## External documentation output core

Port ExternalDocumentationEmitter's complete file-writing and rendering core:
Markdown directory replacement, hashed member files, manifest serialization, XML
member ordering, fragment normalization, escaping and Markdown section conversion.
The matching C# partial accepts assembly name and pre-collected entries. Move
Compilation-owned collection, filtering, identity and lazy caching into a C#
partial; its Raven port remains outstanding with the host dependencies.

Replace the anonymous manifest with matching named record models and retain the
camel-case JSON schema. Derive its one-locale array from the default locale so
record value equality has no array-storage dependency. Retain the entry record's
value semantics. Raven explicitly unwraps Path.ChangeExtension's nullable metadata
return after validating the non-null input; no metadata conditional-null flow is
assumed. Porting also exposed optional-before-params validation, fixed separately
in 3b2e24227 with runtime and metadata regressions.

Validation: 33-case baseline; compiler builds; 3,707 C# parity cases; eight shared
file-output/value contracts against emitted Raven; 41 adjacent documentation cases,
including compilation adapters and metadata sidecar consumption. Formatting and
diff checks pass. Evidence: `artifacts/compiler-port/doc-emitter/logs`. Modern .NET
only; no native neoCLR execution or RavenDoc generation. Integration a47e746a5 is
still compiling its earlier snapshot. Next: compilation-independent symbol entry
collection, leaving only explicit compilation/semantic-model adapters outstanding.

## Documentation-comment validation core

Port DocumentationCommentValidator's syntax traversal, attachment tracking, XML
validation, Markdown fence checks and diagnostic reporting. Introduce an explicit
ParseOptions entry point in both versions; the existing C# SemanticModel overload
is a thin partial adapter that supplies the same tree options and fallback. The
Raven SemanticModel adapter remains outstanding with the semantic-model port.
Both cores explicitly capture the nullable attached comment before validation.
Existing diagnostic IDs, source locations, tree-format precedence and disabled-mode
behavior remain unchanged; this slice changes no language syntax or policy.

Validation: 20-case baseline; compiler build; 3,699 C# parity cases; 11 shared
contracts against emitted Raven; 34 adjacent cases including three checks through
the real C# semantic-model adapter. Tests cover valid/invalid XML and Markdown,
first-trivia locations, orphan reporting, ordinary comments and disabled mode.
Formatting and diff checks pass. Evidence: `artifacts/compiler-port/doc-validator/logs`.
Modern .NET only; no native neoCLR execution or RavenDoc generation. Integration
snapshot a47e746a5 is still running and predates this slice. Next: the external
documentation emitter's output core and compilation-owned entry collection.

## Duplicate macro owner integration repair

Integration snapshot 5403077b7 failed because two Raven source files declared
SynthesizedMacroDefinitionTypeSymbol. Keep the implementation under
Symbols/Synthesized, matching the C# path, and preserve the original documentation
comment and formatting. Remove the redundant Symbols-root declaration. The two
implementations had identical constructor and implicit-declaration behavior;
no C# or language behavior changes are needed.

Validation: the failed full build establishes the integration defect; 11 focused
C# macro contracts pass before the repair. Re-emission of the surviving Raven
macro-symbol component succeeds and all four shared symbol contracts pass.
Evidence: `artifacts/compiler-port/macro-symbols/logs/raven-macro-dedup-*.log`.
The next full build must validate the consolidated source set; component tests
alone do not establish full integration. No RavenDoc generation or native execution.

## Compiler-symbol documentation identities

Port the remaining DocumentationCommentIdBuilder symbol partial, completing the
builder alongside its reflection and path partials. Preserve source/constructed
extension owners, generic ordinals, fixed/multidimensional array signatures,
nullable-reference erasure, member categories and recovery behavior. Both sources
use explicit nullable owner captures and matching switch/match extension dispatch.
.NET namespace members retain their carrier; neoCLR members use native namespace
identity through the existing UsesNativeMemberIdentity policy.

Validation: 45-case baseline; compiler build; 3,688 C# parity cases; 20 contracts
against the combined emitted Raven builder (11 symbol/ownership and nine reflection);
65 adjacent cases. Target-specific ownership tests execute on the .NET host, not
native neoCLR. Formatting and diff checks pass. Evidence:
`artifacts/compiler-port/doc-symbol/logs`. No RavenDoc generation.
The earlier integration snapshot 5403077b7 finished with a duplicate
SynthesizedMacroDefinitionTypeSymbol declaration. Full integration remains blocked
by that duplicate; these component results do not claim a successful full build.
Next: remove the duplicate in a separate integration repair, then continue with
compilation-dependent documentation services.

## Reflection documentation identities

Split the reflection overloads and helpers of DocumentationCommentIdBuilder into
DocumentationCommentIdBuilder.Reflection.cs and port them to the matching Raven
partial. Keep compiler-symbol identity and source/native ownership policies in
the remaining C# partial for the next slice. Both versions explicitly capture
nullable declaring types; Raven uses if let for MethodInfo and nested ownership.
Preserve CLI declaration arity, method/type parameter ordinals, constructor names,
indexers, field/event categories, by-ref/pointer/array signatures, constructed
generic braces, conversion return suffixes and explicit-interface separators.

Validation: 38-case baseline; compiler build; 3,677 C# parity cases; nine shared
reflection contracts against emitted Raven; 47 adjacent identity/metadata cases.
The contracts are Target=DotNet because they exercise CLR reflection and CLI IDs.
Pointer signatures are inspected on an abstract dynamic metadata type without
emitting a method body. Evidence: `artifacts/compiler-port/doc-reflection/logs`.
Modern .NET only; no native execution, model generation or RavenDoc generation.
Integration 5403077b7 remains live on its earlier immutable snapshot. Next: the
compiler-symbol overloads, including source extension and native namespace identity.

## Format-neutral documentation model and loader

Port RavenDocumentation and RavenDocumentationLoader, the section/association
record classes and their role enums. Move the existing Markdown/XML normalization
test from the semantic test class into a shared C# contract suite instead of
copying it. Preserve role mapping, first-section lookup, association source order,
source format/text and inheritance references. AddSection uses explicit nullable
captures in both sources.

RavenDocumentation is an immutable data object. Give both implementations explicit
IEquatable, object equality, hash and ==/!= behavior over provenance and ordered
section/association values. Keep it a sealed class with its internal constructor:
default record equality would compare immutable-array storage identity, and the
construction API should remain unchanged. Two regressions failed against the old
reference equality. Section/association records retain their existing semantics.

Validation: 27-case baseline; compiler build; 3,668 C# parity cases; nine shared
model/loader cases against emitted Raven; 60 adjacent documentation cases. Tests
cover independent allocations, every equality component, ordering, null/object
comparisons, hash consistency, lookup behavior and public constructor absence.
Evidence: `artifacts/compiler-port/doc-model/logs`. Modern .NET only; no native
execution, generators or RavenDoc generation. Integration 5403077b7 remains live
on its earlier immutable snapshot. Next: the remaining documentation identity
builder and its symbol/reflection contracts, before metadata-dependent emission.

## Documentation display formatting

Port DocumentationDisplayFormatter over the already ported structure extractors.
Share the existing C# display tests and extend them for empty input, malformed or
unrecognized XML fallback, paragraph boundaries, inline references, named-section
filtering and independently encoded documentation targets/labels. Preserve the
existing XML and Markdown output paths, xref link option and section ordering.

Use explicit nullable captures and XName.Get in both source versions. Raven uses
if let for captured XML nodes and nullable strings, and match expressions where
C# uses switches. The existing imported XAttribute casts now work through the
previously stabilized shared conversion classifier. The language server's thin
formatter continues to delegate to this compiler API; no protocol, target policy,
syntax or highlighting change is introduced by this slice.

Validation: 14-case baseline; compiler build; 3,659 C# parity cases; 12 shared
display cases against emitted Raven; 52 adjacent documentation cases. Evidence:
`artifacts/compiler-port/doc-display/logs`. Modern .NET only; no native execution,
generator changes or RavenDoc generation. Integration 5403077b7 remains live on its
earlier immutable snapshot. Next: RavenDocumentation's format-neutral model and
loader, including an explicit review of value equality for the immutable model.

## Markdown documentation classification

Port DocumentationMarkdownClassifier, DocumentationMarkdownKind and the readonly
DocumentationMarkdownClassification record struct. Reuse and extend the existing
C# classifier tests against both implementations. Preserve absolute source offsets,
ordered non-overlapping spans, fence state, tag/heading classification and value
semantics. Use a local whitespace cursor in both sources because Raven parameters
are immutable; keep the remaining scan close to C#.

Two regressions exposed links classified inside complete inline code spans. Both
implementations now skip those spans while searching for link openings. Backticks
inside a link label still belong to the link; unmatched ticks do not suppress later
links. The language server consumes this compiler API directly, with unchanged
semantic-token kinds. No grammar or source-language syntax change is involved.

Validation: six-case baseline; two failed-before code/link regressions; compiler
build; 3,647 C# parity cases; ten shared classifier cases against emitted Raven;
24 adjacent documentation/trivia cases. Evidence is retained under
`artifacts/compiler-port/doc-classifier/logs`. Modern .NET only; no native
execution or RavenDoc generation. Integration 5403077b7 remains live on its earlier
immutable snapshot. Next: DocumentationDisplayFormatter and its existing tests.

## Documentation structures and text extraction

Port DocumentationEntry, MarkdownDocumentationEntry, DocumentationStructure and
MarkdownDocumentationStructure as record classes, preserving C# value semantics
and nullable members. Port DocumentationStructureExtractor,
MarkdownDocumentationStructureExtractor, XmlDocumentationTextExtractor and
MarkdownDocumentationTextConverter alongside them. Keep paragraph/heading/tag
precedence, XML rendering, reference normalization, malformed-XML fallback and
regex replacement-group behavior aligned. Raven matches mirror C# switches;
explicit captures and XName.Get are used at nullable .NET boundaries in both.
Escape literal `${...}` replacement strings in Raven rather than interpolating them.

The port exposed a real conversion-discovery defect: `(string?)attribute` with
XAttribute? failed. Commit 9098f9db2 fixes shared classification and adds imported
and source-defined null-input runtime regressions; the port keeps the cast.
No separate Raven classifier implementation exists yet. See the stabilization log.

Validation: 36-case documentation baseline; targeted compiler build; 3,637 C#
parity cases; nine shared contracts against emitted Raven; 179 adjacent conversion
and documentation cases. Record equality/hash/deconstruction/with behavior,
nullable/empty structures, Markdown tag precedence, XML sections and inline nodes,
malformed XML and plain-text replacement groups are covered. Evidence is retained
under `artifacts/compiler-port/doc-structure/logs`. Modern .NET only; no native
execution, generator changes or RavenDoc generation. Integration 5403077b7 is still
running its earlier immutable snapshot. Next: documentation display formatting
and Markdown classification, then remaining metadata-dependent documentation.

## External documentation provider and cache

Port ExternalDocumentationProvider's file cache and fingerprint records to Raven.
Split the C# PE adapter into ExternalDocumentationProvider.PE.cs: metadata symbol
identity and assembly location stay there until their dependencies are ported.
The common implementation accepts an assembly path, logical member ID and optional
lazy physical-ID callback. Raven uses a nullable function type and explicit
nullable captures; C# retains Func. Preserve the original fingerprint policy for
assembly/manifest/XML existence, length and write time, including cached misses.
Markdown leaf-only changes are not independently tracked by this existing policy.

Validation: 52-test baseline; compiler build; 3,628 C# parity cases; eight shared
cache contracts against emitted Raven; 60 adjacent documentation/metadata cases.
Contracts cover lazy fallback, missing sidecars, creation/replacement/removal,
same-length timestamp changes, manifest/assembly invalidation, Markdown priority
and stable cached identity during parallel reads. Evidence is retained under
`artifacts/compiler-port/doc-provider/logs`. Modern .NET only; no native execution,
generator changes or RavenDoc generation. Integration 5403077b7 remains running
on its earlier immutable snapshot. Next: documentation structure models and their
extractors, before the remaining metadata-dependent documentation layer.

## Markdown sidecars, front matter and documentation fallback

Port MarkdownDocumentationFile, ExternalDocumentationSet,
MarkdownDocumentationFrontMatter (including its readonly parsed-document record)
and the filename-hash portion of DocumentationCommentIdBuilder. Split the C#
reader/set and hash helper into corresponding files; leave PE identity lookup and
cache invalidation in the remaining provider. Both implementations preserve
Markdown-first/XML fallback, ordinal xref checks, culture/parent/default/invariant
locale ordering, comment caching and manifest stream/JSON disposal.

A regression failed before the fix: Write with no metadata entries produced an
empty front-matter block that Parse retained as body text. Search from the opening
line's newline and handle the empty block explicitly in both sources. Missing
Markdown member lookup now carries nullable output and NotNullWhen(true); Raven
consumers continue to capture values explicitly under its existing null rules.

Validation: 58-test baseline; compiler build; 3,620 C# parity cases; 19 shared
contracts against emitted Raven; 77 adjacent documentation/metadata cases. Tests
include the failed-before round trip, malformed headers/manifests, a fixed SHA-256
vector, locale precedence, cached identity, exclusive manifest reopening after
load, xref rejection and XML fallback. Evidence: `artifacts/compiler-port/markdown-docs`.
Modern .NET only; no native execution, generator changes or RavenDoc generation.
Integration 5403077b7 remains live on its immutable earlier snapshot. Next: the
external-provider cache and its PE identity/assembly-location boundary.

## XML documentation reader and formatter

Split FrameworkXmlDocumentationFile and XmlDocumentationMarkdownFormatter out of
the combined C# external-provider file and port both to Raven. Preserve sidecar
lookup, ordinal member IDs, duplicate/malformed-file rejection, XML payload
whitespace, inline markup, section ordering and fallback formatting. Failed member
lookup now exposes XElement? with NotNullWhen(true), replacing the C# suppression.
The stateful XML reader remains an identity class owning its parsed elements.

Both sources use XName.Get, following the existing serializer/loader port convention:
XName's implicit conversion has a nullable result and Raven intentionally does not
apply NotNullIfNotNull refinement. Use explicit captures for nullable paths, XML
nodes and the dictionary. Raven uses match where C# uses switch; both retain the
same no-op fallback for unrelated XML node kinds. No new language/nullability rule.

Validation: 50-test baseline; compiler builds; 3,601 C# parity cases; 17 shared
contracts against emitted Raven; 67 adjacent documentation/metadata cases.
Evidence: `artifacts/compiler-port/xml-docs`, using the completed 51bc30e4e seed.
No RavenDoc generation; modern .NET execution only. File I/O and System.Xml.Linq
remain host API dependencies for future native bootstrapping. Integration 5403077b7
continues on its earlier immutable snapshot. Next: Markdown sidecar reading,
locale selection and the external documentation set/provider boundaries.

## Submission, macro and structural-function symbol adapters

Port SubmissionResultSymbol, SubmissionVariableSymbol, SynthesizedMacroSymbol,
StructuralFunctionPropertySymbol and the RuntimeTypeOfBinding record. Scripting
locals preserve persistent-state slots, original-variable forwarding and local
visitor identity without namespace registration. The macro adapter preserves
canonical names, aliases, descriptor facts and documentation precedence. Both
source versions use primary constructors for the scripting locals and macro;
these symbols remain identity classes. The binding record retains value equality.

Two new contracts failed because the structural Function getter exposed
MethodKind.Ordinary instead of PropertyGet. Correct that fact in both versions,
preserving the associated property, return type and getter-only shape. Macro
documentation now uses an explicit non-null capture in both sources: Raven's
intentional nullable-flow rule does not infer non-null from IsNullOrWhiteSpace.
Null, empty and whitespace documentation still fall back to implementation docs.

Validation: 85-test baseline; compiler builds; 3,584 C# parity tests; eight shared
contracts against emitted Raven; 93 focused scripting/macro/native-function cases.
Evidence: `artifacts/compiler-port/symbol-adapters`, using the completed
51bc30e4e Raven dependency seed. Modern .NET execution only; native target checks
run on the host. No RavenDoc generation or generator model changes. The immutable
5403077b7 integration is now compiling the full Raven assembly and predates this
slice. Next: external documentation readers and metadata-loading dependencies for
the PE symbol hierarchy.

## Synthesized default constructor, namespace container and delegate

Port SynthesizedDefaultValueTypeConstructorSymbol,
SynthesizedNamespaceMembersClassSymbol and SynthesizedDelegateTypeSymbol using
IntrinsicTypeServices for canonical type lookup. Default value constructors retain
lazy Unit resolution, identity, empty generic/parameter shape and method-visitor
dispatch. Default constructors and namespace containers use primary constructors
in both source versions. Delegate construction preserves MulticastDelegate ancestry,
constructor target/method parameters, Invoke signature and parameter ownership.

Namespace containers no longer store Compilation. Compilation supplies the existing
native-member documentation identity policy as an explicit construction flag; the
documentation ID builder reads that fact rather than reaching through the symbol
into compilation options. .NET carrier identity and neoCLR module member IDs are
unchanged. The redundant GetAttributes forwarding override is removed in both
versions; inherited source attribute behavior remains in place.

Validation: 139 focused baseline tests plus 18 documentation-ID baseline cases;
both compiler builds; 3,576 C# parity tests; seven shared contracts against emitted
Raven; 164 focused default-constructor, delegate, namespace and documentation tests.
Artifacts: `artifacts/compiler-port/synthesized-types`, using the completed
513d0c0ae dependency seed. No generator model change, RavenDoc generation or native
runtime execution. Next: remaining synthesized macro and scripting symbols, then
the metadata-loading dependencies required by the unported PE symbol hierarchy.

## Integrated snapshot 51bc30e4e completed

The immutable snapshot completed its required build, 3,505 C# parity cases, full
Raven compilation (1h51m28s, no errors), and 3,569 Raven parity cases. Logs and the
exact revision are under `artifacts/compiler-port/integration-51bc30e4e`.
This proves the integrated source set at that revision, not the newer constructor
ordering correction or subsequent symbol slices. The next immutable integration
must rebuild those dependencies to pick up the constructor-order fix.

## Synthesized entry-point symbols

Port SynthesizedProgramClassSymbol, SynthesizedMainMethodSymbol,
SynthesizedMainAsyncMethodSymbol and SynthesizedEntryPointBridgeMethodSymbol.
Program stores EntryPointServices rather than Compilation, and the two Main
implementations resolve their signatures and argument arrays through that contract.
Both Program definitions use a primary constructor and retain class identity.
The bridge preserves return type, async implementation and parameter ownership.

A source regression failed because Program reported IsStatic while its base
initialization left IsAbstract false. Initialize the canonical Object base and
static flag explicitly in both sources, preserving internal accessibility and
implicit-symbol identity. Shared tests cover synchronous/async signatures,
argument rank and element identity, optional async links, parameter cloning and
static class shape.

Validation: 48-test entry-point baseline, compiler build, 3,569 C# parity tests,
five shared contracts against newly emitted Raven symbols, and 119 focused
constructor/entry-point tests after the separately committed initialization-order
fix. Evidence: `artifacts/compiler-port/entry-symbols`. The component uses the
completed 513d0c0ae Raven dependency seed; its existing constructor bodies still
predate the initialization-order correction and require full recompilation.
Integration 51bc30e4e subsequently completed successfully, but its immutable
earlier snapshot does not include these changes. Modern .NET execution and target startup selection on
the host only; no native execution or RavenDoc generation. Next: remaining small
synthesized nominal/default-constructor symbols before their larger consumers.

## Entry-point signature analysis

Port EntryPointSignature behind an internal EntryPointServices contract supplying
canonical special types, metadata lookup, array construction and the existing
startup-ownership policy. Compilation retains the policy adapter; .NET continues
to use its async/Result bridge while configured heap-async targets own startup.
Preserve Main eligibility, task/result recognition, namespace fallback, bridge
return adaptation and missing-task fallback. This unlocks the remaining synthesized
program/Main symbols without requiring a concrete Compilation in signature logic.

A source regression proved that Main(args: string[,]) was incorrectly selected.
Require rank one as well as String element identity and an ordinary parameter in
both implementations. Failed Result payload lookups now return explicitly nullable
outputs annotated NotNullWhen(true). Raven deliberately does not refine nullable
values from that metadata (covered by existing nullable metadata tests), so both
sources use null-safe success-type predicates rather than null suppressions.

Validation: 35-test baseline, compiler build, 3,564 C# parity tests, nine shared
contracts against emitted Raven, and 45 entry-point/signature/bridge tests. These
include target-owned startup on the .NET host, not native execution. The component
uses the completed 513d0c0ae seed plus the already ported literal helper, with
artifacts in `artifacts/compiler-port/entry-signature`. No RavenDoc generation.

## Union case lookup and projection

Port UnionSymbolExtensions' case lookup, generic case argument projection and
carrier-constructor selection. Shared logic now consumes the existing
UnionSymbol.DeclaredCaseTypes contract, first on the carrier and then on its
canonical definition, before falling back to variants. Remove the PE-specific
lookup helper and concrete PE checks; metadata ownership remains in the symbol
implementation. Preserve ordinal name matching, case/union normalization,
parameter-name/declaration mapping and constructed carrier method rebinding.

Two shared regressions failed before the fix: a non-PE union's declared case lost
to its variant fallback, and a constructed carrier could not find a case declared
on its non-PE definition. Both source implementations now honor the public union
contract. Failed case/carrier outputs are explicitly nullable with NotNullWhen(true).
Raven uses typed captures, match dispatch and length-based array allocation.

Validation: 189-test union baseline and post-change suite, compiler build,
3,555 C# parity tests, five contracts against emitted Raven, and 31 focused
projection/discovery/imported-empty-case/generic-union tests. The component
includes the already ported literal-unwrapping helper because the completed
513d0c0ae dependency seed predates it. Evidence, including the two pre-fix failures,
is under `artifacts/compiler-port/union-lookup`. Execution is on .NET 11; this
shared lookup change does not claim native neoCLR execution or alter runtime
union representation.

## Source and constructed macro declarations

Port SourceMacroSymbol, SynthesizedMacroDefinitionTypeSymbol and
ConstructedMacroDeclarationSymbol together. The source symbol now accepts the
existing SourceDeclarationServices contract in both languages; it no longer
requires concrete Compilation. Preserve the canonical synthesized nominal owner,
its Expand method, source type/parameter configuration, attached target state,
constructed parameter rebinding and documentation/visitor forwarding. The Raven
project registers SourceMacroSymbol's generated visitor partial.

Both implementations explicitly compute nullable invocation ordinals, incrementing
only for value and syntax inputs. Context, token-body, attached-target and
declaration-input parameters retain declaration ordinals without consuming an
invocation argument. Constructed declarations rebuild bindings against substituted
Expand parameters and map the attached target to the same positional parameter.
Nullable attached state is explicit; Raven uses a typed capture for target lookup.
These are identity-bearing classes, with no changes to macro syntax, invocation
policy or .NET defaults.

Validation includes the 207-test macro baseline and post-change suite, required build with RavenDoc
generation disabled, 3,550 C# parity tests, four shared contracts against emitted
Raven and 37 focused symbol/capability/concurrency tests. Component artifacts are in `artifacts/compiler-port/macro-symbols`, using
the completed 513d0c0ae Raven dependency seed. Validation runs on .NET 11; native
neoCLR macro execution and the unported binding/execution host are not claimed.

## Alias symbol family

Port AliasSymbolImplementation, its six namespace/type/member wrappers and
AliasSymbolFactory. Keep the factory's most-specific-first dispatch (named types
before general types), alias names distinct from target metadata names, underlying
symbol identity/equality and visitor forwarding. Matching C#/Raven primary
constructors remove repetitive wrapper initialization; the Raven factory uses a
match expression corresponding to the C# switch expression. Wrappers remain
ordinary classes, with one Raven file per type.

Four new C# regressions failed before the fixes. Both implementations now forward
logical-module identity, field ref-kind and associated symbols, method associated
symbols, and property original definitions, explicit interface implementations,
index parameters, mutability and extension-property status. These contracts must
not silently revert to default interface values when a symbol is aliased.

Validation: 66-test imports/namespaces baseline and post-change suite, compiler
build, 3,546 C# parity tests, eleven shared contracts against emitted Raven and
58 adjacent alias/equality tests. Execution is on .NET 11; preserving the logical
module marker is a shared API check, not native runtime execution. Component
artifacts and pre-fix failures are in `artifacts/compiler-port/aliases`. The
component uses the completed 513d0c0ae Raven integration dependency seed.

## Native Self method and property adapters

Port NativeSelfMethodSymbol and NativeSelfPropertySymbol using the already ported
RuntimeSelfTypeServices contract. Both C# and Raven adapters now depend on that
contract rather than Compilation; target enablement and recursive substitution
remain owned by RuntimeSelfTypes. Preserve method parameter metadata, indexer
parameter projection through accessors, stable accessor caching, original-symbol
forwarding and visitor dispatch. These adapters remain identity-bearing classes.

Use typed Raven captures for nullable accessors and a non-null local when updating
the cached property type. C# uses matching accessor captures and cache assignment.
ContainingSymbol/ContainingType forwarding accurately retains nullable ownership
in both sources instead of suppressing it. No new language feature or native
runtime representation is introduced, and .NET remains the default target.

Validation: 28-test baseline, targeted compiler build, 3,535 C# parity tests,
four shared C# contracts against the emitted Raven adapters, and 36 adjacent
Self-contract tests. The adapter tests carry Target=NeoCLR because their policy
is target-specific; they execute on .NET 11, not in the native runtime. Component
artifacts under `artifacts/compiler-port/native-self-symbols` use the completed
513d0c0ae Raven integration assembly as their dependency seed. No RavenDoc
generation was run.

## Null and unit symbols

Port NullTypeSymbol and UnitTypeSymbol as identity-bearing classes, preserving
constructor-time namespace registration, visitor fallback, empty member surfaces,
null's Object interfaces and unit's value-type identity. The internal
IntrinsicTypeServices contract supplies assembly ownership, canonical special
types, the selected RuntimeUnitContract and lazy unit-representation lookup.
Compilation implements the contract through a small C# adapter; its existing
target-selected lookup retains responsibility for source/reference ownership.
The Raven contract and symbol logic contain no concrete Compilation dependency.

An explicit unit representation avoids lookup. Without one, each access retries
resolution, including after an earlier null result; a missing declaration shell
must not become a permanently cached absence. Configured units retain their
selected short name and do not register a synthetic namespace member. Default
.NET unit behavior is unchanged.

Validation: 10-test baseline, targeted compiler build, 3,531 C# parity tests,
four shared contracts against emitted Raven, and 44 unit/runtime-contract tests.
The latter include neoCLR source-unit selection on the .NET host, not native
runtime execution. Component evidence is in
`artifacts/compiler-port/intrinsic-symbols`. No RavenDoc generation was run.
The earlier full integration snapshot remains in progress and excludes this slice.

## Error recovery symbols

Port ErrorSymbolImplementation, ErrorTypeSymbolImplementation and the
UnsupportedTupleSignatureType metadata-recovery marker. Both source languages use
primary constructors and retain reference identity, source ownership, empty member
surfaces and total error-type construction. Remove the unused Compilation fields
and constructor parameters; the tuple marker accepts its containing namespace.
Compilation and ReflectionTypeLoader keep responsibility for supplying that owner.
The Raven project includes both generated error-symbol visitor partials, with
shared tests checking dispatch through SymbolVisitor as well as construction.
No new target contract is required for symbols that consume no runtime services.

Raven ordinary classes are sealed by default; do not copy C#'s `sealed` keyword
onto concrete Raven classes, where it would instead declare an abstract closed
hierarchy root. ErrorTypeSymbolImplementation remains open for its marker subtype.
These are identity-bearing symbols, not records.

Validation: targeted baseline (2 tests), required build with RavenDoc generation
disabled, 3,527 C# parity tests,
37 error recovery/imported tuple tests, and three shared C# contracts against the
emitted Raven component. Component artifacts are in
`artifacts/compiler-port/error-symbols`. Validation executes on .NET 11; shared
contracts do not claim native neoCLR execution. The full integration run for
51bc30e4e is still running and does not include this slice.

## Extension-property symbols and nullable comparison stabilization

Port SynthesizedExtensionPropertySymbol and ConstructedExtensionPropertySymbol
with matching identity-bearing classes. Preserve indexer parameter projection,
getter/setter type selection, accessor attachment cache invalidation, metadata
forwarding, documentation callbacks and accessor-less recovery. Raven uses a
nullable function type for the callback and val/internal-set properties.

The construction contract exposed loss of OriginalDefinition/documentation/type
recovery when Construct returned a new synthesized definition. Both sources now
construct the existing wrapper around the definition and rebound accessors.
The IsIndexer translation also exposed nullable relational gaps: mixed operands
were rejected and paired operands returned bool?. Fix the shared C#/Raven operator
lookup and .NET emission. Both operands execute exactly once before null checking;
absence returns false, otherwise existing numeric conversions/comparisons apply.

Validation: the 20-test extension baseline and 19-test operator/nullable baseline
passed. The new construction test and all four runtime comparison cases failed
before their fixes. The required codex-build.sh pass completed with RavenDoc
generation disabled. All 3,524 C# parity tests, eight shared contracts against the
Raven property component, four shared contracts against the Raven operator table,
57 focused/adjacent tests and the 146-test extension feature suite pass. Runtime
comparison coverage includes null/non-null pairs, mixed operands in both directions,
decimal, unsigned values, numeric promotion, NaN and evaluation order. Component
artifacts/logs are in artifacts/compiler-port/extension-properties and
artifacts/compiler-port/nullable-relational.
The .NET emitter is still C#; the operator table and both property classes are
compiled from Raven and exercised with shared C# contracts. The native portable
path and nullable policy were reviewed; no new native nullable storage execution
is claimed. The full 51bc30e4e integration remains a separate running snapshot.

## Standard projection catalog host

Port FrameworkProjectionCatalog's assembly-owned lazy JSON loading, first-match
lookup and service-backed method resolution to Raven. The Raven project embeds
the same standard.json file under the same exact manifest name; it does not keep
a divergent data copy. Keep the C# Compilation/PEMethodSymbol adapter in a separate
partial file until those layers have been ported. Failed lookup explicitly returns
a nullable descriptor with NotNullWhen(true) in both implementations.

Both sources guard a missing stream before entering the disposable scope. This
preserves Raven's deliberate non-null use rule and the existing empty-catalog
fallback. JSON input models now spell their existing zero/null initialization in
both sources, making intentional defaults explicit without changing reader behavior.

Validation: the 44-test projection baseline passed. Both core target-framework
builds pass; all 3,512 C# parity tests and 47 focused projection tests pass. The
Raven component passes 18 lookup/resolution tests when emitted through the API;
the actual MSBuild/rvnc project build then passes 32 shared C# reader, catalog and
resolver tests against its emitted DLL, with zero build warnings/errors. The
project harness selects explicit .NET 11 reference assemblies to avoid mixing
bootstrap and port symbol identities. Evidence is preserved under
artifacts/compiler-port/catalog-host. No RavenDoc generation was run.
The independent 51bc30e4e full Raven integration continues on its immutable snapshot
and does not include this slice. Compilation, PE metadata symbols, binding and
emission remain substantial unported dependencies; this component is not a full
bootstrap claim.

## Project resource packaging prerequisite

Project evaluation now preserves raw EmbeddedResource items and their evaluated
name/access metadata in immutable workspace snapshots. Add ProjectResourceInfo as
matching C#/Raven records with lazy file providers, retaining path/name/visibility
value semantics. The ordinary driver supplies those providers to .NET emission;
the explicit native driver forwards them to its existing unsupported-resource gate.
Resource file edits, naming/access edits and item removal participate in incremental
build inputs. No resource glob or .resx conversion is implied.

Project integration tests exposed two defects while implementing this path:
compilation-option snapshot updates dropped newer ProjectInfo fields (including
the generated-files output path), and resource I/O failures retained the last
emitted method's diagnostic context. Correct both at their owning C# layers;
these workspace/backend layers have not yet been ported. The Raven resource record
and provider retain identical behavior. Driver I/O errors preserve prior outputs
and clean temporary PE/PDB files.

Validation: the 68-test project-system baseline passed. Both core and driver
framework builds pass. All 3,509 C# parity tests, four shared resource contracts
against the emitted Raven component, and 99 focused/adjacent project, snapshot and
resource-emission tests pass. The project tests build .NET 10 and .NET 11 outputs
using the .NET 11 repository host and inspect resource payload/visibility after
content edits, renames and removal; they also check missing-file error handling.
Both project cases passed again after adding imported RootNamespace changes to
the resource naming/incremental-build checks.
The optional native driver builds and the binary/JSON resource rejection probe
passes, including file-backed descriptors whose nonexistent input is never opened.
This is .NET-hosted native capability validation, not native runtime execution.
Component evidence is in artifacts/compiler-port/project-resources. No RavenDoc
was generated.
The catalog host and shared JSON packaging are covered by the subsequent slice
above. Compilation and PE metadata adapters remain explicit bootstrap dependencies.

## Managed resource emission prerequisite

Porting the remaining catalog wrapper exposed missing embedded-resource emission.
Add matching ResourceDescription APIs (Raven uses `() -> Stream`) and immutable
EmitOptions.WithManifestResources configuration. The .NET emitter writes managed
resource payloads/metadata, preserving them through core-reference normalization,
selected-core option resolution and PDB emission. Providers stay lazy, support
non-seekable streams and are opened/disposed per emission. Resource descriptors
retain factory identity rather than implying resource-content equality.

Validation: the 18-case pre-change emission baseline and optional native backend
baseline build passed. Both net10.0/net11.0 core builds, all 3,508 C# parity tests,
three shared contracts against the Raven descriptor, and 37 focused runtime,
metadata, PDB and core-selection tests pass. The optional native adapter build and
`NeoClrMetadataProbe --managed-resources` pass; binary and JSON modes reject the
option before opening providers or changing output. This is .NET-hosted capability
validation, not native resource execution.

The emission backend/EmitOptions have not yet been ported. The resource descriptor
is present in both languages; project/CLI resource wiring is now covered above.
Catalog resource packaging is the next prerequisite. The independent `51bc30e4e` integration
snapshot predates this slice and remains separate from these focused results.

## Full-source integration status (2026-11-14)

The immutable snapshot `513d0c0ae2be53da9d3df9db3ce92141eebf5864` completed its
required build, C# parity (3,164 passed), Raven compiler assembly build (zero
errors) and full Raven parity project (3,228 passed). The Raven build took
2h 9m 55s. Logs and revision are under
`artifacts/compiler-port/integration-513d0c0ae`. RavenDoc generation was disabled.
This supersedes historical per-slice notes below that described this run as live.
It validates the source corpus at that revision, not later component slices or a
completed/self-hosted compiler. The newer port remains subject to full integration.

## Framework projection resolution

Port FrameworkProjectionResolver and FrameworkProjectionServices. Keep metadata
lookup and reflection-backed signature validation in the Compilation adapter;
share receiver/member matching, projection-attribute identity, generic bridge
construction, explicit failure reasons and projected method creation.

Validation: the 32-case catalog baseline, both net10.0/net11.0 core builds,
all 3,505 C# parity tests, 15 shared contracts against emitted Raven and 47
focused/adjacent catalog cases pass. Shared contracts exercise all ten existing
failure branches and the constructed generic success path. No new language rule,
target policy or editor syntax is introduced. Tests execute on .NET.

The catalog host/resource wrapper and Compilation/PE metadata adapters remain
unported. Continue with those dependencies; component parity is not full bootstrap
completion.

## Framework projection signature formatting

Port FrameworkProjectionSignatures, keeping .NET reflection formatting independent
of PEMethodSymbol resolution. Shared tests exposed nested-generic and non-vector
array identity loss; both sources now preserve those distinctions. Existing
parameter modifiers, owner text, constructor signatures and generic parameters
retain their catalog format. This is a .NET-only reflection dependency rather
than native neoCLR signature encoding.

Validation: the 32-case catalog baseline passed; two new cases failed before the
fix. Both net10.0/net11.0 core builds, all 3,490 C# parity tests, 11 shared tests
against emitted Raven and 57 focused/adjacent catalog cases pass. The component
tests execute System.Reflection over actual
.NET types and methods. Next: port catalog resolution with explicit type lookup
and signature-validation services, followed by host integration.

## Framework projection catalog reader and models

Extract and port FrameworkProjectionCatalogReader and its data models. The C#
catalog still owns its lazy embedded resource and now delegates reading to the
shared boundary. Keep source-signature name extraction, ordinal duplicate-ID
filtering, JSON defaults and exception data intact. Reference/value record
categories are preserved; the serializer input classes retain their existing
init-only construction surface.

Validation: the 32-case catalog integration baseline passed. Both net10.0/net11.0
core builds, all 3,479 C# parity tests, 14 shared contracts against emitted Raven
and 46 focused/adjacent catalog tests pass. These include actual .NET JSON
reflection over Raven classes/records, C# record-copy interoperability and stream
ownership. No syntax or target-policy change was introduced.

Next: port reflected signature identity and catalog resolution while retaining
resource loading and compiler-host integration as explicit responsibilities.
Full compiler/bootstrap completion remains unproven.

## Extension-receiver lookup and projected methods

Port all GetExtensionReceiverType overloads and their ProjectedMethodSymbol
dependency. Extract shared method classification used by existing C# extension
properties and both projected wrappers. Keep original/current provider precedence,
member context, source generic-parameter mapping and property accessor precedence.
Projected members retain adapter metadata and remove only an instance receiver.

The 43-case pre-change baseline passed. Both net10.0/net11.0 core builds,
all 3,465 C# parity tests, 16 shared contracts against emitted Raven, 125 adjacent
lookup/extension tests and 10 runtime/metadata tests pass. Shared contracts cover explicit source-property decisions, unsupported
symbol kinds and projection parameter/metadata preservation. This slice introduces
no syntax change or new target policy; tests execute on .NET.

Remaining work includes extension-property declarations, the framework projection
catalog and Compilation/Binder host integration. The entire compiler port remains
incomplete.

## Extension-receiver type substitution

Port SymbolExtensions.SubstituteTypeParameters as a matching partial helper.
Retain identity for unchanged types and reconstruct changed indirections, arrays
and named types. Shared tests exposed five existing defects; both sources now
substitute structural union/intersection/tuple/function shapes and preserve
nullable ABI projection. The callable contract owns reconstruction; arrays retain
rank and fixed length, and tuples retain logical names and storage shape.

Validation: the 100-case pre-change baseline passed; five new regression cases
failed before the correction. Both net10.0/net11.0 core builds, all 3,449 C# parity
tests, 11 shared contracts against emitted Raven, 117 adjacent cases and 10
extension/nullable runtime cases pass. The tests distinguish
shared contracts, nominal .NET tuple representation and neoCLR structural shapes.
These component tests run on .NET and do not prove native neoCLR execution.

Next: port extension-receiver lookup over the now-available substitution helper;
Compilation/Binder integration remains incomplete.

## Expression-dependent conversions

Port BoundExpressionConversions and ExpressionConversionServices, plus the
literal-type unwrapping dependency. Keep existing C# callers behind a Compilation
adapter; the shared algorithm uses explicit services for context and conversion
policy. Raven uses a typed declaration guard for the nullable source and a method
group for the checked-context function parameter. No new syntax/semantic rule or
editor-highlighting change is introduced.

Shared contracts cover implicit short-circuiting, int/wider-enum eligibility,
normalized nullable enum destinations, explicit fallback rejection, nonconstant
operands, checked overflow versus unchecked wrapping, literal unwrapping and
preservation of the expression's semantic type. The pre-change 41-case baseline,
both net10.0/net11.0 core builds, all 3,438 C# parity tests, 13 shared contracts
against emitted Raven, 54 focused/adjacent cases and 440 overload cases pass. Validation is .NET-hosted;
native neoCLR execution and full bootstrap completion are not claimed.

The Compilation/Binder adapters and the broader conversion classifier remain
unported. Continue with their dependencies before integrating the host pipeline.

## Numeric constant evaluation

Port BoundNumericConstantEvaluator with its existing checked-context callback,
expressed as a Raven function type. Preserve resolved built-in evaluation,
constant local/field lookup, integer range/wrapping rules, decimal/floating
behavior and refusal to execute user-defined operators. Both implementations
also fix character constant conversions discovered during parity review.

Validation: the 46-case constant baseline passed before changes. The new shared
character contract and five source cases failed before the fix. Both net10.0 and
net11.0 core builds now pass, as do all 3,425 C# parity tests, 50 shared contracts
against the emitted Raven component, and 92 focused/adjacent constant tests.
These execute on .NET; native neoCLR execution and a fully self-hosted compiler
are not established by this slice. No syntax, highlighting or language-service
surface changes are required for this correction to existing cast semantics.

Next: port BoundExpressionConversions while keeping binder checked-context
lookup and target conversion policy behind explicit services.

## Overload resolution pipeline

Port OverloadResolution and its service contract: lazy identity-based candidate
enumeration, explicit type-argument selection, inference/applicability sequencing,
arity checks, constraint-failure retention, candidate selection and optional logs.
The production resolver now delegates this pipeline to the shared implementation.
Its remaining code supplies Compilation/Binder adapters, constraint-resolution
preparation, callback target selection and explicit-syntax type resolution;
those host responsibilities are not yet ported.

Shared C# tests cover empty/duplicate sets, inference failures, first constraint
failure retention, arity/default/collector rules, extension receiver accounting,
applicability rejection, explicit-argument fallback, constructed winners,
ambiguity logs and cancellation. Raven uses its existing modifier-before-label
form for a named declaring output (`out let constraintFailure: value`), preserving
the C# named output semantics. Lazy enumeration and record updates compile and
execute through the component parity tests.

Validation: the preceding 440-case overload baseline passed; both net10.0/net11.0
core builds, all 3,375 C# parity tests, 18 shared contracts against emitted Raven,
44 focused contract/semantic/runtime cases and 440 overload cases pass. Focused
coverage includes the declaration-order ambiguity regression and .NET-hosted
neoCLR callback symbol checks; no native execution is claimed. Whitespace/style
review, shared-test body parity and diff checks pass. No RavenDoc generation.
The independent full-source integration `513d0c0ae` is still live and predates
this slice.

Evidence bundle: `artifacts/compiler-port/overload-resolution`, using the completed
`e342f5fec` dependency assembly and source copies of the selection, argument and
logging types. Component success is not full compiler integration or self-hosting.
Next: BoundNumericConstantEvaluator, then expression-sensitive conversions.

## Overload candidate selection

Port ApplicableOverloadCandidate, OverloadCandidateSelection and its services.
The candidate and priority-group keys retain record-struct value semantics.
Priority lookup, declaring/lookup identities, contextual specificity and
cancellation stay in the resolver adapter. Shared selection preserves priority,
score, instance/extension and normal/expanded preferences and duplicate identity
handling. The port exposed declaration-order-dependent ambiguity loss; both
implementations now compare against the remaining set instead of resetting the
ambiguity list when one provisional best is replaced. Six real-source declaration
orders and shared permutations lock this correction.

Validation: the preceding 440-case overload baseline passed. Before the fix,
three shared permutation cases and one of six real-source orders failed. After
the fix, both net10.0/net11.0 core builds, all 3,357 C# parity tests, 22 shared
contracts against Raven, all six source orders, 24 adjacent callback/runtime
cases and 440 overload cases pass. The adjacent cases include .NET-hosted neoCLR
symbol checks, not native execution. C# whitespace formatting, Raven style review,
shared-test body parity and diff checks pass. No RavenDoc generation. The
independent full-source integration `513d0c0ae` remains live and predates this slice.

Evidence bundle: `artifacts/compiler-port/candidate-selection`, with the completed
`e342f5fec` Raven dependency assembly. Remaining resolver work is candidate
collection, explicit type-argument fallback and logging orchestration. This slice
does not establish full compiler integration or native neoCLR execution.

## Argument evaluation

Port ordinary/by-reference arguments and parameter-collection elements in
ArgumentEvaluation. The resolver's scoped adapter supplies expression-sensitive
conversions, candidate construction, logging, cancellation, existing function
services and target-aware unit/void availability. The shared algorithm retains
method-group natural types, concrete/generic/expression-tree lambda compatibility,
async checks, address storage rules and conversion scoring. Raven expresses the
optional binder callback as a nullable function type; C# retains Func with the
same signature. Existing explicit null guards are preserved across the port.

Remove an unused parameter-type local and a repeated void check after the same
condition already rejected the argument. Neither cleanup changes behavior. The
C# tests exercise score accumulation, conversion failure, target-supplied void
availability, missing types, ref/out/in borrowing and storage identity, inferred
out storage, address conversions, parameter-collection fallback, binder callbacks,
method groups and cancellation. The callback cases invoke the Raven function-type
parameter from C#, checking the callable boundary in both implementations.

Validation: the preceding 440-case overload baseline passed; both net10.0/net11.0
core builds, all 3,335 C# parity tests, 32 shared contracts against emitted Raven,
54 focused contract/runtime cases, 440 overload cases and 75 async cases pass.
The focused set includes .NET-hosted neoCLR callback symbol checks, not native
execution. Whitespace formatting, shared-test body parity and diff checks pass.
No RavenDoc generation. The independent `513d0c0ae` full-source integration is
still live and predates this slice. Next: candidate collection, priority pruning,
ambiguity selection and logging in the remaining resolver orchestration.

Artifact bundle: `artifacts/compiler-port/argument-evaluation`. It uses the
completed `e342f5fec` dependency assembly with the newer ported symbol type-query
source and previously validated overload helpers. Resolver orchestration and host
adapters remain outstanding; this is not full compiler integration evidence.

## Overload applicability orchestration

Port OverloadApplicability and its service contract. The shared algorithm owns
extension-receiver ordering, argument placement, optional defaults, normal versus
expanded parameter collections, spread dispatch, score accumulation and early
failure. The resolver supplies expression-sensitive evaluation, cancellation,
conversion classification and comparison logging through a scoped adapter.
Argument evaluation remains explicitly unported; this boundary does not replace
it with a simplified conversion model. No target defaults or language rules change.

Validation: the pre-change 440-case overload suite passed; both net10.0/net11.0
core builds, all 3,303 C# parity tests, 19 shared contracts against Raven,
43 focused contract/runtime cases and the final 440-case overload suite pass.
C# whitespace formatting, Raven style review and diff checks pass. No RavenDoc
generation or native neoCLR execution. The independent `513d0c0ae` full-source
integration remains live and predates this slice. Next: argument conversion and
lambda evaluation behind the applicability service boundary.

The shared C# tests exercise evaluation order/ref kinds, omitted/default arguments,
receiver validation, normal/expanded/named/spread collections, scoring, rejection
and cancellation. Artifacts: `artifacts/compiler-port/overload-applicability`, using
the completed `e342f5fec` Raven dependency assembly and source copies of the
argument mapper, BoundArgument and resolution logging. Component tests do not
establish complete compiler integration or native neoCLR execution.

## Callable compatibility

Port MethodGroupCompatibility and AsyncDelegateCompatibility before extracting
argument applicability. Constructed-signature checking is shared by overload
resolution and Binder; scoped candidate construction/cancellation/conversion
operations remain supplied by services. Shared contracts revealed by-reference
parameters incorrectly accepting value-parameter variance and async applicability
rejecting the supported ValueTask family. Both ports now preserve by-ref storage
identity and use common async result extraction. Ordinary value-conversion
adapter behavior remains intentional Raven behavior.

Source execution exposed a further Binder gap: a concrete ValueTask callback
still acquired an inferred Task signature. Contextual async return shapes now
precede unconstrained inference, and replay delegates extraction to the shared
utility. Binder remains unported, so this correction resides in the C# bootstrap;
the shared callable algorithms have corresponding Raven implementations.

Validation: both net10.0/net11.0 core builds pass; all 3,284 C# parity tests,
30 shared contracts against the emitted Raven helpers, seven new source/runtime
cases, 440 overload cases, 75 async cases and 32 adjacent callback/method-reference
cases pass. Adjacent coverage includes .NET-hosted neoCLR callback symbol checks;
no native neoCLR execution is claimed. Whitespace formatting and diff checks pass.
No RavenDoc generation. The independent full-source integration snapshot
`513d0c0ae` remains in progress and predates this slice.

Artifacts are under `artifacts/compiler-port/callable-compatibility`, using the
completed `e342f5fec` Raven dependency assembly. Component contracts are not full
compiler integration or native neoCLR execution evidence.

## Overload specificity

Extract and port OverloadSpecificity with OverloadSpecificityServices. The shared
algorithm retains receiver comparison, generic declaration specificity, normal
params restoration, source-order argument comparisons, callback result ranking,
span preferences, conversion/inheritance ordering and optional-argument tie
breaks. Compilation/Binder retain standard expression conversion classification,
extension-member lookup, cancellation and target-owned inhabited-result policy
through the resolver adapter. Shared expression-tree recognition is reused.

Parity contracts exposed three namespace mistakes and an argument-occurrence
bug: shortened namespace display could classify `Other.System.Delegate` and
`Other.System.Span` as framework types, while failing to recognize the real
`System.Collections.Generic` read-only collection interfaces. Both C# and Raven
now inspect namespace ancestry. Specificity consumes matching BoundArgument
values once, preserving every occurrence even when expressions are reused.
Callback comparison falls back to the current method when OriginalDefinition
is intentionally absent; nullable annotations are respected explicitly.

The C# contracts exercise both inhabited-result policy settings without claiming
native execution. Component evidence lives in
`artifacts/compiler-port/overload-specificity`, using the completed `e342f5fec`
Raven symbol/bound-tree dependency assembly. The full compiler remains incomplete;
applicability and argument evaluation still belong to OverloadResolver.

Validation: the existing 440-case overload baseline passed before extraction.
Focused contracts reproduced the reused-expression and namespace defects before
their fixes. Final .NET 10/.NET 11 compiler builds, all 3,254 C# parity tests,
all 47 specificity/matcher contracts against emitted Raven, 83 adjacent semantic
cases, 13 targeted runtime checks and the 440-case overload suite pass. C#
whitespace and diff checks pass; Raven declarations retain same-line braces and
separation. The `513d0c0ae` full integration snapshot is still running and predates
this slice. NeoCLR callback/function semantic cases ran on the .NET host, not a
native runtime.

## Expression-tree type recognition

Specificity extraction exposed duplicated name-only recognition of
`Expression<T>` in six compiler paths. A reduced `Example.Expression<Func<int,
bool>>` return wrongly accepted a lambda without diagnostics. Extract and port
ExpressionTreeTypes: check namespace ancestry, generic metadata identity,
non-nested definition, arity and delegate argument while retaining alias and
nullable-wrapper handling. Binder, Compilation conversions, OverloadResolver,
SemanticModel and Lowerer delegate to this helper. These owners themselves are
not yet ported; the new shared helper is. Wrapper recognition remains distinct
from concrete delegate extraction so semantic lookup can recognize an open
`Expression<TDelegate>` without inventing a callable signature.

Shared C# contracts execute against both implementations using the completed
`e342f5fec` Raven symbol assembly. The artifact is
`artifacts/compiler-port/expression-tree-types`. Recognition changes no target
capability or native encoding; expression-tree runtime execution is .NET evidence.
No syntax or grammar change and no RavenDoc generation are required.

Validation: six existing expression-tree checks and the 440-case overload suite
passed before the change. Final .NET 10/.NET 11 compiler builds, all 3,218 C#
parity tests, all 22 shared contracts against emitted Raven, 31 focused
expression-tree/runtime/incremental-query checks and the 440-case overload suite
pass. The reduced false conversion now reports RAV1503. C# whitespace formatting
and diff checks pass. The full `513d0c0ae` integration snapshot remains live and
predates this slice; component parity is not full compiler or native-host proof.

## Generic method inference orchestration

Extract and port MethodTypeInference after argument mapping, params inference,
callback inference, method-group inference, receiver construction and bound
collection. Both sources retain nongeneric/constructed early exits, extension
receiver normalization, explicit-argument arity checks, Raven's right-aligned
partial explicit arguments, independent inference evidence and final constraint
validation. Fixed explicit arguments win only when producing the final signature;
ordinary applicability still owns argument conversions.

MethodTypeInferenceServices supplies cancellation, constraint preparation/checks,
callback/method-group inference and expression-sensitive conversions. The resolver's
scoped adapter also retains existing extension-member classification, whose
source-declaration/provider lookup has not yet been ported. The shared helper
contains no Binder or Compilation state. Both implementations use local inference
state; Raven explicitly captures nullable receivers, mapped arguments and evidence.
Loop counters are local to the argument traversal in both sources.

Shared C# contracts run against the emitted Raven orchestration and its previously
ported mapping, bounds, matcher, params and receiver dependencies. Evidence is in
`artifacts/compiler-port/method-type-inference`, using the completed `e342f5fec`
Raven symbol/bound-tree dependency assembly. These component tests do not establish
complete compiler integration or native neoCLR execution. .NET remains the default.

Validation: the 175-case targeted baseline, compiler builds for .NET 10 and
.NET 11, all 3,196 C# parity tests, all 32 shared contracts against emitted Raven,
266 adjacent generic/callback/params/extension semantic tests and 13 targeted
.NET runtime tests pass. The contracts cover rejected callbacks and retained
constraint-failure candidates as well as successful inference. Touched C# files
were whitespace-formatted. The separate full integration snapshot at `513d0c0ae`
is still running and predates this slice; these results do not replace that gate.

## Lexer integration return-path repair

The `4e8aa9b78` integration failure was reduced to a returning `if`/`if let` in a
match-arm block. Discarded branch binding introduces unit tails after explicit
returns, so the last bound node cannot establish reachability for this syntax.
ControlFlowWalker now walks the source conditional branches using the match-arm
branch traversal, preserving true fall-through and return/jump ownership. No
lexer workaround or Raven syntax change was needed. SemanticModel itself remains
unported; its compiler fix applies to the Raven sources compiled by the bootstrap.

The original extracted ReadCharacterLiteralValue function now analyzes without
RAV0175. Focused diagnostics and public control-flow tests distinguish terminating
ordinary/pattern conditionals from a reachable branch; .NET runtime tests execute
both branches and alternate match arms. Artifacts and logs are under
`artifacts/compiler-port/lexer-return`. These tests repair the known integration
failure but do not prove a complete Raven source build or self-hosting; rerun the
full immutable snapshot after committing this repair.

Validation: the 35-case baseline, both compiler framework builds, all 66 focused
diagnostic/control-flow/runtime cases and all 56 adjacent flow cases pass. Touched
C# files pass the whitespace formatter. NeoCLR semantic fault-flow contracts were
tested on the .NET host; native execution remains unproven.

## Method-group inference and candidate construction

Extract and port MethodGroupInference. The shared helper selects the callable
signature, tries candidate constructions, checks arity/ref-kind compatibility,
collects upper input and lower return bounds, and commits only a successful
candidate's evidence. Existing ordinary-argument substitutions remain authoritative.
Generic candidate construction uses default-value bound arguments with substituted
target types and preserved ref kinds; missing/non-generic shapes retain the
existing early exits and constraint-failure behavior.

MethodGroupInferenceServices supplies matching services, the selected structural
function capability and binder-dependent generic inference. A resolver-owned
adapter captures Compilation and Binder for that operation; the shared algorithm
contains no binder state or target switch. Raven uses explicit guarded captures
and an `if let` expression for nullable substitution input, with immutable locals
and multiline bodies. C# and Raven retain corresponding control flow.

Shared C# tests run against the emitted Raven helper together with previously
ported bounds, matching/substitution, BoundArgument, constraint-result records and
structural-function symbols. Artifacts are under
`artifacts/compiler-port/method-group-inference`, using the completed `e342f5fec`
Raven dependency assembly. Structural capability tests execute on .NET and do not
prove native neoCLR execution. .NET remains the default; no language rule changes.

The runtime port uncovered a double-dereference defect in ref/out nullable
coalescing-assignment guards, fixed separately in `e1ccdb7d6`. No workaround was
introduced into the Raven inference source. Validation: the 69-case baseline,
both compiler framework builds, 3,164 C# parity cases, all 16 shared contracts
against emitted Raven and 200 adjacent generic/callback/overload/structural cases
pass. Touched C# files pass the whitespace formatter.

## Integration follow-up: lexer return paths

The immutable `4e8aa9b78` snapshot passed its required build and C# parity phase,
but its Raven source build exited with RAV0175 at
`Syntax/InternalSyntax/Parser/Lexer.rvn:718` (ReadCharacterLiteralValue). The full
Raven test phase therefore did not run. Logs remain under
`artifacts/compiler-port/integration-4e8aa9b78`; the process has exited and is no
longer being treated as a live build.

The current bootstrap compiler reproduces the return-path diagnostic when that
function is extracted with simple lexer-service stubs. The reduced source and
probe are in `artifacts/compiler-port/method-group-inference/lexer-return.rvn`
and its probe's `return-repro` mode. The return-path repair recorded above resolves this reduction; a new full
snapshot is needed to establish integration beyond the failed build. Component
parity does not establish full integration or self-hosting.

## Params argument inference and collection shapes

Extract and port ParamsArgumentInference and ParameterCollectionTypes. The
resolver retains candidate mapping and applicability; ParamsInferenceServices
supplies expression-sensitive conversion classification through Compilation.
The shared inference helper retains speculative normal-form bounds, committing
only after the substituted collection accepts the expression, and falls back to
expanded element inference otherwise. Collection expressions use their element
evidence directly; spreads use array/enumerable element shapes. Ordinary generic
arguments retain identity evidence, unlike provisional callback hints.

Both sources preserve rank-one arrays, enumerable special-type/metadata identity,
inherited enumerable interfaces and nullable collection unwrapping. Failed shape
lookups now return explicitly nullable outputs with NotNullWhen(true). Raven uses
immutable locals, multiline bodies and conditional captures where appropriate.
The port exposed a metadata fallback bug: default namespace display produced
`Generic`, so comparison with `System.Collections.Generic` failed. Both sources
now inspect the namespace chain, preserving nominal identity independently of
display formatting. No target policy or language rule changes; .NET remains the
default.

Shared C# tests run against the emitted Raven helpers together with the previously
ported matcher, bounds and substitution utilities. Component artifacts are under
`artifacts/compiler-port/params-inference`, using the completed `e342f5fec` Raven
symbol/bound-tree dependency assembly. This is .NET-hosted contract evidence, not
native neoCLR execution or complete self-hosting.

Validation: the 36-case baseline passes; both compiler frameworks build; all
3,148 C# parity cases, all 20 shared contracts against the emitted Raven helpers,
and all 84 adjacent params/overload cases (including emitted-call coverage) pass.
Touched C# files pass the required whitespace formatter.

## Selected-callback type inference

Extract and port LambdaTypeInference after the async-return dependencies. The
resolver still selects the callable target and its Invoke method; the helper
compares that signature with the bound callback. CallbackInferenceServices
combines the existing type-matching and async-return contracts without adding
policy, binder state or target switches.

Both sources retain parameter-count/shape rejection, exact input bounds, ignored
error/generic input hints, body fallback for unresolved return hints, async-only
task result extraction and preservation of concrete async signatures. Recursive
return-shape inspection covers arrays, ref/nullable wrappers, dependent function
results, structural functions, tuples and named generics. Final method fixing
remains responsible for detecting incomplete or conflicting bounds.

Shared C# tests run against the emitted Raven helper together with the already
ported matcher, bounds, inference type utilities, return collector and structural
function symbol. Evidence is under `artifacts/compiler-port/lambda-inference`,
using the completed `e342f5fec` Raven symbol/bound-tree dependency assembly. Native
structural-shape contracts execute on .NET; they do not establish native neoCLR
runtime behavior. No shared language rule or target default changes.

Validation: the 77-case baseline passes; both compiler frameworks build; all
3,128 C# parity cases, all 20 shared contracts against the emitted Raven helper,
and all 119 adjacent callback/overload/structural-function cases pass. Touched
C# files pass the required whitespace formatter. Raven retains the established
`match`, immutable-local and multiline formatting conventions, with `if let` for
a standalone conditional capture and compound pattern tests where they keep
return-hint precedence clear.

## Async return utilities and bound-body collection

Port AsyncReturnTypeUtilities and ReturnTypeCollector together. The existing
Compilation-owned special types, metadata lookup, error type and iteration
configuration are supplied through AsyncReturnTypeServices. Both sources retain
Task/ValueTask recognition, result extraction, suggested return types, body-type
normalization and the explicit runtime generator gate. No target default or
runtime encoding changes.

The bound walker preserves explicit returns, values erased by unit conversions,
tail values, conditional branches and nested-lambda boundaries. Nullable failure
outputs now carry NotNullWhen(true) annotations in both sources instead of an
unannotated null suppression. Raven uses explicit nullable captures, immutable
locals where possible, and the established multiline formatting style.

Shared C# tests cover task-shape preservation, missing generic task fallback,
ValueTask and async-iterator metadata identity, generator capability/assembly
checks, return-display arguments, literal normalization and bound-body traversal.
The formatter defect found while porting was committed separately as `24bf5e497`.
Evidence is under `artifacts/compiler-port/async-return`, with the completed
`e342f5fec` Raven symbol/bound-tree dependency assembly. These tests run on the
modern .NET host; native neoCLR and complete self-hosting remain unproven.

Validation: the 77-case baseline passes; both compiler frameworks build; all
3,108 C# parity cases, all 17 shared contracts against the emitted Raven helpers,
and all 132 adjacent async/runtime-iteration/callback-inference cases pass. Touched
C# files pass the required whitespace formatter.

## Generic receiver method construction

Extract and port MethodReceiverConstruction using the existing
TypeInferenceMatchingServices contract. Direct generic receivers reuse their
constructed owner; inherited class/interface receivers infer and normalize the
owner arguments before selecting a member by original-method identity. Missing
owners, error receivers, incomplete evidence, non-named construction results and
missing members preserve the original method on failure. The resolver retains
binder ownership and decides when receiver adjustment applies.

Shared C# tests exercise direct and inherited receiver paths, already-constructed
method inputs, member-kind filtering and failure preservation. Raven uses a
conditional expression for the constructed owner, explicit nullable handling,
immutable locals and multiline control-flow bodies. No shared semantics or target
policy changes were required; .NET remains the default.

Component evidence is in `artifacts/compiler-port/method-receiver`; the probe
emits the helper together with the already-ported matcher, bounds and inference
type utilities, using the completed `e342f5fec` Raven dependency assembly. These
are compiler-contract tests on .NET, not native neoCLR or self-hosting evidence.

Validation: the 114-case baseline passes, both compiler frameworks build, all
3,086 C# parity cases pass, all 11 shared receiver-construction cases pass against
Raven, and all 123 adjacent generic-method/inference/overload cases pass. Touched
C# files pass the required whitespace formatter.

## Overload conversion ranking

Extract and port OverloadConversionRanking: conversion scores, descriptive log
text and inheritance distance. The C# resolver delegates these queries while
retaining candidate applicability and specificity orchestration. Both sources
preserve conversion flag precedence, combined diagnostic descriptions, identity
and missing-type handling. Raven uses explicit nullable pattern binding and
multiline control-flow bodies.

The shared regression exposed missing class-base edges when measuring interface
distance. Fix both traversals together and cover inherited contracts, direct
redeclarations, competing paths and interface cycles. The fix is target-independent;
.NET remains the default and no neoCLR representation policy changes.

Component evidence is under `artifacts/compiler-port/overload-ranking`, using
the completed `e342f5fec` Raven dependency assembly. This validates the ported
helper with shared C# tests on .NET, not the complete self-hosted compiler.

Validation: the 86-case baseline passes; both compiler frameworks build; all
3,075 C# parity cases, 16 Raven shared ranking cases and 177 adjacent overload,
extension and signature-comparison cases pass. Touched C# files pass the required
whitespace formatter. The inherited-interface regression failed before the fix
with int.MaxValue instead of distance two.

## Overload-priority lookup

Extract OverloadPriority from the C# resolver and port its complete lookup to
Raven. Both retain source method/operator/conversion attributes, metadata
namespace/name checks, integer payload validation, provider fallback, original
method identity and least-derived source override traversal. Candidate grouping,
selection and binder cancellation remain in the resolver; runtime encodings
remain provider-owned through IMethodOverloadPriority. No target default or
language rule changes.

Shared C# contracts exercise ordinary and qualified source attributes, malformed
payloads, operator declarations, metadata identity, constructed methods, negative
and absent priorities, override chains and source precedence over providers.
Component evidence is under `artifacts/compiler-port/overload-priority`, using
the completed `e342f5fec` Raven symbol/syntax assembly. These are compiler-contract
tests on .NET, not native neoCLR execution or a self-hosting gate.

Validation: both compiler frameworks build; the 2-case source/metadata priority
baseline passes, all 3,059 C# parity cases pass, all 21 shared priority cases pass
against the emitted Raven helper, and all 84 adjacent method-overload/provider
cases pass. Touched C# files pass the required whitespace formatter.

## Runtime Self helpers

Port RuntimeSelfTypes directly behind RuntimeSelfTypeServices. Compilation retains
ownership of target capability, marker configuration, canonical primitive mapping
and array creation. Both sources preserve exact assembly/metadata identity checks,
conformance ownership, recursive signature detection/substitution, compound-bound
quantifiers and the depth guard. Disabled capability leaves signatures unchanged.

A focused regression reproduced loss of fixed array length during Self element
substitution. Both implementations now preserve rank and FixedLength; no runtime
encoding or native capability changes. Shared contracts also verify generic
reconstruction, method/property signature detection, inherited versus redeclared
conformance, union/intersection rules and cyclic compound-bound termination.

Both compiler frameworks build. The 16-case NativeSelfContractTests baseline and
adjacent suite pass, along with all 3,038 C# parity cases and 12 shared contracts
against the emitted Raven implementation. Component evidence lives in
`artifacts/compiler-port/runtime-self`, using the completed `e342f5fec` Raven
symbol/semantic assembly. Tests run on the modern .NET host; target-specific
semantic/native-metadata tests are not native neoCLR runtime execution. .NET
remains the default output target and does not enable the Self contract.

## Method constraint validation

Extract MethodConstraintValidator and port it directly to Raven. The resolver
still initializes failure evidence and resolves binder-owned constraint types
before validation; the component retains arity handling, substitution, built-in
constraint checks, failure ordering, unresolved/error constraint deferral and
diagnostic display. Both implementations have the same service boundary.

MethodConstraintServices delegates runtime-sensitive type-constraint checks to
Compilation and its existing RuntimeSelfTypes implementation. This preserves
neoCLR Self conformance policy without coupling the shared validator to binding
or a particular target. The service does not replace shared SemanticFacts checks.

Both core target frameworks build. The 125-case generic/function-kind baseline
and adjacent suite pass, as do all 3,026 C# parity cases, 16 shared contracts
against Raven and 16 separate NativeSelfContractTests cases. Shared C# contracts cover
class/struct/notnull/new()/func constraints, callable guarantees, substituted
constraints, first-failure evidence, arity deferral and unmapped parameters.
Component evidence lives in `artifacts/compiler-port/method-constraints`, using
previously ported inference helpers, result data and the completed `e342f5fec`
Raven symbol/semantic assembly.

Validation runs on modern .NET. The separate NativeSelfContractTests suite
covers .NET rejection and neoCLR-target semantic/CLI-bridge behavior; it is not
native neoCLR runtime execution. .NET remains the default output target.

## Recursive type-inference matching

Extract and port TypeInferenceMatcher, preserving recursive inference through
nullable, tuple, array, structural-callable and named-generic shapes, interface/
base traversal, variance, contextual identity suppression and null-literal handling.
The C# resolver delegates to the same component boundary. TypeInferenceMatchingServices
extends the existing conversion contract only with special-type lookup, needed
for string-to-readonly-span char evidence; Compilation implements that boundary.
Structural callable signatures use the existing identity contract in both sources.

The port uncovered a null-definition crash in collection-interface recognition:
a named parameter with no ConstructedFrom could dereference null when compared
with an array argument. A focused C# test reproduced the crash. Both sources now
fall back to the named type itself; inference leaves compatibility/rejection to
the existing subsequent conversion checks instead of crashing.

Shared tests cover that regression, recursive tuple matching, null/error evidence,
structural ref kinds, generic variance and the readonly-span char lookup boundary.
The pre-change baseline and adjacent generic/inference/function-kind suite each
pass 128 cases. Both compiler frameworks build. All 11 shared matcher tests
pass against Raven; the combined parity run with the normalizer correction passes
3,010 C# cases. Component evidence lives in `artifacts/compiler-port/type-matcher`.
The component compiles the already-ported bounds, shape helpers and services with
the matcher against the completed `e342f5fec` Raven symbol assembly.

All validation runs on modern .NET; native callable shape coverage does not claim
native neoCLR execution. Shared inference policy applies to both output targets,
while .NET remains the default. Binding-driven lambda/candidate construction is
still outside this slice.

## Inference type normalization and substitution

Extract the resolver's symbol-only normalization, by-ref/tuple/nullable shape
queries, canonical type-parameter lookup, substitution and owner-equivalence
helpers into OverloadInferenceTypes and port them directly to Raven. Retain the
separate ordinary and constraint substitution paths: constraint reconstruction
failure keeps the original constraint, while ordinary reconstruction propagates
the failure. Preserve the existing comparison rules for deciding whether a
reconstruction is needed, array rank/fixed length and tuple names.

Both implementations use StructuralFunctionSubstitution for callable rebuilding,
matching the existing type-substitution contract. Failed inferred-type lookup now
explicitly returns a nullable out value with NotNullWhen(true), replacing null
suppression without changing runtime behavior. Raven uses exhaustive match arms
and typed guard captures while preserving the C# algorithm.

The 128-case generic-method/inference/function-kind baseline passes. Both core
frameworks build; all 2,993 C# parity cases, 11 shared contracts against the emitted
Raven implementation and 128 adjacent cases pass. Shared coverage includes
normalization depth, nominal/structural shapes, missing/direct substitutions,
array dimensions, reconstruction failure policy, method ordinals, owner identity,
callable reconstruction and tuple-name preservation.
Evidence: `artifacts/compiler-port/inference-types`, using the completed
`e342f5fec` Raven assembly for already-ported symbol dependencies.

These are shared compiler algorithms, including handling of native structural
shapes. Validation runs on modern .NET and does not claim native neoCLR execution.
.NET remains the default target; binding-driven inference remains a later slice.

## Structural function symbols

Port StructuralFunctionTypeSymbol directly, retaining its identity-bearing class
shape, structural signature contract, generated Invoke method/parameters,
non-nominal type properties and substitution behavior. Identity substitution
returns the original instance; changed parameter or result references rebuild
the signature without modifying the original. This is not a record conversion.

Replace the C# symbol's Compilation dependency with the already-existing
SourceDeclarationServices contract, preserving the optional constructor argument
and live function-contract member lookup. Substituted symbols retain that service
and query it with their own owner identity. The Raven source uses the same contract.

The 43-case native-function/constraint/accessibility baseline passes. Both core
frameworks build; all 2,982 C# parity cases, five shared contracts against Raven
and 43 adjacent cases pass. Shared C#
tests cover callable metadata shape, Invoke ownership and ref kinds, independent
parameter/result substitution and live service-provided members. The component
uses a private reference copy of the completed `e342f5fec` full Raven assembly,
which includes the source-method and declaration-service dependencies missing
from the older component seed. Evidence: `artifacts/compiler-port/structural-function`.

The native callable representation remains neoCLR-specific. These tests execute
compiler symbol contracts on modern .NET, not generated code on native neoCLR;
.NET remains the default language target. No target runtime semantics change.

## Overload signature comparison

Extract and port the resolver's symbol-only parameter equivalence, recursive
generic specificity and task-depth queries into OverloadSignatureComparison.
The maintained C# resolver delegates to the extracted implementation. Retain
reference-nullability normalization, ref-kind/rank checks, conflicting-evidence
ties, original generic definitions and nested task behavior.

Both sources now consume the existing IStructuralFunctionIdentity contract for
native callable signatures rather than requiring the concrete implementation.
This aligns comparison with symbol identity/substitution ownership and permits
the Raven port to use the already-ported contract before porting the concrete
function symbol. No native function rule or runtime representation changes.
Existing non-null original-definition assumptions are explicit in both sources;
Raven's stricter nullable checks do not justify changing their behavior silently.

The focused baseline passes 115 overload/generic-method/inference tests. Shared
C# contracts cover parameter equivalence, nullable annotations, arrays, generic
arguments, structural function parameter/return evidence and nested tasks.
Both core frameworks build; all 2,977 C# parity cases, 10 shared contracts
against the emitted Raven implementation and 115 adjacent cases pass.
Component evidence lives in `artifacts/compiler-port/signature-comparison`.
This shared algorithm remains independent of output-target encoding. .NET is
the default and tested host; native neoCLR execution is not claimed.

## Overload-resolution results

Extract OverloadResolutionResult and TypeArgumentConstraintFailure from the C#
resolver into their own source file and port both types directly to Raven.
OverloadResolutionResult remains an ordinary readonly struct: the port does not
introduce record equality, copying or deconstruction without a demonstrated need.
TypeArgumentConstraintFailure retains its existing readonly-record contract.

Shared tests preserve selected-method success, default results, normalization of
default ambiguity arrays, candidate order/identity and optional constraint
failure evidence. In particular, failure details do not independently redefine
the existing Success property. The existing constraint record retains equality,
copy and deconstruction behavior.

The 106-case generic-method/extension-inference baseline passes. Both C# core
frameworks build. All nine shared contracts run successfully against the emitted
Raven implementation; the combined C# parity run passes 2,967 cases, with 37
adjacent overload/named/params cases also passing. Evidence:
`artifacts/compiler-port/overload-result`. Modern .NET is the tested host.
These are shared resolution data contracts, without new target-specific policy;
.NET remains the default, and no native neoCLR execution is claimed.

## BoundArgument primary constructor

Replace the assignment-only constructor of the existing readonly BoundArgument
record struct with positional primary-constructor members in C# and Raven.
Preserve property order, nullability and defaults; update named C# callers to
match the promoted member names. Shared tests cover deconstruction and immutable
copies as well as existing mapping and equality behavior.

The 15-case pre-change mapper baseline passes. Both compiler core frameworks
build, and all 16 shared mapper contracts pass against the emitted Raven type.
The combined run with the following resolver-result slice passes all 2,967 C#
parity cases. All 37 adjacent overload/named/params tests pass.
Evidence: `artifacts/compiler-port/argument-mapping`.
Validation runs on modern .NET; native neoCLR execution is not claimed.

The porting procedure now explicitly separates primary-constructor cleanup from
record selection: record equality/copying must suit intended API usage, identity
and invariants. Expressibility as a record is not sufficient reason to convert.

## Overload argument mapping

Extract OverloadArgumentMapper from OverloadResolver, retaining forwarding
entry points for existing consumers. Port the same placement algorithm without
conversion or binder dependencies: case-insensitive argument labels, named/
positional order restrictions, extension-receiver exclusion, optional slots,
variadic collection and spread markers. Conversion classification still decides
normal versus expanded collector form after mapping.

Port BoundArgument as a readonly record struct in both implementations. Preserve
its constructor and stored expression/syntax identities; annotate its derived
Type property as nullable, matching BoundExpression.Type. Record equality and
hashing retain field-value semantics while exposing the conventional operators.
This data object does not change the generated bound visitor/node model.

The pre-change baseline passes 28 named/params/nullable-overload tests. Both
compiler core target frameworks build. All 2,957 C# parity cases and 15 shared
contracts against the emitted Raven mapper pass. All 28 adjacent post-change
cases pass. Evidence: `artifacts/compiler-port/argument-mapping`.

This is shared argument placement for both output targets and has no host-service
or runtime-encoding dependency. .NET remains the default. The component harness
uses the preserved Raven bound-expression/symbol assembly; native execution and
complete self-hosting are not claimed. Overload resolution's inference,
conversion comparison and binder interactions remain later slices.

## Overload-resolution logging

Port all overload log enums, readonly record structs, the log-entry record class
and the TextWriter logger directly. Retain the public logger interface name,
nullable data, default immutable-array handling, method/type display options,
argument comparison details, selected/ambiguous candidates and one-based source
coordinates. The C# implementation remains unchanged.

Keep synchronized TextWriter wrapping and the surrounding lock around each
write/flush pair. Dispose only an owned writer. Shared C# tests cover log text,
constructed generic display, source locations, record equality/deconstruction/
with-copy semantics, null writer rejection, ownership and concurrent whole-entry
writes. The baseline passes 106 generic-method and extension-inference cases.
The Raven component compiles and passes all 10 shared logger contracts;
all 2,942 C# parity tests pass. Validation runs on modern .NET.
Evidence: `artifacts/compiler-port/overload-log`.

For native hosting, this logger needs TextWriter.Synchronized, Write/Flush/Dispose,
StringBuilder, monitor synchronization and ordinary formatting APIs. Preserve
write-error propagation and resource ownership at any future adapter boundary;
do not turn logger failures into silently omitted entries. This is a host-library
dependency, independent of the output target. .NET remains the default and native
neoCLR logging execution is not claimed.

## Candidate type-inference bounds

Port TypeInferenceBounds and its private readonly Bound record directly.
TypeInferenceServices supplies conversion classification from Compilation;
both implementations explicitly preserve includeUserDefined=true. Candidate
evidence, unresolved-bound retention, nullable annotation precedence and
substitution dictionaries remain owned by each inference candidate. Failed
TryGetValue results are explicitly nullable in both maintained sources.

Shared contracts exercise a later unique common candidate, exact/upper-bound
refinement, conflicting evidence, independent copy/replace lists, preserving
only resolved substitutions, dictionary enumeration and nullable annotations.
The focused pre-change baseline passes 30 inference tests. All 2,932 C# parity
cases pass and the Raven component passes the same 11 new contracts. Adjacent
post-change inference validation passes all 30 cases. C# compiler builds pass for .NET 10
and 11. Evidence: `artifacts/compiler-port/inference-bounds`.

The component depends on existing Raven symbol and nullability helpers, ordinary
collections and LINQ. The service boundary preserves target-owned conversion
policy and introduces no host-specific implementation. Modern .NET validation
is not evidence of native neoCLR execution or complete compiler self-hosting.

## Lazy parameter-query helpers

Port MethodParameterQueries and ParameterConversionQueries directly. Preserve
provider-first count/type/usage queries without materializing Parameters when
provider data is unavailable. Symbols without the capability retain full-symbol
fallback, index bounds and optional/variadic counting. Conversion scoring keeps
identity, numeric and object preferences, and distinguishes unavailable answers
from a handled rejection without changing the caller's score on either failure.

The 19 existing source/PE/provider tests pass as the focused baseline. New shared
C# contracts use strict provider fixtures whose full signature is unavailable;
all 2,921 C# parity tests pass, including 19 new query cases. Raven compilation
and the same 19 C# contracts pass against the Raven component. Evidence is retained under
`artifacts/compiler-port/parameter-queries`.

The helpers consume already ported metadata capability contracts. They introduce
no reflection, target policy or host-service dependency, and preserve the native
provider extension points. The existing C# implementation needed no behavioral
correction. Native neoCLR execution and full bootstrap qualification are not
claimed by these .NET component tests.

## Scoped-resource disposal utilities

Port UseDisposalUtilities after awaitable discovery. Extract UseDisposalServices
in both languages and a C# Compilation adapter, retaining metadata lookup,
local/preferred assembly ownership and special-type identity. Matching and
invocation construction remain shared algorithms; .NET is still the default.
The unsuccessful named-type lookup now explicitly returns a nullable out value
with NotNullWhen(true) in both sources.

Shared contracts cover ordinary synchronous resolution, configured protocol
validation, async awaitability and failure, error-type short-circuiting,
diagnostic fallback, async invocation result typing and blocking receiver
addresses. The pre-change baseline and post-change adjacent suites each pass
14 cases. All 14 new contracts pass against the emitted Raven component. The
C# compiler builds for .NET 10 and 11; all 2,902 C# parity cases pass.

Evidence: `artifacts/compiler-port/use-disposal`. The component uses the
preserved Raven symbol/bound-node dependency assembly with local friend access;
it does not claim independent self-hosting or native neoCLR execution. The
selected runtime protocol is unchanged and no new native runtime API is needed
by this pure matching helper. RavenDoc generation was not run.

## Full integration snapshot e342f5fec (completed 2026-11-13)

The immutable snapshot `e342f5fec6a8a26a8b5314849afbadf125630ded`
completed its required build, 2,755 C# parity cases, full Raven assembly build,
and 2,819 Raven parity cases. The Raven suite includes additional Raven-only
coverage, so the totals differ. The Raven build reported 2,737 warnings and no
errors; this is not a warning-free build. Logs, revision and binary build log
are retained in `artifacts/compiler-port/integration-e342f5fec`.

This is full assembly/test integration of the port at that snapshot, not full
compiler self-hosting. It predates semantic macro lowering, exhaustiveness and
awaitable discovery; those later slices retain their separately recorded
component evidence and still need a newer integration snapshot. Validation
used modern .NET and did not run native neoCLR or generate RavenDoc.

## Awaitable-pattern discovery

Port AwaitablePattern and its failure enum directly, retaining lookup order,
instance/parameterless method requirements, boolean completion-property
selection, the optional accessibility callback and staged failure outputs.
The input is intentionally nullable in both APIs. Raven uses explicit
`let … else` captures because ordinary null tests do not refine nullable types.

AwaitablePatternInfo is an immutable data object, now a readonly record struct
in C# and Raven. Preserve its validating constructor, property-only body and
stored awaiter return type; primary-constructor conversion would obscure the
ordered validation and is not used here. Shared contracts check success,
accessibility order, static and parameterized member rejection, invalid return
types, equality/hash/operator behavior and all constructor null guards.

The focused pre-change await/async baseline passes 37 cases; all 2,888 shared
C# parity cases pass with 19 new discovery contracts. The Raven component
compiles and passes the same 19 C# contracts; all 37 adjacent await/async
cases pass after the change. The C# compiler builds for .NET 10 and .NET 11.
Evidence is under `artifacts/compiler-port/awaitable-pattern`.

This helper uses symbol-member lookup and an injected accessibility predicate;
it performs no host I/O and introduces no target-specific policy. Both targets
consume the shared discovery logic. Native neoCLR execution remains untested.

## Exhaustiveness evaluator

Translate the full MatchExhaustivenessEvaluator into six Raven partials grouped
by dispatch, union domains, pattern coverage, member coverage, case resolution
and type identity. Preserve finite-domain limits, guard handling, reference
identity comparers, sorted missing-case reports and conversion-service calls.
Both match-expression and match-statement entry points use the same algorithm.
The C# implementation remains the maintained reference.

The evaluator consumes MatchExhaustivenessServices for canonical null identity
and conversion classification. Semantic null recognition uses TypeKind.Null in
both implementations rather than depending on a concrete C# symbol class.
Annotate unsuccessful enum-field lookups as intentionally nullable, retaining
NotNullWhen(true) in both sources. Port the missing GetByRefElementType symbol
extension needed to resolve deconstruction output parameters.

Shared C# contracts cover boolean, unit, numeric, enum, nullable, tuple,
structural-union, declared-union, parenthesized-union and closed-hierarchy
coverage; guard/catch-all policy; conversion direction; and deconstruction.
The focused pre-change baseline passed 219 cases. All 2,869 C# parity cases
pass, including 27 focused evaluator contracts and the parenthesized-union
case. The Raven component compiles and passes all 100 shared C# contracts:
27 evaluator cases and 73 adjacent bound-pattern, display, numeric, nested
coverage and hierarchy cases. Evidence is retained under
`artifacts/compiler-port/match-exhaustiveness`; its compiler reference was pinned
before the probe started. These are component results, not full bootstrap
qualification.

This component requires collections, immutable arrays, LINQ, iterator support,
ordinal string comparison and reference-identity hashing from the host library.
It performs no file, process or dynamic-loading operations. Keep these reusable
library requirements in the future neoCLR API inventory; no new host service or
conditional compilation is needed for its pure coverage algorithms. Target
conversion policy remains behind the existing services contract. Native neoCLR
execution is not claimed by the .NET component harness.

The translation exposed discarded trailing conditionals being bound as value
expressions. That shared binder correction is committed separately as
`a636fc711`, with 77 focused regression and adjacent tests passing. The binder
itself has not yet been ported.

## Remaining evaluator pattern dependencies

Dependency review of MatchExhaustivenessEvaluator found missing
BoundDeconstructPattern, BoundPropertyPattern and MatchCaseDisplay ports. Port
the two nodes and BoundPropertySubpattern's readonly record struct directly;
retain input/receiver/narrowed types, member/method identity, ordered outer and
nested designators, discard filtering and DefaultVisit dispatch. Extend the
bound generator selection so the closed BoundPattern family admits both nodes.

Port case display with original-definition normalization, nested case payload
spelling and keyword-aware ordinary payload formatting. Add shared C# contracts
for the new display helper and extend composite-node contracts. Record tests
exercise equality, hashing, deconstruction, with-copy behavior and a distinct
member symbol implementing value equality rather than relying only on reference
identity.

The focused baseline passed 21 cases. All 2,842 shared C# parity cases pass.
The required build with RavenDoc generation disabled and explicit port-bound
regeneration pass; the build retains four existing Raven.Core MapEntry
initialization warnings. The combined Raven component passes 73 shared C# tests:
nine composite-node contracts, six case-display contracts, and 58 adjacent
hierarchy, numeric and nested-coverage cases. This includes symbol-interface
equality, record deconstruction and with-copy behavior against the emitted Raven
record, not merely its C# counterpart.

Evidence: `artifacts/compiler-port/remaining-pattern-nodes`, using a pinned C#
compiler assembly and the preserved Raven symbol/syntax seed. Validation executes
on .NET 11; no native execution or independent self-hosting is claimed. The full
evaluator translation itself remains outstanding.

## Numeric exhaustiveness coverage and evaluator services

Extract NumericPatternCoverage from MatchExhaustivenessEvaluator and port it to
Raven. The pure helper owns interval extraction, guard eligibility, combination,
complement, missing-case formatting and conservative fallback; a caller-supplied
catch-all predicate retains structural pattern policy in the evaluator. Existing
NumericInterval, NumericPatternIntervals and NumericMatchCoverage ports remain
the arithmetic dependencies. No output-target or host-runtime branching enters
this algorithm.

Replace the evaluator's Compilation dependency with MatchExhaustivenessServices:
canonical null type and conversion classification, retaining the existing
include-user-defined conversion policy. Compilation supplies the interface through
its existing APIs. Define the matching Raven contract now; the full evaluator
translation remains the next slice.

The extraction exposed a numeric fallback inconsistency: a later catch-all arm
with a constant-true guard was ignored even though ordinary arm traversal accepts
it. Both maintained algorithms now use BoundNodeFacts' shared guard guarantee.
Shared tests include runtime-dependent range endpoints, true/false guards and
ignore-catch-all options, plus numeric endpoints, set operations and display.

Validation: the baseline passed 373 pattern cases and 12 focused
numeric/structural-union cases. All 2,830 shared C# parity cases pass. The combined
Raven component passes 61 shared C# cases, including the 26 new numeric contracts,
six existing numeric/result-value cases, and 29 nested-coverage/bound-family
cases. Another 244 focused match/numeric/structural-union cases and the new public
semantic-model regression pass. The compiler builds for .NET 10 and .NET 11;
execution evidence is .NET 11. The component harness retains the immutable Raven
symbol/syntax seed and re-emits numeric primitives, the bound family and coverage
helpers; compile logs retain existing nullable-suppression warnings.

Evidence: `artifacts/compiler-port/numeric-pattern-coverage`. No native-host
execution or independent self-hosting is claimed. The full evaluator remains in
C# behind the new service contract and is the next translation dependency.

## Nested union-pattern coverage and composite bound nodes

Port the finite-domain enumeration and collective pattern coverage algorithm in
three Raven partials. Preserve Boolean/enum/tuple/union domains, recursive and
Cartesian-product limits, short-circuiting, conservative unknown-domain answers,
case identity and accumulation. Failed enum/case-expression lookup outputs are
explicitly nullable with `NotNullWhen(true)` in maintained C# and Raven code.

Dependency review found missing BoundCasePattern and BoundPositionalPattern nodes.
Their Raven ports preserve fields, sequence-shape defaults, ordered designator
traversal and visitor dispatch. Add both to the bound generator selection so the
closed BoundPattern hierarchy declares them. Validate the whole bound family;
external inheritance from a closed metadata base is correctly rejected by the
compiler and is not bypassed for these ports.

The feature baseline passed 373 patterns tests and the focused baseline passed
28 coverage tests before edits. The required build with RavenDoc generation
disabled and explicit bound-tree generation pass. All 2,804 C# parity cases pass,
including 21 new coverage contracts and three composite-node contracts. The
combined Raven bound-family/coverage assembly passes 29 shared C# tests: those
24 new cases plus five closed-hierarchy/visitor cases. The component harness
uses the preserved Raven seed for symbol and syntax dependencies, and explicitly
aliases the newly emitted bound nodes and coverage implementation. Existing
nullable-suppression warnings remain visible in its compile log.

The direct port exposed trailing iterator-match contextual typing and record
collection-builder constructor argument bugs. Commit `6ac38c392` fixes their
shared binder ownership rather than changing the authored Raven algorithm.
Three reduced runtime regressions and 56 adjacent cases pass; another 85 focused
match, structural-union and component cases pass. See the
[stabilization record](syntactic-and-semantic-stabilization.md#pattern-coverage-port-iterators-and-record-collections-2026-11-13).
Evidence is retained in `artifacts/compiler-port/bound-composite-patterns`.
Validation is .NET 11 execution with the compiler built for .NET 10 and .NET 11;
independent self-hosting and native neoCLR execution are not established.

Next dependency: MatchExhaustivenessEvaluator consumes this algorithm and needs
only the null type and conversion classification from Compilation. Preserve
those operations behind a narrow compiler-service contract when porting it;
do not introduce host-runtime or output-target decisions into coverage rules.

## Compact macro lowering and source replacement

Extract `MacroDeclarationLowering` in C# and port it together with the
`MacroLowering` coordinator. Keep the existing SemanticModel entry point as a
thin maintained C# adapter to `MacroLoweringServices`. The two declaration forms
now have separate lowerers; source replacement preserves descending span order,
file path, encoding and parse settings. No output-target selection changes.

Shared contracts cover executor identity, namespace, capability forwarding,
alias/carrier and generic metadata, trailing expansion returns, collision-free
names, semantic visibility and invocation flags, defaults/requiredness, attached
context selection, unchanged-tree identity and multiple source replacements.
Raven uses explicit nullable captures where C# relies on flow analysis. A missing
`FirstOrDefault` tuple can contain a null Syntax element despite its annotation;
both lowerers now bind that intermediate as `ParameterSyntax?` before narrowing.
The initial Raven translation threw on absent targets; shared absent/present
cases lock the correction and the porting procedure records this default-value
review. The
standalone harness reuses seed-owned enum and binding contracts because its
preserved symbol interfaces expose those identities; this is harness assembly
composition, not a compiler-source conversion or semantic workaround.

The remaining C# files in the macro directory without Raven counterparts are
Compilation/SemanticModel adapters. Their eventual port depends on those host
services; macro lowering itself is no longer deferred.

Validation: 67 focused baseline cases; core builds for net10.0/net11.0;
2,780 C# parity cases; 61 shared contracts against the emitted Raven component
(14 compact/coordinator, 11 method-shaped, 36 syntax-helper cases); 81 focused
macro cases; three .NET macro-reference integration cases. Formatting and diff
checks pass. Evidence: `artifacts/compiler-port/macro-compact-lowering`. The
standalone component retains the preserved Raven syntax/symbol assembly and its
aliased C# bootstrap dependency, so this is not independent self-hosting. No
native execution or RavenDoc generation was performed.

The older immutable `integration-e342f5fec` snapshot subsequently completed;
see the integration result above. It predates both semantic macro lowering
ports and does not qualify them.

## Method-shaped semantic macro lowering

Extract and port `MacroMethodLowering`, retaining compact-declaration lowering in
C# for the next slice. `MacroLoweringServices` supplies declared symbols through
an ordinary SemanticModel adapter. Shared lowering retains parameter categories,
invocation ordinals, erased generic metadata, authored defaults and capabilities,
collision-free helper names and result normalization. The public compiler API
and .NET default are unchanged.

The shared tests found and fixed an authored-method exclusion bug in both
implementations: compare green-node identity and position, not transient wrapper
references. Compiling the port also exposed the nested lambda-block value bug
recorded in the stabilization ledger and fixed separately.

Validation: 56 focused pre-extraction baseline cases; net10.0/net11.0 core builds;
2,766 shared C# parity cases; 47 shared contracts against the emitted Raven
component (11 new method-lowering cases and 36 adjacent syntax-helper cases);
67 focused macro tests and three .NET macro-reference integration cases covering
method-shaped, generic method-shaped and compact declarations. Formatting and
diff checks pass. Evidence: `artifacts/compiler-port/macro-method-lowering`.
The isolated Raven component uses the preserved Raven syntax/symbol assembly and
an aliased C# bootstrap dependency required by that preserved assembly; this is
component parity, not an independently self-hosted compiler. No native execution
or RavenDoc generation was performed.

The immutable `integration-e342f5fec` snapshot passed its required build and C#
parity stages and subsequently completed the full Raven assembly and tests. It predates this
slice and the lambda fix; do not treat its outcome as validation of
these newer changes.

## Integration correction: constructor-injected macro adapters

The `983b1021e` integration snapshot terminated with Raven compilation errors
rather than reaching full Raven parity. Macro interface-name classification had
moved MethodMacroExecutorAdapter into the compile-time partition despite its
required constructor arguments. Its ordinary internal dependencies then became
inaccessible, with additional local-consumer diagnostics.

Correct both classifiers to require implicit or declared parameterless instance
construction for automatic contract-based selection. Explicit LocalMacro helpers
still opt into the partition. Shared cases cover primary and explicit constructors,
optional parameters, parameterless overloads, lifecycle initialization, primary
initializer blocks, static initialization and record classes. Keep macro export
construction requirements unchanged. Update the language spec and website
source; no syntax/grammar, highlighting or target mapping changes are needed.

Validation: 34 baseline cases; net10.0/net11.0 core builds; 2,755 C# parity cases;
25 shared classifier cases against Raven; 45 focused/adjacent tests; four .NET
runtime/integration tests including a constructor-injected executor calling an
internal helper while retained in the runtime assembly. A classifier audit of
533 current compiler Raven source files outside build outputs finds zero macro
partitions. Formatting and diff checks pass. No RavenDoc generation or native
neoCLR execution was performed. Evidence: `artifacts/compiler-port/macro-construction`.
A fresh immutable full-port integration must qualify the fix; the previous failed
snapshot remains preserved. Semantic macro lowering remains the next port slice.

## Macro-lowering syntax foundation

Extract `MacroLoweringSyntax` from the maintained C# lowerer and port it to Raven.
Keep semantic declaration/parameter/result analysis in `MacroLowering`; preserve
its alias/carrier entry points for existing compiler callers. The helper module
owns syntax-only attribute recognition, namespace composition, generated-name
reservation, token-based type erasure, escaping, capability forwarding, target
binding, target-flag spelling and contribution-body rewriting. Preserve the
readonly record-struct contribution descriptor and generated-source behavior.

Validation: 17 focused baseline cases; net10.0/net11.0 core builds; 2,745 C# parity
cases; all 36 new shared contracts against the Raven helper component; three
end-to-end .NET macro compilation cases covering compact declarations, ordinary
method-shaped classes and generic method-shaped classes. Shared contracts parse
generated members/bodies and exercise terminal statements, nested expansion
expressions, right-to-left replacement, ordinary statement preservation, attribute
fallback, escaping round trips and collision reservation. No language-rule fix
was required. Formatting and diff checks pass.

Evidence: `artifacts/compiler-port/macro-lowering-syntax`. The standalone harness
uses the preserved syntax reference and its bootstrap dependency; this does not
claim complete macro-lowering parity, independent self-hosting or native neoCLR
execution. The original full-port integration at `983b1021e` has now failed after
67 minutes in Raven compilation. Required build and C# parity passed, but macro
partitioning reports inaccessible internal helpers in MacroRegistry and
MethodMacroExecutorAdapter, followed by local-consumer dependency diagnostics.
The Raven assembly and full Raven parity were not completed. Preserve the snapshot
and logs; investigate the apparent classification of compiler implementation
classes as local macro providers before resuming semantic `MacroLowering` porting.
The 17-case adjacent baseline also passes after extraction.

## Macro signature help

Port `MacroSignatureHelpService` with `MacroSignatureServices` for syntax-tree
access, loaded macro resolution and constructed local parameter bindings. The
semantic-model adapter retains kind validation and local generic construction;
the core keeps local precedence, invocation-parameter filtering/ordering,
token-body detection, display formatting, loaded generic substitution and named
or positional active-parameter selection. Carrier dispatch uses C# switch and
Raven match; a shared signature-construction helper avoids partially initialized
routing state. Missing loaded descriptors use nullable results in both sources.

Validation: five existing service baseline cases; net10.0/net11.0 core builds;
2,709 C# parity cases; 70 adjacent cases; all 26 new shared service contracts and
eight existing value/metadata contracts against the emitted Raven component.
Coverage includes attached/free carriers, local precedence, empty/unavailable
signatures, generic arity mismatches, parameter-source mappings, named arguments,
comma clamping, display defaults, equality and getter-only metadata. Existing
signature value-object tests remain unchanged. Formatting and diff checks pass.
No compiler semantic fix was needed; the translation imports the symbol-display
extension namespace explicitly.

Evidence: `artifacts/compiler-port/macro-signature`. Component tests use the
preserved syntax reference and its C# bootstrap dependency; they do not prove
independent self-hosting or native neoCLR execution. The immutable integration
run at `983b1021e` remains active and predates this slice. Next: `MacroLowering`,
the remaining macro core file without a Raven counterpart, followed by the
semantic-model/compilation adapters as their host dependencies become available.

## Embedded-language projection

Port `MacroEmbeddedLanguageProjectionService` with `MacroProjectionServices` for
host syntax-tree access, cached input-fragment regions and parser-context creation.
Retain semantic-model entry points in a C# partial and snapshot ownership in the
host adapter. Keep provider selection, projection validation, nested syntax
traversal, original resolution context, inclusive body boundaries and the existing
16-iteration traversal limit in the shared core. No language-rule change was
needed; explicit syntax/text namespace imports complete the direct translation.

Validation: five baseline cases; net10.0/net11.0 core builds; 2,683 C# parity cases;
39 adjacent/core contracts; all 24 new shared projection contracts against the
emitted Raven component. Tests cover unavailable carriers/providers, invalid
language/span/length, optional failures, requested and unrequested cancellation,
body boundaries, block/expression/statement fragments, authored offsets, original
resolution context and depth limits. Formatting and diff checks pass.

Evidence: `artifacts/compiler-port/macro-projection`. The standalone test harness
explicitly includes the C# bootstrap dependency still used by token lookup in the
preserved syntax reference. These are component parity tests on modern .NET, not
proof of a fully independent Raven compiler or native neoCLR execution. The
immutable integration build at `983b1021e` remains running and predates this slice.
Next: macro signature help and local-macro symbol construction boundaries.

## Macro token-information routing and fragment-local symbols

Port `MacroTokenInfoService` behind `MacroTokenInfoServices`, retaining the
semantic-model entry points in a C# host partial. Keep cached fragment lookup and
source-local symbol creation in the host adapter; share token normalization,
provider fallback, classification, authored-span matching and cancellation rules.
The C# contracts run unchanged against both implementations and cover metadata
precedence/filtering, optional provider failures, keyword fallback, local-symbol
lookup, explicit symbol precedence, alternate resolution contexts and cancellation.

Fix cancellation after expansion-provided token metadata in both sources. The
Raven fragment-local cases also exposed invalid CLI null storage in a synthesized
nullable TextSpan guard. Correct the literal emitter to use its bound type when
no converted type is present; retain the direct Raven lookup expression. The
emitter has not yet been ported. The portable native backend's nullable-value
storage gap is recorded in the CLI bridge documentation.

Validation: 11 macro and 13 nullable baseline cases; net10.0/net11.0 core builds;
2,659 C# parity cases; all 18 shared token-info contracts against the emitted Raven
component; 62 focused/adjacent tests including four nullable equality closure
cases. The original Raven component crashed in fragment-local lookup before the
emitter fix and now passes. Formatting and diff checks pass. Evidence is under
`artifacts/compiler-port/macro-token-info`; native neoCLR execution is not claimed.
The immutable full-port integration run at `983b1021e` remains active and predates
this slice. Next: embedded-language projection and signature-help host boundaries.

## Macro completion and completion-value API

Port `MacroCompletionService` using the existing `MacroToolingServices` boundary.
Keep semantic-model entry points in the C# host partial; the translated core owns
position checks, provider invocation, span mapping, filtering, deduplication and
ordering. Completion does not request macro expansion. Preserve the distinction
between an unavailable provider (not handled) and an available provider returning
empty results or failing (handled), while requested cancellation propagates.

Port the required `CompletionItem` value API as `open record class`, matching the
unsealed C# record rather than narrowing inheritance. Shared C# tests derive a
record from each implementation and check copy, init-only metadata, equality and
hash behavior. Service contracts cover inclusive body boundaries, authored versus
body-relative spans, optional symbol/documentation/cursor metadata, null and
out-of-body entries, duplicate records, deterministic case ordering, unavailable
capabilities, empty results, provider failures and cancellation.

Validation: three focused baseline tests; net10.0/net11.0 C# core builds; 2,641
C# parity cases; all 16 completion contracts against the emitted Raven component;
and 20 adjacent contracts/editor tests, including incomplete markup completion
through the semantic-model host. No language-rule change was needed. Logs and the
isolated component harness are under `artifacts/compiler-port/macro-completion`.
Both implementations executed on modern .NET; native neoCLR execution and full
compiler-port parity remain separate validation work.

## Macro fragment-region discovery

Port `MacroFragmentRegionService` behind `MacroToolingServices`, preserving the
existing semantic-model entry points in the C# host partial. The host owns macro
resolution, token-context construction and expansion-cache access; the shared
core owns capability selection, provider execution, region filtering and sorting,
and cancellation/error behavior. Keep direct fragment-provider precedence over
expansion metadata and return initialized empty arrays for unavailable capabilities.

Shared C# contracts exercise real token contexts with injected host dependencies:
provider precedence, null filtering and ordering, metadata fallback, unresolved
and unsupported invocations, empty/default results, isolated failures and requested
cancellation. The initial focused host baseline passed eight tests; the updated
C# parity suite passes 2,625 tests and 24 adjacent host/contract tests pass.
All 12 contracts pass against the emitted Raven implementation after correcting
bare rethrow in compiler commit `96a091cb5`. The discovery also led to stack
preservation fixes for suspending catch/finally paths and a metadata-context
correction for async state-machine attributes. The existing Raven
`ConstructedNamedTypeSymbol` cleanup rethrow now receives the same compiler fix;
no source workaround was introduced. See the stabilization record for the 84
focused/adjacent checks and 21 generator checks.

Evidence is under `artifacts/compiler-port/macro-fragment-regions` and
`artifacts/compiler-port/rethrow`. Full integration
continues separately from immutable snapshot `983b1021e`, which predates this slice.

## Full integration: source enum relational-pattern correction

The immutable `01ee6ded6` integration snapshot completed the required build and
C# parity, then failed during Raven assembly emission in
`TupleStorageLayout.Describe`. Reduce that failure to source-enum relational
patterns and fix the C# .NET emitter's construction-time comparer member lookup;
keep the translated Raven algorithm unchanged. The emitter itself is not yet
ported. See the stabilization record and CLI bridge notes for ownership and the
separate portable-backend limitation.

Validation: targeted core builds for net10.0/net11.0; four regression cases fail
before the fix; all 43 focused enum/constant/range/logical-pattern runtime cases,
373 pattern-suite cases and 2,608 C# parity cases pass afterward. Native execution
and completion of the full Raven integration remain unproven. Retain logs under
`artifacts/compiler-port/source-enum-patterns` and rerun integration from a fresh
immutable source snapshot containing this fix and the latest macro slices.

## Macro expansion execution and contextualization

Port the full `MacroExpansionService` core, including attached replacement
chaining, freestanding/token-body execution, parameter validation, reported
errors, cancellation, file-dependency merging, syntax-category validation,
member ordering and generated-syntax contextualization. `MacroExpansionServices`
extends resolution with context creation, type-argument resolution,
instrumentation and generated-tree registration. Existing C# entry points remain
in `MacroExpansionService.SemanticModel.cs`, backed by real compilation and
semantic-model services; no substitute semantic model is introduced.

Shared contracts discovered that red-node reference identity is not a valid
statement-position test: traversal and property access can return different
wrappers for the same immutable syntax. Both sources now compare green identity
and position, preserving valid statement and namespace-member expansion.
Raven's required local initializer is accommodated with the existing empty-result
sentinel in both sources; both execution branches replace it before use.

The shared tests cover execution context selection, registration control,
replacement chaining and sibling order, result categories and metadata,
diagnostic locations, failure unwrapping, cancellation identity, unresolved
invocations and empty-result immutability. Evidence is under
`artifacts/compiler-port/macro-expansion/`. Validation passes 14 shared contracts
against Raven, 2,608 C# parity tests, 207 adjacent macro tests and 24 macro runtime
tests. Core builds pass for net10.0 and net11.0. Component and runtime tests
execute on modern .NET; they do not qualify a native neoCLR macro host.

## Full integration checkpoint: snapshot `01ee6ded6`

The immutable full-source integration run completed unsuccessfully after reaching
emission of `TupleStorageLayout.Describe`. A relational pattern on the source
`SpecialType` enum enters `EmitCompare`, which calls `GetProperty` on
`Comparer<T>` while `T` is an unbaked source type. Reflection throws
`NotSupportedException` from `TypeBuilderInstantiation.GetPropertyImpl`.
The required build and C# parity stages passed; full Raven parity did not run.
The snapshot predates the subsequent macro slices. Preserve its logs and reduce
the source-enum comparison failure before launching a replacement integration
run. Evidence: `artifacts/compiler-port/integration-01ee6ded6/`.

## Macro semantic validation

Port `MacroSemanticValidator` and its narrow `MacroResolutionServices` contract.
The validator retains attached-target checks, freestanding carrier/body/argument
rules, local-macro deferral, ambiguity diagnostics and source locations. The C#
`Compilation` partial implements actual registry and local-symbol resolution;
no fake compilation or replacement symbol model is introduced. These services
separate validation from compilation ownership, not language semantics by target.

Both sources now report unsupported expression-header arguments at the expression
location instead of dereferencing an absent parenthesized argument list. Shared
C# contracts cover accepted/rejected forms, diagnostic IDs and spans, local
fallback/arity/context, silent validation and null guards. All 21 contracts pass
against the emitted Raven implementation; the C# parity suite passes 2,594 tests.
The combined enum/operator/macro regression run passes 254 tests. Compiler builds
pass for net10.0 and net11.0. Evidence: `artifacts/compiler-port/macro-validation/`.

This port exposed integer-zero enum conversion and native-integer constant gaps,
fixed in the preceding stabilization slice without a cast workaround in Raven.
The changed operator helper also passes 31 shared contracts against Raven under
`artifacts/compiler-port/native-enum-operators/`. The standalone harness uses
namespace-local aliases to ensure tests select translated types rather than the
preserved reference assembly's types. These are component parity results on .NET,
not completion of the full compiler integration build or native neoCLR execution.

## Macro registration and name resolution

`MacroRegistry` now has a Raven implementation of registration, diagnostics,
loaded descriptors, namespace enumeration, scoped lookup and visible-name
enumeration. Core lookup takes syntax trees and an authored syntax context;
existing `Compilation` entry points remain as thin C# wrappers. Symbol creation
stays in `MacroRegistry.Compilation.cs` with real compilation namespace/type
services, and a nullable failure output annotated with `NotNullWhen(true)`.
No substitute symbol host is introduced or claimed as ported.

The registry retains reference identity. `LoadedAttachedMacro` and
`LoadedFreestandingMacro` remain readonly record structs with their value
contracts in both sources. Registration preserves provider definition identity,
method-to-executor adaptation, separate application-kind dictionaries and
first-registration retention on duplicates. Lookup preserves exact case,
scoped/deduplicated aliases, qualified-name bypass, attached-only suffix
matching, ambiguity and import visibility. Iterator enumeration retains the
existing order and descriptor identity.

Shared contracts cover those behaviors, namespace/current/global imports,
provider failures and diagnostic codes, and loaded-record equality/hash
consistency. Validation passes all 17 shared contracts against emitted Raven,
all 2,569 C# parity tests, 98 focused/adjacent tests after the 81-test baseline,
and both compiler-core framework builds. The first translation used C#'s
`yield return` spelling; correcting it to Raven's existing `yield` form required
no language change. Evidence: `artifacts/compiler-port/macro-registry/`.
Compilation symbol synthesis remains unported; these component contracts do not
establish full compiler or native neoCLR execution parity.

## Macro reference loading and snapshots

`MacroReference` is translated in full, including constructor delegation, lazy
immutable snapshots, content-keyed weak export caches, image cloning, file and
assembly factories, dependency resolution, contract-version checks and
collectible load contexts. The reference, cache entry and load context retain
reference identity; nested export/snapshot data retains the C# record-class
semantics. Locks and lazy execution/publication preserve shared snapshot access.
The C# implementation remains the maintained bootstrap counterpart.

The port exposed and fixed two existing managed-loader bugs in both sources:
stale CLR path-cached images after atomic file replacement, and a null-reference
failure from an uninitialized dependency array for image-only references. See the
[stabilization entry](syntactic-and-semantic-stabilization.md#macro-loader-image-freshness-and-missing-dependencies-2026-11-13)
for the observable `Assembly.Location` change and preserved provenance contract.

Shared C# tests exercise direct-reference identity, concurrent lazy publication,
image copying, loaded-assembly snapshots, file-cache type reuse with fresh
instances, atomic plugin/dependency replacement, adjacent and explicit dependency
loading, collectible contexts and eager/lazy failure boundaries. Evidence:
`artifacts/compiler-port/macro-reference/`. The preceding 62-test export/reference
run provides the pre-port baseline on the unchanged C# loader. Final validation
passes all nine shared contracts against emitted Raven, all 2,552 C# parity tests,
54 focused/reference-loading tests and both compiler-core framework builds.
Both regression scenarios failed in C# and Raven before their shared fixes.
Validation is modern .NET host execution; native neoCLR and full Raven assembly
integration are not established by this source-group run.

## Macro export discovery and construction

`MacroReference` delegates export selection, validation and provider construction
to `MacroExportDiscovery`, now implemented in C# and Raven. Assembly loading,
weak caching, lazy snapshots and load-context ownership remain in `MacroReference`
and are now ported in the reference-loading slice above. The extracted static policy retains
explicit-marker ordering and deduplication, rejection of mixed manifests and
foreign/invalid exports, bare-marker public-type filtering, and unmarked
assembly discovery. Provider instances retain reference identity; construction
creates fresh instances and unwraps nested invocation exceptions to preserve
the original failure as the inner exception.

The loader already accepted non-public parameterless constructors. Its error
wording and authoring documentation incorrectly said public; both now describe
the existing behavior, locked by shared tests. No constructor policy changed.
Reflection.Emit fixtures exercise actual assembly markers and exported types;
their assembly-name resolver is scoped and removed after each test. These
fixtures require non-collectible dynamic assemblies for CLR attribute Type
argument resolution, and are explicitly classified as .NET tests. This does
not alter the production collectible load context.

Validation passes all 17 shared contracts against emitted Raven, all 2,543 C#
parity tests and 62 focused/reference-loading tests after the 45-test baseline.
Both compiler-core framework builds pass. Initial failures were isolated to the
dynamic test fixture's module reuse and attribute-type resolution; no compiler
workaround was introduced. Evidence:
`artifacts/compiler-port/macro-export-discovery/`. Native neoCLR execution and
full Raven assembly integration remain unproven by these component results.

## Macro definition facts

`MacroFacts` is translated in full: normalized descriptors, argument capability,
carrier/body precedence, application and legacy kind classification, invocation
positions, attachment targets and parameter projection. It uses the previously
ported macro interfaces, attributes, descriptors and method reflection helpers.
The static helper has no value-object identity to change. C# retains the same
implementation, with explicit nonnull assertions for successful method lookup
whose Boolean result is stored before use.

The Raven translation uses conditional bindings for captures and `match` for
source-category and target alternatives. It preserves property evaluation order,
type-attribute precedence over method attributes, explicit properties over
inferred defaults, invocation-parameter sorting for erased executors, reflected
default values, and failure outputs/exceptions for invalid definitions.

Shared tests exercise the actual normalized descriptors and definition identity,
reflected/default/injected parameters, declaration and token carriers, attribute
and property precedence, executor ordering and target fallback, null guards and
invalid definitions. All seven contracts pass against emitted Raven, all 2,526
C# parity tests pass, and 74 focused/adjacent tests pass after the 45-test macro
reference baseline. Both compiler-core framework builds pass. No compiler
behavior change was required; standalone test aliases distinguish duplicated
enums from the preserved reference assembly. Evidence:
`artifacts/compiler-port/macro-facts/`. These are modern .NET component results,
not a full Raven assembly or native neoCLR execution claim.

## Macro parameter role facts

`MacroParameterRoleFacts` now has a Raven translation of its reflection and
symbol classifiers, context-kind checks, attached-target checks, expression
facade detection and lowered type names. Exact namespace matching, base-type
walks, interface recognition and category precedence are retained. The static
helper has no data-object identity to modernize.

Compilation-dependent `TryResolveKnownType` is retained in a C# host partial;
its failed output is explicitly nullable with `NotNullWhen(true)`. The core
translation keeps existing symbol invariants explicit in both languages: named
types have an original definition and non-global namespaces have a parent.
These assertions preserve C# behavior rather than introducing fallback values
for malformed symbol graphs. Raven captures use `if let`, `while let` and
`let ... else`; Boolean type tests remain distinct.

Shared contracts cover reflected roles, symbol inheritance/interfaces, generic
facade arity, exact namespace names, context kinds and authored/default lowered
names. All 20 shared contracts pass against emitted Raven, all 2,519 C# parity
tests pass, and 133 adjacent macro tests pass after the 22-test discovery
baseline. Both compiler-core framework builds pass. The initial Raven compile
identified the explicit nullability assertions above; no new language rule or
compiler workaround was introduced. Evidence:
`artifacts/compiler-port/macro-parameter-roles/`. Host-dependent methods are not
claimed as ported merely because the core helper passes parity. Runtime evidence
is modern .NET, not native neoCLR execution.

## Method macro executor adapter

`MethodMacroExecutorAdapter` is translated in full, retaining reference identity
and its compiled expression-tree invoker. Named and positional argument lookup,
default values, conversion failures, injected contexts/token streams/declaration
nodes, result normalization, static and instance invocation, void results and
unwrapped invocation exceptions retain C# behavior. Raven uses `if let` for
branch-local captures and `let ... else` for the required argument binding;
Boolean pattern tests remain `is` expressions. The C# adapter is unchanged.

The port exposed a shared overload-resolution defect: normal-form `params`
arguments were omitted from specificity comparison. The compiler fix is recorded
in the [stabilization log](syntactic-and-semantic-stabilization.md#normal-form-params-overload-specificity-2026-11-13),
without inserting a cast workaround into Raven. The resolver itself remains in
C# until its dependency-ordered port.

Validation passes all six shared adapter contracts against the emitted Raven
source group and 2,499 C# parity tests. Both core framework builds pass. The
overload regressions validate both target configurations and execute on modern
.NET; neither native neoCLR execution nor a full Raven assembly integration pass
is claimed. Snapshot `01ee6ded6` remains in its separately monitored full build.
Evidence: `artifacts/compiler-port/method-macro-adapter/`.

## Caller information attribute validation

`CallerInfoAttributeFacts` and its precedence enum are translated in full.
`CallerInfoValidationServices` keeps canonical special types, standard conversion
classification and bound source attributes owned by compilation. The helper takes
a diagnostic bag rather than a concrete attribute binder. Compilation's explicit
adapter preserves `SourceSymbol.GetAttributesForUsageValidation()` and therefore
does not recursively request fully validated source attributes.

Shared contracts cover kind recognition and precedence (including first ties),
missing sinks, unrelated owners/attributes, required defaults, standard implicit
conversions with user-defined conversions excluded, overridden caller attributes,
and argument-expression sibling lookup for methods and indexers. Tests also check
diagnostic locations and service usage. The 44-case baseline passed; final
validation passes 59 C# tests and all 15 shared tests against Raven. Both core
framework builds pass. Initial fixture failures were missing type-display facts,
corrected in the shared fixture without changing compiler behavior. Evidence:
`artifacts/compiler-port/caller-info/`. Existing declaration tests compare .NET
behavior against C# and run the shared validation with the neoCLR target selected;
that is target-configuration validation, not native neoCLR execution.

Full integration remains pending beyond snapshot `9fd8a2bbf`. No RavenDoc generation
or native runtime execution is claimed.

## Conditional attribute semantics

`ConditionalAttributeFacts` is translated in full: condition discovery and
inheritance, case-sensitive defined-symbol matching, attribute omission based on
the declaration tree, and declaration validation. An internal `MethodOverrideInfo`
contract exposes already-resolved override identity; `SourceMethodSymbol` implements
it. This removes a concrete source-symbol dependency while preserving fallback
lookup for methods without that information. No binder service is stubbed.

The 24-case baseline passed; 32 C# conditional-facts/lowering/runtime cases passed
after the port, including eight new shared contracts. Raven emission initially
succeeded but all eight contracts failed with invalid programs in list-pattern
code. The reduced emitter/parser fixes are committed separately in `ec4ad519f`.
After rebuilding, all eight identical shared C# tests pass against Raven. Combined
validation with adjacent pattern/parser tests passes 177 C# cases. Evidence:
`artifacts/compiler-port/conditional-facts/`, `value-collection-patterns/` and
`let-else-whole/`. No workaround was added to the ported language source.

Full integration is pending beyond snapshot `9fd8a2bbf`; validation targets modern
.NET, without native neoCLR execution or RavenDoc generation.

## Reflected attribute import

`PEAttributeDataFactory` is translated in full behind the internal
`ReflectionAttributeTypeProvider` contract. `ReflectionTypeLoader` implements the
two required type-resolution operations, so the factory no longer reaches through
the loader to the full compilation. Reflection metadata resolution remains owned
by that importer; no source binder or target service is stubbed.

Shared C# tests use real reflected custom attributes and cover primitive, array,
Type-valued, null and named arguments, missing/error metadata lookup fallback,
missing constructors and arity selection. These tests are marked `Target=DotNet`
because they exercise reflection metadata, even though both compiler implementations
run the same test source. The 39-case C# baseline passed; final validation passed
44 C# tests and the same 5 shared cases against the emitted Raven factory. Core
builds passed for net10.0 and net11.0.
Evidence: `artifacts/compiler-port/pe-attributes/`.

The follow-up stabilization pass exposed five failing cases in constructor-by-arity
selection and primitive classification of reflected enum values. Both implementations
now match declared metadata parameter types (including object parameters with boxed
values), reject unmatched/unresolvable signatures, and retain enum constant kind in
scalar, array and named arguments. Validation passes 67 C# tests and all 10 shared
factory cases against Raven; both core framework builds pass. Evidence:
`artifacts/compiler-port/pe-attribute-semantics/`. Full integration of this slice is
pending beyond snapshot `9fd8a2bbf`; no native neoCLR execution or RavenDoc generation
is claimed.

## Full parity checkpoint through attribute data construction

Snapshot `9fd8a2bbf49b7f6afbbffba896928213c9228899` completed full parity:
**1,904 C# tests and 1,968 Raven tests passed** on modern .NET. The Raven build
completed in approximately 55 minutes with zero errors. This checkpoint covers
attribute data construction and its bitwise constant corrections, plus the prior
optimizer and lowering trace slices. It excludes later reflected attribute,
conditional attribute, caller information and general attribute usage ports.

The initial test invocation picked up newer shared test entries while the compiler
build was running, and failed to compile against the older assembly. The successful
rerun uses the shared test manifest from the recorded snapshot, without rebuilding
or changing that assembly. Evidence, snapshot manifest and test inventory:
`artifacts/compiler-port/attribute-integration/`. No RavenDoc generation or native
neoCLR execution is claimed.

## Full parity checkpoint through Boolean optimization

Snapshot `cbd0f4051e2ec131f39bd1c7476eaf70c08dc832` completed full parity:
**1,801 C# tests and 1,865 Raven tests passed** on modern .NET. The Raven compiler
build completed in approximately 65 minutes. Its test inventory includes the
Boolean optimizer contracts and excludes subsequent unreachable-optimizer,
lowering-trace and attribute-factory contracts; this checkpoint does not validate
those newer slices. Evidence and frozen test inventory:
`artifacts/compiler-port/optimizer-integration/`. Both processes exited zero.
Documentation generation was disabled; no native neoCLR execution is claimed.

## Attribute data construction

`AttributeDataFactory` is translated in full, including literal/conversion/type
constants, arrays, constant and enum fields, bitwise folding, positional arguments
and typed property/field initializer arguments. Raven matches use explicit default
arms to preserve the C# switch's unsupported-expression behavior. Both versions
use pattern dispatch for named initializer members. No binder stub is introduced.

Validation: 39 adjacent C# baseline tests passed; final validation passed 48 C#
tests and the same 9 new shared contracts against the emitted Raven factory.
Core C# builds passed for net10.0 and net11.0. The isolated harness grants friend
access only on its local preserved Raven reference copy so C# tests can construct
internal bound nodes; production visibility remains unchanged. Evidence:
`artifacts/compiler-port/attribute-data/`. Full integration is pending beyond the
completed `cbd0f4051` snapshot; no native neoCLR execution or RavenDoc generation.

The subsequent storage-width stabilization pass found 27 failures in 39 new
boundary cases. Both implementations now preserve Boolean and all eight integral
storage widths, including enum storage and UInt64 high bits. The complete 48-case
shared factory suite passes against Raven; 105 C# factory/adjacent binding and
emission tests pass, and both C# framework builds succeed. Evidence:
`artifacts/compiler-port/attribute-bitwise/`.

## Source documentation collection

`DocumentationCommentUtilities` is translated in full as a prerequisite for
source-symbol declaration services. It retains declaration order, each syntax
tree's documentation format, whitespace-separated comment merging, ordinary
comment boundaries and the first declaration's format for merged documentation.
Both overloads now explicitly annotate the existing nullable syntax input in C#
and Raven. No binding or source-symbol service is stubbed to enable this slice.

Six shared C# cases cover absent syntax/documentation, both collection overloads,
trivia order and boundaries, empty declarations, per-tree formats and merging.
The pre-change baseline passed 40 C# tests. Final validation passed 46 C# tests
(including those 40 adjacent cases) and the same 6 new shared tests against the
emitted Raven helper. An initial dependency build failed copying a disabled XML
documentation output; the final test run used already-built dependencies.
Evidence is in `artifacts/compiler-port/documentation-collection/`; full integration
of this slice is pending beyond the completed `cbd0f4051` snapshot. Validation uses
modern .NET only, without native neoCLR execution or RavenDoc generation.

## Lowering trace contracts and log

The complete lowering-trace component is translated: sink interface, concurrent
log and immutable entry. Both logs use primary constructors; Raven promotes the
private enabled flag with `private val`, while C# initializes its private readonly
field from the primary parameter. The parameterless overload remains enabled by
default, and named `isEnabled` construction is retained.

Trace entries are now sealed record classes in both implementations. Their
reference representation is preserved while equality follows normal C# record
rules over stored members. `ImmutableArray` retains its standard equality and
default/empty distinction; no deep sequence comparison is introduced. Entries use
positional primary constructors, with explicit `val` members in Raven. Constructor
parameter names now match the PascalCase properties; the properties have init-only
setters, and entries support positional deconstruction and record copying. The log
itself retains reference identity.

Shared C# tests cover entry state/equality, nullable equality, immutable-array
shape, constructor flags, explicit-interface visibility, FIFO snapshots,
duplicates, concurrent recording, positional deconstruction, init-only metadata
and non-mutating record copying. Existing source-lowering tests continue to
exercise real nested extension pipelines with these trace objects. Validation:
10 C# tests passed (8 shared contracts and 2 source-lowering cases); the same
8 shared contracts passed against the emitted Raven component on .NET 11.
C# core builds passed for net10.0 and net11.0, and Raven emission succeeded. Evidence:
`artifacts/compiler-port/lowering-trace/`. Full integration of this slice is
pending beyond the completed `cbd0f4051` snapshot. No native neoCLR execution or
RavenDoc generation is claimed.

## Ordered optimization pipeline

`BoundTreeOptimizer` is translated in full behind an internal
`BoundTreeOptimizationProvider` contract. The maintained C# source assembly
forwards its compilation's Release setting and selected-target operator types;
the shared pipeline no longer depends on the concrete source-assembly class.
The source assembly and compilation themselves remain later port dependencies.

Missing contexts and Debug/disabled contexts preserve the original root without
reading operator types or visiting children. Release runs pattern simplification,
Boolean simplification and control-flow selection in the existing order. The
shared contracts prove Boolean folding happens before branch selection and that
neither branch removal nor unreachable-code removal becomes active. The existing
C# source-compilation test continues to cover actual Debug/Release selection.
No target default or optimization policy changes.

Validation: the 82-case baseline passed. All six shared C# contracts pass
against the emitted Raven pipeline; final C# focused/adjacent validation passes
88 cases. Compiler builds pass for .NET 10 and .NET 11. Touched C# whitespace
formatting and diff checks pass. Evidence:
`artifacts/compiler-port/optimization-pipeline/`. Full parity of this
slice is pending beyond the completed `cbd0f4051` snapshot. Component validation is
on modern .NET, without native neoCLR execution or RavenDoc generation.

## Local branch optimizer

`BranchOptimizer` is translated in full. Its first pass inverts a conditional
branch over a goto; its reverse second pass removes gotos to the immediately
following label, including cascades of redundant gotos. The Raven loops preserve
the C# index advancement when a pair is consumed. Child blocks are rewritten
first, conditions retain their identity, and updated blocks preserve disposal
locals and scope flags.

Shared C# tests cover both conditional branch directions, distinct labels with
the same name, intervening statements, consecutive redundant gotos, recursive
blocks and empty/single/non-branch inputs. The implementation remains outside the
Release pipeline until scope-exit disposal semantics are accounted for. No C#
implementation change, syntax change or pipeline activation is part of the port.

Validation: the 11-case baseline passed. All nine shared C# contracts pass
against emitted Raven types; final C# focused/adjacent validation passes 20 cases.
A separate 44-case break/continue and control-flow diagnostic run also passes.
Touched C# whitespace formatting and diff checks pass. Evidence:
`artifacts/compiler-port/branch-optimizer/`. Full integration of this
slice is pending beyond the completed `cbd0f4051` snapshot. Component validation is
on modern .NET; no native neoCLR execution or RavenDoc generation is claimed.

## Conditional-call rewriter

`ConditionalCallRewriter` is translated in full, including generic root rewriting
and both invocation/conditional-access overrides. Omitted calls become unit
expressions before receiver, extension-receiver or argument traversal. A directly
wrapping conditional access is omitted as a whole, using the invocation's unit
type. Retained calls and other conditional-access shapes recurse normally.

Shared C# tests use argument sequences that throw if visited to prove early
omission. They also check retained call metadata, recursive child rewriting,
conditional-access type/receiver preservation and block scope/disposal metadata.
The existing conditional-attribute runtime tests exercise caller symbols and
observable receiver/argument side effects through the maintained C# compiler.
There is no change to conditional-method eligibility or pipeline ordering.

Validation: all 25 baseline cases passed; final C# focused/adjacent validation
passes 31 cases, including conditional-attribute runtime checks. All six shared
contracts pass against the emitted Raven rewriter. Whitespace formatting and
diff checks pass. Evidence: `artifacts/compiler-port/conditional-call/`. Full parity at the earlier
`cbd0f4051` snapshot does not cover this slice. Validation targets modern .NET;
no native neoCLR execution or RavenDoc generation is claimed.

## Element-type query

`TypeSymbolExtensions2.GetElementType` is translated using a Raven match and the
corresponding C# switch expression. Both implementations query array, pointer,
address and by-reference contracts, preserving the immediate element's identity.
Null and ordinary types return null; a nested shape is not recursively unwrapped.
The previously accepted null input is now explicitly nullable in both signatures.

The existing implementation rejected contract-based arrays and alternative
by-reference implementations. Three of the seven new shared contracts failed
before the change. The port removes those concrete-storage assumptions using the
existing `ArrayTypeSymbol` and `IByRefTypeInfo` contracts; it introduces no target
policy or syntax changes. The shared tests cover all four representations,
concrete by-reference storage, nested shapes and absent elements.

Validation: the 27-case baseline passed; the final C# focused/adjacent run
passes 34 cases. All seven shared C# tests pass against emitted Raven types.
Compiler builds pass on .NET 10 and .NET 11; touched C# whitespace formatting
and diff checks pass. Evidence is retained in
`artifacts/compiler-port/element-type/`. The earlier
running full-parity snapshot predates this slice. Native neoCLR execution and
RavenDoc generation are not part of this component validation.

## Block-local unreachable-code optimizer

`UnreachableCodeOptimizer` is translated in full, including the reference-identity
label map, work queue and nested transfer collector. It follows goto/conditional
branches and targeted break/continue transfers, retains source labels as possible
external entries, and preserves block disposal locals and scope flags. Children
are rewritten before the block-local analysis. It remains outside the Release
pipeline because resumable state-machine entry paths need further analysis.

The shared C# contracts cover terminal transfers, local and external targets,
conditional successors, cycles, source labels, nested transfers, same-named
labels with distinct identity, and empty/single/fully reachable blocks. These
checks preserve statement identity where appropriate without claiming that the
base rewriter preserves block identity when rebuilding a statement sequence.
Nullable target captures use typed `if let target: LabelSymbol` bindings, as
required by Raven’s documented pattern narrowing. The direct port exposed two
bootstrap defects, fixed separately: deeply nested type-builder discovery
(`4365386f1`) and constructed field-only property binding (`0959a857c`). The
source hierarchy and private storage are preserved without a port workaround.
No language policy changes were needed.

Validation: the nine-case pre-change baseline passed. All 13 shared C# contracts
pass against emitted Raven types. Final C# validation passes 119 focused/adjacent
cases and 124 record/primary-constructor cases. Compiler builds pass on .NET 10
and .NET 11; touched C# whitespace formatting and diff checks pass. Evidence:
`artifacts/compiler-port/unreachable-optimizer/`. The running full
parity snapshot `cbd0f4051` predates this slice; its result does not validate this
new source or its tests. Modern .NET component validation does not establish
native neoCLR execution. No RavenDoc generation.

## Boolean-expression optimizer

The complete `BooleanExpressionOptimizer` is translated. Both implementations
now accept the existing `OperatorTypeProvider` contract, removing the optimizer's
dependency on the full compilation without moving canonical type ownership out
of the selected target. Children are rewritten first. Built-in logical operators,
negation and Boolean literal comparisons retain their evaluation-order rules;
user-defined binary operators remain untouched.

Raven's strict null checking required two existing assumptions to be explicit:
the folded comparison uses its operator's non-null result type, and logical-not
lookup requires the already-typed Boolean operand. The C# source carries the same
changes. No syntax or target semantics changed; .NET remains the default.

The shared C# contracts cover all literal equality/inequality combinations, both
negation values, left short-circuit identities, retained left evaluation for
right literals, recursive rewriting and identity-conversion recognition.
Validation: the 25-case baseline passed before edits; the final C# focused and
adjacent run passes 54 cases, including Debug/Release side-effect execution. All
29 shared contracts pass against emitted Raven types. Compiler builds pass for
.NET 10 and .NET 11; whitespace formatting and diff checks pass. Evidence is
retained in `artifacts/compiler-port/boolean-optimizer/`.
Full parity at `cbd0f4051` now passes: 1,801 C# and 1,865 Raven tests.
Later slices require a newer integration checkpoint. Validation uses modern
.NET, with no native neoCLR execution or RavenDoc generation.

## Pattern optimizer and constant patterns

The complete `PatternOptimizer` is translated, using Raven match expressions for
conjunction simplification and conditional bindings for double negation and
left-discard alternatives. Both implementations rewrite children before applying
the same algebraic rules. Discard conjunctions retain the other pattern and its
designator. A discard on the right of an alternative does not erase evaluation
of the left pattern or its guards. No language rule or target policy changes.

The shared tests exposed the still-unported `BoundConstantPattern` dependency.
Its complete implementation is now translated too: literal-type and expression
constructors, explicit nullable storage, constant extraction through conversions
and field/member access, designator filtering and default visitor dispatch.
The port preserves both representations rather than substituting another pattern
kind in parity coverage.

Validation: the two existing optimizer cases and four constant-pattern runtime
cases passed before their respective translations. All nine shared C# contract
cases pass against the emitted Raven types on .NET 11. The final bootstrap suite
passes 234 partial/override/namespace/pattern cases and 91 constructor/record/union
cases. Compiler builds pass for .NET 10 and .NET 11, and the required generator
build passes with documentation generation disabled. The generated closed
hierarchy now admits the constant-pattern type. Evidence:
`artifacts/compiler-port/pattern-optimizer/`.

The port uncovered qualified `nameof`/initializer-scope and partial-header/
primary-constructor identity defects, fixed separately in `d765dff2d` and
`9ae6f8d41`; see the stabilization ledger. Full current-snapshot integration is
still pending. No native neoCLR execution or RavenDoc generation is claimed.

## Control-flow optimizer

`ControlFlowOptimizer` is translated in full, reusing the ported Boolean facts
and bound-tree rewriter. Literal conditions select expression/statement branches
and conditional gotos; parenthesized and identity-conversion wrappers retain the
same recognition rules. Unknown conditions and non-identity conversions remain
untouched. Eliminated statements become empty blocks without introducing scope.
The false conditional-expression case without an else retains the original node,
as in C#. Recursive rewriting happens before branch selection.

Validation: the six existing C# control-flow cases passed before translation.
The final C# focused/adjacent suite passes 37 cases, including Debug/Release
branch-and-loop execution; all 11 shared C# contract cases pass against the
emitted Raven optimizer on .NET 11. Whitespace formatting and diff checks pass.
Evidence: `artifacts/compiler-port/control-flow/`. Full integration of this
slice remains pending behind the completed `cb85b63c3` snapshot. No native neoCLR
execution or RavenDoc generation is claimed. No syntax or semantics changed.

## Implicit-return rewriter

`ImplicitReturnRewriter` is translated in full, including candidate eligibility,
trailing expressions, if/else branches and recursive bare conditionals. The port
retains the existing language eligibility rules. Both implementations preserve
`IntroduceILScope` when rebuilding a block; previously the new block silently
reverted to the constructor default. Disposal locals and original nodes remain
unchanged. The candidate output is nullable with `NotNullWhen(true)`, replacing
an intentional null hidden behind a non-nullable signature.

Validation: all 13 shared contract cases pass against the emitted Raven helper;
the C# focused/adjacent suite passes 68 cases. Compiler builds pass for .NET 10
and .NET 11. The tests cover eligibility, unchanged-node identity, recursive
branches, disposal locals and both scope flag values. Evidence is retained in
`artifacts/compiler-port/implicit-return/`. Full Raven integration of this slice
is pending; the completed integration run used the earlier `cb85b63c3` snapshot.
No native neoCLR execution or RavenDoc generation is claimed.

## Bound-tree rewriter

The handwritten `BoundTreeRewriter` is translated to Raven, including null
handling, category dispatch, lazy node lists, symbol dispatch, and collection
comprehension identity/update rules. `VisitSymbolList` carries the bootstrap fix
for unknown-length inputs: move full builders without copying, otherwise copy the
used elements. Null symbol slots and visit order are preserved.

`BoundNodeGenerator` retains C# output and now emits Raven rewriter overrides from
the same models and selected ported node set. The current generated inventory is
102 methods in each language, with no missing or extra methods. The Raven output
uses explicit local bindings, escaped parameter names, same-line braces and
separated declarations. Shared C# tests cover iterator inputs, identity,
parent updates, pattern dispatch and comprehension rewriting.

Validation: the 19-case baseline passed; all 25 final focused/adjacent C# cases
and all 11 shared cases against the emitted Raven implementation pass. The
required build succeeded with documentation generation disabled; compiler builds
also pass for .NET 10 and .NET 11. Generated method
inventory and formatting checks pass. Porting exposed the generic iterator state
ownership defect recorded in the stabilization log; correcting the bootstrap
allowed the direct lazy iterator translation to emit and execute. Evidence:
`artifacts/compiler-port/rewriter/`. The completed full integration at `cb85b63c3`
predates this slice. Modern .NET execution only, not native neoCLR validation.

## Integration checkpoint: factory and control-flow facts

The complete Raven parity project at `cb85b63c3` passed 1,779 tests on .NET 11;
the corresponding C# snapshot passed 1,715. The post-run inventory includes
bound factory, function compatibility and control-flow facts coverage, and
excludes the later rewriter and optimizer contracts. The extra 64 Raven cases
are implementation-specific bootstrap checks. Evidence and snapshot identity:
`artifacts/compiler-port/facts-integration/`. This is modern .NET validation;
no native neoCLR execution is claimed.

## Integration checkpoint: normalization and conditionals

The complete Raven parity project at `dd9f98346` passed 1,715 tests on .NET 11;
the corresponding C# run passed 1,651. The post-run inventory confirms coverage
through `BoundIfExpression` and excludes later function-expression, bound factory
and control-flow facts slices. Counts differ because the Raven project also has
implementation-specific bootstrap checks. Logs and inventory are under
`artifacts/compiler-port/inference-integration/`. No native runtime execution.

## Bound-node control-flow facts

`BoundNodeFacts.rvn` translates the complete C# helper: abrupt expression and
statement classification, initializer evaluation, constant match guards, and a
control-transfer walker that excludes nested function bodies. Evaluation order
and conservative classifications are unchanged, including short-circuit binary
operators and conditional access. The input of `IsAbruptExpression` is explicitly
nullable in both languages because static assignment operands can be absent.
Explicit non-null pattern bindings preserve Raven's stricter null semantics.

The legacy terminal-fault method is split into a C# partial and translated in the
matching Raven partial, consuming the runtime namespace provider contract. Other
`NeoClrCliCompatibility` methods and compilation/profile configuration are still
unported; the Raven partial retains the exact legacy `NeoCLR.CoreProbe` identity.
Shared C# contract tests cover both implementations and retain a separate neoCLR
target label for legacy fault recognition. These are .NET-hosted contract tests,
not native runtime execution.

Validation: the preceding 20-case baseline was green; the final focused C# suite
passes 44 cases and all 24 new shared cases pass against the emitted Raven slice.
The probe includes the production bound nodes, walker, helpers and target partial,
with existing Raven symbol contracts. Compiler build, whitespace formatting and
diff checks pass. Evidence: `artifacts/compiler-port/bound-node-facts/`. Full
integration at `dd9f98346` passed and predates this slice.

## Runtime namespace ownership dependency

The bound-node facts port needs legacy terminal-fault recognition without concrete
PE/source symbol dependencies. `ICliRuntimeNamespaceContainer` is now defined in
C# and Raven. C# source and PE providers implement the exact previous ownership
rules; the target classifier consumes the fact while retaining assembly, namespace
and signature policy. The general namespace-import marker remains separate.
This preparatory dependency enabled the facts/classifier port described above.
Source/PE providers still remain C#.

Validation: 15 baseline tests and 20 final focused C# tests passed on .NET 11,
including five new exact-marker/source-owner cases. The production Raven contract
emits successfully in an isolated probe. Whitespace formatting and diff checks
passed. Evidence is under `artifacts/compiler-port/bound-node-facts/`. The active
full integration run predates this slice; no native runtime execution is claimed.

## Complete bound-node factory

The Raven port contains all 70 `BoundNodeFactory` creation methods and all four
convenience methods. The factory now consumes `BoundNodeTypeProvider` rather than
concrete `Compilation`; both languages retain the same canonical unit, null and
error identities supplied by the compilation's selected target. The internal
provider remains private factory state and does not expose binding/cache services.

Porting the null-literal convenience method identified intentionally absent values
that were hidden by non-nullable annotations. Both sources now declare literal
values as `object?`, permit a missing static-property assignment left operand,
and remove null suppression from null-literal construction. Generated update
methods retain those nullable inputs. No runtime behavior or target default changes.

Validation: 44 C# baseline cases passed, followed by 51 focused/adjacent C# cases
and 18 shared factory/assignment cases against the emitted production Raven slice.
The source inventory confirms 74 methods in each implementation, with no missing
or extra methods. The required solution build succeeded with documentation
generation disabled, and generated nullable update signatures and whitespace
formatting were checked. The isolated probe compiles all production bound nodes
and helpers against existing Raven symbol contracts. Full integration at
`dd9f98346` excludes this later slice; modern .NET execution only.

## Bound function declaration statement

`BoundFunctionStatement.rvn` preserves the C# method-bearing declaration node.
The bound generator now supplies its Raven visitor dispatch and immutable update
method. Traversal treats the declaration as a leaf: a function body belongs to
its method's binding scope, not to this statement node. The inherited optional
`Symbol` remains absent, as in C#; the method is exposed through `Method`.

This completes the independent function statement/expression nodes. Unbound
function bookkeeping still depends on source-lambda declarations and is not
claimed by this slice.

Validation: 21 C# baseline cases passed, then 24 focused/adjacent C# cases and
21 shared function-node cases against the emitted Raven slice (three statement
cases and 18 expression cases). The required solution build succeeded with
`SKIP_RAVEN_DOCS=1`; generated visitor/update support and whitespace formatting
were checked. Full integration at `dd9f98346` excludes this slice. Tests executed
on modern .NET; native neoCLR execution is not claimed.

## Bound symbol-information helper

`BoundExpressionExtensions.rvn` translates the complete expression/statement
symbol-information helper and binding-reason conversion table. Error candidates
remain available even when no successful symbol is published; absent candidate
arrays fall back to the known symbol. Method groups preserve `MemberGroup` while
delegate creation reports its selected method, and both retain the candidate set.
Ordinary failed expressions preserve their public candidate reason. Unknown
internal reasons retain the existing argument exception.

Both sources explicitly permit an intentionally absent expression symbol when
constructing `SymbolInfo`; the C# port cleanup removes an unnecessary null-forgiving
operator without changing behavior.

The translation exposed static-call candidate filtering and metadata extension
classification defects, fixed separately in `8ab3963ac`; see the
[stabilization record](syntactic-and-semantic-stabilization.md#static-projection-calls-discovered-during-porting-2026-11-12).
The Raven code retains inferred static-lambda parameter types after those fixes.

Validation: nine baseline C# callable/leaf cases passed; 21 focused/adjacent C#
cases and all 12 shared symbol-information cases against the emitted production
Raven slice passed. The targeted C# compiler build and whitespace formatting
completed. The Raven probe includes the production helper, `SymbolInfo`, bound
nodes and dependencies against existing Raven symbol contracts. Its final emit
and test run use both compiler fixes. Full integration at `dd9f98346` excludes
this later slice. Modern .NET execution only; no native execution is claimed.

## Bound function compatibility port

`BoundFunctionExpression.rvn` now contains the complete delegate compatibility
algorithm: target/candidate validation, arity and ref-kind checks, recursive
parameter and return-type mappings, conflicting-substitution rejection, implicit
conversion checks, and reconstruction of generic named, array, nullable,
by-reference and address types. It consumes `FunctionExpressionServices` rather
than concrete compilation. The translation preserves the existing compatibility
rules, including the no-candidate arity fallback. Recursive C# local helpers are
private static Raven methods; explicit empty fallback match arms preserve switch
fall-through. No source-lambda or binder implementation is substituted or stubbed.

The port includes body traversal, generated visitor dispatch and immutable node
updates. New shared C# contract tests exercise the algorithm with service-backed
symbol fixtures so the same assertions can run against either implementation.
Validation: the preceding service-boundary baseline passed 73 C# lambda/delegate
cases. This slice passed 44 C# focused/adjacent cases and all 18 shared function
contract cases against the emitted production Raven slice. The required solution
build succeeded with documentation generation disabled. The probe includes the
production bound nodes, normalization and wrapper implementations; imported Raven
symbol contracts preserve assembly identity. The full integration run started at
`dd9f98346` excludes this slice. Execution was modern .NET only; no native neoCLR
execution or full compiler self-hosting is claimed.

## Function-expression service boundary

Delegate compatibility in `BoundFunctionExpression` now depends on the internal
`FunctionExpressionServices` contract instead of concrete `Compilation`.
Matching contracts exist in C# and Raven. Compilation supplies conversion
classification and array construction through its existing implementations;
compatibility, substitutions, wrapper reconstruction and candidate selection
remain owned by the bound node. User-defined conversions remain enabled, and
array rank and fixed-length metadata are forwarded unchanged.

This removes the compilation dependency for the next complete bound-function
port. It does not claim that bound functions, source lambdas or compilation
itself are already ported. The contract does not select a runtime: existing
target-aware compilation services retain that responsibility, with .NET default.

Validation: all 73 focused lambda inference and delegate declaration cases passed
before and after the boundary change. The C# compiler and dependent test projects
rebuilt successfully; the production Raven contract emitted successfully against
the existing Raven symbol API. This is contract compilation plus C# semantic
validation, not execution of a ported bound-function algorithm. The full Raven
integration run started at `dd9f98346` excludes this subsequent slice.

## Conditional expression bound node

`BoundIfExpression.rvn` preserves the C# node's branch-type selection, including
missing or untyped branches and complete common-type inference for distinct
branch types. Its walker visits the condition, then branch and optional else
branch in order. The bound generator supplies visitor dispatch and immutable
`Update` behavior for both implementations.

Validation: the pre-change focused baseline passed 31 C# cases. The required
solution build succeeded with documentation generation disabled; 63 focused and
adjacent C# cases and all seven shared conditional-expression cases against the
emitted Raven slice passed. The complete C# parity project passed 1,651 cases.
The isolated Raven slice includes production bound nodes and the complete
normalization helper, with existing Raven symbol contracts as dependencies.
Full Raven integration for this snapshot remains pending. All execution was on
modern .NET; this does not establish native neoCLR execution.

## Complete type normalization and common-type inference

`TypeSymbolNormalization.rvn` now implements the complete C# helper: address and
literal normalization, candidate deduplication, nullable collapse and not-null
constraint diagnostics, nominal base/interface inference, object/error fallback,
union-case argument projection and compatible constructed-union merging. The
translation retains each fallback algorithm rather than substituting a smaller
inference rule. Both languages explicitly annotate successful nullable outputs;
constraint flags compare against `None`. The lambda emitter fix below is necessary
for the nested predicates used in common-interface selection.

Validation: the 37 existing C# inference/interface cases passed before editing;
56 C# focused/adjacent cases and all 19 new shared contract cases against Raven
passed afterward. Coverage includes operand order, most-specific versus ambiguous
interfaces, non-named operands, nullable references/values, literals/addresses,
constraint diagnostics, union aliases and nested cases, source mapping versus
imported-name projection, partial generic merging and conflicting arguments.
The isolated Raven probe emits the production helper and its real recently ported
symbol/nullability dependencies, using the integrated Raven symbol interfaces and
comparer to preserve assembly identity. No stubs or alternate inference paths are
used. Full integration of this slice remains pending; no native execution is claimed.

## Nested lambda capture stabilization

The full common-type inference translation exposed incorrect .NET emission of
nested lambda parameter captures: `candidates.Where(candidate =>
values.Any(value => value == candidate))` read a default-valued field instead of
the outer invocation's parameter. Binding selected the correct symbol. The CLI
emitter now gives captured lambda parameters/locals their own activation frame,
links enclosing environments, preserves explicit lexical frame selection, and
projects enclosing generic parameters onto the frame. The emitter is not yet
ported; this C# fix stabilizes compilation of the Raven source without changing
its inference algorithm. See the runtime-contract capture-frame note.

Validation: 30-test pre-change baseline, four failing reproductions, then 90
passing closure/local-function tests and 12 passing lambda/iterator cases,
including an additional mutable-local lifetime regression. All execution was
modern .NET; neoCLR's separate native capture path was reviewed, not executed.

## Operator integration checkpoint

The full run started at `a0942a299` finished with 1,620 Raven parity tests passing;
its C# counterpart passed 1,556 cases. The emitted test inventory includes the
operator expression contracts and excludes the later nullable-wrapper, literal,
union-discovery/projection and normalization contract suites. This is a verified
checkpoint for that source snapshot, not full validation of subsequent slices.
Logs and the test inventory are under
`artifacts/compiler-port/operator-integration/` in the porting worktree.

## Union projection contract and port

Declaration-owned case parameter mappings now sit behind the internal
`UnionCaseTypeParameterMapping` contract. The source implementation retains its
immutable dictionary; inference, conversion, semantic-query and pattern callers
retain their existing mapping/fallback behavior. `UnionFacts.Projection` is
ported in full to Raven, including rebound-parameter ordinal lookup,
original-definition providers, imported-name fallback, identity-first argument
lookup, bounds checks, and failure output semantics. Intentional null results are
annotated in both languages.

Validation builds on the preceding 189-case union baseline and 198-case
post-extraction run. All 211 C# focused/adjacent cases and three .NET generic-union
runtime tests passed after this change. Twelve new shared C# projection cases
also passed against the production Raven partial, emitted with its provider
contract against the prior integrated Raven assembly. No native neoCLR execution
is claimed. Full integration remains pending; its running snapshot predates this
slice. Full type normalization/common-type inference is the next dependency to
port; other `UnionFacts` helpers remain C#-only for now.

## Generic-declaration recovery stabilization

Porting union diagnostic helpers exposed an invalid-source crash: an unescaped
`union` identifier led recovery into malformed type parameters. The reduced case
`class C<T + + U> {}` produced a separated list with count three but only two
parameter nodes; `InitializeTypeParameters` then failed in `MoveToImmutable`.
Both C# and Raven parsers now retain a missing parameter node and attach the
unexpected token as skipped trivia. This preserves source text and list shape
at the parser boundary instead of compensating for corrupt syntax in binding.

Validation: the existing 43 C# type-parser cases passed before editing. All four
new shared recovery cases failed before the fix. Afterward, 60 C# parser/generic
semantic cases passed, including four compilation-level no-crash regressions;
all 47 shared type-parser/recovery cases passed against the emitted production
Raven parser. The isolated Raven harness uses the prior integrated Raven assembly
for dependencies and an artifact-only friend attribute for C# test access.
Full integration remains pending and the running snapshot predates this fix.
This target-independent recovery fix changes no accepted syntax, TextMate rules,
or target policy; native neoCLR execution was not tested.

## Union discovery and diagnostic names

The interface-based portion of `UnionSymbolExtensions` is now a matching C#/
Raven partial: union and case discovery, constructed-definition fallback, case
names with generic arguments, and namespace disambiguation. Both implementations
retain classification-flag checks and diagnostic display rules. Namespace walking
explicitly permits a null parent in detached symbol graphs.

Validation: 189 existing C# union-suite cases passed before extraction; nine new
shared C# contract cases passed against each implementation on modern .NET.
After extraction, all 198 C# focused/adjacent cases passed.
The Raven slice emits the production partial against the preceding integrated
Raven assembly. Full integration is still pending; the running operator integration
snapshot predates this slice. No native neoCLR execution is claimed.

Case lookup, generic projection and carrier-constructor substitution remain in the
C# portion until their source/imported/constructed-symbol dependencies are ported
or represented by explicit contracts. Full common-type inference is still pending.

## Layout and translation policy

- `src/Raven.CodeAnalysis` remains the C# compiler.
- `src/Raven.CodeAnalysis.Raven` contains the Raven translation, preserving the
  `Raven.CodeAnalysis` namespaces and public type names. Its distinct assembly
  name permits separate test consumers during the partial port. It is not yet a
  replacement compiler assembly and is not referenced by production compiler code.
- `test/CompilerParity/CSharp` and `test/CompilerParity/Raven` are C# xUnit projects.
  Both link the same test sources through `test/CompilerParity/SharedTests.props`.
  They reference the respective implementation directly; tests do not substitute
  C# types or run Raven behavior through the C# implementation.

When Raven and C# have equivalent constructs, use C# semantics as the default.
Record deliberate Raven differences and cover them in tests. If a direct port
reveals an unexpected difference, reduce it to a regression test and fix the
compiler before adopting a workaround in the port.

Translate members and algorithms one-to-one where possible. Retain ordinary .NET
interfaces, exceptions, value semantics and public signatures. Use necessary Raven
syntax (`init`, `func`, `val`, `self`, interpolation and extension declarations)
without using the translation as an opportunity for broad API redesign. Prefer a
`match` when selecting among types or values of one expression. Use a match
expression to compute a value, a match statement to perform actions, and
`when` for a condition on a particular arm. Preserve arm order and keep
independent checks separate when several may apply. Raven
members are public by default: omit redundant `public`, explicitly mark private
implementation details, and preserve restricted and top-level type accessibility.
Apply this convention while porting, including to the existing translated files. The
explicitly approved exception is `LinePositionSpan`: both codebases now use a
positional record struct with init-only coordinates, value equality, deconstruction
and copy/with support. C# uses `readonly record struct`; Raven uses its immutable
positional record properties. Constructor parameter names become `Start` and
`End`, matching the properties. Other bounded value-object cleanups are permitted when shared tests establish
preserved or improved semantics. `LinePosition` remains a struct for now: its
negative-coordinate validation and ordering must survive any record conversion. Raven's `while`
spells the indexed loop in `TextUtils`; it preserves the original control flow.
Raven classes are non-inheritable by default; omit C# `sealed` rather than copying
it, since Raven's `sealed` declares an abstract closed hierarchy.

A source translation that fails to express intended behavior is a compiler
workload: reduce it, classify syntax/semantic/API/emission/runtime ownership, and
fix the compiler with a focused C# regression. Do not encode compensating source
workarounds. Carry shared fixes into already-ported components, and record a
requirement when the owning component has not yet been ported.

The independent generator support port lives in `tools/NodesShared.Raven`, beside
`tools/NodesShared`. Its C# parity projects are under `test/GeneratorParity` and
run with `scripts/test-generator-parity.sh`; they remain separate from compiler
component parity.

Author direction, 2026-11-02: when the symbol interfaces are ported, remove their
`I` prefixes in both C# and Raven. Keep them as interfaces, update consumers and
generators together, and resolve collisions with concrete classes by naming their
implementation roles explicitly. This is an intentional API naming departure;
it is scheduled for the symbol component rather than the syntax-runtime slice.
See the [symbol naming policy](bootstrap-procedure.md#symbol-interface-naming-during-the-symbol-port).

## Component map

Raven sources preserve the corresponding C# namespace and relative directory.
Text sources correspond by basename under `src/Raven.CodeAnalysis/Text/`;
lexer input lives under `Syntax/InternalSyntax/Parser/`.

| Component | Shared C# coverage |
| --- | --- |
| `TextSpan` | Existing `Syntax/TextSpanTests.cs`; `Text/TextCoordinateContractTests.cs` |
| `TextSpanExtensions` | `Text/TextCoordinateContractTests.cs`, including direct C# static and extension calls |
| `LinePosition` | Existing `Text/LinePositionTests.cs`; `Text/TextCoordinateContractTests.cs` |
| `LinePositionSpan`, `FileLinePositionSpan` | `Text/TextCoordinateContractTests.cs`, `Text/TextValueRecordTests.cs` |
| `TextChange`, `TextChangeRange` | `Text/TextValueRecordTests.cs` |
| `TextUtils` | `Text/TextUtilsTests.cs`, including mixed line endings, UTF-16 positions and named tuple access from C# |
| `SourceText`, `TextLine`, `TextLineCollection` | Existing `Text/SourceTextTests.cs`, plus `Text/SourceTextIOTests.cs` for encoding/disposal, checksums and generic/non-generic enumeration |
| `AnsiColor`, `AnsiExtensions` | `Text/AnsiExtensionsTests.cs`, including SGR values, extended color sequences, incomplete escapes and C# static/extension calls |
| `SeekableTextSource` | `Syntax/Parser/SeekableTextSourceTests.cs`, including bounded retention, lookahead, checkpoints, absolute offsets, EOF and constructor invariants |
| `DiagnosticSeverity`, `DiagnosticDescriptor`, `LocalizableString`/literal/resource implementations, `DiagnosticInfo` | Shared `Diagnostics/DiagnosticPrimitiveTests.cs` |
| `CompilerDiagnostics` | Shared catalog lookup/cache checks and cross-assembly descriptor-field parity |
| `SyntaxFacts` | Shared string decoding, identifier escaping and keyword tests; exhaustive cross-assembly kind classification, token text, precedence and UTF-16 identifier classification |
| `SyntaxKind`, `Token`, `GraphemeLiteralValue`, `EncodedStringLiteralValue` | Cross-assembly generated-kind identity check; shared `Syntax/Parser/TokenValueTests.cs` |
| `Lexer`, `LexerFlags`, `ILexer`, `IMacroBodyScanner` | Shared `Syntax/Parser/LexerTests.cs`, including literals, lookahead, diagnostics and conditional checkpoint restoration |

The original tests retain their assertions. Added behavioral tests are shared by
both implementations and remain in the main compiler test project too. Shared
traits describe target-independent contracts. The parity projects currently run
on .NET 11 only; their implementation identity test is explicitly .NET-specific.
Implementation identity is recorded in assembly metadata, project/test-result
names and a runtime assertion about the assembly defining the ported types.

## Running parity

From the repository root:

```sh
scripts/test-compiler-parity.sh
```

The script builds the C# compiler from the current checkout, with
`UseRavenCoreReference=false` to avoid requiring a Raven-built Core to build the
seed. It passes that exact repository compiler path to the Raven project and uses
the repository's `Raven.Language.targets`, not an installed Raven SDK. This first
component set needs only .NET APIs and uses `RavenEmitCoreTypesOnly=true`.

Results and provenance are written under `artifacts/compiler-parity/` (override
with `RAVEN_PARITY_RESULTS_DIR`). The record includes checkout revision, dirty
paths, SDK version and compiler/implementation hashes, with separate TRX results.
These are local development evidence, not immutable bootstrap seed artifacts; a
qualified milestone must retain its source diff and complete dependency closure
as described in the bootstrap procedure.

## Porting ledger

| ID | Reproduction and expected contract | Classification / owner | Corrections and regression | Status |
| --- | --- | --- | --- | --- |
| PORT-001 | `new TextSpan(int.MaxValue, 1)` wrapped `End` negative. A valid span must have nonnegative coordinates and an `End` representable by `int`. | Shared existing API defect; `TextSpan` constructor | Reject `length > int.MaxValue - start` in both C# and Raven. Shared tests reject three overflowing inputs and accept maximum valid ends. Both implementations failed the three new rejection cases before the fix. | Fixed in both sources; parity validation recorded below. |
| PORT-002 | The faithful overflow guard's `int.MaxValue` reported RAV0500. Concrete-type lookup must select the public constant, excluding explicit interface implementations. | Existing CLI metadata-import defect; PE method/property/event symbols | Retain constructed generic interface names and include static members when resolving explicit implementations. Five reduced C# tests failed before the fix; the unchanged Raven guard is the retained port workload. | C# import fix implemented; metadata import has not yet been ported, so carry this correction and its regressions when that component is translated. |
| PORT-003 | A public `List<int>` result from the Raven library caused C# CS0012 requiring `System.Private.CoreLib`. Public APIs must be consumable with the selected framework reference assemblies. | Existing .NET emitted-type-scope defect; final PE normalization | Resolve retained collection/monitor type scopes from selected semantic declarations, distinguishing `System.Collections` owners from `System.Runtime` interfaces. Retain a C# consumer compilation and runtime collection test plus the unchanged `TextUtils` port. | C# backend correction implemented; carry it when the backend is ported. |
| PORT-004 | `StreamReader(stream, encoding)` tied with a longer overload needing defaults. Equivalent supplied parameters should favor an overload needing no defaults, without overriding better conversions or ranking two candidates that both need defaults. | Shared overload-resolution defect | Added the no-omission tie-breaker in C# and seven reduced runtime/diagnostic tests. Five failed before the fix; the original snapshot draft retains its two-argument call. | C# fix implemented; carry it into the later overload-resolver port. |
| PORT-005 | `ImmutableArray.CreateBuilder<TextLine>` correctly closes the builder's containing type but leaves member parameters/results using `T`. | Shared nested-symbol substitution defect | Include constructed containing-type substitutions when creating the nested symbol. Symbol regression failed before the correction; emitted immutable-array builder calls now execute correctly. | C# fix implemented; carry the correction and tests when the symbol layer is ported. |
| PORT-006 | The faithful snapshot reader uses string range access, which was unsupported. | Shared slicing semantics with target-owned runtime mapping | .NET selects length, range offset/length validation and substring members through an explicit contract. Tests cover stored/direct bounds, inclusivity, from-end offsets, evaluation order, invalid bounds and UTF-16 units. | Implemented in the C# compiler; carry this into the later binder/target-contract port. Native slicing remains a gap. |
| PORT-007 | An unparenthesized open-ended stored range can consume a following `return` across a newline. | Parser boundary handling; requires reduced syntax regression and clarification against continuation rules | Parenthesized stored ranges are covered by slicing tests; this does not resolve the unparenthesized parser gap. | Open follow-up. |
| PORT-008 | The snapshot port compiled, but C# `SourceText[index]` failed with CS0021 because emitted indexers lacked default-member metadata. | CLI type metadata emission | Synthesize the ordinary instance indexer's `DefaultMemberAttribute` from the selected compilation's runtime declaration. Two reduced C# consumer cases failed before the fix. | C# backend fixed; carry this into the later emission port. |
| PORT-009 | Snapshot tests compile but edits/writes and lazy lines throw `TypeLoadException` for `MemoryExtensions` and `LazyInitializer` incorrectly scoped to `System.Runtime`. | .NET final assembly normalization | Consult selected framework declarations for all normalized core-library types, extending PORT-003 beyond its collection whitelist. Both reduced metadata/runtime cases failed before the fix. | C# backend correction; carry it into the emission port. |
| PORT-010 | A field-shaped declaration in the ANSI extension crashed diagnostics because an accessor-less synthesized property had no type. Duplicate incomplete properties reproduced the same failure. | Shared source symbol recovery | Retain the declared property/indexer type as a fallback until accessors exist. Both reduced cases failed before the fix. Extension storage remains invalid by design; the regex cache lives in a separate internal helper in Raven. | C# symbol/binder correction; carry it into those later ports. |
| PORT-011 | With a small buffer, lexer input trimming can drain the reader and discard unread characters or live checkpoints. | Shared `SeekableTextSource` buffer retention | Recompute the required relative offset as the buffer moves; trim only consumed history older than every saved position, releasing pinned history when checkpoints are popped. Three original regressions failed in both implementations before correction. | Corrected in both C# and Raven; shared buffering tests retain the workload. |
| PORT-012 | The port emitted its own `SyntaxKind` but token signatures referred to the C# seed's enum. | Shared import binding during source declarations | Resolve indexed source declarations before provisional metadata fallback and retain source-owned lookup results. The reduced source/reference collision failed before the fix; both file orders now preserve semantic and emitted identity. | C# binder corrected; carry into the binder port. |

No language workaround or test exclusion has been introduced for this slice.
Public compiler API changes belong in both codebases; no target policy or Runtime
Contract change is needed for the span invariant.

## Snapshot slice

`SourceText.rvn`, `TextLine.rvn` and `TextLineCollection.rvn` are now compiler
inputs. Both parity projects link the unchanged `SourceTextTests.cs` assertions,
and assembly-identity checks include all three types. No existing test is excluded.
The snapshot slice retains its original algorithms and .NET APIs.

The workload exposed these stabilization issues:

- `StreamReader(stream, encoding)` overload preference is fixed by PORT-004,
  with the original two-argument call retained in the draft.
- `ImmutableArray.CreateBuilder<TextLine>` nested member substitution is fixed by
  PORT-005, with symbol and emitted-runtime regressions. The original builder calls
  remain in the draft.
- `cache ??= List<int>()` originally reported unsupported `??`. PORT-015 fixes
  lazy evaluation and storage validation. Removing the change-value types'
  mutable empty-list caches was a separate cleanup, not the language correction.
- String range indexing is implemented by PORT-006. The original slicing
  expressions remain in the snapshot reader and pass the shared reader tests.
- C# indexer consumption and framework scopes are fixed by PORT-008 and PORT-009;
  all 14 existing snapshot cases now pass against the Raven implementation.

Some rejected direct spellings are deliberate language differences, not compiler
bugs: Raven parameters are immutable and ordinary null checks do not narrow
nullable storage. The draft uses mutable local copies and explicit type-pattern
bindings as specified by the parameter and nullability documentation. Assignment
expressions yield unit, so C# assignment-valued getters need explicit getter
statements. Keep these adaptations local; do not redesign the model around new
Raven idioms. The type reference `System.Text.Encoding.UTF8` is qualified to avoid
confusion with `SourceText.Encoding`.

## Next dependency slice

The lexer core now passes the shared C# tests in both implementations. Next,
port the remaining parse-options dependencies and syntax-node/token/trivia
infrastructure, preserving generator support for both C# and Raven output.
The current node generator emits Raven syntax kinds and facts; generated node
support must be extended before the parser can depend on Raven syntax trees.
Follow with `ParseContext`, `BaseParseContext`, and parser checkpoints.

Once those foundations pass parity, port coherent parser families in larger
chunks, keeping the translation close to C# and linking existing parser tests
against both implementations. Continue reducing and fixing language/compiler
gaps at their owning layer rather than compensating in translated parser code.
Syntax additions should follow Raven's existing conventions; the array allocation
spelling remains open to later review.

Keep C# tests as the main parity oracle. A bounded Raven translation of text tests
may be explored in its own project (author direction, 2026-11-01); do not merge it
into the compiler project or replace the C# coverage. The full test-suite port
remains a later phase, and compiler porting remains the priority.

## First component checkpoint — 2026-11-01

Starting source revision: `a1f2c8588` (including main's native concrete static
interface helper change). Validation used SDK `11.0.100-rc.3.26522.148` on macOS
ARM64, targeting .NET 11:

- Shared parity harness: **41 passed in C#, 41 passed in Raven**, no failures or
  skipped cases. This includes an implementation-identity check in each process
  and the approved `LinePositionSpan` record semantics.
- Focused text and PE-symbol/import tests: **90 passed**.
- Collection consumer, assembly-reference normalization and generic emission:
  **16 passed**, including C# compilation against framework reference assemblies
  and runtime collection behavior.
- C# seed compiler build passed. Whitespace formatting and `git diff --check`
  completed; the formatter reported workspace-load warnings. Raven's explicit
  member visibility produces redundant-`public` style warnings; no compiler error
  is suppressed.

The broad baseline started before production compiler changes and stopped on
`RavenDocGenerationTests.TypeRelationshipsAndEnrichmentUseSemanticContracts`:
the receiver page did not contain `../Extras/indexer_Item.html`. The main test
binary used by that run was preserved while focused post-change tests used a
separate output directory. This baseline failure needs separate investigation;
the focused results are not a completed broad baseline or self-hosting gate.
No tests have been ported to Raven and no C# compiler component has been removed.

## Separate-worktree validation

The new `Raven-compiler-port` worktree uses SDK `11.0.100-rc.1.26425.128` from
`/usr/local/share/dotnet` (the original checkout used the separately installed
rc.3 SDK). Its required fresh-workspace `scripts/codex-build.sh` completed,
building the compiler for .NET 10 and .NET 11, Core and Macros. The original
41-case-per-implementation parity checkpoint also passed in this worktree.
The optional-overload correction passed its seven regressions plus nine existing
resolver tests (**16 total**). The overload-resolution feature suite then passed **421 tests**
with no failures or skips. The C# seed fix is committed separately from the next
text-value-record slice.

## Text value records

`FileLinePositionSpan`, `TextChange` and `TextChangeRange` are now positional record
structs in both implementations. Their equality, hashing, operators and copies
use their declared value components. `TextSpan` and `LinePosition` already supply
explicit value equality and hashing; retain their validation and ordering rather
than discarding them for a shorter declaration. Record constructor parameter names
match their public properties; `TextChangeRange` keeps length-then-span order.

`NoChanges` remains an instance property returning `IReadOnlyList<T>`, but now
returns `Array.Empty<T>()`. A caller can no longer mutate the shared empty-list
cache by casting it to `ICollection<T>`. The existing custom change-value display
strings are preserved. Both line-span records explicitly define the same display
format: Raven's generic record display intentionally quotes strings and formats
nominal nested values differently, so relying on synthesized display would make
these public compiler types disagree across implementations.

The same **45 C# tests pass against each implementation** on .NET 11, including
value/boxed equality, hash collections, deconstruction, init-only copy semantics,
empty-collection immutability and shared display strings. No tests were ported.
The focused main-compiler text/location suite also passed **45 tests**, including
existing `SourceTextTests` and `LocationTests`, against the C# changes. The snapshot
implementation itself remains an unfinished Raven draft; these main-compiler
results do not claim that the Raven snapshot implementation ran.


## Nested member substitution checkpoint — 2026-11-01

The focused pre-change generic-symbol baseline passed 15 tests. A new reduced
`ImmutableArray.CreateBuilder<int>()` symbol test then failed on its `Add` parameter,
while confirming that the containing type was already closed. After carrying the
containing substitutions into the nested symbol, 27 focused substitution and
nested-type tests pass, including observable emitted builder behavior. The .NET 11
seed compiler builds successfully, and the shared C# tests pass against both text
implementations (45 each). Whitespace formatting and `git diff --check` pass.
This closes PORT-005; snapshot drafts still
await string range indexing support and are not counted as ported components.


## String slicing checkpoint — 2026-11-01

The pre-change range baseline passed 52 tests; all 13 initial string-slice cases
failed before implementation. The final focused suite passes 67 tests, including
UTF-16 and non-writable-slice coverage. The seed compiler builds on .NET 11, and
the snapshot drafts compile without changing their string slicing expressions.
No native runtime validation is claimed. Syntax and TextMate tokens are unchanged.


## Indexer interop checkpoint — 2026-11-01

The adjacent indexer/interface-member baseline passed 57 tests. Reduced class and
struct C# consumers then reproduced CS0021. After adding default-member metadata,
all 59 focused tests pass, including C# compilation and reflection checks. The
shared snapshot tests remain the end-to-end consumer workload for this correction.


## Framework scope checkpoint — 2026-11-01

Two new facade tests failed on emitted assembly scopes while the 11 adjacent
normalizer/collection tests passed. After extending selected-declaration lookup,
28 scope, normalizer, collection, span and generic-invocation tests pass. The
shared snapshot suite now passes 59 tests per implementation on .NET 11, including
edits, cancellation-aware writes and lazy line materialization. This verifies the
runtime failures from PORT-009 are resolved for the port workload.


## Snapshot acceptance checkpoint — 2026-11-01

The three snapshot sources are promoted from drafts without replacing slicing,
immutable-array builders, span-based edits or lazy initialization with workarounds.
After the owning compiler fixes, the shared C# suite passes **59 tests against
C# and 59 against Raven**, with no skipped cases. The original C# implementation
remains in place. This is a .NET 11 component checkpoint, not compiler self-hosting
or native target qualification.


## Extension recovery checkpoint — 2026-11-01

The extension suite passed 140 tests before the correction. Both reduced invalid
storage cases then reproduced the accessor-less property exception. With the
source-declared type retained, the same extension classes plus the two regressions
pass **142 tests**. The .NET seed builds, and ordinary extension lookup/generic
inference coverage remains passing. Storage is still invalid, so the ANSI port
uses an internal regex-cache helper rather than adding extension backing fields.


## Text helper and I/O checkpoint — 2026-11-01

`AnsiColor` and `AnsiExtensions` are compiled Raven sources alongside the original
C# files. The regex cache is on a small internal Raven helper because extension
members have no backing storage; the public extension/static call shape is
unchanged. The shared C# suite passes **73 tests per implementation**, with no
skips, covering ANSI values and stripping plus explicit/default encodings, stream
disposal, SHA-256 content hashes and both line enumeration interfaces. Assembly
identity checks include both newly ported public types. `SourceTextWriter` is the
remaining text-namespace source and is deferred only for its syntax-node dependency.


## Lexer input checkpoint — 2026-11-01

The targeted pre-change lexer baseline passed 90 tests. The first eight shared
reader cases reproduced three bounded-buffer failures in each implementation.
After the retention correction and constructor guards, the shared corpus passes
**82 tests per implementation**. The adjacent lexer, parser-recovery, trivia
checkpoint and reader selection passes **135 tests**. .NET metadata checks verify
the ported reader remains non-abstract, non-inheritable and has no public fields.
Internal test access uses narrowly named friend assemblies in each codebase; the
reader has not been made public for testing. The Raven member-accessibility
cleanup is covered by the same C# consumer suite.


## Generated tokenization boundary

The C# node generator has an explicit `--raven-syntax-kind <output>` mode that
emits the Raven enum from the same sorted model/node-kind/token definitions as
C#. This mode does not regenerate C# nodes or update their stamp. The Raven
project owns its generated file and regenerates it before compilation, including
on a clean checkout. Generated output is ignored; model and generator inputs stay
versioned. Enum numeric identities follow the existing C# generation order and
are not promised stable across model revisions.

A C# test in the Raven parity project references the seed assembly through an
explicit alias and compares every emitted enum name, value and underlying type.
This additional cross-assembly test does not substitute C# types into the Raven
implementation. The lexer `Token` definition is separated from `ILexer.cs`, and
shared C# tests cover its constructors, interned text, UTF-16/source widths,
payload values and equality. Access modifiers follow the public-by-default Raven
convention; private state remains explicit.

The node generator itself remains C# for now. Its eventual Raven translation is
a separate tool project, with output parity and clean-regeneration qualification
required before replacement.


## Source/import identity checkpoint — 2026-11-01

The existing import/namespace selection passed 67 tests before the correction.
A reduced source enum colliding with the referenced compiler's enum then failed
its symbol-identity assertion. After the correction, those cases and both file
orders pass **69 tests**. The unchanged Raven token source is the retained port
workload; no signature or naming workaround was introduced.


## Syntax-kind and token checkpoint — 2026-11-01

The pre-change syntax-facts/lexer baseline passed 117 tests. The full
`scripts/codex-build.sh` generator/build workflow passes. The C# generated enum's
SHA-256 is unchanged, and the Raven project's first build generated its initially
missing enum file. Subsequent builds reuse that output without rerunning its
generator. The shared C# corpus passes **85 tests against each implementation**;
the Raven test project also passes its **one additional** full enum/assembly
identity check (86 total). `Token` retains its existing constructors and struct
value semantics; a record/factory redesign would affect many callers and is not
part of this slice (author direction, 2026-11-01).

The broad baseline for the build/parity changes terminated with the known
RavenDoc enrichment failure recorded under PORT-015; no full-baseline pass is
claimed.

## Diagnostic dependency checkpoint — 2026-11-01

Port the diagnostic severity enum, descriptor, literal localizable strings and
internal diagnostic payload without redesigning their construction APIs.
Descriptors keep ID-only equality; both implementations now explicitly implement
`IEquatable<DiagnosticDescriptor>` and matching null-safe equality operators.
Display text and severity remain outside descriptor identity. The port keeps
reference classes and uses `open` where the C# API is non-sealed. Nullable values
use Raven's specified pattern narrowing. `Token` is unchanged.

The new six shared diagnostic cases passed against C# before translation.
The full shared corpus then passed 91 cases per implementation (92 in the Raven
project including the generated-enum identity check), covering C# calls, defaults,
expanded arguments, identity, equality and hashing. Only modern .NET is executed.

### PORT-013: exported array collectors and delegate declaration completion

The initial diagnostic translation compiled, but C# could not call
`DiagnosticInfo.Create` with omitted or expanded arguments. A reduced metadata
test confirmed that the source method was a collector but lacked
`ParamArrayAttribute`. CLI emission now obtains the attribute from the selected
references and applies it to array collectors, preserving explicit attributes.
Ordinary arrays and non-array collectors are excluded. Non-array collector export
remains an interop gap, documented in the language reference/website.

Adjacent delegate coverage exposed dropped collector flags in top-level and
nested declaration completion, followed by duplicate `Invoke` symbols on repeated
completion. Both declaration paths now normalize collectors and reuse already
owned delegate runtime members. The binder and emitter are not yet ported; these
fixes are requirements for their Raven translations. Regression coverage checks
source symbols, method/constructor/delegate metadata and runtime calls.

The focused pre-change parameter baseline passed 18 tests; the corrected
parameter/delegate/diagnostic selection passes 32. The broad baseline remains
separate and pending. The focused regression run uses a separate test output
directory to avoid changing the binaries used by ongoing baseline batches.
A website build started before the author prohibited RavenDoc generation completed;
future porting slices update documentation/website sources without generation.
Grammar is unchanged: the collector syntax already exists. Language-service
consumers receive the corrected delegate symbols through existing compiler APIs.

## Localization checkpoint — 2026-11-01

### PORT-014: resource lookup and localizable-string equality

The C# resource-backed implementation previously inherited `object.ToString()`
and never looked up the resource. New shared tests reproduced that failure and
literal wrappers' reference equality (two failures; 92 other cases passed).
Both source implementations now resolve text with `CurrentUICulture`, return an
empty string for a missing key, and preserve resource-manager exceptions.

Literal wrappers compare text and exact runtime type. Resource wrappers compare
resource key, source type, manager identity and exact runtime type. Equality and
hashes remain stable across display-culture changes. The base class explicitly
retains reference identity for custom implementations that do not override it.
Typed equality and null-safe operators delegate to the same object-equality
contract. Classes and existing constructors remain intact; a record hierarchy
rewrite would not add stabilization value here. See
[Diagnostic value contracts](../api/diagnostics.md).

Shared tests cover literal equality, nulls, hashing, inherited type boundaries,
custom implementation identity, resource configuration and culture changes.
The port now includes `LocalizableResourceString`; implementation-identity checks
ensure that the Raven tests use its Raven-produced type. No language rules or
highlighting grammar change, and no RavenDoc generation is run for this slice.

Validation: **95 shared C# tests pass against each implementation**, plus the
Raven project's one additional enum/assembly check (96 total). These runs execute
on .NET 11. The earlier broad baseline continues separately against its original
main-test binaries and is not claimed as validation of this new slice.

## PORT-015: coalescing assignment needed by the diagnostic catalog

The generated C# catalog uses lazy `??=` getters. Raven parsed the operator but
sent it through ordinary binary-operator binding, reporting unsupported `??`.
A reduced runtime selection reproduced the failure. Binding now validates the
original writable location and conversion, then guards the write with a null
pattern. Receiver/index capture is shared with mutation stabilization; arbitrary
user RHS expressions are not rewritten. Null patterns avoid overloaded equality.

Property/indexer coverage also exposed nested statement-only block emission that
stored a nonexistent `unit` value. Value-position blocks now emit `unit` when no
result expression supplies one. Coverage uses observable behavior rather than
emitted-instruction assertions. The binder and emitter have not yet been ported;
these corrections must be retained in their Raven translations.

Assignment remains unit-valued in Raven, so generated lazy getters will use a
`??=` statement followed by an explicit return. That is the documented language
translation, not an assignment-valued C# expression copied into Raven. The
language specification is also the website source; both are updated without
running RavenDoc. Existing grammar already recognizes `??=`.

The pre-change adjacent compound/coalescing baseline passed 50 tests. The earlier
broad baseline has now terminated with the previously recorded RavenDoc
`TypeRelationshipsAndEnrichmentUseSemanticContracts` failure (missing
`../Extras/indexer_Item.html`); it is not a full-baseline pass and is not rerun
as part of porting documentation generation.

Validation: 66 focused/adjacent assignment, null-coalescing, block and unit tests
pass on .NET 11. The retained C# tests remain authoritative runtime regressions;
no emitted-opcode assertions were added. The existing compiler-port parity corpus
passes 95 shared cases against each implementation, plus the Raven project's
one additional enum/assembly check (96 total).

## Generated diagnostic catalog — 2026-11-01

`DiagnosticsGenerator --raven-catalog <output>` consumes the same descriptor model
and placeholder conversion as the C# generator. It produces the internal Raven
`CompilerDiagnostics` class without modifying C# outputs or the C# generation
stamp. The port project tracks the XML, generator sources and project as inputs,
and includes the generated file even when it was absent during initial project
evaluation. Generated Raven files remain ignored by Git.

The translation retains individual lazy descriptor fields, catalog caches,
ordinal ID membership and ID-to-descriptor lookup. Raven's unit-valued assignment
requires `??=` followed by an explicit return in getters. The catalog is not
hand-maintained and the tool itself remains C# until its separate tool-port slice.
DiagnosticBag extension generation follows the bag/location dependencies rather
than introducing substitute implementations into this partial port.

Six shared C# cases check descriptors, property/lookup identity, ID sets, caching
and unknown IDs. A Raven-project-only check compares every descriptor property
against the seed assembly, including catalog order and all text/severity/default
fields. It uses the seed only as an oracle, not as the implementation under test.
Tests that touch the existing unsynchronized lazy catalog caches share an xUnit
collection so their identity checks are not affected by concurrent first access.

The pre-change C# parity selection passed 100 tests. The initial additive generator
change preserved C# catalog and bag-extension SHA-256 hashes. Field-by-field
runtime comparison then caught a C#-escaped apostrophe in XML message RAV0307:
C# consumed the backslash while Raven preserved it. The XML now contains plain
text, both generators quote/escape that text explicitly, and a shared regression
checks the intended message. C# generated spelling changes for that message,
without changing its runtime text. No language rules change and no RavenDoc
generation is run for this slice.

Validation: the required `scripts/codex-build.sh` workflow passes. The final shared
corpus passes **101 C# tests against each implementation**, with two additional
cross-assembly checks in the Raven project (103 total). All 363 descriptors match.
The first build generated an absent catalog, and unchanged-input target execution
leaves the output timestamp unchanged. The port build reports intentional `!`
assertion warnings in generated lazy getters, alongside the existing port
warnings; no errors remain. Execution validation is .NET 11 only. The broad
baseline's known RavenDoc failure remains recorded separately under PORT-015.

## String decoding and span slicing — 2026-11-01

Port the string-literal helpers in `SyntaxFacts.StringLiterals` directly, retaining
`ReadOnlySpan<char>` signatures, Unicode scalar validation, consumption rules and
out parameters. Twenty new shared C# cases exercise both implementations.

- **PORT-016 (fixed):** the original decoder matched a literal null character
  after a backslash instead of the character `0`. Both implementations now decode
  `\0` as documented. The new test failed against the original C# implementation.
- **PORT-017 (fixed in seed, retain when binding is ported):** a later enclosing
  local declaration incorrectly hid an already declared nested local. The reduced
  regression now passes without renaming locals in the Raven translation.
- **PORT-018 (fixed in seed, retain when binding/flow are ported):** span range
  indexing lacked support. The .NET target resolves `Length`, range offsets and
  `Slice`; shared binding captures receiver/range once and preserves storage.
  Escape analysis now follows ref-like calls and result blocks after visiting
  their captures, preserving stack/local-reference/scoped origins. Regression
  tests cover aliasing, evaluation counts, bounds, returned stack/scoped slices
  and valid unscoped parameter slices. No neoCLR support is inferred.

The language specification doubles as website source. Existing grammar already
recognizes these constructs; no highlighting update or RavenDoc generation is
needed. Generator tools and both output modes remain preserved.

Validation: the seed builds; 185 focused/adjacent compiler tests pass.
121 shared C# tests pass against each implementation
(123 total in the Raven test project including the two cross-assembly checks).
Execution is .NET 11 only. The previously recorded broad-baseline RavenDoc
failure is unchanged; no full-baseline success is claimed.

## Generated and handwritten syntax facts — 2026-11-01

The retained NodeGenerator now supports `--raven-syntax-facts <directory>`, emitting
token and node facts from the same XML model and classification rules used for
C#. The C# output mode remains intact. The Raven project tracks generator/model
inputs and explicitly includes outputs even when absent at project evaluation.

Port `SyntaxFacts.Identifier` and `SyntaxFacts.Operators` with the existing
character-category rules, keyword escaping, overloadable-token set and split
greater-than counts. Private state remains private and readonly. The generated
lookup tables retain dictionaries and hash sets; private construction helpers
replace C# dictionary initializers without changing lookup semantics. The token
text method retains its static `SyntaxFacts` API and .NET extension metadata.

The original C# `SyntaxFactsTests` now run against both implementations, with
additional escaping, split-token and extension-call coverage. Cross-assembly
checks compare every syntax kind's classifications/text/precedence, every token
spelling's keyword/reserved lookup, and both identifier predicates for every
UTF-16 code unit. The C# assembly is an oracle only; production port code uses
its own generated tables and helpers. No language-rule change or RavenDoc
generation is part of this slice.

### PORT-019: output discards (fixed in seed; retain when binding is ported)

The direct identifier-escaping translation uses `TryParseKeyword(..., out _)`.
The seed rejected `_` as an ordinary value. Output discards now remain untyped
binding placeholders until overload selection, then become separate temporary
storage with the selected parameter's type. They do not contribute generic
inference or conversion preference. Input-reference discards remain errors.
The Raven helper retains the direct call instead of introducing a dummy local.

Focused runtime tests cover metadata calls, generic inference from other inputs,
overloads selected by inputs and distinct storage for multiple discards. Negative
tests cover ambiguous output-only overloads and `ref`/`in` discards. The binding
placeholder is eliminated before lowering; target backends receive ordinary
address expressions. The language reference (also website source) is updated;
existing grammar already covers `out` and `_`, with no RavenDoc generation.

### PORT-020: explicit extension container metadata (fixed in seed)

C# callers could invoke the ported token-text method statically but could not use
extension syntax: explicit method attributes did not mark the containing type.
The CLI type emitter now adds the container marker for extension methods across
partial declarations, without duplicating an explicitly written attribute or
marking unrelated methods. The same path continues to mark extension declarations.
Retain this correction when the emitter is ported. Focused metadata tests cover
both container forms, ordinary-method exclusion and execution; the shared parity
suite compiles C# extension calls against the Raven implementation.

### PORT-021: canonical field initializer completion (fixed in seed)

Runtime parity found that generated keyword dictionaries initialized by factory
calls were emitted as null. A reduced static-field test showed that declaration
order itself was intact: an early binding had stored an error-recovery expression,
and full binding constructed a duplicate field that the type's member table
ignored. Typed field rebinding now completes the existing canonical symbol's
initializer, retaining references and declaration position. This is a compiler
gap, not a Raven language divergence; the generated factories remain direct.

Regression tests exercise the forward factory call with and without earlier
semantic queries and verify that an unresolved initializer still prevents emit.
Retain this change when the member binder is translated. Shared C#/.NET behavior
remains the default; intentional Raven-specific differences are distinguished
from compiler gaps, and unresolved language-design choices are raised with the
author rather than hidden in port adaptations.

Validation for this syntax-facts slice: the original syntax/identifier baseline
passed 30 tests; its expanded selection passes 48. The by-reference baseline
passed 47 tests. The combined syntax, discard, by-reference and extension-metadata
selection passes 117 tests, with 14 additional initializer/adjacent cases passing
after canonical initializer completion. Another 49 declaration-isolation, constant
binding and uninitialized-field analyzer cases pass. The overload-resolution feature suite
passes 421 tests. `scripts/codex-build.sh` passed for the generator changes, and
targeted seed builds passed after the compiler corrections. C# generated token
and node facts remain byte-for-byte unchanged; an unchanged-input Raven generation
target preserves both output timestamps. Runtime validation is .NET 11 only.
The previously recorded broad-baseline RavenDoc failure remains outstanding.

Final parity: **166 shared C# tests pass against each implementation**, plus five
cross-assembly checks in the Raven project (**171 total**). These checks compare
all syntax kinds and token spellings and all 65,536 UTF-16 code units, as well as
the existing syntax-kind and diagnostic catalog parity checks. Removing both
new generated files before project evaluation regenerates identical content and
includes each file exactly once. No C# semantic divergence was needed for these
fixes. The complete compiler port and native neoCLR validation remain unfinished.

## Conditional directive evaluation — 2026-11-01

Port `ConditionalDirectiveParser`, its private expression parser,
`ConditionalDirectiveInfo`, and `ConditionalDirectiveKind` directly to Raven.
The immutable directive metadata remains a sealed reference record. Keep the
boolean evaluation order, complete expression validation, first-error offsets,
identifier boundaries and case-sensitive symbol lookup. The lexer itself remains
unported; its `ParseOptions`/diagnostic dependencies need a separate slice.

Twenty-four shared C# cases cover valid/invalid expressions, non-short-circuited
syntax validation, record equality, deconstruction and nonmutating C# `with`.
The parity gate passes 190 tests against each implementation, plus five Raven
cross-assembly oracle checks (195 Raven tests total). The focused pre-port
conditional-directive baseline passed seven tests.

### PORT-022: record-class copy interoperability and runtime type (fixed in seed)

The translated metadata record exposed missing CLI clone metadata: C# rejected
`with` on the emitted Raven record. Synthesize the record clone contract and use
virtual copy dispatch in shared lowering. This also corrects base-typed Raven
copies that previously constructed the static record type. Keep the target-owned
metadata spelling and update both native declaration collection and portable
callable planning; shared synthesis alone did not reach those paths.

The final focused .NET selection passes 88 tests: record semantics/planning,
C# consumers, generic copies, base/derived copies, existing closed record
inheritance, adjacent `with` behavior and conditional directives. The native
source-core probe passes; its new record-copy artifact executes on the neoCLR
interpreter with result 42 and checks derived-state retention and original-state
preservation. No native JIT/AOT or full self-hosting claim is made. The owning
binder/synthesis/lowering components are not yet ported; preserve this correction
when translating them. See [record copying](../record-inheritance-equality.md)
and [the target evidence](../neoclr-cli-bridge.md).

No RavenDoc/site generation was run. The published language source now describes
runtime-type-preserving copies and .NET C# consumer support.

## Syntax annotations and lexer contracts — 2026-11-01

Translate `SyntaxAnnotation`, `ILexer` and `IMacroBodyScanner` into Raven. These
are real dependencies of syntax trees and the lexer, not substitutes for their
unported implementations. The lexer still depends on `ParseOptions`, whose
`Diagnostic`/`Location`/syntax-tree/symbol graph is not yet ported.

Keep annotations as sealed reference objects with explicit value equality,
`IEquatable<T>`, null-safe equality operators and consistent hash codes. Their
existing immutability and equality contract already meet the porting directive;
a record conversion is unnecessary. Retain the public readonly elastic marker,
private debugger helper, constructor null validation and unchecked hash arithmetic.
The lexer contracts retain their callback property, token return types, optional
lookahead index and `out bool` macro-termination parameter.

### PORT-023: same-type constructor delegation (implemented in seed)

The direct annotation translation exposed the missing `: self(...)` form.
Implement it rather than consolidating the constructor overloads. Both annotation
implementations retain their original one- and two-argument signatures.

A distinct `SelfConstructorInitializerSyntax` preserves API/syntax identity.
Resolve overloads after declarations, diagnose cyclic delegation and reject
instance access in initializer arguments. Both emission paths call the selected
constructor on the existing receiver; only the terminal constructor executes
instance initializers. Value-type receivers require their address on .NET.
`GetSymbolInfo` resolves initializer targets through the semantic model.
The existing generators retain both C# and Raven outputs from the shared models.

The target audit found no separate annotation or lexer-interface implementation
in the native backend/target contracts. Both targets use these shared compiler
objects; the native constructor/cast paths are validated separately below. Tests run
on .NET and do not establish neoCLR execution of the Raven-ported component.

### PORT-024: nullable reference `as` and native emission (fixed in seed)

The annotation's `Equals(object?)` exposed an incorrect rejection of nullable
reference operands in `as`. A reduced .NET semantic regression reproduced the failure; the native
source-core integration probe covers the actual neoCLR configuration. Compare underlying reference types when
binding the test, while retaining its nullable result. Keep the cast in the port.

The native audit also found no portable lowering for `BoundAsExpression`.
Add the missing type-test/conditional-reference-conversion path, retaining the
operand once and producing null when it is null or incompatible. The source-core
probe exercises null, mismatched and matching reference cases alongside record
copying. The .NET backend already emits its runtime safe type test.

Raven's documented default nullability policy does not narrow original storage
through `is not null && ...`; use the equivalent typed pattern binding in both
annotation implementations. This is a documented Raven distinction, not the
nullable-cast defect. No language rule or grammar change is introduced.

The native metadata builder also needed an integration correction: it admitted
only direct-base constructor calls. neoCLR commit `012474be0` on
`codex/raven-constructor-delegation` adds same-type class/struct/generic authoring
and retains exactly-once flow validation and invalid-owner rejection. The existing
local runtime already supports this chaining. The native source-core consumer
returns 42 on the interpreter, including class, struct and generic delegation,
initializer side effects, record copies and nullable safe casts. Native JIT/AOT
was not executed.

The annotation/lexer slice's shared gate passes **199 C# tests per implementation**
and five Raven cross-assembly checks (**204 Raven tests total**). Syntax ownership
baseline: 26 passed. Constructor/initializer baseline: 300 passed. The combined
post-change selection passed 368 of 370 initially; the two analyzer failures used
stale syntax-kind constants in an unrecompiled analyzer assembly. The follow-up
analyzer result and final build are recorded below. TextMate already classifies
`self`; grammar and website language-source docs now describe constructor delegation.
No RavenDoc/site generation is performed; the required generator/build script is
run with documentation MSBuild properties disabled.

Final verification: all seven constructor-naming analyzer/code-fix checks pass
after rebuilding `Raven.Analyzers`; the two initial failures are resolved.
`scripts/codex-build.sh` completes successfully with documentation disabled.
Focused metadata constructor-delegation, constructed-base and generic-base checks
pass in the separate neoCLR worktree. Both source worktrees retain their own
branches; no merge or push is performed for this slice.


### Lexer core checkpoint — 2026-11-01

The full lexer core, LexerFlags and GraphemeLiteralValue are translated alongside
the C# implementation. Existing lexer tests are linked into both parity projects.
The C# ParseOptions constructor remains; a dependency-independent configuration
constructor allows the core to be ported before that dependency graph. Explicit
private members, constructor delegation, local functions and record value shapes
are retained, with normal Raven indentation.

A shared regression reproduced an existing checkpoint defect: scanning past
`#else` and rewinding restored the character position but left the conditional
branch inactive. Both lexer sources now remember conditional state when creating
a checkpoint and restore it on rewind. The regression originally failed with
DisabledTextTrivia instead of LineFeedToken.

After the compiler corrections recorded in PORT-025 through PORT-030, the full
parity command passes **298 C# tests and 303 Raven tests**. The latter includes
five Raven-specific implementation checks. Tests cover ordinary and multiline
strings, interpolation, numeric/character literals, Unicode, lookahead and
conditional rewind. GraphemeLiteralValue retains record equality and ToString.
Validation ran on .NET 11; shared frontend behavior does not establish neoCLR
runtime execution. The Raven build still reports analyzer warnings (403 in this
run), so this is behavioral parity, not a warning-free-build claim. No RavenDoc
or website generation was run.

### PORT-025: Runtime-length array allocation

The lexer requires C# `new Token[count]`. Raven now represents this as
`Token[](count)`, an invocation of an array type with a dedicated bound allocation
and `ArrayCreationOperation`. The shared portable backend uses its existing
NewArray instruction; the .NET backend allocates default-initialized storage.
The syntax is shared, not neoCLR-exclusive. `Array<Token>(count: 10)` is a future
neoCLR design consideration, not implemented syntax or a requirement for this
port. No RavenDoc or website generation is run; language-reference source feeds
the existing website. Existing punctuation/type highlighting applies without a
new keyword. Hover/type/operation consumers use the ordinary semantic APIs.

The pre-change array/collection selection passes 118 tests. Five new syntax and
runtime tests failed before implementation and pass after the initial change.
Constant counts retain fixed-length source types, consistent with array literals;
runtime counts retain `T[]`. Portable local storage erases only this source length
annotation to vector storage; callable signature admission still rejects fixed
lengths without metadata support. The native source-core interpreter returns 42,
including allocation, zero/default values, mutation and count side effects.
The required generator/compiler build passes with documentation generation
disabled. Runtime .NET tests cover generic elements, nulls and negative lengths.
Rust-like repetition is deferred: semicolons currently separate collection
elements. Future syntax should follow Raven's existing conventions.

Final array allocation validation: **150 focused and adjacent tests pass**.
Native source-core emission passes and the interpreter returns `Int32(42)`.

### PORT-026: Shared binding corrections exposed by the lexer

Reduced C# regression tests initially reject both nested record declarations in
field signatures, a range-valued `if` branch, unsigned operations with positive
signed constants, and a forwarded `out` parameter in the left operand of `&&`.
These are shared compiler defects, not reasons to rewrite the Raven translation.

Type/member binders now resolve nested types in their containing type. Value
blocks retain their final bound expression even when that expression itself uses
a block to capture a receiver and range. Numeric binding admits representable
`int` constants with `uint`/`ulong` operands and nonnegative `long` constants with
`ulong`, while leaving shift counts and nonconstant signed operands unchanged.
This follows the ordinary [.NET/C# constant-expression conversions](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/conversions#10211-implicit-constant-expression-conversions).
Definite assignment accounts for the left operand of short-circuit expressions,
without treating the conditionally evaluated right operand as always executed.

The reduced cases plus adjacent suites pass 197 tests. A second focused run
including emitted runtime values and negative unsigned cases passes 97 tests
(the selections overlap). The native source-core fixture includes UInt64 and
validates unsigned constant operands and forwarded `out` storage; its interpreter
returns 42. Native string-range execution remains unsupported by the source-core
fixture and was not claimed; native JIT/AOT was not executed. These binder owners
remain C# until their dependency-ordered Raven translations are ready.

The broader baseline stopped after 73 passes and one failure in
`PublicDelegateWithInternalSignatureTypes_ReportsRAV0501`. Rebuilding with all
five pre-slice binder files reproduces the same missing diagnostics; the files
were then restored and the seed rebuilt. This pre-existing baseline failure
remains open; the complete baseline is not claimed green.

The full lexer also exposed literal patterns failing at newline boundaries before
another member declaration. Pattern parsing now accepts ordinary newline,
semicolon and end-of-file boundaries, including newline tokens and trivia.
The full lexer is still an unvalidated draft, including a remaining from-end
indexer gap and an uninitialized character accumulator.

Final PORT-026 selection: **240 focused and adjacent tests pass**. The complete
lexer draft now parses without syntax diagnostics; Raven emission/parity remains
pending on the remaining porting gaps.

### Lexer character decoding preparation

Character literal decoding now lives in a private helper in the C# lexer and
its Raven draft. Each loop iteration starts with the decoded character or rune;
a null result signals an already-diagnosed incomplete escape. This preserves
the existing payload distinction between `char`, `Rune`, and
`GraphemeLiteralValue` without an uninitialized accumulator or redundant initial
boxing. It does not introduce a language rule or target-specific behavior.

The focused C# lexer/literal/directive selection passes 143 tests, including
nine payload and invalid/incomplete escape regressions. The Raven draft parses
without syntax diagnostics; full implementation parity remains pending. The
next compiler gap is implicit from-end indexing on `List<T>` through its
`Count` property and integer indexer, needed by the conditional-directive stack.

The draft explicitly suppresses nullable access at the two character-accumulator
uses guarded by the incomplete-escape check. This follows Raven's documented
static nullable types: an early return after `is null` does not narrow a mutable
local. Unlike a compiler workaround, this is an intentional source-language
difference from C# nullable flow analysis (see
[Handling a nullable value](../../lang/spec/type-system.md#handling-a-nullable-value)).

### PORT-027: Implicit Index access and captured locations

The lexer keeps its directly translated `List<ConditionalFrame>[^1]` reads and
writes. Ordinary overload resolution retains priority; the shared binder falls
back to an integer indexer with accessible `Length`/`Count` and Index.GetOffset.
Bound location captures preserve evaluation order and struct storage while
retaining semantic-model indexer identity. Mutation lowering uses one offset
across getter, right operand and setter. No syntax or highlighting change is
needed. .NET remains the default target.

The pre-change indexer baseline passed 85 tests. The completed indexer/operation
selection passes **144 tests**, including explicit overload priority, reads,
simple/compound/increment writes, class and struct receiver state, evaluation
order, inherited interface Count, Index parameters, public semantic-model facts
and portable lowering. The full generator/build script passed with documentation
generation disabled. The lexer draft now compiles with zero errors; full shared
lexer parity is a separate pending gate. The earlier delegate-accessibility
baseline failure recorded in PORT-026 remains open.

Portable body lowering now admits compiler-generated managed-reference locals
under the existing capability, preserving captured storage on both targets.
neoCLR's experimental metadata writer needed matching local signature admission,
CLI projection and native-reader support, committed separately as `ed3bcf4c2`
on `codex/raven-constructor-delegation`. Its focused managed-reference tests pass.
Both the alias-mutation fixture and Raven's source-core struct-indexer probe
execute with result `Int32(42)` in the native interpreter. JIT/AOT were not
validated. The probe supplies a small positive-index System.Index fixture,
not a production implementation or evidence of a complete native Index API.

The next parity attempt passes 302 C# implementation tests, then fails to compile
the C# tests against Raven: GraphemeLiteralValue exposes malformed required-member
metadata (CS9037), and the linked LexerTests file includes two syntax-layer tests
whose SyntaxTree/SyntaxFactory dependencies are not yet ported. Fix the metadata
rather than changing the record representation; separate the syntax-layer tests
from lexer parity coverage. Lexer runtime parity is not yet established.


### PORT-028: Required-member metadata interoperability

The C# consumer failure exposed missing declaring-type RequiredMember metadata.
Source types now advertise required-member lists alongside their marked fields
and properties. A reduced required-property consumer reproduced CS9037 before
the correction. C# consumers now accept positional records, record structs,
friend-accessible records and ordinary required properties; omitted required
initializers still produce CS9035. Import also fixes the inverted/wrong-name
SetsRequiredMembers check, reproduced with an unrelated Obsolete attribute.

The record/object-creation baseline passed 158 tests. The completed selection
passes **267 focused and adjacent tests**, including lexer and syntax test
relocation coverage. Native source-core emission passes; required-member native
import remains the documented separate gap. The two lexer-file cases that use
SyntaxTree/SyntaxFactory moved to IdentifierConstructionTests in the main test
project, retaining their coverage without pulling unported syntax APIs into
lexer parity. The shared C# parity project passes 298 tests; Raven runtime parity
remains pending until its rebuilt implementation is exercised.

### PORT-029: Emission owns body binding and validation

Lexer parity exposed a computed property that returned false after workspace
analysis, disabling ordinary source text. A reduced `List<Frame>` short-circuit
property reproduced the failure through `rvnc` and a workspace test. Workspace
diagnostics came from a separate analysis compilation; passing them to Emit
skipped binding and validation of the emitting compilation itself.

Emit now collects its own diagnostics before any backend, merges supplied
analyzer diagnostics without duplicates, and rejects source errors before
writing output. This is a shared compiler boundary, with no new target policy.
The focused baseline passed 42 tests and failed the new computed-property
regression. The corrected selection passes **61 tests**, covering observable
.NET execution, source-error rejection, diagnostic preservation and target
configuration checks. The reduced `rvnc` output also contains the correct
short-circuit property. These checks do not claim native runtime execution.


### PORT-030: Local functions capture the enclosing instance

After PORT-029, lexer parity reached 295 passes with eight failures in multiline
strings and interpolation. The failures reduced to local functions accessing
instance state: explicit `self` was rejected, while implicit access could emit
invalid receiver loads. Local functions now use the enclosing lexical instance
in binding, as lambdas do, and capture analysis records that receiver. Static
containing methods and explicitly static local functions remain boundaries.

The baseline passed 24 adjacent tests and failed all four new receiver cases.
The corrected selection passes **35 tests**, including .NET execution for fields,
properties, calls and explicit `self`, semantic capture reporting, and static
boundary diagnostics. This is shared binding behavior; the binder is not yet
ported, so retain the correction when translating it. Native closure/backend
coverage remains separate from these .NET runtime checks.

### PORT-031: Public XML framework scopes

The generator serializer's Raven translation compiled, but its C# consumer
reported CS0012 for the public XmlWriter parameter because emitted metadata
referenced System.Private.Xml. Reduced XmlWriter, XmlReader and XDocument
consumer tests all failed before the correction; two existing facade tests
passed. Final .NET metadata normalization now resolves private runtime scopes
through selected framework declarations. The focused and adjacent metadata,
collection interop, core-selection and required-member selection passes **32
tests**. This is a .NET emission correction; no native XML API support is claimed.
Carry this fix when the metadata normalization component is ported.


### PORT-032: Generator model and XML serializer

The syntax-node generator's seven shared model types and XML serializer now have
Raven translations in a separate tools library. Mutable model objects retain
reference identity, open class behavior and independent collection instances.
Private helper methods remain private. The production node generator continues
using the maintained C# library; node-emitter logic is not yet ported.

A shared regression found that serialization dropped separately stored
`ElementType` values and did not normalize inline `SeparatedList<T>` forms.
Both versions now retain those values, so changing a collection element type
changes the serialized generator input used for hashing. The targeted baseline
passed nine tests and failed three collection-shape cases. Final parity passes
**14 tests per implementation**, including every collection slot in the repository
syntax model, metadata flags, escaping, defaults, public surface and assembly
identity. The required generator/compiler build passes. Regenerated Raven syntax
kinds and facts match the existing outputs. Validation uses .NET 11; the C# tools
library retains its .NET 10 target. No native runtime validation is claimed.

The translation also exposed existing, intentional nullability differences:
XName's implicit conversion declares a nullable result with NotNullIfNotNull;
Raven does not apply that flow refinement. Both implementations now call
`XName.Get` explicitly. Nullable comparison uses `EqualityComparer<T?>`, and
values guarded against null are explicitly suppressed at the XAttribute object
boundary. These are bounded API choices, not new language semantics. The Raven
build reports 15 warnings, including default-initialized mutable properties and
explicit suppression; behavioral parity does not claim a warning-free build.

The broad baseline was rerun and remains at **73 passing tests and the known
PublicDelegateWithInternalSignatureTypes_ReportsRAV0501 failure**. That unrelated
accessibility defect is still open. Source documentation was updated without
running RavenDoc or website generation.


### PORT-033: Captured local-function parameter positions

The direct node-emitter translation exposed ArrayTypeMismatchException in local
helpers that capture a StringBuilder and accept string arguments. CLI method
signatures included the hidden closure argument but parameter metadata still
started at the original position. Four reduced cases failed before the correction:
value/optional arguments raised runtime errors and ref/out updates targeted the
wrong storage. The emitter now defines the hidden parameter before authored
parameter metadata. No generator-source workaround was introduced.

The focused baseline passed 28 existing cases and failed all four regressions.
The corrected closure/receiver/semantic-capture selection passes **39 tests**.
This validates .NET execution, not native neoCLR; the portable backend owns its
own parameter layout. Carry this correction when MethodGenerator is ported.

### PORT-034: Syntax-kind, node-fact and token emitters

A separate `tools/NodeGenerator.Raven` library now translates SyntaxKindGenerator,
NodeFactsGenerator and all four TokenGenerator entry points. Shared C# tests run
against each implementation. An additional cross-implementation test compares all
eight generated source outputs using the repository XML inputs, covering both C#
and Raven output modes. The production generator still uses C#; its driver,
loaders, structural node emitters, visitors and rewriters remain to be ported.

TokenKindModel and NodeKindModel use primary-constructor records in both source
languages. Raven intentionally requires record instance data in the primary
constructor. Required names/types are constructor arguments, optional properties
retain their defaults, and value equality and init-only properties are preserved.
This does not change the lexer's Token type. Private helpers remain explicitly
private and captured local functions retain their original structure; PORT-033
fixes the compiler defect exposed by that direct translation.

The existing generator baseline passed **14 tests per implementation**. Expanded
parity now passes **21 C# tests and 22 Raven tests** on .NET 11, including exact
source-output equality. The required generator/compiler build also passes. The
Raven emitter build reports 16 warnings, including explicit null suppression and
unused builder return values. No native neoCLR execution is claimed. RavenDoc and
website generation were not run. This slice establishes more generator support
for subsequent coherent parser/syntax ports; it does not yet port the parser.


### PORT-035: Iterator callback capture storage

The visitor-generator translation exposed a missing-local emission failure when
an iterator's filtering lambda captured its loop variable. Four reduced .NET
cases reproduced failures for loop/local/parameter captures and callback mutation.
The shared iterator lowerer now retains source storage mappings and leaves nested
callable bodies independent. CLI emission reuses persistent state-machine closure
planning from async methods, redirecting captured locals to the same storage used
by callbacks across yields. The focused and adjacent iterator/async selection
passes **42 tests**. These components remain in C# and must retain the correction
when ported. Native neoCLR capture environments retain their existing limitations;
no native execution or complete iterator/callback lifetime parity is claimed.

### PORT-036: Visitor and rewriter generator

`VisitorGenerator` now has a direct Raven translation in the separate generator
library, retaining Roslyn syntax construction, iterator dispatch grouping, named
tuples, inheritance traversal and private helpers. It emits the existing C#
visitor, generic visitor and rewriter forms for green and red syntax nodes. The
production generator remains C#; structural node emitters and orchestration are
still outstanding.

Shared C# tests cover transitive dispatch ordering, empty abstract groups,
explicit kind arguments, nullable child slots and token/list traversal. The
cross-implementation test compares all six outputs against C# on the repository
XML model, including its inheritance and slot information. PORT-035 records the
iterator-capture defect found through this translation.

A second mismatch was a constructor/import collision: `List<ArgumentSyntax>()`
selected the imported Roslyn `SyntaxFactory.List<T>()`, yielding an immutable
syntax list whose ignored Add results lost the generated arguments. The Raven
translation explicitly constructs `System.Collections.Generic.List<ArgumentSyntax>()`.
C#'s `new` syntax distinguishes these targets; Raven uses ordinary call syntax,
so this qualification is required without changing generator logic. The parity
cases catch the difference. No new language syntax or lookup rule was introduced.

The pre-change generator baseline passed **21 C# / 22 Raven tests**. Final parity
passes **26 C# / 29 Raven tests** on .NET 11, including exact generated-source
comparisons. The required generator/compiler build passes. The Raven generator
library reports 26 warnings, including explicit nullable suppression and ignored
builder return values; this is not a warning-free build. No native neoCLR runtime
validation or RavenDoc/website generation was performed. Next dependency slice:
the green-node emitter, then red nodes and factories.

### PORT-037: Green-node generator inference gaps

The green-node translation exposed three binder defects through Roslyn metadata:
conditional branches found an abstract common base and then rejected it; a
collection-builder factory with a non-params ReadOnlySpan parameter received
individual arguments instead of one span; and callback shape filtering did not
repeat ordinary-argument pre-inference after leaving one generic overload.
Four reduced interop cases failed before these corrections; the adjacent
conditional baseline passed 13 tests. The corrected focused selection passes
**25 tests**, including source-defined abstract base inference, empty/single/multi
span-builder execution, incompatible-element rejection and existing immutable
collection-builder coverage.

These are shared binder corrections, with framework interop validated on modern
.NET. They do not add native span/runtime capabilities or change .NET as the
default. The owning compiler components are still C# and must retain the fixes
when ported. Language-reference sources used by the website and runtime/bridge
documentation were updated without running RavenDoc or website generation.

The generator migration has two stages: first compile the translated Raven
implementation and establish output parity; then add full Raven syntax-node,
factory, visitor and rewriter output while retaining C# output for bootstrapping.
Existing Raven syntax-kind/fact generation is not full syntax-tree generation.

The broader overload-resolution feature suite also passes **421 tests** after
these fixes. This validation is separate from generator output parity.

### PORT-038: Green-node and factory generator

The separate Raven generator library now includes a direct translation of the
complete GreenNodeGenerator: typed/raw constructors, ordered slot accessors,
abstract/inherited properties, update and With methods, visitor dispatch,
red-node creation and factory overloads. Both source versions scope the typed
constructor local to its branch and declare the factory return nullable because
abstract models intentionally produce no factory. No generated-language syntax
changed.

The generator baseline passed **26 C# / 29 Raven tests**. Expanded parity passes
**29 C# / 33 Raven tests** on .NET 11. It compares exact node and factory output
for all **256 models**, including **26 abstract nodes**, alongside focused shared
C# tests for slot ordering, inherited accessors, explicit kinds, visitor hooks,
update identity and nullable factory overloads. PORT-037 records compiler defects
found and fixed without generator workarounds. The Raven generator build reports
27 warnings; its shared-model dependency reports 15. Native execution is not
claimed.

This completes another C#-output component of the Raven-written generator.
Red-node generation, model loading and CLI orchestration remain to be translated.
Full Raven syntax-tree output follows validated translation, while C# generation
remains available for the bootstrap compiler.

The required generator/compiler build passes. Reference/website source docs were
updated; RavenDoc and website generation were not run.

### PORT-039: Negated conditional and keyword macro disambiguation

The red-node generator translation exposed `if !condition` being recognized as
an `if` macro invocation. Keyword aliases now require an adjacent bang; spaces
and comments retain ordinary keyword syntax. Existing `if!(...)` aliases still
parse. This shared parser correction applies before .NET/neoCLR backend choice;
there is no target encoding or external runtime change. The parser is not yet
ported, so no duplicate Raven implementation needs updating at this stage.

The targeted baseline passed 50 macro/conditional tests. Two reduced negated-if
cases failed before the fix while the adjacent keyword macro passed. All 53
focused tests pass after the correction on modern .NET. Language reference,
website source and grammar notes are updated; no RavenDoc/site generation ran.
Semantic editor classification consumes the corrected parser. TextMate remains
a lexical approximation rather than the authority for macro recognition.

### PORT-040: Captured for-variable initialization

The translated red-node emitter compiled but four parity tests failed at runtime:
loops assigned an IL local while captured body reads used an uninitialized
closure field. CLI StatementGenerator now initializes that field before each
body execution for array, span, range and enumerator loops. The Raven translation
retains its ordinary loops and callbacks. StatementGenerator has not yet been
ported, so its future translation must carry this correction.

The focused baseline passed 32 tests. Six reduced runtime regressions failed
before the fix (default numeric values or null references); all 38 focused and
adjacent tests pass afterward on modern .NET. Native portable lowering was
inspected and uses local storage for supported immutable captures rather than
this CLI display class. No native run or complete retained-callback lifetime
parity is claimed. Runtime Contract and neoCLR bridge notes record ownership.

### PORT-041: Red-node and factory generator

The Raven generator library now translates RedNodeGenerator alongside the C#
bootstrap source. It retains red-node constructors, child/list backing storage,
token wrappers, slot dispatch, abstract closed hierarchies, Update/With methods,
visitor calls, automatic factory defaults and XML-defined factory overloads.
Aliases and documentation trivia remain part of the generated C# output.
Abstract-node factory returns are nullable in both sources.

Imported Roslyn `Attribute` and `List` factory calls need qualification where
.NET types have the same names; this is the same construction/call distinction
already recorded for the earlier generator slices. PORT-039 records the shared
parser correction exposed by a negated conditional in this translation.

Full Raven syntax-tree output remains a later step, after the translated
C#-output implementation is validated. The production driver and XML loaders
still use C#. C# generation remains available for bootstrapping.

Follow-up: the combined generator translation takes several minutes to compile.
A read-only stack sample during this workload found binder import lookup and
metadata symbol identity hashing; this is a lead for profiling, not a proven
single cause or a reason to rewrite generator algorithms during translation.

Validation: the initial generator baseline passed **29 C# / 33 Raven tests**.
Expanded suites pass **33 C# / 40 Raven tests** on .NET 11, including exact output
comparisons for all **256 node models**, automatic and XML-defined factories,
closed hierarchies, alias fallback text and XML escaping. Four runtime failures
in the first compiled translation led to PORT-040; the unchanged loop algorithms
now pass. The final Raven generator build reports 39 warnings, plus 15 in its
shared-model dependency. The required generator/compiler build passes with both
PORT-039 and PORT-040 included. No neoCLR runtime, RavenDoc generation or website
generation was run.

### PORT-042: Nullable conditional target preservation

The translated token loader compiled but failed at runtime with an invalid CLI
stack merge for an integer/null conditional in a record property initializer.
Reduced typed-local and return cases also lost the selected integer value.
BindIfExpressionCore had unwrapped the nullable contextual target before binding
its branches. It now retains that target and applies ordinary branch conversions;
no emission-specific workaround or loader algorithm rewrite is needed.

The focused baseline passed 19 conditional/return tests. All 23 focused tests
pass after the change, including nullable returns, locals, initializers and the
TryParse/out-variable shape. Another 123 adjacent nullable-type, target-typed
expression and function-inference tests pass. Validation is on modern .NET. Native portable
lowering consumes the corrected shared bound tree and retains existing nullable
capability restrictions; no native execution is claimed. The unported binder
must carry this correction when translated. Language-reference/website source,
Runtime Contract and neoCLR bridge documentation record the behavior and scope.

### PORT-043: NodeGenerator XML input loaders

The five production XML loader functions are extracted from the C# top-level
driver into an internal SyntaxModelLoader, then translated directly beside it in
NodeGenerator.Raven. The C# driver imports those same methods. This removes
fixture-only duplicate parsing: shared C# emitter tests now exercise each
implementation's production loaders. An independent cross-implementation check
compares complete loaded node, hierarchy, factory, token and kind data from the
repository XML, rather than copying one implementation's inputs into the other.

The translation retains order, duplicates, required-attribute exceptions,
optional factory files, nullable metadata, explicit factory defaults and tolerant
boolean/precedence parsing. The private boolean helper remains explicitly private
in Raven. Mutable model identity and existing record kind equality are unchanged.
No language rule, target capability or generated-source format changes.

The production driver, validation and incremental-generation orchestration remain
in C#. Full Raven syntax-tree output follows validation of the translated tools;
C# output remains available for the bootstrap compiler.

The initial Raven compile rediscovered the documented XML nullability boundary
from the shared-model serializer slice: string-to-XName implicit conversion has a nullable result refined
by NotNullIfNotNull in C#, which Raven does not currently apply. Both loader
implementations now use XName.Get explicitly, as the serializer already does.
This is an aligned .NET API choice in both sources, not a new nullable-conversion
rule or a claim that flow-attribute refinement has been implemented.

Author direction: commence Raven syntax-tree output when its dependencies are
ready. Validated emitters can gain Raven output before the entire CLI has been
ported. Start with a compilable node hierarchy and its authored Raven runtime
foundations, then validate generated behavior with shared C# tests. Do not count
text emission alone as a working Raven syntax-tree implementation, and preserve
C# output for the bootstrap codebase.

Validation: baseline **33 C# / 40 Raven tests**; final **48 C# / 56 Raven tests**
on .NET 11. The loader suite covers metadata/defaults, ordering, missing files,
required-attribute errors and precedence parsing. Independent repository-model
comparison and all existing 256-node/factory output comparisons pass. The first
runtime run exposed PORT-042; the translated loader algorithm is retained after
the shared binder correction. An isolated loader build and its 15 shared tests
also pass. The full Raven generator reports 40 warnings, plus 15 in NodesShared;
the required generator/compiler build passes with the fix included. No native
neoCLR execution, RavenDoc generation or website generation was performed.


### PORT-044: Raven green-node output and compiler stabilization

Add matching RavenGreenNodeGenerator APIs to the C# and Raven generator codebases.
They emit green nodes and factories from the existing models without replacing the
production C# generator path. Output retains typed/raw constructors, ordered slots,
abstract/inherited properties, visitor dispatch, red creation and identity checks.
Helpers are explicitly private in Raven. Explicit parent-type aliases avoid
collisions between red and green node names.

Shared C# tests parse emitted Raven for all 256 repository models, compare exact
Raven node/factory output and compile/run a generated hierarchy against a focused
runtime-contract fixture. The production runtime port, Raven red/visitor/rewriter
output and CLI output selection remain subsequent slices.

The compile/run probe drove fixes in generic override matching, overridden method
candidate suppression, covariant-return binding/emission, nominal nullable-reference
constraints and constructor-initializer target typing. Focused tests protect each
behavior. Existing absent-slot behavior is now explicit in both generator output
paths and the C# runtime through nullable slot-array/GetSlot annotations. The binder
and emitter have not been ported yet; their translations must carry the fixes.
See [the readiness investigation](../../investigations/raven-syntax-output-readiness.md).

Pre-change baselines: **48 C# / 56 Raven generator tests**, **14 override tests**,
**41 constraint tests**, and **23 constructor-initializer tests**. Modern .NET is the
execution target. Native neoCLR covariance remains an explicit capability/metadata
gap rather than a permanent language exclusion. Reference/website source docs,
Runtime Contract and CLI bridge documentation are updated.


Compiler validation: **34 focused constructor/override checks** and **169 adjacent
semantic, generic, constraint and green-node checks** pass on .NET 11. The required
generator/compiler build passes. The full baseline stops in its first 74-test batch
with the previously recorded
AccessibilityDiagnosticsTests.PublicDelegateWithInternalSignatureTypes_ReportsRAV0501
failure (missing delegate-signature accessibility diagnostics); 73 tests in that
batch pass. This is not a claim of a clean full baseline. RavenDoc/site generation
was not invoked; project builds did emit intermediate Raven.Core documentation
through the compiler's project settings despite documentation-suppression properties.


Final generator validation: **50 C# / 58 Raven tests** pass, including exact output
parity for all repository models and compiling/executing each emitter's generated
hierarchy. The translated tool builds with 42 warnings, plus 15 in NodesShared.
An additional **17 target-capability/target-typing tests** pass, including shared
override binding under .NET and neoCLR selection with host references. These
semantic-only fixtures do not establish native core admission or native execution.
Compiler stabilization is committed separately as `5c9de9d5c`; this output slice
retains the C# driver and leaves production runtime/red/visitor output next.


### PORT-045: Stabilize reused expression-property override getters

The fresh pre-visitor baseline exposed an intermittent runtime failure in PORT-044:
the C# generator suite failed to load SampleSyntax because get_Keyword did not
implement the inherited abstract getter, while the Raven suite initially passed.
Repeated isolated runs reproduced the failure, and both suites were subsequently
observed failing. Inspection showed a nonvirtual emitted getter despite an
`override` property declaration. Temporary assembly/source capture was removed
before committing; no emitted-instruction assertions were added.

Expression-bodied property binding reused its canonical getter without refreshing
modifiers, unlike block-bodied accessor binding. It now refreshes static and
virtual/override/sealed/abstract flags while retaining identity. The shared generated
hierarchy test now covers diagnostics-first and derived-property-query-first orders,
asserts getter identity and virtual/override symbol shape, then executes the tree.
This is a shared C# binder correction to retain when that component is translated.
The generator source and generated Raven algorithms remain unchanged.

Validation: targeted compiler build passes; **51 C# / 59 Raven generator tests** and
**49 adjacent property/override compiler tests** pass on .NET 11. The prior broader
baseline's delegate-accessibility failure remains separately recorded; this scoped
fix does not claim a clean full baseline or native neoCLR execution. Visitor output
remains the next generator dependency; this runtime gap was fixed before extending
it. No RavenDoc or website generation was invoked for this slice.

The two generated-hierarchy query-order cases also pass in three fresh test-host
runs per implementation (12 case executions across six processes), addressing the
intermittent failure observed before the fix.


### PORT-046: Restore delegate signature diagnostics on member reuse

While validating the visitor-output slice, the previously recorded baseline
failure was reduced to the early member-reuse return in both delegate declaration
paths. Existing Invoke/constructor symbols prevented the current declaration
binder from receiving signature accessibility diagnostics. Reuse now validates
the existing Invoke signature into that binder's bag without replacing members.

The original public-delegate regression now passes. Four added query-order tests
cover top-level/nested public delegates, declaration queries before diagnostics,
repeated diagnostic reads and stable Invoke/constructor identity. The focused
baseline was **29 passing / 1 failing**; after the correction, **44 accessibility,
delegate semantic and delegate runtime tests pass** on .NET 11. Shared semantics
and .NET defaults are unchanged. The unported binder/semantic-model implementations
must retain this fix. Broader baseline results are recorded separately as they
complete; the focused result is not a claim that the whole baseline is green.


### PORT-047: Align primary-constructor attribute coverage with required metadata

The broader baseline passed its first four batches (354 tests), then stopped on
one record case in a 102-test batch. The type correctly carried synthesized
RequiredMemberAttribute, but the constructor-target test asserted an entirely
empty type attribute list. The assertion now excludes the constructor marker
specifically, while retaining exact constructor marker/value and diagnostic checks.
No compiler or language behavior changed. All **24 AttributeBindingTests pass**
on .NET 11. This is targeted coverage cleanup, not a full-baseline success claim.


### PORT-048: Generate Raven visitor partial declarations

Both NodeGenerator implementations now provide RavenVisitorGenerator for generic
and non-generic visitor source in red/public or green/internal namespaces. The
translation keeps the existing C# emitter's ordinal transitive-descendant dispatch
and omits abstract roots without concrete descendants. Authored runtime partials
own DefaultVisit, traversal entry points and token/list handling. Production CLI
selection and existing C# output remain unchanged.

Shared C# tests parse repository-wide output in both namespaces, compare exact
output from both emitter implementations, and exercise a three-level generated
green hierarchy. Runtime checks cover direct Accept, abstract root/intermediate
dispatch, unknown-node fallback and inherited concrete DefaultVisit behavior in
both diagnostics-first and declaration-query-first orders. Red visitor validation
is parse/parity only; the production syntax runtime and red-node/rewriter Raven
output remain future slices. No new language rule or target-specific encoding is
introduced, and no native neoCLR execution is claimed.

Validation: **57 C# / 65 Raven generator tests pass** on .NET 11, including generated
visitor execution. The required `scripts/codex-build.sh` succeeds. The first full
translated-generator build exited without diagnostics; a confirmed terminal retry
using an immutable compiler-host snapshot succeeded (42 warnings, zero errors).
No warning identifies the new visitor emitter. The cause of the first exit is not
established. Whitespace formatting and diff checks completed.

The broader baseline rerun has passed the formerly failing constructor-attribute
batch and remains in progress; this slice does not claim a green full baseline.
No RavenDoc/site generation was explicitly invoked. The required build/baseline
project graph still emits intermediate Raven.Core documentation from its project
settings despite the existing suppression wrapper.


### PORT-049: Preserve green rewriter list behavior

Reviewing the authored runtime for Raven rewriter output found two production
C# defects: list tokens used the generic result-visitor hook rather than the
concrete token hook, and every list rewrite allocated a new list. Focused tests
reproduced both (**10 passed / 2 failed** before the correction).

List rewriting now dispatches nodes, tokens, trivia and nested lists through their
appropriate hooks, allocates only after a replacement/removal, omits removed nodes,
and preserves list diagnostics/annotations and order. Default trivia rewriting
preserves the trivia. Tests cover unchanged tree identity, token-list hook dispatch,
replacement/removal, metadata retention and nested-list/trivia identity. The
production authored runtime has not yet been translated; retain these corrections
when porting it. The generated Raven runtime-contract fixture exercises the same
identity, replacement and removal principles. These are shared syntax semantics,
not target runtime changes; .NET defaults remain unchanged.

Validation: the focused runtime tests pass (**14 tests**); the combined visitor,
syntax-list, annotation and green-diagnostic suite passes **27 tests** on .NET 11.
The targeted compiler build passes. The broader baseline remains in progress;
these results do not establish a fully bootstrapped compiler or native execution.


### PORT-050: Generate Raven syntax rewriter partial methods

Both generator implementations now emit Raven rewriters over the generated
visitors. They preserve ordinal transitive abstract dispatch, return unknown nodes
unchanged independently of DefaultVisit overrides, preserve explicit kinds, route
slots through the matching token/list/node hooks, and call Update for identity.
Optional slots skip absent children; required green lists assert the authored
nullable VisitList result is present. A compile probe caught the missing assertion
before it was corrected in both emitters; compiler nullability was not weakened.

Shared C# tests parse all repository red/green output and compare exact output from
both implementations. The generated green fixture covers generic and typed child
slots, list and token replacement, node removal, list-element deletion, unchanged
tree identity and unknown-node fallback under both semantic query orders. The
production authored runtime, Raven red-node output and CLI output selection remain
separate work. Existing C# output is retained. No language-rule change or native
neoCLR execution is claimed.


Validation of this output exposed an intermittent compiler failure: an override on
DropLeafRewriter was rejected after an earlier lookup marked the partially declared
base rewriter method nonvirtual. Temporary tracing confirmed that lookup had run
before base visitor signatures existed. FindOverrideCandidate now invokes the
existing compiler-owned member-signature completion path before testing candidates.
The tracing was removed. Reduced partial generic query-order coverage and the
shared generated-runtime fixture retain the regression; the C# binder is not yet
ported and its future translation must retain the fix. No public API or target
encoding changed.

Validation: **61 C# / 69 Raven generator tests pass** with the corrected compiler.
Four additional full C# generator-suite processes pass (244 test executions),
checking the previously intermittent hierarchy failure. **86 adjacent override and
partial-type tests pass**, including runtime coverage. The translated generator
build succeeds (42 existing warnings, zero errors), the required build script
succeeds on retry, and the final targeted compiler build succeeds. Formatting and
diff checks pass. The first required-build invocation stopped without a compiler
diagnostic; no cause is claimed.

The broader baseline subsequently stopped at four metadata documentation tests
because the temporary no-doc wrapper suppressed ordinary C# XML sidecars as well
as RavenDoc output. Restoring normal C# XML output and narrowing the wrapper fixed
the fixture prerequisite: **all 20 MetadataReferenceResolutionTests pass** without
RavenDoc/site generation. No compiler/test expectation was weakened. A fresh full
baseline on the completed slice remains required; prior mixed-worktree batches are
not a final all-green baseline claim.


### PORT-051: Stabilize nullable generic bounds and generic null patterns

The red-node output probe exposed two compiler gaps. A constrained child-cache
cast from SyntaxNode to T failed for `where T: SyntaxNode?`, and generic null
patterns attempted to use Nullable<T>.HasValue on a generic parameter builder.

Nominal base/interface queries now unwrap nullable reference annotations on bounds
(and the queried base), retaining nullable value-type identity and unrelated-cast
rejection. The initial reduced baseline was **11 passing / 2 failing tests**.
The test matrix also covers nullable source casts to prevent regressing the green
slot helper. CLI generic null tests now box the generic value before comparing
with null; concrete nullable/union paths remain unchanged. The new runtime test
failed before correction and covers references, values, nullable values and
nullable reference bounds, for both is-null and is-not-null.

Validation: **55 semantic tests** and **14 focused/adjacent runtime tests pass** on
.NET 11. Targeted compiler builds, whitespace formatting and diff checks pass.
The generated red probe now emits successfully, but still fails at runtime with
a NullReferenceException in its generic ref child-cache helper; that separate
issue remains under investigation before committing the red emitter. The generator
suite at this point has **62 passing / 1 failing tests**, so no complete red-output
validation is claimed.

SemanticFacts and the CLI emitter are not yet ported; their future translations
must retain these fixes. The nominal relationship change is shared across targets;
neoCLR's native generic null-test representation remains target-owned. The CLI
bridge documentation records the boxed encoding and its replacement intent. No
native execution or completed bootstrap is claimed.


## PORT-052 — qualified source lookup and constructor-initializer ownership

The Raven red-node probe exposed a missing `: self(...)` call. Qualified source
types could appear absent during reentrant declaration lookup because canonical
metadata lookup intentionally omits source types at that point. Qualified
expression lookup now falls back to the indexed source declaration in the same
namespace, preserving arity and canonical metadata/target-provider selection.

Retaining diagnostics also exposed provisional initializer errors against
incomplete class hierarchies. Explicit constructor initializers now bind once per
semantic model after declaration binders are ready. Their diagnostics and cycle
errors belong to the model's declaration bag, not a replaceable class binder.
The implementation is isolated in SemanticModel.ConstructorInitializers.cs.
Constructor-initializer symbol queries complete declarations without eagerly
binding ordinary method bodies. No syntax or target-default changes are involved.

The reduced negative baseline had **182 passing / 2 failing tests**: invalid
qualified constructor calls lost their diagnostics in both compilation and document
queries. Focused tests now cover cross-file declaration order, unrelated global
names, persistent invalid-initializer diagnostics, emission rejection and existing
self/base delegation behavior. The generated red runtime probe now passes.

These components are not yet translated. Their Raven ports must retain the shared
lookup and initializer behavior; the neoCLR target consumes the same binder.
Validation executes on modern .NET, not a native runtime. The broad baseline
started before this slice stopped at RavenDocGenerationTests' source-only
extension-indexer link assertion; this is not a clean full-baseline claim.

Final focused validation: **303 adjacent compiler tests** and **63 C# generator
tests pass** on .NET 11, including the generated red-node runtime probe. Targeted
compiler builds, required generator/build script, whitespace formatting and diff
checks pass. The red emitter and its shared fixture are committed in the following
slice after validating the translated generator.


## PORT-053 — Raven red-node declaration output

Both generator implementations now provide RavenRedNodeGenerator.GenerateNode.
Output preserves abstract/concrete hierarchy declarations, green and typed
constructors with `: self(...)`, private child/list caches, positioned token
wrappers, Update/With identity and generic/non-generic visitor dispatch. Concrete
Raven classes retain their default sealing. Abstract nodes can emit closed-hierarchy
attributes. C# production output remains available and unchanged.

Shared C# tests parse repository output, compare both emitters exactly and execute
a generated red/green hierarchy against small authored runtime fixtures. The probe
covers explicit kinds, nullable children, ordinary node lists, token/child/list
positions, parent links, cached identity, detached updates and red visitor dispatch.
It passes in compilation-first and semantic-model-first diagnostic orders. The
constructor tests additionally exercise incremental document diagnostics directly.
Optional tokens, token/separated lists and closed-hierarchy metadata are covered by
source parsing/parity here, not complete runtime execution.

Validation: **64 C# generator tests / 72 Raven generator tests pass** on .NET 11.
The complete Raven tool library was rebuilt with an immutable C# compiler snapshot
from f2b613a41, then the shared suite was rerun. The required generator/build script,
targeted builds, whitespace formatting and diff checks pass. The tool rebuild
retains 42 existing source warnings and has no errors. No native execution or
completed compiler bootstrap is claimed.

Raven red factories, production syntax-runtime translation and CLI output-mode
selection remain subsequent slices. This fixture is deliberately not presented as
the production syntax runtime port.


## PORT-054 — cold source extension discovery

The broad baseline's RavenDoc source-indexer link failure was reduced to a compiler
API regression without running documentation generation: after adding an import
tree, LookupApplicableExtensionMembers returned no source extensions until full
diagnostics ran. The reduced baseline was **5 passing / 1 failing tests**.

Extension lookup now discovers candidate source files from a per-namespace syntax
index and ensures their member signatures before enumeration. Anonymous extensions
are indexed even without a declared type name; an explicit regression caught that
omission. Attributed source types/methods are conservatively included for CLI-style
extension declarations. Plain unrelated type files are excluded: the incremental
regression suite caught an initial over-broad implementation that declared 31 files
where the existing limit was two. The final index preserves demand-driven binding.

Tests cover cold/warm queries after AddSyntaxTrees, exact/prefix filters, methods,
properties, indexers, anonymous extensions and attributed source methods. The
original RavenDoc generation test has not been rerun; validation uses compiler API
and runtime tests, so a clean full baseline is not claimed. No documentation/site
generation is required for this follow-up.

This is shared compiler behavior, not target policy or new syntax. The C# binder,
compilation and source index are not yet translated; carry the fix into their Raven
ports. .NET remains the default; no native runtime validation is claimed.

Final validation: **456 compiler tests pass**, combining constructor delegation,
qualified/canonical lookup, incremental binder/compilation reuse, extension lookup,
source/metadata extension semantics and indexer runtime behavior. Both generator
suites were revalidated against this compiler: **64 C# / 72 Raven tests pass**.
Targeted builds, whitespace formatting and diff checks pass on .NET 11.

## PORT-055 — Raven red factory output

Both generator implementations now emit Raven red syntax factories alongside red
node declarations. Automatic overloads preserve explicit kinds, default tokens,
missing optional tokens and nullable children. XML definitions retain parameter
order, token/null defaults, aliases and escaped summaries. Abstract nodes return
no factory; malformed unsupported defaults retain the existing error contract.
The emitter is a partial class so factory logic remains separate from declarations
without duplicating type mapping or naming helpers.

Shared C# tests parse both factory modes for every repository node and compare
complete output between implementations. The generated fixture executes full and
convenience factories, aliases, default tokens, null children and lists under both
compilation-first and semantic-model-first query orders. Optional missing tokens
have source-level coverage. This is fixture runtime validation, not a completed
production syntax-runtime port. CLI selection and production runtime translation
remain separate work; C# generation remains intact.

The Raven translation explicitly unwraps nullable factory definitions within their
null guard. Default Raven nullability intentionally does not narrow after a null
check, so this follows the documented rule rather than introducing a language
change. No target policy changed; .NET remains the default.

Validation: **67 C# / 75 Raven generator tests pass on .NET 11**, including exact
repository output parity and generated factory execution. The required generator
build script, full Raven generator build, whitespace formatting and diff checks
pass. The Raven generator build retains warning diagnostics (46 warnings, zero
errors). No RavenDoc/site generation or native neoCLR execution was performed.
The broad baseline caveat recorded in PORT-054 remains unchanged.

## PORT-056 — complete Raven syntax output and driver selection

The runtime dependency audit found that the production source set could not yet
be assembled from the driver, and token factories still lacked Raven output.
Both generator codebases now have a pure source-set assembler which retains all
node/factory models, additional permitted hierarchy types and visitor/rewriter
variants. It produces 985 files for the repository models. C# filesystem/CLI
orchestration calls that assembler through `--raven-syntax-tree <directory>`;
validation and CLI porting remain separate work. C# stays the default output.

The explicit mode owns only `*.g.rvn` in `generated` and
`InternalSyntax/generated` beneath its destination. It cleans stale generated
Raven files and preserves authored files, C# output and the C# generation stamp.
A two-run CLI probe verifies deterministic contents and those ownership boundaries.

Runtime coverage found and corrected missing namespace qualification in green
token output. Literal review also found that Raven factory/facts text must escape
`$` to avoid interpolation; both emitters now preserve dollar signs, quotes,
backslashes and control characters. This fixes generator output, not a language
rule. Shared tests execute the generated token factory/facts code on .NET and
parse the entire source set. Cross-implementation tests compare all paths and
contents. The production runtime dependency closure remains the next porting work;
these tests do not claim that all generated nodes compile against a production
Raven syntax runtime yet. No target policy changed.

Validation on .NET 11: **69 C# / 78 Raven generator tests pass** (the two new C#
output tests were rerun after extending keyword-lookup coverage). Adjacent
syntax-facts/lexer coverage passes **143 C# / 146 Raven compiler tests** after
regenerating and rebuilding the Raven compiler port. The required build script,
full Raven tool build, formatting and diff checks pass. Raven builds retain
warning diagnostics: 50 in the generator, 403 in the existing compiler port,
zero errors. A final CLI probe verifies 985 stable files across two runs,
stale cleanup, missing-argument failure and preservation of authored/C# files
and the C# stamp. No RavenDoc/site generation or native neoCLR execution was
performed; the broad baseline caveat in PORT-054 is unchanged.

## PORT-057 — encoded string payload value semantics

The next dependency leaf of the syntax runtime is the encoded string payload used
by parsing, binding and hover formatting. `EncodedStringLiteralValue` is now a
sealed positional record class in C# and Raven, retaining text, encoding and the
interpolation marker. The encoding enum is ported alongside it. This follows the
porting directive for immutable data objects while retaining reference-type
storage. Constructor parameter names now match their properties, consistent with
the other positional record ports; current production call sites are positional.

The prior payload class used identity equality, so independently created equal
payloads also made containing lexer tokens unequal. Two focused regressions fail
before the change. Shared C# tests cover all three equality fields, ordinal text,
null/unrelated values, typed equality, operators, matching hashes, hash-set
membership, sealed reference-type shape and equality of tokens containing the
payload. `Token` itself is unchanged. Existing encoded-string diagnostics,
byte-emission and hover-formatting coverage validate the production consumers.

This is shared syntax data before target lowering, with no new language syntax or
runtime mapping. .NET remains default. The class is now part of the Raven compiler
port; the production expression parser and node runtime still require translation.

Validation on .NET 11: **104 shared token/lexer tests pass against each compiler
implementation**, plus **17 C# compiler tests** for encoded-string diagnostics,
byte emission and hover formatting. The initial baseline was 7 passing tests;
the two new equality regressions failed before the record conversion. Seed and
Raven project builds, formatting and diff checks pass. The first Raven project
build exited without diagnostics; its process was confirmed terminal, the record
compiled independently, and a retry using an immutable copy of the rebuilt seed
passed with 403 existing warnings and zero errors. No native neoCLR execution,
RavenDoc/site generation or clean full-baseline claim is made.

## PORT-058 — stabilize separated-list runtime contracts

The dependency review found two local defects before translating the list
runtime. `IsSoundSeparatedList` used node count as total slot count, rejecting
valid multi-node and trailing-separator lists. It now checks the complete
alternating sequence once without allocating a temporary array or enumerating
again. `GetSeparator` bounded indices by node count minus one, rejecting a stored
trailing separator; it now bounds against half the underlying slot count,
retaining constant-time checks and rejecting negative/out-of-range indices.

The list representation already supports trailing separators; this does not
change the language grammar's permission for them. Focused tests cover empty and
default lists, one/multiple nodes, trailing separators, invalid initial tokens,
adjacent nodes/tokens, wrong separator kinds at the end and wrong node types.
Accessor tests cover retrieval and invalid indices. The API docs explain the
node-count/slot-count distinction and trailing-separator behavior.

Validation on .NET 11: the adjacent baseline passed **9 tests**; the new soundness
cases reproduced **4 failures**, and the accessor cases reproduced **2 failures**.
After both fixes, **18 focused/adjacent tests pass**. The targeted core build,
whitespace formatting and diff checks pass. This is shared compiler syntax
behavior, not target policy; native neoCLR was not executed. Neither list helper
nor separated-list runtime is translated yet: their Raven ports must carry these
corrections and reuse the new C# tests. No RavenDoc/site generation was run.

## PORT-059 — source alias ownership during bootstrap binding

The production syntax-runtime translation exposed a bootstrap collision: a
qualified alias could retain a type from the referenced C# compiler assembly
instead of the matching Raven source declaration. Direct qualified base types
already selected source correctly. The alias path ran while declaration
completion was suppressed and accepted the metadata candidate too early.

Alias lookup now requests the exact indexed non-generic source candidate before
retaining metadata. Existing declaration guards handle re-entry; this does not
introduce eager whole-compilation declaration binding or a new public API.
Regression tests query the derived declaration before diagnostics, verify that
its base belongs to the source assembly, and exercise access to an internal base
member. Both file orders and direct/aliased base names are covered. The two alias
cases failed before the correction; direct qualification already passed.

Validation on .NET 11 rc1: **20 symbol-lookup tests and 155 adjacent namespace,
import, alias and incremental-compilation tests pass**. The pre-change lookup
baseline passed 16 tests. Core and compiler-driver builds, whitespace formatting
and diff checks pass. This is shared binding behavior before target lowering;
no native neoCLR execution was performed. The binder is not yet ported, so the
fix currently belongs to the C# bootstrap and must accompany its later Raven
translation. No RavenDoc/site generation was run.

The next runtime slice is still uncommitted: 27 authored Raven node, token,
trivia, list and visitor files parse without syntax errors, but semantic closure
and runtime parity are not established. Generated declarations, node methods,
rewriters and tree/diagnostic integration remain dependencies. Passing parser
checks must not be reported as a working syntax runtime, and bootstrap metadata
must not silently stand in for missing Raven declarations. The prior 54-test
node/list/annotation baseline passed before starting this translation.

## PORT-060 — trailing-trivia lookup and positions

Translating node navigation exposed two existing runtime defects. `FindTrivia`
stopped at the token's full span before checking trailing trivia, and a token's
trailing-trivia list started after token width without accounting for leading
trivia. Lookup now excludes only token text; the trailing list starts after both
leading width and token width. Both corrections are present in C# and the pending
Raven runtime translation. Public API shape and language syntax are unchanged.

Two focused regressions failed before the corrections. They cover tokens with
and without leading trivia, every position in trailing whitespace, token text,
leading trivia and the exclusive end boundary. **56 node/list/annotation tests
pass on .NET 11 rc1**, including both regressions. The earlier 54-test baseline,
targeted core build, whitespace formatting and diff checks pass. This is shared
syntax behavior; no native neoCLR execution or RavenDoc/site generation was run.

Runtime port work remains uncommitted and unvalidated semantically. The node
navigation methods, source-text writer and red rewriter are now translated too;
a parser-only check of all authored Raven compiler files reports zero errors.
The updated-seed full semantic pass exited 1 without printed diagnostics. A
second project-input pass was stopped after inspection showed that project
documentation options can schedule output even with `--no-emit`; subsequent
analysis uses explicit source inputs to avoid documentation generation. No successful
runtime build or shared-test parity is claimed for these pending files.

The pending `SyntaxReplacer` translation also parses. A reduced conditional-access
probe (`root?.Child.Width`, with nullable `root` and nonnullable `Child`) reports
RAV0402 on `Child.Width`: the parser ends conditional access before the following
member, and nullable conditional binding currently supports only a single access
or invocation. The existing **10 conditional-access runtime tests pass** but do
not cover this chain. Fix short-circuit chain ownership in parser/binder and add
observable null/non-null and evaluation-order coverage before translating this
case into a workaround. Parentheses must remain an explicit chain boundary;
carrier access and both target implementations also need review.

## PORT-061 — conditional-chain stabilization (compiler slice validated)

The syntax-runtime port's `token?.LeadingTrivia.Width` exposed a missing
conditional-access chain boundary. Parsing now keeps subsequent member,
invocation and index trailers in the conditional branch; parentheses and other
postfix operators terminate it. Nullable and carrier binding share explicit
receiver-driven traversal. No ambient binder receiver state is introduced.

A new `BoundConditionalReceiverExpression` represents the already-evaluated
non-null receiver. The first emission implementation exposed why receiver
object identity is insufficient: lowering can copy executable receiver nodes.
The explicit marker survives generated rewrites and prevents re-evaluation.
The CLI emitter walks the branch's receiver chain from that supplied value.
Operations expose `ConditionalAccessInstanceOperation`, and member-reference
operations retain their instance as a child so cold semantic queries and
operation walkers can observe the complete chain.

Carrier tests exposed two additional existing defects: Optional extraction used
output-case metadata when the mapping changed payload type, and nested expression
generators lost the carrier payload local. Extraction now uses input metadata;
output construction remains separate. Payload locals use the existing lexical
emission scope instead of per-expression mutable overrides. Shared semantics
apply to both targets; only modern .NET execution is validated here.

The initial 10-test conditional-access baseline passed. Reduced chain tests failed
with RAV0402 before the parser/binder changes. New behavior tests cover null and
non-null receivers, chained calls/indexes, nested nullable access, nullable value
receivers, skipped arguments, single receiver evaluation, discarded values,
parenthesis boundaries, syntax round-tripping, cold type/operation queries and
Optional/Result success/failure with changed payload types. **44 focused tests and
337 tests in the final adjacent selection pass on .NET 11 rc1** (overlapping
selections, not additive totals). The adjacent selection covers conditional
access/attributes, nullable conditionals, carriers, propagation, pointers and
operations. A diagnostic-span regression found during consolidation was corrected.

The required generator/build script passed, and bound visitors/rewriters were
regenerated. Targeted builds, whitespace formatting and diff checks pass. The
repository baseline stopped after 68 successful batches with one stale
`SyntaxTriviaTest.TokenAttachedTrivia_HasCorrectPositions` assertion in the next
batch (`/tmp/node-runtime-chain-baseline.log`). It expected offset 6 after
`"  return"`, rather than offset 8 including leading trivia; this follows from
the previously committed trivia-position correction. The expectation is being
updated with empty/space/tab leading-trivia cases. No clean full-baseline result
is claimed yet. RavenDoc/site generation is disabled;
ordinary XML comment sidecars remain enabled for bootstrap metadata. Language,
grammar, website-reference text, operations API, CLI bridge and changelog notes
are updated; token highlighting does not need a new token rule.

The 31-file authored runtime translation remains uncommitted. The direct-source
semantic analysis preceding this fix completed with 89 errors, distinguishing
remaining dependencies/translation issues from parser success. It must be rerun
using the stabilized seed, then complete the missing runtime dependencies and
run shared C# tests against the Raven implementation. The binder/parser/emitter
are not ported yet; their eventual translations must retain these corrections.

Follow-up while the baseline runs: the internal syntax rewriter and public
syntax walker are translated (33 authored runtime files pending), and all
currently authored Raven compiler files pass parser-only checks. The stabilized
seed's direct-source semantic analysis completed with **83 errors**, down from
89; this is still not a working runtime build. The pass preceded these last two
translations.

Two independent reduced repros identify further stabilization work:
`func Get() -> Node => null!` reports RAV1503 despite the reference-suppression
contract, and `a![0]` reports RAV0030 because the bang/index combination is
recognized as a macro form. Bracket macro arguments are currently documented as
reserved, unimplemented design direction. Reconcile that reservation with
ordinary suppression/indexing before changing port source syntax. Simple alias
and aliased override probes with bootstrap metadata (including multiple files)
succeed; the remaining runtime override diagnostics need a more representative
reduction rather than assuming another alias-resolution bug.

Bang disambiguation now has an explicit syntax rule documented in
`bang-resolution.md`: `foo!(...)` and `foo![...]` retain their macro-shaped
interpretation regardless of a nullable value with that name. The port uses
`(a!)[i]`, `(b!)[i]` and `(Green!)[index]` where explicit unwrapping followed by
indexing is intended. Conditional invocation/indexing remain `foo?(...)` and
`foo?[...]`. A direct compiler probe accepts all four conditional/parenthesized
value forms (with the expected two suppression warnings). Thus the indexing
case is an intentional syntax distinction, not a compiler nullability defect.
The separate target-typed `null!` repro remains unresolved.

The refreshed direct-source analysis includes **70 Raven files** and completes
with **81 errors** (`/tmp/node-runtime-analysis-current.log`). This is a larger
source set than the preceding 83-error run, so the counts are not a like-for-like
measure of stabilization. Remaining errors include missing generated/source
ownership, nullability annotations, override matching, method hiding, target-typed
`null!`, and ordinary out-value copying. No runtime parity is claimed.

A separate compiler-API probe isolates the nullable-array alias override defect:
`Green?[]` and `G?[]`, where `alias G = Shared.Green`, resolve to array symbols
whose nullable element wrappers contain respectively the source type and its
alias. The alias targets that same source type. `SymbolEqualityComparer.Default`
returns false, while `IgnoringNullability` returns true. The current comparer has
structural array handling but no structural nullable-wrapper handling when
nullability is included; wrapper names retain the alias spelling. The next fix
must preserve nullable distinctions and equality/hash consistency, with regression
coverage for alias-based overrides, rather than discard nullability to make the
port compile. Probe: `/tmp/raven-alias-inspect.log`. This diagnosis does not yet
establish that all remaining override errors share this cause.

Nullable alias regression preparation: the existing focused equality/override
baseline passes **21 tests** (`/tmp/nullable-alias-baseline.log`). The new
`NullableAliasSignatureTests` covers nullable reference/value/constructed-generic
aliases, array and jagged-array nesting, equality/hash collection lookup, and
cold-versus-diagnostics-first override queries. All **11 cases fail** against the
current compiler. These exact C# test methods were compiled and invoked in an
isolated temporary harness referencing the existing compiler/test binaries
(`/tmp/nullable-alias-regression-before.log`); the repository test assembly and
ongoing full-baseline binaries were not rebuilt. The tests remain uncommitted
until the fix and normal test-runner validation are complete.

The stale attached-trivia expectation is corrected in `3ffdc66ee`, with **42
adjacent syntax tests passing**. Nullable alias identity is corrected in
`501fb3e58`: **41 focused and 185 adjacent tests pass** (overlapping selections),
including the 11 cases first reproduced in the normal test runner. Nullable
wrappers now compare/hash their underlying semantic type; existing equality
across differing nullable ABI projections remains intact. The comparer is not
yet translated to Raven; its future port must preserve this shared rule.

The macro-adjacency clarification additionally applies to every macro name,
not just keyword aliases. Tests cover ordinary/qualified names, spaces/tabs/
comments, and declaration positions; `if !foo()` remains ordinary syntax while
`if! foo()` is an expression-header macro candidate. During negative declaration
coverage, malformed type-member recovery was observed to drop the final closing
brace in `ToFullString`; this is a separate recovery gap, not a reason to accept
spaced macro names. Adjacency tests assert the macro classification, while valid
expression cases also require diagnostics-free parsing and text round-tripping.

Macro adjacency (`7dfac1245`) passes **68 focused parser tests and 601 adjacent
macro/conditional-access/suppression tests** (overlapping selections). The
refreshed 70-file port analysis completes with **82 errors** in
`/tmp/node-runtime-analysis-nullable-alias.log`: relative to the prior 81-error
run, one ambiguous call moves from one `With` use to the next and one additional
`SyntaxToken.With` override diagnostic appears. The broader source/metadata
ownership and override failures are therefore not resolved by the nullable-alias
identity fix alone.

The next isolated gap is ordinary value copying from scoped references.
`GreenSpanHelper` assigns `span` and then `fullSpan = span`, but the compiler
mistook that copy from an implicitly scoped `out` parameter for a scoped-value
escape. The 38-test scoped baseline passed; eight added diagnostics regressions
failed with RAV0353 before the change. Restricting write-through assignment
escape checks to ref-like values now passes **51 focused tests**, including a
.NET runtime test proving that changing the source after the copy does not alter
the destination. Existing scoped ref-like escape rejection remains covered.
**267 adjacent ref-safety tests pass** (overlapping the focused selection), and
the original reduced `out int` CLI repro now analyzes successfully. The shared flow analyzer has not
yet been translated to Raven; the direct Raven helper needs no workaround.

Scoped value-copy correction is committed as `6ab6c9e1d`. Baseline continuation
uses `/tmp/raven-baseline-remainder.sh`, a temporary copy of the repository script
that starts at the failed batch (`SyntaxOwnershipContractTests` through
`TargetCoreSelectionTests`), uses the already built compiler-test assembly, and
then runs the unchanged remaining-project loop. Log:
`/tmp/node-runtime-chain-baseline-remainder.log`. This continuation includes the
subsequent validated fixes; it is not represented as one unchanged-snapshot full
baseline run. The first 68 compiler batches passed before the trivia assertion
stopped the original run.

The baseline continuation completed all **11 remaining compiler batches** and
passed **300 C# compiler-parity tests**. It is now building the unfinished Raven
syntax-runtime project for Raven parity; a clean port build is not established.

Target-typed `null!` stabilization has a **26-test passing baseline** and five
new C# diagnostics/semantic-query regressions that fail before the fix. Reduced
CLI probes cover expression/body returns, typed local initialization, assignment
and arguments. A separate `(null)!` probe reports RAV0103 (`null` is not in scope),
which needs independent parser investigation. The reference-target suppression
implementation and runtime-null regression are being prepared; ordinary null
conversions and nullable-value extraction must remain unchanged.

The baseline continuation is terminal: all remaining compiler batches and the
C# parity project passed, then the unfinished Raven project failed with **81
errors**. The ordinary `out`-copy diagnostic is absent after its fix. Later test
projects were not reached. This is not a clean repository-wide baseline or a
successful Raven runtime port; it is validation of the compiler slice plus an
explicit failure of the still-uncommitted dependency translation.

The target-typed `null!` implementation passes **32 focused tests**, including
runtime-null behavior and cold type/operation agreement after fixing two
available-state query regressions. The two negative conversion cases and **439 adjacent tests pass** on .NET 11
rc1 (overlapping the focused selection). The original `GreenNode` reduced
CLI repro now succeeds with RAV0403. A separate overload probe (`Pick(string)` /
`Pick(object)` with `Pick(null!)`) still reports RAV1501 when candidates supply no
common reference target. This is a remaining compiler gap to fix, not a language
restriction or a porting workaround. The `(null)!` parser gap remains separate.


## PORT-062 — green runtime null-input contracts

The direct translation exposed nullable operations on inputs that were annotated
non-null despite accepting null as empty. Green `SyntaxNode` slot arrays and
`SyntaxToken` trivia-enumerable inputs now carry honest nullable annotations in
both sources. The C# token convenience constructor's default-null trivia inputs
are nullable too, matching the Raven translation. Green `SyntaxList` still
requires an item array and throws `ArgumentNullException("items")`; its base
initializer uses an explicit null test in both languages to preserve that behavior
without nullable access on a statically non-null input.

The initial syntax-runtime baseline passed **50 tests**. New tests confirmed
three existing runtime behaviors and failed the nullable metadata check before
the correction. **63 adjacent tests pass** after the change. A follow-up test
strengthens null-trivia clearing coverage using a token with nonempty leading and
trailing trivia, checking that the opposite side and original token are preserved.
Raven parser validation reports zero errors; full Raven runtime compilation and
parity are still pending, so its mirrored runtime files remain uncommitted.

A full-source compiler-API probe now identifies the remaining override failure:
`GreenNode.With` uses source-owned types, but derived `With` signatures retain
aliases to the C# bootstrap `GreenNode` and `SyntaxAnnotation`. Nullable-array
identity is no longer the issue. Four reduced CLI probes reproduce the collision
for both namespace styles and both matching/different alias names. Permanent
regressions additionally vary syntax-tree order and assert signature ownership,
not just the absence of diagnostics. Logs: `/tmp/raven-port-signature-inspect.log`
and `/tmp/raven-alias-ownership-matrix.log`.

The strengthened null-input tests and existing symbol-lookup baseline pass
**24 tests**. All **eight new source-ownership regressions fail** before the
next alias fix, consistently finding bootstrap-owned types in derived signatures
(`/tmp/source-port-alias-ownership-before.log`).


## PORT-063 — source alias ownership during ordinary declaration setup

The exact indexed-source lookup added in PORT-059 ran only when namespace
completion was explicitly suppressed. During ordinary source declaration setup,
metadata lookup can also return a provisional bootstrap type. Removing that
narrow guard lets the existing exact-name declaration path select the source
symbol before an alias retains metadata. Existing re-entry guards remain in
charge; no public cache API or eager whole-compilation declaration pass is added.

All eight new ownership regressions failed before the change. **39 focused
symbol-lookup and nullable-alias tests pass** afterward, covering both source-file
orders, block/file-scoped namespaces, matching/different alias names, source-owned
return and nullable-array parameter types, and actual override matching.
**648 adjacent namespace/import/alias/incremental tests pass**, excluding
documentation-generation tests. The new 70-file semantic analysis uses
`/tmp/raven-source-alias-seed` and writes
`/tmp/node-runtime-analysis-source-alias.log` (results below). Validation ran on
modern .NET; native neoCLR execution was not tested.
This shared binder correction must be preserved when the binder itself is ported.

The initial broad adjacent filter included `NamespaceDocumentationTests`, which
can invoke documentation-site generation in temporary directories. That run was
explicitly interrupted after this was detected; no pass is claimed for it. The
replacement filter excludes `FullyQualifiedName~Documentation` and writes
`/tmp/source-port-alias-ownership-adjacent-no-docs.log`. Keep that exclusion in
future broad porting filters rather than assuming a namespace filter is docs-free.

The refreshed analysis is terminal with **47 errors** across the same 70 Raven
files. It contains **no RAV0307 override errors**, no RAV1504 assignment-type
errors, and no scoped out-copy diagnostic. Source alias ownership is therefore
materially improved in the real translation, not only the reduced fixture.
Remaining failures include missing generated/runtime dependencies, nullable
casts/annotations, method hiding, generic node conversion, and two newly exposed
RAV0924 diagnostics for nullable `params IEnumerable<SyntaxTrivia>?` inputs.
Nullable params-collection recognition needs stabilization; do not undo the
correct null-input annotations to conceal that gap. The port still does not
compile or execute as a complete syntax runtime.


## PORT-064 — nullable collector parameters

The translated green token methods intentionally accept nullable trivia
collections. Shared parameter validation inspected the nullable wrapper instead
of the collection, rejecting these methods with RAV0924; nullable local collectors
also lost expanded-call behavior. Validation now examines the underlying type
while retaining the declared nullable parameter type. Nullable value-type
collections remain distinct: `ImmutableArray<int>? ...` still collects nullable
values into `IList<ImmutableArray<int>?>`. Existing argument binding
already handles the underlying element type. CLI parameter-array metadata now
recognizes nullable arrays too.

The baseline passed **15 tests**. Three new semantic regressions failed before
the fix; **22 focused tests pass** afterward, including runtime checks for nullable
arrays, IEnumerable and IList collectors. Omitted arguments produce empty
collections, expanded arguments preserve element count, and normal-form null
arguments remain null. The runtime test uses explicit suppression after its null
guard, following Raven's existing explicit-unwrapping rules.

This is shared binder behavior with a CLI metadata correction, not a neoCLR-only
policy. Validation ran on modern .NET; native neoCLR execution was not tested.
The binder and emitter are not yet translated, so the correction must accompany
their future port. Existing Raven nullable-trivia signatures remain intact.
**483 adjacent invocation/overload tests pass**, using the overload-resolution
suite filter (including its runtime overlap) and excluding documentation tests.
The refreshed analysis removed both RAV0924 errors but exposed two RAV0307
failures in directive/skipped-token trivia, leaving **47 errors**. A same-order
comparison against the preceding compiler confirmed that source order alone did
not explain the difference. Further investigation is recorded in PORT-065.

Validation artifacts: `/tmp/nullable-params-baseline.log` (15 pass),
`/tmp/nullable-params-before.log` (three expected failures),
`/tmp/nullable-params-final.log` (22 pass), `/tmp/nullable-params-adjacent.log`
(483 pass before the final reference-only guard), and the two same-order full
analyses `/tmp/node-runtime-analysis-source-alias-sorted.log` and
`/tmp/node-runtime-analysis-nullable-params.log`. Formatting and targeted compiler
build pass. No documentation-site generation was run for this slice.

## PORT-065 — source ownership in preliminary imported signatures

The apparent declaration-completion inconsistency came from the preliminary
signature pass preferring metadata over an already-declared source type. A
bootstrap `DiagnosticInfo` in the base signature temporarily disagreed with the
source-owned parameter in its override. That caused the intermediate method to
lose its virtual flag, and derived overrides then reported RAV0307. Later symbol
queries completed the source signatures, obscuring the initial mismatch.

The fix changes ownership precedence in `ResolveExactImportedSkeletonType`:
registered source types precede metadata. Wildcard imports, exact imports and
qualified names all use this path. No eager declaration traversal, diagnostic
suppression, or Raven-source workaround is added. Broader experimental import
lookup changes did not fix the problem and were reverted.

The override baseline passed **18 tests**. Three focused preliminary-signature
regressions fail before this correction, including nullable array element
ownership. **65 focused tests pass** afterward. This is shared signature-binding
behavior; the pass is not yet ported and must retain this rule in its Raven
translation. Validation is on modern .NET, not native neoCLR. The refreshed
70-file analysis has **45 errors**, with no RAV0307 or RAV0924 diagnostics; the
remaining failures concern other runtime translation/dependency gaps. **1,187
adjacent import, namespace, alias, incremental, invocation, and override tests
pass**, excluding documentation-generation tests. The nullable-collector and
signature-ownership corrections are committed together as this stabilization
slice; the unfinished Raven syntax-runtime files remain uncommitted. Logs: `/tmp/skeleton-import-before.log`,
`/tmp/skeleton-import-focused-after.log`, `/tmp/skeleton-import-adjacent.log`, and
`/tmp/node-runtime-analysis-skeleton-import.log`.


## PORT-066 — default-token and trivia-list nullability

The red token's green reference can be null in a default struct value. Its field
is now explicitly nullable in C# and Raven; guarded Raven accesses use explicit
unwraps, preserving the existing default-token branches. Green trivia lists
accept a null array as empty, so their constructor input is nullable. Their
checked slot override returns a non-null node or throws for an invalid index.
Width is calculated once from the normalized array and reused for full width.
These are local contract/cleanup changes, not new language semantics.

The focused baseline passed **26 tests**. Added runtime checks passed before the
change while the nullable metadata assertion failed. **46 focused and adjacent
token/trivia/annotation/ownership tests pass** afterward. The compiler build and
Raven parser validation pass (zero syntax errors). Full Raven semantic analysis
now reports **31 errors**, down from 45. Conditional access on incorrectly
non-nullable token/trivia inputs is resolved. Remaining errors include a `Sum`
overload-selection issue (decimal result for an int-valued selector), nullable
token consumers in replacement code, and other existing runtime/dependency gaps.
The mirrored runtime files remain uncommitted until the runtime dependency slice
compiles. Validation is modern .NET only. Logs:
`/tmp/runtime-null-contract-before.log`, `/tmp/runtime-null-contract-after.log`,
and `/tmp/node-runtime-analysis-null-contract.log`.


## PORT-067 — numeric selector overloads and static extension calls

The direct `SyntaxTriviaList.CalculateFullWidth` translation exposed selection of
LINQ's decimal Sum overload for an int-valued selector. A reduced probe reproduced
it independently of the runtime sources. Overload ranking now compares callable
result conversions for synchronous lambdas whose candidate input signatures
agree, rather than treating an earlier candidate's provisional delegate as the
argument's natural type. The same helper covers nominal and structural callables.

The static form exposed an adjacent gap: type qualifiers were treated as implicit
extension receivers, and callback pre-inference stopped with multiple generic
candidates. Type qualifiers now contribute no implicit argument; ordinary
arguments infer each candidate's own type parameters, with natural bindings reused
within the pass. No Raven-port source workaround was introduced. The binder and
overload resolver remain C# and must preserve this behavior in their future port.

The initial overload baseline passed **71 tests**. Four of six new Sum cases
failed before the fix. **26 focused tests pass** now, covering int/long/float/
double/decimal results, static and extension calls, execution on .NET, declaration
order, value versus unit results, and ambiguity between unrelated numeric callback results. NeoCLR checks
exercise semantic binding of structural callables only, matching the existing
fixture; they do not validate its CLI profile or execute a native runtime.
Adjacent overload/pipe tests and a fresh 70-file analysis are running. Logs:
`/tmp/sum-selector-before.log`, `/tmp/sum-selector-final-focused.log`,
`/tmp/sum-selector-adjacent.log`, and `/tmp/node-runtime-analysis-sum-selector.log`.

The first adjacent run found three failures (527 passed). One exposed a lost
value-over-unit callback preference, now corrected and covered for both semantic
targets. Two stale tests expected `Predicate<int>` versus `Func<int, bool>` to
resolve without ambiguity; a reduced C# build reports CS0121 for that same call.
Those tests now require RAV0121 while retaining delegate-target and replay checks;
tautological non-negative counters were removed. See
`/tmp/callback-ambiguity-csharp.log`. The refined pre-inference path only expands
to multiple candidates when a lambda is present. **26 focused tests pass** in
`/tmp/sum-selector-verified-focused.log`; final adjacent and full-port validation
are running in `/tmp/sum-selector-adjacent-final.log` and
`/tmp/node-runtime-analysis-sum-selector-final.log`.

Final validation passed **534 adjacent overload, callback, and pipe tests**. The
final 70-file analysis reports **30 errors**, with the Sum selector conversion
error resolved. Remaining failures belong to nullable runtime consumers and
other existing translation/dependency gaps. Targeted builds and whitespace
formatting completed. No documentation-site generation was run.


## PORT-068 — nullable green-list slots

Green list `With` already accepts `GreenNode?[]`, and traversal/width calculation
already skip empty slots. Its constructor, storage and indexer incorrectly
claimed non-null children. Those annotations now agree in C# and Raven while
the array itself remains required. This removes the port's incompatible array
constructor call without altering nullable-slot behavior or adding conversions.

The baseline passed **29 tests**. New empty-slot traversal/width/update checks
passed before the change; the metadata assertion failed. **48 focused and
adjacent tests pass** after the correction; targeted build, whitespace formatting
and Raven parser validation pass. The fresh full-source analysis is still running
(`/tmp/node-runtime-analysis-green-list-slots.log`). The Raven runtime files
remain uncommitted while their dependency slice is incomplete. Modern .NET was
tested; native neoCLR was not executed. A separate reduced `out var` conditional probe succeeds, so the
remaining scope diagnostics require more specific reductions. Logs:
`/tmp/green-list-slots-before.log`, `/tmp/green-list-slots-after.log`, and
`/tmp/raven-out-scope.log`.


## PORT-069 — required structured-trivia child slots

Directive trivia and skipped-token trivia require child zero, while the general
green-slot API is nullable. Their red accessors and green `With` implementations
now explicitly assert the required slot before the existing cast in C# and Raven.
Reference suppression adds no runtime null check and preserves the existing
required-child invariant. This is a direct translation clarification, with no
new language behavior. The initial structured-trivia/ownership baseline passed
**44 tests**; post-change checks are running.

The PORT-068 analysis completed with **38 errors**. The incompatible green-list
constructor call is resolved; nullable indexed slots expose nine diagnostics in
span helpers, rewriters and red list accessors that previously assumed non-null
items. Those consumers require explicit invariant handling. PORT-069 passes
**53 focused/adjacent tests**, the targeted build, formatting, and Raven parser
validation. Modern .NET was tested. Its refreshed analysis is running in
`/tmp/node-runtime-analysis-required-trivia-slots.log`. The unfinished Raven
runtime sources remain uncommitted.


## PORT-070 — spans across empty green slots

The nullable-slot audit exposed a shared runtime defect: `GreenSpanHelper`
dereferenced empty boundary slots. Both sources now scan to the first/last
non-empty slot before trimming trivia; all-empty lists yield empty spans at the
supplied position. The baseline passed **35 tests**, and the new regression
failed with NullReferenceException before the fix. **44 focused and adjacent
tests pass** afterward, together with the targeted build, whitespace formatting,
and Raven parser validation (zero errors). Modern .NET was tested. The mirrored
Raven runtime remains uncommitted pending its dependency closure. The preceding
PORT-069 full analysis is still running and does not include this span change.
Logs: `/tmp/green-slot-spans-before.log`, `/tmp/green-slot-spans-after.log`.


## PORT-071 — typed-list elements and green rewrite buffers

Typed node/token/separated-list accessors now explicitly assert populated element
slots after indexing a general green list. The green rewriter's copy buffer is
`List<GreenNode?>`, matching its existing prefix-copy behavior for nullable slots.
Both changes are mirrored in Raven and preserve runtime behavior. Existing list,
slot, ownership and separated-list baselines passed **60 tests** across two runs.
Post-change checks pass **60 tests**, targeted build, whitespace formatting and
Raven parsing (zero errors). Validation is modern .NET only. A fresh full-source
analysis is running in `/tmp/node-runtime-analysis-typed-list-slots.log`,
including PORT-070 and this slice. The mirrored Raven runtime remains
uncommitted until its dependency closure compiles. The previous PORT-069 analysis completed with
**34 errors**; it did not include PORT-070's span correction.


## PORT-072 — inherited same-signature method ambiguity

The PORT-071 analysis completed with **25 errors**, down from 34, including the
still-ambiguous green rewriter calls. A reduced derived/base method pair reproduces
RAV0121 independently. Shared overload ranking now prefers the derived class
declaration when parameter signatures and generic arity agree and ordinary
argument conversions are tied. Different base overloads remain available.

The baseline passed **79 tests**. Four new semantic regressions failed before
the correction, varying source order and explicit `new`. A runtime regression
checks derived dispatch alongside a different inherited overload. Post-change
validation passes **84 focused tests**, including runtime execution on modern
.NET. Broader tests and fresh 70-file analysis are running in
`/tmp/derived-method-adjacent.log` and `/tmp/node-runtime-analysis-derived-method.log`.
Native neoCLR was not executed. The shared resolver is not yet ported; preserve this rule
in its future Raven translation. Logs: `/tmp/derived-method-before.log`,
`/tmp/derived-method-after.log`.

Final validation passed **527 adjacent overload/virtual/callback tests**. The
70-file analysis now reports **23 errors**, with both green-rewriter RAV0121
diagnostics resolved. Builds, formatting and diff checks pass. A follow-up
reduction succeeds for `FirstOrDefault()` on a source record struct but fails
for `FirstOrDefault(predicate)`; investigate overload inference rather than
working around that difference in Raven runtime sources.


## PORT-073 — annotation-only struct invocation results

`FirstOrDefault(predicate)` retained an annotation-only wrapper on a source
record-struct return value, incorrectly requiring nullable unwrapping. The shared
`NullableMetadataFacts.GetReturnType` invocation projection now returns the
underlying known value type for AnnotatedUnderlyingType, preserving declared
method annotations and genuine NullableValueType wrappers. This avoids changing
symbol identity, conversion caching or runtime ABI. Preserve this helper rule
when porting it to Raven.

The initial baseline passed **17 tests**. The predicate regression failed before
the correction while the parameterless form passed. Post-change checks include
genuine nullable struct results and execution on empty/populated sequences.
Logs: `/tmp/first-default-nullability-before.log` and
`/tmp/first-default-nullability-after.log`. **22 focused tests pass**, including
.NET runtime execution. Broader nullable/overload tests and refreshed full-source
analysis are running in `/tmp/first-default-nullability-adjacent.log` and
`/tmp/node-runtime-analysis-first-default.log`. Native neoCLR was not executed.

Final validation passed **753 adjacent nullable, overload, virtual-member and
runtime tests**. The 70-file analysis reports **22 errors**, with the predicate
FirstOrDefault conversion resolved. Builds, formatting and diff checks pass.
A separate reduced case still rejects `(Node)value` for `T where T: Node`,
with Node explicitly open; see `/tmp/raven-generic-base-cast-open.log`. Investigate
constraint conversions next rather than weakening the translated generic APIs.


## PORT-074 — class-constrained type parameter conversions

The shared reference-conversion classifier now follows declared class constraints
and chains through type parameters. It previously walked only BaseType, which
source type parameters do not expose, rejecting the direct generic translation
of node replacement code. Constraint traversal tracks visited parameters.
The conversion remains a reference conversion and does not admit unrelated
classes. Preserve this classifier behavior when porting it to Raven.

The baseline passed **83 tests**. Four regressions failed before the fix, covering
implicit/explicit syntax and direct/chained constraints. These and a .NET runtime
reference-identity test pass (**5 focused tests**). A negative unrelated-class
case also passes: **89 focused and adjacent tests pass** in
`/tmp/constraint-conversion-focused-final.log`. Broader conversion/generic/constraint/
overload validation is running in `/tmp/constraint-conversion-adjacent.log`, and a
fresh 70-file analysis in `/tmp/node-runtime-analysis-constraint-conversion.log`. Logs: `/tmp/constraint-conversion-before.log`
and `/tmp/constraint-conversion-after.log`. Native neoCLR was not executed.

The refreshed 70-file analysis completed with **19 errors**, down from 22,
resolving the constrained generic node conversions. Broader validation remains
running. A separate reduced LINQ tuple-label probe fails because unnamed tuple
expressions do not infer identifier labels; see `/tmp/raven-tuple-label-query.log`.
Investigate that language gap next instead of rewriting away tuple usage.

The broad run completed with **1,269 passing tests and one pre-existing failure**:
`GenericExtension_GetType_WithLambdaPredicate` used a redundant conditional access
after the non-null GetParameters array. The preceding compiler fails identically
(`/tmp/constraint-conversion-existing-failure.log`). Its sample now uses
`GetMethod?.GetParameters().Length`, preserving the first nullable receiver guard,
and removes a redundant public modifier. It is classified Target=DotNet. The
repaired test, adjacent member-binding class and new constraint cases pass
**14 tests** (`/tmp/constraint-conversion-cleanup-after.log`). No unchanged broad
run is claimed fully green; the only failure was separately reproduced and
repaired. The compiler correction and local fixture cleanup are committed as
this slice. No documentation-site generation was run.


## PORT-075 — inferred tuple element names

The direct `(node, index)` translation lost names required by subsequent LINQ
selectors. The shared tuple binder now infers unique identifier/member-access
names, suppressing duplicate and reserved inferred names while retaining explicit
labels and target tuple names. C# reference behavior was checked against the
[tuple reference](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/value-tuples)
and Roslyn's reserved-name classification. Tuple runtime mappings are unchanged.
Existing field/symbol lookup and highlighting need no new syntax or API; grammar
syntax is unchanged. The website reference index and type rules are updated
without running documentation generation.

The baseline passed **16 tests**. Three new name-inference cases failed and three
fallback cases already passed before the change. The reduced LINQ query now
compiles. Focused semantic/runtime checks, broader validation and full-source
analysis are pending. The binder is not yet ported; retain this shared behavior
when translating it. Logs: `/tmp/tuple-inferred-names-before.log`,
`/tmp/tuple-inferred-names-focused-final.log`.

The focused run passes **24 tests**, including .NET LINQ execution and neoCLR
structural tuple semantic binding (no native execution). Broader validation and
full analysis are running in `/tmp/tuple-inferred-names-adjacent.log` and
`/tmp/node-runtime-analysis-inferred-tuple.log`. The six name tests now query
GetTypeInfo before diagnostics to exercise cold binding; rerun that strengthened
filter after the current broader run completes. This slice remains uncommitted.

The broader run completed with **253 passing tests and one scripting failure**:
`RunAsync_UsesDefaultPreludeForLinqCollectionExpression` loads both the local
Raven.Macros assembly and NuGet version 0.1.16, reporting duplicate macro exports.
This needs a preceding-compiler comparison before attribution. Cold tuple query
checks are running in `/tmp/tuple-inferred-names-cold.log`; the full-source
analysis remains active.

All **six strengthened cold-query tests pass**. The full 70-file analysis completes
with **17 errors**, resolving both tuple-label failures. The scripting case
passes in isolation on both the preceding and current compiler; its broad-run
failure is process/reference-state dependent. `RuntimeMetadataReferenceResolver`
imports loaded host assemblies and ScriptOptions.Default captures them, while
the prelude can also resolve package macro assemblies. Do not claim the broad
run fully green: **253 cases passed**, with the one duplicate-export failure
tracked for separate scripting/reference-isolation work. Tuple feature checks,
formatting and builds pass, and no documentation generation was run.


## PORT-076 — class-constrained reference-type classification

The remaining GetRed null return is not a nullable member-API issue: source and
PE type parameters classified reference types only from the explicit class flag,
ignoring named class constraints. Both now use shared TypeParameterFacts traversal
for class and chained constraints, excluding object/ValueType/Enum roots and
interface-only bounds. It is cycle-protected and avoids provisional-state caching.
This foundational helper must be translated with both symbol implementations.

The baseline passed **25 tests**. Four new source/metadata regressions failed
before the fix; interface/value/enum negative cases already passed. Post-change
validation includes execution of a suppressed-null return with a class-constrained
generic return type. Logs: `/tmp/class-constraint-reference-before.log` and
`/tmp/class-constraint-reference-after.log`. Checks are running.

**33 focused checks pass**, including .NET runtime execution. Broader tests and
full-source analysis are running in `/tmp/class-constraint-reference-adjacent.log`
and `/tmp/node-runtime-analysis-class-reference.log`. Source tests are strengthened
to request declared method symbols before diagnostics; rerun that cold-query
filter after the broader test process completes. This slice remains uncommitted.

Final validation passes **1,388 broader generic, constraint, nullable and conversion
tests**, plus **eight strengthened cold/source/metadata/runtime checks**. The
70-file analysis now reports **16 errors**, resolving GetRed's constrained null
return. Builds, formatting and diff checks pass. Modern .NET was executed;
native neoCLR was not. No documentation-site generation was run.


## PORT-077 — .NET nullable wrapper member lookup

The direct GetValueOrDefault translation requires member lookup on the .NET
nullable wrapper, rather than on its contained value. A new target contract
provides a member lookup type only for genuine NullableValueType wrappers and
only when the requested instance member belongs to that runtime wrapper. The
base contract returns no mapping; DotNetRuntimeContract owns System.Nullable<T>
construction. The binder retains normal nullable diagnostics for other members.

Initial testing found a separate special-type mapping defect: System_Nullable_T
resolved the non-generic System.Nullable helper because its metadata name omitted
arity. The CLI contract now uses System.Nullable`1. A definition-arity regression
locks this distinction. The baseline passed **69 tests**, and all three initial
runtime-member cases failed before the changes. Follow-up runtime/special-type
checks are running in `/tmp/nullable-runtime-members-after2.log`. This slice is
uncommitted pending validation.

The corrected generic definition binds members, but initial method runtime tests
returned wrong values: invocation emission did not recognize the nullable wrapper
and constructed Nullable<T> as the same value receiver shape and boxed an already
loaded address. The CLI emitter now recognizes that exact representation pair.
**Four runtime/special-type tests pass** after the fix, including absent/present
values, fallback arguments, HasValue and Value's absent-value exception. Target
policy checks were added to keep nullable reference behavior and neoCLR ownership
explicit. Broader validation and cold semantic queries remain outstanding.

Final validation: **14 focused tests** pass, including cold member-symbol queries,
contained-member diagnostics and runtime execution of a nullable generic source
struct. **589 broader nullable/member/conditional-access/target-contract tests**
pass. The fresh **70-file port analysis falls from 16 to 9 errors**; fixing list
wrapper lookup also removes downstream out-variable failures. The remaining
errors involve generated-node dependency closure, source/bootstrap ownership,
conditional token typing and explicit null handling in unfinished translations.
Builds, whitespace formatting and diff checks pass. Modern .NET was executed;
neoCLR validation is contract-only. No RavenDoc/site generation was run.
The slice is ready to commit; unfinished syntax-runtime Raven files remain
unstaged until their dependency closure compiles.

## PORT-078 — arbitrary-length array attribute constants

The next dependency audit assembles all **985 generated Raven syntax files** with
**66 authored runtime files** outside generated directories (1,051 inputs). This
expands validation beyond the earlier 70-file partial runtime. The first analysis
crashes in `AttributeDataFactory` while binding a closed-hierarchy attribute:
`MoveToImmutable` requires count equal to capacity, but the builder has default
capacity and accepts arbitrary input lengths.

A **43-test attribute/hierarchy baseline** passes. New reduced source-query and
metadata tests reproduce **six failures**, with one existing capacity-aligned
case passing. Shared binding now uses `ToImmutable`, retaining the single-pass
collection traversal and ordered typed constants. `AttributeDataFactory` has not
yet been translated; future Raven translation must retain the corrected behavior.
This is a shared correction for both target pipelines, with no new source syntax,
editor grammar change or metadata encoding. Native execution is not claimed.
The corrected complete-source analysis and regression checks are running.

Validation passes **50 focused attribute/hierarchy tests** and **366 broader
attribute/closed-hierarchy tests** on modern .NET, including emitted type-array
metadata. The targeted compiler build, whitespace formatting and diff checks
pass. No RavenDoc/site generation or native execution was run. Complete generated
runtime analysis continues separately; this correction is ready to commit.

## PORT-079 — qualified constructor source ownership

The reduced remaining list-construction error is not a translation issue. A private
static field's declared type resolves to source `InternalSyntax.SyntaxList`, but
its qualified constructor initializer can select inaccessible bootstrap metadata
while declarations are incomplete. A cold constructor symbol query first avoids
the error. The focused baseline passes **59 tests**; new query-order, tree-order
and relative/full-qualification coverage reproduces **four diagnostic-first
failures**, while **four symbol-first cases pass**.

Canonical namespace expression lookup now admits the indexed source declaration
before accepting a metadata result during declaration binding.
Ordinary metadata-only provider selection remains unchanged. Both targets use the
shared binder path; the Raven binder has not yet been translated. New fixtures
also emit and execute the selected source constructor. Post-change validation is
running; unfinished runtime translations remain unstaged.

Tracing found a second declaration pass: field-initializer completion still runs
inside reentrant source setup after namespace-lookup suppression has ended. A
suppression-only change was insufficient (all eight cases then reported the stale
accessibility error). The correction now admits the indexed source declaration
before metadata selection in either pass. Temporary tracing was removed; focused
and broader verification follow the corrected implementation.

The non-generic correction passes **67 focused tests**, including all eight
source-constructor runtime cases. An additional generic reduction finds that
name-only indexed admission can choose a sibling source declaration with a
different arity and then fall back to constrained bootstrap metadata. Indexed
admission now optionally filters arity before signature completion; the namespace
expression helper uses it for both exact and uniquely inferred generic lookup.
Two regression cases vary source generic/non-generic declaration order. Final
validation is running against this strengthened correction.

Final validation passes **69 focused tests** and **621 broader lookup, alias,
constructor, generic-method, incremental-binder and target-contract tests** on
modern .NET. The final **70-file analysis reports seven errors**, down from nine;
the two qualified list-constructor ownership errors are gone. Targeted builds,
whitespace formatting and diff checks pass. .NET remains default. Native neoCLR
execution and RavenDoc/site generation were not run. The 1,051-file generated
runtime analysis remains live against the PORT-078 seed; managed stack snapshots
confirm ongoing method/invocation binding. It must be inspected on completion
before claiming any complete generated-runtime validation.

## PORT-080 — syntax rewriter token/trivia identity

The larger generated-runtime analysis is terminal: **1,051 inputs** produce
**2,524 errors**. This expands coverage beyond the previous 70-file subset and is
not a regression count. Its seed is PORT-078, before the constructor ownership
fix. Input hashes are saved in
`/tmp/node-runtime-full-generated-analysis-arrays-inputs.json`. The runner also
mistakenly excluded `Diagnostics/generated/CompilerDiagnostics.g.rvn` along with
the syntax outputs being replaced; 29 inaccessible catalog diagnostics are input
artifacts. Future runs must replace only syntax-generated directories and retain
the diagnostic catalog. No complete generated-runtime validation is claimed.

The main actionable groups are missing `GreenNode` qualification in generated
green declarations, required-child null projections in constructors/rewriters,
and missing authored red token factories. Generated fixture runtimes had hidden
some production namespace/nullability differences. Align those fixtures and both
emitter implementations before repeating the full runtime analysis.

Separately, inspection found two unfinished base rewriter methods: nullable token
visits always returned null, and trivia visits always returned default. A
**32-test baseline** passes; all **three new identity/dispatch tests fail** before
the fix. C# and the unfinished Raven rewriter now preserve trivia and dispatch
present nullable tokens to the nonnullable override, retaining absent tokens and
the distinction between absent and present-default tokens. The Raven syntax
runtime remains uncommitted until its dependency closure compiles; this is not
Raven-runtime execution evidence. The first post-change focused run passes
**35 tests**. Broader formatting/code-fix/replacement checks are running.

Final validation passes **184 adjacent formatter, code-fix, replacement,
annotation and rewriter tests** on modern .NET. Targeted build, whitespace
formatting and diff checks pass. The rule is target-independent syntax behavior;
no target policy, source grammar or CLI metadata encoding changes. Native runtime
execution, full Raven runtime execution and RavenDoc/site generation were not run.

## PORT-081 — nullable reference casts retain C# semantics

Author direction reiterates that direct translation should retain C# behavior;
fix missing foundational semantics rather than adjusting ported expressions.
The generator runtime probe's nullable cast failures reduce to `(Leaf)value`
from `Node?`, `(Node)value` from `Node?` and `(Leaf)value` from `object?`. These
ordinary reference casts were rejected, although nullable class-constrained
parameter casts already worked. No deliberate Raven rule requires this gap.

A **78-test baseline** passes. New semantic/cold-query/runtime tests reproduce
**nine failures**, with four control cases passing. Shared conversion
classification now consults the underlying reference relationship and returns an
explicit reference conversion for annotation narrowing. A preexisting shortcut
also implicitly accepted `Leaf?` as nonnullable `object`; it now follows Raven's
existing explicit null-handling rule. Unrelated-class casts remain invalid.
Runtime tests compare null, identity and invalid-type results with an equivalent
C# cast. The generated cast expressions remain unchanged; no suppression
workaround was introduced. Both target frontends use this shared classifier;
its Raven translation is still a later dependency.

**91 focused tests pass** after the correction. Broader nullable/conversion/
overload checks are running. A new complete-syntax analysis uses the corrected
seed and includes the previously omitted diagnostic catalog (**1,052 inputs**).
Its input hashes are `/tmp/node-runtime-full-generated-casts-inputs.json`; the
process must finish before a new full-source error count can be claimed.
The generator production-contract baseline passes **21 C# / 21 Raven tests**;
no generator input or emitter code has changed in this slice.

The broader run passes **864 nullable, conversion, overload, generic-constraint and
target-profile tests**. A follow-up nullable alias case exposes a missing alias
marker in the new conversion path; the classifier now retains that marker.
**149 final focused/alias/API/runtime tests pass**, including conversion-operation
shape and cold type queries, after the marker correction. The in-flight complete
source analysis uses the pre-marker seed; it is not final whole-runtime validation.
No grammar or highlighting changes are needed for existing cast syntax. Modern
.NET execution is validated; native neoCLR guest execution and RavenDoc/site
generation were not performed.

A reduced follow-up also confirms that dotted child namespaces fail to see types
in their enclosing namespace (`Outer.Inner` cannot find `Outer.Root`). This may
explain the generated `GreenNode` lookup group. Investigate the shared namespace
lookup path against C# behavior before adding parent-namespace aliases to emitted
Raven code. No generator changes have been made to mask it.

## PORT-082 — enclosing namespace lookup and .NET lexical scope

The PORT-081 full generated-runtime probe is terminal: **1,052 inputs** produce
**1,573 errors**, with observed conversion diagnostics reduced from 971 to 51.
Inputs include the diagnostic catalog omitted from the prior run; the aggregate
count is not an identical-input comparison. Generated cast expressions were not
changed to hide the compiler gap. The remaining GreenNode lookup group reduces
to a dotted child namespace failing to see a type in its enclosing namespace.

A **73-test namespace/import baseline** passes. Reduced source, framework, relative
qualification and precedence tests then reproduce **13 failures**, with **two
control cases passing**. The new scope-local lookup mode prevents premature
global fallback. NamespaceBinder walks implicit enclosing namespace levels, then
returns to the parent binder at its namespace boundary so lexical import precedence
is retained. Explicit qualified segments remain direct member lookup. **88 focused
checks pass**, including all 15 new cases and execution of a framework Type return.
Workspace edit/reuse coverage and broader baseline validation follow.

Author direction: Raven is a first-class .NET language. Common .NET/C# foundational
behavior is the default, and native neoCLR should retain it when only runtime
encoding differs. Diagnose compiler gaps before inserting translation workarounds;
retain only deliberate Raven departures.

The proposed inline control-flow review is **deferred until the direct port is
stable**: examples include `if x > 10 return true`, expression bodies introduced
by `then`, block bodies, value-producing `if ... then ... else`, and a possible
`while x < 10 do Foo()` form. Current grammar remains authoritative during the
port; this slice changes no if/while parser rule, token or highlighting grammar.

Further validation passes **126 namespace/workspace/incremental checks**, including
renaming and restoring an enclosing source type while the prior compilation stays
valid. The same **1,052-input generated probe falls from 1,573 to 582 errors** after
the namespace correction, removing the GreenNode lookup group without emitted
aliases. Input hashes are `/tmp/node-runtime-full-generated-namespace-inputs.json`.
The broad repository baseline is running from a temporary copy of the standard
script with documentation tests and RavenDoc-related generation disabled; ordinary
compiler XML/.docs sidecars remain enabled for existing metadata fixtures. Its
output is `/tmp/enclosing-namespace-full-baseline.log`; no final baseline success
is claimed while it remains active.

A direct token-primitive translation is now prepared in
`Syntax/SyntaxFactory.rvn` (MissingToken, Token including raw kind, Identifier,
Literal overloads and EndOfFileToken). Parser entry points remain a later
translation, with no stub parser behavior. The **71-file authored corpus parses
with zero errors**. The unfinished runtime remains unstaged; the new complete
probe has **1,053 inputs** and is running in
`/tmp/node-runtime-full-generated-factories.log` against an immutable namespace-fix
seed. Do not claim successful Raven runtime emission from parse-only evidence.

Recovery-node inspection also reduces a preexisting green visitor bug:
`ExpressionSyntax.Missing.Accept` calls `visitor.Visit(this)`, which redispatches
back to Accept. A controlled C# probe stops on the second Visit and reports
**Visits=2, defaults=0** (`/tmp/raven-missing-visitor-proof.log`). Correct both generic
and non-generic dispatch and port the missing-expression nodes after the running
baseline, rather than introducing a Raven-only workaround. The generated red
MemberDeclaration already declares AttributeLists/Modifiers; remaining override
errors therefore need a compiler/declaration-order investigation, not duplicate
handwritten properties.

## PORT-083 — missing-expression recovery dispatch

The broad PORT-082 baseline is terminal: **7,350 passing test executions** include
the C# compiler batches and **300 C# compiler-parity tests**. It stops while building
Raven parity because the unfinished runtime project has **six compile errors**.
This is not an all-green baseline. RavenDoc/site generation was excluded; ordinary
compiler documentation sidecars were produced for fixture prerequisites.

The expanded **1,053-input token-factory probe** is also terminal, with **19 errors**
(down from 582). The factory primitives remain unfinished-runtime work rather
than a claim that the whole Raven syntax runtime executes. Remaining errors are
property override validation, Missing-expression dependencies, the rewriter's
abstract status, nullable token replacement and SyntaxReference ownership.

Two guarded C# tests reproduce recursive green Missing dispatch without allowing
an uncatchable stack overflow. **47 adjacent checks pass / two new cases fail**
before correction; **all 49 pass** afterwards. Both Accept overloads now use
DefaultVisit, returning the generic default result. The corresponding red and
green Missing nodes are translated in Raven with corrected behavior. C# annotations
now reflect nullable parent/green-child storage. The authored corpus parses with
zero errors; full Raven runtime emission is still unverified. No target policy,
grammar or runtime encoding changes.

Ordinary override-chain and source/bootstrap property probes pass in either file
order. A larger signature-only inspection shows correctly virtual base getters,
while some derived getters lose override flags after validation fails. The remaining
property issue therefore needs further declaration/reentrancy reduction, not new
virtual modifiers or duplicate generated properties. Inspection output is
`/tmp/raven-property-signature-proof.log`.

Final validation: **343 adjacent recovery, missing-node, incremental syntax-tree,
rewriter and syntax-contract tests pass** on modern .NET. Targeted build,
whitespace formatting and diff checks pass. The C# correction is ready to commit;
the mirrored Raven nodes remain in the unfinished runtime source batch until
its dependency closure compiles and executes. No native guest execution or
RavenDoc/site generation was performed for this correction.

## PORT-084 — preliminary property inheritance contracts

The production syntax runtime exposes query-order-dependent property override
failures across partial generic bases. Admitting the requested base signature,
as method override lookup already does, is necessary but insufficient: the first
broader run still reports one failing property case (**256 pass / one fail**).
Tracing identifies preliminary accessors with false virtual/override flags before
full binding later corrects them. Validation can retain a bogus RAV0307/RAV0331
from that reentrant observation.

Five direct preliminary-signature tests fail before correction while four
query-order cases pass in that run. Preliminary accessors now preserve declared
abstract/virtual/override/final flags, including implicit abstract interface
properties. The SourceMethodSymbol constructor already normalizes abstract and
override methods to virtual, so no method-specific normalization is added.
Property candidate lookup also admits later partial source signatures. All **11
focused tests pass**, including the existing two method override-order cases.
Temporary trace instrumentation is removed. The signature pass itself is not yet
translated; no Raven-only workaround or generated-property duplication is added.
Control-flow syntax redesign remains deferred while the direct port stabilizes.

Adjacent semantic/incremental validation reports **442 pass / one fail**. The
failure is the same existing reversed-tree method override case seen before this
slice (**181 pass / one fail** baseline), while the property regressions pass in
the broader run. It remains a separate query-order investigation, not a clean
baseline claim. Modern .NET host validation does not imply native execution.

The 1,055-input analysis using the earlier admission-only compiler is terminal
with **19 errors**: 12 property override failures, two implicit base-constructor
failures in the new Missing partial declarations, two apparent abstract-type
instantiations, token replacement overload/nullability and SyntaxReference source
ownership. Its manifest is `/tmp/node-runtime-full-property-admission-inputs.json`;
log `/tmp/node-runtime-full-property-admission.log`. This predates the accessor
modifier correction and is not evidence of its full-runtime result.

All **12 isolated adjacent runtime/accessor/override checks pass** on modern .NET.
Targeted build, whitespace formatting and diff checks pass. No native guest
execution or RavenDoc/site generation is performed. The unfinished Raven runtime
source batch remains separate from this validated compiler correction.

## PORT-085 — constructor admission across partial declarations

The new Missing-expression partials expose another shared gap. A minimal ordinary
class repro has a parameterized base, an explicit constructor forwarding to it in
one part, and an empty second part. The empty part invents a default constructor
and reports RAV1501 for a zero-argument base call. Four C# regression cases fail
before correction, covering explicit/primary constructors in either tree order.

ClassDeclarationBinder now checks all declaring parts for primary and explicit
instance constructors before synthesizing a default. The fix remains local to
constructor admission and preserves existing constructor initializer validation.
Two static-constructor controls confirm that a static constructor alone still
permits the implicit instance default. **All 78 focused/adjacent semantic checks
pass**, including missing-base diagnostics and source constructor ownership.
The Raven binder has not yet been translated; its future direct translation must
retain this combined-declaration contract. No target-specific workaround is added.

The PORT-084 method trace rerun passes **all 443 semantic/incremental tests**;
all observed VisitSample return/parameter matches are valid. This does not close
the intermittent untraced reversed-tree failure. Trace instrumentation is removed.
The expanded syntax-runtime analysis is live using the immutable PORT-084 seed,
manifest `/tmp/node-runtime-full-property-modifiers-inputs.json` and log
`/tmp/node-runtime-full-property-modifiers.log`. It excludes this constructor fix;
do not claim a full-runtime result until the process is terminal.

Final PORT-085 validation: **45 adjacent constructor runtime tests and four new
.NET execution cases pass**. The new cases instantiate the combined partial type,
verify its sole public parameterized constructor, and observe the base's supplied
value for explicit and primary constructors in either tree order. Together with
the 78 semantic checks, these validate the local correction without claiming full
Raven runtime emission. Targeted build, whitespace formatting and diff checks pass.
No native guest execution or RavenDoc/site generation is performed.

## PORT-086 — external location value identity

Dependency work for the source-owned Raven SyntaxTree requires porting locations,
diagnostics and parse options. A focused C# API regression identifies an existing
external-location defect: the constructor stores textSpan in an unused private
field, leaving SourceSpan as `[0..0]`; equality also ignores the external path and
line span. The new regression fails before correction (**22 existing pass**) and
checks span preservation, source shape, equivalent hashes and distinct file,
source-span and line-span identities.

ExternalFileLocation now initializes SourceSpan directly. External Location
equality/hash include the file/line span while source-tree and metadata equality
remain unchanged. Both corrections are mirrored in the pending Raven location
translation. **All 25 focused/adjacent location, diagnostic equality and syntax-tree
contract checks pass** on modern .NET. The new Raven dependency files parse with
zero errors, but full semantic/runtime validation is not yet established. No
native guest execution or RavenDoc/site generation is performed.

## PORT-087 — source-owned syntax-tree runtime foundation

Split C# SyntaxTree runtime responsibilities from parsing and incremental parsing.
SyntaxTree.cs retains storage, creation, diagnostics, locations and navigation;
SyntaxTree.Parsing.cs contains the moved parser/fallback members and parse
factories. The public type/API and method bodies are preserved. **67 scoped tests
pass before and after the split**, followed by **170 adjacent checks**; the final
runtime-foundation build and broader **190 checks** also pass. SyntaxReplacer's
C# green-token key annotation now admits nullable token greens, matching its
existing default-token representation without changing runtime behavior.

Translate the runtime partial, CompilationUnit tree attachment, Diagnostic,
ParseOptions and all Location implementations directly into Raven alongside C#.
Restore the Lexer ParseOptions constructor now that its source dependencies exist.
Location retains explicit equality and the PORT-086 correction. Diagnostic's
normalized message/property equality is preserved rather than replaced with
record synthesis. SyntaxTree retains reference identity and ParseOptions retains
its configuration/snapshot API. Fields and nonpublic helpers remain explicitly
private/internal/protected as appropriate.

The earlier 1,055-input PORT-084 analysis is terminal with **seven errors**, down
from 19: all 12 property override errors disappear. This run predates PORT-085
constructor admission and the new runtime dependencies. Its manifest/log are
`/tmp/node-runtime-full-property-modifiers-inputs.json` and
`/tmp/node-runtime-full-property-modifiers.log`.

Two of those errors also expose translation mistakes: C# sealed classes were
spelled sealed in SyntaxReplacer and the red Missing node. Raven sealed classes
are deliberately abstract hierarchy roots; ordinary Raven classes are closed by
default. Remove those two modifiers to preserve C# concrete sealed behavior.
The source corpus contains no other authored sealed-class translations. This
follows the existing inheritance spec; no language/target policy is changed.

The first 1,065-input source-ownership probe is deliberately terminated after
identifying those incorrect modifiers, not because of elapsed time. Its result
is **superseded, not passed**. The corrected probe uses the immutable seed
`/tmp/raven-syntax-runtime-owner-seed`, manifest
`/tmp/node-runtime-source-owner-closed-inputs.json` and log
`/tmp/node-runtime-source-owner-closed.log`. It remains live at this checkpoint.
All authored sources parse with zero errors, but semantic compilation, emission
and shared C# tests against this expanded Raven runtime remain unproven. Keep the
pending Raven batch out of validated-slice commits until its closure works. Modern
.NET host validation is not native guest execution. No RavenDoc/site generation.

## PORT-088 — init-property construction contexts

The 1,065-input source-owned runtime probe is terminal with **21 errors**. All
seven errors from the preceding probe disappear: partial constructor admission,
concrete class spelling, nullable token keys/casts and tree-reference identity now
resolve. New Diagnostic/ParseOptions/SyntaxTree dependencies expose additional
inference, construction, initialization and translation gaps; this is not a green
Raven runtime build. Manifest/log are `/tmp/node-runtime-source-owner-closed-inputs.json`
and `/tmp/node-runtime-source-owner-closed.log`.

A separate source symbol probe passes: SyntaxReference.GetSyntax, SyntaxTree.GetRoot,
SourceLocation.SourceTree and Diagnostic.Location all retain Raven assembly-owned
return types. Red Missing and SyntaxReplacer are concrete/closed; green Missing is
concrete/open. These are signature checks, not emission or parity-test evidence.

Init-property assignment in ParseOptions constructors contradicts the existing
language spec and C# construction semantics: BlockBinder allowed init setters only
in object/with initializers. A **60-test feature baseline passes** but contains a
stale test requiring the incorrect constructor diagnostic. Correct that expectation
and retain ordinary-method rejection. After repairing two declaration separators
in initial test fixtures, an immutable pre-fix compiler runs the final regression
set: **10 failures / six rejecting controls pass**. This includes .NET/shared source
cases and neoCLR semantic binding with host references.

Binding now checks the innermost callable and receiver: instance constructors and
init accessors can write current/base properties through implicit self, self or base.
Initializer blocks use constructor ownership. Another instance, ordinary methods,
lambdas and local functions remain rejected. Accessible init setters participate in
assignment, compound updates, increments and pipeline property writes; computed
setters keep their behavior. Shared target code owns this policy, with no duplicate
init-assignment policy in the neoCLR target contracts. The binder is not yet ported;
ParseOptions remains directly translated instead of changing its property contract.

**All 76 focused/adjacent semantic tests pass**, including three explicitly neoCLR
semantic cases. **All 43 adjacent property/runtime tests pass**, including three new
.NET executions of custom init setter side effects and inherited C# metadata init
properties. Targeted build passes. No native guest/core execution or RavenDoc/site
generation is claimed. Remaining runtime gaps will be reduced independently.

## PORT-089 — preserve imported init accessor classification

Inspection while reducing metadata value construction identifies a second init
interop defect: PEMethodSymbol detects IsExternalInit, then unconditionally assigns
PropertySet. The PORT-088 metadata constructor execution therefore passed without
proving that later writes were restricted. A **38-test baseline passes**; new
metadata shape, ordinary update and receiver cases produce **seven failures and
five control passes** before correction.

Initialize ordinary setter kind before detecting the required modifier, retaining
InitOnly when present. No new accessor encoding or target policy is introduced.
The PE symbol component has not been ported; preserve this classification in its
future Raven translation. Existing source ParseOptions assignments retain the
PORT-088 binding correction.

**All 53 focused cases pass**, covering metadata shape, assignment/compound/
increment/pipeline rejection, mutable setter controls, object initialization,
self/base construction and foreign-receiver rejection. They include five explicit
neoCLR semantic cases using host references, not a native core/runtime. **16
adjacent record-copy, required-member and accessor interop checks pass** on modern
.NET. Targeted build, whitespace formatting and diff checks pass. No native guest execution or RavenDoc/site generation.

The focused pending Diagnostic/ParseOptions analysis after PORT-088 has **eight
errors**, down from 16: init-property constructor assignments are admitted; enum
name binding, conditional collection inference, lambda return inference, implicit
metadata value construction and a nullable comparer overload remain. The full
source-runtime probe is still the older 21-error run and is not a current emission
or parity-test result. Resolve these reduced gaps before another full run.

## PORT-090 — implicit metadata value construction

Diagnostic's direct `HashCode()` translation exposes absent implicit metadata value
constructors. The **22-test constructor/symbol baseline passes**, but five new
constructor symbol/operation cases fail for HashCode, Guid, Int32, DateTime and
ValueTuple<int>. PE metadata has no actual zero-argument method for these defaults.
Synthesizing a real method reference or rewriting the Raven algorithm to default
syntax would lose the intended construction contract.

Add a canonical synthesized constructor symbol to PE value types without a declared
instance parameterless constructor, excluding physical System.Void. It is an
identity-bearing symbol class, not a record value. All/named member enumeration,
Constructors, symbol queries and object-creation operations retain the constructor;
only execution lowers to default value initialization. Explicit constructors and
object initializers retain their ordinary behavior. Shared linear lowering checks
the existing DefaultValue capability and excludes fake external constructor calls.
The PE/symbol/lowering components are not yet translated to Raven; preserve this
contract when porting them. The pending Diagnostic translation stays direct.

The generic case then identifies distinct substituted constructor instances across
all-member and named queries. Three independent metadata method/property/field
projection tests fail against an immutable pre-fix compiler. Stable projections
now share a reference-keyed cache, and repeated stable all-member calls avoid
rebuilding discarded arrays. Mutable source declaration states and source unions
keep their existing uncached path. No caller-side semantic cache API is introduced.

**All 128 final adjacent constructor, constructed-symbol and incremental checks
pass**, including two explicit neoCLR semantic cases with host references. An
earlier run reproduces the known intermittent reversed-tree method override failure;
it remains open rather than being declared fixed by the later passing run.
The **439-test overload-resolution feature suite passes**. A .NET execution fixture
compares seven construction paths with C# results: generic zero and argument forms,
an object initializer, an explicit default constructor, an optional-argument
constructor, enum zero and mutable HashCode execution. It passes on modern .NET.
Targeted builds pass; whitespace formatting and diff checks pass. No native guest
execution or RavenDoc/site generation is performed.

The focused pending Diagnostic/ParseOptions analysis now has **seven errors**
(`/tmp/diagnostic-options-value-constructor-fixed.log`): HashCode construction no
longer fails. Remaining reduced gaps are conditional collection inference,
heterogeneous lambda returns, a nullable comparer overload and enum/member name
binding. The full source-runtime build still has no current successful emission
or shared C# parity result; keep its unfinished Raven source batch unstaged.

## PORT-091 — common interface inference

The direct syntax-tree port's `_diagnostics ?? Enumerable.Empty<Diagnostic>()`
loses its generic contract and reports nongeneric IEnumerable instead. A **47-test
inference/coalescing baseline passes**. Eleven focused cases then produce **nine
failures / two controls pass** before correction, covering cold/diagnostic-first
coalescing, interface self-contracts, derived contracts and reference branches.

TypeSymbolNormalization now includes an interface itself in shared-contract checks,
retains the unique most-specific interface and uses class/object fallback for
incomparable survivors. This removes metadata-order-dependent choices. A reference
branch regression exposes a separate class-only inference path and interface
rejection in BlockBinder. Its reference fallback now consults the same normalizer,
retaining valid existing operand conversions. Value-type inference restrictions,
explicit contextual targets and user-defined conversion selection retain their
own paths.

Two older assertions accepted an arbitrary first common interface for mixed returns;
one test's name already described object fallback. They now assert object for
incomparable contracts. **71 focused/adjacent inference, return, analyzer and
coalescing cases pass**, including cold/warm branch type queries and an explicit
neoCLR semantic case using host references. Modern .NET runtime checks preserve
selected branch/coalescing value identity, generic enumeration and fallback
short-circuiting. The normalization/binder have not yet been ported; keep these
rules in their future direct translation. The Raven runtime source remains
uncompiled and unstaged pending its remaining dependency gaps.

Final PORT-091 validation: the complete 16-case regression set produces **14
failures / two controls pass** against the immutable pre-fix compiler. All cases
pass with the correction as part of the 71-case adjacent run. The **439-test
overload-resolution feature suite passes**, and the .NET execution fixture verifies
both conditional branch identities as well as coalescing identity/laziness.
Targeted builds, whitespace formatting and diff checks pass. Ordinary compiler
fixture documentation sidecars were produced by the feature build; RavenDoc/site
generation was not run. Native guest execution remains unqualified.

## PORT-092 — local tree roots for direct translation

The pending SyntaxTree translation reassigns its compilationUnit parameters in
two factories. Raven parameters are immutable; this is a translation boundary,
not a reason to change parameter semantics. Use a local root after WithSyntaxTree
in both C# factories and mirror that local in Raven. Inputs, root attachment,
text snapshot and diagnostics remain unchanged. This is bounded cleanup within
two methods, with no public API or language rule change.

**28 focused tree/rewriter/location checks pass before and after** the C# cleanup.
Targeted build passes; all authored Raven inputs parse with zero errors. The Raven
factory file remains in the pending runtime dependency batch until semantic
compilation and execution are validated. A new 1,065-input analysis uses immutable
seed `/tmp/raven-tree-root-locals-seed`, manifest
`/tmp/node-runtime-tree-root-locals-inputs.json` and log
`/tmp/node-runtime-tree-root-locals.log`; it is live at this checkpoint. It includes
PORT-088/089 init fixes, PORT-090 metadata defaults, PORT-091 generic interface
inference and these locals. Do not infer emission success from its syntax checks.
No native guest execution or RavenDoc/site generation is performed.

## PORT-093 — nullable generic CLI declaration contexts

The pending SyntaxTree runtime uses FirstOrDefault followed by nullable member
access and reassignment. A reduced C# regression fails in both cold and
post-diagnostics query orders: the imported constructed method returns string
rather than string?. The existing 23-test metadata/substitution baseline passes.

ReflectionTypeLoader now uses explicit nullable flags first, then the nearest
member/enclosing-type NullableContextAttribute. Keep the generic-parameter
exclusion in reflection-derived state: removing it incorrectly makes First<T>
nullable too, because NullabilityInfo treats unconstrained T as potentially null
regardless of its declaration annotation. Context flags distinguish those cases
and feed the existing substitution-aware nullable representation. Parameter,
return, field, property and event import use the same declaration-context helper.

**95 focused/adjacent tests pass**, including cold/warm reference results,
First/LastOrDefault/SingleOrDefault, value-result controls, existing nullable
substitution and flow-attribute contracts, plus two neoCLR host-reference semantic
cases. A modern .NET execution fixture matches C# LINQ for empty/nonempty string
and int sequences, including conditional member access after local inference.
NativeAssemblySymbol.MapAnnotatedView already applies explicit nullable flags to
generic uses; it does not consume CLI context attributes. No native guest
execution is claimed. The loader is not yet translated; carry this rule into its
future Raven port rather than annotating around the defect in SyntaxTree.rvn.

The 1,065-input full runtime analysis remains on its earlier immutable seed and
does not contain this correction. Its result cannot qualify PORT-093. No full
runtime emission or parity completion is claimed. No RavenDoc/site generation
was run; the overload-suite build may produce ordinary fixture sidecars.

The first 439-case overload run exposes **four failures / 435 passes**: newly
accurate IEquatable<T>.Equals(T?) import reveals that interface signature matching
only strips reference annotations. An annotation-only substitution for a struct
must also match its underlying physical type. An 11-case abstract-member baseline
passes before updating the existing signature helper to strip annotations based
on ABI projection, preserving genuine Nullable<T> distinctions. **112 focused and
adjacent cases pass** after correction, including the four record-struct failures
and an int versus int? implementation control. This semantic-model helper is also
shared with neoCLR; it has not yet been translated into Raven.

The repeated **439-case overload suite passes** after the semantic signature
correction. Runtime record equality then exposes the same assumption in shared
synthesized method lookup and .NET TypeGenerator interface matching. Both now
ignore annotation-only decorations, preserving genuine nullable-value storage.
The first failure cannot resolve EqualityComparer<int>.Equals(int, int); after
correcting lookup, interface method flags still fail CLR loading until the emitter
comparison receives the same correction. Retain the interface-dispatched record
equality runtime regression to cover the complete chain.

The earlier 1,065-input analysis is now terminal: **nine errors** in
`/tmp/node-runtime-tree-root-locals.log`. Seven are in Diagnostic/ParseOptions
(collection target inference, mixed lambda returns, nullable comparer overload,
and enum/member name resolution); two are the FirstOrDefault local-nullability
errors addressed by this slice. Common-interface inference and tree local-root
errors are absent. This immutable earlier seed does not include PORT-093, so a
fresh expanded compilation still remains necessary; do not report seven as a
measured full-runtime result.

Final validation: **13 runtime/record checks pass**, covering conditional LINQ
reference results, unlifted integer results, record equality through IEquatable,
record copying/inheritance and text value records. Targeted builds, whitespace
formatting and diff checks pass. The .NET metadata suite is explicitly marked
Target=DotNet; the two host-reference neoCLR semantic cases remain separately
marked Target=NeoCLR. No native guest execution or full Raven runtime parity is
claimed. The unfinished Raven runtime batch remains uncommitted.

## PORT-094 — conditional empty-collection context

Diagnostic.GetMessage directly translates a conditional object-array/empty
collection argument to string.Format. A 39-case collection/incremental/target
baseline passes, but four branch-order and cold/warm query cases fail. A local C#
comparison confirms the analogous conditional inherits the other array type.

BlockBinder now binds the independently typed branch first only when the other
branch ends in an empty collection and no contextual target exists. It supplies
that type to the empty branch, preserving explicit contexts and nonempty-literal
defaults. When the else branch is bound first, condition pattern bindings are
removed for that branch and restored for the successful branch. Both-empty
conditionals still require an external target. No syntax, highlighting or public
API is added. Direct collection-node type queries cover editor-facing semantics.

**87 focused/adjacent tests pass**, including independent collection queries,
pattern scope, string.Format overload context, incremental collection coverage,
common interfaces and two neoCLR semantic cases with host references. A modern
.NET runtime fixture proves selected-branch execution and array identity in both
orders. The language-reference sources are also the website sources selected by
docs/ravendoc.json; no RavenDoc/site generation is run.

The reduced five-source Diagnostic/ParseOptions analysis now reports **five
errors** in `/tmp/diagnostic-options-conditional-fixed.log`, using immutable seed
`/tmp/raven-conditional-collection-seed`: mixed lambda returns (two), nullable
comparer overload (one), and enum/member resolution (two). Both conditional-array
errors are gone. This reduction deliberately uses bootstrap Location and is not
full source-runtime ownership or emission qualification. BlockBinder is not yet
ported; carry this behavior into its future Raven translation. Native guest
execution remains unverified, and the unfinished Raven runtime batch stays
uncommitted pending its remaining dependencies.

Final PORT-094 validation: **439 overload-resolution tests pass**. Targeted
compiler/test builds, whitespace formatting and diff checks pass. The runtime
fixture passes both branch orders, including empty results without fallback
calls and identity-preserving selection with exactly two total calls. No full
1,065-input reanalysis or Raven-runtime emission has been claimed for this seed.

## PORT-095 — retain all common-type operands

The direct Diagnostic.ProcessArgs translation returns a display string for a
symbol and the original object? otherwise. Two cold/warm LINQ Select regressions
fail despite a passing 59-case lambda/early-return baseline. The defect is shared
normalization, not lambda-specific: FindCommonNominalType silently filters out
NullableTypeSymbol and arrays using OfType<INamedTypeSymbol>, then infers from the
remaining string alone. A 27-case common-type/interface baseline passes; four
new nullable/array order controls fail before correction.

TypeSymbolNormalization now unwraps nullable reference operands for the nominal
search, preserves nullable reference results, and declines the nominal search
when it cannot represent every operand. Existing class/interface selection and
object fallback remain authoritative rather than inferring from a subset. No
lambda workaround is added. Neither the normalizer nor lambda binder has been
ported to Raven yet; carry the shared rule into their eventual direct translation.

**120 focused/adjacent tests pass**, including nullable and array operand order,
cold/warm mixed-return Select, common interfaces, collection inference, early
returns and a neoCLR host-reference semantic case. The language-reference source
is also website input. There is no syntax or grammar change; public symbol/type
queries carry the correction to language-service consumers. Native guest runtime
execution remains unqualified.

The modern .NET execution fixture matches C# LINQ and preserves nulls, original
reference identity and boxed-value identity. The reduced five-source probe using
immutable `/tmp/raven-mixed-return-seed` now reports **four errors** in
`/tmp/diagnostic-options-mixed-return-fixed.log`. The lambda return conversion
error is gone and its inferred signature is object? -> object?, but conditional
access still reports conversion to the indexed Select delegate. That remaining
overload/replay gap is separate and must not be hidden by changing the Raven
translation. Nullable comparer and enum/member errors also remain. The reduced
probe uses bootstrap Location; full Raven runtime ownership/emission/parity is
still unqualified. No RavenDoc/site generation was run.

Final PORT-095 validation: **439 overload-resolution and 189 union feature tests
pass**, in addition to the 120 focused/adjacent checks and runtime fixture.
Targeted builds, whitespace formatting and diff checks pass. The pending Raven
runtime source batch remains uncommitted; no full expanded-runtime success is
claimed from this reduced probe.

## PORT-096 — compatible delegate hints through conditional access

After correcting common return inference, Diagnostic.ProcessArgs still reports
object? -> object? incompatible with indexed Select's two-parameter callback.
A 47-case conditional-access/mixed-return baseline passes. Four new conditional
Select cases fail in cold/warm queries, with and without empty coalescing fallback:
the selected method is already correct, but an incompatible hint leaves a diagnostic.

TryGetFirstDelegateParameterType now considers the argument syntax and skips
concrete delegates with a different explicit lambda parameter count. It keeps
implicit-parameter forms, method groups and unshaped System.Delegate policy on
their existing paths; final overload resolution remains authoritative. The rule
is shared by targets, not a LINQ or nullable-receiver special case. Zero-, one-
and two-parameter source overloads are tested in both declaration orders.

The reduced Diagnostic/ParseOptions probe using immutable seed
`/tmp/raven-conditional-select-seed` reports **three errors** in
`/tmp/diagnostic-options-conditional-select-fixed.log`: nullable HashCode comparer
inference and two enum/member-name failures. Conditional Select now binds without
changing the direct Raven translation. This probe uses bootstrap Location and
still does not qualify full source-owned runtime compilation or emission. The
binder is not yet translated; preserve this hint rule in its eventual Raven port.
Language-reference sources also feed the website. No syntax/highlighting or
Runtime Contract change is needed, and RavenDoc/site generation is not run.

The initial broad run has **438 passes / one failure**: an invalid callback with
no matching signature loses its existing conversion diagnostic. Preserve the
original first delegate as a diagnostic fallback only when no compatible delegate
exists; valid calls still use an arity-compatible hint. System.Delegate's existing
unshaped-handler policy takes precedence over either hint. The focused invalid
callback regression remains authoritative rather than weakening its assertion.

Final focused validation: **151 semantic/adjacent checks and 21 .NET runtime
conditional-access checks pass**, including a separately identified neoCLR
semantic case with host references. Runtime coverage proves single receiver
evaluation, null short-circuiting, projection identity, and indexed callbacks.
The final reduced probe at `/tmp/diagnostic-options-conditional-select-final.log`
still has exactly the three remaining errors using immutable
`/tmp/raven-conditional-select-final-seed`. Targeted builds and formatting pass.
No native guest execution is claimed.

A fresh **1,065-input full analysis** is running from that final seed with input
hashes in `/tmp/node-runtime-conditional-select-inputs.json` and output in
`/tmp/node-runtime-conditional-select.log`. It includes PORT-093 through PORT-096
and is not yet evidence of full runtime compilation or emission success. Keep the
unfinished Raven source batch uncommitted while its dependency gaps remain.

The final **439-test overload-resolution suite passes** with diagnostic fallback
retained. Whitespace formatting and diff checks pass. The full analysis remains
live at this checkpoint; its future result must be inspected independently.

## PORT-097 — core JSON consumers of accurate nullable imports

The nullable-comparer investigation establishes a separate metadata gap:
StringComparer implements nullable-string generic comparer interfaces, with
NullableAttribute transforms stored on InterfaceImpl rows. Reflection-only
ImplementedInterfaces discards these attributes. Three of four HashCode.Add
controls fail, including explicit string? type arguments; the nonnullable inferred
control passes. Raw metadata inspection in `/tmp/interface-metadata-inspection.log`
confirms interface transforms [0, 2]. MetadataLoadContext.Module.ResolveType throws
NotSupportedException, so a future correction needs target-owned image/declaration
facts rather than token resolution through reflection or weakening nullable variance.
The new comparer regressions remain pending and uncommitted.

A broader baseline was started before changing metadata loading, using a temporary
copy of scripts/test-baseline.sh that excludes the known failing comparer repros
and RavenDoc/site-generation classes. It stops during Raven.Core compilation,
before test batches: three converter assignments reject newly accurate T? results
from JsonSerializer.Deserialize<T>. `/tmp/interface-metadata-baseline.log` records
this failed prerequisite; do not call it a green broad baseline.

The three converter locals now explicitly coalesce to default(T)/default(E).
This preserves null reference payloads and generic default storage, without
asserting non-null or changing Optional's JSON-null-to-None rule. Source changes
are local to Read methods. Raven.Core is already Raven-only; there is no C#
implementation counterpart. C# regressions cover both Result tags with null
payloads and Optional Some with a custom converter producing null from a non-null
JSON token. **27 Optional/Result tests pass on .NET 10**, and the .NET 11 library
build passes. No native guest JSON execution is claimed.

The full 1,065-input analysis is terminal with **four errors** in
`/tmp/node-runtime-conditional-select.log`: the known comparer and two enum/member
errors, plus SyntaxTree's IEnumerable<DiagnosticInfo>? coalesced with an array
falling back to object. The latter is a remaining common-inference gap: preserve
all operands while using arrays' actual base/interface contracts. Earlier
FirstOrDefault and conditional/mixed-lambda errors are absent. The runtime still
has no successful full compilation/emission/parity result.

Nine adjacent union tests also pass on .NET 10. Whitespace formatting completes
(with workspace-loading warnings), and diff checks pass. Ordinary compiler
library documentation sidecars are emitted by the builds; RavenDoc/site generation
is not run. The final comparer repro set has **four failures / one passing control**,
including a direct imported-interface nullability assertion. No metadata-loader
correction has been committed yet.

## PORT-098 — array contracts in common-type inference

The pending SyntaxTree translation coalesces IEnumerable<DiagnosticInfo>? with
Array.Empty<DiagnosticInfo>(). The previous conservative common-type search kept
array operands but rejected nominal inference whenever any operand was not a named
type. That lost arrays' existing base/interface contracts and inferred object.

The shared normalization now consults ITypeSymbol contracts for every operand,
starting non-named operands at their nominal base. No operand is discarded, and
unique-interface selection and class/object fallbacks remain in place. Target
array providers still own the applicable interface facts. The normalization has
not yet been ported to Raven; this bootstrap correction enables the direct Raven
source without introducing a workaround there. No syntax, TextMate grammar,
language-server-specific path or generated model changes are required.

The pre-change focused baseline passes 34 tests. Six new cases fail before the
fix: both coalescing orders under cold/warm .NET semantic queries and two neoCLR
semantic cases with host references. After the correction, 63 focused semantic
tests and five separately run .NET execution tests pass. The execution cases
verify reference identity, generic values and fallback short-circuiting. These
are modern .NET tests, not native neoCLR guest execution.

The broader pre-change baseline after PORT-097 stops in
AttributedCustomUnionTests.TypedCaseCarrierLoadsAsUnionWithoutBoxedValue on a
documentation-link assertion (Choice/index.html versus Choice/method__ctor.html).
This remains a separate recorded failure; no full baseline success is claimed.
The nullable-comparer metadata regressions and unfinished runtime files remain
outside this slice.

The 439-test overload-resolution suite and 189-test union suite also pass.
Whitespace formatting and diff checks pass. Full runtime analysis is running
against an immutable updated compiler seed with all 1,065 input hashes verified
against the previous run; its result is recorded separately when terminal.

A reduced enum/property-name repro in /tmp/parse-options-enum-probe.rvn also
reproduces both ParseOptions errors with the enum declaration present. This is
independent of the array correction and remains the next focused binding gap.

## PORT-099 — same-named enum receiver binding

ParseOptions uses DocumentationFormat both as an enum type name and as a
property. A standalone reduced declaration reproduces the constructor assignment
and optional-default failures with the enum present. C# permits the enum type
meaning in this case; the bootstrap previously bound the value and searched only
instance members. A 23-test enum/default/type-resolution baseline passes, while
seven new cases fail and the differently typed shadow control passes.

Shared member binding now recognizes matching simple enum type/value names and
selects a type receiver for enum constants before evaluating the value. The
correction is scoped to enum constants; it does not claim implementation of every
C# identical-name rule for arbitrary static/instance method overload groups.
Qualified values and differently typed shadows retain ordinary lookup. Parameter
default evaluation uses the same binding path. Both member and receiver symbol
queries are covered, including receiver-first cold queries and queries after
diagnostics. The binder has not yet been ported, so the direct Raven ParseOptions
source requires no workaround or duplicate binder edit.

The focused semantic set passes 32 tests, and all nine collision cases pass again
with receiver-first queries. Fifteen separately run .NET execution tests pass,
including a getter counter and reflected optional enum default. Two of the
semantic cases select neoCLR with host references; they query semantic-model
diagnostics rather than validating an unconfigured native core. No guest
execution is claimed. Specifications, compiler API notes and the C# transition
website source document the enum rule; no grammar, TextMate or generator change
is needed, and no RavenDoc/site generation is run.

The 439-test overload-resolution suite passes. The standalone reduced case now
passes driver analysis against /tmp/raven-enum-name-seed. Whitespace formatting
and diff checks pass. The prior full runtime analysis remains live at this
checkpoint (session 40357, /tmp/node-runtime-array-contract.log); it uses the
PORT-098 compiler and must be assessed independently before a new full run.

## PORT-100 — nullable CLI interface declarations

PORT-098 full analysis is terminal: 1,065 verified inputs produce three errors
in /tmp/node-runtime-array-contract.log. SyntaxTree's array/enumerable error is
gone; the comparer call and two enum-name errors remain in that older compiler.
PORT-099 separately fixes the reduced enum case.

InterfaceImpl NullableAttribute transforms cannot be recovered from reflection's
ImplementedInterfaces enumeration. The .NET metadata session now captures each
selected module's metadata bytes at load time, caches declaration facts without
Compilation symbols, and decodes interface signatures through the selected
MetadataLoadContext. Assembly scope, nested types and constructed arguments remain
explicit. Projection neither reopens paths nor matches unqualified names or
reflection order. The additional snapshot retains metadata only, not full PE
images. Direct Interfaces uses declared rows; AllInterfaces retains transitive
interface and base-class contracts. The existing nullable-transform projector
applies row flags, or the nearest enclosing nullable context when absent.

A 39-test metadata baseline passes before edits. The final focused set passes
68 tests, including nested generic/array annotations, generic substitution,
inherited nullable interfaces, a nonnullable control and a deleted-reference-path
snapshot check. Two .NET runtime tests compare null/non-null HashCode results
against C#. The adjacent metadata/reference suite passes 101 tests; all 439
overload-resolution tests pass. One neoCLR semantic case uses host references.
No native guest execution is claimed. Native interface-edge views currently lack
an annotation projection contract; this is documented as a remaining gap in the
CLI bridge notes, not a target language rule.

Accurate imported annotations expose a separate shared inference defect:
HashCode.Add with a non-null string and StringComparer infers string? in Raven,
while a Roslyn oracle infers string. Nullable and explicit-type cases agree.
The metadata acceptance tests assert binding and explicit/nullable uses; the
separate ContravariantNullableInferenceTests oracle regression remains uncommitted
and failing for the non-null inferred case. Do not call overall semantic parity
complete. OverloadResolver currently merges all generic argument bounds without
respecting parameter variance; fix that as the next inference slice rather than
weakening metadata or nullable conversion rules.

The metadata loader is not yet ported; this bootstrap correction enables the
unchanged Raven Diagnostic source. Docs/changelog record the import and API
behavior. Formatting and diff checks pass. A new full 1,065-input driver analysis
is active in session 60859, /tmp/node-runtime-interface-metadata.log, using the
immutable /tmp/raven-interface-metadata-seed with PORT-099 and this importer.
Its result is not yet known, and full compilation/emission/parity remains open.

The compiler library builds for both net11.0 and net10.0. The tests above execute
on modern .NET 11; the net10.0 result is a build check only. The isolated Roslyn
oracle set is terminal with one failure and three passing cases in
/tmp/contravariant-nullable-before.log, confirming the next task independently.

## PORT-101 — variance-aware inference and contextual callback queries

The PORT-100 full driver analysis is terminal with two errors in the unchanged
Raven ParseOptions translation: dictionary-copy overload selection and a nullable
string-array result from its normalization pipeline. The preceding comparer and
enum diagnostics are gone. Accurate imported nullable interfaces exposed shared
generic inference that treated every argument as a widening lower bound.

Inference now retains candidate-local lower, upper and exact bounds, composes
declared variance (including nested contravariance), and fixes the candidate from
all evidence. Reference annotations follow exact/lower evidence before upper-only
evidence. Method-group trials copy bounds along with provisional substitutions.
Contextual callback placeholders equal to the inference variable contribute no
evidence; this preserves the existing nullable property-builder callback case.
No comparer-name or target-specific workaround is introduced.

The reduced ParseOptions source also exposed a cold semantic-query defect. A
callback query selected the enclosing function declaration as its rebind root,
which registered a signature without binding the arrow body. Contextual roots
now stop at function/method declarations and bind executable expressions under
the existing re-entry guard. Candidate-only callback failures receive contextual
binding before being treated as final. Forward/reverse query order, repeated
queries and diagnostics-first queries agree in the reduced port fixture.

Validation on modern .NET 11:

- 439 overload-resolution tests pass, including the property-builder regression.
- 137 adjacent semantic-query/caching/callback tests pass. Four stale expected
  JsonSerializer result annotations now reflect the nullable metadata return
  already imported by PORT-093; input argument annotations are unchanged.
- 147 focused inference tests pass, including Roslyn comparisons of nullable and
  nominal arguments in either parameter order, nested contravariance, covariance,
  invariance, and all four ParseOptions query-order cases. These sets overlap.
- Five isolated execution tests pass, including C# comparisons of selected generic
  runtime types, nullable comparer hashing and adjacent Select behavior.
- Compiler library builds pass for net11.0 and net10.0; net10.0 is a build check.
  Formatting and diff checks pass.

Two neoCLR semantic cases use host references. Native execution, .NET Framework
and NanoFramework are not qualified by these results. The native nullable
interface-edge projection gap remains documented in the CLI bridge notes. The
inference and semantic-model components are not yet translated; these C# fixes
enable the Raven source without changing its algorithm. Language/API docs, the
C# developer guide and changelog are updated; no syntax or highlighting changes
are required, and RavenDoc/site generation was not run.

The full 1,065-input analysis is running in session 28721 using immutable
/tmp/raven-variance-inference-seed; source hashes match
/tmp/node-runtime-conditional-select-inputs.json. Its log is
/tmp/node-runtime-variance-inference.log. Its result is not yet known. Keep the
pending Raven syntax-runtime batch uncommitted until full compilation, emission
and parity qualify it; this slice only commits the independently validated
bootstrap fixes. The unrelated broad-baseline documentation-link failure recorded
in PORT-098 remains unresolved, so no broad green baseline is claimed.

## PORT-102 — ParseOptions execution contracts

While full syntax-runtime analysis continues, the actual pending ParseOptions.rvn
source now emits independently with the PORT-101 seed and bootstrap diagnostic
and documentation-format dependencies. A reflection comparison first confirms
defaults, normalization, snapshot isolation, equivalence and copying. Five new
C# ParseOptionsContractTests lock those behaviors without depending on parsing.
The adjacent pre-change options/directive baseline passes 11 tests; adding the
contracts yields 16 passing C# tests.

The exact test bodies also pass against the emitted Raven component (five tests)
in /tmp/parseoptions-parity-tests. The temporary consumer only adds aliases for
ParseOptions and SourceCodeKind to select Raven types; all assertions and inputs
are unchanged. The component is emitted from the maintained ParseOptions.rvn and
AssemblyInfo.rvn sources, preserving its normal friend-assembly access. Commands
use /tmp/raven-variance-inference-seed/rvnc.dll with --framework net11.0,
--output-type classlib, --emit-core-types-only and a reference to that seed's
Raven.CodeAnalysis.dll. Logs: /tmp/ported-parse-options-friend-emit.log and
/tmp/parse-options-raven-contract-tests.log.

This is a reduced execution probe, not full Raven source ownership: Diagnostic
and DocumentationFormat still come from the C# bootstrap in this probe. The
Raven source and generator/runtime batch remain pending, and the shared parity
project will link these tests when that complete dependency closure qualifies.
The compiler reports existing default-initialization and null-suppression warnings
in this source; emission succeeds and the tested default values match C#.
No C# or Raven implementation algorithm was changed in this test slice.

The full 1,065-input analysis remains live in session 28721, with PID 62222
confirmed active after six minutes. Do not launch a replacement based on its
quiet log. Its terminal result, full emission and source-owned parity are still
required before committing the pending syntax-runtime translation.

## PORT-103 — accessible method and field hiding candidates

The PORT-101 full 1,065-input analysis is terminal and successful: zero errors,
1,817 warnings, 759.6 seconds. Source hashes match the original manifest. This
clears the dictionary-copy and normalization diagnostics from PORT-100. The
warning inventory contains 1,664 explicit null-suppression warnings and twelve
member-hiding warnings, including generated private cache fields.

Those cache warnings reduce to a shared binder defect: method/field candidate
search ignored accessibility. A three-test baseline passes. New Roslyn-oracle
private/protected/internal/public cases and a neoCLR host-reference case expose
two failures before the fix (six controls pass). Candidate search now uses the
existing AccessibilityUtilities rule from the declaring type and continues past
inaccessible members. No field renaming or generator workaround is needed.

All 48 focused and adjacent member-hiding, accessibility, inheritance and override
contract tests pass on .NET 11 after the change. Compiler/test builds, formatting
and diff checks pass. The source/interface semantic rule is shared with neoCLR;
its focused check uses host references and claims no native execution. Runtime
encoding and override validation are unchanged. The binder is not yet translated,
so the correction belongs to the C# bootstrap and benefits generated Raven code.
Spec/API docs and changelog describe the diagnostic correction. Existing syntax
and highlighting are unchanged; no RavenDoc/site generation was run.

Full syntax-runtime emission started from the same 1,065 source hashes and
immutable PORT-101 seed in session 39453 (PID 65774), writing
/tmp/node-runtime-variance-emit.log and, on success,
/tmp/Raven.CodeAnalysis.Raven.dll. It deliberately does not include this later
diagnostic-only fix. Do not restart it while active.

The C# side of the prepared expanded parity corpus passes 322 tests using
/tmp/syntax-runtime-parity/CSharp/Probe.csproj. The corresponding Raven consumer
is /tmp/syntax-runtime-parity/Raven/Probe.csproj and must run after successful
emission. It reuses SharedTests.props plus the existing statement/declaration
factory tests and the ParseOptions contracts. Temporary identity checks verify
syntax-runtime assembly ownership and that all emitted types load. The driver
supplies a bootstrap compiler reference; unported IModuleSymbol and
DocumentationFormat dependencies remain explicit limitations. The Raven consumer
aliases bootstrap DocumentationFormat while selecting Raven syntax/runtime types.
Full emission and Raven-side parity are still pending; the runtime source batch
remains uncommitted.

## PORT-104 — abstract properties are storage-free contracts

The successful full analysis reports initialization warnings on generated
abstract syntax-node properties. Inspection shows a compiler defect rather than
a port problem: abstract accessor lists and shorthand abstract properties receive
synthesized backing fields and auto-property classification. The initialization
analyzer then treats the contract as stored state; emitted metadata also contains
the unnecessary field.

A 41-test initialization/override baseline passes. Seventeen new focused cases
fail before the correction: eight cold/warm symbol checks, four analyzer cases,
four emitted-metadata cases and one neoCLR host-reference symbol case. Shared
property binding now excludes abstract members when creating storage. Accessor
creation is unchanged. No analyzer suppression, generated-source workaround or
target-specific implementation is introduced.

After the correction, 116 semantic/analyzer/adjacent property tests and sixteen
isolated metadata/runtime tests pass on .NET 11. The latter cover abstract field
absence plus concrete accessor identity, auto-property stability and constructor
initialization behavior. Compiler/test builds, whitespace formatting and diff
checks pass. Spec/API docs, CLI bridge notes and changelog describe the shared
contract and corrected metadata. Native guest execution and Framework/NanoFramework
are not claimed; the neoCLR check uses host references. No syntax/highlighting
change or RavenDoc/site generation is required.

TypeMemberBinder is not yet translated. This C# bootstrap correction benefits
the unchanged Raven generated abstract declarations when built with the updated
compiler. The full emission in session 39453 still uses immutable PORT-101 and
therefore predates PORT-103/104. Its result remains useful for exposing emission
gaps, but final qualification must use the updated compiler. Source hashes remain
unchanged; do not replace the active process. Its latest verified PID is 65774.

## Raven syntax API completion checkpoint

Author direction (2026-11-02): complete the syntax API, format the Raven code with
opening braces on the same line, then commit the syntax port. Keep C# as the
bootstrap implementation and retain shared C# tests. The pending syntax source
batch is not yet qualified for that commit.

### Required surface

| Area | Current evidence and remaining work |
| --- | --- |
| Generated red/green nodes, factories, visitors, rewriters | The refreshed 1,095-source snapshot emitted successfully and passed all 339 Raven consumer checks; the paired C# consumer passes 334. This validates the frozen syntax-runtime snapshot, including the generic selector fix. Newly translated cyclic grammar parsers remain separately validated until their dependency cycle closes. |
| Handwritten tokens, trivia, lists, nodes, locations and diagnostics | Pending Raven translations exist. Validate behavior and assembly ownership, not just successful source binding against bootstrap references. |
| Small handwritten node/factory conveniences | Added ArrayExpressionSyntax, AssignmentStatementSyntax, CollectionExpressionSyntax, IdentifierName(string), and Block() translations. Syntax parsing passes; they are included in the current full emission snapshot. |
| Macro and attribute syntax helpers | Translations now exist with same-line opening braces. The extension helper emits and matches eight C#/Raven runtime comparisons using bootstrap-owned nodes; full source-owned parity remains pending. |
| Node extension/reflection helpers | SyntaxExtensions and SyntaxNodeReflectionExtensions are translated; reflection list membership was corrected in both versions. Reduced reflection-helper comparisons pass using bootstrap-owned nodes; the final context-fix rerun passes seven comparisons; full source ownership remains pending. SyntaxNodeExtensions and NormalizeWhitespace are now translated; reduced shared tests pass using bootstrap-owned nodes. Final full-source validation remains pending. |
| Parsing entry points | Raven parser contexts/checkpoints/common recovery helpers pass 20 foundation checks. Seventeen declaration/name/directive/pattern/statement parser classes, including type declarations, compilation-unit, namespace, extension, enum, union and macros, now execute together in a Raven component: 301 shared C# and ownership checks pass. The expression parser and its interpolation partial plus LanguageParser remain to be ported and integrated. Green/red runtime nodes and contexts remain bootstrap-owned in the declaration component. Public SyntaxFactory parsing methods and SyntaxTree.ParseText still require the complete grammar cycle; do not substitute bootstrap delegation. |
| Incremental text and submissions | Port SyntaxTree.Parsing, SyntaxTree.Submissions and required parser/incremental dependencies; validate WithChangedText and submission completeness. |
| Generated-code handling | Translated; reduced emission succeeds after ref-to-in applicability fix. The parenthesized-pattern correction restores 16 classifier comparisons with concurrent reads; final full-source ownership validation remains pending. |
| Formatting and diagnostics presentation | Formatter/SyntaxNormalizer translated; all 13 shared formatting tests pass against the Raven component after the generic closure field fix. PrettyGreenTreePrinter translated; 8 printer/annotation tests and an ownership check pass against the Raven component. The iterator receiver defect is fixed; all 11 printer/node component checks now pass. Validate the fully source-owned runtime. |
| Small remaining bootstrap dependencies | DocumentationFormat is now translated (final integration validation pending); symbol contracts such as IModuleSymbol remain bootstrap dependencies. Record ownership explicitly; do not mistake a driver-added compiler reference for Raven implementation coverage. |

### Layout and generators

Use opening braces on the same line and blank lines between declarations in
handwritten Raven syntax code and in
Raven output from both C# and Raven generator implementations. Preserve comments,
string/token contents, accessibility and semantics. Update emitter templates rather
than only reformatting a disposable generated directory. Run the matching generator
checks for both implementations and preserve C# output. Do not generate RavenDoc or
the website during the port.

Before formatting edits, the existing Raven-output generator tests pass 21 cases
against each generator implementation. Logs are
/tmp/syntax-format-generator-csharp-baseline.log and
/tmp/syntax-format-generator-raven-baseline.log.

### Active validation and next gate

The previous immutable snapshot completed successfully: **1,095 sources**,
1,840 warnings, 1741.1 seconds, exit 0 (`/tmp/syntax-api-stabilized-emit.log`).
Its assembly `/tmp/raven-syntax-runtime-stabilized/Raven.CodeAnalysis.Raven.dll`
passed **327 C# consumer checks** (`/tmp/syntax-api-stabilized-consumer.log`),
including owned syntax/runtime types and loading all assembly types. This is
coverage of the implemented surface, not completion of missing parser APIs.

Completed full emission: **1,095 sources**, session **72506** (exit 0), immutable snapshot
`/tmp/raven-syntax-current-model-snapshot`, seed
`/tmp/raven-syntax-current-model-seed`, log `/tmp/syntax-api-current-model-emit.log`,
output `/tmp/raven-syntax-runtime-current-model/Raven.CodeAnalysis.Raven.dll`.
It incorporates current generated attribute slot ordering and token missing-state
preservation. The newer cyclic grammar parser components remain excluded until
their expression/statement/type-declaration dependencies are source-owned.

Paired consumers are prepared at `/tmp/syntax-runtime-current-model/CSharp` and
`/tmp/syntax-runtime-current-model/Raven`, with new printer, node annotation and
missing-token regressions. Cross-assembly generated catalog/kind/facts checks
remain Raven-only checks, comparing the port to the seed. The Raven consumer has now run: 338 passed and one failed; see the final checkpoint below. Do not infer current-source parity from the earlier
frozen snapshot or bootstrap-owned dependencies in reduced parser tests.

Final acceptance requires the completed API, an updated full build, both
generator outputs, Raven formatting and shared C# tests against the final Raven
assembly. The broader pattern suite has one independently verified pre-existing
generic hierarchy inference failure. Detailed chronology, reductions, logs and
validation scope are recorded in `raven-port-progress.md`.

#### Union declaration parser and inherited property patterns

- Translated `UnionDeclarationParser` directly to Raven, retaining nominal cases,
  structural member lists, modifiers, constraints, separators and recovery. The
  parser remains inheritable, with private implementation helpers.
- The translation exposed shared binder diagnostic RAV1602 for inherited members
  in property patterns (`TerminatorToken.Kind` and `IsMissing`). Pattern lookup
  now uses `SymbolQuery` and ordinary lazy source-signature completion. The binder
  is still C#-owned; this shared correction applies before target emission.
- Focused baseline: 27 property-pattern tests passed. Five new source/metadata
  runtime cases failed before the fix and pass afterward, including nested paths
  and both matching and nonmatching values. Final combined C# run: 59 passed
  (`/tmp/union-inherited-pattern-final.log`).
- Raven component emitted successfully with one existing nullable-suppression
  warning (`/tmp/union-parser-fixed-emit.log`). Shared C# union contracts plus
  Raven ownership check: 12 passed (`/tmp/union-parser-raven-parity.log`).
  These tests execute the Raven parser with bootstrap-owned grammar dependencies;
  they do not establish a fully Raven-owned parser or native neoCLR execution.
- Full current-model emission session 72506 remains live at this checkpoint;
  its frozen inputs do not include this newer union parser component.

#### Namespace parser: enum ordering, recovery and sibling closures

- Translated `NamespaceDeclarationParser` directly, including braced/file-scoped
  declarations, `module` tokens, modifiers, imports/aliases, nested declarations,
  declaration separators and recovery. Helpers remain private; the class remains
  inheritable. Mutable C# parameters use local mutable copies in Raven.
- Baselines: 278 namespace/declaration tests and 162 enum tests passed. The port
  exposed missing same-enum relational operators. Shared binding now admits them;
  CLI comparisons honor the underlying signedness. Portable lowering carries the
  same behavior for its existing Int32 enum capability. Four signed/unsigned
  .NET runtime cases and four portable admission cases pass.
- Misplaced imports/aliases previously reordered source during recovery. Both
  C# parser entrypoints now retain them as skipped syntax at their original
  positions. Raven namespace parsing and the common parser helper mirror this.
  The affected union diagnostic fixture now places imports before declarations.
- The namespace component exposed incompatible closure frames for self-only
  local functions called by siblings. CLI closure setup now resolves their
  lexical method owner before defining hidden parameters; source local-function
  symbols themselves can be stored under the containing type. The namespace
  runtime crash no longer reproduces. No Raven workaround replaces the local
  functions, and native VM execution is not claimed.
- Current focused C# validation: 77 passed, including adjacent closure/iterator
  coverage (`/tmp/namespace-closure-final-tests.log`). Raven namespace component:
  12 passed (`/tmp/namespace-parser-lexical-parity.log`), emitted with one existing
  checkpoint-disposal warning. Grammar dependencies remain bootstrap-owned.
- An additional gap surfaced while constructing enum tests: metadata constant
  fields such as `uint.MaxValue` / `ulong.MaxValue` are rejected as enum member
  initializers with RAV0412. Keep this open for the next stabilization slice.
  The signedness runtime tests pass actual high unsigned enum values through
  reflection so they test comparisons independently of constant evaluation.
- Full syntax snapshot session 72506 remains live and predates this component.
  Its completion will not establish current namespace/foundation source parity.

Final namespace slice validation: **465 C# tests passed** across enum, namespace,
directive-order and declaration-separator coverage
(`/tmp/namespace-enum-verified.log`). The revised Raven parser foundations,
including source-owned `PreserveMisplacedDirective`, passed **20 shared C# and
ownership checks** (`/tmp/syntax-parser-recovery-final-parity.log`). Both focused
and broader checks now pass; no native neoCLR execution was performed. Touched
C# files were whitespace-formatted, Raven uses same-line opening braces and
blank declaration spacing, and `git diff --check` passes.


#### Full current-model snapshot completion

Session 72506 completed successfully: 1,095 sources, 1,840 warnings, 1485.1 seconds,
exit 0. The expanded Raven consumer suite then reported **338 passed, 1 failed**
(`/tmp/syntax-api-current-model-raven-consumer.log`). The failing shared case is
`PrettyGreenTreePrinterContractTests.FlattenedListsRetainOriginalSlotIndices`:
`SyntaxFactory.List<TNode>(IEnumerable<TNode>)` throws `BadImageFormatException`
in its generated selector lambda (`SyntaxList`1.rvn`, line 108). The matching
C# consumer previously passed 334 tests (the Raven suite additionally includes
five cross-assembly identity/catalog checks). Preserve this failure and reduce
its generic method/lambda metadata before refreshing the next full snapshot.
The copied-token missing-state and annotation regressions pass in the owned
Raven assembly. This result supersedes earlier notes that session 72506 was live.
The full syntax API and final syntax-batch commit remain incomplete.

#### Generic selector metadata and enum initializer stabilization

- Reduced the full-assembly `SyntaxFactory.List<T>` failure to a C# runtime test
  compiling a generic LINQ selector in Raven. It reproduced the same
  `BadImageFormatException`. Captureless lambdas now retain enclosing generic
  method context through its closure frame. A second regression with a generic
  enclosing type exposed alias-slot confusion; method aliases now select the
  trailing closure parameters, keeping type and method parameters distinct.
- Four new selector cases plus existing generic/sibling/iterator closure coverage
  pass: **14 tests** (`/tmp/generic-selector-alias-tests.log`). The Raven syntax
  source remains a direct translation; no selector workaround was introduced.
- The prior enum-constant gap is resolved. Enum initializers now use the shared
  binder constant evaluator, including metadata fields and arithmetic. Eight
  initial regressions reproduced failures; the final suite also covers `1 + 1`.
  Removed the stale expectation that `1 + 1` is nonconstant and retained a real
  nonconstant case (`System.Environment.TickCount`). Maximum-valued members are
  valid; implicit overflow is diagnosed on the following member that needs it.
- Enum semantic/runtime/portable adjacent coverage: **39 passed**
  (`/tmp/enum-constant-verified.log`). This is modern .NET and shared portable
  contract validation, not native neoCLR execution. Compiler semantic/codegen
  layers are still C#-owned; corresponding Raven layers have not yet been ported.
- A fresh immutable **1,095-source** build is running as session **90333**:
  `/tmp/raven-syntax-generic-selector-snapshot`, seed
  `/tmp/raven-syntax-generic-selector-seed`, log
  `/tmp/syntax-api-generic-selector-emit.log`, output
  `/tmp/raven-syntax-runtime-generic-selector/Raven.CodeAnalysis.Raven.dll`.
  It includes the generic selector compiler fix and current syntax foundations;
  its compiler seed predates the later enum-constant correction. Do not mutate
  that seed or restart the live process. Paired consumers are prepared under
  `/tmp/syntax-runtime-generic-selector/{CSharp,Raven}`. Run the Raven consumer
  only after successful emission. New cyclic grammar parsers remain separately
  validated and excluded until their source-owned dependencies are available.

The refreshed seed's C# syntax consumer passes **334 checks**
(`/tmp/syntax-api-generic-selector-csharp.log`). Session 90333 was confirmed live
at this checkpoint. Whitespace formatting and `git diff --check` pass; syntax
completion and its final batch commit are still pending.

#### Compilation-unit parser and combined declaration parser validation

- Translated `CompilationUnitSyntaxParser` directly to Raven, including compilation
  attributes, directives, global import blocks, declarations, top-level statements,
  modifier handling and the single-member entry point. The class remains
  inheritable with private helpers. Removed the same unused lookahead local in
  C# and Raven. Raven formatting uses same-line braces and declaration spacing.
- Baseline: 51 focused compilation-unit/directive/entry-point checks passed.
  Added shared source/shape/EOF contracts for empty input, trivia, namespaces,
  module tokens, imports/aliases, assembly attributes, global imports, top-level
  statements, functions and macros.
- The preceding misplaced-directive recovery changed the internal single-member
  entry point to return an incomplete member for an import/alias. Two tests
  reproduced this in both implementations. Start fragment parsing in the imports
  state so standalone directives retain the prior null result.
- Four new malformed global-import cases reproduced silent token loss. Both
  implementations now preserve unexpected tokens as skipped trivia on the next
  import keyword or closing brace, retaining text even when the brace is missing,
  and report the relevant diagnostics. No new syntax model or grammar is required.
- C# validation: **160 passed** (`/tmp/declaration-parser-cluster-recovery-csharp.log`).
  The combined Raven declaration parser assembly builds with 18 warnings
  (`/tmp/declaration-parser-cluster-emit.log`). Its inputs are 13 completed parser
  classes, the Raven attribute extension, and test friend access; see
  `/tmp/declaration-parser-cluster/command.json`. It uses the current seed at
  `/tmp/raven-compilation-parser-seed`.
- Unlike earlier isolated checks, compilation-unit calls now use Raven-owned
  name, directive, constraint, attribute, enum, union, namespace and macro parser
  implementations together. Expression, statement, type and extension declaration
  parsers, green/red runtime nodes and parser contexts are still bootstrap-owned
  in this component. This does not complete the source-owned grammar cycle.
- Full syntax rebuild session 90333 remains live on its frozen earlier inputs;
  it does not include this new compilation-unit parser.


Final combined declaration-parser validation: **146 shared C# and ownership checks
passed** against the Raven assembly
(`/tmp/declaration-parser-cluster-verified-raven.log`); the matching C# contracts
plus adjacent public entry-point/global-import tests passed **160 checks**.
Touched C# files were whitespace-formatted; `git diff --check` passes. This
completes the compilation-unit component slice, not the full syntax API or its
pending commit. Extension/type/statement/pattern/expression parser dependencies
remain to be translated.


#### Extension declaration parser and recovery

- Translated `ExtensionDeclarationParser` directly, preserving its closed class
  shape, private helpers, generic constraints, methods, properties, indexers,
  events, operators, conversions and accessor declarations. The Raven source
  uses same-line opening braces and blank lines between declarations.
- Baseline: 16 adjacent extension semantic/recovery tests passed. New shared
  contracts exposed source-token loss in malformed members and accessors in the
  C# implementation. Both sources now retain those tokens as skipped syntax and
  preserve diagnostics. No grammar, highlighting or runtime-specific change is
  required.
- Validation on modern .NET: 32 focused C# tests passed
  (`/tmp/extension-parser-recovery-tests.log`). The combined Raven component now
  includes 14 parser classes and passes 162 shared contract and ownership checks
  (`/tmp/extension-parser-cluster-raven.log`). Emission succeeded with 19 warnings.
  Compilation-unit calls now also use the Raven extension declaration parser.
- Syntax nodes, contexts and remaining expression/statement/type dependencies
  are still bootstrap-owned in this component. These checks do not establish
  native neoCLR execution or completion of the source-owned syntax API.
- Touched C# sources and tests were whitespace-formatted. The full syntax build
  remains active on its frozen earlier input; final syntax qualification and the
  requested syntax batch commit remain pending.


#### Completed generic-selector syntax-runtime validation

The frozen 1,095-source snapshot completed with exit 0 in 1,428.6 seconds
(1,840 warnings). All **339 Raven consumer checks pass** in
`/tmp/syntax-api-generic-selector-raven-consumer.log`; its paired C# consumer
passed 334. This supersedes the earlier 338/339 result and verifies the generic
selector correction against the actual Raven syntax runtime. Build evidence is
`/tmp/syntax-api-generic-selector-emit.log`; the immutable inputs and command are
under `/tmp/raven-syntax-generic-selector-snapshot`.

The newer declaration parser components are not included in this snapshot.
Public parsing entry points, the remaining grammar dependencies and final syntax
batch qualification remain incomplete. Validation ran on modern .NET, not native
neoCLR.


### Pattern parser translation and shared stabilization

- Translated `PatternSyntaxParser` beside C#, preserving its inheritable class,
  private options/helpers, logical/comparison/range patterns, property/sequence/
  dictionary/positional patterns, designations and speculative checkpoints.
  Indexed loops use equivalent Raven while loops; C# switches become matches.
  Opening braces and declaration spacing follow the Raven convention.
- Baseline: 47 existing pattern syntax tests passed. Shared internal entry-point
  contracts exercise source/shape/EOF behavior, implicit bindings, precedence,
  guards and incomplete-input recovery. They execute the Raven parser directly
  in the component assembly rather than going through bootstrap public factories.
- Comparison/range operands and identifier constants previously consumed outer
  `and`, `or` and `|` tokens as expression operators. Both pattern sources now
  request an explicit expression-parser boundary. Parenthesized operands keep
  ordinary operators. Public syntax regressions cover the same cases.
- Compiling the direct translation exposed false `RAV0269` diagnostics for an
  `out` parameter assigned in an `if` condition. The shared binder now analyzes
  that condition before either branch and follows unary operands. Four positive
  repros failed before the correction; short-circuit negative coverage remains.
  The owning binder has not yet been ported, so there is no Raven binder copy to
  patch at this stage.
- Recovery contracts exposed missing closing-delimiter diagnostics. Both parser
  implementations now use a local required-token helper that reports
  `CharacterExpected` while preserving missing tokens and source text. Property
  clause speculation still rewinds diagnostics when rejecting a clause.
- A translation-only missing loop increment caused the property-pattern case to
  hang. Sequential execution isolated it; the increment is restored and the
  existing property contracts pass. No Raven language workaround was introduced.
- Final modern .NET validation: **171 C# tests pass**
  (`/tmp/pattern-parser-recovery-csharp.log`), including pattern/range and by-ref
  semantic/runtime adjacency. The 15-parser Raven component emitted successfully
  with 30 warnings and passes **207 shared contract and ownership checks**
  (`/tmp/pattern-parser-verified-raven.log`). Inputs are recorded in
  `/tmp/declaration-parser-cluster/command.json`. Touched C# files and tests were
  whitespace-formatted; `git diff --check` passes.
- The component still uses bootstrap expression/statement/type parsers, contexts
  and green/red nodes. Its own pattern calls now use Raven code. No native neoCLR
  execution is claimed; these parser and binder rules are shared before target
  lowering. No highlighting token or runtime bridge encoding changed. Language
  docs/grammar, compiler API docs, changelog and target notes record the fixes;
  website generation and ravendoc generation were not run.
- The 1,095-source syntax-runtime snapshot has separately passed 339 checks; it
  predates this grammar slice. Public parsing entry points, the remaining grammar
  cycle and the final syntax batch commit are still pending. The next dependency
  slice is the statement/type/expression grammar cycle.

The earlier committed port history above is retained in full. The syntax
checkpoint had temporarily replaced it in the working tree; restoring it keeps
prior stabilization records alongside the current evidence.


### Statement parser translation and local-function reachability

- Translated `StatementSyntaxParser` directly, preserving the inheritable class,
  private helpers and abrupt-transfer parsing mode. The source covers control
  flow, labels, local functions/types, local declarations, parameter patterns,
  exception handling, scoped resource declarations, macros and recovery. Nested
  statement parsers inherit the expression-mode flag as in C#. Raven formatting
  uses same-line braces and blank lines between declarations.
- Removed an unused incomplete-statement lookahead and explicitly initialized
  the nullable `LastStatement` property to null in both sources. Corrected the
  Raven pattern parser's diagnostic interpolation spelling to preserve its C#
  message. There is no syntax-model/generator change in this slice.
- Baseline: 79 statement/parameter tests passed. Added 51 shared internal-parser
  contracts for source and node shape, EOF, parameter lists, skipped tokens,
  abrupt-transfer expression mode and inheritance of that mode in nested blocks.
- Emission exposed false unreachable-code warnings on local functions declared
  after terminal code. Four reduced public `AnalyzeControlFlow` cases reproduced
  the defect before correction. The shared control-flow walker now excludes
  local declarations from enclosing executable flow without reviving the endpoint.
  A separate regression confirms that unreachable statements inside a local
  function still receive diagnostics. The semantic-model implementation has not
  yet been ported, so there is no Raven copy of that walker to patch yet.
- Final modern .NET validation: **181 C# checks pass**
  (`/tmp/statement-parser-verified-csharp.log`), including statement/parameter and
  control-flow/throw-diagnostic adjacency. The 16-parser Raven component builds
  with 46 warnings in 102 seconds and passes **258 shared contract and ownership
  checks** (`/tmp/statement-parser-verified-raven.log`). The declaration assembly
  and recorded command remain under `/tmp/declaration-parser-cluster`.
- Compilation-unit, namespace, extension and macro calls now use Raven-owned
  statement/parameter parsing where the translated source calls it. Expression
  and type parsers, green/red nodes and contexts are still bootstrap-owned in this
  component. Calls made inside those bootstrap parser dependencies remain C#.
  These tests do not establish native neoCLR execution or close the grammar cycle.
- Compiler API docs, local-function language docs, changelog and target integration
  notes record the shared reachability correction. No grammar token, highlighting
  rule or CLI bridge encoding changed. C# formatting and `git diff --check` pass;
  ravendoc and website generation were not run.
- Next dependency slice: `TypeDeclarationParser`, followed by the expression parser
  and interpolation partial, `LanguageParser`, and integration of source-owned
  public parsing entry points. Final syntax API qualification and its requested
  batch commit remain pending.


### Type-declaration parser and explicit indexer stabilization

- Translated `TypeDeclarationParser` beside C#, preserving the inheritable class,
  private helpers, class/struct/record/interface headers, base/permits lists,
  constructors (including `self` and `base` initializers), members, accessors,
  operators, delegates, case fields and parameter parsing. Raven code uses
  same-line opening braces and declaration spacing, with direct control flow.
- Baseline: 49 focused class/struct/property/parameter checks passed. Added 43
  shared contracts for whole declarations, member shapes, explicit interfaces,
  recovery and lookahead checkpoint restoration. The initial C# run failed two
  contracts; the initial Raven run reproduced exactly those two failures, with
  its other 299 checks passing.
- Both sources now recognize reserved `self` after an interface qualifier when
  parsing an explicit indexer. `self` is not made an ordinary type identifier.
  Both accessor-list parsers preserve unexpected input in skipped trivia on a
  missing accessor keyword instead of discarding it.
- End-to-end .NET validation exposed missing explicit-interface symbol links.
  The shared binder now records the source indexer's interface property and the
  interface getter for expression-bodied indexers. Accessor-list methods retain
  their existing implementation links. New symbol/runtime cases verify getter,
  setter and expression-bodied getter dispatch through the interface, returning
  the expected value. The binder itself is not ported yet, so there is no Raven
  binder source copy to change at this stage.
- Final validation: **156 C# checks pass**
  (`/tmp/type-parser-verified-csharp.log`), covering class/record/struct/property
  syntax, parameter lists, interface accessibility, generic implementation flags,
  cross-tree explicit implementations and runtime dispatch. The 17-parser Raven
  component builds with 55 warnings in 125.1 seconds and passes **301 shared
  contract and ownership checks** (`/tmp/type-parser-verified-raven.log`).
- Translated calls now use the Raven type parser and its statement/pattern/name
  dependencies together. Expression parsing and its internally constructed
  parsers remain bootstrap-owned, as do contexts and syntax nodes in this reduced
  component. The separate full syntax-runtime snapshot remains the previously
  qualified 1,095-source/339-check snapshot; these new grammar parsers are not
  included in it yet.
- Changelog, syntax/semantic API docs, interface language docs, grammar and target
  integration notes record the fixes. No highlighting token or new bridge
  representation was added. Runtime evidence is modern .NET only; shared parser
  and binder corrections apply before target-specific lowering. C# whitespace
  formatting and `git diff --check` pass; no ravendoc or website generation ran.
- Next: port `ExpressionSyntaxParser` and its string interpolation partial, then
  `LanguageParser`; close the source-owned grammar cycle and validate public
  `SyntaxFactory`/`SyntaxTree` parsing APIs before the pending syntax batch commit.

### Interpolation helper port and stabilization (2026-11-02)

- Extracted the C# interpolation partial into internal static
  `StringInterpolationParser`, retaining the scanning algorithms and existing
  expression-parser call sites. Added its direct Raven translation. Embedded
  expressions still depend on bootstrap `LanguageParser`; the full expression
  parser and public parsing entry points are not yet ported.
- Added 32 shared C# contracts for detection, escaping, interpolation boundaries,
  missing end tokens, raw multiline text, inner text and outer trivia. Replaced
  an obsolete private-reflection trivia test with direct helper access and
  current Raven interpolation syntax.
- The initial translation exposed a parenthesized-header/cast ambiguity.
  `if (ready)` followed by a line-broken assignment incorrectly consumed the
  body as a cast operand. Shared expression-parser lookahead now preserves the
  header boundary. Three added statement contracts cover if, while and a real
  same-line cast. Focused C# validation: 216 passed
  (`/tmp/interpolation-final-csharp.log`); adjacent conditional/loop/cast parser
  validation: 39 passed (`/tmp/interpolation-header-adjacent.log`).
- Initial Raven execution passed 331/332 checks. Raw multiline text was wrongly
  decoded because the compiler equated the two same-signature local
  `AddTextSegment` functions in different methods. A reduced test failed for
  both capturing and noncapturing functions before the fix. Shared symbol
  equality and hashing now include local-function declaration identity.
  The reduced regressions plus symbol/closure tests pass 36/36
  (`/tmp/interpolation-identity-tests.log`).
- Final Raven parser component build succeeded in 139.4 seconds with 60 warnings
  (`/tmp/declaration-parser-cluster-emit.log`). All 336 shared C# and ownership
  checks pass (`/tmp/interpolation-final-raven.log`), including the previously
  failing raw-text check. The component contains 17 parser classes plus the
  source-owned interpolation helper; bootstrap syntax runtime/contexts and
  embedded-expression parsing remain explicit dependencies.
- Source and test whitespace formatting and `git diff --check` pass. Changelog,
  language rules, compiler API docs and neoCLR integration notes record both
  fixes. No ravendoc or website generation ran. These are modern .NET results,
  not native neoCLR execution or completed public syntax API integration.
- Next: port the main `ExpressionSyntaxParser`, then `LanguageParser`, close
  the grammar cycle and qualify the complete public syntax API before the
  pending syntax batch commit.

### Main expression parser translation (2026-11-02)

- Targeted baseline: 1,762 syntax checks passed before this slice
  (`/tmp/expression-port-syntax-baseline.log`).
- Translated the complete C# `ExpressionSyntaxParser` into Raven, including
  operators, assignments, lambda lookahead/bodies/attributes, calls and trailers,
  collections, macros, matches, conditionals and recovery. The translation keeps
  the algorithms and explicit private members. Per author direction, unconditional
  `while (true)` loops become Raven `loop` statements. Indexed loops preserve
  their increments on both ordinary and continue paths.
- Added 44 shared expression contracts. The first C# run exposed missing
  closing-delimiter diagnostics in tuples and collections; both parser sources
  now report required closing delimiters while retaining missing tokens and input.
  C# syntax validation passed 1,806 checks
  (`/tmp/expression-delimiter-csharp.log`).
- Compiling the translation exposed missing definite assignment for forwarded
  `out` calls in a `while` condition. Four focused positive cases failed before
  the shared method-body analyzer fix; short-circuit negative cases remained
  diagnostic. After the fix, 107 by-ref/assignment checks pass
  (`/tmp/expression-while-out-fixed.log`).
- The full Raven parser component built successfully in 211.7 seconds with
  116 warnings (`/tmp/declaration-parser-cluster-emit.log`). All 406 shared C#
  and ownership checks pass (`/tmp/expression-component-tests.log`), including
  the 44 new expression contracts and existing C# return/throw/await parser tests.
  The tests select the Raven expression-parser type explicitly; the component
  now contains 18 parser classes plus the interpolation helper.
- C# whitespace formatting and `git diff --check` pass. The Raven translation
  uses same-line opening braces and blank lines between declarations. Changelog,
  syntax/semantic API docs and target integration notes record the two shared
  fixes. Existing grammar and highlighting tokens remain unchanged.
- `LanguageParser` and its `ParseResult` remain the next dependency; bootstrap
  syntax runtime/contexts and embedded interpolation parsing still prevent a
  claim of fully source-owned public parsing. No syntax batch commit or ravendoc/
  website generation has run.


### Language parser and immutable local declarations (2026-11-02)

- Ported `LanguageParser` and the value-record `ParseResult`, closing the grammar
  parser cycle within the component. Added 16 shared entry-point/result contracts
  and reused parser-context contracts. Specialized name requests previously fell
  through to general expression parsing; the initial C# baseline exposed this
  failure (17 passed, one failed). Both implementations now dispatch names first.
- Applied the author-directed `let` convention to parser locals that are never
  reassigned, including single-assignment `out let` declarations. Retained mutable
  locals and mutable properties. Recorded this convention and the permitted
  `while (true)` to `loop` translation in AGENTS and the bootstrap procedure.
- This cleanup exposed shared binder defects: declaring calls incorrectly rejected
  readonly output initialization, untyped output declarations could prevent overload
  selection, and generic pre-inference treated newly declared outputs as reads.
  The shared binder now distinguishes initialization from subsequent writes,
  obtains output types from the selected parameter, and excludes unknown outputs
  from overload preference and generic input inference. Later readonly writes
  remain errors; overloads differing only in unknown output type remain ambiguous.
  Declaration-state/cache entries are refreshed with the resolved local type.
- The required generator/solution build succeeded (`/tmp/out-declaration-model-build.log`).
  Final focused C# validation passed 158 by-ref, assignment, overload and parser
  checks (`/tmp/out-declaration-final-tests.log`). A separate runtime regression
  validates the documented `Math.DivRem(..., out let remainder)` initializer and
  following use (one passed, `/tmp/out-declaration-doc-example.log`).
- The final Raven parser component built in 208.2 seconds with 117 warnings and
  passed all 424 shared C# and ownership checks
  (`/tmp/language-parser-raven-final.log`). It contains 19 parser classes, the
  interpolation helper and ParseResult. Lexer, contexts and green/red syntax
  runtime remain bootstrap-owned dependencies of this component.
- Changelog, language reference, .NET interop website source, semantic/syntax API
  docs and neoCLR bridge notes record these corrections. Validation executes on
  modern .NET only; native neoCLR execution remains unverified. No RavenDoc or
  website generation ran.
- Public syntax API completion remains pending. In particular, integrate Raven
  SyntaxFactory parsing and SyntaxTree parsing/incremental/submission APIs with
  the source-owned runtime. Review the existing C# entry points that discard
  parse diagnostics or ignore `consumeFullText` in statement parsing, and detached
  node diagnostic retrieval, with shared regressions before claiming parity.
  The pending syntax batch remains uncommitted until that completion gate passes.


### Internal parsing entry-point diagnostics (2026-11-03)

- The preceding immutable-local slice made verified progress: 159 focused C#
  checks and 424 Raven component checks passed. This slice advances the pending
  public parsing API integration by correcting its internal entry points first.
- Existing LanguageParser contracts passed before changes. Three additional
  cases exposed two failures: node-only ParseSyntax dropped recovery diagnostics,
  and ParseStatement ignored consumeFullText. C# and Raven now preserve context
  diagnostics on node-only green roots and use the result-producing statement
  path for full-input validation. The ParseResult API still returns its diagnostic
  list separately, avoiding duplicate attachment by its callers.
- Targeted C# build and 117 parser checks pass (`/tmp/parser-entry-tests.log`).
  Source/test whitespace formatting and diff checks pass. Changelog and syntax
  API documentation record the behavior and explicitly retain the outstanding
  public detached-node diagnostic retrieval/integration work.
- Final Raven component build succeeded in 197.0 seconds with 118 warnings;
  all 427 shared C# and ownership checks pass (`/tmp/parser-entry-raven-tests.log`).
  The reduced component still uses bootstrap lexer, contexts and syntax runtime.
  Validation ran on modern .NET; no native neoCLR execution or documentation
  generation was performed. Public API completion and the syntax batch commit
  remain pending.


### Public factory parsing translation (2026-11-03)

- The previous internal-entry-point slice made verified progress (117 focused C#
  and 427 Raven component checks passed). This slice translates all public
  SyntaxFactory parsing overloads into a separate partial file, preserving the
  bootstrap API, fragment offsets, fallback shapes and member restrictions.
  Locals use let and Raven declaration formatting is retained.
- Added 11 shared C# factory contracts covering string/SourceText overloads,
  offsets, source preservation and member acceptance/rejection. These plus the
  internal entry-point contracts pass 30/30 against C#
  (`/tmp/factory-parser-csharp.log`). Public detached-node diagnostics and
  compilation-unit factory diagnostic retention remain explicit pending gaps;
  this translation does not redefine their current behavior as final correctness.
- The Raven parser/factory component built successfully in 215.8 seconds with
  118 warnings. All 439 shared C# and ownership checks pass
  (`/tmp/factory-parser-raven.log`), including the 11 new factory contracts and
  explicit assembly ownership of the public factory and LanguageParser.
  This validates source-owned factory/grammar code with bootstrap-owned lexer,
  contexts and green/red syntax runtime, not full runtime integration.
- Test whitespace formatting and git diff checks pass. No RavenDoc/website
  generation ran; validation executes on modern .NET, not native neoCLR.
  Next: SyntaxTree parsing, incremental/submission APIs and diagnostic retrieval,
  then full-runtime integration and the pending syntax batch commit.


### SyntaxTree parsing and submission translation (2026-11-03)

- The preceding factory slice made verified progress: 30 focused C# checks and
  439 Raven component checks passed. Before this slice, 30 tree/submission checks
  and 39 incremental-update checks passed against C#
  (`/tmp/syntax-tree-port-baseline.log`, `/tmp/syntax-tree-incremental-baseline.log`).
- Translated SyntaxTree.Parsing, including full parsing, generated-text parsing,
  incremental replacement, recovery/fallback policies, diagnostic span updates,
  fallback reason/exception and SyntaxFactory.ParseSyntaxTree overloads.
  The candidate-parent loop preserves advancement on every continue path.
  Added SyntaxTree.Submissions and the SubmissionCompleteness enum, preserving
  lexical/directive/trailing-missing-syntax classification and cancellation.
- Local values use let unless reassigned. ParseTextCore attaches the final root
  directly instead of reassigning a temporary. All three new files parse without
  diagnostics (`/tmp/syntax-tree-port-parse-check.log`); this is syntax validation,
  not evidence that binding or emitted runtime behavior is correct.
- Started full integration build in session 47716: immutable 1,116-source inputs
  `/tmp/raven-syntax-public-integration-snapshot`, manifest with hashes and exact
  command; seed `/tmp/raven-syntax-public-integration-seed`; output expected at
  `/tmp/raven-syntax-runtime-public-integration/Raven.CodeAnalysis.Raven.dll`;
  log `/tmp/syntax-api-public-integration-emit.log`. It includes source-owned
  runtime, lexer, contexts, grammar, factories and tree APIs. Poll the same
  process/handle until terminal; do not restart from an observation timeout.
- Expanded paired consumers at `/tmp/syntax-runtime-public-integration` reuse
  factory, tree, submission and incremental C# tests. The C# consumer passes
  414 checks (`/tmp/syntax-public-integration-csharp.log`). The Raven consumer
  has not run: full emission is pending, and incremental tests also require
  the unported public PrettySyntaxTreePrinter/PrinterOptions API. Preserve those
  tests and port that API rather than mistaking bootstrap printing for coverage.
- Public detached-node diagnostics and compilation-unit factory diagnostic
  retention remain known gaps. Full integration acceptance, permanent project
  wiring and the syntax batch commit remain pending. No RavenDoc/website
  generation ran; no native neoCLR execution is claimed.


### Public syntax-tree printer translation (2026-11-03)

- The previous tree API slice made progress by translating parsing/incremental/
  submission APIs and starting the immutable integration build. Re-polled session
  47716 and confirmed its compiler process remains active; no restart occurred.
- Translated PrinterOptions and the complete PrettySyntaxTreePrinter into Raven,
  including extension entry points, list grouping, trivia/structured trivia,
  locations/spans, colors and annotation/diagnostic presentation. The private
  PrintableChild helper retains its class/reference semantics and constructors.
  Locals use let unless mutated. Nullable annotations follow the reflected APIs;
  GetTokenText no longer takes an unnecessary ref parameter in either source.
- Existing printer baseline passed two checks. Three new finite-depth cases
  exposed two failures: traversal began at MaxDepth rather than zero. A further
  trivia-depth case failed because trivia ignored the bound. Both implementations
  now count from zero and bound trivia/structured-trivia and child presentation.
  The seven printer cases plus 39 adjacent incremental cases pass against C#
  (`/tmp/tree-printer-final-csharp.log`).
- The Raven printer component emits successfully (18.4 seconds, 29 warnings;
  `/tmp/tree-printer-final-emit.log`). Final component validation passes 16 checks
  (`/tmp/public-printer-final-parity.log`): seven shared cases, explicit assembly
  ownership, and eight exact-output comparisons covering 32 presentation
  combinations. Nodes/parser remain bootstrap-owned in this reduced component.
- Initial component aliases used the same names as enclosing namespace types,
  allowing the shared tests to select bootstrap code. Unique TestPrinter and
  TestPrinterOptions aliases plus an explicit ownership assertion corrected the
  harness. Only the final 16-check run is authoritative Raven printer evidence;
  it supersedes the earlier five-check result.
- Changelog/API docs record the depth fixes; whitespace formatting and diff
  checks pass. No RavenDoc/website generation or native neoCLR execution ran.
- The ongoing 1,116-source snapshot predates this printer translation and the
  latest C# printer corrections. Keep it immutable and inspect its terminal
  diagnostics before preparing the next integration snapshot with these files.
  Full source-owned integration, detached-node diagnostics, permanent parity
  project wiring and syntax batch commit remain pending.


### Syntax completion gate: diagnostics and integration (2026-11-03)

- Author direction: continue until the syntax work is committed, then pause the
  active porting goal. Do not pause before the commit or mark the full compiler
  port complete. The objective remains broader than this syntax milestone.
- Corrected public compilation-unit factory parsing to retain its source tree and
  diagnostic locations. Regression testing exposed zero-width EOF diagnostics
  being omitted from span queries; both SyntaxTree implementations now include
  diagnostic markers at either boundary without changing general TextSpan overlap.
  The class case also exposed an absent missing-closing-brace diagnostic, now
  reported by both type parsers while preserving source and missing-token shape.
- Detached node diagnostics now preserve immutable SourceText/path context on
  diagnostic copies attached by node-only parser entry points. DiagnosticInfo
  converts this context to accurate external-file locations (SourceTree remains
  null), including nonzero input offsets. Nonrecursive node queries expose directly
  attached green diagnostics. Incremental ParseResult diagnostics remain separate.
  Focused factory/tree/parser/coordinate/printer validation passed 174 checks
  (`/tmp/detached-diagnostics-tests.log`). New regressions failed before corrections.
- First full integration snapshot (1,116 sources, session 47716) is terminal with
  two RAV0103 errors in static local functions calling siblings in submission
  completeness. The reduced runtime case failed before the shared binder fix.
  Static local lookup now admits explicitly static siblings across the scope
  boundary while still excluding captured state/nonstatic siblings. Fifteen
  focused/adjacent checks pass (`/tmp/static-sibling-tests.log`). The Raven binder
  is not ported yet; this shared C# correction supplies the bootstrap compiler.
- Started the next immutable snapshot: 1,118 sources, session 20216,
  `/tmp/raven-syntax-public-integration-v2-snapshot`, seed
  `/tmp/raven-syntax-public-integration-v2-seed`, output
  `/tmp/raven-syntax-runtime-public-integration-v2/Raven.CodeAnalysis.Raven.dll`,
  log `/tmp/syntax-api-public-integration-v2-emit.log`. It includes the printer,
  diagnostic changes and corrected static-sibling bootstrap. Poll the existing
  session/process until terminal rather than restarting on an observation timeout.
- Wired complete syntax-tree generation into the permanent Raven project, using
  intermediate generated files and an explicit bootstrap symbol-contract reference.
  MSBuild input validation reports 1,118 unique compile files (989 generated) and
  no duplicate legacy kind/facts inputs (`/tmp/syntax-port-project-inputs.log`).
  Shared syntax/parser tests and assembly-ownership checks now belong to the
  permanent CompilerParity projects. C# passes 875 checks
  (`/tmp/permanent-syntax-parity-csharp.log`). Permanent Raven project validation
  is still pending the current snapshot result and actual project build.
- Repository baseline stopped on AttributedCustomUnionTests (struct case): the
  documentation constructor xref points to method__ctor.html instead of index.html
  (`/tmp/syntax-final-repository-baseline.log`). This fixture invokes documentation
  generation. Do not claim a green full baseline or a verified pre-existing failure.
  A compiler-only continuation excludes the three documentation-generator test
  classes to honor the porting constraint: session 93275,
  `/tmp/syntax-compiler-baseline-no-docs.log`; exact exclusions are in
  `/tmp/syntax-baseline-doc-exclusions.txt`. Generator parity runs separately in
  session 59885 (`/tmp/syntax-final-generator-parity.log`).
- Remaining gates: inspect v2 diagnostics, fix integration/runtime defects, run
  the actual permanent Raven project/consumer and generator checks, inspect broad
  compiler results, finish docs/checklist/formatting, commit the syntax batch,
  then explicitly pause the active goal as requested. Native neoCLR execution
  has not been validated.


### Syntax commit gate: quoter and final integration (2026-11-03)

- The 1,118-source v2 snapshot emitted successfully in 1,729.4 seconds with
  1,983 warnings. Its C# consumer passed 827/875 checks; 48 traversal-dependent
  checks exposed iterator address-taking that wrote temporary locals while
  subsequent yields read hoisted fields. The initial TryParse/out reduction hit framework projection diagnostics, so
  a source-defined out method is used to isolate shared iterator lowering.
- RavenQuoter and options are now translated. The separately emitted component
  passed 12 C# checks, including explicit assembly ownership. These tests still
  use bootstrap-owned nodes; full project ownership remains the final gate.
- Quoter stabilization fixed nested-type static lookup, local-function parameter
  shadowing, nested return-type inference, tuple capture traversal and protected
  loop exits. A generic-array delegate regression exposed a persisted Reflection.Emit
  definition-lookup limitation; a CLI reflection adapter retains the actual delegate
  signature. The 59 focused/adjacent runtime checks pass before the iterator fix.
- Generator parity completed: 69 C# checks and 78 Raven checks passed.
- The compiler-only baseline hit a stale macro-expansion test expecting the old
  attribute spelling. Its assertion now expects `#[ComponentBoundary]`, and focused
  macro tests pass. The earlier RavenDoc link failure remains separately recorded;
  documentation generation is excluded from the follow-up compiler baseline.
- The actual repository project parity script is running with quoter, full syntax
  generation and the current compiler, logged at /tmp/syntax-final-project-parity.log.
  A passing emission alone is not acceptance: the C# tests must execute against
  the Raven-owned runtime before committing and honoring the requested pause.


Final-gate update:

- Permanent C# parity: 886 passed, including the quoter tests.
- Changed runtime slices: 120 passed in four isolated batches; adjacent loop/goto/
  disposal coverage: 28 passed. Iterator-focused coverage: 39 passed, including a
  source-defined out-method regression that isolates hoisted storage from optional
  framework projections.
- `dotnet format whitespace Raven.sln --include <128 touched C# files> --no-restore`
  completed successfully; diff whitespace checks pass. No analyzer/style rewrite.
- The first actual Raven project invocation was deliberately terminated before
  completion when its default documentation-generation setting was noticed.
  The port project now disables Raven/XML/Markdown documentation generation.
  The final Raven invocation is logged at /tmp/syntax-final-raven-project-parity.log
  with those settings also passed explicitly. This restart is not a successful
  emission result. Historical component snapshots remain independently recorded.
- The compiler-only follow-up baseline excludes the three documentation-generating
  test classes. Dependency builds still generated Core/Macros intermediate docs
  before this setting was noticed; no site generation was requested or performed.


The broader compiler baseline exposed one more shared defect in constrained generic
match recursion. It reproduces with the earlier v2 seed as well as the current
compiler: `Evaluate(left)` and `Evaluate(right)` failed to infer the enclosing T.
Ordinary-argument inference now admits that identity bound, while contextual
callback hints keep the existing placeholder exclusion. The existing regression
and 123 focused generic/closure/scope checks pass. The affected 8-class baseline
batch is being rerun; remaining classes resume separately rather than repeating
already-passing batches. Logs: /tmp/recursive-inference-tests.log,
/tmp/syntax-match-batch-fixed.log and /tmp/syntax-final-compiler-baseline-rest.log.

Public quoter parameter names also retain the C# named-argument contract. The
updated component passes 13 checks, and C# parity passes 887. The full Raven
invocation was restarted once more before emission to include those final source
names. The actual project build uses the checkout seed already containing all
syntax emission fixes; the later recursive-inference correction is separately
validated against the C# bootstrap. Public exported syntax-type inventory is now
also checked against the seed in the permanent Raven parity project.


Additional validation at the final gate:

- Overload-resolution feature suite: 439 passed using the current built test
  assembly (same repository suite filter, no dependency rebuild or docs generation).
- The latest reduced scope suite passes 11 cases, including plain and mixed-branch
  recursive iterator traversal and a recursive generic runtime call.
- TextMate regression script passes. Macro-expansion LSP tests pass all 18 checks
  after rebuilding current net10.0 dependencies with documentation generation disabled.
- The temporary v2 traversal probe confirms direct child nodes are valid while
  iterator-produced child nodes are null in that earlier artifact. The new iterator
  address rewrite is therefore necessary for full-runtime parity, beyond emission.


The actual project gate caught an evaluation-order defect, not 469 independent
syntax failures. Build-time IncludePortSyntaxTree added generated files after
Raven.Language.targets, but standalone compiler evaluation removed obj inputs
and reintroduced the legacy kind/facts files. It selected only 134 sources and
failed with cascading missing-member diagnostics. The project now uses explicit
SDK imports and declares its generated Compile items after SDK/language targets.
Design-time evaluation and the build target now select the identical 1,120 unique,
existing sources, including all 989 generated tree files and excluding legacy
kind/facts inputs. Evidence: /tmp/syntax-project-evaluation-after.json and
/tmp/syntax-project-build-inputs-after.json. The failed project run is retained at
/tmp/syntax-final-raven-project-parity.log; a fresh run with the corrected source
set and latest seed remains required before acceptance.


The compiler baseline's union-import ambiguity fixture placed imports after
namespace declarations. The source-order recovery fix intentionally preserves
those misplaced directives as recovery syntax, so the fixture no longer imported
its cases. Imports now precede declarations and the test asserts clean syntax
before checking semantic ambiguity. The focused test passes; the entire affected
union batch and final baseline tail are being rerun. This is a fixture correction,
not a relaxation of directive ordering. Logs: /tmp/syntax-union-import-fixed.log,
/tmp/syntax-union-batch-fixed.log and /tmp/syntax-final-compiler-baseline-tail.log.

The corrected permanent Raven project build uses the frozen latest compiler
at /tmp/syntax-final-project-seed (DLL hashes in seed-hashes.json). Its log is
/tmp/syntax-final-corrected-project-parity.log. All 1,120 source hashes are recorded
in artifacts/compiler-parity/syntax-source-manifest.json. Documentation generation
is disabled, and build/standalone evaluation select the same generated source set.


Compiler-only baseline completion: 7,849 checks pass across 87 batches after
replacing the two initially failing batch results with successful reruns (281
match/macro checks and 265 union checks). The continuation and final tail completed
successfully. This retains the baseline's existing heavy/runtime/sample exclusions
and additionally excludes AttributedCustomUnionTests, NamespaceDocumentationTests
and RavenDocGenerationTests to avoid documentation generation. The initial full
baseline's RavenDoc xref failure remains recorded and is not claimed as resolved.
The final Raven project build remains the only acceptance gate outstanding.


The complete permanent Raven project compiled all 1,120 inputs and passed 888 of
893 tests. Five submission-completeness cases exposed iterator pattern bindings:
the match wrote a temporary local while resumed reads used a hoisted field.
MethodBodyGenerator now resolves iterator-owned fields for pattern assignment,
just as it already did async fields. A focused runtime test reads a matched string
across two yields; all 12 syntax-port scope cases pass. The first focused build
already included the fix (its log name ends in before but is not a failing baseline).
The full failing parity run provides the before evidence. The frozen corrected
compiler is /tmp/syntax-pattern-final-seed; the final project rerun is recorded in
/tmp/syntax-pattern-final-project-parity.log. This build again generated dependency
Core/Macros XML despite command properties; no RavenDoc/site generation was
requested, and the port project itself keeps documentation generation disabled.

The frozen-before regression run confirms 11 passes and one NullReferenceException
in the new iterator-pattern case; the corrected compiler passes all 12. Adjacent
iterator closure/cancellation coverage brings the corrected focused total to 23.
Logs: /tmp/syntax-iterator-pattern-frozen-before.log and
/tmp/syntax-iterator-pattern-adjacent.log. No Raven source workaround was needed.


Final syntax API acceptance (2026-11-03): the permanent Raven project built the
complete source set with the corrected frozen compiler and passed all 893 tests,
with no failures or skips. This includes the five formerly failing submission
cases, public-type inventory/ownership, syntax traversal and the quoter. The test
results are artifacts/compiler-parity/Raven/results.trx; the build/test log is
/tmp/syntax-pattern-final-project-parity.log. The C# parity project passed 887 tests;
the generator parity projects passed 69 C# and 78 Raven tests. The compiler-only
baseline passed 7,849 checks with the documented exclusions and corrected reruns.
Focused runtime, overload-resolution, language-server and TextMate validation is
recorded above. The final iterator correction passed 23 focused/adjacent runtime
checks and demonstrably fails its new regression on the previous frozen compiler.

Validation executes modern .NET only. It does not establish native neoCLR,
.NET Framework or NanoFramework execution. The earlier RavenDoc xref failure is
still unresolved and explicitly excluded from compiler-only acceptance. No website
publication was performed. C# remains the bootstrap implementation; semantic symbol
contracts remain explicit dependencies of the Raven syntax project. Commit this
syntax slice and pause the broader porting goal at the author's requested boundary.


### Symbol display configuration slice (2026-11-03)

After syntax acceptance and sync, the next dependency boundary is the semantic
symbol API. Start with its independent SymbolDisplayFormat configuration and
option enums, then port the symbol contracts with the coordinated I-prefix
migration required by AGENTS.md. Symbol interfaces have not been renamed in this
preparatory slice; neither mixed interface APIs nor bootstrap-owned implementations
are being presented as a completed semantic port.

SymbolDisplayFormat is translated directly, including all presets and With methods.
Both implementations now have explicit value equality across all eleven options
and exact runtime type, while retaining reference representation and private
setters. Raven uses val/private-set properties with explicit default values.
Records were evaluated: the current primary-parameter-only storage restriction
would reshape this API, so this class implements the value contract explicitly.
See ../symbol-display.md for the contract and test boundary.

The focused baseline passed 47 existing display tests. The port then exposed a CLI
bug: static and instance field/property object initializers discarded their member
assignments. Four reduced runtime cases failed (expected42, actual0). The CLI
constructor driver emitted the raw shared field plan; it now applies Lowerer first,
as the portable constructor path already does. No Raven source workaround is used.
The post-fix focused display/constructor run passed78 tests; isolated Raven value
and cross-implementation preset/enum parity passed6 tests. Final permanent project
parity is running. Logs: /tmp/storage-initializer-before.log,
/tmp/symbol-display-initializers-after.log, /tmp/symbol-display-port-parity-after.log,
/tmp/symbol-display-full-csharp-parity.log and /tmp/symbol-display-full-raven-parity.log.


Symbol display slice acceptance: the permanent Raven project built successfully
in 1,683.5 seconds and passed all 899 tests, with no failures or skips. The
permanent C# parity project passed all 892 tests. The six isolated Raven checks
cover value semantics, cloning/accessor boundaries and differential preset/enum
configuration; the 78 focused C# tests cover display behavior and adjacent
constructor initialization. The full Raven build reports compiler warnings, including explicit non-null
assertions in the translation; this is not a warning-free qualification. No RavenDoc or website
generation was run for this slice. Native neoCLR execution was not tested.
The slice is ready for its own commit; the broader compiler port remains active.


### Documentation value dependencies (2026-11-03)

The next semantic-contract prerequisite is DocumentationComment, DocumentationTag
and DocumentationTagKind. All three now have direct Raven translations. Tags
remain record classes. Comments retain their private construction boundary and
explicit structural value equality, including tag elements; the internal mutable
builder retains identity. Both codebases use range-based blank-line trimming
instead of repeatedly shifting a list. The unused prefix helper and unused tab
local were removed from C# rather than copied into Raven.

The first translation used sealed record, which denotes a closed abstract hierarchy
in Raven. Corrected it to an ordinary record declaration, preserving C# sealed
record metadata; this was a translation correction, not a compiler bug. The
component test asserts both comment and tag classes are sealed and checks record
copy, equality and deconstruction behavior.

The baseline passed 20 existing documentation tests. After the changes, 45 focused
C# tests pass, including adjacent semantic attachment/display cases. All 25 new
shared value/parsing cases pass against the isolated Raven component. That component
uses bootstrap-owned SyntaxTrivia/DocumentationFormat dependencies (explicit Port
alias in the temporary harness), so it is not evidence of full Raven ownership.
The permanent C# parity project passes 926 tests; full Raven project parity and
ownership checks are running before commit. No RavenDoc/site generation was run.
Logs: /tmp/documentation-port-baseline.log, /tmp/documentation-csharp-after.log,
/tmp/documentation-component-parity.log, /tmp/documentation-full-csharp-parity.log,
and /tmp/documentation-full-raven-parity.log. The frozen integration compiler is
/tmp/documentation-port-seed, with DLL hashes recorded in seed-hashes.json.


Documentation slice acceptance: the permanent Raven compiler project built and
passed all 933 parity tests, with zero failures or skips, including ownership
checks for all three documentation types. The permanent C# project passed926
tests; focused C# documentation and adjacent semantic/display coverage passed45,
and isolated Raven component coverage passed25. The build completed successfully
with compiler warnings; this is not a warning-free qualification. Validation
targeted modern .NET; native neoCLR execution was not tested. No RavenDoc or
website generation was run. This slice is committed independently before the
coordinated symbol-contract migration; the broader compiler port remains active.


### Separate symbol naming pass (2026-11-03)

At the author's request, symbol naming is a separate pass before translating the
symbol implementations. The prechange compiler-only baseline passed 7,844 tests
across 88 batches, excluding runtime-heavy/development and documentation generation
suites as recorded in /tmp/symbol-contract-baseline.sh and its matching log.
The Roslyn-aware rename covered compiler and consumer projects, followed by an
audit of embedded Raven source, generator templates and target-specific clients.
See ../api/symbol-contracts.md for the migration contract. Validation is in progress.
The separately reproduced nested macro canonical-name defect is not changed in
this naming pass; retain it as the next stabilization follow-up.

Naming-pass validation so far: the required build script completed; both modern
.NET compiler/driver frameworks build, as do the neoCLR metadata importer/probe,
playground worker, developer CLI, headless language-service tool and integration
test project. The neoCLR build used the independent metadata project in
/Users/robert/Projects/neoclr-raven-port; native runtime execution is not claimed.
The focused naming suite passed 31 tests, C# compiler parity passed 926, generator
parity passed 69 C# and 78 Raven tests, and selected language-service completion,
definition and rename coverage passed 26 tests. Full Raven compiler parity and
the post-rename compiler-only baseline remain pending. Compiler Core/Macros builds
emitted XML/Markdown documentation into ignored build outputs despite the disable
properties; no RavenDoc site generation was invoked. Logs use the prefix
/tmp/symbol-name- (focused, csharp-parity, generator-csharp, generator-raven,
lsp-tests, neoclr-build, playground-build, headless-build, integration-build,
cli-build and testapp-build).

The public/protected metadata audit compares 10,513 rows before and after the
naming pass, with no additions or removals after normalizing the intended type
names and C# extension-block implementation hashes by receiver. It compares
member signatures, accessibility/type flags, inheritance and generic constraints;
it is not an execution proof. See /tmp/raven-symbol-api-audit and
/tmp/symbol-name-api-audit.log. The broader baseline stopped at batch 36 on two
label tests whose reflection helper still looked up the old concrete type name.
Updating that string restored all 33 focused label/naming checks. The first 35
batches passed 3,216 tests; the failing batch and remaining batches are being
rerun with /tmp/symbol-name-baseline-resume.sh. Compiler sources did not change
for this correction, and the full Raven parity build continues unchanged.

Symbol naming acceptance: all 88 compiler-only baseline batches passed, totaling
7,875 tests (3,216 + 761 + 3,898 across the original and resumed runs). Batch 43
initially lacked the compiler-generated XML sidecar because documentation emission
had been disabled; restoring that build fixture passed all 20 focused metadata
reference tests and the repeated batch. This required no compiler behavior change
and did not run RavenDoc. Full Raven compiler parity passed all 933 tests with no
failures or skips; C# parity passed 926. Both generator implementations passed
(69 C#, 78 Raven), and 26 selected language-service tests passed. The default
.NET macro-capabilities sample ran with the expected `capability functions` output,
covering the renamed symbol contract in generated macro adapters. The Raven build
still reports compiler warnings; this is not a warning-free qualification.

Final logs: /tmp/symbol-name-raven-parity.log, /tmp/symbol-name-baseline-after.log,
/tmp/symbol-name-baseline-resume.log, /tmp/symbol-name-baseline-resume43.log,
/tmp/symbol-name-metadata-recheck.log and /tmp/symbol-name-macro-sample.log.
The independent naming pass is accepted for its own commit. Actual symbol
implementation porting and the shared macro canonical-name correction remain
separate follow-ups. The broader compiler-port objective remains active.


### Macro canonical names during symbol review (2026-11-03)

A reduced semantic API probe found that a source macro `Identity` inside
`Outer.Inner` reported `Inner.Identity`: the default `MacroSymbol.CanonicalName`
used short display formatting. The shared contract now uses the namespace's
complete metadata name, preserving every segment independently of display
options. The same defect and correction apply to .NET namespaces and neoCLR
logical modules. The synthesized provider symbol already receives its complete
canonical name explicitly; no duplicate target implementation needs changing.

The focused baseline passed 36 existing macro naming/symbol tests. Eight new
C# regressions cover global, single-segment and nested scopes on both target
semantic paths; four nested cases failed before the fix. Afterward, all 138
regression and adjacent naming, symbol, expansion and completion tests passed.
The compiler and driver built for net11.0. NeoCLR coverage uses host metadata
references and semantic queries, not native runtime execution. No RavenDoc or
website generation was run; no syntax or grammar rules changed.

The Raven symbol contracts have not yet been translated: the current Raven port
uses the bootstrap contract, and its later direct translation must retain this
correction. This is a separate stabilization commit after the naming-only pass.
Logs: /tmp/macro-canonical-baseline.log, /tmp/macro-canonical-before.log,
/tmp/macro-canonical-build.log and /tmp/macro-canonical-after.log.

### Default interface bodies during symbol translation (2026-11-03)

The direct draft of the 30 symbol interfaces and 10 associated enums exposed
unqualified inherited-member lookup failures. The shared binder walked only
`BaseType`, missing the separate interface inheritance graph. It now walks the
constructed base interfaces for interface scopes, including diamond ancestors,
without exposing default interface members as ordinary class members.

Runtime regression coverage then exposed expression-bodied property/indexer
getters being emitted as abstract interface methods. CLI method body recognition
now includes both declaration forms. `SourceCallablePlan` already recognizes
these bodies for portable lowering; no equivalent portable change is required.
Neither binder nor method emitter has been translated to Raven yet, so these
fixes live in the maintained C# bootstrap and must survive their direct port.

Validation: 75 adjacent interface tests passed before the change; the reduced
unqualified property/method repro failed with RAV0103. After the lookup fix,
.NET runtime validation exposed a TypeLoadException for the abstract getter.
After both fixes, 86 focused and adjacent tests pass. Coverage includes generic
diamond lookup, semantic symbol/type queries, .NET runtime dispatch, inaccessible
private helpers, and class lookup boundaries. The neoCLR case checks semantic
binding with host references only, not native execution. The compiler core and
driver built for net11.0; touched C# files passed whitespace formatting. No
RavenDoc end-to-end generation was run. The normal test dependency build did
build RavenDoc and emit compiler-owned XML/Markdown sidecars for Core/Macros;
subsequent focused builds reused dependencies.

The symbol-contract translation remains a draft, not an integrated replacement.
Its next checks concern nullable property patterns and expression results, then
the symbol/display dependency boundary and shared implementation tests. Existing
Raven syntax, text and documentation components remain in place.

Logs: /tmp/interface-lookup-baseline.log, /tmp/interface-lookup-before.log,
/tmp/interface-lookup-after.log, /tmp/interface-body-after.log. The temporary
translation is /tmp/raven-symbol-contract-port/Symbol.rvn, with its latest
compiler diagnostics in /tmp/symbol-contract-port-second.log.

### Nullable whole-property captures during symbol translation (2026-11-03)

The valid Raven translation of the canonical-name getter uses `if let { ... }
containingNamespace = ContainingNamespace`. Its successful whole-value capture
incorrectly retained the nullable input type. Property captures now infer the
non-nullable matched type. The same regression tests exposed two adjacent CLI
failures: empty property patterns skipped capture assignment, and nullable value
inputs could not infer their property receiver. Empty captures now receive the
matched value, nullable structs use their underlying receiver type, and CLI
member extraction unboxes and addresses value receivers correctly.

The shared binder correction applies to both targets. Portable property-pattern
lowering already assigns whole captures and uses value receiver addresses in its
supported cases; its existing capability restrictions are unchanged. Native
nullable-value execution is not claimed. These binder/emitter sources have not
yet been ported, so the fixes remain in the C# bootstrap pending direct translation.

Validation: 26 focused tests passed before editing; all six new regression cases
failed before the fix. Final focused/adjacent coverage passes 125 tests, including
CLI runtime behavior for reference and value captures, null rejection, semantic
capture types, and existing portable/shared pattern tests. NeoCLR regressions
exercise semantic binding with host references. Core and driver net11.0 builds
pass. No RavenDoc generation was run.

The draft contracts now pass semantic analysis far enough to reach emission.
The next reproduced failure is collection-spread emission in `GetTypeMembers`
(`Unexpected method kind` resolving a substituted constructor). Two false-positive
unused-result analyzer warnings on nested conditional expressions also remain;
a reduced executable returns the expected lengths 1, 3, and 0. Neither issue is
worked around in the direct translation.

Logs: /tmp/property-capture-baseline.log, /tmp/property-capture-before.log,
/tmp/property-capture-after2.log, /tmp/symbol-contract-port-fourth.log and
/tmp/contract-conditional.log. Draft: /tmp/raven-symbol-contract-port/Symbol.rvn.

### Collection-builder spreads with source element types (2026-11-03)

The contract draft's `GetTypeMembers` spread into `ImmutableArray<NamedTypeSymbol>`
reached a reflection fallback that could not inspect the still-emitting source
interface type. Span-based collection-builder spreads now bind their factory
invocation in the shared binder, with element conversion checks, before emission.
This uses the ordinary call and array-to-span machinery for source element types.

Runtime tests exposed a second defect: normal-form `ReadOnlySpan<T>` arguments to
`params` factories became bound errors and emitted default spans. Argument
conversion now checks the supplied argument's normal conversion before requiring
an expanded-params element type. The direct-call and collection-spread regressions
both preserve their elements at runtime. These binder sources remain C# bootstrap
code until their dependency-ordered Raven translation.

Baseline: 39 passed and one stale JSON test failed because it accessed a nullable
deserialization result without unwrapping. That test now explicitly pattern-binds
the object or throws. Both new source-element runtime cases reproduced the
original emission crash. Final collection, builder, params, and conditional-
collection coverage passes 86 tests. Validation includes modern .NET runtime
execution, incompatible element diagnostics, and neoCLR semantic binding with
host references only. Span metadata/runtime support on other targets remains
required; native execution is not claimed. Core and driver net11.0 builds and
whitespace formatting pass. No RavenDoc generation was run.

The full contract draft advances to a separate emission failure in a lambda
inside the default `GetTypeMembers(name, arity)` implementation (`Method body
should not exist`); the same failure was also observed in `TypeSymbol.IsUnion`
during the intermediate investigation.
The nested conditional-expression analyzer false positives remain outstanding.
The translation is still a draft, not yet an integrated replacement assembly.

Logs: /tmp/contract-spread-baseline.log, /tmp/contract-spread-before.log,
/tmp/contract-spread-after2.log, /tmp/symbol-contract-port-sixth.log.

### Lambdas in default interface implementations (2026-11-03)

CLI method generation used the enclosing source interface to classify lambda
methods, although their emitted owner is a generated closure class. Those methods
incorrectly received abstract flags, making emission fail. Method definition and
body eligibility now consult the emitted owner. The correction applies to the
shared CLI emitter; it does not establish native closure support. The emitter has
not yet been ported to Raven and remains part of the C# bootstrap.

Validation: 49 interface tests passed before editing; three new runtime cases
failed before the fix. All 64 focused interface/closure tests now pass, covering
non-capturing lambdas, captured parameters, and captured interface receivers in
default getters/methods. Core and driver net11.0 builds and whitespace formatting
pass. No RavenDoc generation was run.

The isolated draft of all 30 symbol interfaces and 10 related enums now compiles
as a .NET assembly. This is not yet a completed integrated port: dependencies,
assembly identity, and shared C# implementation tests remain to be validated.
Two false-positive unused-result warnings in the property-parameter default
implementation are the next stabilization work.

Logs: /tmp/interface-lambda-baseline.log, /tmp/interface-lambda-before.log,
/tmp/interface-lambda-after.log and /tmp/symbol-contract-port-seventh.log.

### Consumed conditional results in default implementations (2026-11-03)

The translated `PropertySymbol.Parameters` default returned the right values but
reported RAV9034/RAV9026 for nested conditional results. The shared returned-value
analysis now follows branch values into expression-bodied members and enclosing
returned expressions. Immutable collection result analysis reuses that analysis
instead of keeping a separate incomplete implementation. Async result-type
handling remains explicit; an adjacent async-lambda regression prevented an
intermediate change from suppressing a real unawaited-task warning.

Validation: 32 original result-analyzer tests passed before editing; both new
conditional regression tests failed before the fix. Final result-analyzer and
unawaited-task coverage passes 57 tests. The isolated 30-interface/10-enum draft
compiles without warnings. Earlier runtime reduction returned lengths 1, 3, and
0, confirming this was analyzer policy rather than runtime semantics. Core and
driver builds and whitespace formatting pass. No RavenDoc generation was run.
The analyzers are not yet translated, so these changes currently belong to the
C# bootstrap; shared semantic policy applies regardless of target.

Next: integrate the symbol contracts with their visitors, attribute data,
comparers and display dependencies, and add shared C# tests against both source
implementations. Isolated compilation does not prove that bootstrap/source
assembly identity or the full dependency boundary is correct.

Logs: /tmp/contract-analyzer-baseline.log, /tmp/contract-analyzer-before.log,
/tmp/contract-analyzer-after2.log and /tmp/symbol-contract-port-eighth.log.

### Symbol enum dependencies and constant initializer stabilization (2026-11-03)

A runtime load/public-signature audit of the isolated symbol-contract assembly
succeeded but found 15 bootstrap type dependencies. Integrating the interfaces
still requires visitors, attribute data, comparer and display dependencies;
compilation alone is not accepted as proof of a complete port.

The independent symbol/macro classification layer is being integrated first:
10 enums from Symbol.cs, SpecialType, and five macro classification enums. All
16 compile in isolation and match the C# names, numeric values, underlying types,
and Flags attributes. A permanent C# metadata parity test checks ownership by
the Raven assembly. Full component build and integrated parity are still pending;
these translations are not yet committed as a validated slice.

MacroInvocationTargets.AllSingleNode exposed an existing enum-initializer gap.
Initializers lacked the ordinary type-member lookup scope for prior constants,
and numeric constant evaluation did not use enum integral storage. Both paths
are corrected. Adjacent regression coverage also found missing complement
operator binding; `~EnumValue` now preserves its enum type, and constant folding
uses the underlying width/signedness. The binder/evaluator remain unported C#
bootstrap components and must retain these fixes when translated.

Validation: the original enum baseline passed 31 tests; five new cases failed
before the fix. Focused enum, overflow, checked-expression and constant narrowing
coverage passes 136 tests, including emitted constants and runtime complements
for byte, int, long and ulong enums. NeoCLR coverage is semantic with host
references only; native execution is not claimed. Touched files were whitespace
formatted. No RavenDoc generation was run.

The initial full Raven build was deliberately terminated after the isolated
compile proved its MacroInvocationTargets input invalid. The replacement build
uses frozen compiler /tmp/symbol-enum-port-seed-v2 and log
/tmp/symbol-enum-port-build2.log; do not restart it merely because it is slow.
Logs: /tmp/enum-flags-baseline.log, /tmp/enum-flags-before.log,
/tmp/enum-flags-after4.log, /tmp/enum-flags-final.log,
/tmp/symbol-enum-component-build2.log and /tmp/symbol-enum-component-parity.log.

### Typed constant value semantics (2026-11-03)

The next symbol dependency draft includes TypedConstant, AttributeData and
MacroParameterBinding. The isolated assembly compiles, but its remaining
bootstrap dependencies still prevent treating it as an integrated symbol port.

TypedConstant is now a readonly record struct in C#, with the equivalent Raven
primary-constructor record prepared in the dependency draft. Typed equality,
operators, init-only properties and deconstruction make its existing value role
explicit. Equality retains boxed-value and ImmutableArray storage semantics;
this does not introduce recursive array equality. Both implementations preserve
the old ToString output explicitly. WithType no longer unboxes and reboxes array
payloads. AttributeData and MacroParameterBinding have not changed equality
semantics; their eventual port still requires a deliberate identity/value review.

The permanent C# TypedConstantValueTests are reused against the isolated Raven
assembly: all eight pass in both implementations. The focused C# attribute and
constant set passes 40 tests after a 32-test baseline. Initial shared tests
caught the getter-only C# versus init-only Raven property mismatch; both record
APIs now expose init-only data consistently. No new language syntax or target
policy was introduced, and no native neoCLR execution is claimed. No RavenDoc
was run. The enum component build remains independent and in progress.

Logs: /tmp/typed-constant-baseline.log, /tmp/typed-constant-after2.log,
/tmp/typed-constant-raven-draft-tests2.log. Draft sources remain under
/tmp/raven-symbol-contract-port/dependencies; integrate them with the symbol
contract dependency closure, then link the permanent tests into the ordinary
Raven parity project. Temporary isolated validation is not that integration.

### Visitor preflight and documentation regression (2026-11-03)

The isolated symbol visitor prototype now owns both visitor types and all 29
visit methods per type. Eleven C# tests pass against the isolated Raven assembly:
the eight constant tests plus forwarding, overrides and entry-point dispatch
through the local symbol contract. Generator integration is still pending.

The full pre-generator baseline stopped in its fifth batch: 339 tests passed in
four batches, then 116 passed and one imported-union documentation assertion
failed. That metadata test unexpectedly included RavenDoc site generation;
this was an end-to-end documentation test inside the ordinary baseline.
The investigation intentionally used that specific end-to-end scenario. Imported
union constructor xrefs share an overload-group key; projected case constructors
and ordinary default constructors previously chose different destinations for
that key. Links now consistently use the visible ordinary constructor group,
or the union page when there is no such group. Five focused union documentation
cases pass, followed by a three-case rerun with the ordinary constructor declared
before projected constructors. No compiler language or runtime policy changed.

Logs: /tmp/symbol-visitors-baseline.log, /tmp/symbol-visitors-draft-tests2.log,
/tmp/union-xref-after2.log, /tmp/union-xref-final.log. The baseline needs resuming;
RavenDoc end-to-end cases should be explicitly classified and excluded from
routine porting validation. The independent enum build remains running.

### Generic interface method dispatch stabilization (2026-11-03)

Compiling a concrete implementation alongside the generated Raven symbol visitors
exposed a CLI implementation-matching defect: emission succeeded, but loading the
class failed because its generic Accept method was not mapped to the interface.
The contract and implementation type parameters have different owner identities.
TypeGenerator now checks method arity and static/instance shape, then substitutes
the contract method parameters by ordinal before comparing its signature. Shared
symbol equality remains unchanged. This also handles renamed method parameters,
constructed parameter types and generic/non-generic overloads.

The existing focused interface baseline passed 10 tests; four new direct/inherited
runtime cases failed before the fix. The final five new cases and adjacent
interface tests pass: 18 interface tests, plus a 22-test follow-up containing the
five cases, seven static-interface tests and ten collection-comprehension tests.
The visitor generator's three parser/runtime tests now pass as well. The required
codex-build.sh completed successfully. Validation is .NET runtime/metadata;
native neoCLR mapping ownership was reviewed, but native execution is not claimed.
The fix belongs to the unported CLI emitter and must be retained when translated.

Logs: /tmp/generic-visitor-interface-baseline.log,
/tmp/generic-visitor-interface-before.log, /tmp/generic-visitor-interface-after.log,
/tmp/generic-visitor-interface-final.log, /tmp/symbol-visitors-output-tests3.log.

### Raven symbol visitor generator output (2026-11-03)

BoundNodeGenerator now has an explicit --raven-symbol-visitors output-directory
mode. It uses the same symbol-interface discovery and visit-name mapping as C#,
while leaving the default C# output mode intact. The mode writes only its two
Raven visitor files and does not alter the C# files or incremental stamp. It does
not yet generate concrete Raven symbol partials or translate the generator itself.

The generator baseline passed 69 tests; all 72 tests pass after adding deterministic
Raven output/parser tests and a compiled runtime fixture. The CLI produced all 29
methods per visitor from the real repository contracts. A hash comparison verified
that the existing C# outputs and stamps were unchanged by the Raven mode. The
required codex-build.sh passed. The generated files also compile with the isolated
symbol dependency draft; production symbol integration remains unfinished.

Logs: /tmp/symbol-visitor-generator-baseline.log,
/tmp/symbol-visitor-generator-after.log, /tmp/symbol-visitors-cli.log,
/tmp/symbol-visitors-generated-draft.log, /tmp/symbol-visitors-codex-build.log.
The broad compiler baseline is continuing from batch 9 after replacing the stale
collection-builder bound-node assertion with public semantic API coverage.

### Integrated symbol classification enums (2026-11-03)

Sixteen enums are now owned by Raven.CodeAnalysis.Raven: SymbolKind,
Accessibility, MethodKind, IteratorMethodKind, RefKind, ScopedKind, TypeKind,
TypeParameterConstraintKind, VarianceKind, TypeParameterOwnerKind, SpecialType,
MacroKind, MacroApplicationKind, MacroInvocationTargets, MacroTarget and
MacroParameterRole. The C# bootstrap definitions remain alongside them unchanged.
The translation preserves public visibility, underlying types, member names,
numeric values and Flags attributes. Uncommented adjacent enum members use the
compact Raven formatting convention.

The full Raven component build completed successfully in 37m23s with 2,027
warnings and no errors. Sixteen permanent C# metadata tests verify the translated
types belong to the Raven assembly and match the bootstrap metadata. Complete
parity validation passed 926 C# tests and 949 Raven tests, using the resulting
component without rebuilding dependencies. This validates the integrated enum
slice, not a completed symbol implementation or native neoCLR execution.

Logs: /tmp/symbol-enum-port-build2.log, /tmp/symbol-enum-integrated-tests.log,
/tmp/symbol-enum-full-parity-CSharp.log, /tmp/symbol-enum-full-parity-Raven.log.

The next dependency draft now includes ImportedAssemblySymbol,
ResolvedAssemblyArtifact and twelve metadata-provider capability interfaces.
They compile with the local symbol interfaces, visitors and attribute/macro data.
Twelve isolated C# tests pass, including contract signature parity, out-parameter
and NotNullWhen metadata, and ownership checks ensuring provider signatures use
local symbol types. These files remain a draft outside the production component;
comparer/display dependencies and concrete symbol implementations still need
porting before integrating the complete symbol contract set.

### Integrated symbol data and metadata contracts (2026-11-03)

The next production source slice adds TypedConstant/TypedConstantKind,
AttributeData, MacroParameterBinding/MacroParameterSource,
ResolvedAssemblyArtifact, ImportedAssemblySymbol, twelve metadata-provider
capability interfaces and ParameterConversionKind. Each metadata contract keeps
its own file. The full Raven component build completed in 37m47s with 2,027
warnings and no errors.

Unported symbol interfaces deliberately remain bootstrap dependencies in these
signatures, as with the existing Location.MetadataModule port. The data types,
artifact value and capability interfaces themselves are Raven-owned; tests state
both sides of this ownership boundary explicitly. SyntaxReference and typed
constant arrays used by AttributeData must come from the Raven implementation.
The isolated full symbol draft separately verifies these same capability
signatures can use local symbol interfaces when that dependency set is integrated.

MacroParameterBinding is a value mapping, now represented as a sealed record class
in both source versions, retaining reference storage, internal construction and
its original string output. AttributeData keeps sealed reference identity for
bound attribute occurrences. Shared C# tests cover these decisions, argument
storage, immutable copies and artifact identity. The original helper baseline
passed 12 tests and the adjacent macro baseline passed 7; the updated helper and
macro set passes 19. Complete integrated parity passes 939 C# and 964 Raven
tests, including ownership checks. The ownership test accounts for reflection
returning the complete inherited interface closure. No native neoCLR execution
is claimed.

Frozen host: /tmp/symbol-data-port-seed/rvnc.dll. Full build log:
/tmp/symbol-data-port-build.log. Other logs: /tmp/symbol-data-isolated-build.log,
/tmp/symbol-data-csharp-after.log, /tmp/symbol-data-adjacent-tests.log.

### Indexed lookup stabilization and next metadata slice (2026-11-03)

The broader baseline exposed partial generic override binding that depended on
syntax-tree/query order. Indexed type lookup had recursively completed unrelated
member signatures while a base method still held its temporary signature.
Type-only lookup now declares the type without that completion; qualified
expression lookup explicitly completes source signatures for constructor/member
selection. Fourteen override-order cases and the source-constructor ownership
regressions pass. The combined focused metadata/lookup validation passed 73 tests.
The resumed baseline completed its remaining 20 batches (1,671 passing cases).
A fresh full core baseline is now running against the final fixes. These fixes belong
to shared, not-yet-ported binding; no native execution is claimed.

The next isolated metadata draft contains PEReflectionTypeIdentity and the
PETypeIdentity/PETypeParameterIdentity records. Comparing distinct generic
reflection definitions previously recursed through the same definitions; the
C# fix now compares nominal definitions before constructed arguments. The direct
Raven draft carries the fix, and 14 shared C# tests pass against both helper
implementations (the isolated C# run also includes one temporary bounded-recursion
repro). Tests cover separate load contexts, record equality/hash/copies and
deconstruction. Explicit Raven ToString methods preserve C# record string output;
Raven's synthesized output quotes strings. Null-guarded accesses use explicit
suppression under Raven's documented static-nullability rules.

The draft remains outside the production component until the preceding symbol
data slice finishes integration. Sources: /tmp/raven-reflection-identity-port.
Logs: /tmp/source-constructor-reflection-tests.log,
/tmp/pe-identity-csharp-tests2.log, /tmp/pe-identity-raven-tests2.log.

A further reflection-identity regression distinguished CLR vectors from rank-one
multidimensional arrays. The new test failed before the correction; both the C#
helper and the isolated Raven translation now retain IsSZArray as well as rank.
The main compiler metadata selection passed 53 tests, and the isolated Raven
metadata slice passed 14 shared tests. Commit: 2a863ff1b. Logs:
/tmp/pe-array-identity-before.log, /tmp/pe-array-identity-adjacent.log,
/tmp/pe-array-identity-raven-tests.log.

Validation while the symbol-data component build runs: C# component parity passed
939 tests; generator parity passed 72 C# and 78 Raven tests; Raven.Core passed 87,
Raven.Editor passed 4 and AsyncEntryDiffRunner passed 1. Dependency builds were
reused where available; the editor dependency needed a targeted build. The Raven
component build has now completed and all 964 Raven parity tests pass.


Author direction: Raven records will adopt C# record semantics, including stored
body state and additional constructors. The MetadataImportOptions draft exposed
the previous explicit restrictions (RAV0345/RAV0346); the language extension is a
separate language feature slice. Its pre-change record baseline passed 66 tests.
The implementation and remaining compatibility work are recorded below.


Record compatibility extension checkpoint (2026-11-03): stored body state and
constructors now compile; equality/hash/copy use fields rather than getters.
Generated display and empty deconstruction behavior match nine equivalent C#
programs. The focused record suite passes 65 tests; another 69 adjacent tests pass. The language reference and
website source now document these rules without running RavenDoc. Remaining C#
compatibility work is explicit in docs/compiler/record-inheritance-equality.md,
including typed equality customization, copy metadata/diagnostics and native
backend parity. MetadataImportOptions integration remains a later port slice.


Typed record equality follow-up: object equality and operators now call typed
Equals; generated reference records have EqualityContract and derived sealed
base-typed overrides. Two failing custom-equality regressions now pass. The
67-test record/portable cohort and 18-test differential/stored-state cohort pass.
Union payload coverage confirms custom record equality propagates. User direction:
transfer foundational fixes to affected unions and other features, and audit
IsReadOnlyAttribute metadata. The latter exposed pending record-struct source
classification and imported-method marker issues; address in a separate slice.

Metadata parity directive: relevant metadata emitted by C# (including optional
IsReadOnlyAttribute markers) is part of Raven's .NET compatibility, not merely
an optimization detail. Validate emitted and imported type/member metadata for
records, union carriers and case types alongside runtime behavior. Transfer fixes
to other affected features and target implementations where the same contract
applies.

Final combined validation: 329 record/union semantic, runtime, interoperability,
completion and portable-plan tests pass. A malformed nested union fixture was
corrected (missing closing parenthesis); the newly exposed generic annotation
conversion bug was reproduced with the prior frozen compiler and fixed separately
in 8c67db2cd. Its 14 focused nullable substitution/runtime tests also pass.

C# metadata probe (/tmp/csharp-readonly-oracle.log) confirms type-level
IsReadOnlyAttribute on readonly record structs and readonly ordinary structs;
mutable record structs mark generated getters, ToString, PrintMembers,
GetHashCode, Equals and Deconstruct individually. CompilerGeneratedAttribute also
appears on synthesized members. Match relevant metadata in the next slice, with
separate consideration for union carriers/cases and imported readonly methods.


Readonly metadata slice: a temporary codex/raven-readonly-metadata worktree isolates
implementation from the running port baseline. C# differential probes found missing
record struct type/member markers, missing generated method markers, and incorrect
readonly method import based on return modifiers. Four of five initial parity cases
failed. The implementation adds readonly record struct support, readonly/generated
member metadata, correct import, immutable union storage metadata and diagnostics
for ignored union case binding prefixes. Ten focused tests pass, including C# differential metadata and mutable getter
behavior. All 301 adjacent record/union/struct tests pass. The validated slice is
integrated into codex/raven-compiler-port as 80b21ece7. RavenDoc was not run.

The earlier full port baseline stopped with six nullable generic-inference failures
in GenericMethodTests after the shared conversion correction. A Roslyn probe
confirms Coalesce<T>(T? value, T fallback) called with int? and int infers T=int?,
not int. Raven currently unwraps the nullable argument and then rejects the call.
Fix inference and update the old int expectations against C# evidence next;
do not restore the spurious nullable-to-nonnullable conversion. This failure is
independent of readonly metadata and is not a clean full-baseline result.


Nullable inference follow-up: preserve an actual nullable value argument when
inferring an unconstrained annotated `T?`. The overload binder and cold available
semantic path now agree: the latter declines a partially inferred candidate when
known argument conversions cannot establish applicability. Source and imported
method tests cover query-first and diagnostics-first ordering. The 201-test cohort
covering generic invocation, nullable substitution/runtime behavior, contravariant
inference and incremental compilation reuse passes. All 439 overload-resolution
feature-suite tests also pass. This fixes the six failures
reported above; a complete new baseline is still pending. The inference and
semantic-model owners have not yet been ported, so the fix is in the shared C#
bootstrap compiler, with no divergent Raven implementation to update. Native
neoCLR execution was not tested.


Record copy metadata follow-up: the MetadataImportOptions draft now passes nine
C# tests against the Raven implementation, including copy-constructor metadata.
The bootstrap compiler synthesizes private copy constructors for closed records
and protected constructors for inheritable records. It determines the required
member contract from completed own/base members and emits the marker for generated
constructors without requiring authored syntax. Five Roslyn differential cases,
two access-diagnostic cases and a C# derived-record runtime interoperability case
pass; all 199 adjacent record/with/required-member/readonly/portable-plan tests pass.
The old direct-copy fixture now uses the public `with` operation. A separate test
cleanup retains zero-binding assertions while allowing cached semantic answers;
its prior cache-hit failure was reproduced on d592b0355 before this fix.

Validation used modern .NET. These are shared source-symbol contracts; native
neoCLR execution, .NET Framework and NanoFramework were not tested. The C# owners
have not yet been ported to Raven. MetadataImportOptions remains a validated draft
until its shared tests and source are integrated after the PE helper slice.


Workspace consolidation (author direction): keep porting and port-discovered
compiler stabilization in the single Raven-compiler-port worktree on
codex/raven-compiler-port. The temporary record-copy workspace has been removed;
3a1db06ce and 34bbd0a07 are integrated, and pending metadata-import options and
runtime-contract translations are consolidated beside the PE/readonly slice.
Continue committing separately validated slices within this worktree. Long-running
validation started before consolidation retains its original source/binary scope;
it is not validation of newly added port files.


Prepared compiler-option dependencies: MetadataImportOptions has twelve shared
value/metadata cases passing against both isolated implementations; its reorganized
compiler integration cohort passes 27 tests. Seven runtime-contract record types
(six files) retain their original defaults and have nine shared cases passing in
both implementations. AsyncInvestigationOptions is an immutable reference data
object, now a sealed record in C# and a record class in Raven. Its factories and
visibility are retained; the initial equality test failed against the old C# class.
The returned-value mode parser is translated directly. Their twenty shared cases
pass in each implementation, with ownership checks prepared for full-port parity.
Full consolidated-port validation is still required before committing these slices.

The parser translation preserves the documented nullability boundary: conditional
.NET flow attributes do not refine Raven storage locations. After the null/blank
guard, `value!` supplies the known non-null reference without adding a runtime check.
See docs/lang/nullability.md. Reconsidering conditional-flow interoperability with
C# is a separate language decision, not an unreported compiler workaround.

The previous PE/readonly full build completed with RAV0330 on AttributeLists in two
freestanding macro syntax classes, despite the overrides being present in generated
parts. This is under reduction. The core baseline stopped at the old cache-hit
assertion already corrected by 3a1db06ce; the new 44-test focused run, including
that cache query, option values and existing partial override tests, passes.


The consolidated follow-up changes the early abstract override-candidate guard to
inspect all partial declarations through their own semantic models. Forty-one
focused override/partial tests pass, including generated/handwritten file-order
coverage and a negative missing-property case. The simple reduced fixture also
passed before the change, so it does not independently reproduce the full-port
failure. The full consolidated build is the required confirmation before calling
that integration failure fixed. It uses a frozen compiler host and a recorded
Raven-source hash manifest; shared C# parity and a fresh baseline run alongside it.


The consolidated build completed in 22m40s without the previous abstract-property
errors, but failed on enum defaults in ExpressionSyntax.Missing and the operator
HashSet initializer. A small two-file bootstrap-reference regression reproduced
both errors in either file order. Indexed source enum symbols were available before
their constants, and exact member completion only handled nominal type declarations.
Completing the owning enum model fixes both focused cases; full-port retry and
adjacent validation are required before accepting the consolidated artifact.


The cold enum completion correction is committed as bb5a6b86b: 77 adjacent lookup,
enum and optional-parameter tests plus nine enum runtime cases pass. A frozen host
with that correction is compiling the consolidated port. The original baseline
reached Raven parity and launched a duplicate port build with the older host; that
specific compiler was stopped to prevent concurrent writes to the port artifact.
Its completed results are retained, and the remaining independent baseline projects
pass: C# generator parity 72, Raven generator parity 78, Raven.Core 87 and editor 4.
These validate modern .NET execution (net11.0 for parity, net10.0 for Core/editor),
not native neoCLR. Full port compilation and Raven compiler parity remain pending.


Stack inspection of the still-running full build exposed another local ownership
bug: RefTypeSymbol and NullableTypeSymbol registered type-use wrappers as namespace
declarations. Four source/metadata namespace regressions failed before disabling
that registration, and all 184 focused/adjacent tests pass afterward. The fix is
committed separately as 96966fc15. Both targets use these shared implementations;
no native execution is claimed. Carry the same non-declaration ownership into
both Raven wrappers when their symbol dependency boundary is ported. The active
full build retains its earlier frozen host and does not validate this later fix.


### Consolidated metadata and option slices accepted (2026-11-05)

The frozen-host build completed successfully in 33m57s with zero errors, followed
by all 1,032 Raven compiler-parity tests passing. The captured Raven source manifest
still matches the committed sources. This supersedes the pending full-port gates
above, including readonly record storage/attributes, PE helper ownership, metadata
import option constructors/copies, runtime-contract records and option helpers.
The shared C# parity baseline passed 1,005 tests; Raven adds ownership and generated
API checks. The warning count remains 2,070; acceptance does not mean warning-free.

Validated slices were committed separately:

- f900da8d3: partial-declaration abstract override candidates.
- 5e563d5a6: PE reflection identities and readonly record metadata in the port.
- 13e086367: metadata import options and shared value/metadata tests.
- 78462541f: seven runtime-contract record types, retaining target-owned policies.
- 8c39bb0fe: async investigation settings and returned-value mode helpers.

The build used the enum-completion fix bb5a6b86b. The later type-wrapper namespace
fix 96966fc15 has separate 184-test validation; it was not retroactively included
in the frozen compiler. The independent generator/Core/editor baseline remainder
also passed as recorded above. All validation is modern .NET; .NET stays the default
and this does not establish native neoCLR execution or complete compiler porting.

Next, continue the semantic symbol boundary in dependency order. Symbol interfaces
require their visitors and equality comparer; the comparer also depends on concrete
nullable, structural tuple/function, unit and constructed named-type semantics.
Do not substitute bootstrap adapters for those behaviors or declare the symbol API
fully ported before ownership and shared behavior tests cover that boundary.


### Symbol identity contract prerequisite (2026-11-05)

Committed d702d4f4e separates SymbolEqualityComparer from concrete nullable,
structural tuple/function and Unit implementations through four internal identity
provider contracts. Constructed generic equality reuses the existing substitution
contract. Identity facts, equality/hash algorithms and target-selected runtime
representations are unchanged. The four independent-provider cases failed before
the comparer adopted those contracts. Validation passes 51 focused tests, 62
adjacent structural/Unit cases, and 1,010 shared C# parity tests.

Direct Raven declarations for those four providers and the existing constructed
substitution contract are prepared. All five shared metadata-shape cases pass
against their isolated Raven assembly. A frozen-host full-port build and queued
Raven parity run now validate their integration; this host also includes the
previous type-wrapper namespace fix. The symbol interfaces, visitors and comparer
itself remain to be translated. These internal identity contracts are not a claim
that the symbol implementation boundary has already been ported.

### Symbol comparer translation stabilization (2026-11-05)

The isolated direct comparer/interface/visitor translation exposed two compiler
defects, fixed and committed independently before integrating that larger boundary:

- `4b459de20`: unrelated interfaces now admit explicit reference conversions and
  typed property patterns. All five regression cases failed before the correction;
  78 focused/adjacent tests and the 363-test pattern suite pass afterward. Both
  target configurations receive semantic checks; only modern .NET executes.
- `7c00503cd`: local functions inside interface default bodies retain their CLI
  method bodies instead of becoming abstract interface contracts. Four metadata/
  runtime regressions failed before the correction; 11 focused interface tests and
  14 adjacent local-function tests pass. A C# consumer that previously reported an
  unimplemented local helper now builds. The correction belongs to shared CLI
  emission, without claiming native neoCLR execution.

The isolated comparer now compiles and passes three existing C# behavior cases
(metadata-name distinctions, type-kind distinctions and cyclic containing symbols)
against its own translated symbol contracts. That small probe is not full comparer
coverage or integration acceptance. Compilation and method emission are not yet
ported; carry these corrections when their Raven counterparts are translated.

Commit `9a652f5f7` fixes a further reduced repro: escaped `@field` and backtick
`field` locals were wrongly bound as the backing-field keyword. Binding, storage
classification and semantic projection now inspect the spelling. Ten new cases
failed before the fix; 61 focused/adjacent cases pass afterward, including cold
queries, diagnostics-first queries and .NET accessor execution. NeoCLR receives
semantic-only host-reference coverage. The binder is not yet translated. Existing
escaped-identifier grammar remains applicable; no new token or syntax was added.

### Identity-contract port accepted (2026-11-05)

The integrated Raven build completed successfully in 34 minutes 11 seconds with
2,070 warnings and no errors. All 1,037 Raven parity tests pass against the captured
assembly, including the five internal identity-provider metadata cases. The source
manifest still matches the validated inputs. The C# parity baseline passed 1,010
cases. This accepts the five Raven identity contracts; it does not claim the public
symbol interfaces or comparer are integrated yet. The frozen build host includes
`d702d4f4e` and the earlier wrapper fix, but not the three subsequent stabilization
commits, which retain their separate evidence above.

### Public symbol boundary integration accepted (2026-11-05)

Thirty symbol interfaces, handwritten/generated visitors and the full equality
comparer are now translated in the port worktree. Symbol-bearing data signatures
must resolve to the port's own interfaces. The equality algorithms remain direct
translations; local input bindings accommodate immutable Raven parameters, and
escaped identifiers preserve keyword-named C# locals. The comparer keeps custom
reference identity for recursion keys.

The Raven project regenerates symbol visitors into its intermediate directory
using the existing BoundNodeGenerator Raven-output mode. The required generator/
build script passes. Shared C# contract tests exercise equality, nullability modes,
structural function identity, cyclic containment and visitor dispatch; interface
shape and recursive signature ownership checks accompany the Raven integration.
The final full build succeeded using the frozen compiler host and bootstrap
metadata reference. All 1,078 Raven parity cases and 1,020 C# parity cases pass,
including the shared comparer/visitor behavior tests, all 30 interface shapes and
recursive ownership of Raven signature types. The compiler's project evaluation
requires generated visitor files in the ordinary Compile item list as well as the
build target; this now follows the existing generated syntax-tree arrangement.
Concrete symbol implementations, Compilation and binding/emission services remain
future porting work.

The accepted build took 36 minutes 48 seconds with 2,073 existing warnings and no
errors. Its source manifest matches the committed Raven inputs without changes;
the tested assembly SHA-256 is
`e9101607d2743de8196e61f598548d3e72eb63501434993a0c1c15ff88976029`.
This validates .NET-hosted component parity, not self-hosting or native neoCLR
execution. The retry history and separately prepared next slices follow.

### Semantic result-value preparation and integration retry (2026-11-05)

The first public-symbol integration build terminated with exit code 1 after
18 minutes 22 seconds, without a compiler diagnostic or MSBuild failure summary.
It did not run parity tests. A diagnostic retry uses a single MSBuild node,
disabled build servers, a binary log and an explicitly frozen bootstrap metadata
reference as well as the frozen compiler host. The reason for the first failure
is not yet established; this is not acceptance of the symbol boundary.

Preparing the next semantic result-value slice found that `Conversion.None`
reported an explicit conversion. Commit `b011c4f07` corrects that flag and makes
Conversion readonly with IEquatable, retaining its custom symbol-aware value
semantics. Two new cases failed before the fix; 89 focused/adjacent C# tests pass.
Roslyn's classification of an impossible int-to-string conversion independently
confirms Exists/IsImplicit/IsExplicit are all false. Do not infer this from Roslyn's
default struct value, whose representation differs from Raven's None contract.

Commit `24ece74b5` preserves optional-symbol hashing explicitly in both prepared
implementations: zero for null, otherwise the semantic symbol hash. This local
cleanup avoids a contravariant nullable-comparer mismatch while preserving Raven's
existing stricter nullable variance direction. The 89 C# cases still pass.
Conversion's Raven source is only an isolated draft, not yet integrated. Its
parameterless constructor currently produces existing initialization warnings.

The draft also exposes an independent binding defect: a pattern variable in an
if-expression branch can be read as a member receiver but becomes unavailable in
a nested call argument, for example `HashCode.Add(if value is string text {
Length(text) } else { 0 })`. A standalone repro confirms RAV0103 without compiler
symbol dependencies. This scope defect must be fixed, not hidden by changing the
translation's algorithm. The conversion draft has not passed compilation/tests.


Conditional pattern stabilization follow-up: re-register cached condition pattern
locals for successful-branch binding, restoring the prior scope before else. Cold
ordinary-if identifier queries now use the same declaration-owned binding path as
if-let queries. The new regression cohort initially failed 8 of 16 cases; after
the scope correction, two cold-query identity cases still failed. Both corrections
now pass all 155 focused/adjacent cases, including six modern .NET runtime cases
and .NET/neoCLR semantic query-order cases. Native neoCLR execution is not claimed.
The full symbol-port retry remains live with unchanged input hashes and frozen
compiler/reference assemblies; this later compiler fix is not in that host.

The isolated Raven Conversion draft now compiles (13 existing definite-initialization
warnings) and passes the five unchanged C# ConversionValueTests. The probe retains
an aliased bootstrap reference for its symbol signatures, so this establishes value
behavior, not ownership of all ported API dependencies. Production integration and
full parity acceptance remain outstanding.

Accepted compiler fix: `3fa9ccec5` (conditional pattern scope and symbol identity).
All 365 broader syntax/semantic pattern tests also pass. Touched C# files were
whitespace-formatted; no parser, grammar, generator, or target-specific encoding
changes were required. The binder and SemanticModel have not yet been translated,
so this shared compiler fix lives in the retained C# bootstrap implementation.


Semantic-result preparation: `954072245` makes C# SymbolInfo a readonly record
struct, preserving constructors, default-vs-empty candidate arrays, ImmutableArray
storage equality and custom display. The new typed-equality regression failed
before; all 25 value/reason/pattern-symbol tests pass after, including operators.
The C# core builds cleanly and touched files are whitespace-formatted.

Direct Raven SymbolInfo and CandidateReason drafts remain outside production
inputs while the full symbol-port build runs. Two reduced compiler gaps prevent
acceptance: a record struct's `init(value: int) : self()` cannot resolve its implicit
zero-argument constructor (RAV1501), and an unqualified call to its own ToString
reports ambiguity with inherited ValueType.ToString (RAV0121). Both reproduce in
standalone tiny sources without compiler symbols. The SymbolInfo conditional
ImmutableArray construction also reports incompatible branch types; that case
still needs reduction before classifying it as a compiler defect. Do not remove
constructor delegation or replace normal override lookup to hide these failures.
No Raven SymbolInfo parity pass or production integration is claimed yet.


Accepted override lookup fix: `c41071c01`. Unqualified lookup now follows virtual
slot signatures across imported override chains, which lack source override links.
The minimal record-struct display probe compiles. Four new cases failed before;
all 34 focused/adjacent cases pass after, including ordinary/record struct .NET
execution, neoCLR semantic queries, distinct ToString(int) overload retention,
generic/covariant override coverage, class inheritance and record inheritance.
No native neoCLR execution is claimed. The shared binder is still C# bootstrap
code; the Raven SymbolInfo draft will consume this correction when integrated.
The implicit source-struct self() constructor and conditional immutable-array
inference issues remain outstanding; the full symbol-port build is still running.


Accepted implicit struct constructor fix: `4bed4523e`. Four regression cases failed
before; 56 focused/adjacent cases pass after. Struct and record-struct runtime tests
verify zeroed storage, explicit-constructor field initialization and absence of a
physical implicit CLI constructor. A C# oracle independently gives default field
value 0 versus 7 through the explicit delegating constructor. neoCLR semantic cases
and ordinary-struct portable-plan admission pass; configured neoCLR adapter build
passes. The existing modern .NET IEquatable allows-ref-struct constraint admission
limit remains explicitly covered by PositionalRecordPlanTests. Native execution
of the new cases remains unverified. The Raven SymbolInfo draft now has only the
conditional ImmutableArray branch-type failure, plus one initialization warning.

The full symbol-port retry completed in 35m08s, with 2073 warnings and zero errors;
all frozen source hashes matched. Its queued parity compilation failed because the
emitted SymbolVisitor types lacked VisitType. Evaluation evidence showed no generated
visitor sources in Compile items: inclusion existed only inside the build target.
The project now also includes the generated visitor glob during normal evaluation,
matching the established syntax-tree arrangement. Evaluation now lists both visitor
files. A new frozen-host/full-reference build is running with this correction; its
outputs and parity evidence must be accepted before committing the symbol slice.


The remaining SymbolInfo conditional-array failure is now classified as a deliberate
nullability difference, not a compiler inference bug: Raven keeps the original T?
static type after a null check (docs/lang/spec/type-system.md). Both constructor
implementations now explicitly pattern-bind the non-null Symbol before passing it
to ImmutableArray.Create. The C# implementation passes all 25 relevant tests. The
Raven SymbolInfo/CandidateReason drafts compile with one existing initialization
warning and pass all four unchanged SymbolInfoValueTests using aliased assembly
references. This isolated probe still consumes bootstrap Symbol contracts; full
port API ownership and production integration are outstanding.


Semantic-result preparation: `e4353937a` makes TypeInfo a record class, retaining
reference-type representation, its internal constructor and get-only fields while
adding value equality and record display. No derived TypeInfo classes were found
in the repository. The new typed equality case failed before (14 adjacent/control
cases passed); all 21 result/conversion/extension/cold-query cases pass after.
The direct Raven draft compiles without warnings and passes all three unchanged
TypeInfoValueTests against its emitted type. The isolated probe uses bootstrap
Conversion/TypeSymbol signatures; production integration and ownership checks are
still required. Conversion, SymbolInfo, CandidateReason and TypeInfo drafts are
ready for the next dependency slice after the running public-symbol acceptance.


Combined semantic-result dependency validation: all four drafts were compiled
in one Raven.SemanticResults assembly through the compiler API, referencing the
previous full port artifact's owned symbol contracts without the driver's automatic
C# compiler reference. The four drafts emit successfully and pass 14 C# tests:
five Conversion cases, four SymbolInfo cases, three TypeInfo cases, symbol-signature
ownership and CandidateReason name/value parity. Conversion.MethodSymbol and both
TypeInfo type properties now reference the ported symbol assembly; SymbolInfo's
symbol and candidate-array signatures do likewise. This strengthens the earlier
isolated probes, which still used bootstrap signatures. It is not acceptance of
the current full symbol build or production integration of the four drafts.

The next independent compiler-service slice after these result types is
DiagnosticBag and its generated reporting helpers. DiagnosticBag is a mutable
service, so reference identity is appropriate; its reporting scopes and concurrent
deduplication already have C# tests that can be shared. Generator support must retain
C# output while adding Raven reporting methods. Inspect scope disposal behavior
and preserve the current reporting contract during direct translation.


DiagnosticBag preparation: `f7375948f` makes non-reporting scope disposal atomic
and idempotent. The original concurrency baseline passed; both new repeated/concurrent
disposal cases failed before, while nested-scope and reporting controls passed.
All 46 focused/adjacent diagnostic tests pass after. The C# change atomically
releases the scope's bag reference before resuming reporting. The direct Raven
draft carries the same fix, keeps DiagnosticBag open and preserves explicit private
storage. Static lambdas use Raven's supported `static func` spelling.

At this preparation stage, two independent reduced defects blocked the draft
(both are resolved by the stabilization commits recorded below).
`Box<byte>(0)` returns Box<int> despite explicit type arguments, and an ordinary
byte parameter rejects the fitting literal 0, as does ConcurrentDictionary's
TryAdd value argument. The latter contradicts the documented implicit constant
conversion rule in docs/lang/spec/expressions-and-inference.md. Fix the compiler
rather than adding casts or byte suffixes to conceal these gaps. Generated Raven
reporting helpers have not yet been implemented; C# generator output is unchanged.

Explicit constructor type arguments: DiagnosticBag preparation also exposed a
shared binder defect: `Box<byte>(value)` with a `long` argument silently inferred
`Box<long>` after overload resolution failed. A focused regression failed for both
.NET and neoCLR semantic configurations before the fix (2 failed, 4 passed).
The fallback now respects explicit arguments; omitted arguments still participate
in inference. All 123 focused constructor, target-typing, generic-method and
union-generic tests pass after the fix, and the C# compiler builds cleanly.
This binder has not yet been ported; the correction is in the retained bootstrap
compiler. No native neoCLR execution is claimed.

Constant argument conversion preparation: the six valid `int`-constant-to-`byte`
argument cases failed in both target configurations before the fix (6 failures,
6 invalid-input controls passing). Ordinary literals now have primitive semantic
types, but argument conversion had retained a type-only path that lost constant
values. Shared expression-aware conversion classification reuses existing numeric
constant evaluation and conversion rules, retaining lexical checked/unchecked
context and primitive literal types. Focused validation passes 42 cases, including
.NET execution with imported ConcurrentDictionary methods, expanded params and
int-versus-byte overload selection; neoCLR validation is binding only.

The DiagnosticBag Raven draft now emits successfully with this compiler fix. The
isolated assembly passes all four existing C# concurrency/suppression tests plus
one dependency-ownership check. DiagnosticBag.Report takes the port-owned
Diagnostic type. These are preparation probes in `/tmp/diagnostic-bag-port`, not
production integration: reporting-helper generation and the full port acceptance
run still remain.

Constant argument stabilization is committed as `0dfa3b8dc`. Final validation:
48 focused conversion/API tests, 125 adjacent arithmetic tests, and all 439
overload-resolution suite cases pass. The initial broader run caught two
method-group regressions; overload applicability now preserves the resolved
natural function type for method groups while ordinary value expressions retain
constant values. Spec, compiler API documentation and changelog are updated.

DiagnosticBag preparation now also reuses three behavior tests for enumerable
construction and later deduplication, clearing only intersecting spans, and
retaining existing diagnostics during suppression. C# passes seven bag tests;
the isolated Raven draft passes those same seven plus dependency ownership
(eight total). These tests are committed before production port integration;
the shared parity project links will be added with that port slice.

### Semantic result integration pending stabilization (2026-11-05)

Conversion, SymbolInfo, CandidateReason and TypeInfo are now translated into the
production port directory. The final TypeInfo translation uses `open record class`
to preserve C# inheritance; a shared C# derived-record test checks equality and
base-typed copying. The isolated four-type Raven assembly passes all 15 behavior
and ownership cases. The C# parity project passes 1,033 cases with the 13 shared
result-value tests linked.

A new full-port build uses a frozen host containing the constructor and constant
argument stabilization fixes. It queues Raven parity with signature ownership and
readonly metadata checks after successful emission. This slice remains uncommitted
until that actual build and parity run complete. The accepted public-symbol slice
is commit `93f9804f7`; its 1,078 Raven and 1,020 C# cases are not evidence that the
new result-type integration has passed.

Diagnostic reporting preparation now generates all 366 descriptor-based helpers
from a draft DiagnosticsGenerator Raven mode. The generator preserves C# output
byte-for-byte and leaves production C# generation stamps untouched. Compiling
these helpers exposed nullable params-container overload selection: four reduced
source/imported .NET/neoCLR semantic cases failed before, while single-candidate
controls passed. Unwrapping the container annotation when resolving its params
element type aligns overload applicability with existing argument binding. All
23 focused cases (including .NET execution) and all 439 overload cases pass.

The 366 generated helpers now emit and produce matching C# diagnostic IDs,
messages, argument order and severity in an isolated probe (nine tests including
all bag behavior/concurrency tests and a reporter loop). The two handwritten
DiagnosticBagExtensions overloads are not yet translated; the ambiguity helper
depends on unported symbol-display code. Generator integration remains pending,
and this does not establish successful full semantic-result integration.

Reporting-generator support is committed as `44407c195`. Production Raven catalog
and reporter modes match the tested outputs and preserve C# files/stamps. The
required codex-build script passes. Generated reporters use the existing .NET
explicit ExtensionAttribute form in a partial static class, preserving receiver
parameter names and composing with handwritten overloads. All 366 generated
reporters match C# output with both non-null and null arguments, and the translated
handwritten severity overload passes: eleven isolated tests total.

The ambiguity-reporting overload remains pending because it requires full symbol
display behavior; do not substitute a simplified display string. DiagnosticBag
and helper production integration is separate from this generator commit. The
semantic-result build's Raven input manifest remains unchanged.

The full semantic-result build finished unsuccessfully after 23 minutes 27 seconds:
`BaseParseContext.LastToken` reports RAV0307 (no suitable property to override).
Raven parity did not run. A reduced base/derived property example passes with the
same frozen compiler host; full-context signature investigation is pending.
Do not treat the isolated 15 cases or prior accepted public-symbol results as
acceptance of these four integrated result types.

Symbol-display preparation is committed as `e9cb3027c`. Internal read-only
representation contracts replace concrete wrapper dependencies while retaining
existing display behavior. All 94 focused and adjacent cases and the required
build script pass. The tests include independent providers and existing neoCLR
structural-symbol semantics; runtime validation is .NET only. Translation of the
formatting implementation and new contracts remains a separate dependency slice.

Enclosing-namespace signature stabilization is committed as `18335bfb3`.
The reduced LastToken failure showed preliminary base-property types remaining
errors when full binding could resolve a nearer namespace type. Signature lookup
now checks enclosing scopes after local declarations/imports and does not jump
prematurely to a global type. The 39-case baseline passed; five of eight new .NET
cases failed before correction. Initial neoCLR cases failed fixture setup and
are not pre-fix semantic evidence. With the existing CLI-reference semantic-only
configuration, all 16 query/declaration-order cases pass across both targets,
as does a separate global-shadow property case. The 39 adjacent cases and 66
import/namespace cases pass. Core and driver builds pass; the original CLI
reproduction now succeeds. No native neoCLR execution is claimed.

A fresh full semantic-result integration build is running with a frozen compiler
host containing this correction. It will run Raven parity only after successful
emission. The four result types remain uncommitted until that validation succeeds.

An additional reduced gap remains: with a global `struct Token` and a nested
`Outer.Inner.Token` class, the latter's `static val Empty: Token = Token()` reports
RAV1504 (cannot assign Token to Token). This appears to be constructor-expression
lookup choosing the global type; inspect binding before fixing it. The property
signature regression does not conceal this with a changed port translation.

The constructor collision is now reduced and corrected in the shared block,
namespace and import binders (pending broad baseline before commit). A 32-case
pre-change baseline passed. Of 24 initial lexical-scope regressions, 20 failed
and four import-precedence controls passed. The final focused set passes 51 cases,
including .NET/neoCLR semantic lookup, explicit generic construction and alias/
callable-parameter precedence. Eleven isolated runtime/ownership cases pass,
including execution of the original static initializer on .NET.

The compiler portion of `scripts/test-baseline.sh` is now running separately.
Its project enumeration would otherwise also rebuild the Raven port during the
active frozen-host integration. Neither this running baseline nor the still
running semantic-result build is claimed as passed. A proposed bare generic-self
construction expectation was dropped: the tested C#-shaped translation retains
explicit type arguments (`Token<T>()`), without adding a Raven-specific rule.

While both validation runs remain active, an isolated symbol type-query draft
now emits against the accepted port-owned symbol interfaces. It translates the
named metadata-name forwarding overload, error-type traversal, nullable underlying
query and delegate Invoke lookup, plus the three new representation contracts.
The same eight C# tests pass against original C# helpers and the Raven draft,
covering recursion/cycles, nested errors, delegate signatures, null behavior and
contract ownership. This draft has not changed production port inputs. Full
symbol formatting and the ambiguity-reporting dependency remain unported.

A direct draft of metadata-identity helpers exposed a shared imported-nullable
gap. `ArrayTypeSymbol.FixedLength` imported from either the C# or Raven assembly
is represented as raw `System.Nullable<int>`: equality and conditional access fail,
while locally declared `int?` works. The reflection loader compares imported
nullable generic definitions by runtime Type object identity, which fails across
MetadataLoadContext. It also classifies the open runtime `Nullable<>` definition
as a nullable value. Two reduced C# boundary tests fail and the runtime constructed
nullable control passes. Production correction remains pending the active baseline;
the Raven translation retains nullable operators instead of working around the bug.

The imported-nullable correction now recognizes constructed core nullable types
within their reflection context, preserves the open generic definition, and
rejects user-defined namesakes. An isolated core build passes without replacing
the binaries used by either ongoing validation run. Eight of eleven new boundary,
semantic and runtime cases fail with the old compiler; all eleven pass with the
correction. All 77 adjacent nullable/target cases and 198 overload/generic cases
pass against the corrected assembly. neoCLR validation covers imported CLI
metadata semantics, including disabled source nullable-value declarations; runtime
execution is .NET only. The reflection loader has no Raven counterpart yet.

With this correction, the direct metadata-identity translation emits unchanged
nullable equality and conditional-access operations. The same fifteen C# tests
pass against C# and isolated Raven query/identity helpers, including fixed-array
lengths, assembly-independent nominal metadata identity and structural arguments.
These helpers remain outside production port inputs until the active integration
build completes. Full symbol formatting remains a later dependency slice.

The imported-nullable correction is committed as `8a7b133f1`. The constructor
lookup change remains staged independently while its compiler baseline runs.

The parameter-pattern metadata helper draft exposed two further compiler gaps.
Unparenthesized pattern tests followed by `&&`/`||` were rejected or consumed as
pattern operands. The C# parser correction passes 14 syntax/runtime regressions
(13 failed before), a 140-test baseline and 219 adjacent tests. Its Raven parser
counterpart waits for the active full build to finish so the validation inputs
remain fixed. No production Raven inputs have been changed during that build.

The faithful `GetSourcePattern` translation emitted invalid code when a conditional
chain invoked an extension on an intermediate struct property. Extension lowering
moves the receiver into argument zero; conditional emission must traverse that
argument's member/method chain. The correction passes six runtime cases, all
failing before, and 22 adjacent conditional-access cases. The draft's original
four invalid-program failures now pass unchanged. One remaining parity failure
concerns property-pattern trivia rewriting/normalization: C# yields
`{ Value: let x }`, while the accepted Raven syntax assembly retains
`{Value: let x}`. The parameter-pattern draft is not accepted or integrated yet.

Conditional extension receiver emission is committed as `8279ab260`. The full
semantic-result build completed in 44m12s. After correcting an ambiguous C# test
alias, parity ran 1,093 tests: 1,092 passed, and one metadata ownership test found
that `Conversion` getter-only backing fields lack `initonly`. The result-type
port remains uncommitted pending the compiler correction and rebuilt parity.

The newly built Raven assembly also resolves the older accepted assembly's
property-pattern update failure. Four direct update tests pass in both C# and
fresh Raven; three failed against the older Raven assembly. All 21 isolated
parameter-pattern helper tests now pass against the fresh assembly, without a
formatting workaround. These helpers remain a prepared dependency slice.

The constructor compiler baseline stopped on an obsolete expectation that a
local `Exception()` conflicts with imported `System.Exception`. The correct
lexical lookup eliminates that diagnostic. The test now expects successful
construction; rerunning it and completing the remaining baseline batches is
still required. The pattern logical-boundary correction has now been mirrored
into the Raven parser after the full build completed; rebuilt Raven validation
is pending.

Constructor lexical lookup is committed as `ed2d8a50b`. The completed compiler
baseline comprises 7,475 passing cases in the original 84 successful batches and
699 cases in the resumed seven batches, totaling 8,174. The obsolete shadowing
expectation was corrected before resumption; the failed batch was rerun and is
not double-counted. This validates the constructor snapshot, not later changes.

Readonly auto-property storage is committed as `c366e70ef`. Sixteen focused cases
pass (eleven failed before), alongside 87 adjacent semantic/metadata cases and
32 record/property execution cases. The corrected compiler also emits the four
translated result types with readonly storage; all sixteen isolated result tests
pass. neoCLR validation is semantic-only with CLI references; .NET execution
covers metadata and initialization behavior.

A new full integration build uses this corrected frozen compiler and reference.
It includes the result types, mirrored pattern logical-boundary correction,
symbol query/metadata identity helpers and parameter-pattern helpers. The existing
IParameterDefaultValueInfo port is reused. The shared C# suite passes 1,084 tests;
the expanded Raven suite is expected to contain 1,144, but has not yet run against
the rebuilt assembly. Sources and parity inputs remain fixed until validation
finishes. The prepared changes will be committed as separate dependency slices.


### Union content representation contract

Union content normalization now consumes `INullableTypeIdentity` instead of the
concrete nullable wrapper. Three independent-provider cases failed before the
correction; all eight focused cases pass afterwards. The 187-case union/display
baseline passed, and 190 adjacent union/display/C# union interop cases pass with
the correction. The isolated compiler build and whitespace checks pass. Validation
runs on .NET 11; no native neoCLR execution is claimed. The Raven helper remains
a draft pending integration and shared parity validation; carry this contract
check into that translation.


### Symbol formatter translation preparation

The complete remaining `SymbolExtensions` formatting implementation has an isolated
Raven draft, together with the display-only member of `AccessibilityUtilities` and
the complete union-content helper. The union helper emits against port-owned symbol
interfaces. The formatter and dependencies emit, and the same 21 C# contract cases
pass against the C# implementation and isolated Raven implementation: special-type
keywords, array rank/fixed length, pointers, escaped names, constructed generics,
namespace qualification, parameter ref kinds and constant defaults. These are
preparatory checks, not acceptance of the full formatter or integrated port.

The draft uses explicit suppression after existing null guards, preserving Raven's
documented static nullable-type semantics. Its immutable format local uses `??`
instead of reassigning a nullable parameter copy with `??=`. Core-only probe
configuration disables framework API projections, matching the port driver so
ordinary .NET out-parameter APIs remain available. The formatter's remaining
concrete Unit check has a draft `IUnitTypeIdentity` replacement; apply and validate
the corresponding C# refactoring before integration. More display branches, the
unit representation contract, complete-source review and shared integration parity
remain required. Production Raven inputs have not changed during the active full
helper build. No new compiler defect or native neoCLR execution is claimed here.


### Enum base classification discovered through formatter parity

The expanded formatter contract suite exposed an incorrect numeric accessibility
name for a private accessor: the C# result was `private init`, while the Raven
result contained a varying integer. Reduced enum instance-call tests failed seven
of eleven cases. Imported `System.Enum` was incorrectly classified as a value type
because its base is `System.ValueType`; concrete enum subclasses are value types,
but `System.Enum` itself is a reference-type class. Two of eight metadata-shape
cases failed across .NET and neoCLR's CLI-reference semantic paths.

An isolated override of `PENamedTypeSymbol.IsValueTypeLike` preserves reflection's
positive value-type/enum recognition and excludes `System.Enum` from the fallback
ValueType-base heuristic. The metadata correction alone passes all nineteen
focused cases and forty-eight adjacent enum, generic-call, struct-receiver and
display cases. A speculative emitter change was removed: it was not needed to
resolve the defect. Native imported symbols already take value/reference shape
from their metadata view rather than this CLI heuristic. No native execution is
claimed. Production integration of the override waits until the active full port
build releases its generator inputs. Metadata import is not yet Raven-ported;
carry this correction into that component.

Recompiling the complete formatter with the corrected isolated compiler restores
all thirty-six shared C# contract cases against both C# and Raven. The complete
DiagnosticBag draft now also emits with its generated reporters and both manual
overloads. Fifteen tests pass, including all 366 generated reporters with null
and non-null arguments, severity behavior, bag behavior/concurrency/ownership,
and four ambiguity-candidate cases. The same four ambiguity cases pass against
C#. Candidate formatting uses the full real formatter, filtering null candidates
and retaining the first two. These remain isolated drafts pending production
integration, source review, and full shared parity.


### Formatter grouping and final draft review

Formatter coverage now includes framework delegates, named and implicit tuple
elements, structural unions, intersection grouping, and return-type projections.
A new neoCLR-owned contract case exposed a shared display defect: a structural
union inside an intersection printed `A | B & C` instead of `(A | B) & C`. Both
implementations failed that case before correction. Isolated C# and Raven drafts
now group structural unions as well as the standard union carrier; all 48 shared
contract cases pass in each implementation, and 55 existing C# display cases pass.
The C# probe also includes the prepared Unit representation-contract refactoring.
Neither C# formatter edit has been applied to live generator inputs yet.

The Raven formatter's lambda blocks and immutable locals have been reviewed and
formatted. Public top-level accessibility is retained explicitly across partial
declarations; the public-by-default member convention does not justify changing
the exported type's accessibility. The internal diagnostic-scope helper remains
open to preserve its C# inheritance shape. The combined diagnostic-reporting
draft, rebuilt with the corrected enum-import host, still passes all 15 tests.
A project patch is prepared to generate both the diagnostic catalog and Raven
reporters from the maintained generator. The active full helper-build manifest
was checked: all 1,190 recorded inputs remain unchanged. Integration and separate
validated commits remain pending that build's completion.


### Enum base classification stabilization

Formatter parity exposed corrupted enum instance receivers: imported `System.Enum`
was treated as a value type because it derives from `System.ValueType`. Preserve
positive runtime value-type recognition, but classify the abstract `System.Enum`
base as a reference type. Concrete enums retain value semantics. Metadata import
is not yet ported; carry this correction into its Raven translation. Native
symbols already obtain this distinction from their metadata view.

Validation: 19 focused metadata/runtime cases and 48 adjacent cases pass; the
required `scripts/codex-build.sh` succeeds. Metadata tests cover .NET and neoCLR
CLI-reference semantics; runtime tests execute on modern .NET only. No native
neoCLR, .NET Framework or NanoFramework execution is claimed.


### Imported factories and cold semantic queries

The full helper integration build failed before parity ran: imported syntax
factory calls such as `Token(...)` selected a same-named parser type after the
lexical constructor lookup change. A local type now retains precedence over
imported types while allowing imported static value members to remain callable.
Type annotations still resolve the local type. Available invocation queries probe
functions before constructor fallback without forcing declaration completion.
Source types retain their original symbols instead of passing through metadata
lookup. Existing caching tests caught that unnecessary completion during review.

The focused collision cases exercise cold and diagnostics-first queries on both
.NET and neoCLR CLI-reference semantic paths, plus execution on modern .NET.
Native execution is not claimed. Binding and semantic-model implementation are
not yet Raven-ported; preserve these corrections in their future translations.
The full Raven helper build and shared parity still require a new compiler host;
the failed build is not evidence of completed port integration.

Validation: all 170 focused and adjacent import, constructor, alias, semantic
cache and incremental-binder cases pass. The targeted compiler build succeeds.


### Formatter grouping and representation contracts

Shared display contract tests reproduced ambiguous formatting for a structural
union inside an intersection (`A | B & C`). Both formatter implementations now
retain `(A | B) & C`. Function parameter formatting uses `IUnitTypeIdentity`
instead of a concrete bootstrap unit-symbol type. The Raven formatter has been
translated into the port worktree; its full integration remains pending.

Validation: the new 59-case display/diagnostic baseline failed only the grouping
case. After correction, 119 focused and adjacent C# cases pass, and all 1,151
shared tests pass against the C# implementation. Earlier isolated Raven formatter
coverage passed 48 cases; this is not a substitute for the full port build.
Intersection display tests describe neoCLR semantic shapes, not native execution.

### Open-class/interface compatibility discovered by symbol-provider port

The direct `SymbolBase` translation exposed rejection of interface type patterns
against an abstract class that does not itself implement the interface. Shared
conversion classification now permits open-class/interface explicit reference
conversions in either direction; type patterns admit these conversions without
user-defined conversions. Closed classes still require an implementation.

Validation: production C# compiler build succeeded; 11 focused cases passed,
including .NET and neoCLR binding with host references and .NET runtime casts and
matches. A production-core adjacent invocation of the match/conversion/interface
filters passed 345 cases. Earlier isolated baseline and post-change filters each
passed 260 cases. Native neoCLR execution was not tested. The binder/conversion
implementation has not yet been ported; preserve this rule when translating it.

The separate full Raven formatter/helper build remains in progress using its
frozen host. This compiler fix does not change that build's inputs. The isolated
symbol-provider port also exposed missing caller information and external enum
constant resolution; those fixes remain separate pending slices.

### External enum default resolution discovered by symbol-provider port

The direct `SymbolBase` translation imports an enum for an optional constructor
parameter. Final PE writing failed when Cecil tried to resolve that enum by file
name rather than through the supplied reference. The final writer now supplies a
resolver keyed by explicit reference assembly identity, retaining base resolver
fallback and disposing loaded definitions after writing. This applies to normal
and retargeted CLI emission. Code generation has not yet been translated to Raven;
the future port must preserve this reference-resolution behavior.

Both focused regressions failed before the fix and pass against the production
compiler afterward. They inspect the enum parameter type/default and execute an
omitted-argument call. The production build and 29 adjacent normalization, enum
receiver and enum classification tests pass. Validation used .NET 11 only; no
.NET Framework, NanoFramework or native neoCLR execution is claimed. Runtime
Contract and CLI bridge documentation record ownership and the native replacement.

### Named and generic collector arguments — caller-info stabilization

Caller-expression testing exposed rejection of a named scalar for a collector
parameter. Shared overload mapping now lets normal/expanded conversion rules
select the collector or its element, retaining duplicate-name rejection. Follow-up
regressions exposed generic single-element inference stopping after an inference
walk that produced no usable collection conversion. Normal-form bounds are now
provisional; expanded inference retains the original bounds when normal form is
inapplicable. Array/nullable substitution and collection-expression pre-inference
preserve target typing without confusing a collection value with its elements.

Validation: the complete 25-case regression fixture had 12 failures before this
slice and passes afterward. It covers source and imported collectors, named and
positional scalars, generic arrays, collection expressions, a collection passed as
one element, nullable collectors, overload selection and invalid arguments. Three
cases check neoCLR binding with host references; the rest use .NET execution or
C# behavior/diagnostics. Native execution is not claimed. The production build and
all 498 adjacent overload-suite cases pass. These binder/resolver components have
not been translated yet; preserve the corrections in their future Raven ports.

The full formatter/helper Raven build separately completed successfully. Its
1215-case shared suite has one remaining tuple-pattern trivia-rewrite/display
failure (1214 passed), so acceptance of those pending port slices remains open.

### Accepted port slice: semantic result values

Ported `Conversion`, `SymbolInfo`, `CandidateReason` and `TypeInfo` beside their C#
implementations. `Conversion` retains explicit symbol-aware equality and hashing;
`SymbolInfo` remains a readonly record struct; `TypeInfo` remains an inheritable
record class. The translation uses port-owned symbol signatures and preserves
constructor/default behavior, readonly metadata, record copying and derived-record
equality. C# remains the maintained bootstrap implementation.

Validation against the completed full Raven assembly: all 13 shared C# value
contracts and all 15 Raven value/ownership contracts pass on .NET 11. The full port
build succeeds. Its one unrelated tuple-pattern rewriting failure remains tracked
separately (1214 of 1215 full parity cases pass); this commit does not claim that
the entire integration gate is green. No native target execution is claimed.

### Stabilization: preserve constructed storage type identity

The full Raven syntax-tree parity failure reduced to a three-file declaration
ordering defect: `List<Element>` resolved successfully, but early constraint
validation replaced the property type with `Error` before `Element`'s base type
was bound. Subsequent binding retained that poisoned property symbol, and a
valid generated `Update` condition silently became an error expression.

Storage constraint diagnostics now leave the resolved constructed type intact,
as C# does even for genuinely invalid type arguments. Constraint errors remain
reported. The unported shared C# binder supplies the correction to both target
binding paths and to the Raven bootstrap; no generated Raven workaround is used.

Validation: production compiler build; 26 new symbol/oracle cases and 56 adjacent
generic/constraint cases passed. Six .NET execution cases passed (two failed
before). The 1,189-source Raven probe now binds the original generated condition
as Boolean with the expected list inequality operator. neoCLR tests cover binding
with host references, not native execution. Full Raven rebuild/parity remains a
separate pending gate before accepting the remaining port slices.

### Imported nullable operator references

The port's imported `SyntaxToken` equality calls exposed a CLI metadata defect:
`Nullable<SyntaxToken>` inherited the payload assembly scope. Correcting that
scope alone was insufficient because the normalizer ignored newly constructed
parameter signatures and could remove their still-needed assembly reference.

The shared C# emitter now assigns the core-library wrapper scope and traverses
replacement member signatures during scope normalization and reference retention.
The emitter is not yet Raven-owned; the direct Raven port needs no workaround.
All 76 operator and adjacent metadata/runtime cases pass, including the two
previously failing imported operator cases. Modern .NET was executed; native
neoCLR was not. The concurrent full Raven rebuild retains its frozen bootstrap
and is a separate integration gate.

### Accepted parser boundary slice

Both parser implementations now leave `&&` and `||` outside an `is` pattern.
Shared C# syntax and generated-pattern update tests run against both compilers;
separate .NET execution tests cover short-circuit behavior. The grammar-level
contract is recorded in the pattern specification and syntax API documentation.

Validation: the complete Raven build succeeded, with 1,215 Raven parity cases
and 1,151 C# parity cases passing. This establishes modern .NET behavior;
native neoCLR execution is not claimed.

### Accepted symbol query and identity slice

The Raven compiler now owns the type-query and metadata-identity helpers and
read-only representation contracts used by symbol formatting. The translation
preserves fixed-array lengths, structural arguments and the distinction between
symbol equality and nominal metadata identity. Shared C# contract tests run
against both implementations.

Validation: the complete Raven build succeeded, with 1,215 Raven parity cases
and 1,151 C# parity cases passing. This establishes modern .NET behavior;
native neoCLR execution is not claimed.

### Accepted parameter pattern metadata slice

`ParameterPatternFacts` and the `.None` optional-parameter marker now have Raven
implementations. Shared C# tests cover metadata encoding/decoding, source patterns
and normalized display text. The port uses the generated syntax API directly;
it does not compensate for the earlier generated `Update` binding defect.

Validation: the complete Raven build succeeded, with 1,215 Raven parity cases
and 1,151 C# parity cases passing. This establishes modern .NET behavior;
native neoCLR execution is not claimed.

### Accepted symbol display slice

Symbol formatting, accessibility display and union-content nullability helpers
are translated to Raven. Shared C# tests cover display formats, structural-type
grouping and independent symbol providers. The implementation preserves the C#
behavior and keeps target-specific runtime representation separate from shared
language-level display.

Validation: the complete Raven build succeeded, with 1,215 Raven parity cases
and 1,151 C# parity cases passing. This establishes modern .NET behavior;
native neoCLR execution is not claimed.

### Accepted diagnostic reporting slice

Raven now owns `DiagnosticBag`, its disposable reporting scope, both handwritten
reporting helpers and all 366 generated descriptor-based reporters. The project
runs the preserved DiagnosticsGenerator Raven modes alongside catalog generation.
Shared C# behavior/concurrency tests and Raven ownership checks verify the port;
differential tests check every generated reporter's diagnostic and argument order.

Validation: the complete Raven build succeeded, with 1,215 Raven parity cases
and 1,151 C# parity cases passing. This establishes modern .NET behavior;
native neoCLR execution is not claimed.

### Current integration acceptance

The five port slices above are accepted together after the full Raven compiler
build completed in 41 minutes 54 seconds. The frozen C# bootstrap contains the
storage-type identity correction (`8351c6805`); its inputs remained unchanged
through the build and automatic parity run. All 1,215 Raven parity cases passed,
including the previously failing normalized positional-pattern display case.
The current production C# compiler also passed all 1,151 shared parity cases.
Both suites passed again after whitespace formatting of the touched C# files.

Earlier running/pending statements in this progress log describe historical
validation attempts, not the current status of these accepted slices. The full
compiler port remains incomplete. Parameter-identity, caller-information and
initializer semantic-query fixes are still isolated drafts awaiting broader
baseline validation and separate integration. The C# bootstrap remains beside
the Raven implementation, and .NET remains the default target.

Accepted commits:
- `ab4244891`: pattern logical boundaries.
- `10ca76e27`: symbol query and metadata helpers.
- `8ad72d367`: parameter pattern metadata.
- `e8d3ff59e`: symbol display.
- `8a4f25beb`: diagnostic bag and reporters.

### Imported generic signature stabilization

The suppression-map port exposed an emission defect while calling imported
methods with generic tuple results. The broad baseline also reproduced it in
`RetargetedNestedTupleFieldsPreserveUnderlyingGenericIdentity`. Scope rewriting
now visits the named types in a signature and preserves each generic parameter’s
declaring owner. Imported method references retain CLI primitive encodings inside
arrays and generic arguments. Three C# execution tests cover nested value tuples,
generic tuple returns and generic methods returning primitive arrays.

### Diagnostic ordering

The Raven port now owns `DiagnosticComparer`. It preserves C# ordering by
location, identifier, severity, message, suppression state and diagnostic
properties. The same 19 C# tests exercise both implementations, including stable
ordering across property enumeration orders and case-insensitive path comparison.

The integrated suites passed 1,170 C# parity cases and 1,234 Raven parity cases
on modern .NET. The Raven build used the frozen bootstrap containing the assembly
scope correction in `7a11008d8`.

### Emission results

The Raven `EmitResult` carries the backend's success flag and its diagnostics.
The constructor normalizes a default diagnostic array to an empty array and
retains a supplied array. Both parity projects run the same C# contract tests
and verify that the selected compiler assembly owns the result type.

### Source diagnostic suppression

The C# and Raven suppression maps process directives in source order.
`disable-next-line` applies to its effective line while earlier directives
continue to govern subsequent lines. Both implementations run the same C# tests
for overlapping IDs, wildcard suppression, restores and protected diagnostics.
A compilation-level test checks both normal and suppressed diagnostic reporting.

### .NET metadata input snapshots

The Raven implementation now captures the ordered file stamps and import options
used to decide whether a .NET metadata session can be reused. Shared C# tests
exercise relative paths, duplicate inputs, missing files, changes to length and
write time, and equivalent or changed import options.

### .NET metadata reference resolution

The Raven port owns the reference set and its stream-backed metadata resolver.
It keeps the first supplied path for each full assembly identity. Resolution
prefers exact identity and then uses simple-name lookup in sorted path order.
Shared C# tests exercise duplicate identities, missing and corrupt inputs, PE
identity decoding and the image callback used when loading an assembly.

### .NET interface metadata decoder

The Raven decoder reads direct interface declarations from captured assembly
images. Shared C# tests check generic and nested interface types, the positions
of nullable flags, and repeated reads in the same metadata context.

### .NET metadata session

The translated session retains its context and captured interface images across
compatible input snapshots. Shared tests cover loading by path and identity,
fallback after a missing or malformed path, and decoding interfaces after the
original file has been deleted.

## Declaration keys and table

The C# and Raven implementations index syntax declarations in a single traversal.
Each key records the declaration's generic arity and containing declaration.
Constructing a new table enumerates its input trees once and reuses key instances
for retained trees. Shared C# tests exercise both implementations, including
record equality, detached syntax, discards and incremental reuse.

## Parameter syntax and scoped values

The Raven port reads parameter names, type annotations, passing modes and scoped
modifiers from syntax. Its first `SemanticFacts` member, `MayBeRefLike`, also
recognizes type parameters with the byref-like constraint. Shared C# tests
check pattern names and annotation precedence, reference syntax, diagnostics at
the pattern or modifier, and suppression of cascading errors for unresolved types.

## Incremental owner matching

The Raven port can compare two syntax snapshots, match executable declarations,
classify edits and decide which owner-relative descriptors can transfer. The
partial `Compilation` type owns the plan records. Compilation construction,
binding and installation of the resulting incremental state still use the C#
bootstrap compiler.

Both parity projects run the existing incremental owner analyzer cases alongside
tests of record equality, matched tree order, rebind flags and declaration-sensitive
descriptor reuse. A retained descriptor lies before the edit and keeps its
position relative to the matched owner.

## Simple generic constraints

The Raven implementation of `SemanticFacts` now checks reference-type,
value-type, non-null and public parameterless constructor constraints. Shared
C# tests exercise type parameters with combined flags, nullable value types,
abstract classes and constructor accessibility in both implementations.

The Raven implementation now also owns `SemanticFacts.IsDerivedFrom`. Shared
C# tests exercise direct and transitive bases, metadata identity, nullable
reference annotations, and cyclic bounds with and without a matching class.

The Raven implementation also owns `SemanticFacts.ImplementsInterface` and the
variance checks it uses. Shared C# cases cover the interface closure, cyclic
constraints, covariance, contravariance, invariant arguments, boxing exclusion
and the direction of nullable reference conversions.

The Raven port now includes the combined `SatisfiesConstraints` check and the
nominal and structural bound checks in `SemanticFacts`. Shared C# tests cover
union coverage, transitive parameter bounds, ref-like admission, error recovery
and the recursion limit. Tests of native function and intersection semantics
exercise symbol contracts on the .NET host.

The Raven port now handles Boolean literal exhaustiveness, literal membership,
and type-parameter pattern compatibility. Both implementations run the same C#
contract tests for aliases, constraints in either position and early termination
once both Boolean values have appeared. Sealed hierarchy projection remains in C#.

Sealed hierarchy lookup now follows aliases and generic bounds in both
implementations. It returns the original hierarchy and the constructed type
separately. Direct case lookup distinguishes an unknown hierarchy from a known
hierarchy with no matching name. Shared tests cover cyclic bounds with a valid
alternative, ordinal case names and empty hierarchies. Collecting coverage
types and substituting generic case arguments remain in C#.

Both compiler sources now implement all of `TypeCoverageHelper` and
`SealedHierarchyFacts`. Coverage visits closed branches once and preserves open
branches. Generic case projection follows intermediate base types and
interfaces, including nested type arguments. Shared C# tests exercise
concrete generic roots, consistent and conflicting substitutions, open
branches, and repeated hierarchy nodes.

Numeric match coverage now shares the same integral-domain and interval
contracts in C# and Raven. Both use a readonly record struct with wide integer
endpoints so strict comparisons can step beyond a 64-bit boundary. C# parity
tests exercise domain bounds, numeric constants and interval subtraction.
The bound-pattern evaluator still runs in the C# compiler.

Both implementations now accumulate uncovered numeric intervals and format
missing cases for diagnostics. Shared C# tests check ordering, inclusive bounds,
character escaping and the public match result and options contracts. The C#
semantic-model tests also insert a reported range into a match and verify that
it covers the missing values.

Both sources now compute coverage for all six integral comparison operators,
clip ranges to the scrutinee domain, intersect guarded and conjunctive patterns,
and subtract intervals for negated patterns. Shared tests compare membership
against ordinary integer operators at, inside and outside the domain. Reading
bound nodes and evaluating their constant operands remain in C#.

### Bound tree foundations

The Raven assembly owns the bound node, statement, expression, pattern and
designator bases. Its first nine concrete nodes cover literals, required and
default values, local and member access, expression statements and discards.
The generic and void visitors use the same node specification as the C# seed.
As each concrete node is translated, add its C# model name to `PortBoundNode`
in the Raven project. The build generates dispatch methods and the partial
nodes' `Accept` and `Update` methods in the intermediate output directory.

Shared C# tests call both visitor entry points, check natural and converted
types, and verify that updates reuse nodes only when their inputs are unchanged.
Pattern combinators, bound rewriters and binder construction remain to be ported.

The next nine concrete bound nodes cover logical, guarded, range, comparison,
declaration and union-member patterns and single-variable designators. The
Raven walker now traverses the ported nodes through the generated visitor.
Shared tests check immutable updates, conjunction bindings and traversal from
an expression statement through a required value, nested patterns and guards.
Expression-backed and literal-backed constant patterns still need translation.

Conversion, `as` and parenthesized bound expressions now have Raven translations,
including generated immutable updates and visitor dispatch. Their identity remains
reference-based; conversion descriptors retain their value semantics. Shared C#
tests check operand, symbol and reason preservation, checked/suppression flags,
update reuse and recursive walking. `BoundBooleanFacts` now follows parentheses
and identity conversions in both implementations, while refusing to fold
nonidentity conversions or malformed Boolean literals. Constant-pattern nodes
and concrete literal-type symbols remain dependencies for the full bound numeric
coverage evaluator.

Validation for this slice: generator/seed build and isolated Raven emission
succeeded; full shared parity passed 1,347 C# and 1,411 Raven cases on modern
.NET 11. The separate control-flow formatting pass preserved normalized syntax.
No neoCLR runtime execution is claimed.

### Structured control flow and exits

The Raven bound tree now includes blocks, conditional and loop statements,
returns, throws, break/continue, labels and conditional/unconditional jumps.
The generated visitor and updates cover all eleven nodes. Blocks snapshot input
sequences and normalize default disposal-local collections; nodes retain reference
identity. Shared C# tests check snapshots, single enumeration, update identity,
traversal order across both branches, optional exits, labels and failure intent.

This slice corrects the generator's missing generic-collections import and
annotates the block constructor's already-supported null input in both sources.
The fallback sequence pattern binds a non-null value explicitly in both languages.
Raven deliberately does not infer general null-state changes on the original
storage after an earlier `null` arm; see [nullability](../../lang/nullability.md#opt-in-compatibility-narrowing).
Whether to expand that flow analysis toward C# remains a language-design question,
not a new restriction introduced by this port.

Validation: the required generator/compiler build passed, followed by all 1,350
C# parity tests and all 1,414 Raven parity tests on .NET 11. The Raven build retains
existing port warnings (2,193); these counts do not claim native neoCLR execution.

### Closed bound-node families

The C# and Raven implementations now declare compiler-owned closed families and
final leaves. Raven permits lists are generated from the selected nodes and their
ancestors; visitors and walkers remain extensible. See [closed bound-node
hierarchies](closed-bound-hierarchies.md) for the generator and metadata contracts.

| Reproduction and expected contract | Classification / owner | Corrections and regression | Status |
| --- | --- | --- | --- |
| A root partial declaration, a child in another file and generated `permits` produced RAV0334/RAV0338 depending on declaration order. All partial parts must share the explicit permits contract, with child base shapes resolved before validation. | Shared declaration-order defect; source type symbols and semantic-model declaration completion. | Preserve the explicit-permits flag and defer direct-child validation until compilation-wide declaration completion. 72 class/record/interface cases cover all file orders and cold/diagnostics-first queries on .NET and the neoCLR CLI configuration. The generated bound hierarchy retains the original workload. | Fixed in the C# compiler in `b61226618`. Carry the fix and tests when source symbols and declaration binding are ported to Raven; the current Raven port consumes the fixed seed compiler. |

Closed-family validation: the required build passed, as did all 1,355 C# and
1,419 Raven parity tests on .NET 11. The full Raven compilation retained its
existing warnings. These results do not claim native neoCLR execution.

### Defensive conditional access during expression porting

`BoundDereferenceExpression` defensively reads `reference?.Symbol` before
rejecting a null constructor argument. The direct Raven translation previously
reported RAV0404 solely because the parameter had a non-nullable reference type.
Author direction (2026-11-07) permits defensive conditional access on reference
types; it does not make null a valid constructor input or relax ordinary nullable
assignment rules. Shared binding now accepts that access and retains nullable
results, single receiver evaluation and skipped argument/index evaluation.
Non-nullable value receivers still produce RAV0404. Carrier-specific access
semantics are unchanged.

The correction is in the C# binder; carry it and its regressions into the Raven
binder when that component is ported. The bound-expression translation retains
the original constructor validation and exception order. Runtime checks cover
nulls supplied across a .NET boundary despite non-null annotations. Semantic
checks cover reference members, invocation, indexing and literals before/after
diagnostics on .NET and the neoCLR CLI configuration. The neoCLR checks use
nullable reference results because nullable value-type declarations remain a
separate target restriction. They do not claim native neoCLR execution.

No syntax or TextMate grammar change is needed. Language services consume the
updated shared binder diagnostics and nullable result types through the semantic
API; no service-specific bypass is introduced. The nullability guide and language
specification are the website sources; RavenDoc generation is not run.

Validation: 70 focused/adjacent production tests passed, including four .NET
and neoCLR CLI semantic-query cases. Another 55 .NET runtime/adjacent cases
passed in the isolated harness, and all 12 tests of the emitted Raven expression
slice passed with the direct conditional-access translation restored.

### Bound expression containers, access and suspension

Port 25 concrete expression nodes alongside C#: nullable values, coalescing and
conditional access; expression exits and blocks; parameter/self/base/type/
namespace/name-of/type-of expressions; property, array and indexer access;
allocation, indexes, ranges, tuples, awaiting and dereferencing. Generated permits,
visitor and update methods retain the closed-family model.

Shared C# regressions exposed omitted walker children in nullable-value, base,
array-allocation, index, range and dereference nodes. Both implementations now
visit those operands. Indexer captures precede its receiver and arguments;
sequence operands retain source order. This is a shared walker correction, not
a target policy. Block expression inputs explicitly annotate their existing
null-to-empty contract and are snapshotted once. Tuples use the existing base
storage for their type. Nodes retain reference identity and unchanged-update reuse.

Namespace expressions intentionally have no value type. Both implementations now
annotate `BoundExpression.Type` and its constructor parameter as nullable, removing
the namespace constructor's `null!`. Patterns and await results retain their
required-type contracts with explicit invariant checks. Shared metadata tests
verify the nullable property and constructor contract in C# and emitted Raven.
The dereference constructor keeps its direct defensive `reference?.Symbol` and
original argument-validation order, using the compiler fix in `3483bb8b1`.

Pre-integration validation: all 13 shared expression tests passed against the
isolated Raven slice, and all 1,368 C# parity tests passed. After adding the
shared receiver contract, a fresh C# parity run passed all 1,369 tests. Full Raven parity
exposed recursive base-property dispatch in `BoundPattern.Type`: `base.Type`
redispatched to the overriding getter and overflowed the stack. The compiler defect is
fixed in `40fb5e83f`, including direct accessor dispatch in portable lowering
and preservation of base receivers through mutation capture. Validation passed
19 focused dispatch/receiver tests, 15 adjacent runtime tests and 30 isolated
Raven bound-node tests, including the previously overflowing pattern traversal.
The receiver classifier is translated in this slice and its shared test is linked
into both parity projects. No native neoCLR execution is claimed.

Full integration validation passed all 1,433 Raven parity tests on .NET 11,
including the previously overflowing traversal, after rebuilding with the fixed
compiler driver. The full Raven compilation still reports existing warnings;
this result establishes test parity, not a warning-free port.

### Bound-node integration after expression containers

Seven dependency slices are integrated and committed separately:
construction/collection/control (14 nodes), iteration (3), assignment (10),
leaf expressions (4), callables (2), carriers/with expressions (5), and
match/union-case expressions (4). Their C# contract tests remain shared between
implementations. Full C# parity passes 1,428 tests. The isolated cumulative Raven
suite passes 89 bound-node tests. The full Raven build completed and all 1,492
parity tests passed on .NET 11.
These results are modern .NET validation, not native neoCLR execution.

These commits preserve the individual walker fixes and shared tests:
`345e566ac`, `d82b42436`, `a4de61b01`, `082ea03f6`, `1d2c025ed`,
`85e3a441f`, and `32ec83793`. The following symbol-base slice retains
constructor-time registration, container-owned locking/duplicate behavior,
file-scoped access, reference/type-sensitive equality and debugger display. The C# registration boundary is implemented in `c09d1f3bb`; its focused
symbol suite passes 225 tests (220 before the change). The direct Raven
`SymbolBase` draft emits without diagnostics and passes four shared C# contract
tests in isolation. It is now integrated in `68969080b`; full-assembly validation
remains pending. See [symbol registration](symbol-registration.md).

### Address and declaration dependencies

The direct `SymbolBase` draft enables address-type, address-of expression and
local/variable-declarator drafts. The address wrapper also requires the original
lazy `SymbolExtensions.ResolveMembers` helper, now translated with inherited
signature filtering preserved. Seven shared address tests pass in C# and in the
100-test cumulative isolated Raven suite. Shared storage/fixed-initializer walker
corrections and nullable assembly/module annotations are committed in `b613b42b3`.
Ninety adjacent semantic and 41 runtime/emission tests pass on modern .NET; the
required build script succeeds. These address and declaration types are now
included in the Raven project and generated closed hierarchy. Their seven shared
C# cases pass against the integrated source in isolation, as does the cumulative
100-case Raven bound-node suite. Full-assembly validation remains pending a
subsequent run; the currently active symbol/unary build predates this addition.

The concrete pointer-type wrapper is also translated against those dependencies.
Its five shared tests pass in the isolated Raven harness, and 32 focused C# pointer
contract/semantic tests pass. Nullable owner annotations discovered in this slice
are corrected in `95e4e45b3`. The pointer port is now in the full Raven project;
its runtime representation and target capabilities remain unchanged.

The concrete array symbol draft also passes seven shared C# tests against emitted
Raven; eleven C# cases pass including the existing provider integration tests.
It preserves target-owned array interfaces/members, provisional cache behavior,
fixed-length/rank rules and generated visitor dispatch. `BoundNodeGenerator` now
has a Raven symbol-partial output mode in `4560ac0ed` so concrete symbol `Accept` methods
remain generated from the C# symbol model. Its six focused generator tests and CLI
output-ownership checks pass, and the required build script completed successfully.

The tuple-field projection draft passes four shared tests against emitted Raven;
the same tests plus adjacent C# tuple semantics pass nineteen cases. It preserves
projected names/types, underlying metadata, storage paths, location snapshots,
Symbol-API equality and visitor dispatch without changing C# behavior. It remains
included in the full project, with full-assembly validation still pending.

### Unary operator lookup port

Ported built-in unary lookup and its canonical-type provider contract directly to
Raven. All 31 shared C# contract cases pass against both implementations; six
additional existing compilation tests pass against C#. The Raven result uses an
isolated emitted slice with the existing port assembly for dependencies. Full
port-assembly validation remains pending after the currently running 42-node build.
No target defaults or operator promotion rules changed.

### Symbol base and tuple-field integration

`SymbolBase` and `SymbolMemberContainer` are integrated in `68969080b`, with four
shared C# registration tests. The tuple-field projection is now integrated as
well: four shared C# tests pass against the emitted Raven source; nineteen C#
tests pass including adjacent tuple semantics. Both retain their original symbol
identity and metadata contracts. These isolated runs use modern .NET and do not
establish native neoCLR execution. Full port-assembly validation remains pending
the next complete build, after the running 42-node build.

### Pointer-type symbol integration

The concrete pointer wrapper and lazy inherited-member resolution helper are now
part of the Raven project. All six shared C# contract tests pass against C# and
the isolated emitted Raven source, including derived-field precedence and name
filtering. Existing helper warnings remain. Full port-assembly validation is
pending the next build; target pointer capabilities and lowering are unchanged.

### Array-type symbol integration

`ArrayTypeSymbolImplementation` is now included in the Raven project. Its generated
visitor partial comes from the shared symbol model through `PortSymbolNode` and
the new MSBuild generation target. A target-only build confirms exactly one
generated partial is included. Seven shared tests pass against the emitted Raven
source; eleven C# tests pass including provider integration. Target-owned member
and interface policies, provisional cache behavior, and array rank/fixed-length
semantics are preserved. Full port-assembly validation remains pending.

The required `scripts/codex-build.sh` integration run completed successfully.

### Full integration follow-up

The 1,492-test Raven result covers the 42-node batch only. Unary lookup, symbol
base, pointer, tuple-field and array symbols were added after that build began.
A new full parity run is required for those additions; their isolated shared-test
results remain distinct from full-assembly evidence.

The follow-up full C# parity run passes all 1,480 tests, including newer symbol
and unary contracts. Its full Raven counterpart is running. Build validation also
found that outer MSBuild documentation opt-outs do not reach rvnc project
re-evaluation; fixing that handoff is the next build-workflow correction.

### Documentation opt-out handoff fixed

The ordinary compiler driver now accepts `--no-docs`; MSBuild forwards it when
both XML and Markdown outputs are disabled and records it in compiler state.
Five focused tests pass, covering default/configured project output suppression,
the existing project opt-out, and explicit-output conflicts in either order.
`SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completes successfully with no
documentation-generation messages. MSBuild evaluation also confirms that enabling
either format retains generation. This validates the modern .NET build path;
the separate experimental `rvnc neoclr` command was not changed or executed.

The newer full C# parity run passes 1,480 tests. Its full Raven counterpart remains
active and is distinct from the completed 1,492-test bound-node validation.

### Address/declaration integration

Integrated the address-type wrapper, address-of expression, local declaration,
variable declarator and their walker methods. Generated visitors cover all three
bound nodes; shared tests preserve storage/receiver traversal, fixed-address
initializers, out-argument flags, nullable owners and element-based equality.
Seven C# cases and all 100 cumulative isolated Raven cases pass on modern .NET.
Existing helper warnings remain. No native neoCLR execution is claimed.

The required build script also passes with `SKIP_RAVEN_DOCS=1`, without
documentation-generation messages.

### Binary operator service boundary

`BoundBinaryOperator` now depends on `BinaryOperatorServices`, with Compilation
providing the existing conversion, nullable-construction and target-owned Self
services. The corresponding Raven interface emits successfully. All 43 existing
operator/Self tests and three new delegation tests pass on modern .NET. Concrete
literal/nullable/error representation checks remain the next prerequisite before
translating binary lookup; no simplified compiler or target services were added.
See [binary operator services](binary-operator-services.md).

### Binary representation contracts

Removed binary lookup's concrete literal, nullable, and error symbol dependencies.
Six provider-based regressions fail before the change and pass afterward; the
combined operator/service/representation/Self suite passes all 52 C# tests. Existing
concrete types retain their semantics through their representation interfaces.
`OperatorFacts` is the remaining helper dependency before the binary lookup port.
The new representation tests remain C# and will be shared once that implementation
is translated. The running full Raven integration build predates these changes.

### Operator metadata facts port

Ported `OperatorFacts`, `OperatorArity`, and the readonly record struct
`UserDefinedOperatorInfo`. All 32 shared C# tests pass against the isolated Raven
implementation, covering metadata/arity mappings, checked declarations, failure
defaults, conversion/display helpers, and record equality, deconstruction, copying
and display. The C# suite plus adjacent parser coverage passes 39 tests.

One direct C# null guard required the documented Raven adaptation: a null check
does not narrow nullable-reference storage, so `if let` binds the non-null name
before record construction. No language behavior was changed. The helper and
shared tests are integrated; full port-assembly validation remains pending.
This removes the remaining helper dependency before binary-operator translation.

### Composite-cast grouping discovered during binary lookup translation

The direct binary lookup draft exposed a parser defect in
`value & ~(Flags.A | Flags.B)`: the grouped flags could become a union-type
cast and consume the next declaration or `if` statement. The existing
intersection-only disambiguation now covers both composite types and respects
statement-separating newlines. Both C# and Raven parsers carry the same fix;
same-line union/intersection casts remain accepted. This is shared syntax,
not a target mapping change; intersection type validity remains target-owned.

Three reduced tests failed before the fix. The C# parser/intersection suite
passes 91 tests, and 49 shared expression-parser tests pass against the emitted
Raven parser. The combined C# parser/operator/Self run passes 150 tests. The
isolated Raven harness grants its C# test assembly friend access on an artifact
copy of the existing Raven dependency, without altering production metadata or
method bodies. Logs: `artifacts/compiler-port/composite-cast/` and
`artifacts/compiler-port/binary-operator/parser-*.log`.
The already-running full Raven integration build predates this fix and cannot
validate it. No RavenDoc generation or native neoCLR execution was performed.

### Complete binary operator lookup translation

`BoundTree/BoundBinaryOperator.rvn` now translates the entire C# lookup class,
its 40 methods, and flags enum. The immutable descriptor remains a reference
object. Candidate order, numeric promotion, nullable lifting, pointer/enum
operators, constrained interfaces and type parameters, user-defined conversion
checks, and runtime Self projection remain intact. Compilation-owned services
stay behind `BinaryOperatorServices`; no compiler service is stubbed.

Readonly Raven parameters use mutable local copies where C# reassigns parameters.
Nullable accesses are explicitly bound or unwrapped after their guards. C#
statement switches retain their no-op default behavior in Raven matches.
The flags grouping exposed and led to the separately committed composite-cast
parser fix. No target-specific policy changed; .NET remains the default.

The focused C# operator/service/Self suite passes all 73 tests.
All 27 shared C# representation/operator tests pass against the emitted Raven
lookup, including real translated symbol helper partials. They are linked into
both parity projects. The cases include user-defined candidates accepting only
implicit standard conversions, duplicate candidate suppression, numeric type
parameter constraints, and runtime Self projection through a recording provider.
The provider fixtures prove service contracts, not native neoCLR execution.
Logs and the isolated harness are under `artifacts/compiler-port/binary-operator/`.
Full Raven integration of this new slice is pending: the running symbol-integration
build started before this port and before its parser fix. No RavenDoc was run.

### Unary and binary bound expression nodes

The Raven port now includes `BoundUnaryExpression`, `BoundBinaryExpression`,
and their walker overrides. Both preserve the lookup descriptor and operand
identities; binary nodes forward its result type and selected method, while
unary nodes retain the null symbol contract. Generated visitor dispatch and
`Update` methods are included through `PortBoundNode` registration. The C#
implementation is unchanged.

Five shared C# tests pass against each implementation, exercising descriptor and
operand preservation, unary promotion, nested operand traversal order, identity
reuse/replacement through `Update`, and generic visitor dispatch. The cumulative
isolated Raven bound-node suite passes all 105 tests. The required
`SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completes successfully; no documentation
output was generated. Evidence: `artifacts/compiler-port/operator-expressions/`
and `artifacts/compiler-port/combined-operator-tests/tests.log`.

The older symbol integration run has completed: 1,546 passed and three failed.
Its compiler source snapshot preceded the composite-cast fix, while the test
build picked up the three newer parser regressions. Those exact failures are
fixed and pass in the separately emitted Raven parser. This mixed-snapshot run
is not a green full integration result. A fresh run must include the committed
parser fix, binary lookup, and operator-expression nodes together.

### Nullable foundations for invocation expressions

The complete `NullableTypeSymbol`, `TypeSymbolNullabilityExtensions` (including
`NullableAbiProjection`), and `NullableMetadataFacts` implementations are now
translated. `GetAbsoluteBaseType` is also ported as a shared symbol extension.
The C# wrapper now derives directly from `SymbolBase`: it is a type-use annotation,
not a source declaration, and it always has empty declaration references. Explicit
containing-assembly/module overrides retain the former namespace-owned behavior.
No source attribute binder, factory, or metadata interpretation is stubbed.

The initial C# baseline passed 108 relevant tests; the final suite passes 128.
Twenty new shared contract tests
pass against the emitted Raven implementation, covering transform identity,
substitution/ABI preservation, ownership, metadata attributes and their precedence,
base-type traversal, default values, and null argument checks. These tests are
linked into both parity projects. The isolated harness grants C# tests friend
access on an artifact-only dependency copy; production metadata is unchanged.
Evidence lives in `artifacts/compiler-port/nullable-foundations/`.

Porting also exposed Raven's lack of C#'s constant-zero-to-enum conversion. The
current enum spec requires explicit integer-to-enum casts; the policy question
has been reported to the author. Both sources use the equivalent named constraint
`None` member for these two flag checks. No enum conversion rule is silently
changed by this slice. Modern .NET tests include neoCLR metadata fixtures but do
not establish native neoCLR execution. No RavenDoc generation was run.

### Invocation expressions and traversal

`BoundInvocationExpression` is translated with its metadata-interpreted return
type, selected method, argument sequence, optional receivers, receiver-address
requirement, and conditional-omission flag. Its walker visits a shared ordinary/
extension receiver once, then arguments in order. Generated visitor and update
support is registered through the port project.

The new shared display test exposed a C# `NullReferenceException` when a method
has no containing type and the invocation has no receiver. Both implementations
now print the method without an owner prefix. Existing owned-method display is
preserved. This is a local robustness fix, not a change to invocation binding.

Seven invocation contract tests pass against Raven; the focused C# invocation,
callable, and nullable suite passes 33 tests. The cumulative isolated Raven bound
suite passes 112 tests, including the real nullable helpers and existing operator
lookup. Tests also lock reference-preserving updates and call flags. Logs are in
`artifacts/compiler-port/invocation-expressions/` and
`artifacts/compiler-port/combined-invocation-tests/tests.log`.
The required `SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completes successfully
without generating documentation.
Full integration of this slice remains pending; the active operator-integration
run predates the nullable and invocation ports. Validation executes on modern
.NET and does not establish native neoCLR execution.

### By-reference wrapper and value semantics

`RefTypeSymbol` is now translated. Like the nullable wrapper, it derives from
`SymbolBase` rather than source-declaration binding; namespace-owned assembly and
module information remains explicit. A detached element is accepted, while a
null element is rejected before dereferencing it. Member lookup/forwarding and
by-reference display remain intact.

The port exposed recursive visitor re-entry and an equality/hash mismatch. Both
sources now dispatch acceptance directly to `DefaultVisit` and hash elements with
the same symbol comparer used for equality. Typed `IEquatable<RefTypeSymbol>` and
`==`/`!=` complete the wrapper's explicit value contract while retaining class
representation and its specialized symbol base/display.

The initial C# area baseline passed 90 tests. Five of six initial new tests
failed; recursive visitor testing uses a guarded re-entry detector so the test
host does not overflow its stack. All seven final shared tests pass against
Raven, and the C# focused/adjacent suite passes 97 tests. The targeted compiler
build succeeds. Evidence: `artifacts/compiler-port/ref-type/`. No generators or
RavenDoc were run, and no native runtime execution is claimed. Full integration
of this slice remains pending behind the current operator-integration run.

### Literal type wrapper

The complete `LiteralTypeSymbol` implementation is translated. Its C# constructor
now takes the assembly owner that it previously obtained from `Compilation`, and
the sole production construction site passes that assembly explicitly. The wrapper
uses `SymbolBase` without source-declaration binding. Both versions annotate the
constant as intentionally nullable and implement typed/object value equality,
matching hashing, and equality operators while preserving class representation.

The targeted C# baseline passed 84 conversion/display tests. Ten shared contract
tests pass against the emitted Raven class, covering string/char/bool/number/null
display, owner and underlying facts, nullable metadata shape, equality/hash sets,
member forwarding and visitor dispatch. The final C# focused/adjacent suite passes
94 tests; the targeted compiler build succeeds. Tests are linked into both parity
projects. Evidence: `artifacts/compiler-port/literal-type/`. No generators,
RavenDoc generation, or native target execution were used. Full integration of
this slice is still pending behind the active operator-integration run.


## Attribute usage validation

`AttributeUsageHelper` is translated in full: default/explicit targets, inherited
usage and cycle protection, duplicate tracking, caller/conditional validation,
namespace-container attribute grouping and target diagnostic formatting. An
internal `AttributeValidationServices` contract keeps primary-constructor and
namespace-container identity and source-bound attribute retrieval owned by
Compilation. The helper accepts the caller's diagnostic bag directly; unused
SemanticModel overloads are removed. Both implementations use a readonly record
struct for the usage data object and explicitly handle a missing syntax tree.

Fourteen shared C# contracts pass against the emitted Raven helper, including
inherited and overriding usage, cycles, duplicates, primary constructors,
namespace containers and multi-target diagnostic formatting. The latter executes
the span-based formatter and was not replaced with a port workaround. The port
uses an explicit zero-to-enum cast in accordance with the current enum spec.
Two separate bootstrap fixes unlocked this slice: type-qualified instance members
in nameof, and return-reference mutability independent of readonly receivers.

Evidence: `artifacts/compiler-port/attribute-usage/`. The standalone Raven harness
compiles the production caller/conditional/usage sources together against the
preserved ported compiler reference and runs the same C# test file. Full integrated
parity for this slice remains pending beyond snapshot `9fd8a2bbf`. Validation is
on modern .NET; no native neoCLR execution or RavenDoc generation is claimed.

Final attribute-usage validation: 121 focused C# tests and all 1,953 current C#
parity tests pass; all 14 shared usage contracts pass against Raven. The core
build passes for net10.0 and net11.0. The ref-indexer fix separately passed 11
runtime/semantic cases after four new pre-fix failures.


## Source attribute declaration routing

SourceSymbol's complete attribute-list selection and owner-filtering rules now
live in `SourceAttributeDeclarationFacts`, translated to Raven alongside an
immutable readonly record context. Concrete source-symbol classification remains
in SourceSymbol; declaration binding, diagnostics and caches remain there. This
is a dependency slice toward the full source-symbol port, not a substitute for it.
Both implementations use matching declaration-pattern dispatch and preserve
primary-constructor, namespace-container, assembly/module and backing-field rules.

Validation: both core frameworks build; 67 focused C# tests pass, and the same
nine new shared contracts pass against Raven. Porting exposed multiline match-arm
chain parsing, fixed separately in both parsers with six shared regression tests.
The production Raven routing source retains the multiline chains and emits
successfully with that fix. Evidence: `artifacts/compiler-port/attribute-routing/`.
No RavenDoc generation or native neoCLR execution is claimed. The running full
integration build at `e3a34c458` predates this routing slice and parser fix.

The current full C# parity suite passes all 1,968 tests after registering both
the routing and match-arm parser contracts.


## SourceSymbol lifecycle

The source-symbol base is ported to Raven: documentation construction/merging,
attribute binding and validation caches, duplicate-location suppression,
declaration ordering, marker attributes and AddDeclaration invalidation. Its
compilation-owned `SourceDeclarationServices` handles real binder/model operations
and classifies source-specific ownership. SourceAssemblySymbol supplies the
service; no binder or compilation stub is introduced. Existing C# protected
Compilation/SemanticModel compatibility helpers stay in a separate partial for
unported subclasses. The equivalent compiler-independent behavior lives in Raven.

Both sources reuse the marker factory for RequiredMemberAttribute, removing
obsolete commented-out guards without changing nullable results. Deferred neoCLR
source-core attributes remain unavailable until source declarations complete and
are then rebound; the shared tests model this lifecycle without claiming native
runtime execution.

The 430-test attribute/required-member/documentation baseline and post-change suite
pass. Nine shared C# lifecycle contracts pass against the Raven implementation,
covering caching, pre-validation reuse, deferral, declaration order/invalidation,
duplicate locations, unresolved syntax, merged documentation and marker factories.
The generator's abstract-partial defect was fixed separately; the required build
script completes. Evidence: `artifacts/compiler-port/source-symbol/`. Full Raven
integration for this slice remains pending; the current integration snapshot
`e3a34c458` predates it. No RavenDoc site generation was run.

Final SourceSymbol validation also passes all 1,977 current C# parity tests.
The same nine lifecycle tests pass against the final emitted Raven source.


## Local, parameter and label source symbols

`SourceLocalSymbol`, `SourceFunctionValueSymbol`, `SourceParameterSymbol` and
`LabelSymbolImplementation` are translated directly. Locals retain identity,
constant/mutable/scoped/implicit flags and ownership; function values retain their
target method. Parameters retain ref-like scope inference, explicit null defaults,
macro roles, declaration patterns and compiler-generated attributes for implicit
names. Labels retain metadata names and visitor dispatch. Constructors preserve
the C# parameter names. These symbols keep reference identity rather than becoming
records, because separate declarations must remain distinct.

The port registers locals, parameters and labels with the existing Raven symbol
partial generator; function-value locals inherit local dispatch. A metadata
contract caught and corrected a translation error: C# sealed leaves map to plain
Raven classes, while extensible C# classes need `open`. No Raven language change
was needed. Fourteen shared contracts pass against the emitted Raven sources and
generated visitors. The pre-change adjacent baseline passed 194 C# tests.
Evidence: `artifacts/compiler-port/source-values/`. Native neoCLR execution and
RavenDoc site generation are not claimed; full Raven integration for this slice
remains pending beyond the running `e3a34c458` snapshot.

Final local/parameter/label validation passes 208 focused C# tests, all 1,991
current C# parity tests and the same 14 shared tests against Raven. The required
`SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completes successfully.


## Source fields, properties and events

The complete SourceFieldSymbol, SourcePropertySymbol and SourceEventSymbol classes
are translated, retaining declaration identity, accessor/backing-field associations,
required/partial/extension state and visitor contracts. Field and property visitors
use the existing dual-output generator. Debugger attribute metadata lookup uses
the existing declaration-service boundary. Ten shared C# tests pass against the
emitted Raven sources, including corrections to visitor dispatch, enum constants
and augmented attribute cache invalidation in both implementations.

Evidence: `artifacts/compiler-port/source-members/`. This is focused modern .NET
validation; full Raven integration beyond the running `e3a34c458` snapshot and
native neoCLR execution are not claimed. RavenDoc generation is not run.

The final focused C# run passes 40 tests; the complete current C# parity
manifest passes 2,001. The Raven harness uses an identical copy of the ten-case
C# source-member suite. The generator-aware build is tracked separately in
`source-members/required-build.log`.

The required `SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completed successfully
with zero errors (four Raven.Core MapEntry initialization warnings).


## Source type parameters and reference-type constraint traversal

SourceTypeParameterSymbol and TypeParameterFacts now have direct Raven translations.
They preserve owner/ordinal/variance identity, unresolved versus resolved-empty
constraint state, cycle-safe reference-type inference, interface deduplication,
inherited interface expansion and function-contract member lookup. The latter
uses SourceDeclarationServices; Compilation still owns target policy and the
structural-function member cache. No native policy is copied into source symbols.

The initial adjacent baseline passed 82 tests. Shared contracts exercise ownership,
constraint flags and cycles, interfaces, detached members and positive declaration-
service lookup. Evidence: `artifacts/compiler-port/source-type-parameters/`.
Initial fixture failures were corrected to supply complete metadata doubles and
respect existing owner/name/ordinal symbol equality; they did not justify changing
language semantics. The Raven translation imports the parent namespace explicitly
for its nullability extension methods.

The older `e3a34c458` full-integration process ended with exit code 1 without
a compiler diagnostic in `usage-integration/raven-build.log`; its test phase did
not run. It is not counted as a successful integration checkpoint.

Final validation: nine identical C# contracts pass against the emitted Raven
slice, 91 adjacent C# tests pass, and the complete C# parity manifest passes
2,010 tests. The targeted compiler build passes for net10.0 and net11.0. No
syntax/model/generator input changed, so a solution regeneration was not required.
Native neoCLR execution and RavenDoc generation are not claimed.


## Container lookup prerequisites

ModuleNamespaceResolver and TypeLookupUtilities are translated ahead of the
assembly/module/namespace bundle. Module lookup preserves global projection,
qualified traversal and strict module ownership. Type selection preserves
deduplication, arity selection, ambiguity and the preference for exactly one
source declaration. An internal SourceNamedTypeIdentity marker replaces the
concrete SourceNamedTypeSymbol check; the C# declaration implements it and the
future Raven declaration will do likewise. It is not a public symbol API.

Raven intentionally does not narrow nullable storage through NotNullWhen (see
`docs/lang/nullability.md`). Namespace metadata names can be null, so both
implementations explicitly reject null before testing length; Raven uses a
required `let ... else` capture. Null and empty metadata names are covered.
Evidence is retained in `artifacts/compiler-port/source-containers/`.

Lookup-helper validation passes six shared tests against Raven, 48 focused C#
tests and all 2,016 current C# parity tests. The targeted compiler build succeeds
for net10.0 and net11.0. Full integration for these helpers is not yet claimed;
the running `bd5510ea3` snapshot predates them. Native neoCLR execution and
RavenDoc generation were not performed.


## Merged namespaces

The complete MergedNamespaceSymbol is translated to Raven, retaining recursive
flattening, inferred/explicit parents, namespace member grouping, ordinary member
deduplication, source-first type lookup, documentation merging, extension-provider
aggregation and metadata/debugger names. Its readonly construction-state record
and constructor delegation mirror the C# implementation. Visitor methods continue
to come from the shared symbol generator, now registered for this Raven class.

Six shared C# contracts pass against the emitted Raven implementation and generated
visitor partial. They cover constructor failures, nested merges, member grouping,
parent/module facts, type selection, extension order, documentation and visitor
dispatch. The initial 30-test C# baseline and final 36-test focused run pass.
The test double explicitly supplies identity equality, as required by the ordinary
HashSet used for member deduplication. No language behavior change was required.
Evidence: `artifacts/compiler-port/merged-namespace/`. The running full integration
snapshot `bd5510ea3` predates this slice; focused .NET validation does not establish
native neoCLR execution. RavenDoc generation is not run.

The complete current C# parity manifest passes 2,022 tests. The required
generator-aware build completed successfully, with zero errors and four Raven.Core
MapEntry initialization warnings. Evidence: `merged-namespace/required-build.log`.


## Source assemblies, modules and namespaces

SourceAssemblySymbol, SourceModuleSymbol and SourceNamespaceSymbol are translated
as a dependency bundle with generated visitor partials. Their services retain
compilation-owned declaration completion, suppression policy, target namespace
semantics, optimization/operator contracts and referenced metadata lookup. A C#
partial retains Compilation access for unported consumers, keeping the Raven
container implementation independent of that large dependency. Source symbol
identity, locked member snapshots, lazy global namespaces, namespace/type
backtracking and nested generic metadata names are preserved.

The initial 42-test C# baseline and the same post-boundary suite pass. Six initial
shared contracts pass against C# and emitted Raven. An added regression confirms
that referenced lookup previously enumerated twice (Any followed by FirstOrDefault);
both sources now select the first non-null result in one enumeration. The test
retains local-before-reference behavior and checks provider call count.

Raven requires local initializers under its existing diagnostics, so the temporary
immutable-array local receives an explicit default in both sources before the
locked assignment. The standalone harness includes the existing optimization-
provider contract rather than relying on its older reference snapshot. Evidence:
`artifacts/compiler-port/source-container-symbols/`; baseline evidence also lives
in `source-containers/container-baseline.log`. Full integration of this bundle and
native neoCLR execution remain unverified. RavenDoc generation is not run.

Final container validation passes six shared contracts against emitted Raven,
48 focused C# tests and all 2,028 current C# parity tests. The duplicate-lookup
regression fails before the correction (two calls) and passes afterward (one).
The generator-aware build remains tracked in `source-container-symbols/required-build.log`.

The required `SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` completes successfully
with zero errors and four Raven.Core MapEntry initialization warnings.


## Substituted named-type parameters

The complete SubstitutedNamedTypeParameterSymbol is translated as the first
component of constructed generic types. It preserves declaration ownership,
forwarded metadata/members, substituted constraints, base type and interface
caches. Two shared regressions exposed C# defects: interface builders used
MoveToImmutable without count/capacity equality, and IsReferenceType ignored
substituted class constraints. Both maintained implementations now use ToImmutable
and TypeParameterFacts over the substituted parameter.

The generic baseline passed 45 C# tests, and the expanded adjacent run passed 64.
Both new contracts fail before the fixes and pass against emitted Raven after
them. Porting also exposed the separately committed arrow-body diagnostic fix:
assignment expressions intentionally yield unit, so both getters assign their
cache and then return it explicitly. Evidence is under
`artifacts/compiler-port/constructed-types/`, including `parameter-before.log`,
`parameter-after.log`, and `parameter/raven-final.log`. Full Raven integration
and native neoCLR execution for this slice remain unverified.

The complete C# parity manifest passes 2,030 tests. The targeted compiler
build succeeds for net10.0 and net11.0; no syntax or generator configuration
changed for the substituted-parameter slice. RavenDoc generation was not run.


## Constructed-type source declaration boundary

The next generic port removes concrete source class checks from constructed types.
SourceNamedTypeIdentity now carries extension receiver/owner facts and mutable
member-shape state in both source languages. SourceNamedTypeSymbol implements
those facts; SourceUnionSymbol and SourceUnionCaseTypeSymbol override the mutable
shape flag. Constructed cache eligibility uses the existing declaration-service
provider for source completion. This preserves behavior without requiring the
unported named-type implementation inside the upcoming Raven substitution family.

The 66-test generic/union baseline and post-change run pass. Provider-driven
member refresh/cache tests and real source union/case classification are validated
separately under `artifacts/compiler-port/constructed-types/boundary-*.log`. This
is an internal bootstrap boundary; native runtime execution is not claimed.

Boundary validation passes all three new declaration/cache contracts and the
66-test adjacent suite. The updated Raven identity contract emits successfully
and retains all six shared lookup contracts against Raven. Evidence:
`boundary-contracts-final.log`, `boundary-after.log`, `identity-emit.log`, and
`identity-raven.log`. This does not yet validate the full constructed-type Raven
implementation, which remains to be translated.


## Structural union and intersection construction

CompositionTypeBounds, StructuralUnionTypeSymbolImplementation and
IntersectionTypeSymbolImplementation are translated directly for the generic
substitution dependency chain. The port preserves flattening, deduplication,
single-constituent collapse, admissible bounds, nominal subtype reduction,
cycle-safe base traversal, interface/member collection, ambiguity and visitor
dispatch. Unions retain nominal alternatives rather than reducing supertypes.
The Raven local named `union` uses the existing escaped-identifier syntax.
No language semantics or target capability changed.

The initial baseline passes 31 C# tests and the final focused run passes 37.
All six new C# construction contracts pass against the emitted Raven sources.
Intersection cases are marked Target=NeoCLR because intersection types remain
neoCLR-exclusive, even though these compiler contract tests execute on .NET.
No native execution or full integration of this slice is claimed. Evidence:
`artifacts/compiler-port/composition-types/`. RavenDoc generation is not run.

The complete current C# parity manifest passes 2,036 tests. The standalone
Raven compiler emission succeeds without diagnostics for these three production
sources. No C# implementation, syntax model or generator configuration changed.


## Structural tuple symbols

StructuralTupleTypeSymbol is translated directly, including its nested field
primary constructor, named-element storage aliases, immutable member snapshot,
empty-tuple behavior and visitor dispatch. Explicit LINQ type arguments preserve
the C# projection to FieldSymbol and Symbol collections. Raven's escaped
`@field` identifier avoids the existing property-backing-field keyword. No
language semantics or target defaults changed. Tuple storage layout and the
nominal tuple implementation remain next in the substitution dependency chain.

The focused baseline passes 27 C# tests; the final run passes 29. Both new shared
C# contract tests pass against the emitted production Raven implementation, which
compiles without diagnostics. Tests are marked Target=NeoCLR for the native tuple
representation, but execute as compiler contracts on .NET; native execution is
not claimed. Evidence: `artifacts/compiler-port/structural-tuples/`. The older
full integration build remains separate and does not validate this new slice.
RavenDoc generation is not run.

The current complete C# parity manifest passes 2,038 tests. C# whitespace
formatting and `git diff --check` pass. The nominal tuple implementation inherits
PESymbol, whose PE assembly/module and external-documentation dependencies still
need a complete port or an explicit shared boundary before that implementation
can join the Raven project.

## Nominal tuple projection and storage layout

TupleTypeSymbolImplementation and TupleStorageLayout are translated, including
wide tuple construction, nested Rest paths, malformed-layout rejection, field
projection and generated tuple visitors. The C# tuple projection now derives
from SymbolBase rather than PESymbol: inspection established that it uses no PE
loading helpers and is not a supported external-documentation identity. Explicit
assembly/module forwarding preserves its prior ownership behavior. The nullable
owner passed by Project is now annotated in both sources instead of suppressed.
This removes the accidental PE dependency identified in the preceding slice.

Raven uses a mutable traversal local because ordinary function parameters are
read-only. Required captures use `let ... else`; branch-local captures use
`if let`. Slot retains readonly record-struct value semantics. No language rule,
target default or native tuple representation changes. Generator output is
preserved and the nominal tuple visitor partial is registered for Raven output.

Evidence is under `artifacts/compiler-port/tuple-storage/`: 67 pre-change C#
tests pass; production Raven emission has no diagnostics and all six shared C#
storage contracts pass against it. The first contract runs exposed two fixture
mistakes (the visitor must override VisitTupleType, and malformed nominal tails
must supply ConstructedFrom); both were corrected equally for both runs.

Final validation passes 73 focused C# tests, all six shared contracts against
Raven and 2,044 tests in the complete C# parity manifest. The required
`SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` succeeds with the four existing
Raven.Core MapEntry initialization warnings (two per framework). C# whitespace
formatting and diff checks pass. The older full Raven integration process is
still live; it predates this slice and is not evidence for this tuple port.

## Generic substitution rules

TypeSubstitution is now translated in full after removing its forwarding-only
ReanchorNested method. Its four C# callers invoke the existing constructed-type
factory directly, removing the helper-to-concrete-construction dependency. The
port uses the already translated identity contract, composition factories and
both tuple representations. Required captures use let/else, branch-local
captures use if let, and plain is remains a pattern test.

The failed equivalent-parameter lookup output is intentionally nullable in both
sources with NotNullWhen(true). Raven does not infer null-flow from that
annotation; no workaround or change to that deliberate rule was introduced.
Nominal tuple storage retains its existing non-null assertion.

Validation: 35 baseline tests pass; 41 focused tests pass after the initial six
new contracts. A seventh nominal tuple reconstruction/fallback contract then
passes in both implementations as part of all seven shared Raven cases and the
complete 2,051-test C# parity manifest. The core builds for net10.0 and net11.0.
Raven emission succeeds with three unnecessary-cast informational diagnostics
and one RAV0403 notice for the retained nominal-storage assertion. C# whitespace
formatting, shared test-copy comparison and diff checks pass. Evidence:
`artifacts/compiler-port/type-substitution/`. No RavenDoc generation or native
neoCLR execution is claimed. The older full integration process remains live;
its frozen snapshot does not cover this slice.

ConstructedNamedTypeSymbol and its dependent member wrappers remain the next
major translation group; the substitution-rule prerequisites are now available.

## Callable substitution boundary and return projections

Inspection of the constructed-type group found another concrete dependency:
StructuralFunctionTypeSymbol creates source methods, which still depend on
unported binding/declaration machinery. StructuralFunctionSubstitution now
exposes callable reconstruction through an internal contract implemented by the
existing source-backed callable. Constructed named types and methods use it,
and their parameter projections use the existing callable identity facts.
This removes the dependency without replacing the callable implementation or
inventing a partial source-method port.

FunctionReturnTypeSymbolImplementation is translated in full. Both sources use
callable identity for result projection, retaining unchanged identity,
replacement operands, void-to-unit mapping and symbol/visitor behavior. The
new contract has matching C# and Raven definitions. Full structural function
construction and source methods remain to be ported.

Validation passes the 36-test baseline, 40 final focused C# tests, three shared
projection tests against emitted production Raven sources, and 2,054 cases in
the C# parity manifest. A separate C# integration test verifies the real callable
contract reconstructs Invoke parameters and return type without mutating its
original. The core builds for net10.0 and net11.0; Raven emission succeeds
without diagnostics. Formatting and diff checks pass. Evidence:
`artifacts/compiler-port/function-substitution/`. No RavenDoc generation or
native runtime execution is claimed.

The older full integration process for snapshot bd5510ea3 has terminated with
exit code 1 before the test phase. Its log ends at Raven CoreCompile without a
compiler diagnostic; the process is no longer live and no new matching crash
report was found. This is an unsuccessful integration attempt, not a pass.
Its cause remains undetermined, and its frozen snapshot predates these slices.

## Formatter stabilization during constructed-type translation

The large translation exposed both an ancestor-scan performance issue and
incorrect formatting of property patterns, interpolation and out discards.
Both normalizers now stop last-token ancestor discovery once a later token is
found, distinguish pattern braces from block braces, preserve interpolation
trivia, and keep out/_ separated. Ordinary pattern spacing remains unchanged;
the parity suite caught and locked that compatibility requirement.

Validation: 13 baseline normalizer tests, 39 final normalizer/parameter-pattern
C# tests, five shared formatter contracts against Raven and 2,059 C# parity
cases pass. Core builds pass for net10.0 and net11.0. The guarded formatting
probe verifies identical token text and descendant-node kinds for all nine new
constructed-type files. The largest formats in approximately 0.4 seconds,
compared with the original sampled run stopped after roughly two minutes.
Evidence: `artifacts/compiler-port/normalizer-boundary/` and the constructed-group
formatter stack/verification logs. This is a separate stabilization commit;
the constructed-type translation itself remains uncommitted at this point.

## Constructed named types, methods and member wrappers

Translated ConstructedNamedTypeSymbol and ConstructedMethodSymbol together with
SubstitutedEventSymbol, SubstitutedFieldSymbol, SubstitutedMethodSymbol,
SubstitutedMethodTypeParameterSymbol, SubstitutedParameterSymbol,
SubstitutedPropertySymbol and TypeParameterSubstitutionComparer. The original
C# implementations remain alongside the Raven versions. The group retains
generic substitution, nested owner reanchoring, constraints, explicit interface
projections, tuple/callable/composition handling and declaration-aware caches.

Raven lazy assignments use separate assignment and result expressions because
assignment yields unit. Required captures use let/else and simple branch-local
captures use if let; compound pattern conditions remain where they express the
short-circuit intent clearly. Private state remains explicit. Formatting uses
same-line braces and declaration spacing; cosmetic polishing was checked for
identical token text and syntax-node structure before the final capture pass.
The retained nested readonly record struct preserves its value semantics.

Seven shared C# contracts exercise construction, unchanged identity, member
projections, nested owners, method arity and parameter substitution, arrays and
references, and stable versus mutable declaration caches. The two cache cases
were moved from the source-declaration fixture rather than duplicated. Its
real-compilation union/case test remains in the C# integration suite.

Validation: 41 baseline tests, 46 final focused C# tests and the complete
2,066-test C# parity manifest pass. All seven shared contracts pass against the
emitted production Raven group, including a fresh emission and run after the
final if-let changes. Emission retains nullable-assertion warnings and existing
unnecessary-cast informational diagnostics, with no errors. C# whitespace
formatting, shared test-copy comparison and diff checks pass. Evidence lives in
`artifacts/compiler-port/constructed-group/`, including `emit-capture-final.log`
and `raven-capture-final.log`. No RavenDoc generation or native execution is
claimed. The older full integration process for snapshot 948d45910 is still
live and does not cover this group.

The next dependency group is source methods and source named types. Source
methods still hold closure/state-machine symbols and bind return attributes
through Compilation/Binder; inspect those boundaries before translating them.
StructuralFunctionTypeSymbol then needs the actual source-method implementation
for its Invoke member, not a reduced substitute.

## Source-method return-attribute boundary and port

SourceMethodAttributeFacts now owns the existing return-attribute selection and
validation algorithm in both C# and Raven. SourceMethodSymbol delegates to it
using its declaration services; direct binder access is removed from this path.
The existing Compilation service binds the resolved current syntax. No service
contract expansion or change to cache ownership is required. Source methods
themselves still need translation, including closure and state-machine ownership.

Six shared C# tests cover method/function return lists followed by return-clause
attributes, exclusion of ordinary method annotations, absent services/declarations,
unresolved declarations, failed binding and duplicates across declarations.
Validation passes 63 baseline tests, 69 final focused C# cases, all six cases
against emitted production Raven, and the complete 2,072-test C# parity manifest.
Core builds pass for net10.0 and net11.0. Emission succeeds with existing
nullable-assertion warnings in dependencies. Formatting and diff checks pass.
Evidence: `artifacts/compiler-port/source-method-attributes/`. No RavenDoc
generation or native neoCLR execution is claimed.

The older full integration run for snapshot 948d45910 terminated with exit 1
after approximately 34 minutes. This time it produced actionable diagnostics:
SyntaxNodeReflectionExtensions.NodeProperties SlotCount and Properties both use
expression-bodied null-coalescing assignments, which yield unit in Raven. Both
report RAV1503; the full test phase did not run. The next stabilization slice
will separate assignment from the getter result and test the lazy caches.

## Stabilization: syntax-reflection lazy getter results

The failed full integration build was reduced to the production
SyntaxNodeReflectionExtensions Raven source. Before the fix, both NodeProperties
cache getters report RAV1503 because their null-coalescing assignment bodies
yield unit. Separating assignment from the result restores the intended C#
behavior without changing Raven semantics or the already-correct C# getters.
A search found no remaining same-line arrow/null-coalescing-assignment getters
in the Raven compiler sources. The porting procedure now calls out this check.

The three existing reflection contracts pass at baseline. Three additional
shared cases cover cold access in both orders, single lazy materialization,
cache identity, slot lookup and an empty cache. Calls in the shared fixture use
the named static class so the isolated harness selects the emitted Raven
implementation rather than extension methods from its reference assembly.
The complete 2,075-test C# parity manifest passes. The reduced production Raven
source emits successfully after the fix, and all six shared reflection cases
pass against it. C# whitespace formatting and diff checks pass. No native
execution or RavenDoc generation is claimed. Full integration still requires a
fresh run containing this correction. Evidence lives in
`artifacts/compiler-port/syntax-reflection-cache/`.

## Source named-type dependency boundary

Source methods and synthesized state machines depend on source named types, so
source named types are the next complete translation group. This prerequisite
removes their direct Compilation and concrete SourceMethodSymbol dependencies.
SourceTypeDeclarationServices owns completion, special-type mapping and array
shape lookup; Compilation.SourceTypes retains the existing runtime policy.
SourceMethodDeclarationIdentity supplies the signature-placeholder replacement
fact. Both contracts have matching Raven definitions. The base-type constructor
now annotates its intentionally absent base as nullable.

Validation passes 48 baseline tests and 89 final focused C# cases, including
four new provider contracts and the adjacent RuntimeIterationContract suite.
The new cases cover special classification, primary-constructor completion,
array readiness and configured shape forwarding. All 2,075 C# parity cases
pass. C# whitespace formatting and diff checks pass. Core builds pass for
net10.0 and net11.0. The Raven contract definitions emit successfully with the existing
declaration-service dependencies; this is not a claim that SourceNamedTypeSymbol
has been ported or that its new tests have run against Raven. They will join
shared parity with that translation. Evidence:
`artifacts/compiler-port/source-type-boundary/`. No RavenDoc generation or
native runtime execution is claimed. The integration run at snapshot 18546d429
is still running and predates this boundary.

## Stabilization: explicit interface property identity

The source named-type translation exposed RAV0111 for an ordinary property and
an explicit interface projection with the same name. Property duplicate checks
now include their qualified metadata names. Three reduced cases fail before
the fix and all 57 focused explicit/abstract/partial/property declaration tests
pass afterward; duplicate qualified identities remain errors. The core builds
for net10.0 and net11.0. This is a separate shared-binder fix; the binder itself
is not yet translated, and the source named-type port remains in progress.
Evidence: `artifacts/compiler-port/explicit-property-identity/`.

## Complete source named-type port

SourceNamedTypeSymbol and SourceNamedTypeSymbol.Arrays are now maintained in
Raven alongside the complete C# originals. The translation retains both
constructors, member locking and identity, duplicate replacement, generic
construction, provisional interface closures, declaration modifiers, record and
deconstruction properties, sealed-hierarchy state, attributes and configured
array projections. The preceding declaration-service contracts own compilation
access. Named-type Accept methods remain generator-owned and are registered in
the Raven project.

The remaining generated-main dependency is replaced in both codebases by
SynthesizedEntryPointMethod, implemented by the existing generated entry point.
The entry-point name constant moves to a matching Name partial; full signature
selection remains unported. Synthesized union helper constants are translated.
No source-method or state-machine implementation is replaced by a reduced stub.

Nine shared C# cases now run against the emitted production Raven group: the
four preceding declaration-service cases plus generic construction/arity, member
identity/order/removal, interface diamond/cache invalidation, signature-placeholder
replacement and source/generated Main separation. The interface test double
initially omitted identity properties requested by SymbolEqualityComparer; the
same completed fixture is used in both implementations. This was a fixture issue,
not a compiler change. The actual explicit-property duplicate-check defect was
reduced, tested and committed separately as 6f0bfd7f1.

Validation reuses the preceding verified 89-test C# boundary baseline. All 120
final focused C# cases, nine shared Raven cases and the complete 2,084-test C#
parity manifest pass. SKIP_RAVEN_DOCS=1 scripts/codex-build.sh passes after the
visitor registration, retaining four existing Raven.Core MapEntry warnings.
Final Raven emission succeeds with nullable-assertion warnings and unnecessary
cast information, without private-setter warnings. Guarded normalization and
final spacing checks preserve token text and syntax-node structure; C# whitespace
formatting and diff checks pass. Evidence: `artifacts/compiler-port/source-named-type/`.

No native neoCLR execution or RavenDoc generation is claimed. The full integration
run for snapshot 18546d429 remains live and predates this group. Source methods
and their synthesized closure/iterator/async dependencies remain the next major
translation group; the source named-type prerequisite is now available.

## Async-iterator cancellation selection prerequisite

Inspection confirms that SourceMethodSymbol, SourceLambdaSymbol and their
synthesized iterator/async state-machine types form a larger dependency group.
AsyncIteratorCancellationUtilities is now translated completely in preparation
for that group. Its concrete Compilation parameters become the existing
AttributeValidationServices contract, preserving canonical type lookup, selection
order, unique-candidate requirements, eligibility and attribute/syntax handling.
The nullable namespace traversal local is explicit in both sources.

Fifteen shared C# contracts cover ordered token/candidate filtering, zero/one/two
candidates, non-eligible methods, missing-attribute warnings, missing canonical
types, supported syntax fallbacks, bound attribute namespaces and constructed
async enumerable definitions. Validation passes 16 baseline cases, 31 final
focused C# cases, all 15 shared cases against emitted production Raven and
2,099 C# parity cases. Four adjacent async-iterator runtime cases pass after
the final test build. Core builds pass for net10.0 and net11.0; emission has
only existing nullable-assertion notices in dependencies. Formatting and diff
checks pass. Evidence: `artifacts/compiler-port/iterator-cancellation/`. No
RavenDoc generation or native runtime execution is claimed.

The full integration run for snapshot 18546d429 ended with exit 1 after about
20 minutes. The log ends at Raven CoreCompile with no compiler diagnostic, and
the test phase did not run. No new matching crash report was found. The cause
remains undetermined; the next integration run will use an isolated copy of
the committed sources and build outputs, preventing ongoing porting builds
from changing its source/toolchain inputs. This failure is not a parity pass.

## State-machine service boundary

Async and iterator synthesis now consumes StateMachineServices instead of a
concrete Compilation. Both languages declare the contract; Compilation owns
canonical factories and forwards configured heap/exception-capture policy.
Compatibility C# partials preserve constructors and the concrete Compilation
property for unported lowering/codegen clients. Shared synthesis does not use
that property. The state-machine implementations are not yet translated; this
boundary prepares their dependency group with source methods and lambdas.

Validation passes the 70-case baseline, 76 focused C# cases, 29 adjacent .NET
runtime cases and all 2,099 C# parity cases. Six provider/adapter cases include
construction through a non-Compilation provider across all heap/capture flag
combinations. Both core frameworks build; the production Raven service contract
emits against ported dependencies, with existing dependency nullable-assertion
notices. This establishes contract emission, not Raven state-machine execution.
Evidence: `artifacts/compiler-port/state-machine-services/`. No RavenDoc or native
neoCLR execution is claimed.

An immutable integration snapshot at 6c7bf30df lives under the ignored
`artifacts/compiler-port/isolated-integration/` directory. Its required build and
2,099 C# parity cases pass; full Raven compilation remains in progress at the
time of this boundary commit. It predates this boundary.

## Tuple-type recovery found during source-method translation

The first combined draft of source methods, lambdas and state machines exposed
a parser defect through an untranslated C# tuple-type spelling. Missing commas
produced adjacent tuple element nodes rather than alternating element/separator
slots, eventually crashing BindTuple. Both maintained parsers now diagnose the
missing comma and retain a missing separator token. The draft translation is
also corrected to Raven's existing `name: Type` tuple syntax.

Three direct-parser regression cases fail before the fix in both C# and emitted
Raven, and pass afterward. Full C# semantic queries also reproduce the prior
crash and now return diagnostics. All 24 focused C# tuple cases and 2,102 C# parity
cases pass. Both core target frameworks build; Raven parser emission succeeds
with existing nullable-assertion notices. Formatting and diff checks pass.
Evidence: `artifacts/compiler-port/tuple-type-recovery/`; the original baseline
and reduced semantic repro logs are under `source-method-group/tuple-*.log`.
The new parser contracts are linked into the shared parity manifest. These
checks execute on modern .NET; no native neoCLR execution is claimed. Valid tuple
syntax, runtime encodings and editor grammar are unchanged.

The larger source-method/lambda/state-machine translation remains an uncommitted
draft while combined emission and behavioral validation proceed. The isolated
full integration run at 6c7bf30df is still running and predates these changes.

## Explicit interface forwarding found by generic state-machine parity

The combined source-method/lambda/state-machine draft now emits. Nine shared
source-method/lambda contracts and three state-machine construction/field contracts
pass against both implementations. A fourth state-machine test exercises generic
parameter mapping and constructed-member caching: C# passes, while the initial
Raven run overflows in SourceNamedTypeSymbol's explicit HasMutableMemberShape
adapter. The adapter's source is correct; unqualified lookup selected the
explicit getter itself when it appeared before the ordinary property.

Both lexical class lookup and implicit-instance binding now reuse the explicit
implementation predicate from qualified lookup. The existing identity tests now
assert the selected symbol, and new cases cover explicit-only rejection, guarded
.NET runtime forwarding and neoCLR-selected semantic forwarding. The original
reduced identity test fails in one declaration order; after both lookup paths are
fixed all 75 focused/adjacent tests and 2,102 C# parity cases pass. Both core
framework builds and whitespace checks pass. No native neoCLR execution is
claimed. Evidence: `artifacts/compiler-port/explicit-property-forwarding/`.

The binder has not yet been ported. The general C# correction must be retained
when translating it. The larger uncommitted Raven group is being re-emitted with
the final corrected compiler before rerunning generic parity; its complete
validation, formatting and visitor registration remain pending. The immutable
full integration snapshot 6c7bf30df is still running and predates this fix.

## Source methods, lambdas and state-machine dependency group

SourceMethodSymbol, SourceLambdaSymbol, LocalFunctionCaptureAnalysis,
SynthesizedAsyncStateMachineTypeSymbol and SynthesizedIteratorTypeSymbol are
translated in full. The group includes generic parameter maps, substituted
member wrappers, builder/member caches, hoisted locals and cancellation fields,
source return attributes, signature reuse, capture dependencies, lambda naming
and async/iterator state. Source-method and lambda visitor partials remain
generator-owned and are registered in the Raven project.

SourceMethodDeclarationServices moves terminal runtime policy to Compilation;
attribute creation uses existing declaration services. Source-qualified union
interfaces replace concrete union dependencies without classifying imported
unions as source declarations. Both maintained methods use explicit Volatile
operations for capture snapshots. The three passive state-machine data structs
become readonly records while preserving constructors, stored properties and
validation. C# compatibility partials from the prior service boundary remain
for unported lowering/codegen consumers; no such concrete Compilation dependency
is introduced into the Raven group.

Fifteen shared C# contracts exercise service selection, forward/recursive capture
graphs and scope exclusion, parameter identity, cached classifications, async
and iterator transitions, nested/location-based lambda naming, capture updates,
state-machine policy/ownership, missing optional runtime types, hoisted fields,
generic parameter maps in both directions, mapped method return types, repeated
constructed-member access, and record equality/inequality/hashes/validation.
Initial fixture failures were missing LocalSymbol facts and missing parameter
syntax identity; the shared fixtures now supply those facts.

The 53-case pre-change baseline passed. Final validation passes 74 focused C#
cases, all 15 shared cases against emitted production Raven, 29 adjacent runtime
cases and 2,117 C# parity cases. The stronger record inequality assertions also
pass in the focused C# rerun and final Raven run. The required build with
SKIP_RAVEN_DOCS=1 passes with four existing Raven.Core MapEntry warnings; the
project generator emits 14 visitor partials. Both core frameworks build, C#
whitespace checks and guarded Raven normalization pass, and final emission has
no errors. Nullable-assertion notices and defensive enum catch-all notices
remain. Evidence: `artifacts/compiler-port/source-method-group/`.

The tuple recovery defect and explicit-interface forwarding recursion discovered
by this group were reduced and fixed separately in cfe163390 and e3fe850c3.
Generic parity passes after recompiling the unchanged forwarding source with
the corrected binder. These checks execute modern .NET; no native neoCLR
execution or RavenDoc generation is claimed. Full integration beyond the older
successful snapshot remains pending: the immutable 6c7bf30df run is still live
at the time of this commit and predates the group and its stabilization fixes.

Next are source union/case symbols and their synthesized companion, which can
now reuse the completed named-type, method and parameter implementations.

## Source union, case and companion symbols

Ported SourceUnionSymbol, SourceUnionCaseTypeSymbol and
SynthesizedUnionCompanionTypeSymbol directly to Raven. These declaration objects
retain reference identity and staged member updates. Their shared contracts cover
metadata ownership, lazy companion identity, generic arity, case parameter
mutability, projected type parameters, content nullability and payload ordering.
No C# behavior change or target retargeting was needed.

The first emission exposed an earlier translation error in SourceNamedTypeSymbol:
three C# virtual properties had been translated with `open`, which only opens
classes. Correcting them to `virtual` restores IsReadOnly and mutable-member-shape
overrides; BaseType also retains its original virtual contract. Three additional
shared reflection cases now verify these extension points are virtual and not
final. The compiler's acceptance of ineffective `open` member modifiers remains
a separate diagnostic gap to address during stabilization; it is not an intended
alternative spelling for `virtual`.

Validation: union baseline 189 passed; complete C# parity 2,126 passed; all nine
new shared tests passed against emitted production Raven sources and their
ported dependencies. Raven normalization preserved token text and node kinds;
C# whitespace formatting and git diff checks passed. Evidence is under
`artifacts/compiler-port/source-unions/`, including the initial failed emission
and successful corrected emission. Expected non-null assertion notices remain.
The suite built RavenDoc as a dependency but did not generate a RavenDoc site.
These are modern .NET checks, not native neoCLR runtime validation.

The immutable 6c7bf30df full integration build remains live and predates this
slice. Full current compiler integration is not established by this component
probe. Next candidates are source macro symbols and the remaining symbol helpers,
followed by their dependent compiler layers.

## Namespace traversal and source-namespace lookup

Ported NamespaceSymbolExtensions completely, retaining lazy iterator execution,
namespace traversal order, immediate type-member traversal and recursive nested
type discovery. The optional INestedTypeDiscovery path continues to avoid loading
unrelated metadata members. Source-namespace lookup preserves direct identity and
first-source selection from merged namespaces. Qualification keeps global and
empty-name behavior.

Nullable receivers are now explicit in both C# and Raven for helpers that already
accepted null. Raven uses `let ... else` for required captures and `if let` for
branch captures; iterator spelling is `yield` and `return`. A nullable local models
the defensive null case in the type traversal match. These are deliberate Raven
syntax/nullability differences, not behavioral workarounds.

The 40-case namespace baseline passed. All 12 new shared C# cases pass against
both implementations, and the complete C# parity suite passes 2,138 cases. A
missing IsGlobalNamespace fact in the initial merged-namespace fixture was fixed
in the test setup. Production Raven emission succeeds with existing dependency
non-null assertion notices. Evidence: `artifacts/compiler-port/namespace-traversal/`.
These checks execute modern .NET only; the helpers are target-independent and do
not establish native neoCLR runtime validation. No RavenDoc generation was run.

Both core frameworks build without warnings or errors, and the 2,138-case parity
rerun against the rebuilt C# core passes. C# whitespace formatting and diff checks
pass. The older isolated full integration compiler process remains live; this
slice does not claim a completed full Raven compiler build.

## Ineffective open member modifier diagnostics

Closed the diagnostic gap exposed by the union port: `open` is rejected with
RAV0332 on methods, properties, indexers and events, rather than silently leaving
members nonvirtual. This is shared binder validation; .NET stays the default.
The binder is not yet translated, so there is no second implementation to edit.
The existing extension-indexer validation remains responsible for its modifiers.

The 57-case pre-change baseline passed. Initial regression cases demonstrated
silent acceptance; final focused/adjacent validation passes 68 cases and C# parity
passes 2,138. Both target selections are checked through semantic-model diagnostics;
compilation-wide neoCLR diagnostics require native target references and are not
the scope of this semantic test. No native execution is claimed. C# whitespace
formatting and diff checks pass. No syntax nodes or grammar tokens changed;
compiler diagnostics serve editor clients through existing APIs. Evidence:
`artifacts/compiler-port/open-member-modifiers/`. No RavenDoc site generation ran.

The valid-member control exposed a separate indexer symbol inconsistency: its
expression-bodied derived accessor appeared virtual but not override in the type
member collection. Preserve and investigate the original regression log next.

The isolated immutable 6c7bf30df integration run is now terminal: its Raven build
exited 1 after about 56 minutes, without a text diagnostic. Replaying its binary
log encounters EndOfStreamException; the log is truncated. The cause is not yet
established, and no restart or success claim has been made. Its required build
and 2,099 C# cases passed; the Raven parity phase never ran. Evidence remains in
`artifacts/compiler-port/isolated-integration/`, including binlog-tail.log.

## Fix indexer override behavior before continuing the symbol port

Reduced the previous slice's indexer discrepancy to a shared binder defect.
Expression-bodied derived getters did not receive override identity and opened
a new virtual slot; base-reference calls therefore executed the base getter.
Count the expression body as a getter during override validation and assign its
OverriddenMethod, using the same logic as ordinary properties. No Raven binder
source exists yet, so only the C# bootstrap implementation changes at this stage.

The original seven-case repro failed four cases, including modern .NET dispatch
returning 2 instead of 12. Final validation passes 72 focused/adjacent cases, four
separately run runtime dispatch cases, and 2,138 C# parity cases. Both core target
frameworks build without warnings/errors. .NET and neoCLR-selected semantic
checks preserve getter override identity; only modern .NET executes the runtime
cases. Nonvirtual and final base getter rejection is covered. Whitespace and diff
checks pass; no RavenDoc site generation ran. Evidence:
`artifacts/compiler-port/indexer-override/`.

Full integration remains unproven after the older immutable build's undiagnosed
failure. Investigate its abrupt termination and establish a diagnosable current
integration run alongside subsequent dependency-ordered ports.

## Closure-frame factory

Ported ClosureFrameSymbolFactory fully to Raven. Canonical System.Object lookup
now uses SourceDeclarationServiceProvider in both sources instead of the concrete
SourceAssemblySymbol.Compilation adapter. Imported assembly lookup is preserved.
Frame naming, private closed type shape, owner/declaration identity and generic
parameter cloning retain C# behavior. Constraint arrays are read once per input
parameter, avoiding repeated lazy queries.

Raven's nullable checks exposed assumptions about the owner's assembly and
containing symbol. Both implementations now validate those preconditions:
missing assembly/base type produces the existing resolution exception, while a
missing containing symbol produces an explicit InvalidOperationException. No
null-forgiving assertions were added to hide the missing context. Required method
owners retain their non-null API and existing ArgumentNullException guard.

The 13-case closure baseline and final adjacent runtime run pass. All seven shared
contracts pass against both implementations, including canonical lookup through
a non-Compilation provider, name fallbacks/sanitization, generic ownership and
constraints, single constraint lookup and invalid owner context. Full C# parity
passes 2,145 cases. Production Raven emission succeeds; existing dependency
non-null assertion notices remain. Evidence:
`artifacts/compiler-port/closure-frame/`. Runtime execution is modern .NET only;
no native neoCLR execution or RavenDoc site generation is claimed.

The detached immutable integration run at dcef7e37f has passed its required build
and C# parity and is compiling the full Raven snapshot. It predates this closure
slice; component parity is not a claim of completed full integration. Its runner,
process observations, diagnostic text log and source hash are preserved under
`artifacts/compiler-port/integration-dcef7e37f/`.

Both core frameworks build with no warnings/errors. C# whitespace formatting,
syntax-preserving Raven normalization checks and git diff checks pass.

## Macro naming and implementation-type construction

Ported MacroNaming and SynthesizedMacroDefinitionTypeSymbol as prerequisites for
SourceMacroSymbol. The synthesized type now consumes SourceDeclarationServices
in both sources instead of concrete Compilation, retaining canonical object lookup.
The name suffix, ordinal matching, absence of ordinary namespace registration,
implicit declaration shape, accessibility, locations and generic metadata arity
remain unchanged. The C# caller continues to provide Compilation through its
existing implementation of that service contract.

Eight new shared contracts cover suffix opt-in, case sensitivity, existing suffixes,
canonical base-type lookup through a non-Compilation provider, declaration identity,
closed instance shape and generic arity. The namespace fixture intentionally has
no AddMember implementation, so accidental registration would fail the test.
The eight-case existing macro naming/integration baseline and final adjacent run
pass; all 2,153 C# parity cases pass. Evidence:
`artifacts/compiler-port/macro-definition/`. No macro precedence or language syntax
change is introduced. SourceMacroSymbol and MacroParameterRoleFacts remain to port;
these prerequisites do not stand in for their complete implementations.

All eight contracts also pass against emitted production Raven and its ported
named-type dependencies. Both core frameworks build with no warnings/errors;
C# whitespace formatting, the synthesized-type syntax-preserving normalization
check and git diff checks pass. The expected dependency null-assertion notices
remain. Validation executes modern .NET, not native neoCLR. No RavenDoc site
generation ran. The detached dcef7e37f full integration compiler remains live and
predates these macro prerequisites.

## Macro token-stream and value-object foundations

Dependency review for MacroParameterRoleFacts found that its reflection overloads
need the actual public macro context/facade types, not only symbol classification.
Ported IMacroTokenStream, MacroExpansionDiagnostic and Macros.ExpressionSyntax<T>
as foundations for that complete context port. Classification and SourceMacroSymbol
remain outstanding; their reflection behavior has not been removed or stubbed.

The two immutable payload classes become sealed records in both C# and Raven,
following the porting value-semantics directive. Their explicit constructors and
getter-only properties are retained rather than introducing primary-constructor
property setters. Diagnostic validation and severity factories are unchanged.
The expression facade retains the exact authored syntax and verified TypeSymbol;
equality uses those existing objects' semantics within the same generic facade.
The change from wrapper reference equality is documented as breaking API behavior.

The 15-case expansion-result/typed-expression baseline and final adjacent run pass.
Ten shared C# tests pass against both implementations, including equality/hashes,
inequality for every payload field, generic facade separation, invalid messages,
optional payloads, and token-stream metadata/default parameters. Complete C# parity
passes 2,163 cases. Both core frameworks build without warnings/errors; standalone
Raven emission succeeds without diagnostics. C# whitespace and diff checks pass.
Evidence: `artifacts/compiler-port/macro-values/`. These are modern .NET checks;
no native neoCLR execution or RavenDoc site generation is claimed. No language
rule or grammar change is introduced by these API data types.

The detached full dcef7e37f snapshot build remains live and predates this slice.
Next is MacroContext and its public context dependencies, then parameter-role
classification and the complete source macro symbol group.

## Parenthesized lambda return typing discovered by macro context port

The MacroContext/source-origin draft exposed RAV1503 for null in a parenthesized
nullable-value-returning lambda. A reduced eight-case matrix failed only the four
parenthesized forms, across primitives/record structs and generic/nongeneric calls.
BindParenthesizedExpression now forwards the complete contextual target type,
including the containing return context, instead of consulting only the scoped
stack. This is a shared binder correction; that layer is not yet ported.

Fourteen focused/adjacent lambda tests pass, including runtime branches on modern
.NET and neoCLR-selected semantic binding. Another 178 parenthesized/target-typed
cases pass. Both core frameworks build; C# whitespace and diff checks pass. The
unchanged mapping lambdas now emit in the macro-context draft. Evidence:
`artifacts/compiler-port/macro-context/lambda-*.log`, `target-typing-adjacent.log`
and `emit-fixed.log`. The full context port and its parity cases are a separate
slice still being validated. No native runtime or RavenDoc site execution is
claimed by this fix.


### Captured block-result emission correction

The macro-context draft's source-origin test exposed a CLI emitter optimization
that read a local slot instead of the closure field holding its captured value.
Binding and capture analysis were correct. Block result reuse now excludes captured
storage and uses normal expression emission. The emitter has no Raven translation
yet; preserve this correction when porting it. The portable neoCLR local-load path
was reviewed and already checks capture slots before ordinary locals.

Validation: four original nullable runtime repros failed before the correction;
18 focused tests now pass (including eight generic/parenthesized/nullable variants),
46 adjacent block and closure tests pass, and the unchanged macro-context draft
emits and passes all 12 shared tests against Raven. The targeted core build and C#
whitespace formatting succeeded. Evidence is in
`artifacts/compiler-port/macro-context/capture-*.log`, `emit-capture-fixed.log`,
and `raven-capture-fixed.log`. These are modern .NET results, not full-port or
native-runtime validation. The context port remains a separate pending slice.


### Macro context, parse results and source-origin mapping

Ported the complete MacroContext, MacroSyntaxParseResult<TSyntax>,
MacroExpansionSourceMap and MacroSyntaxOrigin implementations. Diagnostics retain
ordering and snapshot behavior; unique-name generation retains document-wide
collision checks; required-syntax failures preserve authored locations. Origin
rewriting retains green-node annotation, narrowest-span mapping and generated
syntax hiding. Source-tree resolution now uses SourceDeclarationServices in both
sources, with explicit nullable out values and NotNullWhen(true) metadata.

MacroSyntaxParseResult is a sealed record class in both sources, retaining stored
properties, default-array normalization and construction validation. The breaking
equality change is documented in the API notes and changelog. MacroContext remains
a stateful abstract class. Required captures use let ... else, branch captures use
if let, and is remains a Boolean test. Raven declarations use same-line braces,
multiline bodies and declaration spacing.

Validation: 35 existing context cases established the baseline and pass afterward;
2,175 C# parity cases pass, including the 12 new shared context tests. The production
Raven context group compiles against the preserved reference assembly and passes
the same 12 C# tests. Formatting was reparsed before emission; C# whitespace
formatting and diff checks pass. Source-origin parity discovered the separately
committed parenthesized target-type and captured block-result compiler corrections.
Evidence: artifacts/compiler-port/macro-context/{csharp-complete,adjacent-final,
emit-final,raven-final}.log. These are focused modern .NET checks; the older detached
full-port integration run is separate and does not validate this snapshot.

Next dependencies are context subclasses, full MacroParameterRoleFacts and
SourceMacroSymbol; their reflection/classification behavior must remain intact.
No RavenDoc site generation or native execution was performed.


### Macro lexical-input dependency group

Ported MacroTokenStreamContext, MacroKeyword (including classification),
IMacroTokenStreamProvider, IMacroKeywordProvider and the complete RavenMacroTokenStream.
The cursor uses the ported lexer/parser contracts, preserves relative positions and
lookahead order, and checks cancellation even for buffered input. Ordinal keyword
remapping preserves the underlying Raven token kind. The stateful cursor retains
identity semantics; keyword and input-context value objects become sealed record
classes in both maintained sources, with breaking equality changes documented.

Validation: 35 existing macro-context cases passed before and after; both C# core
target-framework builds succeeded; 2,185 C# parity cases pass; the six-source Raven
lexical-input group (including the already ported IMacroTokenStream) emits without
diagnostics and passes the same 10 new shared C# tests. Those tests cover cursor
order/positions/EOF, ordinal keyword remapping, duplicate/null entries, negative
offsets, buffered cancellation, constructor validation and stored-field equality.
C# whitespace formatting and diff checks pass. Evidence:
`artifacts/compiler-port/macro-token-input/`. Runtime evidence is modern .NET only.

The detached dcef7e37f full integration run completed with failure after 41 minutes:
three RAV0314 diagnostics reject SourceNamedTypeSymbol.Arrays explicit
IArrayTypeProvider members despite the interface's qualified base-list entry in
the other partial declaration. Required build and 2,138 C# parity cases passed in
that snapshot; full Raven parity did not run. The actionable output is preserved in
`artifacts/compiler-port/integration-dcef7e37f/raven-build.log` and its diagnostic
log/binlog. Investigate source/metadata interface binding before resuming context
subclasses. Do not count isolated lexical-input tests as full-port integration.


### Returned branch expressions preserve out-parameter assignments

The macro invocation input draft exposed RAV0269 on an expression-bodied match
that assigns its out name in every arm. Corrected shared MethodBodyBinder analysis
to merge normal branch exits rather than flattening expressions. Focused tests
also lock rejection when only one branch assigns. Thirteen new cases and 79
adjacent cases pass; both core target-framework builds pass. The unchanged Raven
TryGetMacroName match now emits and its invocation/file-input group passes all
11 shared tests. The binder has not yet been ported; its correction stays in the
C# bootstrap source until that slice. This is a shared language rule, with modern
.NET runtime and neoCLR-selected semantics tested, not native execution.
Evidence: artifacts/compiler-port/match-out/ and macro-invocation-input/emit-fixed.log.


### Macro invocation projections and observed file inputs

Ported complete FreestandingMacroInvocation and MacroFileDependency source units,
including MacroFileReader, MacroFileReadResult and MacroFileReadStatus. Existing
readonly records retain value semantics. The invocation's C# switch translates to
Raven match, covering all carrier projections and supported syntax kinds. Failed
TryCreate returns default and default invocation name lookup retains its empty-name
fallback. File tracking retains creation/change/deletion observations and path
resolution/error behavior. Both sources normalize an absent source path to Empty;
Raven initializes the later-assigned path local because local declarations require
an initializer. No new language syntax is introduced.

Validation: 35 existing context cases passed before and afterward; both C# core
target-framework builds pass; 2,196 C# parity cases pass. The Raven invocation/file
group emits and passes the same 11 shared C# tests for carrier identity, projections,
validation, record equality, filesystem observations and invalid-path results.
Emission retains an existing catch-all warning for the defensive default-invocation
case, whose runtime fallback is tested. The port exposed the separately committed
out-parameter match-expression defect. C# whitespace formatting and diff checks
pass. Evidence: artifacts/compiler-port/macro-invocation-input/. Runtime validation
is modern .NET only; no RavenDoc site generation or native execution was performed.

A diagnostic-only full-source snapshot at faddfb410 is running under
artifacts/compiler-port/interface-trace-faddfb410/. Its required build and 2,185 C#
parity tests passed. Early interface traces show SourceNamedTypeSymbol's explicit
member resolves to the correct source IArrayTypeProvider, but its containing type's
interface list omits that entry entirely. This narrows the full-port failure to
base-list resolution/declaration timing rather than mismatched metadata identities.
The snapshot instrumentation is preserved separately and is not a production fix.


### Recursive qualified-interface lookup correction

The full-source RAV0314 failure is reduced and corrected in shared qualified-name
binding. A namespace prefix with several segments was first probed as a type,
re-entering recursive partial-class declaration work before its interface list
was complete. Namespace-first resolution now covers the whole prefix. This is
a compiler correction, not a source workaround or removal of explicit interface
implementations. No Raven binder counterpart exists yet.

The reduced failing case passes alongside 138 adjacent/variant cases (139 total),
including .NET runtime dispatch and a neoCLR-selected semantic check. Both core
target-framework builds pass. C# whitespace formatting and diff checks pass.
Trace evidence and the before/after regression logs are preserved under
artifacts/compiler-port/partial-interface-identity/ and the two interface-trace
snapshots. Those diagnostic runs have been stopped after evidence collection;
clean full-port validation will run separately from the committed correction.


## Macro fragment and editor value objects

Ported MacroFragmentLocal, MacroFragmentRegion, MacroFragmentSemanticInfo,
MacroFragmentInferredTypeAnnotation, MacroEmbeddedLanguageProjection, MacroTokenInfo,
MacroFragmentKind and MacroTokenClassification in full. The six immutable classes
are sealed record classes in both sources, retaining internal constructors,
getter-only properties, explicit nullable payloads and authored/body-relative spans.
The breaking equality change is documented in the API contracts and changelog;
ImmutableArray retains backing-storage equality and default local arrays normalize
to Empty. Stateful macro contexts remain classes.

Baseline: 59 fragment/token/projection/context tests plus 5 local/region tests.
Both core framework builds pass; all 64 adjacent tests and 2,203 C# parity tests
pass. Seven new shared C# tests pass against the emitted Raven source group using
the preserved previously ported reference assembly. The initial two test failures
were an incomplete DispatchProxy symbol fixture: the local fixture now supplies
identity equality for Symbol.Equals, without changing compiler semantics.
Evidence: `artifacts/compiler-port/macro-fragment-values/` (core-build, adjacent,
csharp-final, emit-final, raven-final and format logs). This is component parity on
modern .NET, not a completed self-build or native neoCLR execution.

The bootstrap procedure includes the required-capture `let ... else` example;
`if let` is for branch-scoped captures and `is` primarily for Boolean tests.
No RavenDoc generation was run. The clean integration snapshot at 62b850460 remains
separate from this slice; its result must be checked before claiming full parity.
Next dependencies are MacroArgument's constant evaluation and semantic services,
then the full TokenTreeMacroContext and source-macro classification.


## Syntax constant evaluator

Ported the complete ConstantValueEvaluator prerequisite for MacroArgument:
invariant external parsing, syntax evaluation, unary/logical/equality cases,
short-circuiting, range-checked integral and floating conversions, and alias,
literal, nullable and enum handling. Raven keeps switch behavior through match,
uses required-capture guards to unwrap nullable values, and copies mutable input
parameters to local variables. Public method parameter names remain aligned.
No bound folding or semantic lookup is stubbed.

Two stabilization defects are fixed in both sources: decimal conversion overflow
now reports failure rather than throwing, and type-pattern designations cannot
consume the following member modifier across a newline. Seven overflow cases and
three full-source parser cases failed before their fixes. Shared direct parser
contracts also exercise the translated PatternSyntaxParser, rather than merely
relying on the preserved reference parser.

Validation: pre-change baselines passed 42 conversion/attribute tests and 51
pattern-parser tests. Both core framework builds pass; 96 focused/adjacent tests,
2,259 C# parity tests and 62 shared tests against emitted Raven sources pass.
The latter comprise 53 evaluator cases and 9 direct parser cases, using the
preserved previously ported reference assembly. Existing parser null-assertion
warnings and an unnecessary widening-cast informational diagnostic remain; emission
succeeds. Formatting and diff checks pass. Evidence is retained in
`artifacts/compiler-port/constant-evaluator/`, including failing-before logs.

No RavenDoc site generation or native neoCLR execution was run. These are shared
compiler services, not target-specific implementations. The independent clean
integration of 62b850460 is still in progress and predates this slice. Next is
MacroArgument's semantic-service boundary and then the complete token-tree context.


## Macro argument core and semantic-service boundary

Ported MacroArgument's authored-node/name storage, primitive constant mapping and
independent lazy constant/semantic-type evaluation. The internal MacroArgumentServices
contract delegates special types, expression typing, runtime constraint resolution
and conversion classification to compiler-owned services. MacroParameterBinder now
uses that contract instead of reaching through the argument to Compilation.

The C# SemanticModel compatibility partial retains both public constructors and
validation ordering/parameter names. It forwards all four operations to the same
SemanticModel/Compilation implementations as before. That partial is explicitly
pending in Raven until the semantic host is ported; there are no fabricated semantic
answers or replacement public service APIs. MacroArgument remains a class with
identity and lazy state. Its private chaining constructor now annotates nullable
syntax/expression inputs in both sources instead of asserting away null before
validation. Non-null stored properties and the public contracts are unchanged.

The 51-test pre-change macro baseline passes. Both core framework builds, 2,267 C#
parity tests and 53 adjacent macro/adapter tests pass. Eight shared C# contracts pass
against emitted Raven argument/core-service sources plus the constant evaluator,
using the preserved reference assembly. Coverage checks independent laziness,
primitive mapping, cached null/failure results, authored named arguments, service
ownership and validation; C# adapter tests lock public constructor shape and null
validation. Formatting and diff checks pass. Evidence:
`artifacts/compiler-port/macro-argument/`. An informational widening-cast diagnostic
from the constant evaluator remains; the argument itself emits without diagnostics.

No language syntax or target semantics changed, no native neoCLR execution is
claimed, and no RavenDoc site was generated. The clean 62b850460 integration remains
live and predates this slice. Next is the token-tree context's remaining sequence
inference and semantic operations, preserving its full fragment-parsing behavior.


## Sequence element inference for token-tree fragments

Ported SequenceTypeUtilities in full behind SequenceTypeServices. Compilation owns
character and canonical sequence-interface selection; the helper retains nullable/
literal normalization, array/string shortcuts and self-before-interface traversal.
A direct literal capture in both sources replaces the one-line UnwrapLiteralType
extension call, avoiding an unnecessary dependency on the larger unported extension
unit without changing its behavior.

Two reduced regressions failed before the fix: unrelated classes named IEnumerable
or IAsyncEnumerable falsely supplied their generic argument as an element type.
Both sources now compare original-definition identities. The Compilation adapter
uses standard .NET definitions by default and configured runtime iteration
interfaces when explicitly selected, validating assembly, kind and arity. This
keeps runtime selection outside the shared helper. The adapter remains C# until
Compilation is ported; full iteration member validation still belongs to binding.

The 17-case baseline passes. Both core framework builds, 2,274 C# parity tests,
25 focused/adjacent tests and seven shared C# tests against emitted Raven pass.
The integration tests include standard .NET interfaces/List, same-name impostors,
configured .NET/neoCLR selections, wrong assembly/kind and absent async selection.
The shared contracts cover direct/inherited identity, absent definitions/arity,
array/string fast paths and nullable/literal inputs. NeoCLR coverage is semantic
configuration testing on the .NET host, not native execution. Raven emission has
no diagnostics; formatting and diff checks pass. Evidence:
`artifacts/compiler-port/sequence-types/` including `before.log`.

No RavenDoc site generation ran. The independent 62b850460 full integration is
still live and predates this slice. Next is the complete token-tree context and
its cursor wrapper, with compiler-owned fragment semantic operations preserved.


## Macro fragment cursor wrapper

Review of the full token-tree context isolated its five cursor-based parsing
operations from its compiler-host dependencies. Ported MacroTokenStream in full
and introduced the internal MacroFragmentParser contract in both sources.
TokenTreeMacroContext explicitly forwards that contract to its existing parser
methods; the wrapper passes itself, so the context still owns fragment consumption,
authored positions, diagnostics and recovery. Public wrapper methods, constructor
visibility, null validation and sealed identity semantics remain unchanged.

The 39-case context/token baseline and the same adjacent tests pass. Both core
framework builds and all 2,282 C# parity tests pass. Eight shared tests pass against
the emitted Raven wrapper, parser contract, token-stream interface and parse-result
source group. They cover all five parse routes, result identity, cursor advancement,
peek offsets, exception propagation and construction shape. Raven emission has no
diagnostics, and formatting/diff checks pass. Evidence:
`artifacts/compiler-port/macro-fragment-cursor/`.

The larger TokenTreeMacroContext implementation is still unported: its fragment
semantic operations and public Compilation/SemanticModel surface remain the next
host dependency. This slice provides its actual cursor dependency without stubbing
parsing or claiming the full context is translated. No language/target semantics
changed, no native neoCLR execution is claimed, and no RavenDoc site generation ran.
The independent clean 62b850460 full integration is still live and predates this slice.


## Token-tree context draft and implemented-interface visibility

The complete token-tree context core is now translated as an uncommitted draft,
with a separate C# host adapter retaining its public constructors and host surface.
The existing 64 context/fragment tests pass after that split. Combined macro-source
emission exposed two pre-existing compiler defects: public concrete types rejected
for implementing internal interfaces, and same-name generic declarations hiding an
imported non-generic type. Full context parity is not yet established.

The visibility correction is validated and committed separately: all four reduced
class/struct/record regressions failed before the fix, and 73 focused/adjacent tests
now pass, including existing negative class-base and interface-base checks. Both
core framework builds and 2,282 C# parity tests pass. No Raven TypeDeclarationBinder
exists yet; carry the shared binder fix into that later translation. Formatting and
diff checks pass. Evidence: `artifacts/compiler-port/interface-accessibility/`.
The draft and its initial emission evidence remain under `token-tree-context/`.
No native neoCLR execution or RavenDoc site generation is claimed.

## Imported type arity during macro-context translation

Fixed shared binder lookup after the context port exposed ExpressionSyntax<T>
hiding imported ExpressionSyntax. Type syntax and expression receivers now
resolve matching imported arity while retaining local shadowing, ambiguity and
generic constructor inference fallback. Binder is not yet translated; preserve
this correction in its eventual Raven port.

Validation: both core frameworks build; 47 focused/adjacent tests and all 66
imports-and-namespaces suite tests pass. Runtime coverage executes on modern
.NET; no native neoCLR execution is claimed. Evidence is under
`artifacts/compiler-port/imported-type-arity/`. The complete macro-context source
group now emits, but shared Raven context tests remain pending.

The clean 62b850460 integration has terminated with three errors: the imported
arity defect addressed here and two HasMutableMemberShape override failures
in the union symbols. Previous explicit-interface diagnostics did not recur.
Full Raven assembly parity remains incomplete.

## Value receivers shadow namespace names

Context runtime parity exposed a qualified-type probe that interpreted the
`Syntax.SyntaxTree` property chain as a namespace-qualified type and omitted
receiver evaluation. Respect scoped values before the namespace probe. This
is shared binder behavior; Binder.Binding has no Raven translation yet.

Both null/non-null inherited-property constructor-argument regressions failed
with InvalidProgramException before the fix. Afterward both core frameworks
build, 109 conditional-access/type-resolution tests and 67 imports/namespace
tests pass. The complete macro-context source group emits and all 30 shared
context tests pass against Raven (previously 7 passed, 23 failed). Evidence:
`artifacts/compiler-port/token-tree-context/receiver-*.log`,
`emit-receiver-fixed.log`, and `raven-receiver-fixed.log`. Formatting and diff
checks pass. Runtime validation is modern .NET only; no native neoCLR execution
or RavenDoc site generation ran. Context service-boundary review and its own
commit remain outstanding.

## Token-tree macro context core

Translated the complete context core beside C#: token streams, all fragment
parsers, source-backed/projection spans, origin maps, diagnostics, metadata,
file dependencies, argument creation and semantic service requests. The stateful
context remains a class. Explicit private members, branch-local `if let` and
required `let ... else` captures follow the porting conventions.

Extracted internal MacroFragmentServices with a C# semantic-model adapter;
public C# constructors and Compilation/SemanticModel properties remain available.
Raven host API completion waits for the compiler host dependencies and is not
claimed by this core port. Existing real-model tests remain C# tests; unrelated
MacroSyntax rendering coverage moves to its own test class without removal.

Validation: 2,315 C# parity tests and 73 adjacent context/fragment tests pass.
All 33 shared context tests pass against the emitted Raven source group,
including invocation/expression identity forwarding, returned semantic facts,
missing-expression-type fallback and early null guards. Earlier syntax-only
cases use a service that throws if semantic binding is requested. Both core
frameworks were built during the preceding binder correction. Evidence is in
`artifacts/compiler-port/token-tree-context/`. Modern .NET execution only;
full-assembly integration and the two union override failures remain outstanding.
No native neoCLR execution or RavenDoc site generation is claimed.

## Explicit interface properties and union overrides

Reduced the full-integration HasMutableMemberShape failures to a base class
whose explicit interface property preceded a same-name ordinary virtual
property. Override lookup selected the explicit implementation first. Exclude
explicit interface implementations from the shared property/indexer candidate
search. TypeMemberBinder has not been translated; carry this rule into its
Raven translation. No workaround or behavior change is needed in the ported
SourceNamedTypeSymbol or union symbols.

The declaration-order regression failed before the fix; 52 baseline tests
passed. Afterward both core frameworks build and all 68 focused/adjacent tests
pass, including both declaration orders, explicit-only rejection and modern
.NET runtime dispatch through the interface to the derived virtual getter.
Evidence: `artifacts/compiler-port/union-override/`. Formatting and diff checks
pass. No native neoCLR execution is claimed. Full integration must still
confirm the actual union source group and complete assembly.

## Macro syntax inspection and safe literals

Ported MacroSyntax using the already translated syntax printer/quoter. Shared
C# round-trip tests exposed an existing defect in both sources: `$name` and
`${expression}` text emitted by StringLiteral reparsed as interpolation. Escape
dollar signs as `\u0024` in both implementations, preserving the exact value.
The direct Raven port uses match arms for the C# character switch and explicit
discards for StringBuilder's fluent results. No language syntax changed.

The original inspection baseline passed. Both new interpolation cases failed
before the correction in both implementations. Afterward both core framework
builds, 2,325 C# parity tests, 29 adjacent printer/quoter/helper tests and all
10 shared tests against the emitted Raven helper pass. Formatting and diff
checks pass. Evidence: `artifacts/compiler-port/macro-syntax/`. Modern .NET
execution only; no native neoCLR execution or RavenDoc site generation.

Clean full integration of snapshot 0ac41906c passed its required build and C#
parity phase and remains live in the Raven assembly build. This immutable run
predates the MacroSyntax slice; do not interpret it as validation of later edits.

## Macro expansion results and contribution builder

Ported MacroExpansionResult, FreestandingMacroExpansionResult, its cache-entry
record and MacroExpansionResultBuilder together. Results and builder remain
mutable reference objects; the cache entry keeps record equality over result
identity. Preserve factory overloads, default-array normalization, typed node
projections, explicit empty-member output, contribution ordering and snapshots.

Both sources now capture nullable result properties once before using them;
Raven uses branch-local `if let`. This avoids rereading mutable properties and
satisfies Raven's stricter nullable checks without assertions. Public getter /
private setter visibility and the cache record's init-only property are covered
by shared metadata tests.

The 14 existing cases passed as baseline. Both core framework builds and 2,344
C# parity tests pass; the emitted Raven group passes 19 shared cases, including
new snapshot, member-to-node selection, cache identity and observed-file-change
coverage. Formatting and diff checks pass. Evidence is under
`artifacts/compiler-port/macro-expansion-results/`. Modern .NET execution only;
no native neoCLR execution or RavenDoc site generation. The independent
0ac41906c integration remains live and predates this slice.

## Macro executor metadata

Ported MacroExecutorParameter, both executor metadata attributes and
MacroExecutorMetadata. The immutable parameter payload is now a sealed record
class in both sources, preserving its constructor/getter shapes and normalizing
negative invocation ordinals before equality. Attributes remain ordinary sealed
classes. Reflection ordering, non-inherited attribute lookup and weak caching
remain unchanged; array factories still copy their input arrays.

The five signature-help baseline cases pass. Both core frameworks build;
2,349 C# parity tests, ten adjacent metadata/signature-help cases and five shared
metadata tests against the emitted Raven helpers pass. Tests cover metadata
ordering, normalized fields, cache reuse, attribute non-inheritance, array
isolation, equality/operators/hash consistency, getter shape and null guards.
The standalone harness reuses the already ported MacroParameterSource enum from
its preserved Raven dependency; it does not emit a duplicate enum. Formatting
and diff checks pass. Evidence: `artifacts/compiler-port/macro-executor-metadata/`.
Modern .NET validation only; no native neoCLR execution or RavenDoc generation.
The immutable 0ac41906c full integration remains live in Raven compilation.

## Macro execution value wrappers

Ported MacroExecutionArgument and MacroExecutionResult beside their original C#
sources. Both are immutable sealed record wrappers now, retaining constructor
accessibility and getter-only properties. Equality compares the ordinal and
wrapped object identities, leaving mutable arguments/results as reference
objects. Null-result factories retain their existing empty-result normalization.

Fourteen adjacent result tests passed as baseline. Both core frameworks build,
2,352 C# parity tests pass, and all three new shared cases pass against the
emitted Raven source group. Coverage includes alternative exclusivity, null
normalization, named-argument/ordinal projection without semantic queries,
getter shape and equality/hash behavior across wrapped-object mutation.
Formatting and diff checks pass. Evidence: `artifacts/compiler-port/macro-execution-values/`.
Modern .NET execution only; no native neoCLR execution or RavenDoc generation.
Full integration of snapshot 0ac41906c remains live; later slices are validated
with shared source-group tests until the next integration snapshot.

## Object members in default interface bodies

Porting IMacroDefinition exposed unqualified GetType/ToString lookup failures;
explicit self.GetType already worked. Reuse SymbolQuery for interface-scope
member enumeration, preserving inherited signatures, object-member fallback,
deduplication and target-owned native Self filtering. Binder is not translated
yet, so preserve this correction in its eventual Raven port.

Ten default-interface baseline cases passed; two of three reduced runtime cases
failed before the fix. Both core frameworks and all 44 focused/adjacent cases now
pass, along with 2,355 C# parity tests. The ToString regression explicitly returns
string? to respect metadata nullability. Draft macro-definition source emission
and its three shared Raven contract tests also pass. Evidence:
`artifacts/compiler-port/macro-definition/`. Runtime execution is modern .NET
only. No native neoCLR execution or RavenDoc generation is claimed.

## Base macro-definition contract

Ported IMacroDefinition default members plus MacroCarrierKinds and
MacroBodyRequirement. Preserve generic-arity and Macro-suffix name normalization,
namespace projection, optional metadata, expression default, Flags metadata and
numeric enum values. The preceding binder correction allows the direct default
GetType calls; the port contains no reflection helper workaround.

Two existing macro-carrier/method-shaped baseline cases passed. The Raven source
group emits and all three shared contract tests pass using C# classes that
implement the Raven interface. C# parity passes 2,355 tests; adjacent interface
validation is recorded in the preceding slice. Formatting and diff checks pass.
Evidence: `artifacts/compiler-port/macro-definition/`. The standalone project
explicitly includes the current shared test file to exclude old local harness
aliases. Modern .NET execution only; no native neoCLR execution or RavenDoc
generation. Full integration of snapshot 0ac41906c remains active.

## Macro editor provider contracts

Ported the seven token-kind/classification/symbol, fragment, embedded-language,
completion and expansion-metadata provider/marker interfaces, plus the positional
MacroCompletionItem record. Preserve method signatures, nullable results,
body-relative positions and init-only completion metadata. The semantic-model
editor orchestration services remain unported; this slice establishes their
contracts against the already translated token-tree context.

Fourteen adjacent fragment/token/projection baseline tests passed. C# parity
passes 2,357 tests, and the emitted Raven source group passes all 35 shared
context/provider cases. New C# provider implementations dispatch through Raven
interfaces with authored context/tokens/spans; completion tests cover record
value equality, with-copy isolation, optional fields and init-only metadata.
Formatting and diff checks pass. Evidence:
`artifacts/compiler-port/macro-editor-contracts/`. No C# compiler implementation
or syntax model changed, so no generator rebuild was required. Modern .NET
execution only; no native neoCLR execution or RavenDoc generation. Independent
full integration of 0ac41906c remains active in Raven compilation.

## Macro input snapshot

Ported MacroInputSnapshot and made this immutable data object a sealed record in
both sources, preserving getter-only properties and ImmutableArray equality.
Region selection captures the previous best candidate in each language, avoiding
nullable property rereads. Half-open nonempty token spans, inclusive fragment
ends, zero-width matches, shortest-region selection and first-wins ties remain
unchanged.

Ten token/fragment baseline cases passed. Both core frameworks build; 2,370 C#
parity tests, 23 adjacent tests and all 13 shared snapshot cases against Raven
pass. Coverage includes body bounds, token end exclusion, body-end empty tokens,
region end inclusion, nested/tied/empty regions, identity of selected results,
record equality/hash and getter-only API shape. Formatting and diff checks pass.
Evidence: `artifacts/compiler-port/macro-input-snapshot/`. Modern .NET execution
only; no native neoCLR execution or RavenDoc generation. Full integration of
snapshot 0ac41906c remains active and predates this slice.

### Snapshot integration coverage correction

Post-commit review caught the new shared snapshot test file replacing the two
existing compiler-host integration tests. Restored both unchanged test bodies
and their macro providers in MacroInputSnapshotIntegrationTests.cs, keeping the
same partial class and test identities. Only the direct snapshot contract file
is shared with the Raven parity project. The combined snapshot/token/fragment
run now passes all 25 tests (`macro-input-snapshot/restored-integration.log`).
No original integration coverage is removed from the final tree.


### Macro parameter reflection foundations

Ported MacroParameterDescriptor, MacroParameterTypeDisplay and the reflection
portion of MacroExpressionTypeFacts ahead of MacroParameterBinder. Extracted
Compilation-based constraint resolution into a C# partial without changing its
implementation; it remains an explicit outstanding host port. MacroFacts now
delegates type formatting to the independent helper. Both descriptor sources
are sealed record classes with their constructor/getter shape retained.

The first Raven probe rejected use of a nullable output after NotNullWhen(true).
This matches the documented deliberate nullability boundary, not a compiler
regression: use an explicit if-let capture, with the corresponding safe C#
pattern guard. No null-forgiving workaround or language change was introduced.

Validation: 13 baseline tests; both core framework builds; 2,391 C# parity tests;
34 focused/adjacent tests; 21 shared C# tests against the Raven source group.
Coverage includes primitive/nullable/facade display, exact generic definition
recognition, failed-output nulls, descriptor equality/hash/getters/overrides and
reflection construction preserving syntax and semantic type. The standalone
harness aliases its newly compiled MacroParameterRole to disambiguate the older
preserved reference. Evidence: artifacts/compiler-port/macro-parameter-foundation.
Formatting and diff checks pass. Modern .NET only; no native neoCLR execution or
RavenDoc generation. Full integration snapshot 0ac41906c is still running and
predates this slice. Next dependency-ordered component: MacroParameterBinder.


### Macro parameter binder

Ported all of MacroParameterBinder: ordered positional/named validation,
duplicate/unknown/missing argument detection, semantic expression constraints,
source syntax projection, nullable/enum/constants and invariant-culture
conversion. C# production behavior is unchanged. Raven uses explicit typed
captures for nullable values and a mutable local for nullable target unwrapping,
keeping parameters immutable. Diagnostic formatting calls the same symbol
formatter directly; no host or semantic stub is introduced.

Validation: 33 baseline cases; 23 new shared cases pass against Raven; all 2,414
C# parity tests pass; 34 focused/adjacent cases pass (before adding the final
optional/missing-type contract, also covered by both parity runs). The Raven
source group emits successfully. Coverage includes case-sensitive names,
positional/name collisions, diagnostic IDs, optional omission, overflow,
unsupported conversions, nulls, enum runtime types, syntax identity, implicit
versus explicit semantic conversions and missing semantic types. Formatting and
diff checks pass. Evidence: artifacts/compiler-port/macro-parameter-binder.
Modern .NET only; no RavenDoc or native neoCLR execution. The separate full
integration build at 0ac41906c remains live and predates this port.


### Macro assembly metadata discovery

Ported MacroAssemblyMetadata in full, preserving PE reader lifetime, exact marker
matching for MethodDefinition and MemberReference constructors, assembly naming,
reference enumeration and guarded metadata failures. Raven uses match for handle
classification and the existing failure predicate for all three readers. The C#
implementation remains unchanged; no plugin execution or host stand-in is needed.

Validation: 45 MacroReference baseline cases; successful Raven source-group
emit; eight shared C# tests pass against both implementations; all 2,422 C# parity
tests pass. Generated PE fixtures cover local/referenced marker constructors,
namespace/name mismatches, ordered reference names, exclusive reopening after an
early return, unmarked assemblies, netmodules and missing/malformed files. Tests
are explicitly Target=DotNet because these contracts concern CLI metadata.
Formatting and diff checks pass. Evidence: artifacts/compiler-port/macro-assembly-metadata.
No RavenDoc generation or native neoCLR execution. Full integration at snapshot
0ac41906c remains live and predates the recent macro slices.


### Macro declaration contracts

Ported the four declaration attributes and MacroDefinitionDescriptor. The latter
is now a record class in both sources; constructor/getter shapes and underlying
field equality are preserved. Attribute validation and AttributeUsage metadata
remain unchanged. The first translation incorrectly used Raven sealed classes
for attributes; cross-language construction tests caught their abstract metadata.
Corrected to ordinary Raven classes, which are sealed by default. This is the
documented inheritance distinction, not a compiler bug.

Validation: 19 baseline cases; both core builds; 2,432 C# parity tests; 29 focused
cases; ten shared C# cases against the emitted Raven source group. Tests verify
usage/inheritance metadata, constructor defaults/errors, descriptor identity,
equality/hash/getter shape and token-body derivation. Formatting/diff checks pass.
Evidence: artifacts/compiler-port/macro-declaration-contracts. Modern .NET only;
no RavenDoc or native neoCLR execution.

### Full integration 0ac41906c result

The existing full build completed unsuccessfully after 48:41. Required fresh
build and C# parity stages passed; full Raven parity did not run. The earlier
union override errors are absent. Remaining diagnostics are concentrated in
macro source resolution: non-generic imported ExpressionSyntax loses to the
current namespace's ExpressionSyntax<T> across the all-source compilation,
with a nullable error cascading through MacroArgument. This is not reproduced
by the smaller source groups. Preserve the immutable snapshot and logs at
artifacts/compiler-port/integration-0ac41906c. Next: reduce the all-source lookup
case and fix the compiler; do not rename or qualify the port to conceal it.


### Source imports with bootstrap metadata duplicates

Reduced the 0ac41906c integration failure to three small source files plus the
C# compiler reference. Without the reference, nullable ExpressionSyntax binds;
with the reference, two false RAV0305 diagnostics appeared. The namespace's
already-declared source type and bootstrap metadata type survived as separate
candidates during completion-suppressed lookup. Filter only matching metadata
counterparts by full metadata name before arity selection, keeping source identity
and avoiding completion re-entry. No qualifications or renamed port types hide
the issue. The shared binder is not yet translated, so no Raven duplicate exists.

Validation: six baseline cases; the two-case repro failed only with bootstrap
metadata before the fix; all eight arity tests now pass and assert the selected
symbol belongs to the source assembly. Both core builds, all 66 import-suite
cases and 2,432 C# parity tests pass. Existing same-arity shadowing, import
ambiguity, missing arity and expression lookup tests remain green. Formatting and
diff checks pass. Evidence: artifacts/compiler-port/source-import-arity.
A new immutable full integration snapshot will include this fix and all recent
macro ports; the earlier full integration result remains a failure, not a pass.
No native neoCLR execution or RavenDoc generation.


### Macro signature snapshots

Ported MacroSignatureHelp and MacroSignatureParameter as record classes in both
sources. Preserved internal construction, getter-only metadata, all normalized
fields, default display text, active parameter values and default/empty array
distinctions. Record equality retains object and ImmutableArray semantics. This
ports the result contracts; MacroSignatureHelpService still requires the compiler
host and is not claimed complete.

Validation: five existing signature-help baseline tests; both core framework
builds; all 2,440 C# parity tests; 13 focused/adjacent cases; eight shared cases
against Raven. Tests verify stored fields, equality/hash, reference-valued defaults,
negative/out-of-range active indexes, array distinctions and constructor/property
metadata. Formatting and diff checks pass. Evidence:
artifacts/compiler-port/macro-signature-contracts. Modern .NET only; no native
neoCLR execution or RavenDoc generation. The 01ee6ded6 full integration run is
live in its required-build phase and predates this snapshot-contract slice.


### Local macro syntax classifier and partitioning

Ported LocalMacroSyntaxClassifier and LocalMacroSyntaxPartition, including whole
file classification, assembly markers, method shape checks, transitive helper
selection, source positions and both projections. The implementation retains
lexical interface-name matching and does not stub the executor. Raven uses match
for alternatives and let-else for captures used after guards. C# behavior is
unchanged. ParseOptions are snapshotted during parsing; tests use their existing
semantic-equivalence contract rather than incorrectly requiring object identity.

Validation: 45 MacroReference baseline tests; successful Raven source-group emit;
15 new shared cases pass against Raven; all 2,455 C# parity tests pass. Coverage
includes class/record/struct markers, empty and consumer-only files, assembly
marker scope, transitive helper discovery, offset/newline/path/options preservation,
namespace braces, method arity by Expand count and invalid positions/null input.
Formatting/diff checks pass. Evidence: artifacts/compiler-port/local-macro-classifier.
No native neoCLR execution or RavenDoc generation. Integration 01ee6ded6 passed
its required build and C# parity and is now compiling the full Raven assembly;
that snapshot predates this classifier slice.


### Attached macro context core and host adapter

Ported AttachedMacroContext's syntax, argument projection, cancellation and
location-based diagnostics. The C# public constructor and host properties move
to AttachedMacroContext.SemanticModel.cs, using a real argument-services adapter.
The internal constructor supports the Raven core without substituting fake
Compilation/SemanticModel behavior. Public syntax/compilation/model validation
order is retained; core target/current guards remain intact. The context stays
an inheritable class, not a record, because its base carries mutable diagnostics.
The Raven host partial is explicitly still outstanding.

Validation: 15 baseline cases; both core framework builds; 2,459 C# parity tests;
21 focused/adjacent tests including the real semantic-model adapter; four shared
contract cases against Raven. Tests cover authored source coordinates, order,
named/unnamed arguments, cancellation, default/explicit diagnostic locations,
required inputs and real literal semantic typing. Syntax-list retrieval may
produce distinct wrappers in C#; assertions therefore preserve tree/span/text
rather than requiring identity across separate list retrievals. Formatting and
diff checks pass. Evidence: artifacts/compiler-port/attached-macro-context.
Modern .NET only, with no RavenDoc or native neoCLR execution. Full integration
01ee6ded6 is still live and predates this slice. Next: the freestanding context
core, then execution context and executor contracts.


### Freestanding macro context core

Ported FreestandingMacroContext's full invocation-facing core: carrier projections,
expression/argument-list normalization, diagnostics, cancellation and file input
tracking. Extracted host constructors/properties into a C# partial, preserving
public APIs and validation order. Attached and freestanding contexts share one
real SemanticModelMacroArgumentServices adapter; construction stays lazy. The
Raven host partial remains explicitly outstanding. These contexts retain class
identity and mutable diagnostic/dependency state.

Validation: three baseline cases; both core builds; 2,466 C# parity tests; seven
shared cases against Raven; 20 adjacent cases including both host adapters and
typed-expression macros. Shared coverage exercises all five carrier forms, named
arguments, locations, relative successful/missing reads and immutable dependency
snapshots. The original unregistered member invocation fixture yields an error
type from GetMacroArgumentType itself; the adapter test preserves that model
result. A separate expression-context test proves real non-error semantic binding.
No model result was simulated to make the port pass. Formatting/diff checks pass.
Evidence: artifacts/compiler-port/freestanding-macro-context. No native neoCLR
execution or RavenDoc generation. Full integration 01ee6ded6 remains live and
predates this slice. Next: MacroExecutionContext and IMacroExecutor.


### Erased macro executor and execution context

Ported IMacroExecutor and MacroExecutionContext in full, building on the context,
argument-conversion, result and metadata ports. C# production code is unchanged.
Raven uses explicit branch captures for context/target/declaration and optional
argument retrieval; type constraints and generic conversion semantics remain
intact. The invocation execution scope retains class identity because it refers
to mutable context and diagnostics services.

Validation: eight baseline cases; successful Raven source-group emit; five new
shared C# tests pass against Raven; all 2,471 C# parity tests and 13 focused cases
pass. Tests exercise named precedence and case sensitivity, positional filtering,
defaults/errors, nullable reference and nullable value generic results, numeric
widening, context and syntax identity/cast failures, executor metadata defaults
and C# implementation dispatch through the Raven interface. Standalone aliases
select newly emitted enum types over the preserved reference where both exist.
Formatting/diff checks pass. Evidence: artifacts/compiler-port/macro-execution-context.
Modern .NET only; no native neoCLR execution or RavenDoc generation. Integration
01ee6ded6 remains live and predates this slice. Next: method-macro classification
and reflection adapter dependencies.


### Method macro discovery and reflection facts

Ported MethodMacroFacts: declared-method discovery, application and attachment
classification, source categories and normalized parameter metadata. Both sources
use MacroParameterTypeDisplay directly rather than the unported MacroFacts host.
TryGetExpandMethod now annotates its intentional failed null with a nullable out
parameter and NotNullWhen(true), removing the C# null suppression without changing
runtime behavior. Target classification priorities and fallback masks are intact.

Validation: 66 baseline cases; both core builds; 2,493 C# parity tests; 51 focused
cases; 22 new shared cases against Raven. Reflection fixtures cover executor
exclusion, inherited/static/overloaded/generic methods, syntax target families,
attached return/context classification, injected versus invocation ordinals,
optional values, type display and conditional nullability metadata. Formatting and
diff checks pass. Evidence: artifacts/compiler-port/method-macro-facts.
Modern .NET only; no native neoCLR execution or RavenDoc generation. Integration
01ee6ded6 is still live and predates this slice. Next: MethodMacroExecutorAdapter,
including expression-tree invocation and normalization of expansion results.

# Raven idioms to revisit after the compiler port

During the port, record a candidate here when translating it directly makes
parity easier to establish, but a different Raven representation could make
the finished compiler easier to maintain. Include the member, the proposed
change, the reason to defer it, and a test that would detect a change in
behavior. Mark an entry resolved with the implementing commit when it lands.

## Deferred proposal for conditional access (2026-12-15)

[Issue #1290](https://github.com/marinasundstrom/raven/issues/1290) proposes
two changes for `Result` and `Optional` chains. Treating a newline between
`?` and `.` as conditional access could change when a failure returns from
the enclosing function. Selecting `Then` for compatible carrier results
could remove a layer of nesting that callers depend on.

Keep existing behavior during the port. Before adopting either change,
compare same-line and multiline chains, check inferred types for compatible
and different error types, and test which calls run after failure. Include
a final standalone `?` to distinguish propagation from conditional access.

## Deferred syntax proposal: binding-first patterns

Author direction, 2026-11-13: defer a possible `name @ pattern` form for binding
the whole value matched by a pattern. The intended token is `@`, not `&`.
This is a proposal, not supported Raven syntax or an instruction to rewrite the
port. Existing `if let`, `is` and whole-pattern designations remain in use.

Revisit the proposal separately, including binding scope, narrowed type,
mutability, precedence with `and`/`or`/`not`, escaped identifiers and consistency
across conditional bindings and match arms. Validation must preserve one-time
input evaluation and introduce the name only when the complete pattern succeeds.
Assess readability where the whole matched value is needed; do not apply it
mechanically to every conditional or pattern.

## Performance candidates to profile

Track both expensive individual operations and small computations repeated on hot
paths. For each candidate, identify the code location and repeated work, distinguish
observed frequency from a profiling hypothesis, and describe the intended reuse
scope. Record the behavior, mutation, concurrency or invalidation checks that make
the change safe. Prefer local reuse before extending cache lifetime; keep equivalent
C# and Raven implementations aligned while both are maintained.

- `OverloadResolution.Resolve` now reads explicit type arguments from
  syntax at most once per call. The contract test counts lookups with
  both empty and populated results. Profile overloaded calls before
  considering further caching. Keep results local to one resolution.

- `TypeMemberBinder.BindPropertyDeclaration` looks up same-name members
  for declaration reuse and again for duplicate diagnostics. Measure the cost
  on partial types with generated properties. The first lookup can merge
  declarations and registering the property can change the member set.
  Only reuse candidates if those mutations and recursive binding preserve
  duplicate detection. Check `ExplicitPropertyIdentityTests`,
  `PartialPropertyTests` and `PropertyOverrideChainQueryOrderTests`.

- `TypeMemberBinder.FindInheritedMethod` asks the semantic model to admit
  a matching member before inspecting each base type. Profile how often
  `TryEnsureSourceTypeMemberSignatureDeclared` scans both value members
  and methods for this lookup. Consider a method-only path that avoids
  materializing unused member arrays. Preserve base-header completion,
  generic substitution, reentrant lookup and both partial declaration
  orders. Check `InheritedMethodSignatureTests` and
  `PartialGenericOverrideQueryOrderTests` before and after the change.

- Indexer read diagnostics now reuse candidates from the failed lookup.
  If profiling identifies more repeated work, measure the separate integer
  probe for an implicit index and the read fallback for a write. Keep
  their results separate from the authored read and avoid caching symbols
  across edits.
- `Binder.ConstructGeneric` copies immutable arguments to the public
  `NamedTypeSymbol.Construct` array parameter. Source and imported types
  then copy that array back to immutable storage. Measure construction
  frequency before introducing an internal immutable overload. Keep the
  public array boundary defensive, test caller mutation and preserve
  containing substitutions and custom symbol construction in both sources.
- `SourceNamespaceSymbol.GetMembers(string)` in both sources: a managed stack
  from the 2026-12-03 full port rebuild with `373bb8ed5` caught declaration binding
  in `ListWhereIterator.ToArray` through this method and merged-namespace lookup.
  The current name predicate captures a closure, and each call materializes its
  result. Evaluate direct traversal with lazy result storage, especially for
  missing names; preserve ordinal name matching, duplicate order, immutable
  result snapshots, locking, and visibility of later `AddMember` calls. Keep
  declaration completion behavior unchanged. This single stack establishes that
  the path executes during the build, not its frequency or share of allocations;
  measure hits and misses before claiming a performance gain or adding an index.
  A separate .NET 11 allocation probe with 129 namespace members and 10,000
  warmed queries measured 152 bytes per miss, 184 per single match and 192 per
  two-match result. A direct scan with a lazy immutable-array builder measured
  0, 152 and 160 bytes respectively, preserving result sequence in these cases.
  These are thread-local allocation measurements, not build-time speedups; the
  probe is under `artifacts/compiler-port/main-reconciliation-20261202/` as
  `source-namespace-allocation-probe`. Shared source-container contracts now cover
  named-query snapshot ownership, ordinal matching, duplicate order and later
  registration without triggering declaration completion. All 14 cases pass in
  C# and the preserved Raven library (the existing 13-case baseline passed in
  each); no production lookup optimization has landed yet.

- `PEModuleSymbol.ResolveMetadataMember` / `ResolveTypeFromAssembly`: a 15-second
  sampled-thread-time profile of the 2026-12-03 `373bb8ed5` host while binding the
  full port attributes about 55% of that interval inclusively to metadata-member
  resolution, with about 37% at reflection assembly-qualified type-name loading.
  The source-namespace named lookup above accounts for about 1% in this interval.
  Positive type results are cached; misses still reach `Assembly.GetType`.
  The module now uses a pair of existing strings for the assembly identity
  and metadata name. On .NET 11, 100,000 warmed probes for a missing
  `System.Collections.Generic.RavenAbsent` in the System.Runtime reference
  assembly allocated 784 bytes per lookup, down from 1,048. Reflection
  alone allocated the remaining 784 bytes. This measures a single name,
  not overall bootstrap time.
  Investigate repeated misses and forwarded-type resolution before introducing
  negative caching. A missing result must not hide a later dynamic type,
  recoverable metadata load, provider update, or newly resolvable forwarder.
  The existing metadata type index can contain only the loadable subset after
  `ReflectionTypeLoadException`, so absence there is not authoritative. Preserve
  module order/replacement, type identity and namespace fallback in both sources.
  Evidence: `binder-fixed-binding.nettrace`, its Speedscope conversion, and
  `binder-fixed-binding-costs.txt` under the reconciliation artifact directory.
  Percentages overlap for inclusive frames and describe this sampled interval,
  not whole-build CPU shares or a measured speedup. No cache change has landed.

- `RuntimeUnitProjection.Apply`: profile repeated unit-literal validation and
  target-name/module lookups in Map before introducing local memoization. Any reuse
  stays within one projection call and must account for the mutable Cecil graph,
  preserve first-failure ordering and distinguish wrappers, storage positions and
  no-result returns. The component tests exercise shape/ownership and branch behavior;
  no hot-path frequency or speedup has been measured.

- `CliRuntimeContract.ResolveTypeOf` / `ResolveFunctionInfo` and .NET slice member
  selection: measure repeated configuration/emission calls and member enumeration
  before sharing resolved descriptors. Candidate descriptors contain snapshot-owned
  symbols and can depend on source completion; a cache must not live on a reused
  target contract or hide later declarations. Local uniqueness scans may avoid
  temporary arrays, but preserve ambiguity rejection and query/evaluation order.
  No hot-path frequency or allocation reduction has been measured for this port.

- `BlockBinder.TryBindSameNamedStaticDataReceiver`: profile type-name lookup on
  ordinary member receivers now that collision handling also covers static fields
  and properties. Any shortcut must preserve aliases, keyword type names, generic
  types and lexical value precedence. Reuse binder-owned lookup results where safe;
  do not assume the declared type's display name must equal the receiver spelling.
  The cold semantic receiver path similarly needs member context before caching a
  type/value answer. Frequency and lookup cost remain unmeasured.

- `NeoClrCliProfile.CreateOptions`: measure how often callers recreate the preset
  and the allocations from its sequence of immutable `With...` copies. A single
  construction could avoid intermediate options if an appropriate internal factory
  is justified. Preserve all target contracts, the distinction between configured
  and default returned-value handling, fresh preset identity and collection comparers
  in both sources. Do not replace the preset with a shared singleton merely to avoid
  allocations; no hot-path frequency or speedup has been established yet.

- `EmitOptions.WithBackend` / `WithManifestResources`: profile repeated AssemblyName
  reconstruction before reusing the stored identity string. Incomplete identities
  currently fail during copying as well as on property access; a direct string copy
  skips validation and changes behavior. Preserve those failures or deliberately
  redesign validation with compatibility tests. Do not assume defensive-copy work
  is redundant merely because the underlying string is immutable.

- `DotNetHostRuntime.EnsureTrustedPlatformAssembliesCached`: measure repeated
  AppDomain assembly snapshots and name reads during platform-path initialization.
  Before batching the scan, test assemblies loaded during initialization and
  concurrent callers: the existing process-wide flag is set before population
  completes. Preserve fallback/retry behavior and avoid treating a partial snapshot
  as permanently complete. The path resolver now computes each candidate filename
  once; its directory enumeration remains uncached so filesystem changes are visible.

- `DotNetSemanticDataLoader.LoadReference`: measure repeated runtime-assembly
  registration before combining calls. Registration also participates in fallback
  loading and retry behavior; preserve failure handling, path selection and
  per-host lifetime. The local setup path already uses a case-insensitive set for
  membership while retaining ordered reference paths. Neither change justifies a
  shared symbol cache across compilations.

- `ReflectionTypeLoader.ResolveType` array branch: repeated runtime-array resolution
  currently creates a new wrapper. Measure allocations before adding interning;
  verify source-owned core completion, base-type/interface readiness, array rank
  and fixed-length annotations first. Preserve the distinction between raw runtime
  shape and member-specific nullable/fixed-length metadata. Do not retain incomplete
  results merely to make identity match other cached shapes.

- `ReflectionGenericArgumentExtensions.SliceGenericArgumentsPerLevel`: measure
  per-level LINQ iterator/array allocations before replacing Skip/Take with direct
  copying. Preserve outer-to-inner argument ownership, empty levels and truncation
  behavior when given a partial or inconsistent chain. Keep this separate from
  reflection cache identity corrections; avoid caching caller-owned chain data.

- `CompilationSymbolLookup` internal reference loops: `Compilation.ReferencedAssemblySymbols`
  exposes the module's immutable array as `IEnumerable`, boxing the collection and
  its enumerator. A .NET 11 probe over an initialized one-reference compilation
  measured 5,600,000 bytes for 100,000 warmed enumerations through that property,
  versus zero through `Compilation.Module.ReferencedAssemblySymbols`; both yielded
  the same count. Consider the typed module array in internal loops while retaining
  the public API. Validate reference order, initialization, selected target modules,
  forwarding and lookup misses before applying the change, and measure real lookup
  frequency before claiming a compilation speedup. Do not combine this local change
  with source/import lookup caching: declaration registration and fallback ordering
  require separate correctness evidence. Probe: `/tmp/raven-reference-enumeration-probe.log`.

- `PEModuleSymbol.GetType` / `ResolveFromAssemblySymbols`: profile repeated assembly
  identity and metadata-name construction on uncached cross-assembly lookups.
  Consider one per-call identity snapshot before another cache. Preserve full
  assembly version/culture/key checks, direct-reference precedence and the dynamic
  provider fallback; do not cache a miss before reference discovery is complete.

- `PENamedTypeSymbol` attribute queries: several lazy feature checks enumerate
  type metadata separately. Measure repeated attribute reads before sharing a
  per-symbol snapshot or index. Preserve deferred enumeration, metadata-load
  failures/retries, ordinal name matching and collectible load-context lifetime;
  the shared contracts currently prove that separate enumeration reads metadata
  again. Avoid eager constructor work or silently changing that failure boundary.

- `UnionFieldUtilities.TryGetPayloadField`: a failed case-specific lookup scans
  members again for the first payload field and normalizes names again. Consider
  retaining the first fallback in one scan. Preserve case-specific precedence,
  first-field fallback ordering and lazy member completion; add lookup-count
  coverage before changing the shared C# and Raven implementations. Also measure
  long metadata names before selecting a bounded stack-allocation strategy.

- `PENamedTypeSymbol.SpecialType`: profile repeated provider classification before
  caching its result per symbol. Preserve target/import options, metadata load-context
  lifetime, exception behavior and the distinction between an uncached value and
  `SpecialType.None`. Verify repeated ordinary, array, async-provider and neoCLR CLI
  tuple cases; do not introduce a global reflection-type cache.

- `PEClosedHierarchyMetadata.TryReadTypeNames`: framework closed roots each scan
  their declaring module's types and read base types. Profile repeated roots from
  the same module before adding a direct-subclass index owned by metadata state.
  Preserve module/load-context identity, generic definition matching, collectible
  assembly lifetime and failure behavior; incomplete type loading must not silently
  establish an exhaustive family. Test multiple roots, generic roots and missing
  dependencies before changing discovery or caching.

- `PENamespaceSymbol.GetMembers(name)` / `LookupType` / `IsMemberDefined`: named
  metadata discovery is cached, but each query still scans the member list.
  Profile namespace sizes and repeated name queries before adding a name index.
  An index must stay synchronized with AddMember during partial loads and retries,
  preserve overload ordering and provider selection, and avoid freezing incomplete
  results. Extend namespace contracts with concurrent registration and ambiguity
  cases before changing storage.

- `PEMethodSymbol.ExplicitInterfaceImplementations` / `HasSameSignature`: the result
  is already cached per symbol, but the first lookup may repeatedly read method
  signatures while scanning interface candidates. Profile candidate counts and
  reflection reads before sharing a signature snapshot or index. Preserve generic
  parameter equivalence, constructed interface identity, unreadable metadata
  behavior and metadata-load-context lifetime. Extend the shared method contracts
  with overloaded generic interfaces and missing dependencies before changing it.
- `SymbolExtensions.LookupIdentity`: recursive full keys allocate strings and sort
  structural set constituents. Measure actual call frequency before caching keys.
  Source signatures may still be completing; a cache must not freeze incomplete
  state or make shallow provider keys resolve types. Preserve definition/view
  distinctions, generic arguments and order-independent structural identities with
  the shared lookup contracts and incremental semantic-model tests.

These are profiling candidates, not measured bottlenecks. Prefer verified local
reductions of repeated work during porting; defer changes requiring broader cache
ownership or invalidation decisions.

### Follow-ups from the compiler-port allocation trace

The 2026-12-02 full-port trace after `5bb810b5a` identifies further allocation
callers while declaration binding is active. Address safe local reductions during
porting; these notes do not require waiting until the port is complete. The trace
is a sampled interval, not a whole-build timing or a passing integration result.

- `CompilationSymbolLookup.EnumerateGlobalNamespaceRoots`: the public
  `Compilation.ReferencedAssemblySymbols` enumerable boxes its underlying
  `ImmutableArray`. Resolved in the 2026-12-03 scope-collection slice by iterating
  `Module.ReferencedAssemblySymbols` directly. Public API, setup, source-first
  order and target ownership remain unchanged.
- `Compilation.HasTopLevelAttributeSyntax`: the `SelectMany` pipeline over syntax
  lists appears in boxing stacks. Evaluate direct nested traversal, preserving
  attribute-name recognition and early exit. Cover aliases, qualified names and
  ordinary types that must not become namespace member containers.
- `Binder.GetImportedScopesForTypeResolution`: even after removing redundant list
  copies, every binder level enumerates global roots and checks for duplicates.
  Resolved in the 2026-12-03 scope-collection slice: one query-owned collector,
  global roots added at the root binder, nearest imports before ancestor scopes.
  Nested import contracts preserve order, reference identity, input ownership and
  declaration-suppression changes. No scope list is cached across queries.

### Remaining namespace-discovery costs after scope collection

The full-port retry with `620db8542` and `38f6e4b1d` still spends substantial
sampled time in declaration binding and extension-member discovery. Its trace
shows the following candidates; none is a completed optimization or proof that
full Raven parity passes:

- `Compilation.GetNamespaceMemberContainers`: resolved on 2026-12-03 by
  classifying before duplicate suppression and lazily allocating the container
  set. Ordinary types no longer incur recursive identity hashing. Preserve this
  behavior when Compilation is translated; the remaining candidates below are
  still open.
- `PENamedTypeSymbol` namespace-container classification repeatedly calls
  `GetCustomAttributesData`. Evaluate per-symbol reuse in both C# and Raven, but
  preserve retry behavior when attribute types or metadata are temporarily
  unresolved. Do not cache a resolution failure as permanent absence. Keep the
  exact runtime-container marker distinct from the broader language marker.
- `MergedNamespaceSymbol.LookupType` now avoids candidate collections on
  misses and single named matches in both implementations (`03fa7439b`).
  Check remaining traversal costs in `SourceNamespaceSymbol.LookupTypeDeclared`
  separately. Preserve ordering, arity rules and declaration-state freshness.
- A 2026-12-29 sample of the Raven source graph showed
  `CompilationSymbolLookup.GetExtensionConversionContainers` walking nested
  source types via `SourceNamedTypeSymbol.GetMembers()`. This takes a distinct
  snapshot of all members to discover nested types. Both implementations
  now reuse that snapshot until membership changes. A direct implementation
  of `INestedTypeDiscovery` would also affect constructed generic owners
  and declaration-suppressed extension lookup. Revisit a type-only index
  only if profiling still points to this traversal. Measure retained memory
  on the full graph as well as allocations in repeated reads.
- The repeated whole-compilation
  global-import scan was resolved separately on 2026-12-03 with a syntax-only
  compilation snapshot, preserving order, duplicate locations and edit freshness.

Evidence: `artifacts/compiler-port/main-reconciliation-20261202/` contains the
`compiler-after-root-traversal` trace and `root-traversal-allocation-paths.txt`.
Sampled thread time is not a controlled whole-build or CPU-time comparison.

### Metadata lookup during emitter-port integration

A ten-second SampleProfiler trace of the .NET bootstrap compiler building Raven
at `9a04def4e` (2026-12-03) captured active diagnostic binding. Type loading appears
through `PENamespaceSymbol.LookupType`, `PEAssemblySymbol.GetTypeByMetadataName`,
and `PEModuleSymbol.ResolveMetadataMember` / `ResolveTypeFromAssembly`, reached
from imported-scope lookup. The namespace lookup falls back to reflection when its
loaded member set has no selected matching type. Investigate repeated misses and
forwarded types before changing this path; preserve declaration selection, generic
metadata names, forwarding, dynamic providers and retry after incomplete resolution.
A miss cache needs its own lifetime/invalidation contract and tests in both source
implementations. The observation does not justify making a miss permanent.

A separate managed stack captured boxing in `Compilation.ReferencedAssemblySymbols`
from `CompilationSymbolLookup.GetMetadataNamespacesFor`. This reinforces the typed
module-array candidate above; the public enumerable contract need not change.
These are follow-ups, not applied optimizations. Neither the short trace nor its
thread wait samples establish whole-build CPU shares or a measured speedup.

Evidence: `/tmp/raven-codegen-integration-symbolized.nettrace`; the report, selected
call paths and managed stack are preserved under
`artifacts/compiler-port/codegen-integration-20261203/`. The integration build was
still running when sampled; this evidence does not establish a successful build.

## Open candidates

| Source | Change to evaluate after parity | What the change must preserve |
| --- | --- | --- |
| `OverloadSpecificity.IsMoreSpecific` | Consider small helpers for receiver, callback-result and argument-conversion comparisons after the direct algorithm has integrated. Keep the C# and Raven phase boundaries comparable. | Preserve early-return ordering, per-argument cancellation, target-owned inhabited-result policy, normal params restoration and ambiguity when arguments disagree. Run shared specificity contracts and compiler-level overload/runtime suites. |
| `SealedHierarchyFacts.TryGetCaseDefinition` | Consider a private union result with distinct cases for an unknown hierarchy, a known hierarchy with no matching case, and a found case. The current Boolean and two output parameters encode these three outcomes. Keep the shared signature during the port so the existing C# tests exercise it directly. | Preserve the root even when the case is absent, ordinal case-name lookup, and all three outcomes covered by `SealedHierarchyLookupTests`. |
| `SealedHierarchyFacts.ProjectCaseTypeToHierarchyArguments` and `TryCollectTypeParameterSubstitutions` | Use a half-open `for index in 0..count` loop for the paired argument arrays. The initial translation keeps the C# traversal recognizable while generic projection is being validated. | Check arity before indexing, stop at the first conflicting substitution, and retain empty-range behavior. Run the shared projection tests. |
| `SemanticFacts.SatisfiesTypeConstraintCore` | Evaluate a guarded match on the argument and bound together. This could put the structural-union and intersection rules in one ordered list. The current sequence makes it easier to compare evaluation order with the bootstrap compiler. | Preserve precedence when both operands have a structural shape, lazy constraint reads, and the recursion bound. Run the shared generic-constraint tests for both implementations. |

## Conventions already used during translation

Use `match` for mutually exclusive alternatives on one value. A statement suits
visitor dispatch. An expression suits selecting a member's type. A `when`
guard belongs on the arm whose condition it qualifies. For a guarded bound
pattern, the walker must visit each present child, so its two optional-child
checks remain independent. When visitors are generated, change the generator
and verify the emitted Raven through the normal parity project.

The [porting policy](raven-port-progress.md#layout-and-translation-policy)
and [bootstrap decision](decisions/0004-port-first-bootstrap.md) set the timing
for broader changes. Continue fixing compiler defects as the port exposes them.

## Capture review

Use `is` for Boolean pattern tests, `if let` for branch-local captures and
`let ... else` for required captures used afterward. Review surviving capturing
`if ... is` conditions during each port and the post-port cleanup; retain them
only where they communicate the intent more clearly, such as a cohesive
short-circuit condition. Preserve evaluation order and single evaluation of
properties. The C# counterpart may retain its natural pattern-capture syntax.

## Nullability and formatting review

Repeat the [intentional-nullability audit](bootstrap-procedure.md#intentional-nullability-is-a-porting-directive)
across the ported compiler and its retained C# counterpart. This is a required
cleanup check, not a reason to defer known annotation defects during porting.

- Annotate intentionally absent inputs, results, stored state and collection
  elements in both languages, including generator output. Distinguish accepted
  absence from defensive checks on required non-null inputs.
- Review suppressions and sentinel nulls. Prefer accurate nullable contracts and
  small guard/binding rewrites; document any remaining proven invariant. Preserve
  evaluation order and exception behavior, with shared null/non-null coverage.
- Respect Raven's stricter null rules. Do not assume that C# acceptance alone
  proves the Raven translation is safe, or that defensive `?.` makes a nullable
  annotation unnecessary.
- Check same-line opening braces, multiline nonempty bodies, declaration spacing
  and immutable `let` bindings. Keep retrospective formatting in its own commit;
  annotation or behavioral fixes receive separate review and relevant tests.

Complete this audit before freezing C#. Subsequent ordinary cleanup follows the
Raven-only maintenance policy; the retained bootstrap seed is not routinely
restyled or reannotated after the freeze.

## Constructor and equality review

During translation and the post-port review, consider primary constructors for
simple initialization in both maintained implementations. Preserve constructor
signatures, validation order, property storage, nullability and accessibility.
Review records independently where value semantics suit the type; retain class
or struct representation and keep identity-bearing IR objects as ordinary
classes. Follow the [constructor policy](bootstrap-procedure.md#prefer-primary-constructors-when-they-clarify-initialization)
and validate each adoption with shared tests rather than applying a blanket rewrite.

## Native neoCLR host preparation

After the [compatibility package and C# lock](bootstrap-procedure.md#long-term-goal),
review host dependencies and explicit absence/failure
contracts under the [native-host architecture plan](bootstrap-procedure.md#host-portability-architecture).
Keep conditional compilation at platform boundaries, inventory missing neoCLR
APIs, and use `Optional`/`Result` throughout shared compiler code. Keep .NET
exception translation in adapters. Preserve the nullable and exception
semantics of compiled programs. Validate absence, failure, cancellation, cleanup and
success paths before replacing an existing contract.

## Metadata normalization traversal

AssemblyReferenceNormalizer retains the C# pass ordering and matching Raven
translation. Review repeated `ModuleStillUsesReference` traversals when profiling
large emitted images. Any index must be rebuilt or updated after proxy replacement
and scope retargeting; caching a pre-rewrite result would remove live scopes or
retain obsolete ones. Preserve exact PE/PDB copying for unchanged images, recursive
signature wrappers and per-call ownership. Measure allocation and traversal cost
before introducing a shared index in both maintained implementations.

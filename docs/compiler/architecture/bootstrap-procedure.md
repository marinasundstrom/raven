# Staged bootstrap procedure

Before freezing the seed, review the [compiler API, language and legacy behavior proposals](post-port-design-review.md). Record a decision for each affected contract.

## Long-term goal

One Raven compiler source tree should build and run on .NET and neoCLR.
Write the shared compiler against neoCLR library conventions. On .NET, a
compatibility package provides those contracts over .NET libraries, with
compiler rewrites where the mapping experiments justify them. The compiler host and the target of programs it compiles remain
independent. .NET stays the default output target.

The five stages below reflect the author’s 2026-12-20 direction. We are in
stage 1. The numbered procedure sections below describe the work within and
across stages.

1. **Bootstrap on .NET.** Port `Raven.CodeAnalysis` directly to Raven and
   stabilize the C# implementation alongside it. Run the existing C# tests
   against both, repair shared defects in both and qualify a reproducible
   Raven self-rebuild before changing the compiler’s library model.
2. **Build the neoCLR compatibility package for .NET, then lock C#.**
   Keep both implementations active while evaluating the migration strategy.
   Implement any required rewrites in both compilers. Verify the Raven
   compiler can rebuild itself with the selected compatibility surface.
   Decide explicitly when to freeze C# as the trusted bootstrap seed.
3. **Make the Raven compiler idiomatic for neoCLR.** Migrate shared code to
   the neoCLR-style APIs, native Raven features and explicit outcomes without
   exceptions. Implement missing platform APIs in neoCLR alongside their
   contract tests. Keep the .NET build working throughout.
4. **Build and run the Raven compiler on both platforms.** Compile the same
   sources for .NET and neoCLR. Run each build on its intended runtime,
   exercise self-rebuilds and verify supported output targets separately.
5. **Benchmark both builds.** Use the same versioned inputs and verify output
   correctness before comparing cold startup, clean compilation, incremental
   edits, throughput, allocations and peak memory. Record runtime and compiler
   revisions, hardware, flags, warmup and repeated measurements. Compare the
   .NET build with the locked C# seed where workloads are equivalent.

The active component map, shared C# test harness and defect ledger are tracked in
[Raven compiler source port](raven-port-progress.md).

Author scope clarification, 2026-12-02: the source port primarily covers the
`Raven.CodeAnalysis` library: the compiler itself. Translating the language server,
editor, command-line tooling and other surrounding projects is deferred and is
not a prerequisite for completing this port. Keep the existing C# tooling and
generator output modes working. This boundary does not prevent fixes in those
projects when compiler integration, parity testing or stabilization requires them.
NeoCLR target and extended-metadata consistency remain part of the integrated
compiler effort; .NET remains the primary/default compilation target.

Author direction, 2026-12-02: compiler porting and metadata/runtime integration
are one bootstrapping effort, with porting still the main goal. Integrate changes
on the shared compiler line, retain .NET as the default, and carry applicable
corrections into both C# and Raven implementations. Track compiler discrepancies,
target validation and deferred gaps together. Metadata fixtures do not replace
full class-library and interpreter/JIT consumer gates, just as component parity
does not establish a complete self-hosted compiler. Preserve existing porting work
when reconciling branches; inspect ancestry and validate the combined result.
Finish the current neoCLR metadata integration and its validation gates first,
then resume the ordinary dependency-ordered porting procedure.
Author clarification, 2026-12-02: where semantics are shared, .NET and neoCLR
metadata persistence and emitted IL should follow the same foundational contracts.
Use standard metadata relationships and instruction behavior; document deliberate
neoCLR encodings and runtime representation differences rather than treating
import/emission gaps as target semantics. The unified effort
does not replace compiler porting with an indefinite metadata workstream.

Author clarification, 2026-12-02: reconcile Raven main into the existing compiler
port worktree before further porting, semantic fixes or general stabilization.
Preserve both histories, resolve architecture/API conflicts deliberately, carry
applicable main changes into the Raven sources, and validate the reconciled result.
This reconciliation gate takes priority over further metadata-gap work; finish
recording work already under validation, then address the branch split first.

Author clarification, 2026-12-02: the final integration is a merge of
`codex/raven-compiler-port` back into `main` after compiler porting, parity work
and stabilization are complete and validated. Reconciling main into the port
branch is an intermediate synchronization step, not completion of the port or
a substitute for that final merge. Keep the C# bootstrap source alongside the
Raven implementation, and retain .NET as the default target at integration.

Author clarification, 2026-12-02: after reconciliation, continue the extended
metadata-image work as part of compiler porting and stabilization. Fix neoCLR
extended-metadata gaps as they are encountered; the primary focus remains the
Raven source port and semantic parity with the C# compiler. Keep neoCLR target
behavior consistent with shared foundational semantics, carrying applicable fixes
across target implementations and both source languages. Retain focused metadata
regressions and target-specific execution evidence. Deliberate runtime encoding
differences must be explicit; unimplemented behavior is a gap, not an implicit
language divergence. This supersedes treating completion of all metadata work as
a separate prerequisite for every subsequent porting slice.

Author clarification, 2026-12-10: the immediate bootstrap goal is the Raven
compiler targeting .NET. During each slice, check whether shared semantics or
metadata contracts also affect neoCLR, especially the reader/writer APIs revised
for metadata-image alignment. Carry applicable corrections across both source
implementations and targets, without turning every .NET-only utility change into
a native runtime workstream. Report .NET parity, neoCLR metadata round trips and
native execution as separate evidence.

Both repositories maintain stable-main and bootstrap development tracks; these
are not target-specific compiler forks. Keep neoCLR bootstrap changes in its
`codex/raven-bootstrap` branch and dedicated worktree, based on current neoCLR main.
Sync stable-main improvements deliberately, and require compatibility with the
stable Raven-main compiler before integrating neoCLR bootstrap changes into main.
The existing dirty default-argument worktrees are not the current dependency.

This procedure implements [ADR-0004](decisions/0004-port-first-bootstrap.md).
It supersedes the earlier mandatory sequence of a frozen C# foundation,
Raven.Core API adoption inside C#, and only then a Raven source port. API adoption
inside C# may be useful, but is not a prerequisite for starting the port.

.NET remains Raven's primary/default output target. Compiler implementation
language, compiler host runtime, and compilation output target are independent
choices. The initial Raven implementation runs on .NET and retains the explicit
.NET and neoCLR targets. Moving its host to neoCLR later does not retarget ordinary
samples, templates or getting-started workflows, nor remove .NET output support.

## 1. Maintain two implementations during the port

Keep the original C# codebase and a Raven codebase side by side. They implement
one language and corresponding compiler contracts; this is not a permanent fork
of language semantics. Repository layout and project names are implementation
choices to settle when establishing the port, not prescribed by this document.

Port coherent, dependency-ordered components behind testable boundaries. Begin
with direct, reviewable translations that preserve recognizable correspondence,
compiler behavior and architecture. Avoid broad redesign, pervasive result-type
migration or aggressive idiomatic rewrites during the initial translation.
Idiomatic Raven remains the destination, not an obstacle to reaching parity.

Preserve Roslyn-like public compiler APIs where practical so existing callers and
tests can exercise both implementations. Keep semantic caching and incremental
state inside the compiler, and keep target policies behind explicit contracts.
The [target-boundary review](bootstrap-target-boundaries.md) tracks preparatory
refactorings; completion of every architectural cleanup is not a porting gate.

For each component:

1. Identify its input fixtures, public outputs and dependency boundary.
2. Translate it faithfully and run the same cases through both implementations.
3. Compare diagnostics, syntax, symbols, operations, metadata and observable
   runtime behavior as applicable.
4. Classify discrepancies before changing either implementation; C# is the
   working reference, not an infallible specification.
5. Keep the C# implementation available while resolving gaps and validating the
   Raven replacement. Record which implementation built and ran each case.

### Review control flow during translation

Keep opening braces on the same line and put non-empty control-flow bodies on
separate, indented lines, even for a single statement. Apply this to `if let`,
`if/else`, loops and generated Raven code; expression-bodied members and empty
bodies remain distinct forms. For example:

```raven
if let parent: NamedTypeSymbol = current.BaseType {
    pending.Enqueue(parent)
}
```

Keep retrospective formatting changes in their own commit, separate from
semantic changes and component ports.

A C# `for` loop whose body changes the induction variable must retain that control
flow. Use an explicit mutable index and `while` in Raven when necessary; replacing
it with range iteration can silently stop honoring skips. Cover escaped-character
scanners and other index-skipping loops with shared behavior tests.

Prefer a `match` statement when one value selects among several actions, and a
`match` expression when it selects the result. Put a branch-specific condition
in a `when` guard. Preserve first-match order, fallback behavior and the number
of times an expression is evaluated. Independent checks that can both succeed
must still both execute. Review the C# counterpart and use a pattern-based
`switch` statement or expression where it preserves the same behavior. Apply the same convention to generator output.

Review existing translations as well as new ones. Use shared C# tests that
exercise the alternatives and fallback. If a rewrite exposes a compiler defect,
add a regression and fix it before adopting the rewrite. Commit a retrospective
`match` pass separately from component ports and other control-flow cleanups.
Record larger candidates in the [post-port idiom list](post-port-raven-idioms.md).

Prefer `if/else` for a two-way choice and `if let` when a successful pattern
introduces a value used specifically in that conditional branch. Prefer linear
`let ... else` bindings when subsequent code needs the captured value. Use `is`
primarily for Boolean pattern tests, rather than to introduce captures through
an `if` condition; retain a capturing `is` only when it makes the intent clearer.
For example, a required downcast followed by normal processing is:

```raven
let assignment: BoundObjectInitializerAssignmentEntry = entry else {
    continue
}
```

The binding survives after the guard; use `if let` instead when processing belongs
only inside the successful branch. Keep nonempty bodies multiline.

Translate C# `virtual` members with Raven `virtual`; `open` applies to classes.
When porting derived types, check that overridden members retain virtual metadata
in both implementations, rather than relying on successful base-class compilation.

Use an expression when the branches select a result; retain statements for
actions and early exits. In C#, use the
closest safe equivalent: pattern bindings, ordinary `if/else`, or a conditional
expression. Existing equivalents need no cosmetic rewrite. Preserve null
handling, short-circuit evaluation and branch-local allocations, and evaluate
optional properties once when binding their values.

When translating value-returning C# assignments (including `??=` cache getters),
separate the assignment from the result in Raven: assignment yields unit.
Preserve lazy evaluation, single materialization and the existing cache identity.
Cover cold and repeated access with shared tests; a successful C# test alone
cannot establish that the translated getter compiles or returns its value.

When following statements require a successful pattern binding, prefer
`let pattern = expression else { ... }` over a negative `is` guard. The failure
block must exit with `return`, `throw`, `break`, or `continue`; keep nonempty
blocks multiline. For example:

```raven
let assignment: BoundObjectInitializerAssignmentEntry = entry else {
    continue
}
```

The closest C# equivalent remains `if (entry is not ... assignment) continue;`.
Verify both the matching path and the early-exit path before adopting a rewrite.

Commit a retrospective conditional pass separately from the `match`/`switch`
pass. Validate both implementations with shared C# tests covering successful
bindings, null or nonmatching inputs, and both result branches. The first passes
cover bound-tree traversal, numeric interval formatting, source-text history,
inheritance and sealed-hierarchy projection; the match pass also covers metadata
identity, syntax normalization and generated visitors. These are local cleanup
steps, not a requirement to rewrite every condition into the same form.

### Close bound-node families

Bound nodes form a compiler-owned closed hierarchy. Use sealed Raven roots and
intermediate families with explicit `permits` lists generated from the shared
model; concrete leaves are final. Preserve the corresponding C# closed-family
and sealed-leaf structure without dropping a bootstrap target framework.
Visitors and walkers remain extensible consumers of that hierarchy.
See [closed bound-node hierarchies](closed-bound-hierarchies.md) for the generator,
bootstrap framework compatibility and parity contracts.

Validate the actual permitted direct subtypes, leaf metadata and rejection of
unlisted subclasses, including generated partial declarations. A newly ported
node must enter the generated closure alongside its visitor and update methods.
Do not substitute open roots to work around missing partial-hierarchy support;
reduce and fix the compiler gap first.

## 2. Repair defects and gaps in both codebases

Porting is expected to reveal compiler bugs, missing language/API support and
runtime or library gaps. Reduce each failure, determine the intended contract,
and fix it at the owning layer. Do not compensate for wrong compiler behavior
with special-case Raven source merely to keep the port moving.

While both implementations are maintained, fix shared compiler defects in C#
and carry the corresponding correction into the Raven implementation. If the
component has not yet been ported, record the correction as a port requirement.
Add equivalent regression coverage for both. Fix a translation-only defect in
Raven without manufacturing an unrelated C# change. Required language/API gaps
must be implemented and documented consistently in both implementations as they
become applicable.

Use a porting ledger with these fields:

| Field | Record |
| --- | --- |
| Reproduction and provenance | Reduced source, original compiler-shaped workload, source commits and compiler artifacts |
| Expected behavior | Language/API contract, including deliberate target differences |
| Classification and owner | Shared compiler bug, translation defect, unclear semantics, missing language/API capability, runtime/library or tooling gap |
| Corrections | C# fix and corresponding Raven fix, or an explicit not-yet-ported follow-up |
| Regression coverage | Diagnostics, symbols, operations, metadata or runtime checks and retained integration workload |
| Status | Open, deferred with reason, fixed in each implementation, and validation evidence |

Compiler fixes should retain small regressions alongside the originating workload.
Trace failures through binding, lowering, emission and execution; assert stable
behavior rather than emitted opcode sequences. Unclear semantics must be decided
and documented before either implementation is treated as authoritative.

### Raven accessibility convention

Raven members are public by default. When translating C# members, omit redundant
`public`; mark private implementation details explicitly `private`, and retain
`internal`, `protected` and other restricted accessibility where required. Preserve
the original API boundary, including explicit top-level type accessibility. Do not
mechanically copy C# modifiers. This is an important porting convention, not a
post-port style cleanup (author direction, 2026-11-01).

### Symbol interface naming during the symbol port

Author direction, 2026-11-02: remove the `I` prefix from compiler symbol
interfaces when porting that component, in both the retained C# compiler and the
Raven compiler. For example, `ISymbol`, `ITypeSymbol` and `IMethodSymbol` become
`Symbol`, `TypeSymbol` and `MethodSymbol`. They remain interfaces; this is an
intentional naming departure from the otherwise Roslyn-like compiler API.

Perform the rename as a coordinated component migration, including compiler and
target implementations, semantic APIs, generators/models, language services,
tests, documentation and consumers in the repository. Resolve collisions with
concrete implementation classes by giving those classes explicit role-based
names. The current internal `Symbol` base and implementations such as
`ArrayTypeSymbol`, `AliasSymbol` and `ErrorTypeSymbol` already occupy proposed
interface names, so a blind prefix removal is insufficient. Preserve runtime
representation, symbol identity/equality and behavior. Keep the existing names
until this migration is implemented and validated at the symbol-porting boundary;
do not rename unrelated .NET or Raven interfaces as part of this direction.

### Cleanup and stabilization are part of porting

Raven is a .NET language foremost. Use foundational C#/.NET semantics as the
baseline for shared behavior; diverge for intentional Raven-specific features.
Equivalent Raven syntax or concepts should preserve the corresponding C# semantics
unless an intentional Raven difference is documented and covered by tests. Existing
Raven behavior alone is not evidence that a discrepancy is intentional.
The same foundational behavior applies to neoCLR unless that runtime deliberately
specifies different semantics; implementation differences alone do not authorize
language differences. Inspect both target implementations, including duplicated
binding, synthesis, lowering and emission paths. Transfer applicable corrections
and report target-specific validation; do not assume a shared fix reaches every
backend or that .NET execution proves neoCLR behavior.
When a discovered language quirk cannot be aligned with C# behavior, inform the
author and identify the language-design decision instead of silently adapting the
port around it (author direction, 2026-11-01).

Author direction, 2026-11-01: make bounded cleanup and modernization changes
when they suit both C# and Raven syntax and semantics. The translation remains
primarily direct, without introducing Raven-specific idioms. Apply applicable
changes to both codebases. Each change should add concrete stabilization or
cleanup value, rather than restyling the compiler. Do not preserve accidental
complexity merely for textual similarity. Small improvements to expression,
clarity or performance are also appropriate when their impact stays local to a
class or function (author direction, 2026-11-01). Evaluate missing support as a possible compiler gap, reduce and fix
it with regressions, and run adjacent coverage. Keep both implementations aligned.
Update compiler documentation and the changelog; when a correction changes
language rules, update the language specification and website as well, and review
grammar and language-service support. This is stabilization during the port,
not a deferred rewrite after it. Do not run RavenDoc/site generation during the
port (author direction, 2026-11-01); maintain documentation and website sources
and use focused source/link checks instead. When selecting ad hoc
compiler test filters, also exclude `Profile=documentation-e2e` (for example,
`(<focused filter>)&Profile!=documentation-e2e`); a class-name filter can otherwise
include temporary RavenDoc site-generation tests alongside ordinary semantic tests.

### Intentional nullability is a porting directive

Preserve conditional flow attributes such as `NotNullWhen(true)` in both sources,
but do not assume they narrow Raven storage: [Raven deliberately does not adopt
C# contextual null-state flow](../../lang/nullability.md#net-metadata-boundaries).
Declare a possibly absent output as nullable. When a verified successful-return
contract proves it present, a localized `!` at the use site preserves that contract;
do not make the output falsely non-nullable or change failure behavior to avoid
the annotation. Keep metadata and successful/failing behavior covered by shared
tests.

Author direction, 2026-11-07: annotate intentional nulls in both C# and Raven.
Review parameters, return values, fields, properties, locals, collection elements
and generic arguments as each component is translated. Use nullable annotations
where absence is part of the contract, including intermediate values that are
validated before becoming non-null state. Keep required inputs non-nullable when
null is invalid; defensive validation alone does not make null an accepted input.

Raven is stricter about null than C#. Preserve deliberate Raven null-safety rules
while matching the intended runtime behavior. Defensive conditional access on a
reference type does not establish that its contract permits null, and allowing
that access does not replace accurate annotations. Do not hide an intentional
null with `null!`, a cast, or an inaccurate non-nullable declaration merely to
make the translation compile. Reserve suppression for a justified invariant that
the compiler cannot establish, and record that invariant at the relevant code.

Check default-initialized value containers as well: `FirstOrDefault` on a tuple
can produce null in a reference-typed element even if that element was declared
non-nullable. Give that potentially absent intermediate a nullable annotation in
both implementations before narrowing it; test both no match and a present value.

Small local rewrites are appropriate: bind an optional result once, guard it,
and pass the validated value onward. Preserve evaluation order, exception
behavior and public API intent. Align annotations and applicable rewrites in
both maintained implementations and in generator models/output. Add shared
coverage for absent and present values when behavior is affected; report and fix
compiler gaps instead of weakening the annotations to bypass them.

Repeat this audit during post-port cleanup alongside formatting review. Keep
annotation and semantic corrections separate from whitespace-only commits;
formatting alone is not validation of null handling. See the
[post-port checklist](post-port-raven-idioms.md#nullability-and-formatting-review).

### Review the API while porting

Author direction, 2026-11-13: review each component's API during translation and
make appropriate local improvements when needed. The maintained C# source is the
behavioral reference, not an immutable API template. Prefer the smallest safe
adaptation to Raven syntax and the closest useful modern C# equivalent. Update
both implementations, callers and shared contracts together; document intentional
semantic or compatibility changes. Keep unrelated API migrations in their own
passes rather than mixing them into a direct component port.

### Use current language features deliberately

Author direction, 2026-11-14: prefer supported C# 15 and .NET 11 features when
they improve the maintained compiler and have an appropriate Raven counterpart.
Review older constructs encountered during porting for local modernization, while
retaining regression coverage that verifies those supported older forms still
work. Validate availability with the repository's actual compiler/SDK and keep
all supported framework builds working; a newer host does not by itself authorize
dropping an older output target or framework.

Consider unions and closed hierarchies where they express the intended alternatives
or inheritance restrictions. Evaluate C# and Raven semantics independently rather
than assuming spelling or encoding implies identical behavior. Preserve identity,
value semantics, nullability and extensibility deliberately, and use shared tests
to prove the intended correspondence. Keep architectural migrations in separately
validated slices; this preference does not make every data object a record or
justify broad idiomatic rewrites during a direct port.

The existing porting guidelines, including preferred Raven syntax, formatting,
visibility, nullability and parity requirements, remain in force. Modernization
adds to those requirements; it does not replace or relax them.

Author clarification, 2026-11-14: keep corresponding C# and Raven components
recognizably similar. Apply refactorings to both codebases with comparable API
boundaries and control flow. Local idiomatic forms are welcome when they preserve
behavior, do not complicate continued porting and remain covered by shared parity
tests. Do not use modernization as a reason to let the implementations drift;
keep larger structural changes separate and easy to review across both sources.

### Review local lookup costs while porting

Review each translated class or function for correctness and repeated expensive
work, including reflection reads and symbol lookups. Do not copy a known defect
or avoidable cost into Raven to preserve a literal translation. Correct both
implementations when both exist; otherwise fix the C# source and record the contract
that its later Raven translation must retain. Apply safe local improvements
in both implementations, preserve lazy resolution and cache ownership, and test
observable behavior. Include frequently executed small computations in this
review, and record unproven opportunities with their validation needs in the
[follow-up list](post-port-raven-idioms.md#performance-candidates-to-profile).

After each benchmark, record the results in the
[compiler performance notes](../api/performance.md). Include the workload,
revisions, host and target, build configuration, reproduction command, warmup
and sample counts, units, and parity checks. Keep regressions and neutral
results alongside gains. Distinguish measured allocation changes from timing
changes and component runs from whole-compiler runs. Link the raw samples
and the relevant port progress entry so the comparison can be audited.
The [workspace syntax diagnostics benchmark](../api/performance.md#workspace-syntax-diagnostics)
shows how to separate first queries from repeated queries in both implementations.

Fix confirmed issues before translating the affected component, rather than
copying them into the port and scheduling a second repair. Add a regression test
against the corrected C# implementation, then reuse it against Raven when that
component is available. If the component is already ported, correct both sources
in the same slice where applicable. Parity alone is insufficient when both
implementations reproduce the same bug; the test must establish the intended
behavior. This ordering also applies to proven unnecessary allocations, while
speculative performance changes remain separate follow-up work.

Review allocations explicitly as part of each porting slice. Eliminate unnecessary
boxing, temporary collections, repeated collection copies, closure allocations and
reconstructed strings in both implementations where applicable. Prefer typed value
equality and reuse within the current operation before introducing caches. Preserve
ownership, nullable behavior, lazy binding and concurrent access; do not trade these
for fewer allocations. Use focused allocation measurements when a hot path warrants
them, and distinguish warmed-up probes from whole-compilation results.
Prefer reusing a result within the current operation when its inputs are stable.
Even a small calculation or allocation deserves review when the path runs often;
cost per call alone does not establish its overall impact. Preserve evaluation
order, exceptions, side effects and visibility of changes when removing repeated
work. Apply equivalent improvements in C# and Raven where applicable.

For deferred opportunities, record the location, repeated work, expected call
frequency (or what must be measured), proposed reuse scope, and the correctness
checks needed before changing it. Keep these notes with the other compiler cleanup
items. Do not add broad caches without establishing their lifetime, identity and
invalidation rules, or claim measured speedups without measurements.

When splitting an implementation file, search the full port for existing
declarations before adding types. Compile the related Raven implementations
together, including earlier files that still own other types. For a hybrid
factory, verify that it constructs each ported implementation. A passing test
against a C# fallback cannot establish parity for the corresponding Raven type.

Check inherited interfaces when a Raven subclass still derives from a C#
base. In a hybrid build, keep each service interface in one assembly and
ensure the reference used to compile the subclass points there too. For
example, while C# owns `BlockBinder`, keep `OperatorBindingServices` with
it when compiling Raven's `MethodBodyBinder` and operator implementations.
Exercise the Raven service declarations separately with their implementations
and the C# base, then compare the same operator tests across both arrangements.
This split is temporary and does not apply to a fully Raven compiler.

When a temporary harness exposes a protected virtual method to a Raven
assembly, check the accessibility of its overrides as well. Widening only
the base method can prevent the runtime from loading a derived binder.
Run `SyntaxRuntimeIdentityTests.SelectedAssembly_AllTypesCanBeLoaded`
against the linked host before starting the longer parity runs. Keep
harness visibility changes out of the compiler sources.

When a compiler build or parity run takes unexpectedly long, investigate within
minutes instead of repeatedly waiting for completion. Capture the exact command,
process tree, elapsed time and latest output, then collect a short managed stack
sample or trace to identify the active phase and repeated work. CPU activity alone
does not establish useful progress. Reduce a suspected hot path to a focused
reproduction, preserve the original logs, and validate correctness before retrying
the full workload. Report microbenchmark results separately from full-build
timings; do not disable analyzers or omit parity checks to conceal a slowdown.

### Prefer Raven function types for callable values

Author direction, 2026-11-14: use Raven function types instead of `Action` and
`Func` when the callable contract can be expressed without changing behavior.
The corresponding C# source may retain `Action` and `Func`; keep parameter and
return types, nullability and invocation behavior aligned. Preserve explicit
delegate types where delegate identity, metadata/API contracts, expression trees
or interop require them. Verify conversions and overload selection with shared
tests when adapting a callable boundary. Fix discovered compiler gaps rather
than masking them with a port-only workaround.

### Translate inheritance intent, including generated members

A concrete C# `sealed class` normally becomes an ordinary Raven class, since
Raven classes are sealed by default. Raven's explicit `sealed class` instead
introduces an abstract closed-hierarchy root. Use `open` for classes that retain
subclasses. Preserve generated partial members as part of a port: register symbol
visitor partials in the Raven project's generator inputs and include them in
component tests. Construction and visitor dispatch must both work at runtime.

### Prefer primary constructors when they clarify initialization

Author direction, 2026-11-07: use primary constructors where they simplify a
translated type without obscuring validation, initialization order or its public
constructor contract. Apply the closest equivalent modern C# form as well. Keep
parameter names, accessibility, defaults and nullability aligned, and preserve
stored-property versus captured-parameter behavior. Do not turn an immutable
stored property into a computed getter accidentally or retain unnecessary captures.

Author clarification, 2026-11-13: this preference applies to both records and
ordinary classes. In Raven, use primary-constructor binding keywords to declare
stored members directly where appropriate, including explicit accessibility
(such as `private val`) because unmarked members are public. Match mutability,
visibility and construction behavior in modern C#. Keep explicit construction
when positional member promotion would change the existing named-argument or
property contract without a useful reason.

Check the emitted accessors and storage when translating getter-only properties.
A promoted Raven `val` has an init accessor. A plain primary parameter can also
introduce captured storage alongside a separate auto-property. For example,
`ScriptOptions` uses a private explicit constructor and a getter-only property
to retain a single storage location and the C# accessor contract.

For a record whose constructor only assigns its parameters to stored members,
prefer positional primary-constructor members (`val` in Raven) and the equivalent
C# positional record. Make the smallest safe adaptation as part of the slice.
Update named callers together when member casing changes constructor parameter
names. Test any added deconstruction/init-copy behavior; retain explicit
construction when it carries validation or meaningful initialization order.

Evaluate records separately: being expressible as a record is not sufficient
reason to convert a type. Choose record equality and copying deliberately based
on the API's intended usage, identity and invariants, preserving the reference/value
representation. Keep ordinary classes and structs when record semantics offer no
clear benefit. A primary
constructor alone does not imply value equality. Compiler IR objects that carry
identity may use primary constructors while remaining ordinary classes. Keep
explicit constructors when overloads, validation or construction order are clearer
that way. Verify both implementations with the shared tests, and fix relevant
compiler or generator gaps rather than working around them in the translation.

The bound-node generator takes canonical update state from a primary constructor
when present, rather than selecting a longer convenience constructor. Without a
primary constructor, it retains the existing explicit-constructor selection. Both
C# and Raven generation use that model; shared generator tests cover this rule.
Generated Raven files own their import scope, including `System` for framework
delegates in update signatures; imports from handwritten partial files do not
make those types available to generated code.

### Equality is a porting directive

Author direction, 2026-11-01: evaluate reference identity versus value equality
for every type as it is ported. Data objects should enforce their intended value
semantics, regardless of whether their representation is a class or a struct.
Prefer records when their equality and construction semantics fit, retaining
class/struct representation. Otherwise provide the appropriate `IEquatable<T>`,
`Equals(object)`, `GetHashCode`, `==` and `!=` implementation. Identity-bearing
types retain reference equality; do not add structural equality indiscriminately.

Keep C# and Raven aligned, with shared tests for equality, inequality, nulls and
hash consistency. Review inheritance, mutable members and collection equality
explicitly. Records do not imply deep collection equality. Preserve custom keys:
for example, diagnostic descriptors compare by ID, not by every display field.
Do not redesign widely used constructor APIs merely to adopt records; `Token`
retains its existing constructors and struct shape. These decisions belong in
each porting slice, rather than in a deferred idiomatic rewrite.

## 3. Keep C# tests during the compiler port

Run the existing tests against the Raven compiler wherever the API and harness
permit. Keep the tests in C# throughout the compiler port, sharing input fixtures
and expected results across implementations. Porting the test suite to Raven is
a follow-up phase after the compiler port is complete (author direction,
2026-11-01). A small text-test port may be explored in a separate Raven project,
while retaining the C# parity suite; keep this bounded and secondary to compiler
porting. Avoid combining compiler sources and tests into a monolithic project.

Rebuild the parity test project whenever a linked test or a compiler
interface implemented by its test doubles changes. The main test project
and the parity project compile separate copies of linked tests. Replacing
only the compiler assembly can leave stale implementations in the parity
assembly and cause a `TypeLoadException` before an assertion runs.

Use the same build configuration and conditional symbols for both compilers.
When a parity harness parses Raven sources directly, pass the relevant project
`DefineConstants` through `ParseOptions.WithPreprocessorSymbols` on each tree.
For example, non-Release builds define `RAVEN_INSTRUMENTATION`. Omitting it
removes conditional calls that count declaration passes, even if the referenced
C# assembly was built with instrumentation enabled.

Where a test cannot run unchanged, adapt its harness while retaining
its behavioral assertions. Record the original-to-replacement mapping and why
reuse was impractical. A test is not obsolete merely because the initial port
cannot satisfy it. Keep temporary exclusions explicit, with an owner and closure
condition; do not silently weaken coverage to claim parity.

For optional parameters, check emitted `IsOptional`, `HasDefaultValue` and default
constants alongside omitted-argument behavior. Exercise diagnostic and semantic
queries before emission, including document diagnostics followed by full
compilation. Keep C# consumer compilation in the parity gate so missing metadata
on translated APIs is detected even when Raven call binding already succeeds.

When a change affects persisted defaults, build a producer and a separate
consumer with the matching neoCLR metadata SDK. Give the consumer only the
producer image and its dependencies. Check required parameters, explicit null
and scalar defaults separately. Verify that callers supply omitted arguments
and that runtime arity stays fixed. A semantic query using host references
does not exercise the native image reader or writer.

Separate implementation coverage from runtime-target coverage. Identify .NET-only
and neoCLR-only tests with target traits and explicit names. `Target=Shared`
means target-independent assertions, not proof of execution on both runtimes.
Treat the port as stabilization work: add or update focused regressions for each
discovered defect, and run adjacent tests for the affected compiler layer when
needed. Use the [test impact map](../../testing/test-impact-map.md) for daily changes and
[release/bootstrapping gates](../../testing/release-and-bootstrap-gates.md) for
stage acceptance. Samples, Core, macros, SDK tooling and external consumers
remain compatibility workloads, not just compiler self-build inputs.

### Port generator tools as dependencies become available

Preserve the generator tools throughout porting, including working C# and Raven
output modes driven by shared models (author direction, 2026-11-01). Adding or
porting a Raven output mode must not remove C# output; validate both modes whenever
a dual-output generator changes. The retained C# compiler must remain regenerable.

The node generator belongs in the eventual Raven toolchain port (author direction,
2026-11-01). During the initial compiler translation, the retained C# generator
may emit both languages from the same syntax model. Do not fork the model or
maintain handwritten syntax-kind tables. Translate the generator into its own
Raven project when its dependencies are available, compare its generated output
against the C# tool, and qualify clean regeneration before changing the build's
generator implementation. Retain the original tool with the C# bootstrap seed.

## 4. Establish parity and reliable self-hosting

Build the Raven compiler with an exact known C# compiler artifact, then use the
resulting Raven compiler to rebuild the same Raven source. Compare the compilers'
public behavior and emitted contracts across the retained test corpus. Require
byte equality where deterministic emission promises it; otherwise record the
required semantic/ABI equivalence and explain differences.

Self-compilation alone is insufficient. Before making Raven authoritative and
freezing C# development, require:

- a reproducible build from recorded compiler and library inputs on a clean machine;
- differential parity, with discrepancies resolved or explicitly accepted as
  intentional changes to the documented contract;
- existing tests running or mapped to equivalent ported coverage, with reviewed
  exclusions and no silent coverage loss;
- successful self-rebuilds and the full applicable release/compatibility gates;
- verified Core, macro, sample, package and public consumer behavior;
- independent evidence for every claimed output target and host runtime; and
- a retained C# compiler artifact and source revision capable of rebuilding the
  accepted Raven compiler, with exact dependency and toolchain provenance.

### Validate both implementations on the integrated main branch

After the library port, stabilization and pre-merge parity checks, merge the
port into main with both source trees intact. Repeat qualification on the
actual merged revision before starting the compatibility layer or idiomatic
rewrite. Both compilers run on .NET for this gate. Keep .NET the default.
Use the same source, references, options and target library revision within
each row. Exercise the C# test corpus against each implementation.

| Output target | C# implementation | Raven implementation |
| --- | --- | --- |
| .NET | Build and run the reference programs on .NET | Build and run those same programs on .NET, including the self-rebuild |
| neoCLR | Emit native assemblies and run the interpreter and JIT fixtures | Emit from the same sources and run the same native fixtures |

Compare diagnostics and locations, symbol and operation results, public
metadata, cross-assembly consumption and observable behavior within each row.
Swap producer and consumer implementations to expose reader/writer mismatches.
Compare shared language behavior across rows and keep intentional target
differences explicit. A failure from both implementations on neoCLR still
needs investigation in the target, metadata library or runtime.

Record the merged commit, compiler and runtime identities, fixture results,
skips and remaining gaps. Resolve unexpected differences in both source trees
where applicable and rerun affected rows. A single green row, a bridge run
or a successful self-build alone cannot establish this gate. Keep both
implementations maintained through qualification.

## 5. Build the compatibility layer before freezing C#

The shared compiler should read as if it uses the neoCLR class library.
Provide a neoCLR compatibility package for .NET with the corresponding
contracts. Keep the native build bound to neoCLR libraries. Resolve the
compatibility surface by symbol identity so unrelated types with the same
name and ordinary .NET programs retain their existing semantics.

### Plan the .NET shim during the port

During stage 1, record BCL dependencies as compiler components are ported.
Keep the direct translations and parity tests running on .NET. Defer implementation
experiments to stage 2. First demonstrate a reproducible .NET self-rebuild,
resolve serious correctness bugs and missing language features that affect
compiler workloads, and review remaining known gaps against the parity suite.
A successful self-rebuild alone does not establish language stability.

Use the shim only in the portable compiler core. Write that code as a
neoCLR application so the same source can use the native BCL on neoCLR
and the shim on .NET. Keep .NET conversions at the boundary. Code generators,
metadata backends and other platform-specific implementations stay outside
the shim and use their platform APIs directly. The compiler host selects
the BCL implementation independently of the requested output target.

The native neoCLR BCL defines the contract. The shim exposes that API to
Raven code running on .NET and maps it onto .NET libraries. Start with
the subset the compiler consumes. For each dependency record the caller,
the native symbol and revision, the observable behavior, the proposed
.NET mapping and a test that can run against both implementations.
Track missing native APIs explicitly so a temporary .NET convenience
does not silently define a new platform contract.

The first candidates below use neoCLR `System.Runtime` at `b17767c94`.
These are design notes. No shim implementation is required during stage 1.

| Compiler use | Native contract | Proposed .NET mapping and test |
| --- | --- | --- |
| `ExpressionSyntaxParser.ParseBlockSyntax` accumulates statements | `MutableList<T>.Add` and read access through `List<T>` | Back the mutable list with a .NET list. Check statement order, read-only access and visibility of edits through a shared view. |
| `SyntaxNormalizer` replaces tokens by key | `MutableMap.Set` and `Map.Find` returning `Optional<V>` | Use dictionary assignment and `TryGetValue`. Distinguish a missing key from a stored default value. The native indexer faults on a missing key. |
| `MacroSyntaxOrigin` tracks authored green nodes | `HashSet<T>` with explicit equality and snapshot iteration | Preserve reference identity. Check distinct equal-looking nodes and mutation after obtaining an iterator. A direct .NET enumerator would not provide the snapshot. |

When an adopted native API changes, update the shared behavior tests and
the .NET mapping together. Record the native BCL revision supported by each
shim release. Run the same fixtures against the shim and native library,
including failure cases. Keep an unverified platform or known difference
visible until both runs agree. For any proposed rewrite, test the
mapping through the compiler as well.

### Experiment with generated BCL mappings after stabilization

Use the neoCLR metadata reader to inventory the portable compiler's BCL
dependencies against a pinned native library image. Compare them with .NET
reference assemblies for the chosen framework. Generate the inventory
independently of the CLI bridge. Consider reusing an existing bridge API
only if it already exposes the required neoCLR surface and passes the same
behavior tests. A bridge representation can lose information.
For example, the CLI profile recognizes `System.Character` as `System.Char`
for special-type lookup while enabling grapheme semantics. Substituting a
single UTF-16 code unit would require separate justification.

Generate a report first. Match declaring type, member kind, generic arity
and constraints, parameter modes, overload and return type. Flag ambiguous,
missing and lossy matches. Review the intended behavior for each match and
store approved mappings by symbol identity and signature. Generate both
forwarding code and rewrite rules from those same decisions for comparison.
Require explicit adapters for differences such as `Map.Find` returning
`Optional<V>` versus `TryGetValue` returning a flag and writing an out value.
Test absence separately from a present default value.

On a BCL update, regenerate and diff the inventory. Invalidate changed
signatures and fail validation for any consumed API without an approved
mapping. Run shared behavior tests even when signatures are unchanged.
Keep the generator outside the portable compiler and verify that the
bootstrap seed can consume its outputs without a generation cycle.

### Share analysis and specialize code generation

After the .NET self-rebuild, review the dependency inventory for lexing,
parsing, syntax trees, binding and semantic analysis. Define narrow interfaces
around those dependencies using neoCLR conventions. Supply implementations
from the .NET compatibility package and the native neoCLR libraries. Keep one
set of analysis algorithms. Query the selected target’s Runtime Contract
where language semantics depend on the target.

Keep code generation specialized by output target behind emission interfaces.
Each compiler build supplies the host-specific services its backends need.
For example, a .NET-hosted compiler emitting neoCLR code uses the neoCLR
backend with metadata services available on .NET. Moving the compiler to
neoCLR changes the host services without changing the requested output.

Build out the neoCLR Metadata Reader and Writer APIs for both hosts, following
the [metadata import and emission boundaries](../metadata-backend-boundaries.md).
The importer uses the reader to load references into Raven symbols. The
backend uses the writer to create output metadata and method bodies from
symbols and lowered code. Keep reader handles private to import and writer
handles private to emission.

For each supported output target, run the same source and references on
both hosts. Compare syntax trees, diagnostics and symbol contracts. Write
an assembly, reload it through the reader and compile a consumer against it.
Record native execution separately from metadata round trips.

### Map library APIs and validate the bootstrap seed

Compare three approaches on the same portable compiler workload. Run it
with a .NET library implementing the neoCLR API, with calls rewritten from
that API surface to .NET equivalents, and with selective rewrites backed by
adapters. Start with one parser or binder path. Use the same native BCL
revision, inputs and expected results. Reject variants that fail behavior
or interoperability tests before comparing allocations, compile time,
execution time and the cost of tracking BCL changes. Record the decision
per API and rerun the comparison when its contract changes.

For each API choose a direct .NET mapping when behavior matches, an adapter
when a boundary needs translation, or a real .NET implementation when the
contract requires one. The choice remains open per API. Any .NET rewrite
must preserve evaluation order, generic arguments, aliasing and observable
behavior. Keep the mappings in the .NET backend and package, outside shared
binding and semantic algorithms.

Start with collection contracts such as `List<T>` and `MutableList<T>`.
A read-only view omits mutation operations but may reflect changes through
a mutable alias. Provide explicit conversions to and from .NET equivalents.
Specify whether each conversion shares storage or copies it. Test mutation
visibility, element order, empty inputs and failure behavior for each form.
Do not expose a mutable .NET collection through a read-only contract.

Use `Optional<T>` for ordinary absence and `Result<T, E>` for fallible
operations. Keep exceptions out of the shared Raven compiler implementation.
Translate .NET exceptions at the adapter boundary, preserve cancellation and
cleanup, and retain diagnostics and defect context. The compiler must still
support the source language’s exception semantics where the output target
supports them.

Before locking C#, run the same contract tests with both compilers
for each selected mapping, verify .NET consumer interoperability and repeat the clean
self-rebuild with the package and mapping revisions recorded. Verify the
seed can build the Raven compiler without depending on its own output.

### Decide when to lock the C# seed

Continue tandem development on main after the merge. For each shared defect
or language change, start with a common test, change both implementations,
run the same cases against each and record any deliberate difference. Keep
the compiler source readable by the current bootstrap compiler. Decide on a
freeze in a separate reviewed change after the integration and self-rebuild
gates pass. A successful merge alone leaves both implementations active.

Choose the migration order using the same representative parser and binder
workload. An idiomatic Raven cleanup can proceed against existing .NET APIs
where it preserves behavior and avoids a second rewrite. For code whose data
structures or error handling will change, first try writing against the
neoCLR contracts on .NET. Compare allocations, diagnostics, readability and
how much of each translation survives the move. Keep language refactoring
and library substitution in separate commits so a regression has one cause.
The choice determines which syntax, libraries, generators and backend
rewrites the last C# compiler must support.

At freeze, preserve the C# revision and binaries, the last Raven source
revision it builds directly, reference libraries, generators, dependency
manifests, test results and exact build commands. Demonstrate a clean rebuild
from that archive. Keep both source trees and the C# tests available.
Record the first accepted self-hosted Raven compiler as the starting point
for subsequent changes. Normal development then continues in Raven.

### Validate each Raven compiler change after the freeze

1. Start from the last accepted Raven compiler and its pinned inputs. Record
   the intended behavior change or the invariant being preserved. Add a
   regression or differential fixture before changing behavior.
2. Build the candidate with that compiler. Use the candidate to compile the
   same sources again in a separate directory. Verify the loaded assembly
   identities and exclude accidental fallback to the C# library.
3. Run the shared C# harness against both generations. Compare diagnostics,
   public API, metadata and program results with the previous accepted build,
   accounting for intended changes. Exercise both output targets for shared
   changes and run the applicable target suites for backend changes. Repeat
   the full matrix before promoting a new bootstrap compiler.
4. For a library migration, update the [API inventory](neoclr-host-api-inventory.md)
   and run the same contract tests on the .NET mapping and native API when
   available. Record untested native behavior explicitly. For a pure idiom
   change, require unchanged behavior and check hot-path costs.
5. Record the candidate revision, predecessor, input and output hashes,
   fixtures and results. Advance the accepted compiler only on success.
   On failure keep the predecessor usable, reduce the discrepancy and fix
   it before advancing.

When the compiler needs a feature its predecessor cannot compile, first
implement and test that feature using the old source language. Qualify this
intermediate compiler before adopting the feature in compiler sources or
generated output. Keep the intermediate source revision and build recipe
as a replayable step from the frozen seed. Apply the same sequence to an
incompatible library or generator change. Periodically replay the entire
chain from the original C# archive and before promoting a release seed.

Progressively adopt idiomatic Raven patterns, one validated change at a time.
Use [feature meaning](../../lang/feature-meaning.md) and the
[result-shape guidance](../api/result-shapes.md) to choose constructs by semantics.
Preserve compiler correctness, incremental-query behavior and explicit target
ownership while changing internal design. Public API migrations remain deliberate
compatibility decisions, not automatic consequences of changing source language.

After the C# freeze, ordinary fixes and improvements are Raven-only. An essential
correction to the frozen seed requires a reduced failure proving that the seed
cannot correctly reproduce or support the accepted bootstrap chain, or a critical
artifact-integrity issue. Publish a separately identified revision and retain the
original artifacts; never move an existing tag or silently replace a binary.
This exceptional policy does not apply to routine dual maintenance during porting.

## 6. Move the compiler host to neoCLR

Later, port the Raven compiler's hosting environment to neoCLR by implementing the
APIs and services it needs there. Inventory library, collection, text, I/O,
concurrency, metadata, reflection, macro/plugin and toolchain dependencies, then
provide native APIs or explicit host adapters behind their existing boundaries.
Do not let missing host APIs become accidental language restrictions.

### Host portability architecture

Author direction, 2026-11-13: prepare for a native neoCLR compiler host after
bootstrapping, while keeping the initial Raven translation equivalent to the C#
bootstrap compiler. The host runtime and the compilation target are independent
choices. A host abstraction must not decide source-language semantics, and a
compilation-target contract must not assume that the compiler runs on that target.

Keep shared syntax, binding, symbols and semantic algorithms independent of host
integration. Introduce narrow host-service contracts where actual dependencies
require them: file and path access, assembly/metadata loading, plugin execution,
process invocation, concurrency and runtime/library facilities. Prefer existing
boundaries; do not add an interface around every collection or pure function.
Implement the .NET host first and preserve its observable behavior.

Use conditional compilation for host-specific implementations, imports and
composition roots when the language/build tooling supports it. Keep conditions
out of shared semantic algorithms wherever possible. Record missing conditional
compilation or build-selection support as a prerequisite, rather than assuming
that a proposed directive or host symbol already exists. Host selection and
output-target selection must have separate configuration and validation.

Inventory each missing neoCLR API with its consumers, required behavior, proposed
native implementation or adapter, owning layer and parity tests. Implement APIs
in neoCLR when they are reusable runtime/library capabilities; keep compiler-only
policy in the compiler. Track temporary adapters and the capability that will
replace them. Reflection, dynamic loading and macro execution need explicit
capability/error contracts, not silent omission when unavailable.

The idiomatic Raven compiler uses `Optional` and `Result` across shared code
and host services. Distinguish ordinary absence, recoverable
failure, cancellation and compiler defects. Specify how .NET null/exception
outcomes map into those contracts, including diagnostic details, cleanup and
resource ownership. Do not collapse cancellation or internal bugs into ordinary
absence. Migrate shared internals in tested slices after locking C#. Preserve
the nullable and exception semantics of source programs and the public .NET
compiler API.

Validate host contracts against .NET and native neoCLR implementations, then
qualify compiler behavior for each supported host/output-target combination.
Retain the C# tests as the .NET oracle and port or provide equivalent native test
harnesses where those tests cannot execute on neoCLR. Require native execution
evidence for native-host claims; CLI bridge coverage alone is insufficient.

Qualify the same compiler behavior and self-hosting chain on neoCLR, recording
native runtime/library revisions and independently testing supported output
targets. A .NET-hosted compiler emitting neoCLR artifacts does not establish that
the compiler itself can run on neoCLR. A neoCLR-hosted compiler must still be able
to produce .NET output where supported, with .NET remaining the default target.

### Native-host preparation during component ports

Review the [.NET API inventory and neoCLR priorities](neoclr-host-api-inventory.md)
when a slice adds dependencies. Record new API families and their contract
tests during the port. Refresh the [signature list](dotnet-apis.tsv) at
validated checkpoints. Track neoCLR assembly reading, metadata encoding and
code generation separately from the portable library backlog.

For each ported component that reaches outside shared compiler algorithms, record
its host dependencies and retain a testable boundary. Extract a contract when a
concrete dependency needs isolation; defer speculative framework-wide abstractions.
The implementation sequence is:

1. Inventory the component's runtime/library calls and identify which are pure
   library dependencies versus host services or output-target policy.
2. Preserve the .NET implementation and establish contract tests for success,
   absence, failure, cancellation and resource disposal where applicable.
3. Specify the missing neoCLR API or adapter, with its owner, required semantics,
   temporary limitations and the test that will demonstrate parity. Reusable APIs
   belong in neoCLR libraries; compiler-specific orchestration stays here.
4. Select host implementations at build/composition boundaries. Add conditional
   compilation only after its syntax, symbols and build behavior are specified
   and tested. Do not infer the host from the requested compilation target.
5. Execute the same contract cases natively before replacing a temporary adapter
   or claiming native-host support.

Use the following distinctions when designing future host contracts; these are
outcome requirements, not a mandate to change all existing API signatures:

| Outcome | Contract requirement |
| --- | --- |
| Expected absence | Use `Optional<T>` where absence is an ordinary outcome, such as an optional lookup. Preserve distinctions between no value and a present nullable payload where the API permits both. |
| Expected operational failure | Use `Result<T, E>` with a structured error carrying actionable details. A failed read must not masquerade as an absent optional input. |
| Source-program error | Preserve compiler diagnostics, locations and recovery. Invalid source is not a host failure. |
| Cancellation | Preserve a distinct cancellation outcome and cleanup; never report it as success, absence or an ordinary source diagnostic. |
| Internal invariant failure | Preserve defect reporting and debugging evidence. Do not catch every exception and convert it into `None` or a routine error. |

Adapters may translate .NET exceptions and nulls into these outcomes, but must do
so narrowly according to the operation's contract. Error transport must preserve
resource lifetime, evaluation order and observable behavior. Any migration of
shared internal signatures needs matching C#/Raven changes and parity tests while
both implementations are maintained. The eventual frozen C# bootstrap need not
acquire native-host adapters added after the freeze.

Keep a dependency ledger with component, API, owning project, .NET behavior,
neoCLR status, adapter/removal condition and validation evidence. Prioritize text,
collections and deterministic metadata access before process execution, dynamic
loading and macro/plugin hosting. An unavailable host capability must produce an
explicit supported failure; it must not silently disable language processing.
This ordering is a preparation plan, not a claim that those native APIs currently
exist or that the compiler already runs on neoCLR.

## Artifact identity and build seeds

Build the C# driver first. It runs the compiler during the initial .NET build
of `Raven.CodeAnalysis.Raven`. Keep the C# compiler library out of the Raven
project's compile references. Declare packages used by the port directly.
Keep the `Seed` alias in the Raven parity test project for explicit comparisons.
Reference pack discovery and compilation must use the selected implementation.

Check the project's resolved references as well as the emitted assembly.
An unused project reference can affect binding without appearing in emitted
metadata. The shared text bootstrap test compiles the independent text sources
against framework references alone, loads the resulting assembly and executes
it. A full rebuild of the compiler library is a separate qualification step.

### Runtime parity on .NET

Keep the original test project's xunit.runner.json in both parity outputs,
including isolated copies. Tests redirect process-wide console output and
invoke generated async entry points synchronously. Two concurrent entry
points blocked both xUnit workers in the two-worker parity host.
The original serial configuration lets the continuations run.

Compile IlVerifyRunner against the implementation under test. Restore the
local ILVerify tool and check the successful verification count in each log.
A passing runtime test alone does not establish verification when the tool
is optional.

### Macro contract identity on .NET

Build the standard macro plugin against the compiler that will load it.
The driver building Raven.Macros honors an explicit compiler reference.
When a source file mixes local macros and consumer declarations, both
compilers preserve explicit contract references and supply the host copy
only when needed. Use the standard Raven.CodeAnalysis.dll or
Raven.CodeAnalysis.Raven.dll filename. The filename filters candidates
before the compiler checks the assembly name in PE metadata.

Inspect the emitted plugin's assembly references and run a macro through
the consuming compiler. A successful build alone can hide a reference to
the wrong implementation. The two libraries define distinct CLR types even
when the namespaces and signatures are identical.

C# parity references the production Raven.Macros project. Raven parity
compiles the same standard macro sources in the non-packable
`test/CompilerParity/Macros` project against Raven.CodeAnalysis.Raven.
Keep the source sets aligned if the production project changes.
Run MacroRuntimeIdentityTests and UnusedLocalAnalyzerTests together to
check both PE ownership and fragment lookup.

### Optional analyzers in parity tests

Build Raven.Analyzers against the same implementation that runs the test.
The normal C# project and the non-packable Raven test fixture share
`src/Raven.Analyzers/AnalyzerSources.props`. Put new optional analyzers and
code fixes in that list. Keep the analyzer assembly separate from the test
assembly so the reserved diagnostic ID check sees the production identity.
When reusing prebuilt libraries, rebuild the analyzer fixture against the
matching compiler and copy it alongside the tests.

### Load MSBuild in .NET parity hosts

The Raven project references the same MSBuild, locator and Roslyn packages as
the seed. Preserve the package runtime exclusions in component harnesses.
Compile against the MSBuild reference assemblies, then let
`Microsoft.Build.Locator` resolve MSBuild, its framework and
`Microsoft.NET.StringTools` from the selected SDK. Copying an older StringTools
package beside the test host can break SDK property expansion even when plain
project evaluation succeeds. Include both SDK-style and plain project tests.
Check `ReferencePath` and the restored runtime assets separately when changing
how a harness resolves these dependencies.

### Check what the parity projects actually run

Start with the original C# test project. For a mixed fixture, keep the
in-process compiler assertions in the linked source file. Move methods
that launch the repository driver or generate a RavenDoc site to a
separate partial class included only by the original project. A child
process can load the same C# compiler in both test runs. Keep testing that
integration separately. See the [test project boundaries](../../../test/Raven.CodeAnalysis.Tests/README.md#project-boundaries).

For each parity project, inspect the evaluated inputs with
`dotnet msbuild <project> -getItem:Compile -p:WarningLevel=0`. Compare
resolved paths and check that each shared file occurs once. Check discovery
with `dotnet vstest <test-assembly> --ListTests` before a long run.
Use the full namespace and class name when filtering. Two different suites
are named `SealedHierarchyCodeGenTests`.

Compare completed runs by test name, theory arguments, multiplicity and
outcome. Account separately for Raven-only symbol ownership and generation
checks. Discovery alone cannot establish execution. Record which compiler
DLL each host loaded, especially when testing a single rebuilt component.
Repeat the affected tests with an independently rebuilt Raven library before
claiming whole-library parity. A neoCLR profile exercised on a .NET host
establishes only the compiler behavior covered by that test.

### Rebuild the compiler library with itself (.NET only)

Run `scripts/test-compiler-self-build.sh` from the repository. This runs the
two ordinary parity projects first. Use `--no-build` only immediately after
a successful parity run on unchanged sources and generated files. It reuses
the first-generation binaries and still compiles the small C# test host.

The host loads the Raven implementation tested by the Raven parity project.
MSBuild supplies source files, preprocessing symbols, references and resources.
The host invokes the Raven library's public compilation API with core types
embedded and framework projections disabled. Use portable async state machines
for the second generation to test both async paths against the same suite.
The normal .NET 11 project build uses runtime async by default. This difference
and the omission of PDBs mean the two builds can differ in binary shape.
The host rejects compiler references
in the input and the C# compiler library in its output directory. The C#
driver, test runner and source generators remain outside the self-build.

The script writes a fresh directory under `artifacts/compiler-parity` for
each run. It records the revision, SDK, input manifest and both assembly
hashes. It runs the existing C# suite from a copy of the test output with the
rebuilt Raven library. Compare test identities and outcomes across generations.
Different PE timestamps and module IDs can change hashes. Inspect any other
binary differences before claiming reproducibility.

Inspect each generation for duplicate type definitions even if the normalized
images match. Include private generated types. For a nested type, compare its
declaring type and metadata name, including arity. For a top-level type, compare
its namespace and metadata name. Both generations can reproduce the same defect,
as happened with capturing lambdas in overloaded methods.

### Audit the test sources before comparing reports

All three reports can agree while missing the same regression. From the
repository root, use Bash and Python 3 to compare the evaluated MSBuild
inputs. Keep the JSON files with the run. Review each difference by path,
even when the counts match. A compile item can be a helper or a whole
theory with many cases.

```bash
set -e
out=$(mktemp -d)
echo "$out"
for project in test/Raven.CodeAnalysis.Tests/Raven.CodeAnalysis.Tests.csproj \
    test/CompilerParity/{CSharp,Raven}/Raven.CompilerParity.*.Tests.csproj
do
    dotnet msbuild "$project" -getItem:Compile -p:WarningLevel=0 \
        > "$out/$(basename "$project").json"
done
python3 - "$out" <<'PY'
from collections import Counter
import json
from pathlib import Path
import sys

def inputs(project):
    manifest = Path(sys.argv[1]) / (project + ".Tests.csproj.json")
    items = json.loads(manifest.read_text())["Items"]["Compile"]
    return Counter(Path(item["FullPath"]).resolve() for item in items)

original = inputs("Raven.CodeAnalysis")
cs = inputs("Raven.CompilerParity.CSharp")
rv = inputs("Raven.CompilerParity.Raven")
for label, files in [("Outside parity", original - cs),
                     ("Shared additions", cs - original),
                     ("Raven additions", rv - cs)]:
    print(label, sum(files.values()))
    for path in sorted(files):
        print(path.relative_to(Path.cwd()))
if cs - rv or any(count != 1 for group in (original, cs, rv) for count in group.values()):
    raise SystemExit("Missing shared source or duplicate compile item")
PY
```

The reviewed exceptions for the compiler library are below. Include new
compiler regressions in both projects through
[SharedTests.props](../../../test/CompilerParity/SharedTests.props).
If a file mixes library and integration tests, split it so the library
cases run against both implementations.

| Original project sources outside parity | Files | Where to verify |
| --- | ---: | --- |
| `CodeGen/Development` | 5 | Local emitter investigation only. Use observable behavior and metadata tests for release evidence. |
| `Documentation` — the two `*.RavenDoc.cs` files, `RavenDocGenerationTests` and `DocumentationSiteBuilderTests` | 4 | Documentation end-to-end runs. Keep generation out of ordinary bootstrap builds. |
| `Documentation/CompilerXmlDocumentationTests` | 1 | C# project build with XML output enabled. The shared reader tests supply their own sidecars. |
| `Samples/SampleProgramsTests` | 1 | The legacy class is commented out. It contributes no cases. Verify current samples separately before release. |
| `Text/ConsoleSyntaxHighlighterTests` | 1 | Console library tests with the matching compiler reference. |
| `Utilities/Driver` — PDB sequence points, target Core selection and target platform | 3 | Run against the actual `rvnc` driver for each compiler being qualified. |
| `Workspaces` — compiler dependency resolution, MSBuild samples, project documentation, CLI file runs and output determinism | 5 | CLI and project integration runs with matching build outputs. |

The shared projects also compile ten testing helpers, two driver helpers
and five parity fixtures directly. The Raven project adds twelve source
files for differential tests. Check their executed cases with the report
comparison below. Neither source inclusion nor discovery proves execution.

### Compare completed parity runs

From the repository root, set `run` to the self-build directory printed by
the script. Omit the last argument to compare just the two parity projects.

```bash
results="${RAVEN_PARITY_RESULTS_DIR:-artifacts/compiler-parity}"
dotnet run --project test/CompilerParity/CompareResults -- \
  "$results/CSharp/results.trx" "$results/Raven/results.trx" "$run/results.trx"
```

Compare executed cases by full display name and occurrence count. Some
theories expand into several rows at runtime, so discovery counts alone can
mislead. The command rejects incomplete or non-passing reports, wrong test
assemblies and reuse of the same Raven run. Only the differential test
classes linked directly in the Raven parity project may add cases relative
to C#. Each such class must run, and both Raven generations must match
including those cases.

Use unfiltered runs from the same checkout. Matching reports cannot detect
a shared omission in all three suites or establish which compiler binary
was loaded. Keep the project input manifests and assembly hashes alongside
the results.

### Retain and qualify a seed

An immutable build seed and a frozen development line are different things.
During dual maintenance, retain exact seed compiler/library artifacts while
continuing to fix C# source. Deliberately select and qualify a new seed revision
when the port needs a correction; record which revision built each stage.

Every accepted milestone records source commits, compiler implementation and
host, SDK/runtime versions, target reference libraries, Core identity, bootstrap
inputs, artifact hashes, test results and known limitations. Track compiler
product version, Core package/file version, assembly compatibility identity and
bootstrap revision independently. Public release milestones remain governed by
the release gates; this plan selects no release version or bootstrap tag.

Prevent compiler/Core dependency cycles and accidental use of stale repository
outputs, global SDKs or package caches. Pin and verify the actual dependency
closure. `Raven.Macros` remains a higher-layer consumer and validation workload;
`Raven.CodeAnalysis` must not acquire a dependency on that implementation library.

After regenerating syntax, rebuild `Raven.Macros` for the test host's
target framework before copying isolated test outputs. Compiled macros
can embed numeric `SyntaxKind` constants. An older library can misread
tokens even when the assembly still loads. If a valid `#(expression)`
hole reports a syntax error, run `CompileMacroCodeGenTests` with that
rebuilt library on the seed and hybrid hosts before changing the parser.

The earlier v1/v2/v3 labels describe the superseded API-first sequence; do not
silently reinterpret existing tags as the new phases. Existing
`scripts/rebuild-bootstrap-v1-core.sh`, `scripts/verify-bootstrap-v1-core.sh` and
`eng/bootstrap/v1` conventions remain tooling for their explicit seed format,
not a requirement to complete C# API migration before porting. Seed corrections
use new immutable identities and retain their original provenance. Milestone
names for the revised sequence can be selected when their artifacts are qualified.

### Raven local bindings during direct translation

Use `let` when a local is never reassigned; retain `var` for mutable locals.
This also applies to `out let` declarations that receive their only assignment
at the declaring call. Mutation of an object referenced by a local does not
itself reassign that local. An unconditional C# `while (true)` may become
Raven `loop`, retaining the original break/continue behavior. Keep opening braces
on the declaration/header line and separate declarations with blank lines.
Consecutive enum members may remain adjacent without blank lines; use spacing
where comments or logical groups benefit from separation.

### Operation API naming during the port

Use unprefixed operation interfaces in both implementations (`Operation`,
`ArgumentOperation`). Concrete operation classes use `Implementation` and abstract
bases use `Base` to keep contract names available. Compile the Raven factory,
utilities, base class and concrete operations together when checking the
port. Keep the factory return type at the shared `Operation?` interface so the
host can use either implementation. Verify that every concrete class derives
from the Raven base in the hybrid build. Exercise both visitor forms through
`SemanticModel.GetOperation` because constructing nodes directly in C# can
bypass the Raven factory. Report which contracts and visitors the host supplies.
Keep naming migrations in their own commits, update generators and consumers,
and document breaking public API changes in the changelog.

### Testing the complete Raven operations assembly

The operations API and the host depend on each other. The Raven nodes take a
`SemanticModel`, and `SemanticModel.GetOperation` returns the operations
assembly's `Operation?`. Use two passes when testing the whole folder before
the remaining semantic model is available in Raven.

1. Build the .NET seed and the C# tests. In a separate output directory, grant
   the operations assembly friend access to a copy of the seed. Compile every
   `Operations/*.rvn` file together, including both generated visitors. Give
   the host and test assemblies friend access to the result. Use this first
   image only as a reference for the next build.
2. Build the C# host without `Operations/**/*.cs`, referencing the first image.
   Forward the original operation types to that assembly, including internal
   implementations used by friend tests. Check that the host defines no types
   in `Raven.CodeAnalysis.Operations`. Type forwarding also preserves the
   assembly-qualified type names in xUnit theory data.
3. Recompile the same Raven sources against the rebuilt host and the first
   image, preserving the operations assembly name and version. Use the second
   image at runtime. Verify its IL against the rebuilt host before running
   tests. A first pass against the original seed alone can mix two identities
   for `Operation`. In particular, inspect the inferred type of the operand
   match in `ConversionOperationImplementation` if verification reports an
   `object` temporary where `Operation?` was expected.
4. Run the unchanged C# test assemblies with each host. Compare test names
   and outcomes for `OperationTests`, `OperationQueryTests`,
   `OperationTreeContractTests` and the shared compiler parity suite.
   A failed theory discovery can reduce the case count. Keep the two hosts
   and their dependency manifests in separate output directories.

This checks the Raven contracts, generated visitor dispatch, rewriter,
factory and nodes together. It still uses C# binding and semantic queries.

### Testing the .NET method generator

First replace `MethodGenerator` alone. Check that the host forwards the type
to the Raven assembly, then rebuild the same source with that hybrid compiler.
Compare both generations with the C# seed using the same C# tests for generic
closures, iterators, async lambdas, runtime async, constructors, accessors,
P/Invoke and interface dispatch.

Then compile `MethodGenerator`, `TypeGenerator`, `MethodBodyGenerator` and
the emission helpers together. During the first pass, the seed's
`CodeGenerator.GetOrCreateTypeGenerator` returns the metadata type while the
Raven method generator exposes the source type. The two definitions live in
different assemblies until the host is rebuilt. Keep the closure owner
lookup typed and verify that the final host forwards both generators. Do not
change general type identity or infer equivalence from matching type names.

### Testing the .NET method body generator

Compile `Generators/Generator`, `Generators/BaseGenerator`,
`Generators/ScopeGenerator`, `MethodBodyGenerator` and the method body and
conversion helpers together. The base and override now share the same
return type. Keep both declarations unchanged throughout the two passes.

1. Compile the Raven sources against the .NET seed to produce a reference
   image. Keep it separate from the seed. The constructors of the seed's
   expression and statement generators still expect its own `Generator`.
   Verifying against the seed can report two identities for the base class.
2. Build the host without the replaced C# sources, referencing the first
   image and forwarding the replaced types. Verify the reference image
   against this rebuilt host. Check that both `ExpressionGenerator` and
   `StatementGenerator` inherit the Raven `Generator`.
3. Run the second compilation **using the hybrid compiler**. Copy the
   rebuilt host and verified first image beside the compilation driver,
   register the Raven dependency in its `.deps.json` and start a fresh
   process. Reference that same pair when compiling the unmodified Raven
   sources into a separate directory. Keeping the C# seed loaded while
   changing only the metadata references failed to resolve the
   `StatementGenerator(Generator, …)` constructor in this configuration.
4. Verify the second image against the rebuilt host. For both images,
   check that the root getter overrides the existing virtual slot and
   both `MethodGenerator` calls (`Emit` and `EmitLambda`) resolve to Raven.
5. Exercise ordinary and lambda exits through `finally`, forward and
   backward branches, scope cleanup, debugger mapping and runtime async
   payloads on both hosts. Include `MethodBodyExitTests` and compare
   individual test names as well as counts.

### Testing the .NET expression generator

Replace both `Generators/ExpressionGenerator.cs` and
`Generators/ExpressionGenerator.Patterns.cs` with the single Raven
`Generators/ExpressionGenerator.rvn`. Compile it alongside the expression
helpers and `StatementValueEmission`. Check the rebuilt host forwards
`ExpressionGenerator`, constructs it and calls `EmitExpression`. Within
the Raven assembly check that `StatementValueEmission` calls `Emit2`
on the local type. Calls to the virtual `Emit` can reference the base slot.

Verify the image against the rebuilt host, then compile the same sources
with that hybrid compiler and verify the second image. Exercise grouped
and discarded assignments, required match results, addressable operands,
async and iterator base calls, collection spreads and nullable coalescing
with the same C# cases on all three hosts. Track which other generators
are still supplied by the seed when reporting the result.

### Generated symbol partials

Keep concrete symbol visitor dispatch generated in both implementations. For symbols
whose C# `Accept` methods are generated by `BoundNodeGenerator`, the Raven class is
partial and the equivalent methods come from the same symbol-class model:

```sh
dotnet run --project tools/BoundNodeGenerator -- --raven-symbol-nodes <output-directory> ArrayTypeSymbolImplementation
```

The mode takes explicit concrete symbol names, deduplicates/sorts the selection,
and writes `<name>.symbol.g.rvn` files. It replaces only that owned suffix in the
output directory; C# files/stamps and Raven visitor files remain untouched. Unknown
symbols fail before output replacement. Include the generated partials in the Raven
project and regenerate when the selection, symbol model or generator changes.
The separately generated `SymbolVisitor` APIs continue to use
`--raven-symbol-visitors`. Preserve the handwritten class's inheritance modifiers;
partial output supplies dispatch methods, not a new class policy.

Validation covers generated syntax and matching C#/Raven visitor names, and executes
generic and non-generic dispatch through generated Raven partials. The array-symbol
port also uses this output in its shared behavioral tests.

The initial symbol-partial mode passed six generator tests, seven shared array
contracts against the emitted Raven implementation, explicit CLI ownership checks
and `scripts/codex-build.sh` on the modern .NET host.

The port project selects concrete symbols with `PortSymbolNode`. Its
`GeneratePortSymbolNodes` target tracks the project, symbol model, and generator
inputs, writes partials under the intermediate `RavenSymbolNodes` directory, and
refreshes compile items before `CoreCompile`. Keep this output separate from
`RavenSymbolVisitors`; never check intermediate generated partials into source.

Use `SKIP_RAVEN_DOCS=1 scripts/codex-build.sh` for required porting builds.
It passes documentation opt-out properties to MSBuild. When both XML and Markdown
outputs are disabled, the Raven build target forwards `--no-docs` to `rvnc`, so
project re-evaluation cannot re-enable generation. The option is part of compiler
incremental state. Explicit documentation output conflicts with `--no-docs` and
is diagnosed regardless of option order. Ordinary builds retain their defaults.

For ad hoc tests that rebuild project references, pass
`-p:RavenGenerateDocumentation=false -p:GenerateDocumentationFile=false
-p:GenerateMarkdownDocumentationFile=false`.


When translating class modifiers, preserve the resulting inheritance contract:
a C# non-sealed concrete class needs Raven `open class`; a C# sealed concrete
class normally uses plain Raven `class`. Raven `sealed class` declares an
implicitly abstract closed hierarchy, so it is not the translation of a C# sealed
leaf. Check emitted abstract/sealed flags when a port relies on inheritance or
construction, alongside visitor dispatch and behavior tests.

### Preserve publication semantics

When porting shared state, retain synchronization as well as the stored values.
An explicit Volatile.Read/Write pair can preserve a private C# volatile reference
field's acquire/release behavior in both maintained sources. Route every access
to that field through the explicit operations; do not silently translate volatile
reads or writes into ordinary field access. Test cold, repeated and dependent
reads where the component publishes snapshots or lazily follows dependency graphs.

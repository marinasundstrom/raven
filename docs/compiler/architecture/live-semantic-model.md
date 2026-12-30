# Live semantic model

This document describes the target architecture for Raven's compiler, workspace,
and language server when code is being edited. It is the shared direction for
incremental compilation, binder-owned state, analyzer execution, and VS Code
responsiveness.

The goal is a Roslyn-like editor experience: foreground semantic requests should
stay responsive, diagnostics should be correct and eventually consistent, and
the language server should present compiler-owned answers rather than owning
semantic truth.

For VS Code this should feel like the C# extension: saving a document, adding a
source file, or deleting a source file should update the live project snapshot
without a full workspace reset when the affected project can be identified.
Broader project-system changes such as references, package restore inputs, and
target-framework changes may refresh more state, but should still invalidate an
affected project graph rather than rebuilding unrelated projects by default.

## Ownership

`Raven.CodeAnalysis` owns semantic truth.

- `Compilation` snapshots define the semantic generation for a project.
- `SemanticModel` answers public semantic API questions for a document snapshot.
- Binders are execution units. A method binder owns method parameters; a block
  binder owns immediate locals, statement and expression binding state, and
  binder-produced diagnostics.
- The workspace owns project/document snapshots, analyzer scheduling, and
  diagnostic publication coordination.
- The language server owns LSP scheduling, cancellation, and presentation only.

The language server may cache rendered hover text, inlay labels, completion
presentation, and semantic-token results per document version. It must not own
symbol identity, type inference, overload selection, diagnostic truth, or binder
invalidation policy.

That cache is allowed to preserve presentation while a newer snapshot is being
computed. Diagnostics and inlays may remain visible across unrelated edits when
their ranges can be translated from the previous source text to the current
source text. They must be dropped when the edit intersects the diagnostic or
hint range, because that is the point where the cached presentation may describe
text that no longer exists.

## Semantic Queries

Expression-block binding retains the final value-producing statement as well as
its expression. `GetOperation` and analyzer traversal must reuse that binding,
including its target type and lexical scope, rather than rebinding the statement
as a discarded expression after the block scope has exited. Queries preserve the
identity of referenced locals and must not change subsequent emitted behavior.
This is shared binding behavior; retain it when porting the binder to Raven.

Capture queries reuse a valid contextually bound lambda before attempting owner
binding. An empty capture set is a completed result, not a reason to clear the
owner's semantic state. Analyzer calls such as `IsCapturedVariable` must preserve
previously validated bodies, including unrelated getters in the same type. This
contract belongs to the shared compiler API for both targets; port it with the
semantic model when that component is translated to Raven.

Public semantic APIs should stay Roslyn-shaped:

- `SemanticModel.GetDeclaredSymbol`
- `SemanticModel.GetSymbolInfo`
- `SemanticModel.GetTypeInfo`
- `SemanticModel.GetOperation`
- diagnostics APIs

These APIs choose internally whether to answer from declaration state, transferred
incremental descriptors, binder-owned caches, targeted binding, or a complete
bind. Consumers should not need cache-specific helper APIs to get correct
answers.

Constant queries validate the expression against the model's syntax tree
before evaluation. A foreign literal and a foreign reference both report
the invalid `expression` argument. When syntax evaluation cannot provide a
value, the query binds under the same semantic access and non-reporting
scope as a type query.

When computing type information from a bound expression, resolve its
contextual type once. Preserve the conversion already classified for a
cast or an `as` expression. A successful type-syntax lookup can return its
cached mapping directly.

`GetOperation` checks syntax ownership and cancellation before returning
a cached operation. Nested calls during binding can publish the operation
first. Return that same instance to preserve parent and child identity.

The operation factory sometimes receives enclosing syntax for a bound node.
Project a full `StackAllocOperation` when the syntax supplies a count
expression. Without that syntax, preserve `OperationKind.StackAlloc`, the
type and the supplied location without inventing a count child. Array
creation follows the same rule for missing invocation syntax.

For local and use declarations, prefer the syntax mapped to each bound
declarator. If a mapping is missing, use the corresponding source declarator
by position. When only enclosing syntax is available, retain the symbol and
omit the initializer. Return, yield and throw operations likewise omit a
value child when their syntax cannot identify one. Return expressions also
accept macro expansion syntax.

Declaration and control-transfer operations expose typed children through
the same lazy collection as `ChildOperations`. Reading a typed child first
therefore establishes its parent and returns the same instance as traversal. This
also applies to conditional jump conditions, interpolated string contents,
and the value and optional alignment of each interpolation. An unmapped
conditional jump has no condition child. Interpolation children follow
source order, with the value before the alignment. An omitted format is null,
while an explicit colon with no format text yields an empty string.

Operator operands and member receivers use the same parent and identity
rules. Reading either binary operand populates both positions and traversal
keeps left-to-right order, omitting unavailable children. Unary, binary,
coalescing, grouping and `nameof` projections with only enclosing syntax
keep the operation but expose no unrelated operand. Implicit conversions,
propagation, dereferences and member references can still project their
bound operands when a dedicated syntax node is unavailable.

Both `GetSymbolInfo` and `TryGetSymbolInfo` validate syntax-tree ownership
before using cached state. A matching span in a different tree cannot identify
a symbol in this model.

After contextual and available lookup miss, `GetSymbolInfo` dispatches by
syntax role. An invoked name, a member name and its receiver can refer to
different symbols even within one call. Preserve the candidates returned by
the binding region or bound expression until the common completion step.
That step applies the delegate target once, projects backing fields to their
properties and caches the result. Operation lookup is a fallback when binding
has supplied neither a symbol nor candidates.

Only use local and lambda parameter lookup for identifiers in value positions.
In `Size => Size.Size`, the receiver refers to the parameter and the name after
the dot refers to a member. Preserve that distinction before and after binding
the body. The same rule applies when resolving an individual node after
available lookup misses. For example, in a function returning an enum,
a local named `CPU` cannot supply the symbol for the name in `.CPU`.
Resolve the enum member from its target type even before diagnostics run.
Avoid caching a local declaration descriptor for that member name.

Available-state queries can use the fast parameter lookup. Only
authoritative queries may fall back to contextual parameter binding.

When a loop or sequence pattern needs an element type, use
`SequenceTypeUtilities` with the compilation's selected sequence definitions.
A type named `IEnumerable<T>` or `IAsyncEnumerable<T>` may be unrelated to
those definitions. In that case, leave the loop variable to ordinary binding.
For example, a custom `IEnumerable<string>` with an integer enumerator can
yield an `int` local. Both symbol and type queries must agree with the binder
before and after diagnostics.

Keep the complete file-scope index for declaration discovery. When creating
the program binder or ensuring its function declarations, exclude functions
owned by namespace blocks. Caching the program binder on those declarations
would expose them to unqualified calls and could introduce false duplicate
diagnostics. Resolve earlier statements in the same scope by visiting the
owner's preceding siblings.

For an identifier used as an invocation argument, resolve a visible local or
parameter before considering a contextual method group. Ordinary value queries
must not search all imported functions or complete unrelated source declarations
merely because the identifier occurs in an argument. If no visible value is
available, retain contextual binding so method-group overload selection remains
authoritative. This ordering belongs in the shared semantic API, not in analyzer
or language-server workarounds.

For repeated `GetSymbolInfo` queries, the cache lookup records a symbol
mapping hit or a bound-node hit. Returning that answer through the public
API must not count it a second time. Reconstructing a symbol from a stored
node-interest descriptor counts as a mapping hit when the ordinary cache
misses. Projecting a backing field to its property does not add another hit.

When available lookup returns only method candidates, `TryGetSymbolInfo`
must allow contextual selection before reporting the group. For example,
the delegate type in `let callback: System.Action<string> = Logger.Log`
selects the string overload even when this is the first query. Resolve the
delegate target once per binding attempt. Without a target, preserve the
candidate set.

Inside an authored macro body, only look up macro parameters in value
positions. In `ToString.ToString()`, a parameter named `ToString` supplies
the receiver. The name following the dot identifies the invoked method.

Before treating a simple invocation name as constructor shorthand, available-state
lookup must respect containing and inherited methods with that name. If scoped
lookup finds a method group, defer to authoritative overload binding. Keep source
namespace declaration completion suppressed during the scope probe: correctness
must not turn a cheap candidate query into completion of unrelated declarations.
Invoked-name, invocation-symbol and invocation-type queries must agree cold and
warm, without a language-server workaround.

Invocation queries should reuse an existing invocation result within the current
semantic snapshot before reconstructing available candidates. Preserve pipeline
context and provisional callback recovery, and retain the existing cache rules
for diagnostic collection and invalidated snapshots. This reuse belongs inside
the semantic API so analyzers and language services receive the same answers.

For a piped call, the target name and the invocation must resolve to the
same method whether queried before or after diagnostics. Resolve both through
the invocation on the right of the pipe. When callback recovery is needed,
walk each argument once and refresh every callback before rebinding the call.
Stopping at the first successful refresh can leave later callbacks stale.

For a named callback argument, resolve the label against each candidate's
parameter names using the overload mapper. The source position can refer to
a different delegate when arguments are reordered. Only positional arguments
use the receiver offset. The available query may still defer when it cannot
obtain candidates without binding a body.

A lambda signature and a direct query for one of its parameters must
report the same explicit default before the body is bound. Both paths use
the parameter's type to evaluate the authored default. Literals need no
binder. Other constant expressions use the incremental binder for the
lambda. A default written on the parameter takes precedence over one
inferred from a delegate.

If available lookup cannot finish generic inference for an overload, it
defers the whole call to authoritative binding. Once arguments are known,
constraint filtering preserves declaration order. If every candidate fails
its constraints, the result retains the original candidates and reports
`CandidateReason.OverloadResolutionFailure`. Otherwise the result exposes
only applicable candidates. The invocation, target expression and member
name share the selected symbol information.

Ordinary type-name formatting must not probe union classification just to decide
whether to append union alternatives. Check the requested display options and the
union-symbol contract first: source union classification can bind attributes.
This keeps formatting used by binder lifecycle snapshots from triggering unrelated
declaration work, while preserving explicitly requested union display.

Both `GetSemanticModel` overloads resolve tree identity before considering
local macro projections. A generated tree keeps the model registered by its
expansion, even if a different source file has identical text. Position lookup
still checks the supplied tree's bounds. For a split authored document, it
prefers the projection for the requested position, matching path and text
before falling back to exact text alone.

Effective namespace member enumeration resolves one model per enumeration.
It expands direct macro members, declaration macros and freestanding expression
statements at their original position. An explicit empty list removes the
invocation. A missing result or a non-member node preserves the original
syntax. Cancellation is checked before model lookup, at each authored child
and between members of the same expansion.

When a reused source symbol needs declaration attributes, the registered
tree takes precedence. If its tree is stale, lookup requires a nonblank path
(case-insensitive), the same span and the same syntax kind in exactly one
current tree. A second matching tree makes the reference ambiguous. Lookup
then returns no declaration or model, regardless of document order. Only
the unique replacement needs a semantic model.

The compilation keeps source and generated models separate. Declaration and
entry point passes take source snapshots only. Transient source models do not
replace cached ones. Concurrent creation and bulk setup share a lock on misses,
while an existing model can be returned without scanning the source tree array.
A failed bulk pass retains published models and retries missing entries.

Source declaration work proceeds in compilation-wide passes. A type request
creates every document's type shells, selects the source Object root when enabled,
then declares source-core namespace values. Signature requests also bind every
document's member signatures before synthesizing default constructors. Completion
uses a fresh snapshot of the models, creates all declaration binders, then
completes sealed hierarchies. Only then can queued document requests proceed.

When a positional record is declared before its source base, the base may
still have only a type shell. Before creating properties, the derived record
asks the base's declaring model to bind its header and register its primary
constructor if missing. Each intervening record follows the same rule.
This lets positional parameters reuse inherited properties without allocating
another backing field. The declaring model for each file owns its constructor.

After member signatures are available, default constructor synthesis combines
instance constructor declarations across partial types. Static constructors do
not suppress an instance default. The pass looks only at already-declared
`.ctor` members to avoid forcing primary constructor completion. Parameterized
structs and record structs retain a zero-initializing value constructor unless
an explicit parameterless one exists. The binder reuses this symbol.

The host supplies a stable snapshot for each pass through
`DeclarationPhaseServices.GetDeclarationModels`. After bulk creation, the store
publishes one read-only snapshot in compilation syntax tree order, with
each tree represented once. Querying individual files before setup does
not change that order. Failed setup leaves the snapshot unpublished and
allows a later pass to retry missing models. A recursive query on the
declaring thread must return without starting another pass. If hierarchy completion
fails, the completed signatures remain available for the next attempt.

Acquire source declaration access before document access because macro expansion
can request another document. Synchronous acquisition establishes ambient ownership.
After asynchronous acquisition, the caller enters its own ambient scope so nested
queries see the correct execution context. Completion publishes the finished state
before releasing the gate. Each queued waiter rechecks completion after acquiring
the gate and releases it immediately if declarations are ready. The initiating
document can continue binding while those requests proceed.

Ambient semantic/declaration access and query-binding depths must clear their
execution-context entries when the outermost scope exits. An inactive depth is
absent (`null`), not a stored zero: keeping a value-type zero in each instance's
`AsyncLocal` makes subsequent context updates copy entries for previously visited
models and compilations. Preserve nested depth, idempotent disposal, cancellation
and the separation between async gate acquisition and caller-owned ambient access.

Narrow semantic queries are not diagnostic-production APIs. They may bind the
state needed to answer the requested symbol, type, constant, or operation, but
they should not collect full binder diagnostics as a side effect. Full diagnostic
collection belongs to diagnostic APIs and the diagnostic lanes.

Hover presents nullability from `SemanticModel.GetTypeInfo` at the referenced
expression. It keeps the symbol's declared nullable annotation in the Raven
signature and, for nullable locals and parameters, adds the contextual flow
state (`maybe null` or `not null`) for that exact program point. The language
server does not reproduce branch analysis, and local-reference hover does not
take a syntax-only shortcut that could hide a compiler-owned flow change.

Pattern-head symbol queries return the constructed variant selected by binding,
including imported CLI member unions whose variants are ordinary nested structs.
A first query must initialize the source declaration/import context before binding
the enclosing pattern; it must agree with a query made after diagnostics.

For nested patterns, binding and contextual case lookup use the nearest
pattern owner. Inside an arm of `match outer`, the expression
`inner is .Ready(_)` uses the type of `inner`. If that union has no
`Ready` case, the invalid reference has no case symbol even when the
outer union declares one.

When substituting concrete types into a copy of generic arguments, allocate
a `TypeSymbol[]` and copy into it. An immutable array upcast from type
parameters can retain a narrower runtime array type, even after `ToArray()`.

For a qualified constant in a pattern, the terminal name can belong to
either a qualified type name or a member access expression. For example,
in `value is JsonValueKind.Array`, a symbol query on `Array` should return
the enum field even if a type named `Array` is visible. The qualifier has
its own symbol. Only the terminal name uses the bound constant value.

## Binding And Incremental State

Binders are cache-derived from syntax and semantic context. They can keep state
that they are responsible for because their lifetime is controlled by the
compilation/semantic-model layer.

Binder reuse is valid only when both the syntax and semantic context are still
equivalent:

- syntax identity or an accepted incremental match is preserved;
- parent binder and owner context are equivalent;
- containing member signatures, imports, options, and referenced assemblies
  still define the same semantic environment.

When a syntax owner changes, stale binders and their owned diagnostics should be
discarded. A new binder recreates symbols and diagnostics lazily as queries ask
for them.

The preferred query path is:

1. declaration tables and member-signature state;
2. transferred owner-relative semantic descriptors;
3. targeted binding of the relevant owner, block, statement, expression, or
   pattern;
4. complete binding only when the API explicitly requires full semantic state.

Hot incremental paths should operate on immutable `SourceText` spans instead of
rendering syntax nodes to temporary strings. When a derived string is genuinely
needed repeatedly, cache it at the immutable syntax, symbol, binder, or snapshot
boundary that owns its validity; do not add cache-specific responsibilities to
language-service callers.

## Diagnostics

Diagnostics are produced by distinct owners:

- syntax diagnostics are produced by the parser and syntax tree;
- compiler diagnostics are produced by binders and compiler validation;
- analyzer diagnostics are produced by analyzers through the workspace analyzer
  driver.

The language server publishes diagnostics through lanes:

- syntax diagnostics are fast and foreground-safe;
- document compiler diagnostics are background semantic work for the active
  document;
- project compiler diagnostics are broad compiler work;
- document/project analyzer diagnostics are broad analyzer work.

One-shot `rvnc` analysis uses the same project/compilation snapshot that emission
will consume. The internal workspace diagnostics entry point accepts that pair
and retains the ordinary analyzer traversal, option mapping, failure recovery and
compilation-keyed cache. Public workspace diagnostics continue to use an isolated
analysis compilation for interactive callers. Do not remove `Compilation.Emit`'s
own validation: supplied diagnostics can still come from a different compilation;
when the same compilation was analyzed, its completed diagnostic state is reused.
Generators run when that compilation is created, not again to create a second
analysis compilation for the driver.

Diagnostic results must be tied to a document/project snapshot and editor
document version. Stale results are dropped. Skipped, canceled, or failed
background semantic/analyzer work must not publish an empty diagnostic set that
erases the last valid analyzer diagnostics. The previous result remains visible
until a newer successful lane result replaces it.

For active editor feedback, syntax diagnostics may publish before semantic
diagnostics. That syntax publish should merge with the last successful semantic
and analyzer lanes where possible instead of clearing them. The merge is
presentation-only: ranges are translated across non-intersecting edits, and any
diagnostic whose previous span intersects the edit is removed immediately.

The compiler diagnostic lane must also be deterministic for a single snapshot.
Diagnostic traversal may use incremental binders, transferred owner diagnostics,
or cached declaration state, but it must not derive diagnostics from an
incomplete owner context. Attribute binding is a representative case: an
attribute written on a type declaration must be validated against that declared
type even if the declaration also synthesizes members such as union helpers,
accessors, or `ToString`. If an incremental binder for the declaration is missing
or stale, the semantic model should recover the declaration owner from compiler
declaration state rather than falling back to the parent binder's containing
symbol. False diagnostics from an invalid cached owner are worse than delayed
diagnostics because they make the editor disagree with a one-shot compilation.

Nested type recovery must also distinguish the declared type from its enclosing
type. A parent type binder is reusable only when its containing symbol is the
canonical symbol for that declaration. Reusing an outer type binder for a nested
class can rebind its methods against the wrong base type and erase override
metadata during emission after operation queries. This ownership contract is
shared across targets and must be retained when porting the semantic model.

This mirrors the user experience expected from C# tooling: analyzer diagnostics
may arrive later than syntax/compiler diagnostics, but the Problems list should
not flicker or permanently lose diagnostics because a background pass was
canceled or preempted.

## Analyzer Execution

Analyzer execution should remain Roslyn-like:

- analyzers register syntax, symbol, operation, syntax-tree, or compilation actions;
- analyzer instances are stateless executors;
- the workspace/analyzer driver owns traversal, caching, cancellation, and
  invalidation;
- analyzers use public semantic APIs and `SymbolEqualityComparer.Default`;
- analyzer callbacks avoid broad diagnostic APIs.

A cold analysis may walk a document once and dispatch all applicable registered
actions. After an edit, the target shape is to rerun only actions whose syntax or
symbol scopes were invalidated. Broad analyzers such as unused-member or
unused-variable checks should be modeled with symbol/operation actions and
shared cores instead of forcing each callback to rescan a full document.

Analyzer diagnostics should be deterministic for the same snapshot. Concurrent
execution is allowed when an analyzer opts in and follows the stateless contract.
The driver merges results in deterministic order before publication.

Symbol-action analyzers may require a semantic model to enumerate the declared
symbols in a document. The workspace/analyzer driver materializes the applicable
symbol set first, releases semantic access, and then dispatches symbol analyzer
callbacks. This keeps foreground semantic requests from waiting behind
long-running symbol analyzers while preserving compiler-owned symbol identity
for the snapshot.

Operation-action analyzers require the operation tree for executable syntax. The
workspace/analyzer driver should create operation roots through the public
semantic model, traverse operations once per document snapshot, then dispatch
matching operation actions in deterministic order. This keeps returned-value,
assignment, member-reference, and invocation analyzers from each issuing their
own broad syntax walk plus `GetOperation` query.

Compilation, syntax-tree, and syntax-node analyzers may call public semantic APIs
from callbacks. The driver uses short callback-scoped semantic leases for those
actions, and busy background runs may skip/requeue when the semantic gate is
already held. Semantic access is reentrant within a semantic model so callbacks
can safely use public APIs while their callback-scoped lease is active. The
driver should avoid holding semantic access while it is only walking syntax,
because syntax traversal itself is not semantic truth.

Before source declarations are complete, semantic leases coordinate through a
compilation-owned initialization gate. This establishes one lock order for
cross-document declaration binding and attached or freestanding macro expansion.
A request cannot hold one document's semantic gate while another declaration
pass needs it. After declaration initialization, documents retain independent
semantic gates. Async callers establish ambient initialization ownership alongside
their semantic lease; background try-acquire paths remain non-blocking.
Document diagnostics acquire the same semantic lease before invalidating macro
state or entering the diagnostic-collection lock, including cached-result queries.
This preserves declaration → semantic → diagnostic lock order and honors cancelled
requests before returning cached diagnostics. Calling the internal document API
directly must be as safe as calling through the workspace.
On runtimes without multithreading, both declaration and semantic access skip
semaphore acquisition while still honoring cancellation. In particular, the
single-threaded WebAssembly compiler worker cannot call synchronous semaphore
waits, even when the semaphore is available.

Property and indexer signature declaration registers the accessor and arrow-body
binders without binding those executable bodies. Body queries, diagnostic traversal
and emission use those binders afterward, with the completed member signatures in
scope. Arrow-bodied indexers retain their body binder under the arrow syntax node,
just as properties do. Stored-property type inference still evaluates an initializer
when it is needed to determine the declared type. Apply this boundary consistently
to ordinary, record, union and extension members in the shared compiler.
Deferred accessor recovery must preserve declaration identity for overloaded indexers
and recognize `init` as setter ownership. Document diagnostics must bind deferred
accessors just as full-compilation diagnostics do.

Namespace member discovery classifies types before hashing them for duplicate
suppression. Only actual containers enter the query-owned duplicate set; synthesized
containers retain precedence. Classification must keep source attributes lazy and
observe the current declaration state rather than caching a negative result.

Global import directives and their ordinal name set are syntax-only facts owned
by one compilation snapshot. Build and publish them together without consulting
the semantic declaration index, which can require binders while it is being built.
Preserve directive ordering, duplicates and original syntax locations. Namespace
binders copy the name set before adding local or ancestor imports. New source
snapshots get fresh facts; no resolved import symbols or binding diagnostics are
shared through this index. Macro-only syntax trees remain outside the consumer
scope, matching ordinary import enumeration.

Incremental reuse retains only compilation-independent metadata and declaration
state, never the previous compilation itself. Superseded editor compilations and
their bound symbols must remain eligible for garbage collection. Portable reference
fingerprints still determine whether a metadata context is safe to reuse. This
metadata reuse remains valid when parser recovery requires all source semantic
state to be rebuilt. Process-wide reflection caches must also use weak keys
when their keys would otherwise retain discarded metadata contexts.

## Language Server Scheduling

Foreground requests are:

- hover;
- completion;
- signature help;
- definition;
- references and rename where applicable.

Foreground requests may preempt background semantic work and should not wait
behind diagnostics, analyzers, full-document inlays, or semantic tokens unless
they require the exact same compiler-owned state currently being produced.

Background requests are:

- compiler diagnostics;
- analyzer diagnostics;
- semantic tokens;
- broad/full-document inlay hints;
- project-wide symbol refreshes and outline refreshes.

Background work should use cancellable or try-acquire paths, verify snapshot
versions before publishing, and requeue skipped work without spinning. Semantic
tokens and broad inlays may degrade to syntax-only or cached presentation when
semantic access is busy. Hover and completion should always ask the compiler for
authoritative semantic answers.

Full-document inlay hints follow the same presentation rule as diagnostics.
Cached hints may be reused or translated for unchanged ranges while a debounced
or background inlay request waits for semantic access. Focused inlay requests for
the visible range or cursor-adjacent area may bind authoritatively and replace
the cached presentation sooner.

## Lookup Boundaries

Compiler internals should prefer context-aware lookup services instead of
walking the public merged `GlobalNamespace` view on hot paths.

The merged global namespace is primarily a presentation/API view. Internal
lookup should normally query source declarations and referenced metadata through
specialized helpers that understand precedence, imports, namespace-member
exposure, and metadata loading costs.

Source declarations normally take precedence over metadata declarations in the
same namespace and with the same identifier. Lookup services should make that
precedence explicit instead of relying on merged tree traversal.

Namespace path and simple type name caches publish hits and misses only
when source signatures were already declared at the start of the lookup.
An earlier metadata hit may still be shadowed by a source type, and an
earlier namespace may still acquire a source part. A lookup that triggers
declaration work must not publish the result of its incomplete traversal.
The simple name cache distinguishes arity. Metadata-only lookup continues
to bypass source types through the selected metadata provider.

Extension container lookup caches each declared source namespace separately
by member name and requested kinds. For a merged namespace, suppression
applies to each source part. Indexed metadata providers receive exact method
names directly, without enumerating their namespace members. Source traversal
takes one snapshot per visited type, without forcing declarations. It filters
the members by name while visiting nested types independently, and skips
child namespaces. Receiver applicability remains a binder decision.

NamespaceScopeLookup walks enclosing namespaces up to and including the
parent binder’s namespace. The boundary uses the metadata name so different
symbols representing the same namespace agree. The parent then applies its
imports before searching farther out. Symbol enumeration keeps the other
arities from the winning namespace and skips outer type families.

ImportScopeLookup resolves aliases before ordinary names. An alias shadows
other declarations even if its kind differs from the requested kind. Type
lookup checks the current namespace, explicitly imported types, open scopes
and the parent in order. With declaration completion suppressed, indexed
source types and already declared source members remain available. Referenced
types found through namespaces still pass through compilation metadata
resolution. The metadata reader and writer formats are unchanged.

ImportMemberLookup searches values and types together. A local type hides
other imported types, while static factories from type imports remain visible.
When no such value matches, lookup yields the local declaration before reading
the rest of its type family. Open type scopes contribute nested types, union
cases, constants and static members except constructors. A namespace can also
resolve to a type of the same name. The binder supplies namespace members
according to the compilation options and provides static extension searches.
During declaration suppression the initial metadata lookup uses references
only. A companion resolves to its associated union when available.

UnionCaseLookup collects unqualified case candidates for calls and patterns.
It walks enclosing types first, then import scopes from nearest to farthest.
Wildcard imports open a union, including one resolved through a namespace of
the same name. Importing or aliasing a union by itself leaves its cases
qualified. A case alias matches its alias name and the underlying case arity.
Repeated projections of a definition keep the first candidate. When a symbol
has no definition, only the same instance counts as a duplicate.
Identifier and pattern checks stop at the first matching case. Invocation
diagnostics stop at the first distinct pair and retain lookup order. The
search holds at most two case symbols and reads the first definition only
when comparing a different instance. BlockBinder formats the pair and
attaches the diagnostic to the invocation.

UnionPatternTargets shares carrier identity across binding, lowering and
exhaustiveness analysis. Carrier comparisons use the original definition,
name, generic arity and namespace. Member comparisons also account for
nullable decoration and metadata identity. A null constant requires a null
or nullable alternative. Reachability still compares complete types, since
different constructions of the same generic type can cover different values.
For a qualified case pattern only the rightmost name supplies case arguments.

UnionPatternAccessors searches the carrier first, then its definition, the
member and the input type. Each owner is searched once. A boolean instance
`TryGetValue` with a single out or ref parameter of the exact member type
takes precedence over a projection on the same owner. Binding can match an
open definition, while two closed members with different arguments remain
distinct. Lowering leaves interface provider extraction to emission. Both
paths preserve the ordinal and carrier check for projected union cases.

PatternLowering normalizes patterns for both `is` and match arms. It uses
the rewritten input type and the host null type. Empty properties and null
discards normalize before union extraction. Nested union patterns continue
with the selected member type. The rewriter visits bounds in source order
and reuses unchanged nodes.

MatchLowering visits the input once, then visits each pattern, guard and
body in order. It snapshots mutable inputs before any arm runs. A final
unguarded discard can fall through directly. Otherwise unmatched inputs
reach the host's compiler failure, including unnamed enum values. Normal
arms share a join label when they need to skip later arms. Abrupt exits
use BoundNodeFacts and keep their original destinations. Lowerer supplies
types, symbols, conversions and fallback construction through
MatchLoweringServices.

Carrier constructor lookup compares the full parameter type with the
requested member. A matching open definition is retained only until an
exact signature is found. The selected method is substituted once for a
constructed carrier. Pattern accessors use the same open-definition check.

UnionLowering builds the concrete case before constructing its carrier.
An explicitly requested case stays unwrapped. Empty cases prefer a
parameterless instance constructor, then a single unit parameter. The
CLI fallback uses the same creation path without revisiting arguments.
Conversions reuse a selected carrier constructor. When lookup is needed,
a generic case is projected onto the target union by ordinal. The host
handles expression trees and classifies implicit argument conversions
with user-defined conversions disabled.

ExtensionBinder dispatches live searches and cache probes through
GetExtensionSource. Binders that introduce no extension scope forward both
requests to their parent. ImportBinder and NamespaceBinder each own a lazy
ScopedExtensionSearch. A probe before the first live lookup returns a miss
without creating the search or any of its five caches. An invalid receiver
or an empty name-only request exits before resolving the source. GlobalBinder
continues to stream members directly from the global namespace.

ImportBinder and NamespaceBinder provide declaration readiness through
ExtensionCacheScope. Receiver and name lookups check readiness on enumeration.
Before declarations are complete they collect candidates directly. Once ready,
each binder caches its own ordered results, including inherited candidates.
A probe never substitutes a parent hit for a missing local result. Receiver
lookups separate static and instance members, methods and properties, and
partial and exact searches. Name-only method lookup creates its dictionary on
first cacheable use and compares names case-sensitively.

ExtensionAggregation combines a namespace or an ordered set of imports
with the parent search. Imported namespace and type scopes precede direct
type imports. Parent lookup starts after local enumeration finishes. A
single candidate builder retains the first member for each shallow lookup
identity across those boundaries. Name-only searches preserve open overloads.
Receiver searches pass the static and partial-match choices to both levels.

For an invocation such as `(5).Pick(1)`, available receiver lookup first
checks the type of the whole receiver. If that yields no usable type, it
looks through the parentheses before searching for extension methods.
This keeps grouped literals eligible for lookup without binding the body.
Candidate filtering includes the implicit receiver in the parameter count.
Only sets with multiple candidates require ordering by receiver match.

ExtensionScopeLookup streams candidates from a single namespace or imported
type. The global, import and namespace binders use the same iterators. Lookup
by name checks accessibility without matching a receiver or constructing a
generic member. Receiver-based lookup skips missing and error receivers before
opening the scope, excludes framework projection adapters from static methods,
then checks applicability and accessibility in that order. Only accessible
matches reach construction. Stopping enumeration stops the underlying search.

ExtensionReceiverApplicability checks instance and static methods and
properties. Partial lookup and error recovery defer receiver matching. A static
candidate must still declare a receiver. Concrete matches allow identity and
standard implicit conversions. Generic matches check inferred arguments against
the original container parameters before the method parameters, leaving
uninferred parameters for invocation binding. The binder provides constraint
resolution and substitution through ExtensionConstraintServices. RuntimeSelfTypes
retains responsibility for target-specific conformance.

A successful match returns an ExtensionReceiverConstruction value. The binder
checks accessibility before constructing the method or property. The match
retains the static receiver type and the substitutions for one method. Only
that exact definition reuses the checked bindings. Partial matches, projected
definitions and sibling accessors infer independently. If the receiver cannot
supply every argument, the open member remains available to invocation binding.
Generic container lookup selects a method by its original definition.

ExtensionReceiverInference matches a named receiver directly, then tries its
interfaces and base classes in order. A failed candidate leaves the caller's
substitutions unchanged, including bindings widened by implicit conversions.
Array parameters require equal ranks. Only vectors use the shortcut for
single-argument collection interfaces. Binding permits user-defined conversions
when reconciling repeated parameters. Extension conversion lookup disables them
to avoid recursively searching for the conversion being classified.

ExtensionScopeDiscovery walks directly imported types and namespace roots.
It checks direct members before nested declarations and never opens a child
namespace. The requested name filters members only. An ordinary enclosing
type can still contain a static extension container. Metadata providers with
`INestedTypeDiscovery` can supply nested declarations independently of filtered
member queries. Other types provide a single unfiltered snapshot for recursive
searches. An exact index hit already identifies the individual container and
needs no additional nested search. The binder supplies declaration completion
and index access, and checks receiver applicability and accessibility.

The shared extension lookup queries only the requested member kinds through
`ExtensionLookupServices`. A cache-only query returns false if any requested
kind misses. Its result retains hits for the other kinds and ignores outputs
from failed queries. It never falls back to live lookup. Each kind keeps the
first symbol for each shallow lookup identity in discovery order.

A namespace contributes its own candidates before its parent. An import
binder visits namespace-or-type scopes in order, then direct type imports,
then inherited candidates. The same ordering applies to name-only searches.
Each lookup owns a local `ExtensionCandidateBuilder`. It waits for a second
candidate before computing identities and for a second distinct candidate
before allocating an array builder. Taking an immutable snapshot preserves
the earlier result if more scopes contribute candidates later.

Import and namespace binders keep independent caches for instance and static
methods and properties. A live query publishes one lazy computation per
name, receiver lookup identity and matching mode. The key stores the identity
string instead of retaining the receiver symbol. A cold probe skips identity
construction and dictionary allocation. A probe of a pending or failed entry
reports a miss without evaluating the lazy value. A parent cache hit does
not establish completeness for a child namespace or import. The child must
first perform its own live search, which includes inherited members. Binders
that introduce no additional extension scope can still forward probes.

`ExtensionMemberLookupResult` is a readonly record struct. Its default value
and explicitly empty results compare equal and expose iterable empty arrays.
Nonempty arrays use immutable array storage identity for equality. Lookup
reuses a cached array when its symbols are already distinct.

Alias targets follow this rule during early declaration binding too. While
declaration completion is suppressed, qualified non-generic type aliases consult
the source declaration index before retaining a metadata candidate. Only the
matching indexed source candidate is requested; this must not require eagerly
binding every source file. This matters during bootstrapping, when source and the
referenced bootstrap assembly intentionally contain matching type names.

## Current Gaps

The following areas still need cleanup before the editor loop is fully live and
cheap:

- Project compiler diagnostics still use broad compilation diagnostics. Keep
  that lane background-only and cancellable; foreground editor requests should
  not wait behind it.
- Document compiler diagnostics can still force declaration completion or a
  wider bind when owner state is missing. That is valid for correctness, but
  owner recovery should keep moving toward declaration-scoped binders and
  binder-owned diagnostics.
- Hover over metadata-heavy or generic symbols can still spend most of its time
  in direct invocation or generic symbol resolution. Headless runs should track
  these slow paths separately from correctness fixes so the compiler API remains
  complete while hot paths become cheaper.
- Watched-file handling should invalidate selectively. Saving an open source
  document must not reset the workspace because the text-document snapshot is
  already authoritative. Closed source-file changes and deletes should update
  known documents in the current solution without reopening projects. Source
  creates should re-evaluate only candidate project membership and add the
  document to the affected project when possible. Project files, project
  references, NuGet/package references, assembly references, `.editorconfig`,
  and unmatched source-file create events may require broader project-graph or
  option invalidation, but those paths should update the affected project state
  instead of rebuilding every semantic cache by default.
- Declaration-binder recovery is still explicit for several declaration syntax
  forms. Over time this should converge on one declaration-owner recovery path
  instead of per-declaration fallbacks.

## Validation

Important validation scenarios:

- one-shot compilation still binds and emits correctly;
- body-only edits preserve unrelated semantic state;
- wrapping top-level statements in `func Main` recovers deterministically;
- cross-file additions update the active project snapshot;
- watched macro-source changes refresh consumer references and include open
  consumer documents in the diagnostic publication set; repeated notifications
  with unchanged source do not trigger another publication;
- lambda and extension-method chains bind in receiver order;
- analyzer diagnostics remain visible while newer analyzer work is pending;
- compiler diagnostics remain visible across unrelated edits while newer
  snapshot diagnostics are pending;
- diagnostics disappear immediately when the edit intersects the diagnostic
  source span;
- full-document inlays remain stable across unrelated edits while newer inlay
  results are pending;
- foreground hovers remain responsive while diagnostics/analyzers/semantic tokens
  are running;
- repeated hovers after warm-up reuse compiler-owned state.

Use headless language-server scenarios for editor workflows and focused compiler
tests for binder/semantic-model behavior. Runtime/sample validation remains the
authority for emitted program behavior.

Macro fragment semantic queries resolve nested macro names in the authored invocation's scope, including its imports. They return the macro symbol and authored token span independently of symbols produced by the nested expansion, so hover can describe a nested macro as well as expressions inside its body.

### Named parameter patterns

Tuple/sequence parameter syntax declares one `ParameterSymbol` with an implicit
metadata name. Its designations declare `LocalSymbol`s populated by the owning
body binder. Cold `GetDeclaredSymbol` queries on those designations bind the
owning block or expression body through the semantic model; clients do not need
to request diagnostics first. Both body forms bind parameter extraction before
resolving body references. Refutability is diagnosed against the incoming type,
without changing the method's ABI parameter count.

`ParameterSymbol.BindingPattern` exposes caller-facing pattern syntax for source
and imported parameters, including generic substitutions. This is an intentional
Raven-specific API: imported syntax is detached presentation data, not source
that clients should bind or navigate. Ordinary named parameters return null.
Source patterns retain their source locations; imported patterns have no source
declaration. Symbol display uses this structure when `IncludeName` is requested;
`IncludeType` alone continues to display only the input type. Editor signature
help delegates parameter formatting to this shared compiler display path.

## Implicit auto-property identity during rebinding — 2026-10-01

Repeated diagnostics, semantic queries and emission may revisit an implicit
nonprivate auto-property declaration. The member binder now reuses its completed
source accessor symbols, setter parameter and backing field within the compilation.
It still replaces incomplete signature skeletons through the existing path. This
prevents duplicate setter members and keeps property associations identical to the
symbols enumerated by the containing type. Explicit accessors, interface/extension
properties and private field-only storage retain their existing paths.

The Order declaration from neoCLR's order-collections sample exposed this shared
compiler issue while preparing object metadata emission. A regression reproduces the
identity mismatch without a native backend, then checks repeated binding, canonical
member enumeration and ordinary .NET constructor/property execution. This is a
shared compiler fix, suitable for the shared line independently of native object
support; it must not be treated as permanently target-specific.


### Unresolved overload return types

An overload with an unresolved generic return type remains a candidate. Available
return-type queries must not discard it and then report a concrete return type
from a different overload. For example, the unit-returning callback overload of
`Run` cannot determine the type of `Run(() => 41)` while the generic callback
candidate still awaits inference. Both the best-candidate and common-return-type
shortcuts decline that answer and allow authoritative binding to resolve it.

Cold `GetDeclaredSymbol` and `GetTypeInfo` must agree with queries after diagnostics,
including when an available-type query ran first. Language services present those
compiler answers; no client-side task-name or callback-result substitution is
needed. This changes no Runtime Contract option, metadata signature or ordinary
.NET runtime convention.

The native line carries main `752d240b4`. Its `NeoClrMetadataProbe
--native-function-inference <project>` check loads the project’s native references
and verifies a cold `Task.Run(() => 41)` local and its awaited value. The compiler
answer must be `Task<int>` and `int`, independently of editor rendering.

### Delegate hints for conditional method-group calls

Invocation argument binding must not target an explicitly parameterized lambda
with a delegate of a different arity merely because that overload appears first.
The fallback delegate hint filters by explicit parameter count; implicit-parameter
forms and method groups retain their existing inference paths. System.Delegate
and MulticastDelegate candidates retain their unshaped-handler policy. This is
pre-binding guidance, not a replacement for authoritative overload resolution.
If no delegate has a compatible arity, the original hint remains available solely
to preserve the existing conversion diagnostic for the invalid call.

Conditional access uses the same hint helper. Previously Select's one-parameter
candidate could be selected correctly while argument binding retained a conversion
diagnostic from the indexed overload's hint. Cold and post-diagnostics queries
must agree on both the selected symbol and absence of that rejected-hint error.
No Runtime Contract configuration or metadata representation changes.

### Nullable generic invocation inference

For an unconstrained `T?` parameter, the question mark annotates `T`; it does
not require stripping a nullable value argument during inference. For example,
`Coalesce<T>(value: T?, fallback: T) -> T` called with `int?` and `int` infers
`T = int?`, matching C#. Struct-constrained nullable parameters retain their
nullable-value projection and inference rules.

An available-state generic candidate is only usable when its known argument
conversions support the inferred substitution. Partial inference must leave the
candidate unresolved when a conversion fails or applicability is unavailable,
allowing ordinary binding to collect all bounds. `GetSymbolInfo` and `GetTypeInfo`
therefore agree before and after diagnostics, for source and imported methods.
This is shared inference and semantic-model logic; validation of .NET metadata
and runtime behavior does not establish native neoCLR execution.


### Abstract obligations across partial declarations

Early missing-abstract-member checks consider declared override candidates in all
parts of a source type. Each part's semantic model supplies its effective members,
including macro-introduced members. A handwritten part must not report a missing
property merely because its generated override is still completing in another
part. Final signature and override validation remains owned by the member binder.


### Cold source enum constants

Indexed type lookup may expose a source enum before its constants are declared.
Exact member lookup completes the declaring semantic model's member signatures
before reading enum fields, just as qualified namespace lookup does. Optional
parameter defaults and collection arguments must resolve the same source constants
before and after diagnostics, including when bootstrap metadata contains an enum
with the same fully qualified name. This is shared semantic-model behavior; the
regression uses .NET metadata and does not establish native neoCLR execution.

### Source constant completion

A constant initializer can be unresolved while declaration signatures are being
collected, especially when source types shadow bootstrap metadata. Later binding
must complete the same source field symbol with its resolved type and constant
value. Creating a replacement leaves earlier bound references and emission using
stale nonconstant state. A successful completion clears the provisional initializer;
a later unresolved query must not reset a completed constant. A computed null is
a valid constant value, not evidence that completion failed.

This is shared language behavior, with matching `SourceFieldSymbol` completion
support in C# and Raven. Binding still belongs to the C# bootstrap compiler until
that component is ported. Modern .NET regression tests check literal metadata and
runtime behavior for explicit and inferred types, both declaration orders, and
queries from built-in analyzers. They do not establish native neoCLR execution.


### Generic invocation recovery

Generic pre-inference must tolerate the same recovered syntax as ordinary argument
binding. Missing argument nodes or expressions have no natural type to infer;
skip them during candidate pre-inference and let ordinary argument binding and
parser diagnostics report the error. Callback discovery must also tolerate missing
arguments. GetDiagnostics and Emit must return errors for malformed callback
syntax instead of throwing, including an incomplete block lambda in an imported
LINQ invocation or a source generic method invocation. This rule belongs to the
shared binder and must be retained when that binder is ported to Raven.

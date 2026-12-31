# Explicit-only metadata import

## Mixed framework inputs on .NET

When a framework reference list includes native binaries such as
`aspnetcorev2_inprocess.dll`, the emitter skips entries without a managed
assembly identity, just as semantic import does. Managed assemblies retain
their original order and identity. Missing files still surface as errors
when resolving explicit references.

## .NET host lookup across compilations

A host can reuse a registered path to resolve a dependency. Loading a library
for one compilation does not make its types available to every later compilation.
Only trusted platform assemblies seed implicit runtime type lookup. A compilation
can still explicitly register an assembly and resolve its types.

For example, a test library that declares `TopLevelAttribute` must not supply
the marker for an unrelated assembly's namespace functions. Consumers without
a reference to that test library would lose the functions on import. Explicit
marker references continue to take precedence over host fallback.

## Semantic-reference dispatch and compilation identity

C# and Raven expose the same internal ISemanticMetadataReference boundary.
CompositeSemanticDataLoader sends semantic references to their provider and other
inputs to the supplied CLI loader. NativeSemanticDataLoader accepts semantic
references exclusively and rejects other input before opening a file or creating
a reflection context. Both pass through the exact owning compilation and provider
failures; neither memoizes symbols or falls back after a semantic-provider failure.
Validation remains in target configuration rather than being repeated by loading.

CompilationReference wraps a compilation using its existing object equality/hash
contract. Distinct wrappers around the same compilation compare equal; distinct
compilation identities remain distinct. Its constructor stays internal, and loader
primary-constructor captures stay private. Shared routing tests use inert compilation
identity tokens only: they do not establish a completed Raven Compilation factory,
semantic setup pipeline or native metadata execution.

## Assembly and module ownership

ReflectionTypeLoader consumes ReflectionTypeServices rather than concrete
Compilation. The matching C# and Raven contract supplies intrinsic symbols,
reference discovery, shape factories, host type resolution and target-selected
import policies. Compilation implements the adapter without changing defaults or
forcing source declaration completion. Structural function construction remains
there because its symbols depend on source declaration services. Reflection and
nullability caches, locks and method registrations remain in the loader; semantic
consumers receive no new cache API. The Raven loader implements the same contract,
including method registration, nested generics, nullable transforms, tuple names
and metadata-reader fallback. Optional interface-metadata callbacks use a Raven
function type with the existing .NET delegate boundary. Nullability read failures
are annotated explicitly with nullable out values and NotNullWhen(true) in both
sources; unsupported reflection still falls back to the usable CLI signature.
Raven callers use explicit typed captures after success: NotNullWhen is metadata,
not an implicit flow-narrowing rule in Raven.
An implemented interface remains a nominal root even when the enclosing metadata
nullable context is nullable. Normalize that root after applying flags, preserving
nullable type arguments; do not silently discard the implemented interface.

`ReflectionModuleTypeProvider` combines named-type/namespace services with the
referenced-assembly view used for indirect lookup. `PEModuleSymbol` no longer reaches
through the concrete reflection loader into Compilation. The C# and Raven modules
retain their own type/metadata-name/namespace caches and creation gates; the loader
supplies target selection and the compilation-wide reference fallback.

Replacing an assembly's modules through AddModules invalidates its composed global
namespace. Runtime-type lookup tries subsequent modules after a miss instead of
returning the first null. Null module entries remain supported and are explicitly
annotated in both sources. This does not introduce concurrent module replacement
support or move caches outside their current owners.

Friend-assembly access is ported with the assembly owner: weak per-symbol-pair
caching, metadata-only grant reads and full-public-key matching remain unchanged.
Missing or unsupported grants do not authorize internal access. These CLI-host
contracts do not establish native neoCLR metadata support.

## Named types, arrays and unions

The C# and Raven named-type importers share ReflectionNamedTypeProvider ownership
of runtime classification, generic-parameter/interface resolution, and array policy.
The port includes the array, extension-receiver and closed-hierarchy partials plus
array, union, union-case and union-companion symbols. Keep signature/member loading
lazy and retain symbol identity across repeated named lookup. Union cases retain
separate semantic union and physical metadata owners, including legacy case names.

ExtensionMemberFacts shares static-extension classification with the public C#
extension-property facade. Receiver discovery precedes member-level fallback; a
known receiver does not force the latter. Attribute retrieval shares one MemberInfo
helper in both sources, retaining ArgumentException recovery and deferred type
attribute enumeration. Other exceptions propagate. These are ownership/local
cleanup changes, not new target policy or native neoCLR runtime validation.

## PE symbol host contracts

The reflection symbol base uses ReflectionAssemblySymbol for assembly location
and reflection identity, and ReflectionModuleSymbol for CLR type lookup. The
concrete importers implement these internal contracts; they do not expose their
cache organization to semantic consumers. PESymbol and its documentation adapter
are ported to Raven without requiring placeholder assembly/module implementations.

Documentation IDs belong to the concrete symbol that knows the reflection shape.
Namespace, type, method, property, field and event IDs retain their existing form.
Union cases retain their logical ID and lazy physical-carrier fallback. Explicit
assembly paths still take precedence over reflection locations, and a symbol's
first documentation lookup remains cached even if the sidecar later changes.

## Lookup identity

Reflection metadata caches use the full assembly identity rather than its simple
name. Loader keys retain the runtime type's closed generic arguments, including
arguments inherited from enclosing types. Open types and generic parameters do
not receive context-independent metadata keys. Successful closed nested resolutions
are cached; error results are not newly retained by that path. Existing cache
ownership and assembly-selection policy remain unchanged.

ReflectionMetadataCacheKey, MethodIdentity and nested type/argument helpers are
maintained in C# and Raven. Method keys normalize constructed generic methods to
their definitions. Nested lookup prefers the exact declared arity before its
existing name-only fallback and reads each candidate name once. These are CLI-host
import rules, including CLI-host imports used by neoCLR; native neoCLR metadata
identity is owned by its native importer and is not validated by these tests.

The C# and Raven SymbolExtensions.LookupIdentity partials share lookup-key rules.
A provider-owned IMethodLookupIdentity declaration key avoids resolving parameter
and return types during shallow method deduplication; generic arguments remain
part of the key. The fallback uses declaration parameters, while full keys use
view parameters and return types. Property shallow keys omit the property type.
Type keys retain array rank, generic arguments, namespace/nesting, structural
function signatures and tuple order. Union/intersection constituents are sorted
ordinally so declaration order does not change a set-shaped key. These internal
keys are neither public symbol equality nor persistent metadata identities.

## Closed-hierarchy metadata

PEClosedHierarchyMetadata is shared in C# and Raven before the full named-type
importer port. It reads framework IsClosedTypeAttribute by discovering direct
subclasses in the declaring module, and reads Raven's legacy
ClosedHierarchyAttribute type-name payload. Preserve explicit assembly-path
precedence, file/PE-reader disposal, and the filtered metadata-read failures;
unexpected provider errors still propagate.

Removing an outer assembly qualification must preserve bracketed generic argument
qualifications and escaped commas in CLR names. Splitting on the first comma
truncated constructed generic permitted subtypes; the reader now scans for an
unescaped comma outside brackets. The symbol importer resolves that intact name
through its declaring assembly and retains the constructed type arguments.

## Imported namespaces

PENamespaceSymbol is maintained in C# and Raven. ReflectionNamespaceTypeProvider
owns the module-declaration flag and primitive-provider selection policy;
ReflectionNamespaceModule exposes indexed type/namespace discovery and module-owned
type interning. ReflectionAssemblySymbol supplies assembly completion and the
ordinary assembly symbol lookup contract supplies fallback type resolution.
These contracts keep concrete loader/module types out of namespace lookup.

Named and full enumeration remain separate and synchronized. A failed enumeration
or assembly completion releases waiters but does not mark that load successful;
a later query retries. Already interned types remain owned by the module, avoiding
duplicate symbols when a failure follows partial progress. Each load computes its
namespace metadata name once for type and child-namespace queries. The optional
stored module reference is explicitly nullable in both sources. These importer
rules apply to both target policies; .NET remains the default namespace model.

## Imported method resolution

PEMethodSymbol uses ReflectionMethodTypeProvider in both compiler sources. The
contract extends parameter/attribute resolution with method registration, generic
parameter resolution and reflected interface-method lookup. ReflectionTypeLoader
owns its existing method and generic-parameter caches, keyed by reflection identity
and owning MethodSymbol rather than a concrete PE implementation.

The method registers before querying its signature. Parameter metadata counts,
usage flags and declaration identities remain available without resolving types.
Return types, parameter symbols, generic arguments, attributes and explicit
interface results retain their lazy caches and unreadable-signature fallbacks.
Async classification reads the reflected return type once per query and preserves
the existing Task/Task<T> rule; it does not resolve Raven type symbols.

## Imported method classification

Both compiler implementations use `PEMethodKind` for named lookup and full
member enumeration. In CLI metadata, `get_`, `set_`, `add_`, `remove_` and
`op_` have special meaning only when the method carries `SpecialName`.
For example, an ordinary `get_Value(int)` can coexist with the getter for
`Value`. Raven binds the former as a method and the latter through the property.
Completion uses the method kind to show ordinary methods and hide accessors
and operators. XML documentation IDs for ordinary methods named `op_Implicit`
or `op_Explicit` omit the return type suffix used for conversions.

Property and event import owns the associated methods. Init-only setters
also require the return modifier `System.Runtime.CompilerServices.IsExternalInit`.
An unrelated modifier with the same short name does not establish init semantics.
Qualified explicit interface implementations retain their own method kind.

## Imported parameters

PEParameterSymbol is maintained in C# and Raven behind ReflectionParameterTypeProvider.
The contract extends attribute resolution with contextual parameter types, special
types and structural function construction. The symbol retains reflection identity,
ref/scoped/params flags, lazy binding patterns, attribute caches and explicit/type
default distinctions, including missing Param-row handling and the Option.None
sentinel. Shared RefKindFacts supplies the by-reference classification used by the
public C# extension property and both parameter implementations.

Only reserved RuntimeServices callbacks project standard CLI Func/Action transport
into structural functions when the target capability enables it. Ordinary delegates
and the default .NET target remain nominal. The provider creates the structural
symbol with the same parameter ref-kinds and Action's no-result return type; it
does not apply ordinary function-result rewriting to that transport signature.

## Imported properties

PEPropertySymbol is maintained in C# and Raven behind ReflectionPropertyTypeProvider,
which extends attribute type resolution with property-type and property-symbol
lookup. ReflectionTypeLoader remains the CLR adapter. Preserve nullable accessor
references, required/indexer flags, getter-first index parameters (or setter
parameters without the final value), original definition identity, attribute caches,
extension-marker lookup and constructed-interface signature matching.

## Imported events

PEEventSymbol is maintained in C# and Raven behind ReflectionEventTypeProvider.
The contract supplies contextual event-type resolution, the error-type fallback
and resolution of an interface EventInfo to its EventSymbol. ReflectionTypeLoader
remains the CLR host adapter. Event symbols retain nullable accessor references,
lazy type/accessibility/name caches, explicit-interface name and signature matching,
and cached explicit implementations (including an empty result). Generated visitors
continue to dispatch through VisitEvent. These internal importer boundaries do not
change shared event semantics or the default .NET target.

## Imported fields

Both compiler implementations keep PEFieldSymbol as an identity-bearing class.
ReflectionFieldTypeProvider owns contextual field-type resolution, the error-type
fallback and runtime-field lookup; ReflectionTypeLoader remains the concrete CLR
host adapter. Field symbols cache their first resolved type (including the error
fallback) and successful runtime-field lookup. An unavailable runtime field is
not cached: subsequent requests can resolve it, while each miss returns the
original metadata field. Constants, required/read-only flags, accessibility,
documentation IDs and generated field-visitor dispatch retain their behavior.
This is a CLR importer boundary, not a new target-specific language policy.

## Imported generic parameters

The C# and Raven PETypeParameterSymbol implementations retain reflection identity,
owner/ordinal, variance and constraint behavior. Their contextual resolver contract
extends attribute type resolution with the declaring MethodBase, preserving method
generic substitution without depending on the concrete ReflectionTypeLoader.
An imported method exposes its reflection identity through ReflectionMethodSymbol.
These are CLR importer boundaries; native providers continue to own their metadata
representation while returning the shared TypeParameterSymbol API. The port does
not change nullability-attribute decoding or add new constraint rules.

## Assembly-state caching and recovery

PEMetadataAssemblyState is maintained in C# and Raven. It retains weak assembly
keys, lazy publication and concurrent extension indexes, delegating immutable
ordinary type lookup to PETypeIndex. Each PEAssemblySymbol retains the shared
lazy state for its reflection assembly. Repeated lookups on that symbol skip
the weak table. The first request for the index still triggers the type scan,
even when multiple symbols refer to the same assembly.

Missing or unsupported assembly locations
fall back to reflection; partial type-load failures keep available types. Files
and PE readers are disposed after metadata scans. Extension overloads contribute
one container identity per result, with ordinal namespace/method matching.

Extension conversion lookup reconstructs nested metadata names through their
full declaring-type chain. This makes file-backed scans agree with reflection
fallback; nested containers are not silently dropped. Ordinary extension-method
namespace lookup continues to exclude nested types. This is CLR metadata-host
behavior, separate from native neoCLR metadata acquisition and target policies.

## Type and namespace index ownership

The assembly host loads available reflection types and retains its existing
cache lifetime. PETypeIndex builds the immutable type/namespace maps in matching
C# and Raven sources. Namespace lookup accepts both stripped generic names and
metadata names; simple-name lookup keys include the declaration's own arity.
Nested types participate in simple-name lookup but not top-level namespace member
lists. Parent namespaces are indexed even when they contain no direct types.
Direct-child enumeration deduplicates names and does not promise sorting; matching
is case-sensitive. Duplicate names from distinct declarations preserve identity
and input order. The index introduces no symbol interning or target-policy changes.

## Extension-property accessor grouping

PE named types use ExtensionPropertyReflection to pair static special-name getter
and setter methods. Matching requires the same explicit-interface prefix, property
name, generic arity, receiver/index signatures and value type. Generic method
parameter names do not affect pairing; their ordinal and owner do. Different array
ranks, by-reference signatures, receivers, index types and value types remain
separate groups. Getter-only and setter-only groups remain valid. The displayed
property name omits the interface prefix without merging distinct prefixes.
The C# and Raven implementations share reflection fixtures and retain record value
equality for the grouped result. This describes the CLR representation only.

When emitting CLR metadata for a generic extension, both compilers derive
the property signature from its getter or, for a write-only property, its
setter. The accessor declares method type parameters for the extension.
The property descriptor belongs to the generic grouping type. During
descriptor creation the emitter maps the accessor parameters to that
type's parameters, including in index keys and nested generic results.
It restores the previous mapping before emitting accessor methods.
A method-owned parameter in a property signature can make the assembly
unwritable or unreadable. This rule concerns the CLR encoding only.

## Parameter-conversion shortcuts

PEParameterConversions owns the primitive and rank-one array name mapping and
known conversion table in both compiler sources. PEMethodSymbol owns reflection
parameter lookup. A false result means the shortcut cannot decide: callers must
continue through full symbol conversion. The table's absence of an entry is not
proof that the language rejects a conversion. In particular, array covariance and
interface conversions need type relationships, and character conversions need the
compilation's character policy. Existing positive shortcut scores are preserved.

## Imported overload-resolution priority

The PEOverloadPriority helper owns CLR attribute decoding in both maintained
compiler sources. PEMethodSymbol supplies its reflection method and exposes the
result through IMethodOverloadPriority. Virtual overrides use their base definition;
new-slot methods use their own declaration. MetadataLoadContext cannot resolve an
override base definition, so that case retains the existing unavailable-priority
fallback (false, zero), rather than treating a derived attribute as authoritative.
This limitation is covered separately from ordinary runtime reflection.

## Imported property and event accessibility

A property's declared accessibility combines its getter and setter; an event's
combines its add and remove methods. Missing accessors add no visibility. A public
setter therefore keeps a property public even when its getter is private. The
getter/setter and add/remove symbols retain their own restrictions, and use of a
specific accessor still requires access to that accessor. Protected and internal
accessibilities combine as protected internal. C# and Raven share tests for the
CLR reflection mapper; compiler import tests also verify consumer assignment.

Current composition: `CompilationTarget` selects .NET/CLI or explicit native
semantic import. `DotNetCompilationServices` owns the .NET session, reflection
projector and host handles. Native-only import does not open a .NET session.
See [bootstrap target boundaries](architecture/bootstrap-target-boundaries.md).
Historical checkpoints below retain their original implementation names.

## Nullable generic base classes

For .NET metadata, a derived class carries the nullable transform for its
generic base signature. For example, emitting `Rewriter : Visitor<string?>`
places the transform on `Rewriter`. The reflection loader applies the declared
flags or enclosing nullable context to the resolved base type before exposing
`BaseType`. The base itself remains nominal. The annotated arguments participate
in substitution, so a consumer can override a method returning `T` with a
`string?` return type. The loader keeps annotations specific to each declaration
even when two classes share the same CLR base type.

This also applies to CLI references used by neoCLR. Native neoCLR currently
maps the base type without a separate nullable transform. Revisit this when
native metadata can supply annotations for inheritance edges.

## Nullable interface declarations

The .NET metadata session captures each selected module's metadata image when it
loads the assembly. InterfaceImpl rows are decoded from that snapshot, including
NullableAttribute transforms and the enclosing NullableContext fallback. The
session caches reflection declaration facts only; compiler symbols stay owned by
each Compilation. Reopening a mutable reference path is not part of projection.

Interface type signatures resolve through the same MetadataLoadContext, respecting
assembly scope, nested names, generic substitution and forwarding. No interface
is paired by an unqualified name or reflection enumeration position. Only metadata
bytes are retained in the additional image store, rather than complete PE files.

PE Interfaces now exposes the declared rows; AllInterfaces adds interface and
base-class inheritance. Nullable arguments survive both paths, including nested
generic/array annotations and constructed type parameters. StringComparer therefore
exposes IEqualityComparer<string?>, allowing HashCode.Add with nullable strings.
This does not weaken nullable conversions or variance checking in binding.

The host-reference CLI path under neoCLR uses the same importer. The native adapter
currently maps interface TypeInfo edges without an edge-specific nullable transform;
its metadata contract needs a separate extension to represent those annotations.
Native guest behavior is not validated by the host-reference tests.

## Nullable generic declaration contexts

CLI import reads explicit NullableAttribute flags first, then the nearest
NullableContextAttribute on the declaring member or enclosing type. This keeps
an unannotated generic `T` distinct from `T?`, including contexts used by LINQ's
`FirstOrDefault`. Reflection's NullabilityInfo alone cannot distinguish these
uses: it can report both as potentially nullable for an unconstrained parameter.
Constructed reference results retain their annotation; annotation-only generic
value results use the existing underlying-value invocation projection. Interface
and abstract-member signature matching also ignores annotation-only decorations,
including generic substitutions to structs, while preserving genuine Nullable<T>
parameter distinctions. Synthesized method lookup and .NET interface-emission
matching apply the same annotation-only rule, including record equality through
IEquatable<T>.

The same CLI importer serves explicit host-reference semantic queries under the
neoCLR target. Native metadata uses its own explicit nullable-transform reader,
which already preserves flag 2 on generic uses; it has no CLI context attribute
to import. This change does not qualify native execution. The loader has not yet
been translated to Raven and this rule must accompany its eventual direct port.
No syntax, highlighting or language-server-specific protocol change is needed;
semantic type queries expose the corrected imported type.

## Explicit interface members in CLI metadata

Reflection-backed import matches explicit implementation names against the
constructed interface, retaining actual generic arguments instead of replacing
them with definition parameters. It examines static as well as instance interface
members. Imported method, property and event symbols retain their explicit
interface relationships so ordinary concrete-type lookup can exclude them.
For example, `int.MaxValue` binds the public constant field rather than the private
implementation of `IMinMaxValue<int>.MaxValue`. This is a metadata-import correction,
not a special case for numeric names in binding. Native semantic import and target
selection are unchanged.

## .NET consumer-facing collection scopes

The .NET emitter normalizes runtime implementation identities back to the
selected semantic declarations for collection types and `Monitor`. This preserves
reference-assembly consumption: `List<T>` may belong to `System.Collections`,
while `IEnumerable<T>` and `IEnumerator<T>` belong to `System.Runtime`. A blanket
`System.Collections` namespace mapping to either core library would be wrong.
When no selected declaration is available, the existing fallback is retained.
Explicit target-core retargeting uses its existing separate path.

## .NET compilation preset

`CompilationOptions.DotNet` returns fresh immutable defaults for a .NET target
whose semantic inputs are explicitly supplied references. Framework/package
resolution remains with the caller or project tooling:

```csharp
var options = CompilationOptions.DotNet
    .WithOutputKind(OutputKind.DynamicallyLinkedLibrary);
var compilation = Compilation.Create("Example", syntaxTrees, references, options);
```

The preset uses `new MetadataImportOptions()`: discover the core defining
`System.Object` from the supplied references, without adding host fallback paths.
The .NET target uses that discovered core identity for emission as well. No
framework version, installed SDK reference pack, or package is selected by this
preset. Existing `With...` copies retain this policy. Host execution services are
still separate and .NET-specific; this does not remove all host reflection from
the emitter.

`new MetadataImportOptions("Core.Name")` retains the older named-core import
mode, with independent emission selection. `new CompilationOptions()` retains
host-assisted import. A null `MetadataImportOptions` still means host-assisted;
a non-null options object with a null `CoreAssemblyName` means explicit-only
core discovery. This is a transitional representation using the current import
options, pending the agreed TargetPlatform/Contract API.

For discovered-core mode, an explicit `TargetCoreAssemblyName`, when supplied,
must match the discovered core's simple name. Conflicting explicit `EmitOptions`
core identities report RAVT003 before output is written. Missing-core setup is
reported as RAVT004 by compilation diagnostic collection and emission; see the
failure behavior below. An empty reference list never gains implicit host
references through this preset.

## Host runtime implementation paths

`Targets.DotNetRuntimeAssemblyPathResolver` owns the existing reference-to-runtime
path heuristics used by host assembly registration, called through the .NET target.
It handles NuGet ref/lib layouts, SDK packs/shared layouts, and recognized framework
reference packages. This is host implementation lookup, not semantic reference
resolution: its results are not added to an explicit-only target reference set.

Preserved policies include preferring a matching NuGet lib path, then descending
path order among available package lib candidates; SDK-pack fallback uses the matching
shared-framework version. Recognized framework reference packages first look for
an installed exact version, then prefer stable numeric versions within the requested
major, before falling back to package lib lookup. These are existing host lookup
heuristics, not a new framework compatibility guarantee or cross-compilation policy.

The resolver accepts an internal shared-framework root override so path selection
can be tested against temporary layouts without depending on the machine's installed
frameworks. Production derives that root from the compiler host's runtime as before.
`DotNetHostRuntime` owns host assembly loading and caches separately from this
path policy. Reflection-to-semantic-symbol projection still has dependencies in
Compilation.

## Host assembly service ownership

Each `DotNetCompilationServices` instance owns one `DotNetHostRuntime`. The service holds
per-compilation metadata-to-runtime assembly associations, local path registrations,
and local runtime assembly caches. Trusted-platform discovery and the shared
path and assembly caches have process lifetime.

Both .NET host implementations cache a successfully read simple name by
assembly object in a `ConditionalWeakTable`. This avoids rebuilding the
reflection identity for every candidate on every reference lookup. The
key is weak so this cache cannot keep a collectible assembly alive.
A missing name or an unreadable identity remains retryable. Each scan
still uses the supplied assembly order and checks the load context of
each matching candidate. No name-to-winner mapping or negative result
is stored by the scan. Reading the current assembly list from the runtime
still allocates an array.

Runtime registration checks the runtime cache and known assembly path
before requesting that array. Those branches already determined the
winner, so scanning the host first only discarded the result. A name
with neither a cache entry nor a known path still triggers a fresh scan.
This allows registration to find an assembly loaded after an earlier
miss, including an in-memory assembly outside the default load context.
A failed path lookup retains the existing fallback to loading by identity.
No snapshot of the host assembly list is retained across edits.

For an explicit `Microsoft.AspNetCore.App.Ref` reference, the .NET host
resolves the implementation before consulting caches keyed by simple name.
When the host already supplies ASP.NET Core for its own major version, that
version keeps the host's type identity. Otherwise each mapped
`shared/Microsoft.AspNetCore.App/<version>` directory gets its own
process-lifetime load context. It probes sibling assemblies first, so an
initial lookup of just `Microsoft.AspNetCore.dll` can resolve the interfaces
on `WebApplication`. Unrelated application assemblies still follow normal
host resolution. Simple-name scans skip these isolated contexts.

A .NET macro loaded from an image has no provider directory to probe.
When the default host and the macro's own dependency resolution cannot
supply a framework reference, the macro loader can reuse an assembly
already loaded by these isolated contexts. It requires a version and
compares the full assembly display name, including culture and public
key token. It never picks a different version by simple name or searches
new directories. Provider-local dependencies keep precedence over this
fallback. The Raven plugin contract keeps its own identity checks.

The semantic reference set stays unchanged. This isolation covers .NET
host reflection and emission. It does not provide general package isolation,
unloading, or a native neoCLR loader. Recheck mixed-version lookup in both
orders when changing the reference-pack resolver or runtime caches.

The service performs runtime assembly registration/loading, host type lookup and
host emit-core discovery. The target injects this service directly into its loader;
metadata import no longer calls back through Compilation for path or runtime
assembly registration. Compilation's remaining runtime-type lookup adapters retain
setup and argument checks. The service does not retain Compilation or semantic symbols;
symbols supplied for host lookup are only used during that call. Compatible
metadata sessions may still be shared independently, while each new compilation
gets its own host service and symbol caches.

Host fallback paths remain available only under existing host-assisted import
policy. Explicit-reference target definitions are not replaced by runtime
implementations, even when those implementations are already in shared host caches.
The compiler still exposes existing reflection core handles; replacing the target
remains incomplete. ReflectionTypeLoader is now owned by the per-compilation .NET
target as described below.

## Metadata session and core ownership

`DotNetCompilationServices` holds the selected metadata core, executable host core,
and host emit core alongside its metadata session. Shared setup requests a semantic
loader from the target after checking reference fingerprints; it no longer handles
a .NET session directly. Existing `Compilation` core-assembly properties forward
to the target without triggering setup. Target operations use their owning
compilation for contract validation and emission.

Host handles are seeded before setup can reenter reflection services. Metadata
initialization then selects the metadata core and registers its host mapping before
importing symbols. This preserves setup ordering, initialization diagnostics and
collection-based session lifetime. These remaining reflection-facing adapters
remain .NET compatibility APIs and are not native semantic metadata.

## Reflection-to-symbol projection ownership

Each `DotNetCompilationServices` instance owns one lazy `ReflectionTypeLoader`, including its
reflection type, metadata identity and method/type-parameter projection caches.
The target passes that projector explicitly to `DotNetSemanticDataLoader`, which
uses it for imported PE modules. Compilation's reflection entry points forward to
the same projector; they no longer create or own an independent instance.

Projector allocation does not initialize the compilation or load references.
This permits reflection queries before setup and allows metadata import to reuse
the projector during same-thread setup reentrancy. Lazy initialization publishes
one projector even when multiple callers request it concurrently. This does not
introduce a broader concurrency guarantee for every projection operation.

The projector remains compilation-bound and is never stored in shared metadata
sessions or host caches. Compatible snapshots may share a metadata session but
retain distinct projectors and projected symbols. This is an ownership extraction;
projection algorithms, nullability, generic substitution and the existing public
`Compilation.GetType(Type)` surface remain unchanged. The .NET-specific projector
is not added to the neutral semantic-data-loader interface.

## Target initialization failures

Known option contradictions are checked first and reported as RAVT003, before
reference loading. See [configuration validation](runtime-contracts.md#configuration-validation-before-loading).
A consistent configuration can still fail to establish its core as described below.

Compilation-wide, tree-scoped, and document-scoped diagnostic collection report
RAVT004 when the .NET loader cannot establish its metadata core. This includes
explicit-only discovery with no supplied core defining System.Object, and known
I/O, access, invalid-image or type-load failures while opening the metadata core
session. The diagnostic retains the configured core identity and underlying
failure detail when available. It does not substitute host definitions.

Emission returns an unsuccessful EmitResult before declaration binding or writing
to either PE or PDB output, even if the caller supplied precomputed diagnostics.
RAVT004 remains a fatal error regardless of diagnostic suppression/severity
settings: there is no initialized target against which compilation can continue.
Diagnostic collection stops at this failure; it does not claim a complete set of
semantic diagnostics. Syntax-only diagnostics require no target initialization.

Failed setup is not marked complete or reused by another snapshot. A new
compilation with corrected references can initialize normally; repeated or
concurrent diagnostic requests on the invalid compilation remain failures.
Failures are not cached as successful sessions. Cancellation and unrelated
compiler exceptions are not translated into RAVT004.

This boundary covers core-session establishment, not every possible later import
failure. Direct semantic queries still require a valid target and can throw on
initialization failure. No partial semantic environment or error-symbol core is
introduced. Further loader failures and earlier option validation remain follow-up
work.

## Implementation boundary

The .NET implementation materializes resolver inputs in an immutable
`Metadata.DotNetMetadataReferenceSet`. It owns path normalization, identity
deduplication, and ordered candidate selection. Entries contain identity strings
and paths, not mutable reflection identities or a snapshot of assembly bytes.
`DotNetMetadataContextFactory` owns the stream-backed resolver, context
construction, and portable assembly identity reads.
`DotNetMetadataSession` owns the resulting context and path/identity loading,
including the existing path-to-identity fallback. `DotNetSemanticDataLoader`
selects the reference paths and metadata core and creates fresh sessions;
`DotNetCompilationTarget` supplies explicit reference and import-option inputs to
session setup and owns the resulting session and any reuse candidate. `Compilation`
gates incremental session reuse using import options and portable-reference
fingerprints. The target adopts only the previous session, never the previous
compilation, target, projector or host service. Reference import passes
through `ISemanticDataLoader`; `DotNetSemanticDataLoader` owns loaded-assembly and
assembly-symbol caches, dependency traversal, and construction of PE assembly/module
symbols for each compilation. Its dependencies are the metadata session,
reflection projector and host service. The projector still binds it indirectly to
the owning compilation; this does not make the loader reusable across snapshots.
Compilation-to-compilation references remain in
the shared compilation layer. The .NET loader explicitly registers selected paths
through the .NET host service before creating a new session. Metadata
construction no longer accepts a host-registration callback. The resolver keeps
the first sorted simple-name candidate; host registration still visits all
selected entries in order and retains the last path for that name. These remain
separate compatibility policies.

These are incremental extractions described in the
[target boundary plan](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/architecture/target-boundaries-and-bootstrap-plan.md).
The factory is .NET-specific and returns `MetadataLoadContext`; it is not yet a
platform-neutral provider. Public APIs, reference precedence, fallback policy,
configuration errors, and context lifetime are unchanged. Compatible snapshots
share a session without retaining the previous compilation. A session keeps no
compilation, symbol cache, or registration callback. Individual compilations do
not dispose its context because other snapshots can still use it; the existing
collection-based lifetime is retained. Deterministic shared-session disposal is
not introduced by this extraction.

The loader interface returns semantic symbols rather than reflection assemblies.
It currently uses the existing `MetadataReference`/`AssemblySymbol` reference
surface; these shapes can be redesigned for neoCLR as needed. Selection is still
fixed to .NET through the internal `DotNetCompilationTarget`, which composes the
loader with its runtime contract and existing code generator. Core-library
discovery is loader-owned, but compilation still holds reflection core handles for its existing runtime/emission services.
Reflection type projection and host runtime registration also retain .NET
dependencies. This is an import boundary,
not a claim that another target can already replace all semantic data loading.
The goal is to select loader, platform/runtime contract, and codegen together for
.NET and later neoCLR; independently mixed targets and cross-compilation are out
of current scope.

### Imported assembly discovery

Shared assembly discovery in `CompilationSymbolLookup` uses the internal
`ImportedAssemblySymbol` contract for simple-name/arity lookup and extension
conversion container discovery. The .NET implementation remains `PEAssemblySymbol`;
its reflection metadata index is private to that implementation. The contract
returns Raven symbols and exposes no reflection objects or cache-control APIs.

Simple-name lookup still prefers matching source declarations, then the first
matching imported assembly/type. Nested types participate by their own name and
arity. Extension conversion discovery returns candidate containers; binding
continues to decide applicability. Public `AssemblySymbol` and semantic-model
APIs are unchanged in this slice, but they can be redesigned under
[ADR-0003](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/architecture/decisions/0003-target-owned-metadata-and-emission.md).
Symbol creation and emitter reflection access remain boundaries to extract.

Namespace extension discovery uses `INamespaceExtensionLookup`, a capability
implemented by PE namespaces and composed by merged namespaces. It does not
classify a namespace as purely imported: merged namespaces can include source
declarations and multiple providers. Shared lookup and merged discovery no longer
dispatch on concrete PE namespace types. General namespace/type traversal remains
available for namespaces without the capability; source extension traversal and
receiver applicability are still separate compiler responsibilities.

These contracts are intermediate steps toward target-owned metadata and symbols,
not a fixed plugin ABI. The runtime/platform contract governs semantic rules,
the type environment, representations, and supported features. One or more symbol
sources supply that environment; one or more compatible code generators implement
it. Sources need not use metadata files or CLI assemblies. Changing contract can
require rebuilding imported symbols and rebinding; unsupported features or
incompatible source/backend combinations require diagnostics. These selection
and validation APIs remain future work.

### Existing resolver compatibility rules

The .NET resolver keeps the first supplied path for each full assembly identity,
then sorts the remaining paths case-insensitively. Resolution prefers an exact
identity match and otherwise uses the first simple-name match in that sorted
set. This fallback is not strict version admission. Invalid, missing, or
non-managed candidates are skipped while constructing the resolver; this does
not guarantee that directly importing those references will succeed.

Session path loading first reads the requested file. If it fails and a fallback
identity was supplied, the session attempts identity resolution. Without that
identity, missing-file and invalid-image failures propagate. The resolver itself
does not discover host assemblies outside its supplied paths; host-assisted
discovery is performed by the .NET loader through the target host service before
constructing the session.

`DotNetMetadataResolutionTests` characterizes these compatibility rules using
isolated CLI fixtures. Future strict target admission needs a separate contract
and diagnostics rather than an incidental change to these fallback rules.

## Configuration

`CompilationOptions.WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))`
selects a metadata core assembly and imports dependencies only from the compilation's
supplied PE references. Include the core and all required transitive dependencies.
For example, when supplying a .NET reference pack, `System.Runtime` contains the core
metadata definitions. Omitting Console then makes Console unavailable even if it exists
in the compiler host. A missing/unusable core cannot initialize MetadataLoadContext and
is a configuration error; this option does not synthesize a substitute core library.

The default is `null`, preserving host-assisted .NET reference discovery. Set the option
to null to return to that mode. Optional-copy methods preserve the policy, and changing it
prevents incremental metadata/semantic state transfer from the prior compilation.

This is a compiler API building block for restricted targets, not a complete target
framework, CLI switch, or sandbox for executing compiler extensions. It does not change
host execution, framework projections, runtime reflection used by the emitter, or
`EmitOptions.TargetCoreLibraryIdentity`. Metadata assembly lookup retains Raven's
existing identity/simple-name matching within the explicit input set; exact identity
admission and full dependency validation belong to a target profile.

.NET's MetadataLoadContext uses a supplied resolver rather than imposing host lookup:
[Microsoft documentation](https://learn.microsoft.com/en-us/dotnet/standard/assembly/inspect-contents-using-metadataloadcontext).
Raven's default seeds that resolver with host assemblies for compatibility. Explicit-only
mode omits this seeding and names the metadata core separately from the host core. This
uses the existing .NET mechanism; it costs callers an explicit complete reference set.
Host-side emitter services remain unchanged so this slice does not promise independent
core-library emission or execution on another runtime.

Compiler API consumers must rebuild: the optional constructor argument preserves
existing source calls, but changes the constructor's binary signature in this preview.

## Target-only types during emission

When `EmitOptions.TargetCoreLibraryIdentity` is specified, persisted emission can use
named metadata types and closed constructions of metadata types directly. Target-only
reference assemblies need not be loaded as executable assemblies into the compiler
host. Generic member references retain the definition's generic parameters even when
the declaring type is constructed; metadata proxies retain `ref`/`out`/`in` addressing.
Retargeted constructors use the same temporary-token approach as methods: the final
PE references the target constructor and retains its definition signature. Temporary
constructor types are removed before writing the artifact. This also avoids asking
Reflection.Emit to encode modified generic types from MetadataLoadContext directly.
Default emission and the separate metadata-import policy remain unchanged.

This does not claim complete cross-target emission: mixed source/metadata generic
constructions, generic methods, and the entire framework surface need further coverage.
A successful emit is not runtime validation. Consumers should check dependency closure
and execute against their actual target. No language syntax or editor API changed.

## Project-backed editor imports

`RavenMetadataCoreAssemblyName` opts an MSBuild Raven project into the same explicit-only
metadata policy. Supply the named core and its dependencies as project references:

```xml
<PropertyGroup>
  <RavenMetadataCoreAssemblyName>Target.Core</RavenMetadataCoreAssemblyName>
  <ImplicitImports>disable</ImplicitImports>
  <RavenFrameworkProjections>None</RavenFrameworkProjections>
</PropertyGroup>
<ItemGroup>
  <Reference Include="Target.Core"><HintPath>refs/Target.Core.dll</HintPath></Reference>
</ItemGroup>
```

The project evaluator disables automatic host framework references when this property
is set, even if RavenUseHostFrameworkReferences is true. Explicit reference/package
items still belong to the project's supplied input set; callers must supply the correct
artifacts. The language server also stops automatically adding host Raven.Core,
Raven.Macros and their support references. Missing target references remain missing;
there is no silent fallback to the host library. Leaving the property unset preserves
existing project behavior.

This carries the existing compiler policy across project loading and the language
server. It is not an SDK target, a retargeted emit setting, or a new build pipeline.
In particular, naming a neoCLR core does not make ordinary `dotnet build` execute on
neoCLR. A target-specific emitter/importer is still required. The configured project
provides target-aware completion using the same semantic APIs as other Raven projects.

Explicit metadata-core projects also omit the automatically generated .NET
TargetFrameworkAttribute source. Their host/tooling TFM does not establish a guest
framework identity or guarantee that System.Runtime.Versioning exists. Target authors
may supply their own assembly attributes when supported by their reference surface.

## Project-owned emission core

`CompilationOptions.WithTargetCoreAssemblyName("Target.Core")` selects the emission
core from the assembly already resolved by explicit metadata import. Configure both
from an evaluated project (or an imported target-pack `.props` file):

```xml
<PropertyGroup>
  <RavenMetadataCoreAssemblyName>Target.Core</RavenMetadataCoreAssemblyName>
  <RavenTargetCoreAssemblyName>Target.Core</RavenTargetCoreAssemblyName>
</PropertyGroup>
```

With this opt-in, ordinary `Compilation.Emit` and `rvnc project.rvnproj` use that
core identity without an external runner constructing EmitOptions. RAVT003 rejects
inconsistent import/emission selection and conflicting explicit EmitOptions before
writing the assembly. Missing or unusable core references report RAVT004 when core-session
establishment fails during diagnostic collection or emission. Named-core import-only callers retain the old
behavior when the emission setting is absent. Discovered-core mode, including
`CompilationOptions.DotNet`, selects emission automatically. Legacy default .NET
emission and explicit
`--target-core-library` use without a project selection remain available.

Optional copies preserve the selection; incremental semantic reuse accounts for changes.
The existing public CompilationOptions constructor signature is retained. Editor and
compiler configuration diagnostics come from the same compilation rather than an LSP
special case. A new compiler is required to interpret the new project property.

Explicit metadata projects also take precedence over a project-system service's host
framework override. Automatic compiler-support references are omitted; project/package
references remain explicit inputs. The command-line driver does not add host frameworks,
Raven.Core, Raven.Macros or Raven.CodeAnalysis back after project evaluation. It keeps
the project's embedded core-shim and runtime-async defaults instead of deriving them
from the compiler host. Explicit command-line reference and runtime-async selections
remain explicit inputs; this is not a sandbox for compiler plugins.

This closes a CLI/editor inconsistency while retaining .NET's separation between
reference metadata and executable code. It does not implement a complete target-pack
schema, binary loading in another runtime, or removal of every downstream adapter.
The neoCLR experiment independently verifies emitted dependency closure and execution;
Raven retains normal metadata/CIL emission rather than a neoCLR-specific backend.

## Direct neoCLR metadata importing: next integration work (2026-10-02)

Author direction now prioritizes native semantic importing over expanding CLI reference
translation. This follows neoCLR's existing metadata-library architecture: optional
builders over definitions, definitions encoded as metadata and packaged in PE, with
readers reversing those boundaries. The independent library remains the common model
for authoring, reading and eventual Introspection. Raven owns semantic symbols and
binding; it must not parse native JSON/CBOR records or introduce a parallel metadata model.

The detailed sequence is recorded in neoCLR's docs/design/extended-cli-metadata.md,
“Direct native semantic import: implementation alignment (2026-10-02)”. This is an
application of the existing direction and ADR-0003, not a replacement architecture.

The audit found an existing ISemanticDataLoader/ImportedAssemblySymbol boundary, but
Compilation still owns DotNetCompilationTarget; target setup opens a .NET metadata
session, and PE symbols require ReflectionTypeLoader/reflection objects. A native
loader therefore also needs target composition and core-selection work. Do not route
a native reference through CreateReferenceAssembly or MetadataLoadContext to claim
completion. Preserve current .NET loader behavior while making native selection explicit.

First complete native declaration materialization in the metadata library's existing
definition model, including exact identity/scopes and namespace functions. Then add a
bounded native-reference semantic test through Compilation/SemanticModel: lookup,
GetSymbolInfo/GetTypeInfo, accessibility, overloads and unsupported/missing references.
An explicit CLI core can temporarily supply primitive symbols for that first test,
provided the native dependency itself is never projected or reflection-loaded. Record
that limitation; native System/core import is a later acceptance step.

Retain original native definition identity into codegen and prove a Raven consumer calls
the library and executes on neoCLR (42). Expand nominal members, generic substitution,
interfaces and structural Function signatures through the same definitions, then resolve
core/iteration/propagation contracts from native System. Symbols belong to each compilation;
reuse only compatible immutable reader data. Never unify distinct source and imported
assemblies by name to bypass the currently observed bootstrap identity failure.

No native importer, new Runtime Contract setting or semantic behavior is implemented by
this audit. Existing source collection and translated-library execution evidence remains
valid; broad source bootstrap work follows the native import foundation.

Dependency resolution is not reflection emulation. The metadata library already exposes
IAssemblyResolver (exact identity to AssemblyDefinition) and rechecks references against
the returned identity. Native materialization should use that same contract. A compiler
import session supplies explicit sources, caches immutable definitions and creates its
own symbols; discovery/probing remains caller policy. Publish declaration identities
before resolving dependent signatures to support legal assembly cycles without duplicate
symbols or authoritative queries observing incomplete members. Diagnose missing,
conflicting, mismatched and unsupported dependencies distinctly. Exact registered inputs
are sufficient initially; host Assembly.Load, Type and MemberInfo are not prerequisites.
Native diamond/cycle and snapshot-isolation tests remain part of the planned integration.

### Reader foundation available (2026-10-02)

The independent metadata library now exposes AssemblyDefinition.ReadNativeAssembly
for native PE/#Neo containing primitive nongeneric namespace functions. It returns the
existing definitions with exact assembly references, native namespace ownership and
entry identity. MethodDefinition.TryGetSignature reads logical signatures without a
CLI conversion; IAssemblyResolver accepts native snapshots and checks exact scopes.
The native manifest has no MVID, so snapshot/definition ownership must participate in
compiler identity rather than relying on Guid.Empty. Bodies are opaque; loaded editing
and broader nominal/generic signatures are not admitted by this first profile.

96 C# metadata groups validate this foundation, including ordinary CLI compatibility.
Raven's semantic loader is not yet connected. Next support a native function dependency
in the compiler and preserve its identity into native emission, while retaining existing
.NET load/emit behavior. No new Runtime Contract configuration is introduced here.

The author has deferred evaluating Cecil as a replacement for .NET reflection until
the neoCLR target is implemented. Current work remains support for both targets'
assembly loading and emission, not recreating reflection or replacing the .NET backend.

### First native-reference semantic provider (2026-10-02)

NeoClrMetadataReference.ReadAssembly(ReadOnlySpan<byte>) in the independent adapter
project now accepts the metadata library's bounded native-function PE profile. Definition
exposes its owned immutable AssemblyDefinition; input is neither converted to CLI nor
loaded through reflection. The compiler's internal semantic-reference provider boundary
composes with the existing .NET loader. Only the neoCLR target admits this reference.
An explicitly registered CLI primitive core remains required by the current target
setup, so this is not a standalone native-core importer.

Native assembly/module/namespace/method/parameter symbols belong to each compilation.
Lookup and GetSymbolInfo/GetTypeInfo consume them directly, including overload and
accessibility checks, without inventing a declaring type for namespace functions.
Imported parameters have implicit ordinal display names because this reader profile
does not retain declared parameter names; only positional calls are supported.
Native no-result signatures map to the selected language Unit type.

References use snapshot identity for input equality; exact artifact identity governs
dependency matching and native assembly-symbol equality. The import configuration
requires one explicitly supplied native reference per required full identity. Missing
or mismatched dependencies, duplicate identities and wrong target selection report
RAVT003 before loading. No package/filesystem probing or version roll-forward is added.
Dependency symbols are resolved through the compilation after declaration publication;
the first consumer tests direct dependencies, not full cyclic-graph qualification.

Compilation.Emit's default CLI emitter rejects these references before output. The
native emitter currently reports its missing native callable adapter (NEOMETA001),
also without output. Next connect original native definition identity to metadata call
imports and execute a cross-assembly consumer. Generic/nominal/structural import and
native System/core loading remain subsequent work.

The --native-symbols C# probe validates both reference orders, native namespace overloads,
semantic type and repeated lookup identity, compilation isolation, accessibility, invalid
arguments, missing/version-mismatched dependencies, distinct assembly versions, duplicate
inputs and output-free emission rejection. All 67 focused .NET target and symbol-equality tests pass as separate
regression evidence. Existing public MetadataReference file/image factories still mean
CLI references; this native entry point is explicit and its experimental API may evolve.

### Direct native function emission (2026-10-02)

NativeMethodSymbol retains its metadata definition, so native call emission imports
that exact declaration through AssemblyBuilder.ImportReference rather than searching
CLI types or projecting the library. Supply a NeoClrMetadataDependency whose Reference
is the registered NeoClrMetadataReference and whose Definition is that reference's
Definition, with the matching explicit core identity. A replacement snapshot or a
translated implementation binding is rejected with NEOMETA002 before output is written.
This is the current host configuration contract, not automatic dependency discovery.

The --native-symbols-runtime C# probe now covers API-authored and Raven-authored native
libraries, direct native symbol loading, consumer emission and actual runtime calls
returning 42. No native dependency is loaded through .NET reflection. The primitive
core still uses the explicit CLI bootstrap. Nominal/generic native declarations, full
native System loading and dependency probing remain pending; ordinary .NET behavior
and its reflection provider are unchanged.

### Direct native static types (2026-10-02)

NeoClrMetadataReference also accepts fieldless nongeneric top-level static classes
with primitive static methods. The metadata reader supplies canonical TypeDefinition
and MethodDefinition ownership. Raven's native provider now exposes named-type lookup,
static/abstract/closed classification, public/internal types and public/internal/private
members. Method calls retain their exact native definition and use the existing native
import/emission path. Ordinary .NET loading remains unchanged.

The C# native-symbol runtime probe compiles NativeTypeLibrary from Raven source, reads
its native metadata directly, binds Boolean and Int32 overloads, emits NativeTypeConsumer
and executes it in neoCLR. Both reference orders and access/signature failures are
checked. Explicit CLI primitive core and exact native emission bindings remain required.
Instance types, nominal signatures, fields/properties, nested types and generics are
still rejected by this reader profile; no unsupported members are silently omitted.

An ordinary .NET metadata regression also exposed a shared identifier-expression
accessibility gap for public static methods on internal types. Its binder fix and test
are isolated from the native provider changes for independent integration.

Validation: all three native consumers return 42; 96 metadata contract groups and
39 .NET accessibility tests pass. The independent binder fix is e3afed13c on the
integration branch, not merged to main by this slice.

### Direct native instance construction (2026-10-02)

The native reader/provider now also admits fieldless nongeneric top-level instance
classes with primitive method signatures and constructors. Type flags, receiver
presence and constructor attributes/kind are preserved in the shared definitions and
compiler symbols. No constructors are invented. Public constructor/instance imports
reuse the existing metadata references, NewObject and Call emission paths. A Raven
consumer constructs Calculator, stores its reference in locals and invokes Add(20, 22)
through an alias; the native runtime returns 42. Private constructors/methods produce
RAV0500. Existing namespace-function and static-overload controls remain in the probe.

The CLI primitive core bootstrap and exact explicit dependency bindings remain required.
Fields/properties, value/interface/nested/generic declarations and nominal signatures
are still outside this direct-reader profile. An additional `alias != calculator` /
`Calculator() == calculator` consumer reached NEOMETA001 (BoundBinaryExpression): the
portable lowerer currently admits primitive comparisons, not these reference comparisons.
That exploratory case is recorded as a separate lowering gap, not executable evidence.
No new shared binder change or runtime-format change is part of this slice.

### Native primitive field symbols and stateful consumers (2026-10-02)

NativeNamedTypeSymbol now owns field symbols from the shared FieldDefinition graph,
including primitive type, access, readonly flag and exact containing type/assembly.
The reader retains native field origin tokens and answers TryGetPrimitiveType directly;
it does not translate the dependency into CLI metadata. Core primitive resolution stays
lazy so symbol publication does not recursively load the bootstrap.

NativeTypeLibrary's Calculator stores its constructor argument in a private Int32 field.
The consumer constructs Calculator(20), stores an alias and invokes Add(22), which reads
the stored value and returns 42 in neoCLR. Public field binding and RAV0500 for private
field access are tested too. Direct public field reads across assemblies bind, but
emission reports NEOMETA001 with empty output: external field operands still need an
adapter. This limit is tested and is not worked around with a CLI projection.

The explicit CLI primitive core and exact native dependency binding are unchanged.
Nominal/vector/structural field signatures, properties and wider type categories remain
outside this direct-reader slice. Shared .NET loading/emission paths are unchanged.

### Direct native field operands (2026-10-02)

The earlier external-field emission gap is closed for public primitive instance fields
on public nongeneric top-level reference classes. The emitter resolves NativeFieldSymbol's
exact definition through the explicit dependency snapshot, then uses an immutable
ImportedFieldReference for Ldfld/Stfld. Existing owned/constructed field paths remain.
Readonly stores are rejected; source accessibility checks continue to reject private
members. Native operands use the validated declaring field ordinal, including preceding
private fields, rather than looking up fields by name at runtime.

The class consumer writes Visible through a local alias, reads it through the original
reference and passes it to Add, returning 42. A separate NativeFieldConsumer constructs
Calculator(42) and directly reads Visible (42). The explicit CLI primitive core and
matching native dependency bindings remain required. Nominal field signatures, generic/
value owners, translated layouts and reference-comparison lowering remain separate gaps.
The library also writes ordinary CLI MemberRefs for its imported-field API; C# tests
execute that encoding on the CLR. Raven's existing .NET backend remains unchanged.

### Native local nominal signatures (2026-10-02)

The opt-in native provider now resolves SignatureType.ReferencedType through the loaded
module's definition-keyed symbol map. Parameter and result symbols are lazy and cached,
so signatures may reference classes declared later without exposing a partially built
module or recursively loading the primitive core. Factory results, namespace/static/
instance method arguments/results and constructor arguments preserve canonical type
identity. The emitter imports these definitions through the independent metadata API;
no translated CLI dependency is introduced. Ordinary .NET providers are unchanged.

NeoClrMetadataProbe validates both reference orders, semantic identity, bad arguments,
native emission and four runtime consumers returning 42. The source native type library
uses a factory, class identity calls and a constructor receiving another class. The
explicit CLI primitive core and exact dependency bindings remain the bootstrap contract.
Only local nongeneric root class signatures are newly admitted; nominal fields, external
signature dependencies, value/interface/generic types and full native System import
remain pending. This changes neither language syntax nor Runtime Contract configuration.

### Native local nominal fields (2026-10-02)

NativeFieldSymbol uses the metadata library's FieldDefinition.TryGetSignature and lazily
resolves local nominal references through the module's canonical type map. This preserves
forward/cyclic field declarations without querying an incompletely published module.
The existing emitter imports the exact field snapshot, now with nominal storage types;
no shared binder, .NET provider or Runtime Contract configuration changes are required.

The C# probe's native library includes a Calculator-valued field. Its consumer replaces
the value, mutates the replacement, checks the original is unchanged and returns 42 in
neoCLR. Wrong field assignments diagnose. Both reference orders and canonical type
identity are tested. All four native consumers pass; CLI primitive core/translated
System bootstrap inputs remain explicit. External/generic/value/interface/array field
signatures and full native System loading remain pending.

### Explicit external native signature resolution (2026-10-02)

Native references now carry assembly-scoped TypeReferences in method/constructor and
field signatures. Validate checks the complete explicitly supplied native reference set
for duplicate identities, missing/wrong versions and missing exported types, reporting
RAVT003. Lazy signature resolution uses IAssemblyResolver over immutable snapshots and
then the referenced compilation-owned module's canonical symbol map. It never loads
runtime reflection types or probes files. Emission uses an analogous resolver over exact
validated metadata bindings; Runtime Contract configuration is unchanged.

The new C# ExternalNativeChecks probe compiles PayloadLibrary, HolderLibrary and a
consumer with references in both orders. Method/constructor/field types must be the same
Payload symbol. Invalid dependencies diagnose even when source does not use the member.
The five-consumer runtime harness supplies both libraries and verifies 42 from the
three-assembly consumer. Ordinary .NET provider/import behavior is unchanged. Full native
System loading and generic/value/interface/array signatures remain outside this profile.

### Direct native array signatures (2026-10-02)

NativeModuleSymbol shares signature mapping for methods and fields, with a concurrent
module-local cache for primitive, nominal and one-dimensional array symbols. Resolution
remains lazy until module publication; external array elements resolve through explicit
native dependencies. Fields and methods with the same signature in a module share array
symbols, and their element is the canonical symbol from the declaring assembly.

The existing emitter imports array method/field contracts through the independent metadata
library's recursive signature mapping. No new syntax, binder policy, .NET provider or
Runtime Contract setting is introduced. The C# probe checks array symbol identity in both
reference orders and executes cross-library array aliasing/element replacement in neoCLR
(42); all five runtime consumers pass. Jagged/multidimensional/generic/value/interface
array profiles and full native System importing remain pending.

### Imported setter accessibility (2026-10-02)

The shared binder requires an accessible ordinary setter for property assignment,
compound assignment, pipeline writes and increments. IsMutable alone cannot grant access to a private
setter on an imported property. Existing constructor auto-property initialization and
field-only storage rules remain separate. This is a general .NET/compiler correction,
reproduced with a C# metadata fixture independently of the native provider; it changes
diagnostics for formerly accepted invalid writes, not metadata encoding or Runtime
Contract configuration.

Validation: the C# fixture reproduced four missing diagnostics before the fix;
76 focused property/accessibility tests pass afterward, including pipeline writes.
This correction is isolated for independent shared-line integration.

### Direct native non-indexed properties (2026-10-02)

NativePropertySymbol consumes PropertyDefinition.TryGetSignature and shares the lazy
module signature map with fields/methods. Properties reuse the exact accessor symbols
in the declaring type's member list, setting AssociatedSymbol and PropertyGet/PropertySet
MethodKind before publication. Property visibility follows the most visible accessor;
each accessor retains its own visibility. No reflection/CLI projection is used.

The emitter uses the target's signature capabilities for source properties and imports
canonical getter/setter method operands. Shared lowering admits static properties on
external reference owners only when that capability is enabled; default .NET capabilities
are unchanged. The separately committed setter-accessibility fix (23161cffb) applies
to both providers and has independent .NET tests. No Runtime Contract change is needed.

C# semantic checks cover both reference orders, accessor identity, nominal/vector types,
static/readonly/private setters and invalid assignments. All five runtime consumers
execute (42), including source native libraries with class/array properties. The CLI
primitive core and translated System remain bootstrap inputs; indexed properties,
generic/value/interface owners and full native System importing remain pending.

### Imported indexer accessibility (2026-10-02)

Indexer candidate selection now checks property and relevant accessor accessibility.
Assignment fallback to a readable indexer still requires an accessible setter or the
existing writable-byref contract. This shared binder correction is independently
reproduced with C#/.NET private indexer setters for simple and compound assignment;
public overloads remain usable. No Runtime Contract or metadata format change is needed.

### Shared emission name normalization (2026-10-02)

SourceTypePlan splits the normalized fully qualified metadata name into namespace
and local name instead of subtracting the raw MetadataName length. Synthesized
owners may expose an already qualified MetadataName, which previously caused a
negative substring length before emission. The existing .NET self-override/indexer
regression now passes. This general correction is isolated from native loading;
75 focused indexer/accessibility tests pass with both corrections applied.

### Direct native indexed properties (2026-10-02)

NativePropertySymbol uses the full logical property-signature overload and exposes
IsIndexer plus a lazily cached parameter list from its canonical accessor symbols.
Setter-only metadata excludes the setter value from that list, though source indexer
resolution still requires a getter. Existing overload binding and accessor-call
emission handle supported primitive/nominal/vector contracts. Source indexer value
admission now uses explicit NeoCLR capabilities; no Runtime Contract change is needed.

The native payload/holder/consumer test verifies Int32/String overloads, canonical
external value types, indexed replacement/read, private setters and wrong index types
in both reference orders. All five native consumers return 42; 102 metadata groups
and 75 focused .NET indexer/accessibility tests pass. General binder/name-normalization
corrections are isolated in 9ee5aad97 and 2df6f3f6d for independent integration.
Native core loading and broader owner categories remain pending.

### Setter-only indexed access (2026-10-02)

The shared binder resolves index arguments through PropertySymbol.Parameters rather
than getter parameters. The property contract now exposes setter-only index parameters
without the trailing value parameter; PEPropertySymbol caches this immutable list.
NativePropertySymbol already provides the same contract. Hiding and overload comparison
use the property signature, and ambiguous setter calls report setter candidates.
Assignments require an accessible setter; reads and compound assignments require an
accessible getter as well. Writable-byref fallback remains unchanged.

An independent C#/.NET fixture reproduces the former rejected assignment and now
executes to 42. Read, compound assignment and increment remain diagnostics. All 79
focused indexer/accessibility tests pass. This general correction is isolated from
native integration for shared-line adoption. Runtime Contract settings, metadata
encoding and the default .NET target are unchanged.

### Direct native interfaces (2026-10-02)

NativeNamedTypeSymbol classifies interface definitions and lazily maps direct and
transitive relationships after module publication. NativeMethodSymbol preserves
abstract/virtual flags so inherited method/property access follows the shared binder
and existing interface-call emission path. The independent metadata library owns
relationship validation and imported nominal conformance; native libraries are never
projected to CLI for these symbols. Runtime Contract settings are unchanged.

The new C# NativeInterfaceChecks compiles factories returning a derived interface and
a separate consumer. Both reference orders preserve symbol identity; two concrete
implementations execute inherited methods/properties in neoCLR (42). All six native
consumers and 103 metadata groups pass. External implementation edges, generic/value
owners and full System loading remain pending; CLI primitive core remains bootstrap.

Author direction: this native path also tests whether semantic and emission contracts
can support a future .NET provider/backend using Cecil or another mechanism instead
of Reflection/Reflection.Emit. It is evidence for that evaluation, not a backend choice
or proof of complete .NET parity. Keep default .NET behavior and provider-specific
identity/capability policy explicit as native coverage grows.

### External interface storage acceptance (2026-10-02)

NativeInterfaceChecks now compiles a second library with fields and constructor
parameters typed as the first library's Value interface and Value[]. Existing lazy
signature mapping resolves them to canonical symbols in both reference orders. The
consumer passes derived-interface values, replaces a field and array element, preserves
reference aliases, then invokes through the stored interface (42). An unrelated class
conversion diagnoses. No compiler implementation changes were needed for this slice.

All six native consumers pass. The independent metadata tests execute equivalent
interface field/array stores on CLR (103 groups pass). This supports the author's
provider-neutral architecture criterion while leaving the explicit CLI core bootstrap,
generic/value imports and a separate .NET backend evaluation open.

Resolved shared diagnostic gap (2026-10-02): the previously deferred incompatible
expression-bodied return was reproduced independently with .NET references. Diagnostic
traversal now binds the complete arrow body through MethodBodyBinder, reusing its return
conversion checks instead of inspecting only the expression. Functions and methods now
report CannotConvertFromTypeToType before emission, including after GetTypeInfo and on
repeated GetDiagnostics calls. The focused .NET regression/return suite passes 106 tests.
This is a general compiler fix, with no Runtime Contract, metadata encoding or target
policy change; native import/bootstrap limitations remain unchanged.

### Native generic metadata boundary (2026-10-02 development)

The independent metadata library reads/imports unconstrained static generic methods
and namespace functions, preserving names, arity and parameter/vector signatures. An
initial explicit rejection boundary kept Raven safe during that library expansion;
the subsequent symbol integration now admits this profile.

Native method parameters are owned by their declaration and compilation. Parameter
vectors are cached per method; ordinary nominal/primitive vectors retain module-wide
identity. Construct uses the shared ConstructedMethodSymbol, inference/substitution and
callable lowering. No .NET reflection objects or CLI projections are created for these
native declarations. Existing generic metadata imports emit the calls; no backend,
Runtime Contract or encoding change was needed.

The seventh native consumer compiles its library from Raven, imports it directly, and
executes inferred/explicit namespace identity, generic forwarding, static generic
methods, overloads with different arities, Int64 vectors and reference/array aliases (42).
C# checks validate canonical parameter ownership, vector identity, compilation isolation,
both reference orders and invalid argument diagnostics. All seven consumers pass.
Generic owners, constraints and instance generic imports remain outside this profile;
the explicit CLI primitive core and translated System bootstrap remain required.

### Native generic root class import (2026-10-02 development)

Direct native references now include unconstrained generic root classes whose member
signatures use positional owner parameters and vectors. NativeNamedTypeSymbol preserves
simple and metadata names, arity and declaring-type parameter ownership. Fields,
properties and methods resolve through the owner's scope; method parameters remain
independent. Construct uses the shared ConstructedNamedTypeSymbol and ordinary member
substitution. No Reflection/Reflection.Emit dependency or new codegen route was added.

The native generic library/consumer case now exercises Box<int> construction, Set and
Current, Box<Item> reference aliases and generic-owner vector arguments/results. C#
checks assert names, owner identity and constructor/property substitution. All seven
native consumers compile and execute (42); 105 metadata groups and the standalone
CLR/native generic-owner consumers pass. No Runtime Contract or encoding change.

Constraints, constructed nominal signatures in imported declarations, generic interface
inheritance and direct field emission on constructed imported owners remain unsupported.
The CLI primitive core and translated System bootstrap are still required.

### Closed native constructed signatures (2026-10-02 development)

Native parameter/result signatures now include local closed generic root classes such
as Box<int>. The metadata model exposes immutable definition references and arguments;
NativeModuleSymbol resolves them through the existing signature cache and shared
constructed-type symbols. The generic consumer now calls native CreateBox and EchoBox
namespace functions instead of allocating its integer box locally. All seven consumers
execute (42); the C# metadata/CLR counterpart passes. No Runtime Contract, codegen
abstraction or metadata encoding change was needed. Open/external generic constructions,
constraints and the full native core/bootstrap remain separate work.

### Scoped native constructions (2026-10-02 development)

Open local signatures such as Box<T> now resolve recursively through the declaring
method or type's cache. Closed signatures retain module caching. Scope checks remain
in the metadata reader; no synthetic parameters or reflection objects are created.
Shared constructed-type/member substitution and inference handle OpenBox/OpenBoxes
namespace functions and Box<TItem>.Same without new emission logic.

The C# consumer checks exact method/owner parameter identity and incompatible generic
return diagnostics; arrays of open constructions preserve aliases at runtime. All seven
native consumers execute (42), and metadata CLR/native generic import consumers pass.
No Runtime Contract or encoding changes. External generic constructions, constraints
and full native core/bootstrap remain pending.

### External native generic constructions (2026-10-02 development)

NativeGenericBridge now exposes closed and method-scoped Box<T> signatures owned by
NativeGenericLibrary, including vectors. The consumer resolves the exact original
definition in both reference orders and retains bridge-method parameter ownership.
Missing dependencies diagnose. The existing importer, recursive substitution and emitter
needed no changes: this slice expands the metadata reader and executable coverage.
All seven consumers execute (42); 106 C# metadata groups pass, including CLR forwarding
through three assemblies and missing/wrong-version resolver rejection.

No Runtime Contract, metadata encoding or core bootstrap change. Constraints and generic
inheritance remain pending. During development, qualified calls
GenericBridge.Forward(...) and GenericBridge.ForwardArray(...) reported RAV0234 for
generic namespace functions, while imported unqualified calls compile and execute.
This is an observed lookup candidate, not yet independently reproduced on .NET or
attributed to a specific binder path. Follow it up separately; no workaround was added
to the importer or emitter.

### Qualified native namespace functions resolved (2026-10-02)

The earlier RAV0234 lookup candidate was narrowed with independent .NET source controls:
qualified inferred/explicit generic calls already passed on .NET. The shared namespace
member query only collected functions promoted from container types; native providers
also expose methods owned directly by a namespace. It now includes those static methods,
using the same deduplication and namespace-import option gate. Binding uses a null
receiver for ownerless functions instead of inventing a containing type.

This is a provider-neutral contract fix, not a .NET generic inference regression.
A focused 156-test namespace/generic/completion/codegen run passes, along with four
qualified-call controls (three overlap that run). An incompatible explicit type argument
still diagnoses. Native inferred/explicit qualified calls now compile and execute; all
seven consumers return 42. No Runtime Contract, metadata encoding or runtime change.
Constraint import and full native System/bootstrap remain pending.


### Independent importer and emitter contracts (2026-10-02 direction)

The importer must populate Raven symbols; emission must reconstruct references from
those symbols without reusing loader definitions, resolvers or handles. Raven's shared
emission contracts are separate from the Cecil-like library's proposed body-generator
API. See [ownership, current violations and migration slices](metadata-backend-boundaries.md).
The current native path has not yet completed this separation. Explicit Runtime
Contract selection, CLI primitive bootstrap and translated System requirements are
unchanged; existing execution evidence does not prove the proposed separation.


### First symbol-only emission slice (2026-10-02)

Native namespace functions with primitive, method-parameter and single-vector signatures
now reconstruct output references using MethodSymbol and a compiler-owned
ResolvedAssemblyArtifact value. The latter contains exact assembly identity and the
selected input image's SHA-256, not a reader handle. The importer copies method flags
into symbol state. The backend maps the signature from symbols, compares the host
binding's captured digest, and calls the metadata library's CreateFunctionReference.
It does not use NativeMethodSymbol.Definition, input tokens or the metadata resolver on
this path. Resolver creation is lazy so this profile does not instantiate it.

This is intentionally bounded. Nominal signatures, type-owned methods and fields still
use the old reader-backed path; host dependency setup still accepts definitions and
performs existing validation. Native symbol lazy materialization is unchanged. No claim
is made that readers can yet be disposed before emission or that all compiler boundaries
are independent. The metadata library's separate IILGenerator is still planned.

The format remains unchanged: native linking selects namespace/name/signature. The
artifact digest guards compiler/output consistency; it is not encoded runtime integrity.
Explicit Runtime Contract selection, CLI primitive core and translated System remain
required. .NET emission is unchanged. The seven native consumers compile and execute
with exit 42, including generic vector calls and negative reference checks; the library's
107 C# test groups pass and its generic vector reference executes in both containers.
Next remove nominal type-reference reconstruction's dependency on input definitions.


Native public root-class identities now also reconstruct from symbols and artifact
values, including unconstrained generics. Other type profiles and member references
remain reader-backed. See [scope and validation](metadata-backend-boundaries.md#symbol-only-root-class-references-2026-10-02).


Namespace functions with external root-class signatures now reconstruct references
from symbols too, including open/closed constructions and arrays across dependencies.
See [the bounded contract](metadata-backend-boundaries.md#nominal-namespace-call-reconstruction-2026-10-02).
Type-owned members and richer type profiles remain reader-backed; bootstrap and
Runtime Contract requirements are unchanged.


Public nonvirtual root-class methods and constructors now author references from
symbols, including generic-owner substitution. See [scope and validation](metadata-backend-boundaries.md#root-class-member-contracts-2026-10-02).
Fields and richer dispatch/type profiles remain reader-backed; Runtime Contract and
bootstrap requirements are unchanged.


Supported native root-class fields now emit from symbols and an explicit compiler-owned
layout ordinal. See [layout contract and limits](metadata-backend-boundaries.md#explicit-native-field-layout-2026-10-02).
Artifact validation and Runtime Contract/bootstrap requirements are unchanged.


Nongeneric interface inheritance/implementation edges and abstract dispatch references
now author from semantic symbols. See [scope and evidence](metadata-backend-boundaries.md#interface-relationships-and-dispatch-2026-10-02).
Generic interfaces and broader inheritance remain pending; bootstrap and Runtime
Contract requirements are unchanged.


The NeoCLR body adapter now uses the metadata library's own IILGenerator while Raven's
shared emission interfaces remain independent. See [implementation and remaining audit](metadata-backend-boundaries.md#independent-library-body-generator-2026-10-02).
Runtime Contract/bootstrapping behavior is unchanged.


Native static containers now author method references from symbols as declaration
owners, while remaining excluded from signature value types. See [validation and limits](metadata-backend-boundaries.md#static-declaration-containers-2026-10-02).
Runtime Contract/bootstrap requirements and translated CLI compatibility paths are unchanged.


Native callable emission now fails closed on incomplete symbol contracts instead of
using a reader-definition fallback. See [boundary and native/CLI flag distinction](metadata-backend-boundaries.md#native-callable-fallback-removed-2026-10-02).
Translated CLI compatibility binding and bootstrap requirements are unchanged.


Native type and field reference fallbacks are now removed alongside callable fallback.
Unsupported semantic contracts diagnose; the emitter no longer creates a native resolver.
See [boundary, validation and remaining host/lifetime work](metadata-backend-boundaries.md#native-typefield-fallbacks-removed-2026-10-02).
Translated CLI and bootstrap requirements remain unchanged.


Native host binding checkpoint (2026-10-02): native dependencies now use
`new NeoClrMetadataDependency(nativeReference, coreIdentity)` without a separately
supplied reader definition. Seven native consumers execute (42); duplicate binding,
wrong core, unregistered reference and legacy snapshot mismatch reject without output.
The compiler reference retains lazy semantic reader state; explicit primitive core,
Runtime Contract and translated System bootstrap requirements are unchanged.
See the [API and compatibility contract](metadata-backend-boundaries.md#native-host-bindings-without-reader-definitions-2026-10-02).


### Generic native interface imports (2026-10-02)

The native reader now retains constructed same-assembly interface relationships and
their type arguments, including open owner parameters. Raven maps these into existing
constructed symbols, preserving parameter owner identity, inherited interfaces and
invariant argument checking. Its emitter authors generic interface identities and
conversion edges from symbols, then binds interface calls to constructed references.
The loader is not consulted by emission. Metadata consumers may also import generic
interface methods and generic-owner fields from loaded native definitions.

NativeGenericConsumer now dispatches through MutableValue<int> -> Value<int> and
Value<Item>, including generic forwarding and class-to-inherited-interface conversion.
Both reference orders and incompatible argument diagnostics pass; all seven consumers
execute (42). NativeGenericOwnerChecks validates immutable reader relationships,
cycles/scope rejection, authored and reader-import dispatch, and field substitution.
All 108 C# groups pass; equivalent field/dispatch code executes on .NET and both native
containers. CLI TypeSpec/MemberRef and native dispatch/slot encodings are unchanged.

The supported interfaces are public, top-level, unconstrained and invariant. Native
relationship declarations currently resolve within their defining assembly. Emitting a
new class that implements an external interface or a new interface inheriting an
external interface remains a separate capability; this slice consumes already declared
relationships. Variance, constrained/value/nested profiles and instance generic methods
remain outside this native reader profile. Explicit primitive core, translated System
bootstrap and Runtime Contract configuration remain unchanged. This does not claim full
class-library import or remove the lazy semantic reader lifetime.


### Metadata facade integration (2026-10-02)

The C# metadata library now supplies MetadataLoadContext and Introspection-shaped
assembly/module/nominal views. Raven removes NativeAssemblyResolver and uses one fixed
context per immutable compilation, retained through an internal weak-key lifetime
adapter. The context owns exact dependency resolution and canonical view identity;
Raven maps assembly identity and module-local type token into compiler-owned symbols.
Validation still applies Raven's target and duplicate-reference diagnostic policy.

All seven native consumers compile and execute (42); 109 metadata C# groups pass,
including exact versions, snapshot conflicts, diamonds, legal assembly cycles and
context isolation. No runtime loading or Reflection facade is introduced. The emitter
remains symbol-only. Runtime Contract, explicit CLI primitive core and translated
System bootstrap are unchanged. Signature substitution and member mapping remain in
the importer pending constructed/member facade views. This prototype follows the
runtime System.Introspection shape without committing a future identical port or API.


Method/parameter facade checkpoint (2026-10-02): MethodInfo, ParameterInfo and
MethodGenericParameterTypeInfo now project namespace functions and declared methods,
including methods viewed on constructed owners. Owner and method argument scopes are
separate and substitution is simultaneous. Method/parameter identities remain canonical
within the context; no invocation or runtime loading is introduced.

Raven now builds native return/parameter symbols from these views and maps scoped
parameter identities back to the declaring compiler symbols. Its recursive signature
walkers and type/method generic-signature caches have been removed; the view-to-symbol
cache preserves signature identity. Language binding and special constructor return
semantics stay in Raven. This changes no Runtime Contract, primitive core/System
bootstrap, emission contract or metadata/runtime encoding. Properties and interface
relationship views remain next; generic method construction is not yet a facade API.

109 C# groups pass, including mixed owner/method scopes, generic function vectors,
constructed-owner returns, canonical method identity and invalid/foreign scopes.
All seven Raven native consumers compile and execute (42).


Native member import simplification (2026-10-03): fields and properties consume their
owner's introspection views directly. Property accessor association reuses module-canonical
method symbols. Reader-definition searches and the extra accessor dictionary are removed;
Raven retains accessibility policy. Seven native consumers and existing semantic contracts
pass before/after. See [the boundary inventory](metadata-backend-boundaries.md#nativelegacy-consumer-inventory-2026-10-03).


Native callable facade adoption (2026-10-03): NativeMethodSymbol now accepts only the
metadata library's MethodInfo view. Declared type methods and constructors come from
GetMethods/GetConstructors, merged by metadata token to preserve declaration order.
Module functions come from ModuleInfo.GetFunctions, with namespaces supplied by the
facade. The definition-taking constructor and redundant MethodView helper are removed.
All methods register once in the module's canonical symbol table before properties bind
their accessors. Type/union construction still uses definitions in other places; this
change does not imply a fully definition-free importer or new static-constructor support.

The C# native probe now checks that constructor enumeration and GetMembers return the
same single constructor symbol with correct ownership and classification. Existing
namespace overload, generic method/owner substitution, accessor and dependency rejection
checks pass, and all seven native consumers execute with expected exit 42. This uses the
same explicit CoreProbe/System bootstrap as the preceding member-facade validation.
No Runtime Contract, public metadata API, encoding, .NET loader or emitter changes.


Native type declaration facade adoption (2026-10-03): the symbol constructor resolves
its NominalTypeInfo once and uses it for metadata name, arity, accessibility, generic
parameter names/positions and interface traversal. GenericParameterTypeInfo.Name is the
matching metadata library addition; it preserves declared names and reports unsupported
CLI name materialization explicitly. Raven's native path uses supported native snapshots.
Definitions remain for type identity/materialization and union signature transport, rather
than being reopened for these declaration facts. No constraint, base-type, variance or
static-constructor support is added by this cleanup.

All seven native consumers and their generic scope/identity checks pass; the library's
127 C# contract groups pass, including native parameter names and the explicit CLI limit.
No ordinary .NET path, Runtime Contract configuration or output encoding changes.

### Native type materialization cleanup (2026-10-03)

Native type materialization now enumerates ModuleInfo.GetTypes and passes canonical
NominalTypeInfo views to ordinary type, union, case and companion symbols. Physical
nesting and Raven union membership remain distinct; ownership checks use canonical
views rather than reader definitions. Removed unused raw-signature mapping helpers.
This is importer cleanup only: Runtime Contract configuration, explicit primitive
bootstrap/runtime seed, emitter operands, metadata encoding and ordinary .NET behavior
are unchanged. No additional CLI projection or fallback is introduced.

Validation: the source-union driver gate compiles and consumes the native library and
runs unchanged application-order-collections with exact expected output (exit 0).
All seven native consumers also pass (exit 42), including semantic and rejection checks.

### Native catalog rejection (2026-10-03)

Native metadata catalog construction participates in configuration diagnostic translation.
A native snapshot that claims the explicit CLI primitive bootstrap's exact identity now
produces RAVT003 (conflicting metadata snapshots), rather than an uncaught exception
before semantic setup. The introspection context remains responsible for exact-identity
validation; Raven converts its InvalidDataException/NotSupportedException into the
existing native-reference diagnostics. No fallback or identity rewriting is introduced.

The C# NativeCatalogChecks regression verifies both reference orders, GetDiagnostics,
and failed native emission preserving pre-existing output bytes and stream position.
The seven native execution consumers continue to pass (exit 42). Runtime Contract
configuration, normal .NET loading/emission and native encoding are unchanged. This is
native-adapter validation, not a general binder fix requiring a main-based port.

### Imported no-result callbacks and nested vectors (2026-10-03)

Native Function signatures marked no_result now enter Raven through an internal explicit
no-result factory. It preserves Action-shaped callable transport instead of applying the
source runtime policy that selects an inhabited Func<..., Unit>. Ordinary source function
construction and .NET target defaults remain unchanged. Native emission consumes the
resulting symbols; it never reopens the importer. This extends the existing callback
transport and does not integrate structural Function feature branches.

Portable emission admits recursively nested one-dimensional vectors within the existing
signature depth limit. Projected array receivers also convert to the exact configured
nominal Array<T> backing, not only its interfaces. The runtime accepts that exact backing
view without allocating or copying array storage. No covariance, rectangular arrays,
new opcode or metadata version is introduced; the writer uses nested CLI SZARRAY/native
ArrayRef signatures. Existing unsupported malformed/by-reference elements remain rejected.

The native driver gate now executes unchanged library-array-callbacks (7, 42, First,
Second), including its empty nested vector, and a nonempty nested-vector callback that
mutates the original inner arrays and returns 42. The broad application remains passing.
C# tests distinguish imported no-result and inhabited source callback identities and
exercise nested vector planning/.NET execution; metadata tests cover CLI/native round
trips, introspection, generic substitution, malformed elements and nesting limits.
The portable and factory changes are retained general candidates pending independent
main-line callers; no ordinary .NET behavior fix is inferred from native support.

## Assembly ownership and qualified expressions (2026-10-08)

`AssemblySymbol.GetTypeByMetadataName` on a source assembly now searches that
assembly's declarations only. It no longer returns a referenced CLI type as if it
were source-owned. Call `Compilation.GetTypeByMetadataName` when reference lookup
is intended. This is the same ownership distinction exposed by .NET/Roslyn's
[assembly symbol API](https://learn.microsoft.com/en-us/dotnet/api/microsoft.codeanalysis.iassemblysymbol.gettypebymetadataname?view=roslyn-dotnet-4.13.0)
and compilation symbol APIs; no metadata representation changes. Closure frames
resolve their Object base through the owning compilation's special-type contract,
so they retain the selected framework or native Object provider.

Namespace-qualified expression types use the compilation's existing source-first,
metadata-affinity and explicit target-provider selection instead of the first
matching member of an unordered namespace fragment. Type arity remains part of
the metadata name. This fixes inconsistent qualified calls when references contain
competing declarations, without introducing a neoCLR-specific preference into
ordinary .NET lookup. The cost is a compilation-level lookup, with its existing
cache; this change makes no performance claim. Reference ambiguity policy remains
Raven's existing policy, not a new claim of complete Roslyn parity.

Regression coverage uses two ordinary CLI libraries with competing `Shared.Api`
declarations and both reference orders. It checks source-assembly ownership,
compilation selection, diagnostics and semantic identity for qualified calls.

Namespace import lookup applies the same selection to named type candidates before
member binding and deduplication. `import Shared.*` therefore agrees with qualified
`Shared.Api` and explicit `import Shared.Api` calls when metadata declarations compete.
Namespace scopes, aliases, type-scope static members and accessibility checks retain
their existing roles. A missing configured provider does not fall back to the original
namespace candidate. The regression covers all three forms and both reference orders.

Experimental native composition source and catalog configuration is documented in [the neoCLR bridge contract](neoclr-cli-bridge.md#source-structural-unions-2026-10-14-experiment).


### Nested generic return types

When a constructed method returns a nested type, the nested symbol carries its
constructed containing type's substitutions into member signatures. For example,
`ImmutableArray.CreateBuilder<int>()` returns a builder whose `Add` parameter is
`int` and whose `MoveToImmutable` result is `ImmutableArray<int>`. This applies
even when the nested type declares no type parameters of its own. Merely assigning
a constructed `ContainingType` is insufficient: the member substitution map must
include that owner's arguments. This is shared symbol behavior, with .NET metadata
and runtime regression coverage; no target default or Runtime Contract changes.


### Indexer metadata for CLI consumers

Raven emits one `System.Reflection.DefaultMemberAttribute` naming the ordinary
instance indexer's metadata name on its declaring type. Overloaded indexers share
that attribute. Extension and explicit-interface-only indexers do not synthesize
it, and an explicitly authored default-member attribute is retained without a
duplicate. Resolution uses the selected compilation's attribute declaration and
constructor, not an unconditional host type. If that attribute is absent from the
selected runtime, synthesis is unavailable; this does not define native metadata.
During .NET emission, the custom-attribute resolver maps the selected constructor
and its string parameter to the types used by the attribute builder. This also
works when the framework reference assembly and the execution runtime supply
different reflection identities for the same parameter type.
C# consumer compilation and reflected default-member discovery cover .NET classes
and structs, alongside the existing indexer and interface-member regressions.


### Relative file paths for .NET references

`MetadataReference.CreateFromFile` accepts a relative path.
`MetadataReference.CreateFromImage` also accepts a path and writes the supplied
bytes there. The reference exposes the supplied spelling through `FilePath`.
When a compilation loads the reference, it resolves that path against the
current working directory and uses the absolute path for metadata and runtime
assembly lookup.

### Framework facade declarations

Final .NET normalization consults the selected framework declaration for every
core-library type reference currently scoped to `System.Private.CoreLib` or
`System.Runtime`, not only collections. For example, .NET 11 declares
`MemoryExtensions` in `System.Memory` and `LazyInitializer` in `System.Threading`.
Writing their scopes as `System.Runtime` produces runtime type-load failures even
when binding succeeds. The existing fallback remains when a selected declaration
cannot be resolved; the explicit target-core retargeting path is unchanged.
Regression coverage checks metadata scope and executes calls with framework
reference assemblies, alongside span, generic-call and normalizer tests.

### Exported parameter arrays

Array collector parameters (`params items: T[]`) emit `System.ParamArrayAttribute`
from the selected compilation references. This applies to methods, constructors,
delegate `Invoke` parameters and extension metadata, allowing C# consumers and
subsequent metadata imports to recognize expanded argument calls. An explicitly
supplied attribute is not duplicated. Ordinary arrays and non-array collectors
are not marked as parameter arrays. Non-array collectors instead export
`System.Runtime.CompilerServices.ParamCollectionAttribute` from the selected
references when available, including methods, constructors and delegate Invoke
parameters. No marker is synthesized into older framework contracts. The PE
importer recognizes both parameter-array and collection-parameter markers in
parameter symbols and lightweight method signature facts, so expanded calls work
before and after querying symbols. Unmarked collection parameters remain ordinary
parameters. C#-produced IEnumerable<int> and IList<int> method/constructor imports
are covered by compile-and-execute tests.

Validation: `ParamsMetadataTests` checks binding and emitted method, constructor
and delegate metadata; the diagnostic port's shared C# tests exercise empty and
expanded calls to the Raven-produced `DiagnosticInfo.Create`.

## Implicit value-type constructors

A metadata value type without a declared instance parameterless constructor
exposes a public synthesized constructor with `IsImplicitlyDeclared = true`.
`Constructors`, `GetMembers()` and `GetMembers(".ctor")` expose the same canonical
symbol, including its constructed generic owner. `GetSymbolInfo` and
`ObjectCreationOperation.Constructor` retain that constructor; the written
creation operation remains explicit. A declared parameterless constructor retains
its metadata symbol and execution behavior. The PE adapter does not synthesize a
constructor for physical `System.Void`.

The implicit constructor represents value initialization and has no physical CLI
method row. .NET emission initializes the value rather than referencing a missing
constructor. Shared linear lowering uses the existing DefaultValue capability;
unsupported targets must reject that capability rather than emit a phantom method
reference. Object-initializer lowering retains the subsequent member assignments.

Stable constructed-type member lookups share projections keyed by the original
member's reference identity. Named and all-member enumeration therefore agree,
and stable all-member requests reuse their cached array. Mutable source declaration
states keep the existing uncached substitution path, including source unions.

## Reflection type identity across load contexts

CLI member matching compares generic definitions by nominal metadata name and
assembly simple name before comparing constructed arguments. Definitions from
separate reflection contexts must not recursively compare their own declaring
type parameters. A definition remains distinct from a constructed type, and
different constructed arguments remain distinct. Array identity retains both rank
and CLR array shape: a vector (`T[]`) is distinct from a rank-one multidimensional
array (`T[*]`), even when their element types match. Existing assembly-name matching
is unchanged. This helper is shared by CLI method, property and event import,
including neoCLR host-reference import; native metadata does not use reflection.

The isolated direct Raven translation carries the same rule. Shared C# tests exercise
separate assembly load contexts against both helper implementations on .NET.
This is not evidence of native neoCLR execution.

### .NET tuple element names

The importer projects CLI tuple storage into the ordered elements visible to
Raven. It reads names from `TupleElementNamesAttribute` on the member signature.
Elements after the seventh retain their logical names and positions across
nested `ValueTuple.Rest` fields. Reads, writes and deconstruction use that
storage path. Emission writes the same naming convention for C# consumers.

An attribute with an empty, short or excessive name list makes the member
signature unusable (`RAV0384`). A null list or unreadable attribute blob leaves
the underlying CLI signature available without aliases. The importer accepts
non-null padding entries in a wide tuple, matching C#.

### Member references in emitted .NET code

The .NET emitter selects the two-argument `System.Index` constructor from the compilation’s symbols. Stored ranges and slices use the same target-defined integer and Boolean parameter types for ordinary and inclusive endpoints.

Imported member references on nested generic types carry the enclosing type arguments followed by the nested type’s own arguments. This applies to builders such as `ImmutableArray<T>.Builder` and to types nested through multiple generic owners.

The same ordering applies when a nested type appears as a parameter or return value. For example,
`Outer<int>.Middle<string>.Inner<byte>` has three CLI arguments. Reflection can supply a primitive
as a named type. The normalizer restores the primitive element at each position so the runtime
can resolve the imported method by its exact signature.

### Extension method attribute ownership

For traditional CLI extension methods, `PEMethodSymbol.IsExtensionMethod` requires
`ExtensionAttribute` on the static method itself. An attribute on the declaring
type only identifies a container that may contain extensions. Ordinary static
helpers in that container, such as `ImmutableArray.CreateRange`, remain ordinary
methods. Extension-block marker discovery is handled separately and is unchanged.


## Explicit-interface name formatter during porting

The C# and Raven PE formatter preserves actual generic arguments in nested
interface names, rather than substituting generic definition parameter names.
It also preserves array ranks and uses dotted nested-type names. Tests cover
both implementations through CLR reflection; native neoCLR identity remains
owned by its metadata contracts.

## Named-type provider boundary during porting

`ReflectionNamedTypeProvider` owns imported named-type special-type policy,
intrinsic access, interface and generic-parameter resolution, and runtime iteration
contract/completion state. Named-type and array symbols no longer reach through
the loader to Compilation for these decisions. `PESpecialTypeFacts`, maintained
in C# and Raven, contains the ordinal metadata-name mapping and accepts an explicit
runtime async-state-machine classification. The loader owns assembly selection,
neoCLR CLI tuple-name normalization and the deferred array fallback. Assembly
identity is read once per classification; no new cross-symbol cache is introduced.
.NET remains the default. The full named-type symbol body is still to be ported.

### Indexer arguments during CLI emission

Indexer arguments must produce values even when an enclosing assignment discards
its result. The CLI emitter preserves block-expression results for ordinary setters
and by-ref getters such as Span<T>.Item, including side effects in argument order.

### Union import helper parity

UnionFacts and UnionFieldUtilities are maintained in C# and Raven. They retain
ordinal legacy/separated case-name interpretation, backing-field normalization and
public static provider factory validation. UnionCompanionSymbol remains the small
metadata-independent association contract. This component port does not establish
that the full Raven PE union importer or native neoCLR metadata loader is complete.

## Semantic loader host boundary during porting

`DotNetMetadataHost` separates metadata-path registration and runtime-assembly
registration from `DotNetSemanticDataLoader`. `DotNetHostRuntime` implements the
contract; the C# and Raven loaders retain per-loader assembly symbols while a
matching input snapshot can reuse a metadata session. Host fallbacks remain limited
to default host-assisted targeting; explicit import options do not add them.
Fallback membership uses ordinal-ignore-case comparison without reordering paths
or removing duplicates from the original explicit reference sequence.

The Raven `MetadataReference` and `PortableExecutableReference` port preserves
case-insensitive path equality, matching hashes, null-safe equality operators and
image-backed file creation. Callers retain responsibility for temporary files.
`CompilationReference` awaits the compilation port. The CLI-backed neoCLR path also uses this .NET metadata host; native semantic
loading remains separate. These contracts do not establish native neoCLR execution.

### Host runtime implementation path parity

`DotNetRuntimeAssemblyPathResolver` is maintained in C# and Raven. Its shared
filesystem contracts retain exact SDK-pack mappings, NuGet lib fallback ordering,
and shared-framework preference for exact versions followed by stable numeric
versions within the requested major. Prerelease ties retain ordinal-ignore-case
path/version ordering. An unparseable requested major retains unrestricted fallback.
These are existing host execution rules, not additions to semantic references.
Candidate filename extraction occurs once per candidate; neither implementation
caches filesystem results. The CLI-backed neoCLR path uses the same host services,
while native API/runtime provisioning remains separate.

### .NET host runtime port

`DotNetHostRuntime` has matching C# and Raven implementations behind
`DotNetMetadataHost`. Its per-host path, runtime-assembly and metadata-to-runtime
maps retain their ownership; the existing process-wide path/runtime maps remain
host services and contain no compiler symbols. Registration snapshots the assembly
identity name once per call. The nullable registration parameter now describes its
existing null-in/null-out behavior. Runtime type resolution continues to reject null
inputs and empty metadata names; absent well-formed names return null.

Shared host contracts exercise loaded-assembly reuse, local/shared path precedence,
metadata-only core mapping, imported named-type resolution, emit-core selection and
explicit interface dispatch. The component tests run the emitted Raven host with C#
metadata/symbol dependencies; they do not prove a complete self-hosted compiler.
The same host supplies CLI-backed neoCLR execution services. Native neoCLR APIs,
Optional/Result policy and native assembly loading remain separate future work.

### Metadata lifecycle and emitter composition

`DotNetCompilationServices` composes a target emitter with `DotNetMetadataServices`.
The latter is maintained in C# and Raven and takes references, import options and
`ReflectionTypeServices`; it does not require the concrete Compilation type or an
emitter. Construction and lazy projector access do not enumerate references.
`BeginSetup` seeds runtime/emit handles before semantic setup can reenter queries;
`InitializeSemanticData` opens or reuses the metadata session and creates a fresh
semantic loader. Pre-setup assembly handles are explicitly nullable internally.
Existing compilation-facing handles retain their setup-before-use contract.

Reuse transfers only the previous metadata session. Hosts, reflection projectors
and assembly-symbol maps remain owned by the new compilation. Changed inputs still
pass through normal core validation before reuse. Target selection and native-only
semantic-loading policy remain in CompilationTarget; this split introduces no new
CLI encoding or native runtime rule.

### Reusing loaded reference images after an edit

A .NET metadata session records successful path loads for explicit files
present in its input snapshot. It publishes the reflected assembly after
capturing interface metadata. A later loader in the same session can reuse
that assembly without reading the whole file again. Each compilation still
registers its own host mappings and builds its own symbols.

The session checks the ordered paths, existence, sizes, UTC write times,
import options and core identity before reuse. Replacing or deleting a file
can invalidate the next session without changing an already loaded image
in the previous snapshot. The existing size and timestamp check cannot
detect an in-place rewrite that preserves both values. Failed loads and
identity-based fallback results never fill a path slot. Native neoCLR
semantic loading uses a separate loader.

### Reusing reference identities

Both compilers retain the discovered core identity in the .NET metadata
session. With matching ordered inputs and import options, the loader can
skip opening the references again to find the first definition of
`System.Object`. This requires a successful discovery with no failed
probes before the winning reference. An inaccessible earlier file could
become readable without a change to its stamp. In that case the next
compilation repeats discovery. An explicitly named core and the host
fallback remain separate from discovery.

A directly loaded image can also retain the simple name read from its
path. A new loader registers that name and path with its own host, even
when it reuses the image. No mutable `AssemblyName`, host registration
or symbol is shared. A load by fallback identity cannot populate a path
slot. Missing names remain retryable. The same size and timestamp
limitation applies to these identity checks. Native neoCLR metadata
loading continues to use its own loader.

### Reusing module references on .NET

Both loaders publish a new assembly symbol before walking its manifest.
This lets a cycle refer back to the same symbol. The first walk resolves
references depth first in manifest order. When all identities resolve,
the metadata session retains the ordered array of reflected assemblies.
A missing dependency leaves the other entries usable and the incomplete
list uncached. Subsequent walks can retry through the same metadata context.

A compatible edit can reuse the complete array. Each loader still creates
its own symbols, handles symbol import failures independently and registers
each transitive assembly with its host on first use. A later explicit
reference still registers its path and updates the existing symbol.
Module type and namespace tables are initialized together on first lookup
and stay local to the module. Native neoCLR metadata loading is unchanged.

### Reusing compiler plugin marker checks

During compilation setup, both compiler implementations ask the target's
metadata services whether a file reference carries `RavenCompilerPluginAttribute`.
The .NET metadata session remembers a successful negative check only for an
explicit path whose image loaded directly. Reusing the session avoids opening
an ordinary reference again just to look for assembly attributes. The cache
has the lifetime of the session and contains ordinal paths. It holds no
symbols, plugin instances, file handles or expansion results.

The same input validation and size/time limitation described above apply.
Replacing an unmarked DLL with a plugin must change its size or write time
for a subsequent snapshot to detect the replacement reliably. A marked
assembly is probed again. Failed probes, untracked paths and fallback loads
remain retryable. Explicit macro references still take precedence, and
changes to external macro inputs still invalidate expansions independently.
Direct package discovery and callers without an active .NET metadata session
use the file reader. Native neoCLR metadata does not create a .NET session
for this check.

## Assembly-reference normalizer source parity (2026-12-03)

AssemblyReferenceNormalizer is maintained in C# and Raven. The Raven translation
preserves ordered proxy replacement, runtime/core scope retargeting, generic
signature reconstruction, primitive/unit projection and portable PDB handling.
Unchanged images retain exact PE/PDB copying. Assembly identity bytes are copied,
not aliased. Both sources document that Cecil accepts null key/token assignments
to clear identity state despite its legacy non-nullable metadata surface.

Shared C# contracts verify unchanged bytes, resolved/unresolved scope callbacks,
required core-library exceptions, version/culture/token identity, nested signature
wrappers, method-proxy replacement and sequence points. Tests run on modern .NET;
this port does not implement native neoCLR metadata persistence. Native persistence
must supply equivalent semantic identities through its own target contracts.

## Projected delegate reflection adapters (2026-12-03)

The C# and Raven ProjectedDelegateConstructorInfo implementations retain the generic
definition explicitly when Reflection.Emit wrappers contain element-shaped builder
arguments. Constructor and selected Invoke wrappers expose the constructed owner
while definition lookup preserves the original member identity. They forward
reflection metadata and deliberately reject direct invocation. Ordinary runtime
methods and ineligible builder shapes retain object identity. These adapters remain
identity-bearing classes with private helper types and primary constructors, not
value records. Shared tests cover constructor forwarding, emitted vector/pointer
metadata shapes, definition lookup and negative normalization cases on modern .NET.
The pointer case validates reflection metadata only, not executable generic pointers.

# Symbol contract names

Raven's semantic symbol interfaces use names without an `I` prefix: `Symbol`,
`TypeSymbol`, `NamedTypeSymbol`, `MethodSymbol`, and the related contracts. They
remain interfaces. This is an intentional naming exception to the otherwise
Roslyn-like compiler API; .NET interfaces such as `IEquatable<T>` and external
Roslyn interfaces keep their names.

This migration is source- and binary-breaking. Recompile compiler consumers and
replace the old Raven interface names with their unprefixed names. It applies to
both target implementations, analyzers, language services, macro providers and
samples. .NET remains the default target. Equality, symbol identity, binding,
metadata representation and target capabilities are unchanged.

Concrete types in `Raven.CodeAnalysis.Symbols` have distinct implementation names:

| Previous concrete name | New concrete name |
| --- | --- |
| `Symbol` | `SymbolBase` |
| `AliasSymbol`, `LabelSymbol` | `AliasSymbolImplementation`, `LabelSymbolImplementation` |
| `ArrayTypeSymbol`, `PointerTypeSymbol`, `AddressTypeSymbol` | Corresponding name plus `Implementation` |
| `TupleTypeSymbol`, `IntersectionTypeSymbol`, `StructuralUnionTypeSymbol` | Corresponding name plus `Implementation` |
| `FunctionReturnTypeSymbol`, `ErrorSymbol`, `ErrorTypeSymbol` | Corresponding name plus `Implementation` |

Existing source/provider-specific names such as `SourceMethodSymbol` retain their
roles. The internal `ImportedAssemblySymbol`, `InstanceFieldLayoutSymbol` and
`UnionCompanionSymbol` contracts follow the same unprefixed convention.

Generated visitor method names are preserved, including `VisitIntersectionType`.
The bound-node generator recognizes `SymbolBase` and implementation suffixes;
interface names are no longer shortened by stripping their first letter.

This naming pass is separate from the Raven symbol implementation port. Existing
Raven sources reference the renamed bootstrap contracts until the corresponding
implementations are ported and validated. It does not establish native neoCLR
execution parity or complete the bootstrap compiler.


## Attribute constant values

`TypedConstant` is a readonly record struct. Its value consists of `Type`,
`Value`, and `Kind`; typed equality, object equality, equality operators and
hashing use those stored values. Array constants retain `ImmutableArray`
storage identity equality, rather than comparing their elements recursively.
A default array and an empty array remain distinct.

The constructor and compiler factories remain internal. The three stored
properties are init-only and support record copies, and deconstruction returns
`(Type, Value, Kind)`. `IsNull` and `Values` are computed views, not additional
record state. The existing `ToString()` result,
`Raven.CodeAnalysis.TypedConstant`, is preserved. `WithType` preserves the boxed
payload rather than allocating a new box for an array constant.

These compiler API semantics are shared across target policies. Validation of
the C# implementation and the isolated Raven translation runs on .NET; it does
not establish native neoCLR execution or a completed symbol implementation port.


## Inherited interface implementations

A public member inherited from a base class can implement an interface
introduced by a derived class. The .NET emitter identifies matching inherited
members before it defines method builders, independent of file order.
For a nonvirtual method or accessor defined in the current compilation, the
emitter gives the base implementation a final virtual CLI slot. The source
symbol stays nonvirtual and unrelated overloads keep their own metadata.

For an imported nonvirtual implementation, the .NET emitter maps the interface
slot to a private, compiler-generated method on the derived type. That method
calls the matching base overload directly, passing through any method type
arguments. The imported assembly and the derived type’s public API stay unchanged.

## Generic interface implementation signatures

Method type parameters have distinct symbol identities in an interface and its
implementation. CLI interface mapping substitutes the contract's parameters by
ordinal before comparing return and parameter types, including constructed types
such as `Box<T>`. Parameter names need not match. Generic arity and static versus
instance shape must match; overloads with different arity are distinct. This
mapping does not change symbol identity or make unrelated type parameters equal.


## Macro binding values and attribute occurrences

`MacroParameterBinding` is a sealed record class. Its parameter, source role,
declaration ordinal and optional invocation argument ordinal determine equality
and hashing. Init-only properties support immutable copies, and deconstruction
returns those four values. Its internal constructor and original `ToString()`
output remain unchanged. This is a value mapping stored as a reference type.

`AttributeData` remains a sealed class with reference identity for bound attribute
occurrences. Its immutable argument arrays and syntax reference are retained
without copying. The Raven translation preserves this distinction instead of
making all immutable reference containers use the same equality model.


## Type uses and namespace ownership

By-reference and nullable wrappers describe uses of an existing type. They retain
its containing namespace for context, but they are not declarations in that
namespace. Creating either wrapper must not add entries to namespace `GetMembers`
or affect subsequent name lookup. This applies to source and imported namespaces
and is shared by the .NET and neoCLR semantic implementations. The regression
coverage exercises source and .NET metadata symbols; it does not establish native
neoCLR execution. These wrapper implementations remain C# bootstrap dependencies
until their Raven translations are integrated.


## Recursive type member lookup

`TypeSymbolLookupExtensions` searches the receiver before its base types.
`GetMethodRecursive` compares the return type and ordered parameter types
with `SymbolEqualityComparer.Default`. It reads each candidate's parameters
once after matching the return type.

`GetFirstMemberRecursive` searches by name. `GetMembersRecursive` enumerates
lazily and yields the first occurrence of each symbol according to the same
comparer. Both apply the member-kind filter before the optional predicate.
Omitting flags includes base types. Passing `MemberLookupFlags.None` includes
all supported member kinds on the receiver alone.


## Pointer parameters in overload lookup

Signature-based lookup retains each pointer level and the pointed-at type.
A pointer symbol exposes the element as its original definition, so following
that definition alone would collapse distinct overloads before argument
matching. This rule applies to full and shallow signature keys on both targets.
On .NET it keeps the character and pointer overloads of
`StringBuilder.Append` available independently.


## Internal type identity facts

`SymbolEqualityComparer` consumes internal provider contracts for nullable,
structural tuple/function and target-selected Unit identity. Implementations expose
the same underlying type, tuple fields, callable signature and runtime representation
used previously; the comparer owns recursive equality and hashing. Constructed
named types reuse `IConstructedTypeSubstitutionInfo` for explicit type arguments.
These contracts do not expose binding services or caches, add public symbol
categories, or change equality rules. Their `I` prefix follows the existing internal
provider convention rather than the public semantic-symbol naming convention.

This separates equality from concrete symbol storage so both compiler source
implementations can share the same identity semantics. Runtime representation
selection stays target-owned, including Unit normalization. Focused coverage compares
independent providers with the existing implementations and retains nominal/generic,
nullable, native structural-function and tuple cases. These checks run on .NET;
neoCLR semantic tests are not proof of execution on a native runtime.

## Representation queries for display and identity

Symbol display and metadata-identity helpers query internal read-only type facts
instead of requiring specific symbol implementation classes. Existing nullable,
structural tuple/function and constructed-substitution contracts are reused.
`ILiteralTypeInfo` exposes a literal pseudo-type's underlying type,
`IByRefTypeInfo` exposes its referenced element, and
`ISynthesizedDelegateSignature` exposes synthesized callable parameters, ref kinds
and return type. These are internal provider contracts, not public symbol kinds
or new language rules. Implementations retain the existing display distinctions,
including synthesized-function parentheses and structural-function keyword policy.

This prepares the shared formatting algorithm for translation to Raven while
keeping concrete compiler storage independent. The corresponding Raven contracts
and formatting implementation must be integrated together when that dependency
slice is ported. Existing .NET display coverage and neoCLR structural-symbol
coverage validate the C# refactoring; native neoCLR execution is not claimed.

## Union content nullability

Union content normalization reads `INullableTypeIdentity` rather than requiring a
concrete nullable wrapper. It unwraps aliases around the wrapper and its underlying
type, preserves constructed `Nullable<T>` handling, and deduplicates non-null
pattern-domain members before adding the null alternative. These are shared symbol
semantics, independent of the target runtime representation. Independent-provider
tests run on .NET; they do not establish native neoCLR execution.

## Imported enum base types

CLI metadata import keeps `System.Enum` and `System.ValueType` as reference-type
classes. Concrete enum declarations retain value storage and `TypeKind.Enum`.
The fallback classification for types derived from `System.ValueType` must not
turn `System.Enum` itself into a struct; doing so selects the wrong receiver
representation for inherited instance calls such as `ToString` and `HasFlag`.
The shared importer follows this rule for .NET and neoCLR CLI references. Native
metadata import already uses the metadata view's explicit value-type flag.

### Nullable wrapper implementation

Nullable use-site symbols derive from the common symbol base rather than the
source-declaration symbol base. They have no declaration syntax or attributes of
their own and do not invoke source attribute binding. Their containing namespace
still supplies containing assembly/module, and constructing a wrapper never
registers another declaration. Nullable ABI projection and substitution preserve
the original annotation-versus-`System.Nullable<T>` distinction. This is shared
compiler infrastructure; it does not change target-selected runtime policy.

The Raven port now contains the concrete nullable wrapper, nullability transform
APIs, and `NullableMetadataFacts`. Return `MaybeNull`, input `AllowNull` and
`DisallowNull`, setter value-parameter attributes, and explicit ABI projection
remain interpreted identically to the C# bootstrap compiler.

### By-reference use-site wrappers

`RefTypeSymbol` uses the common symbol base without source-declaration binding.
Its element is required, but the element's containing symbol is optional. An
absent element throws `ArgumentNullException` for `elementType`; a detached valid
element remains valid. Namespace-owned assembly/module information is preserved,
and the wrapper does not register a source declaration.

The concrete wrapper implements `IEquatable<RefTypeSymbol>` and `==`/`!=` with
the same element-symbol equality as object equality. Its hash uses that same
symbol comparer, so independently constructed equal wrappers work in hash sets.
It remains a class rather than a record: it derives from the existing non-record
symbol base and retains its specialized symbol display and element equality.
Visitor acceptance dispatches directly to `DefaultVisit`, avoiding recursive
re-entry into `Visit`. These contracts are implemented in C# and Raven.

### Literal type wrappers

`LiteralTypeSymbol` stores the semantic underlying type and a possibly null
constant. Construction receives the assembly owner directly, retaining it as the
containing symbol, without depending on `Compilation` or source-declaration
binding. The expression-conversion helper supplies the same compilation assembly
as before. Literal display, underlying member forwarding and visitor behavior
are preserved.

The concrete class implements typed/object equality and `==`/`!=` using underlying
symbol equality plus constant equality; hashing uses the same components. It
retains class representation and the existing non-record symbol base. Constant
storage and its constructor parameter are explicitly nullable in both C# and
Raven, including emitted metadata. This does not change the public semantic type
of ordinary integer expressions or the rules for constant numeric conversion.

## Union discovery and diagnostic display

`UnionSymbolExtensions.Discovery` uses the public union/case symbol contracts and
classification flags. Constructed named types can resolve their union/case through
`ConstructedFrom`; an interface implementation alone does not override a false
classification flag. Diagnostic names use concrete case arguments when present,
otherwise union parameter names, and include namespaces to disambiguate equal
carrier names. These shared rules are ported to Raven without requiring source or
PE symbol implementations. Carrier construction and generic projection remain
separate helpers.

## Union case type-parameter projection

`UnionCaseTypeParameterMapping` is an internal optional provider contract for
case-declaration parameter mappings. It exposes the declaration's parameter list
and a nullable `TryGetProjectedUnionTypeParameter` result annotated
`NotNullWhen(true)`. `SourceUnionCaseTypeSymbol` supplies the existing immutable
map. Inference, conversion, semantic queries, and pattern binding consume this
contract instead of testing the concrete source symbol type.

`UnionFacts.Projection` is implemented in both C# and Raven. It first consults the
case's provider (or its original definition), then retries a rebound parameter
through its declaration ordinal. Imported cases retain name-based fallback.
Projection into supplied union arguments matches parameter identity first, then
name, checks bounds, and preserves the input parameter on failure. Consumers
that previously used only direct mapping retain their narrower fallback rules;
this extraction does not unify distinct projection algorithms or change target
representations. The rest of `UnionFacts` is not yet ported.

## Inference normalization port

The full internal `TypeSymbolNormalization` helper is maintained in C# and Raven.
Its common-type selection retains all operands, normalizes literal/address uses,
collapses compatible nullable and discriminated-union candidates, and selects a
common nominal base or most-specific common interface before object/error fallback.
It does not synthesize a structural union for unrelated branch types. Case argument
projection consumes `UnionCaseTypeParameterMapping`, with the existing name fallback
for imported declarations. Nullable successful outputs carry `NotNullWhen(true)`;
failed projection still returns null and the caller selects its established fallback.

### Nominal tuple projections

`TupleTypeSymbolImplementation` is a projection over an underlying named tuple
storage type. It derives from `SymbolBase`, not the PE-import base: it does not
load reflection metadata, and its documentation comment remains absent. Assembly
and module ownership continue to come from its containing namespace. Its
containing symbol may intentionally be null when a new tuple projection has no
original owner; both compiler sources annotate that explicitly.

`TupleStorageLayout` constructs and describes nested `ValueTuple` storage while
preserving logical element order, names and each element's `Rest` field path.
The Raven implementation shares the C# contracts for construction, projection,
malformed layouts, ownership and tuple visitor dispatch. These .NET storage
contracts do not change neoCLR's structural tuple representation or claim native
runtime validation.

### Generic substitution rules and construction

`TypeSubstitution` owns definition/argument inspection, tuple and composition
substitution, equivalent type-parameter matching and containing-type maps.
Reanchoring a nested definition constructs a new named type and is owned by
`ConstructedNamedTypeSymbol.ReanchorNested`; callers use that factory directly.
There is no forwarding dependency from the rule helpers back to the concrete
constructed-type implementation.

`TryGetEquivalentTypeParameterSubstitution` returns null on failure. Its output
is explicitly nullable and annotated `NotNullWhen(true)` in both compiler
sources. C# callers can use that annotation for flow analysis; Raven currently
requires explicit null checks/captures rather than consuming this annotation as
null-flow evidence. Substitution preserves unchanged object identity and retains
the existing nominal tuple when its replacement storage cannot be constructed.

### Callable substitution providers

`StructuralFunctionSubstitution` combines callable identity facts with a
substitution operation. Constructed named types and methods supply their type
mapping through this internal contract; the callable implementation owns
reconstruction of its signature and Invoke method. Their parameter projections
consume `IStructuralFunctionIdentity` rather than a concrete source-backed
callable class. The existing StructuralFunctionTypeSymbol implements the
contract without changing its constructor or reconstruction behavior.

FunctionReturnTypeSymbolImplementation also consumes callable identity. An
unresolved operand preserves the projection when unchanged or creates a new
projection when replaced; a resolved callable supplies its return type, with
void mapped to the projection's supplied unit type. These are shared compiler
rules for the neoCLR callable feature, not evidence of native execution.

### Constructed types and member projections

The Raven implementation now includes constructed named types and methods,
substituted fields, properties, events, methods, parameters and method type
parameters, alongside the previously ported named-type parameter wrapper.
These retain the C# substitution and ownership rules, including containing-type
maps, nested reanchoring, explicit interface projections and unchanged identity.

Member caching still consults declaration-provider state: stable declarations
reuse their projections, while mutable union and union-case declarations expose
updated members. Callable reconstruction uses StructuralFunctionSubstitution;
the source-backed callable implementation remains a later porting dependency.
These shared symbol rules introduce no new target policy.

### Source-method return attributes

SourceMethodAttributeFacts selects declaration-level return targets followed by
return-clause attributes for methods, functions and explicitly typed lambdas.
It resolves current syntax and binds through SourceDeclarationServices, leaving
Compilation/Binder access in the service implementation. Usage validation shares
one duplicate set across declarations; missing services, unresolved declarations,
macros and failed attribute bindings retain their existing skip behavior.
SourceMethodSymbol still owns the lazy return-attribute cache. The helper has
matching C# and Raven implementations and adds no target-specific rules.

### Source named-type declaration services

SourceTypeDeclarationServices extends the existing source declaration contract
with declaration completion, source special-type classification and configured
array-shape resolution. Compilation owns these operations and their existing
target/runtime configuration. SourceNamedTypeSymbol consumes the contract for
primary-constructor completion, provisional interface caching and array
projection, with no direct Compilation dependency. Missing services keep the
existing absent-projection behavior. Its explicit base-type constructor accepts
null, matching root and interface declarations and its nullable BaseType.

SourceMethodDeclarationIdentity exposes whether a source method is a signature
placeholder. Member containers use this fact to replace a placeholder with the
bound method without depending on the concrete SourceMethodSymbol class. Both
contracts have matching Raven declarations. Source named types now implement
these contracts in both codebases; source methods remain to be translated.

### Explicit property identity

Property duplicate detection includes the qualified metadata name. An ordinary
property and an explicit interface property with the same simple name remain
separate symbols, as do properties implementing different interfaces. Existing
partial-property merging and duplicate checks for the same qualified identity
remain in place. This is shared binding behavior, independent of runtime layout.

### Source named types in the maintained compiler implementations

SourceNamedTypeSymbol and its array-provider partial are translated in full.
Member insertion retains declaration identity, signature-placeholder replacement
and source/generated Main separation. SynthesizedEntryPointMethod identifies
the generated entry point without making member containers depend on its
concrete source-method subclass. It exposes the existing executable-code flag
and optional async implementation; it adds no entry-point semantics.

The entry-point name constant is shared through an EntryPointSignature.Name
partial in each language; the remaining signature logic is not yet ported.
Synthesized union helper names are also retained in Raven. Generated named-type
visitor partials remain owned by BoundNodeGenerator, selected in the port project.

The port preserves provisional and completed interface-cache behavior, generic
construction, nullable base types, record/deconstruction property lists, closed
hierarchy metadata and configured array-shape projections. Private setters use
Raven val properties with explicit private setters, and nullable cache getters
separate assignment from their result. No target selection or mapping changes.

### Async-iterator cancellation selection

AsyncIteratorCancellationUtilities is maintained in both compiler languages.
Canonical CancellationToken lookup uses AttributeValidationServices, allowing
source methods and synthesized iterators to share the helper without depending
on Compilation. Candidate order, the exactly-one selection rule, async-enumerable
eligibility and missing-attribute warnings retain their existing behavior.
Attribute recognition first inspects bound metadata, then the existing syntax
fallback used during declaration binding. Async enumerable recognition uses
the named definition and exact metadata namespace. Namespace traversal explicitly
annotates its nullable parent in both implementations. No cancellation runtime
or target policy changes are introduced.

### State-machine synthesis services

Async and iterator type synthesis consumes `StateMachineServices` for canonical
type lookup, error/array/pointer construction, heap allocation policy and async
exception capture. `Compilation` implements this internal contract and retains
ownership of the configured options and type factories. Both maintained languages
declare the contract and implement synthesized async and iterator types alongside
source methods and lambdas.

Separate C# compatibility partials retain the original Compilation constructors
and Compilation property for unported lowering/codegen consumers. That property
is valid only for Compilation-backed instances. Core synthesis uses Services and
is tested with an independent provider; new shared synthesis code must not use
the compatibility property. These are internal APIs, not new analyzer APIs.

### Explicit member lookup during forwarding

Unqualified lexical and implicit-instance lookup exclude explicit interface
implementations using the same identity predicate as qualified class-member
lookup. This prevents an explicit getter forwarding to a same-named ordinary
property from binding recursively to itself. GetMembers still exposes both
symbols; filtering belongs to lookup, not declaration storage. Interface-typed
lookup continues to expose the interface contract. These are shared .NET and
neoCLR binding semantics; native execution is not implied.

### Source-method and lambda port contracts

SourceMethodSymbol and SourceLambdaSymbol retain mutable binder-owned signature,
async/iterator state and closure/capture facts. SourceMethodDeclarationServices
keeps configured terminal-call policy in Compilation; source attribute creation
uses existing declaration services for canonical lookup. Source union/case tests
require both source-named identity and the union/case interface, preserving the
source-versus-imported distinction without depending on concrete union classes.

Local-function capture snapshots use explicit Volatile.Read/Write in both
implementations, preserving the acquire/release behavior of the previous private
C# volatile field. The dependency graph remains lazy so forward and recursive
calls observe bound callees. Cache results are returned explicitly after Raven
assignment statements. Private setters and intentionally absent references remain
annotated; ordinary method parameters retain their names and use mutable locals
when normalization requires reassignment.

ConstructedMembers, BuilderMembers and TypeParameterMapping are readonly record
structs in both sources. Their existing constructor signatures, stored properties
and validation remain intact; typed equality and operators make their value
semantics explicit. C# Compilation compatibility partials remain outside the Raven
state-machine implementations for unported lowering/codegen callers.


### Source union declarations in both compiler sources

SourceUnionSymbol, SourceUnionCaseTypeSymbol and
SynthesizedUnionCompanionTypeSymbol retain reference identity in the Raven port.
They preserve staged binder-owned members, explicit and inferred content
nullability, case parameter mutability and projected union type parameters.
Nongeneric unions own their metadata cases directly; generic unions cache one
nongeneric static companion. This representation describes the existing CLI
symbol model, not a permanent native neoCLR layout requirement.

The discriminator and primary payload references retain their existing staged
initialization contract: declaration binding installs them before consumers read
them. Their `null!` initializers do not introduce nullable public symbol APIs.
Named-type virtual extension points remain virtual in both implementations.


### Namespace traversal in both compiler sources

NamespaceSymbolExtensions preserves two different traversal contracts. Member
traversal recursively enters namespaces but yields only immediate members of
each encountered named type. Type traversal recursively enters nested types,
using INestedTypeDiscovery when available so metadata providers need not load
unrelated signatures. Both enumerations remain lazy and preserve discovery
order. Their nullable namespace receivers explicitly model the existing empty
result for null input. AsSourceNamespace similarly accepts null and selects the
first source namespace from a merged namespace.

The Raven implementation uses explicit nullable captures and native iterator
syntax (`yield` and `return`), preserving the C# observable behavior. These
helpers make no target-runtime choices.


### Expression-bodied indexer overrides

An indexer expression body supplies a getter when binding an override. Its
SourceMethodSymbol records the resolved OverriddenMethod, matching accessor-block
indexers and ordinary properties. GetDeclaredSymbol and type member enumeration
expose the same getter with IsOverride and IsVirtual set, and CLI emission reuses
the base slot. Shared binding applies this rule for either target selection;
modern .NET runtime tests verify dispatch independently of the symbol assertions.


### Closure-frame construction in both compiler sources

ClosureFrameSymbolFactory resolves the canonical object base through the owner's
SourceDeclarationServiceProvider when present; imported assemblies retain their
metadata lookup path. The factory no longer requires SourceAssemblySymbol's
concrete Compilation compatibility property. Both sources preserve private closed
frame identity, sanitized metadata names, declaration locations and cloned generic
parameter ownership, constraints and source references. Constraint arrays are
read once per parameter. Missing assembly/base-type resolution and a missing
containing symbol produce explicit InvalidOperationException failures in both
sources; required owners remain non-null inputs. Runtime representation remains
target-owned.


### Source macro implementation-type construction

SynthesizedMacroDefinitionTypeSymbol uses SourceDeclarationServices to resolve
the canonical object base in both sources. It remains an implicitly declared,
closed instance type and does not register itself as a normal namespace member.
Its name uses MacroNaming.GetImplementationTypeName; generic parameters retain
the normal SourceNamedTypeSymbol metadata arity behavior. MacroNaming matches
declared names ordinally, with implementation suffix matching enabled only when
the caller requests it. This slice does not change macro resolution precedence
or target availability. SourceMacroSymbol and its classification dependencies
remain subsequent porting work.


### Macro value-object foundations

MacroExpansionDiagnostic and Macros.ExpressionSyntax<T> are sealed record classes
in both maintained compiler sources. Their constructors and getter-only stored
properties remain unchanged. Diagnostics retain optional Location/Code and reject
missing or whitespace messages; each severity factory preserves all payload fields.
Diagnostic equality compares severity, message, location and code. Typed expression
facades compare their authored syntax and bound type within the same closed generic
facade type, using those objects' existing equality semantics rather than comparing
rendered source text or re-binding expressions. This intentionally replaces wrapper
reference equality with explicit value equality and typed equality operators.

IMacroTokenStream is ported without renaming or API changes: PeekToken retains its
optional zero offset, ReadToken returns SyntaxToken, and IsEndOfFile is a getter.
These types precede the full macro context/classification port; no context behavior
is replaced by a stub or reduced classification implementation.


### Macro contexts and authored origins

`MacroContext` has matching C# and Raven implementations: deterministic unique
names scan the invocation document, reported diagnostics are returned as immutable
snapshots, and required-syntax failures prefer an authored origin over generated
syntax locations. `MacroSyntaxOrigin` resolves documents through
`SourceDeclarationServices.SyntaxTrees`, preserving the existing path and span
checks without requiring the concrete Compilation class. Failed source-tree
lookups explicitly return a nullable out value, annotated `NotNullWhen(true)`.

`MacroSyntaxParseResult<TSyntax>` is a sealed record class in both sources. This
is a breaking equality change from reference identity to stored-field equality.
Its syntax, body-relative span, consumed offset and immutable diagnostics retain
their existing member types and getter-only shape. Equality uses each member's
existing equality semantics, including ImmutableArray backing-storage equality;
it does not perform structural syntax or diagnostic-sequence comparison. Default
diagnostic arrays are normalized to Empty before storage. `MacroExpansionSourceMap`
retains readonly record-struct semantics.

Context subclasses and source-macro classification remain subsequent porting work.
No macro precedence, language syntax or target availability changes in this slice.


### Macro lexical inputs

`MacroTokenStreamContext` and `MacroKeyword` are sealed record classes in both
compiler sources. Their constructors, validation and getter-only properties are
unchanged; equality now compares stored fields. Context equality includes body
text/span, ParseOptions using its existing equality semantics, and cancellation
token. Keyword equality includes spelling, raw kind and classification. This is
an intentional breaking API equality change, not a change to lexical matching.

`IMacroTokenStreamProvider` and `IMacroKeywordProvider` retain their contracts.
`RavenMacroTokenStream` retains cursor lookahead, relative token positions, ordinal
keyword matching and cancellation checks, including when tokens are buffered.
Keyword remapping changes raw kind while preserving Raven's underlying token kind
and authored spelling. Duplicate keyword spellings and negative offsets retain
their argument validation. The cursor remains a stateful identity object.


### Macro invocation and file-input contracts

FreestandingMacroInvocation has matching readonly record-struct implementations.
Expression, member and declaration syntax preserve their authored node, name and
carrier identities; argument, expression-header, declaration-header and token-tree
projections retain their existing nullability. Unsupported nodes produce a false
TryCreate result and a default value, whose TryGetMacroName returns false and an
empty name.

MacroFileDependency, MacroFileReadResult and MacroFileReadStatus retain their value
semantics in both sources. File observations record path, existence, length and UTC
write ticks. MacroFileReader resolves relative paths from the invocation document,
falls back to the current directory when no usable source path exists, records
resolved missing files, and preserves read failures as result values. Invalid
paths fail before a dependency is recorded; null path arguments retain their
ArgumentNullException contract. These are compiler-host file operations, not a
claim of native neoCLR filesystem support.


### Qualified interface names during recursive declaration binding

Qualified type lookup resolves an available namespace chain before probing the
left-hand side as a nested type. This applies to multi-segment namespace qualifiers
as well as a single namespace identifier. It avoids re-entering member binding
while a recursive base list is incomplete: a base-class signature may refer back
to a derived partial class whose interface appears in another partial declaration.
Ordinary and early semantic queries must agree on the source interface identity,
including when an older bootstrap assembly contains the same metadata name.

This is shared binder behavior. Regression coverage includes declaration order,
qualified/unqualified spelling, early queries, .NET interface dispatch and
neoCLR-selected semantic analysis. It does not establish native neoCLR execution.


### Macro fragment and editor payloads

`MacroFragmentLocal`, `MacroFragmentRegion`, `MacroFragmentSemanticInfo`,
`MacroFragmentInferredTypeAnnotation`, `MacroEmbeddedLanguageProjection` and
`MacroTokenInfo` are sealed record classes in both sources. Their internal
constructors, getter-only stored properties and nullable fields retain their
existing shape. This intentionally changes equality from object identity to
stored-field equality. Members retain their existing equality semantics: syntax
is not compared structurally, symbols use their own equality contracts, and
ImmutableArray equality compares backing storage rather than element sequences.
Default region-local arrays normalize to Empty before storage. Token raw kind and
text remain projections of the stored token; authored and body-relative spans
remain distinct. MacroFragmentKind and MacroTokenClassification retain enum values.
These shared API contracts do not change target availability or macro syntax.


### Syntax constant evaluation

The C# and Raven ConstantValueEvaluator implementations share syntax-only literal,
unary, logical short-circuit and equality evaluation, invariant external parsing,
and range-checked conversions. Alias, literal, nullable and enum wrappers retain
their existing normalization rules. Unsupported expressions return false; this
helper does not replace bound constant folding. A failed conversion returns a null
output. Floating-point conversion to decimal catches OverflowException locally,
so NaN, infinity and out-of-range finite values follow the failure path instead
of throwing out of binding. Target selection does not alter these shared rules.


### Macro argument semantic services

MacroArgument retains its public ArgumentSyntax/ExpressionSyntax constructors
accepting SemanticModel. The C# compatibility partial adapts that model to the
internal MacroArgumentServices contract: special-type lookup, authored expression
typing, runtime constraint resolution and conversion classification. The adapter
uses the original SemanticModel and Compilation operations; it does not cache or
substitute semantic answers. MacroParameterBinder requests its typed-expression
constraints and conversions through the argument's services instead of reaching
through the argument to Compilation.

The shared C#/Raven core stores authored syntax/name and two independent Lazy
values: syntax-only constants and the expression's semantic type. Construction
performs no semantic queries. Lazy caches successful, null and exceptional results
with its standard .NET behavior. MacroArgument remains an identity class, not a
record, because it owns lazy state. The private chaining constructor explicitly
accepts nullable syntax/expression inputs and validates before storage. Public
null-validation names and ordering remain unchanged.

The service contract and constructors are internal. The Raven core is translated;
the SemanticModel adapter partial remains C# until that host is ported. This is a
port dependency boundary, not a replacement public API or a completed self-host.
No target-specific semantic mapping moved into the argument implementation.


### Sequence element inference services

The internal SequenceTypeServices contract supplies the target's character type
and canonical synchronous/asynchronous sequence definitions. Compilation adapts
its existing special-type and runtime iteration selections. SequenceTypeUtilities
is translated in full and uses symbol identity rather than name resemblance.
Arrays and strings do not request interface definitions; named inputs retain
self-before-interfaces and first-match ordering. The Compilation adapter remains
part of the C# semantic host until that host is ported.


### Macro fragment cursor ownership

MacroTokenStream is translated in full. Its internal constructor accepts
MacroFragmentParser and IMacroTokenStream; its public API remains unchanged.
The parser contract contains the existing expression, statement, type, pattern
and member-declaration operations. TokenTreeMacroContext implements it explicitly
by forwarding to its existing fragment parsers. The wrapper passes itself as the
cursor, preserving context-owned advancement and returned parse-result identity;
it does not perform a second parse or consume additional tokens. Peek, read and
end-of-file behavior remain owned by the inner stream. Neither the parser contract
nor a new public constructor is exposed to macro authors.


### Implemented-interface visibility

A concrete class, struct or record may expose a less-visible interface through
its implemented-interface metadata, following C#. This does not make that interface
accessible by name to external source code. Base classes and inherited interfaces
of an interface retain their visibility requirements. This rule is owned by shared
declaration binding and does not depend on the selected runtime representation.


### PE namespace-container classification

PENamedTypeSymbol retains independent classification state for the broad language
namespace-member marker and the exact CLI runtime marker. Positive matches and
complete negative scans are cached per symbol. Recovery from ArgumentException
while obtaining attributes, or an unresolved attribute type name, remains
retryable; recovery must not be cached as absence. Each classification preserves
its own early positive return, so querying one marker does not inspect later
attributes merely to populate the other cache. General custom-attribute queries
and deferred safe enumeration retain their existing behavior. This internal
optimization does not change target policy or introduce a public cache API.


### PE assembly metadata lookup

PEAssemblySymbol searches modules in their current order and returns the first
NamedTypeSymbol. Namespace results and misses do not terminate the search; an
empty module set returns null without requesting a global namespace. Replacing
modules takes effect on the next query. Both implementations use a direct loop,
avoiding a capturing iterator pipeline without adding a result cache or changing
metadata forwarding, recovery or symbol identity.


### Available declaration lookup

The compilation-owned syntax declaration index is built lazily once per immutable
compilation snapshot. It records the first declaration for each ordinal name and
arity in syntax-tree/traversal order, including nested declarations. It does not
bind declarations or populate declared-symbol state. Concurrent callers see only
the complete index; new snapshots build their own index. Missing names do not add
cache entries or trigger another syntax-tree walk. This remains an internal detail
of semantic queries, not a public cache API or target-specific policy.


### Lexical values and imported enum constants

Expected enum types do not override a resolved local or parameter with a same-named
imported enum field. GetSymbolInfo, local/parameter reference operations and emitted
value access must agree, whether diagnostics bind the body before or after a query.
This precedence belongs to shared identifier binding; explicit enum member access
and enum disambiguation among imported members retain their existing behavior.

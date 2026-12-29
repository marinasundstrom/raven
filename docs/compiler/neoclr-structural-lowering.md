# Structural type lowering for neoCLR

## Structural target defaults (2026-10-15)

`CompilationOptions.NeoCLR` now selects structural union, intersection and tuple
binding and native emission without feature switches. The `WithStructuralCompositions`
and `WithStructuralTuples` metadata options, experimental call/tuple emission options,
`--structural-tuples` driver switch and `RavenNeoClrStructuralCompositions` /
`RavenNeoClrStructuralTuples` project switches have been removed. Delete these
settings from callers; native metadata output uses NEOX. Ordinary .NET target
contracts and declared nominal unions are unchanged. Native reader profile cleanup
and nominal neoCLR `System.Union` / `System.Tuple` carrier retirement remain separate
integration work; this entry does not claim that the branches have merged.

Validation: 50 focused structural symbol, constraint and portable-pattern tests pass.
A fresh mixed union consumer against the v4 bundle returns 42 in interpreter,
macOS ARM64 AOT and managed JIT with zero arena allocation. Existing native storage
and generic-support limitations still apply. Dated opt-in descriptions below record
historical stages, not the current compiler configuration.


This describes the development branches `codex/neoclr-union-intersection` in Raven
and `codex/structural-union-intersection` in neoCLR, as inspected on 2026-10-15.
It is a compiler-to-runtime mapping, not a claim that every form is qualified for
JIT/AOT or available on main. See [the bridge record](neoclr-cli-bridge.md) for
consumer evidence and [Runtime Contracts](runtime-contracts.md) for target setup.

## Source types and metadata

| Raven type | Compiler representation | Native metadata |
| --- | --- | --- |
| `A \| B` | `StructuralUnionTypeSymbol`, constituent types | Union signature containing the constituent signatures |
| `A & B` | `IntersectionTypeSymbol`, constituent types | Intersection signature containing the bound signatures |
| Named tuple elements | `TupleTypeSymbol`, ordered `TupleElements` | Tuple signature with ordered element types and names |
| Nominal generic containing a composition | Nominal constructed type with a structural argument | Generic instantiation whose argument is the structural signature |

A structural union or tuple has value semantics without a nominal base class.
Metadata describes its type directly; Raven does not emit a new nominal type
for each combination. Runtime storage is a separate decision. Tuple names survive
native metadata and reflection but do not affect positional type compatibility.
Native tuple symbols have no `UnderlyingTupleType`; their elements are not carrier
generic arguments. Named union declarations remain nominal and keep their case
contracts. An error alternative such as HttpError can itself be a nominal union.

`MetadataImportOptions.WithStructuralCompositions()` selects native structural
binding; `WithStructuralTuples()` selects native tuples. Emission also checks the
matching `NeoClrEmitOptions` capabilities, including `AllowExperimentalCompositionCalls`,
`AllowExperimentalIntersectionCalls` and `AllowExperimentalTuples`. These are
explicit target contracts, not automatic changes to ordinary .NET compilation.

`Int32Emitter.ImportExternalType` creates composition signatures with
`CreateExperimentalReferenceComposition` and tuple signatures with
`CreateExperimentalTuple`. The historical “Reference” name of that host API does
not make the union a reference type. `NeoClrTypeMapper` recursively maps generic
arguments. Imported structural signatures are resolved through native metadata
rather than reconstructed from a nominal System.Union declaration.

For `Task<Response<T> | HttpError | JsonError>`, Task and Response retain nominal
identity, while Task's argument is a union signature. T retains its owner/method
scope inside Response. This does not imply support for a bare `T | Error` or every
open constraint. Those remain separate qualification boundaries.

## Patterns over structural unions

A type pattern tests the **active payload's runtime type**, not a numbered case
on a generated union carrier. Reference alternatives use nominal assignability:
implementing an interface must be explicit. Several patterns can match the same
object when alternatives overlap, so arm order and guards matter. The union's
normalized alternative order is not the match-arm order.

The shared match lowerer evaluates the subject into a temporary, then considers
arms in source order. Pattern tests bind variables on success; the guard runs
after binding. A failed test or false guard proceeds to the next arm. A match
expression converts the selected arm result to its result type, stores it in a
result temporary and branches to the join. Abrupt arms retain their control flow.
The compiler's exhaustiveness analysis is separate from these runtime tests; a
runtime fallback remains in the shared lowering.

For a reference declaration pattern with a binding, `PatternValue` emits this
sequence (schematic native instructions, not a standalone Raven sample):

```text
stloc subject
ldloc subject
isinst Response
ref.isnull
ldc.bool false
ceq
brfalse next_arm
ldloc subject
castclass Response
stloc response_binding
... guard, then arm body ...
```

`TypeTest` is the `isinst`/null-test/false-equality sequence. It produces a Boolean;
a failed pattern does not perform the subsequent checked extraction. A successful
reference extraction preserves the payload object's identity. A cast written by
the developer without a preceding successful test may fail instead of selecting
another arm.

A value declaration pattern uses the same test, followed by exact unboxing:

```text
ldloc subject
isinst Int32
ref.isnull
ldc.bool false
ceq
brfalse next_arm
ldloc subject
unbox.any Int32
stloc int_binding
```

This distinguishes Int32 from Int64 even if their numerical values are equal.
A reference property pattern first tests and casts its receiver, then invokes its
property getters and recursively tests those values. A null constant uses
`ref.isnull`; discard consumes the subject without extraction. Negation without
bindings reverses the success/failure branch. Other patterns still depend on the
portable backend's explicit admission rules; support must not be inferred merely
because the frontend accepts a pattern.

Nominal union case patterns take a different path: the bound case/member pattern
supplies a `TryGetMethod`, which the portable lowerer calls before binding or
recursively matching its payload. Structural reference/value declaration patterns
above do not use those helpers. Matching a nominal case inside a structural
alternative therefore has both an outer type-selection problem and the nominal
case contract; qualification of one does not establish every nested combination.

### Pattern qualification boundary

Reference-only native unions have focused AOT/interpreter tests for membership,
checked extraction and interface conformance. Scalar-only native unions now lower
`isinst Int32`, `isinst Int64` and `isinst Boolean` followed immediately by
`ref.isnull` using their inline discriminator. The result is an internal test token,
not an allocated Object view. Nominal Object queries retain their boxed-query path.

The runtime instruction sequence emitted above is checked against the interpreter
for each active alternative and default null, including false Boolean payloads,
exact extraction and mismatches. A [fresh Raven-produced consumer](https://github.com/marinasundstrom/neoCLR/tree/codex/structural-union-intersection/docs/experiments/native-structural-types/scalar-pattern-project)
also passes six guarded/fallback-arm checks and a match-result join in the
interpreter and macOS ARM64 AOT, with no allocator imports or arena use. It uses
the recorded v3 library bundle. An artifact-only library consumer also passes
union returns and parameters with reordered source alternatives, with the same
zero-arena result. Broader application/JIT/collector coverage still needs qualification. A test subject must currently be
an immediate union local/argument load or union cast. Escaping or duplicating the
`isinst` result and compound-union test targets remain gated. Mixed scalar/nominal
reference unions now have bounded runtime AOT tests using separate numeric and
traced reference slots. A fresh Raven `int | long | bool | Response` consumer also
passes seven scalar/reference pattern inputs in interpreter and AOT, using 16
arena bytes only for the explicit Response allocation. An artifact-only imported mixed consumer also passes returns, reordered union
parameters and imported Response property access with the same allocation.
An imported Response<int> variant also preserves its stored generic field value
through those calls, with a distinct reference-arm result and the same 16-byte
object allocation. Bare generic alternatives and broader application coverage
remain open.
Object views requiring scalar boxing, intrinsic String and nominal-value
alternatives remain gated.
Do not infer complete Raven match support from these bounded runtime tests.

## Conversions and physical storage

| Operation | Raven portable instruction | Native operation |
| --- | --- | --- |
| Reference conversion | `ReferenceConvert` | `castclass` with the native target signature |
| Value admission to a union | `BoxToObject`, then `ReferenceConvert` | `box T`, then `castclass union<...>` |
| Value extraction | `UnboxAny` | `unbox.any T` |
| Runtime type test | `TypeTest` | `isinst T`, null test, Boolean inversion |
| Tuple construction | `NewTuple` | Native tuple construction |
| Tuple element read/write | `LoadTupleElement` / `StoreTupleElement` | Typed positional element operations |

The interpreter currently uses boxed value payloads for the source conversion
sequence. Native reference-only unions copy one payload-reference slot without a
carrier. The scalar-only backend work uses a tag plus numeric payload and removes
an exact adjacent box/cast allocation for Int32, Int64 and Boolean. Ordinary
Object boxing is unchanged. These representations do not define a public ABI.
Bounded mixed scalar/nominal-reference unions now add a separate reference slot
alongside the tag and numeric payload; scalar injection clears it. Only that slot
is traced. This spends an extra slot to keep numeric bits out of reference tracing.
Closed nominal value-record unions now have bounded native tests using disjoint
inline payload regions and an exact nominal discriminator. The adjacent box/cast
pair copies fields and clears inactive regions; unbox.any checks identity before
extracting a snapshot. Embedded references keep their identity and tracing.
This sums alternative sizes (up to 256 lanes), trading space/copy cost for
unambiguous reference tracing. A fresh artifact-only Raven struct consumer now passes seven union-call/pattern
cases, including preserved Int32/Int64 fields and reordered alternatives, with
no native imports or arena allocation. Native backend tests also admit records mixed with direct nominal reference
alternatives. One reference region stores the admitted object; reference tests
and casts inspect actual nominal conformance, including overlapping interfaces.
Inactive regions stay zero. A fresh artifact-only Raven consumer also passes eight scalar/record/reference
inputs through imported reordered signatures and typed patterns. It preserves
Response struct fields and HttpError class properties with only the explicit
HttpError allocation (16 bytes). It uses the retained v3 bundle; whole-union
boxing, managed JIT/GC and throughput qualification remain open.
A fresh nine-input imported consumer additionally combines Response<int> and
Response<long> value records with scalars and HttpError. Their two-field layouts
remain distinct constructed types; guards read correctly substituted fields.
Interpreter/AOT agree (42), with only the explicit HttpError allocation (16 bytes).
This required fixing general pattern reachability to retain complete type identity,
selectively carried from main-based commit f7a4bc5a4. It does not qualify all open
generic execution. A further ten-input consumer qualifies Response<Cell> beside
the numeric records and HttpError: copying the value record preserves shared
mutation of the embedded Cell. Interpreter/AOT agree with exactly the two explicit
object allocations (32 bytes). The arena host does not qualify collector behavior.

Intersections are views satisfying every nominal bound; they introduce no trait
implementation or generated members. Native bounded views occupy one reference
slot. Classes closed to extension in the .NET sense are rejected as bounds;
Raven sealed hierarchies are a separate concept. Constraints retain structural
signatures in native metadata; they are not flattened into invented nominal types.

Native tuples use ordered inline storage, including nested copies and element
addresses. Their element names are metadata, not TupleElementNames attributes.
Arrays and function types have their own mappings and admission limits; neither
is implemented by inventing a structural union carrier.

The portable planner resolves both field and member accesses against the
ordered tuple elements by metadata name. If the receiver has no matching
position, planning fails at the access site. A nested write requires a
mutable local root. The planner evaluates the right-hand side once, reloads
the current root, then rebuilds the nested tuples from the updated leaf
outward. This preserves sibling changes made during evaluation. These checks
precede backend emission and do not change the native metadata format.

See also neoCLR’s [structural runtime operations](https://github.com/marinasundstrom/neoCLR/blob/codex/structural-union-intersection/docs/structural-runtime-operations.md) for callable binding/invocation and the runtime instruction contracts.

## Implementation and evidence map

- [Match lowering](../../src/Raven.CodeAnalysis/BoundTree/Lowering/Lowerer.MatchExpression.cs): subject/result temporaries, guards, arm ordering and joins.
- [Portable lowering](../../src/Raven.CodeAnalysis/CodeGen/Portable/LinearMethodBody.cs): `PatternValue`, `UsesReferenceStorage`, conversions and tuple operations. `UsesReferenceStorage` describes today's operation path, not semantic reference-type identity.
- [Native instruction emission](../../src/Raven.CodeAnalysis.NeoClr/NeoClrLinearMethodBuilder.cs): exact `TypeTest`, boxing, casting and tuple mappings.
- [Native signature emission](../../src/Raven.CodeAnalysis.NeoClr/Int32Emitter.cs) and [type mapper](../../src/Raven.CodeAnalysis.NeoClr/NeoClrTypeMapper.cs): native composition signatures and generic nesting.
- [Structural union symbol tests](../../test/Raven.CodeAnalysis.Tests/Symbols/SourceStructuralUnionTests.cs) and [tuple binding tests](../../test/Raven.CodeAnalysis.Tests/Semantics/Functions/NeoClrTupleTypeTests.cs): frontend contracts, not full native execution evidence.
- [neoCLR native qualification](https://github.com/marinasundstrom/neoCLR/tree/codex/structural-union-intersection/docs/experiments/native-structural-types): runtime storage, AOT/JIT scope, reproducible tests and tuple measurements.

Ordinary .NET emission and the legacy CLI bridge retain their nominal encodings.
Do not infer their representation from this native document. Keep this map current
when a compiler instruction, metadata signature, pattern path or runtime storage
strategy changes; record validation separately from intended behavior.


### Native collection qualification

The neoCLR backend now has bounded AOT collector stress for unions containing
records with references, direct references and scalars. Published arguments,
locals and call operands/results preserve the live object through eighty temporary
array allocations in a small heap; normal/fault unwind removes the root chain and
permits complete reclamation. Both eager and paced nonmoving collection are tested
against interpreter results with native sanitizers. This changes no Raven emission,
metadata or Runtime Contract setting. The fresh imported Response<Cell> consumer also passes 32 invocations in each
eager/paced collection mode, reclaiming exactly 64 explicit objects per mode and
leaving empty roots/heaps after each return. JIT, async retention and broader
structural shapes remain open.

## Callable union runtime boundary — 2026-10-15

The paired neoCLR interpreter now accepts function alternatives in structural
union metadata. Exact checked narrowing preserves the callable target and bound
receiver, including interpreter collection across a union local. Runtime IL tests
cover this boundary; this does not yet qualify Raven source emission of callable
unions or native JIT lifetime. Runtime Contract configuration, compiler mapping
and CLI carriers are unchanged. Callable intersection bounds remain rejected;
ordinary nominal interface conformance stays explicit.

The paired runtime now also has bounded AOT callable-union storage: a tag and
separate traced callable slots, with exact injection/narrowing and no union carrier
allocation. Runtime IL tests exercise receiver retention, fault unwind and exact
allocations under eager/paced native collection. This does not yet qualify Raven
source emission, native Object widening, cross-layout conversions or JIT lifetime.

### Imported callable patterns (2026-10-15)

Typed callable patterns now use the existing type-test/checked-reference-conversion
path when the target explicitly advertises function-value support. A native callable
union test becomes an exact function-signature `isinst`, followed by narrowing and
ordinary callable invocation. The paired metadata builder imports nested function
signatures into consumer ownership and admits the function test target. No nominal
carrier is emitted. Ordinary .NET capability defaults and Runtime Contract settings
are unchanged. The artifact-only callable/int consumer passes interpreter/AOT and
32 entries per eager/paced collection mode with exact Cell/descriptor allocations;
78 focused planner/function-contract tests pass. The fresh v4 Runtime/Data/Networking/Web
bundle now also passes this consumer in AOT and managed JIT, with 32 invocations
per eager/paced collector policy, exact reclamation and cleanup before JIT code
release. Escaped callbacks and async retention remain unqualified. See neoCLR's `docs/experiments/native-structural-types/callable-import-project/README.md`.

### Native generic specialization boundary (2026-10-15)

The paired backend now recursively admits closed structural arguments through
nominal type and method specialization. Raven encoding and Runtime Contract
configuration are unchanged. Native scalar-union, tuple and intersection method
transport and nominal tuple-field storage have focused qualification; this is not
full generic Task support. A fresh v4 build of the direct Task union sample emits
successfully, then native compilation rejects a specialized array of unions in the
library graph. Arrays and direct union/intersection fields in value records remain
storage gates; interpreter success does not qualify those native operations.

The paired backend subsequently adds checked reserved arrays of admitted structural
elements. Existing `CheckedStorage.Reserve<T>` emission can use inline snapshots
without element boxing; no Runtime Contract or metadata encoding change is required.
Default allocation, element borrows and nominal Array<T> projections remain separate
native gates. Collection reuses the existing conservative record-array scan. This
bounded storage addition alone is not qualification of the full Task consumer.

Direct structural union/intersection fields in nominal value records are now admitted
by the paired runtime, native backend and experimental metadata builder/reader.
This aligns explicit fields with closed generic wrappers without changing Raven's
Runtime Contract configuration or native signature encoding. Record copies retain
value semantics and share embedded references. Static composition fields and borrowed
fields remain rejected; native Task application qualification remains separate.

Managed nominal value-record methods now admit structural signatures in the paired
runtime. The native specialization test returns tuple, union and intersection values
through ordinary borrowed instance receivers. No emission or Runtime Contract change
is needed. Union overload applicability and ambiguity remain general Raven frontend
work: implement and validate on main first, then carry to the neoCLR line.

### Fresh Task union native qualification (2026-10-15)

Both `Task<Response | HttpError | JsonError>` and
`Task<Response<int> | HttpError | JsonError>` now pass fresh Raven compilation,
interpreter execution, macOS ARM64 AOT and managed JIT against the rebuilt v4
class libraries. Each entry checks ten completed, queued and async-forwarded
alternative/identity paths and returns 42. For each consumer, eager and paced
collector policies each pass eight AOT entries with undefined/bounds sanitizers
and one managed JIT entry. The 64 KiB host checks task/socket scopes, roots and
heap cleanup before generated code release.

This closes the bounded Task delivery gate after structural generic arguments,
reserved arrays, record fields and managed record methods were admitted. It does
not qualify escaped callbacks, unrestricted open generics, other architectures,
exact allocation counts or union throughput. The JIT host is not sanitizer-built.
Runtime Contract configuration and native signature encoding are unchanged; no
CLI carrier replacement is introduced. Runtime/storage owns the newly admitted
operations; Raven continues emitting native structural signatures.

Reproducer and fingerprinted results live in neoCLR `docs/experiments/native-structural-types/verify-raven-task-unions.py` and the adjacent `task-unions-v4-results.json` / `generic-task-unions-v4-results.json`. Tested runtime: `eb3d73529`; compiler: `632f5efa5`.

### Structural overload lookup identity (2026-10-15)

Native structural union/intersection signatures now contribute recursively encoded,
order-independent constituent identities to method/property lookup keys. Structural
tuples contribute ordered element identities and ignore element names. Nested
compositions inside nominal generic arguments retain those distinctions. Previously
these signatures could share an empty nominal metadata name, causing lookup to
silently discard an overload before ranking. Incomparable union overloads now
remain candidates and report ambiguity in either declaration order; exact and
strict-subset overloads retain normal preference.

The semantic tests use native structural symbols with host reference assemblies;
they establish lookup/ranking, not native execution. Generic and tuple identity
checks cover reordered unions/intersections, distinct closed arguments and renamed
versus reordered tuple elements. Two inherited assertions were updated to the
established contract that a union is always a value, including reference variants.
This changes compiler lookup only: Runtime Contract configuration and emitted native
signature encoding are unchanged. Main's ordinary .NET carrier widening was fixed
independently in `41abd72ea` and deliberately carried in `a854f086e`.

### Exact native union widening (2026-10-15)

Native unions now widen when every source alternative occurs exactly in the target.
Raven emits an explicit structural conversion instead of treating union widening as
an implicit no-op. AOT/JIT preserve compatible layouts directly and otherwise
repack the tag and active payload into the destination's private layout. Numeric
bits remain separate from traced reference slots, inactive banks stay zero, and
inactive/default values remain inactive. No union carrier or box is allocated.
This does not add payload-transforming conversions or general checked narrowing;
unsupported alternative sets remain rejected before object emission.

Validation covers scalar-to-scalar/mixed/record-union layouts, reordered record
payloads and inactive values. Callable, mixed-reference and reference-only sources
also widen across allocating calls under eager/paced collection. The collector
fixtures reclaim exactly 656 allocations for callable cases and 648 for object
cases per policy (eight entries), entirely from the existing explicit objects and
pressure allocations. They add no allocation for widening.

A fresh Raven consumer checks exact-over-wider overload selection, scalar-to-record
union widening and record union widening/reordering. Interpreter, macOS ARM64 AOT
and managed JIT each return 42 with zero arena use. AOT has no native imports and
passes undefined/bounds sanitizers. JIT uses the required GC/stack host and checks
roots/heap cleanup before returning; its host is not sanitizer-built. No Runtime
Contract or metadata encoding change is introduced.

Evidence and executable reproducer live in neoCLR `docs/experiments/native-structural-types/widening-v4-results.json` and `verify-raven-union-widening.py`.

## Imported tuple method results (2026-10-15)

Native symbol-only member references map structural tuples before nominal owner
lookup, including tuples returned directly or nested in a closed generic result.
This allows the carrier-free `System.Range.GetOffsetAndLength` and
`TryGetOffsetAndLength` APIs to preserve ordered elements and native names across
assembly boundaries. The paired metadata host admits tuple-bearing method references
recursively and still rejects CLI projection of those shapes. Runtime Contract
selection remains `CompilationOptions.NeoCLR`, with no tuple switch.

The imported Range/Result consumer returns 42 in interpreter, macOS ARM64 AOT and
managed JIT with zero arena allocation; AOT undefined/bounds sanitizers pass.

## Integration into the neoCLR line (2026-10-15)

The structural experiment is integrated into `codex/source-object-metadata-resolution`,
Raven's neoCLR work line, independently of Raven main. The paired neoCLR main
removes nominal Union/Tuple runtime carriers. Use matching rebuilt artifacts;
Range's structural tuple results change metadata compatibility.

The integration includes default structural binding/emission and unified native
readers, with 50 focused compiler checks and native source/import/constraint probes.
Fresh direct and closed-generic Task union consumers pass interpreter, macOS ARM64
AOT and managed JIT with eager/paced collection against carrier-free libraries.
[Runtime qualification and remaining gaps](https://github.com/marinasundstrom/neoCLR/blob/main/docs/validation/structural-integration-20261015.md)
record the bounded support: bare generic alternatives and tuple alternatives inside
unions are still unsupported, and broader combinations/platforms are not qualified.

## Exhaustive alternative matches

Native structural unions expose their constituent types directly to match coverage
analysis. An unguarded type pattern for each alternative is exhaustive, including
when the value is extracted from a generic nominal case such as
`Result<T, HttpError | JsonError>.Error`. A guard that can fail does not establish
full coverage. Missing alternatives remain diagnostics, and public
`SemanticModel.GetMatchExhaustiveness` queries use the same evaluator.

This uses the existing alternative-coverage rules without reconstructing a nominal
carrier. No Runtime Contract setting, syntax, metadata signature or native emission
rule changes. Ordinary .NET nominal-union coverage is unchanged. Validation on
2026-10-17: 21 focused structural-symbol and nominal-pattern checks pass; the native
packaged HTTP JSON server compiles. The HTTP client also compiles with the repaired NeoCLR metadata library, which
recursively admits unions in authored method signatures. Interpreter client/server
execution passes. The corrected backend also preserves generic-union type metadata;
the unchanged client/server workflow passes JIT and AOT. Full editor
and release-package qualification remain separate from these semantic API checks.

Positional record structs on neoCLR can declare expression-bodied getters
and unary and binary operators alongside synthesized equality. A computed
getter adds no record component. The [record operator fixture](../../test/fixtures/neoclr/record-operators/README.md)
checks unary negation, addition, a getter and interpolated output on the
interpreter and JIT.

The native emitter accepts implemented static operators in extensions
when an operand matches the declared receiver. The
[receiver marker](neoclr-cli-bridge.md#native-extension-operator-receivers-2026-12-29)
preserves lookup across assembly boundaries. The native emitter still
rejects ordinary class primary constructors with NEOMETA001. This is
an emitter limitation. A class with an explicit constructor passes
the arithmetic check with either declared or extension operators.

For a generic call with a unique associated type binding, diagnostic RAV0481
names the type required by the receiver and the type supplied by the caller.
For example, if `Length::Unit` binds to `LengthUnit`, passing a `SpeedUnit`
to a parameter of type `T::Unit` reports both unit types.

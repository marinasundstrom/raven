**Array spreads (.NET only).** The list-backed array builder evaluates a
spread that needs an empty evaluation stack before loading the receiver for
`AddRange`. This lets an enumerator enter and leave its protected region
without dropping the list receiver. Ordinary array locals still pass directly
to `AddRange`.

**Type parameter construction.** The binder checks constructor eligibility
through `SemanticFacts.SatisfiesConstructorConstraint`. The target policy
in `TypeParameterActivation` selects the public static parameterless
`System.Activator.CreateInstance<T>()` from the .NET core assembly and
specializes it with the original type parameter. The semantic model
preserves the parameter as the result type. The bound invocation uses
the runtime helper. Missing activation support produces RAVT009.
The binder rejects an initializer with RAVT010 before generating the call.

**Structured display (.NET only).** The .NET emitter adds the optional
`Raven.Runtime.CompilerServices.IRavenStructuredDisplay` marker to records,
unions and their case types. It looks in metadata references first and
falls back to the compilation lookup so Raven.Core can define the marker
in source. If the resolved type is missing or is not an interface, the
emitter omits the marker. Adding a class to the interface list would
produce a type the CLR cannot load.

**Pattern type lookup.** A namespace can qualify a type in a pattern.
When the final name resolves to a namespace, the binder reports the
ordinary type lookup diagnostic (RAV0103) and continues with an error
type. Accessibility checking only runs on a resolved type.

**Freestanding macro queries.** Bind the replacement under its declared
result constraint before applying the caller's conversion. If a macro
promises `int` and expands to `default` in a `long` initializer,
`GetTypeInfo` reports `int` as `Type` and `long` as `ConvertedType`,
regardless of whether diagnostics ran first. Without a result constraint,
the same expansion uses the caller's `long` target. A statement expansion
has neither type. Querying the invocation preserves RAVM023 for a result
incompatible with the promised type.

**Type arguments in expressions.** Generic calls and static member
receivers check accessibility at each qualified type name before
construction. A missing namespace member reports RAV0234, a missing
nested type reports RAV0117, and inaccessible types report RAV0500.
A failed lookup stops resolution of that path. The binder preserves
the target's pointer, array and void-to-unit mappings. Fully supplied
constructor arguments reuse the type arguments bound during callee lookup.

**Block semantic queries.** Querying an expression body caches a block.
A block expression keeps its statements and disposal list. A single value
becomes an expression statement. Nested semantic queries suppress
diagnostics and restore the caller's locals, disposal order, statement
progress, narrowing facts, scope depth and pattern binding keyword on
exit, including cancellation. The bound-node cache survives the query.

**Expression binding scopes.** A block binder takes its execution lock
before changing either return permission. It holds the lock through
virtual dispatch and restores both permissions before releasing it,
including on cancellation. A nested target scope saves the previous
frame and restores it on disposal. An explicit null target hides any
outer target until that scope ends.

**Contextual type lookup.** A nested block inherits the active target
frame. A frame restricted to one syntax node masks outer frames for other
nodes. Interpreting a constructor argument uses the ordinary argument
mapper for labels and spreads. Positional calls check arity directly.
A parameter type becomes a hint only if viable constructors agree.
For an enumerable interface backed by an implicit array conversion, the
binder resolves the conversion before binding the elements and reuses it
when constructing the collection.

**Exception capture (.NET only).** The binder and semantic type queries use
the same lookup for `System.Exception` and `System.Result<T, E>`. The union
must provide a single payload constructor for each of `Ok` and `Failure`
(legacy `Error` is accepted). An unrelated in-scope `Result` cannot supply
the contract. Binding reports RAV1926 at the `try` keyword when lookup
fails. Postfix propagation still uses the configured propagation contract
and the nearest function's effective return type.

**Compile-time queries.** The binder resolves `nameof` in lexical scope
before considering type and macro names. The fallback that searches
`System` requires the entire chain to resolve. A bound name supplies
its string value to semantic constant queries. Portable lowering passes
that same value through the target's ordinary string constant path.
The receiver and member require no runtime access. The `typeof` result still
uses the configured runtime contract or the default system type, and
`sizeof` retains its integer result.

**Conversion binding.** A method group carries a placeholder type until
the binder resolves its callable target. Explicit casts select overloads
before propagating operand errors. A non-callable cast or an `as` test on
a method group reports RAV2201. The semantic model retains the cast target
or nullable test result for recovery. A null literal in a reference test
converts to the nullable result. Typed references still use the underlying
reference conversion.

For a method reference inside an explicit delegate cast, `GetSymbolInfo`
and `TryGetSymbolInfo` use the cast's delegate creation, including through
parentheses. The operand reports the selected constructed method and the
original candidates. An incompatible signature reports overload resolution
failure with no selected method. This holds before and after diagnostics.

**Completed async results (.NET only).** When lowering an async function
without an `await`, construct `ValueTask<T>` with its single `T` argument
after converting the payload. This selects the result constructor even
when `T` is itself a task. A bare return for `ValueTask<unit>` supplies
the unit value. The rewriter caches the selected constructor or
`Task.FromResult<T>` method for the function. Native neoCLR task handling
does not require a .NET `ValueTask<T>` constructor.

**Await binding.** On .NET and neoCLR, the binder checks the nearest
enclosing method, local function or lambda for both `await` and `await for`.
A synchronous function ends the search and produces RAV2700 even inside
an async function. For valid `await` expressions, the binder checks the
accessible awaiter pattern and any enabled cancellation protocol against
the compilation's runtime symbols. A void `GetResult` yields Raven `unit`.

**Tuple element conversions.** For matching tuple arity, the shared binder
checks each expression against its target element before constructing the
tuple. Integer constant conversions use the value of the expression.
Method groups use the slot's callable signature for overload resolution.
A non-callable target reports RAV2201 at the method reference. This applies
to .NET tuple storage and neoCLR structural tuples. Native neoCLR emission
currently reports NEOMETA001 for a function-valued element because the
native tuple metadata contract excludes that signature.

**Indexer lookup.** Both targets try instance indexers before extensions.
If neither group matches a read, the binder formats the visible signatures
from that lookup. A separate integer probe for an implicit from-end index
cannot replace the authored argument types in a failure diagnostic. The
lookup list belongs to one resolution. A successful result retains only
the selected indexer, arguments and any required offset members.

**Literal binding.** The compilation selects the special type and character
policy. The default .NET character represents one UTF-16 code unit. Scalar
mode rejects surrogate code units, and neoCLR accepts one well-formed
grapheme cluster. The shared binder uses the token's decoded payload and
checks the first text element's length without allocating a table of
grapheme boundaries. An unterminated character token without a value
binds as an error and retains the lexer diagnostic. Its raw spelling
does not become a string constant.

Ordinary literals use their intrinsic types. A null literal requests its
contextual type and records it only for an implicit conversion. An untyped
`default` still requires a target. Explicit default types go through type
resolution and accessibility checks.

**Synthesized constructors.** Default instance constructors and static
constructors supplied by the compiler report `IsImplicitlyDeclared` on
both targets. Their syntax references still locate the type declaration.
They have no documentation comment of their own. Explicit constructors
retain their declared comments. The runtime signatures are unchanged.

**Argument diagnostics.** On both targets, an existing diagnostic can
suppress a redundant overload error only when it is an error in the same
syntax tree and overlaps an argument expression. Bound argument errors
also count, including errors inside lambda returns. An inferred out
argument can still await its parameter type during overload resolution.
These checks run before emission and require no runtime support.

**Discarded lambda results.** Initial binding and overload replay both
preserve the type of the original expression for semantic queries. When
a value-producing body is converted to a completion-only callback, the
bound block evaluates it once and ends in a unit expression. The delegate
factory applies the target's result representation and parameter passing
modes. This includes .NET `Action` and neoCLR structural functions.

**Declaration maps (neoCLR Markdown output).** The compiler writes
[declaration lines](design/external-documentation-sidecars.md#declaration-lines-for-native-assemblies)
beside the image. Only module members can claim module function IDs.
Invalid maps are ignored. Neither the native image format nor the CLI
bridge changes.

**Local declaration order.** Both targets check the current declaration
before walking enclosing blocks. An earlier declarator owns its name in
subsequent initializers. An unresolved forward reference reports RAV0174
on the identifier. Symbol queries and diagnostics must agree regardless
of which runs first.

**Obsolete members.** On both targets, member binding recognizes the
metadata name `System.ObsoleteAttribute` after attribute resolution. An
unrelated short name cannot trigger RAV0505 or stop the search. Invalid
imported tuple signatures still take diagnostic precedence.

**Bottom type lookup.** Both compiler implementations ask the runtime
contract for the metadata name and assembly of `SpecialType.Never`. The
.NET default uses `Raven.Never` in `Raven.Core` even with a custom platform
core. neoCLR uses `System.Never` in the selected import core. The CLI bridge
selects `NeoCLR.CoreProbe`, and an unspecified import core falls back to
`System.Runtime`. When compiling the owner itself, lookup includes source
declarations. For consumers, a reference with a different assembly name
cannot supply the marker. Selecting a custom core for lookup does not
extend the public identity predicate below.

**Bottom type identity.** The public `NeverTypeFacts.IsNever(TypeSymbol?)`
extension recognizes the top-level, non-generic `Raven.Never` in
`Raven.Core` and `System.Never` in `System.Runtime`. It returns false for
null and for lookalikes in other assemblies. Use it to check the identity
of a declared receiver. Conversion alone cannot identify that receiver
because the bottom type converts to every type.

> **Extension member accessibility.** Declaration binding accepts public
> and internal visibility for extension methods, properties and events on
> both targets. Unsupported access modifiers produce RAV0332 at the token.
> File scope belongs to the extension declaration. Ordinary static classes
> with attributed extension methods retain their usual member visibility.

> **Explicit generic calls.** The binder tracks constraint rejection for
> each attempt to construct method candidates. Fully specified overload
> groups check constraints silently and report violations at the explicit
> type arguments only if none survive. For partial calls, including a
> leading-dot member with an expected type, the resolver receives the
> original definitions and infers the leading parameters from the call.
> A repeated query can report
> the same constraint diagnostic without adding a new entry to the diagnostic
> bag. In that case the binder suppresses the fallback missing-overload
> diagnostic. An arity mismatch alone still triggers the fallback. This
> decision is shared across targets and requires no runtime support.

> **Invocation dispatch.** When several containers contribute methods to a
> namespace, the bound call uses the selected overload’s containing type as
> its qualifier. A namespace function without a containing type needs no
> qualifier. If argument binding fails, the error node keeps the candidates
> from the original lookup, including methods from other providers. The
> delegate path retains its invoke signature. Neither behavior requires a
> change to the target runtime contract.

> **Unit property getters.** A property accessor that reads a unit value
> must return the same representation as the property, including a union
> payload. On .NET the caller consumes that value directly. Ordinary unit
> methods still use a void return. Portable signatures and linear bodies
> also require a value for the getter. A backend limited to primitive
> signatures declines this case when it cannot represent a stored unit.

> **Standalone union cases.** A case used as a value needs a constructor
> before lowering. Binding supplies a single unit payload by its special
> type or its identity under the compilation’s unit contract. Other missing
> payloads produce RAV1501. A direct invocation binds its own arguments.
> A qualified case directly naming a pattern tests the variant type.
> Binding leaves it unconstructed for pattern resolution, including in
> nested patterns over imported unions. This exception does not apply to
> ordinary value expressions inside a pattern.
> Member lookup keeps the expected union as the expression type so generic
> inference sees the carrier.

> **Union case construction.** The shared binder uses the constructor
> argument mapper to find the target type of a trailing field assignment.
> After selecting a generic carrier, it keeps a projected constructor only
> when its arguments convert implicitly. Otherwise it preserves the inferred
> carrier for conversion diagnostics. The runtime representation is unchanged.

> **Invocation operands.** When binding a known method or union case
> constructor, a named argument receives its target type from the same
> parameter lookup used for overload candidates. An extension receiver
> shifts positional arguments only. A declared `out` local can begin
> with an unknown type. When a parameter supplies the type, replace the
> placeholder once and reuse the typed local on subsequent binding.
> This is shared binding behavior and requires no runtime option.

> **Caller information.** For omitted arguments, select the highest-priority
> caller attribute once, retaining the first attribute on a tie. Use only a
> standard implicit conversion to the parameter type. A call node detached
> from its syntax tree has no source path and supplies an empty string for
> `CallerFilePath`. If no call node is available, retain the declared default
> for file, line and member information. For `CallerArgumentExpression`,
> prefer the mapped expression or extension receiver. An expanded parameter
> array uses the invocation text.

> **Constructor argument evaluation.** When a block or an expression that
> requires an empty evaluation stack forces argument evaluation into
> temporaries, leave null literals at the call site. This includes omitted
> optional arguments with a null default. Like a method call, the constructor
> supplies the destination type. Storing a bare null in an object local can
> produce invalid .NET code when the parameter expects a narrower reference
> type. Evaluate the remaining arguments once in their original order.

> **Async field tracing (.NET only).** With `AsyncInvestigation` enabled,
> trace reads, stores and addresses of synthesized state, builder and
> awaiter fields. Resolve the name from the defining field, including for
> constructed machines. Method-qualified labels use the originating
> async method. Pass labels as data to `Console.WriteLine` so step names
> can contain braces. For a store, retain the actual receiver or field
> address through the write. A static kickoff method can have no arguments.
> Tracing is disabled by default.

> **Conditional access on carriers (.NET only).** For `Optional<T>`
> and `Result<T, E>`, use the extractor selected by binding and close
> its output case over the receiver's type arguments. Evaluate the
> receiver once. Only the present branch evaluates the continuation.
> Construct cases using the destination carrier's constructors, and
> reuse a continuation result that already has the destination type.
> Keep mixed-error lowering and portable emission separate.

> **Propagation returns (.NET only).** A surviving `?` expression must
> evaluate its operand once with an empty evaluation stack. Store a
> failure in the method's return slot before leaving a protected region.
> Only the synthesized state machine's own `MoveNext` completes an async
> builder. A user method with the same name and fields returns normally.
> When exception handling is disabled, lower propagation before rewriting
> explicit scope exits so cleanup can see each return. The emitter cannot
> recover resources after that pass has removed them from the scope.

> **Stack allocation (.NET only).** Evaluate the count once. The CLI
> allocation instruction requires the byte count to be the only value on
> the evaluation stack. Preserve earlier arguments and operands in
> locals when needed. For `Span<T>` and `ReadOnlySpan<T>`, resolve the
> pointer/count constructor on the generic definition and map it to the
> constructed owner so that source-defined element types work before
> their runtime types are complete. Pointer allocations skip this step.

> **Tuple construction (.NET only).** If a later element can transfer
> control or enter a protected region, store the prefix through that
> element in typed locals. Reload it in source order before emitting the
> remaining elements. Ordinary tuples need no such locals. For wide
> tuples, construct the innermost `ValueTuple` first and then its
> enclosing `Rest` containers.

> **Binary operands (.NET only).** Evaluate operands once from left
> to right, including the offset in `offset + pointer`. A protected
> region for enumerator cleanup must start with an empty CLI evaluation
> stack. Save the converted left operand before entering such a region
> in the right operand, then reload both values in their original order.
> Short-circuit operators consume the left value before evaluating the right.

> **Allocation binding.** Array and stack allocation use the checked
> constant evaluator to reject negative counts. The CLI runtime contract
> recognizes the element type of `System.Span<T>` and `System.ReadOnlySpan<T>`
> for both binding and collection emission. For untargeted stack allocation
> it supplies `System.Span<T>` when available. The pointer fallback requires
> an unsafe context and follows the target's pointer element mapping.

> **Collection factory selection.** When a union has one viable
> collection target, the binder reuses the builder lookup for that
> exact type during the same literal binding. This includes a missing
> builder when the type supports construction and `Add`. Only accessible
> static factory methods participate in overload resolution.

> **Collection insertion.** For construction through `Add`, the binder
> checks that the implementation is concrete and its parameterless
> constructor is accessible. It selects an accessible instance method
> taking one argument for items or two for dictionary entries. The same
> method supplies the contextual types and the bound insertion symbol.
> The host supplies member lookup and access checks. Target contracts
> continue to supply default providers and specialized map construction.

> **Immutable dictionary factory (.NET only).** Binding and emission
> consult `UsesDictionaryFactory` for `ImmutableDictionary<TKey, TValue>`.
> Its accessible `Add` supplies the key and value types. The emitter
> fills a mutable dictionary and passes it to `CreateRange`, so the
> immutable target does not need an accessible parameterless constructor.

> **Enumerable collection targets.** For a nonempty item literal,
> try the factory and constructor with `Add` before the enumerable
> fallback. The fallback needs an element type and an implicit
> conversion from its array to the target. For a selected union member,
> reuse the array type and conversion together when the target is
> unchanged. Convert items and validate spreads before applying it.

> **Expanded collection builders (.NET only).** Ordinary literals normally
> bind to a factory call. For expanded `params` collections that reach
> emission without a factory call, use compiler symbols to discover the
> builder and specialize accessible static methods. This works while
> source element types are still being emitted. A `ReadOnlySpan<T>`
> parameter receives one span backed by the collected elements. A scalar
> `object` parameter must never consume the array of spread elements.

> **Collection literal receivers (.NET only).** A struct collection
> receives each instance `Add` through the address of the same local,
> including items read from spreads. Reference collections receive the
> object reference. An `Add` result that replaces the collection must
> update that local before the next item.

> **Sequence pattern binding.** Single elements use the input element type.
> String slices stay strings. For other collections, `PreservesSequenceSlice`
> selects which generic definitions retain their collection type. The default
> is an element array, including for neoCLR sequence captures. Fixed array
> inputs supply the segment length or the remaining width after fixed parts.
> The .NET contract preserves `List<T>`, `ImmutableList<T>` and
> `ImmutableArray<T>` to match their materialization support.

> **Sequence slices (.NET only).** The emitter materializes a list slice
> using `List<T>(IEnumerable<T>)`. Immutable list and immutable array
> slices use the corresponding `CreateRange<T>(IEnumerable<T>)` factory.
> Immutable list literals use the same lookup. Check the parameter type
> and element type before choosing a factory, since generic arity and
> parameter count alone cannot distinguish overloads.

> **Fields on class-constrained generic receivers (.NET only).** The CLI
> field instructions require an object reference when the declaring type
> is a class. For a receiver of type `T` constrained to that class, emit
> `box T` before reading, storing or taking the field address. This
> preserves reference identity. Value-type owners still use addressable
> storage. The portable receiver model does not expose this CLI encoding.

> **Token-tree fragment queries, 2026-12-20.** Parsed fragments can be
> detached from the source tree. Nested identifiers resolve in the scope
> of the invocation through the same fragment binder as editor queries.
> Ordinary macro arguments still must belong to the semantic model's tree.

> **Incremental visible declarations, 2026-12-20.** Store each declaration
> relative to its scope so cached positions survive an edit before the
> enclosing method. Offsets can be negative for a pattern declared before
> its body. Resolve the span and syntax kind against the current tree,
> and keep parameters visible throughout the scope. A fresh query uses
> the collected nodes directly. Only the reusable descriptors cross
> compilation snapshots.

> **Generic safe casts on .NET, 2026-12-20.** The .NET emitter restores
> the generic result type after a reference-constrained safe cast. For
> coalescing, only the copy used by the null test needs an object reference.
> The result retains its type and the fallback remains lazy. Portable
> lowering already represents reference conversion and null testing
> separately. Native neoCLR execution was not tested.

> **Source callable plans, 2026-12-20.** Check target admission before
> looking up the body. A missing body, detached node or tree outside the
> compilation returns a failure at the declaration. For admitted bodies
> the portable adapter selects original, lowered or synthesized nodes
> through the semantic model. The model itself has no emission interface.

> **Lambda return inference.** Before binding the body, distinguish type
> parameters visible in the lambda scope from method results still being
> inferred. Keep value-returning callbacks eligible when a completion-only
> overload supplies the first hint. For an async body, compare the inferred
> result with each delegate's awaited result. Prefer an identity conversion
> over an earlier incompatible or less specific hint. Open generic results
> remain eligible for inference. A concrete contextual task type determines
> the async builder. Iterator bodies use their sequence type instead.

> **Invocation receiver inference.** Before binding a callback, use exact
> matching to infer input types from an extension receiver, a pipe source
> or a constructed containing type. A failed match restores the previous
> substitutions. Arrays must agree on rank and vector shape. An earlier
> argument's type stays fixed during this step. Extension applicability
> can still use the compilation's conversion rules to widen a match.
> Binding and semantic queries use the same recursive substitution for
> nested types, retaining unchanged symbols and array shapes.

> **Nullable struct comparisons (.NET only).** For built-in equality
> and inequality against a null literal, evaluate the nullable operand
> once and test `Nullable<T>.HasValue`. Invert the result for equality.
> A selected user-defined operator still receives its operands. This
> fixes the invalid reference comparison exposed by testing the result
> of `CollectionBuilderDiscovery.Find` in the Raven binder. The native
> neoCLR reference-null operation remains restricted to references.

> **Generic pipe targets.** For an unqualified generic name, the binder
> resolves written type arguments in the caller's scope and passes them
> to both argument inference and overload resolution. It retains the
> extension constraint failure until ordinary candidates have been tried.
> This lookup is shared by the .NET and neoCLR targets.

> **Pipe inputs.** Static calls and delegate invocations convert the
> piped value and the explicit arguments together. The first argument
> retains the left expression as its source for caller information.
> Extension methods still use a separate receiver. Property targets
> reuse the member assignment binder and its input nullability checks.

> **Event assignment.** Direct and conditional event updates use the same
> operator check, delegate conversion and accessor accessibility checks.
> For a conditional update the accessor invocation and its argument stay
> inside the non-null branch. An invalid operator reports `RAV0201` on
> the event access before binding the handler.

> **Instance updates.** When binding a postfix expression statement
> inside a value-producing block, only the last statement can supply
> the block result. Earlier statements discard their results and prefer
> a matching instance operator. A consumed prefix captures the receiver
> and indices once and writes a mutated value type back to storage.

> **Read-modify-write access.** Ordinary property updates check getter
> accessibility as well as write access. For `++` and `--` on an indexer
> returning a writable reference, the binder captures the address once
> and uses it for both the load and store. This path requires no setter.
> A readonly reference cannot be used for the store.

> **Initialization writes.** The binder checks the receiver and the owning
> method before granting access to readonly storage. An instance constructor
> or `init` accessor may write a readonly field on the current instance of
> its declaring type. Only init properties allow a derived type to initialize
> inherited state through an accessible setter. Getter-only auto-properties
> use their backing field in the declaring instance or static constructor,
> preserving the property signature and the field's readonly metadata.

> **Choosing an update strategy.** The target supplies the record clone
> name. Both binders use the same strategy order for source and imported
> members. When considering `Update` or `With`, check the visibility of the
> member and its getter without reporting a diagnostic for a discarded
> candidate. Map parameters to the same member symbols used by lowering.
> Only the selected method can read omitted values. The shared binder
> delegates overload resolution for individual `WithX` calls to the host.

> **Copy updates.** `with` entries bind replacement values against the
> selected instance member types. Only strategies that write to a copy
> require writable fields or accessible setters. This includes record
> clones. Convention methods can accept replacements for getter-only
> properties. The right-hand side has the caller's ordinary access rights.

> **Object initializers.** Both binders resolve direct entries against
> instance members of the constructed type. The label retains the member
> symbol for semantic queries. Property writes check the setter, including
> implicit writes to `Content`. Compound writes also check the getter
> before building the read and store. A missing getter reports `RAV0154`
> before lowering. Event entries check event accessibility. Binding a
> value expression does not grant init-only access to another object.

> **Constructor inference.** Close the declaring type before selecting
> a constructor. Use the original constructor signatures for inference,
> including delegate inputs and results. Match argument labels through
> the overload mapper. When a non-generic type shares a name with an
> open generic type, check explicit callbacks against the non-generic
> constructor first. Use the named parameter's position and the delegate
> element type for expanded callbacks, including during generic inference.
> Compare type parameters by their declaring owner,
> position and name, so a method parameter can close a constructor even
> when its name matches the declaring type's placeholder. When argument
> inference fails, normalize the target once for direct or union case
> projection. An unresolved open type still reports `RAV0305`.

> **Invocation targets.** Resolve a named argument by its label and a
> positional argument by its index after accounting for a pipe source or
> extension receiver. Overloads can agree on the passing mode even if
> their types differ, or vice versa. For an expanded variadic parameter,
> use the element type at every expanded position. A single lambda also
> needs the element context. Preserve the collection context for spread
> arguments and normal collection arguments.

> **Callback inputs.** Seed explicit type arguments first. Bind ordinary
> input expressions without a target type and reuse their natural types
> across overloads. Skip lambdas, missing arguments, output declarations
> and output discards. For a variadic collection literal, infer from the
> elements before choosing the final collection type. Apply the same
> exact receiver check when collecting delegate candidates. For example,
> `Pair<string, int>` cannot fix the input of `Func<T, int>` through a
> receiver parameter of type `Pair<T, T>` alone.

> **Lambda candidate selection.** Count the implicit source exactly once.
> For a non-extension pipe, the source occupies parameter zero and the
> first written argument maps to parameter one. For an implicit extension
> receiver, the candidate mapper applies the offset. Use the same argument
> count rules as overload resolution, including omitted defaults and
> expanded variadic arguments. Discovering and recording targets both
> unwrap nullable delegates and expression trees. The target platform
> decides which nominal types are callable.

> **Lambda parameter passing.** As for named functions, store the element
> type in the parameter symbol and the passing mode in `RefKind`. An explicit
> `ref`, `in` or `out` takes precedence over an inferred mode. During overload
> replay, reject a conflicting mode before binding the body. Compare element
> types directly. For a lambda with by-reference parameters and no matching
> target, use the method reference delegate factory so the inferred `Invoke`
> signature retains each passing mode.

> **Named function expressions.** The function expression binder keeps
> the recursive source name alongside its own parameters. Lookup by name
> inside the body resolves to the lambda method during initial binding,
> overload replay and later semantic queries. The enclosing binder keeps
> its own declarations throughout. The recursive source name is independent
> of the generated method name.

> **Nested lambda captures, 2026-12-20.** Capture analysis follows calls
> and selected method groups to local functions. A lambda retains the
> outer variables those functions need, including through forward and
> recursive references. The semantic model and emission read the same
> capture set. The shared analysis does not prescribe a runtime frame layout.

> **Portable method bodies, 2026-12-20.** Each lowering session owns its
> frame, local slots, instruction builder and failure location. The C# and
> Raven implementations pass the session by reference through recursive
> callbacks. Typed null handling precedes primitive capability checks.
> A missing type skips primitive lookup. An untyped empty collection in a
> prepared return reports a planning failure at the source, so the caller
> can apply its usual target-specific fallback or diagnostic.

> **Portable member reads, 2026-12-20.** An instance field needs a
> declaring type. An ordinary property can use an implicit receiver, but
> structural function inspection needs an explicit function value. When a
> required owner or receiver is missing, the planner rejects the read at
> the access site before evaluating the receiver. Array length uses the
> runtime array shape only for a supported array receiver. Other properties
> and indexers require a getter and use the normal dispatch rules.
> For structural function inspection (neoCLR only), the resolver takes
> an object. A function-constrained type parameter requires boxing support.
> A concrete function value requires reference conversion support.

> **Portable conditional values, 2026-12-20.** The operands of `??`
> inherit the enclosing evaluation boundary. The left operand runs once.
> Only the null path removes the original value and evaluates the fallback.
> An early return in a fallback block is valid at an empty-stack statement
> boundary. Pending operands still prevent an exit. For a carrier-preserving
> `Optional` or `Result` chain, the absent or failed carrier passes through
> unchanged. The payload binding exists only while lowering the present
> branch and is released on both success and failure.

> **Portable statement traversal, 2026-12-20.** Conditional branches,
> local initializers and assignment operands inherit the enclosing
> evaluation boundary. Ordinary statement calls preserve side effects
> without materializing unit. A permitted single-argument console write
> evaluates its argument once. An untyped expression statement fails
> planning at its source before evaluation. Unsupported conversion and
> pattern diagnostics use `?` for a missing type.

> **Portable deconstruction assignments, 2026-12-20.** The initializer
> inherits the enclosing statement’s evaluation boundary. At an empty
> stack it can return from the method before any output addresses are
> prepared or bindings are assigned. Nested expressions with pending
> operands retain the existing restriction on early exits. When evaluation
> continues, the declared deconstruction method receives one address per
> output, including discarded positions.

> **Portable assignments, 2026-12-20.** An instance field needs a
> containing type. Ordinary field writes evaluate the receiver before the
> assigned value. When a generated async state machine assigns to its own
> field, lowering reloads its receiver after the value because execution
> may resume inside that expression. A value constructor initializes its
> own auto-property backing field directly to avoid exposing a partially
> initialized receiver. Other property and indexer writes use the setter.

> **Portable operand lowering, 2026-12-20.** Numeric promotion requires
> a typed operand. Reject an untyped operand at its source before evaluation.
> A spill reserves storage only after evaluating its operand successfully.
> Tuple assignments validate the destination before evaluating the right-hand
> side and reload the root afterwards to preserve changes to sibling elements.
> Only a consumed unit expression needs a check for a no-result calling
> convention and, when applicable, a materialized unit value.

> **Portable receiver lowering, 2026-12-20.** Parentheses preserve the
> storage of a value receiver. A writable field or ordinary local provides
> its own address. Readonly fields, constants, captured values and getter
> results use a temporary copy evaluated once before the arguments. An
> instance property accessor needs a containing type. The planner rejects
> a missing owner or untyped reference receiver before evaluating it.
> Array projections still use the compilation’s configured runtime shape
> and implicit reference conversions.

> **Array literals and spreads, .NET, 2026-12-27.** Array, span,
> `IEnumerable<T>`, immutable list and array-backed builder paths share
> array construction. Bulk copies are safe when sizing does not move
> observable element evaluations past a spread or allow later expressions
> to mutate a source before it is copied. Otherwise the emitter builds
> the result in source order. It can use `List<T>.AddRange` for matching
> vectors when available and retains element-wise enumeration as a fallback.

> **Array receiver identity, 2026-12-27.** In `values[Replace(ref values)]`,
> the original array supplies both the length for `Index.GetOffset` and the
> element storage, even if `Replace` assigns another array to `values`.
> This applies to reads, writes and taking a managed reference. Both the
> .NET emitter and the portable planner preserve the evaluated receiver.
> A direct `^n` can use its length from the stack.

> **Portable array lowering, 2026-12-20.** An index must have a bound
> type before the planner evaluates the receiver. An untyped index fails
> planning at the access site. Reads and stores evaluate the receiver and
> index once in source order. At a statement boundary, the planner saves
> both before evaluating the assigned value so an early return skips the
> store. Element addresses require target support for managed references
> and element addressing.

> **Generic receiver storage, .NET, 2026-12-20.** An interface constraint
> alone does not establish whether a type argument is a struct. For constrained
> instance calls on a writable `ref T` or assigned `out T` parameter, the
> .NET emitter uses the caller's storage. A struct enumerator advanced through
> such a parameter must retain its new position. The portable planner already
> passes the managed reference to constrained calls. Readonly `in` parameters
> are outside this change.

> **Portable union pattern extraction, 2026-12-20.** Case and member
> patterns preserve the extractor selected by binding. Declaration patterns
> require one matching instance `bool TryGetValue(out T)`. The payload local
> stores `T` even when metadata describes the parameter as a by-reference
> type. Each case parameter maps to a single readable property with a
> parameterless instance getter. Missing or ambiguous contracts fail planning
> at the pattern location.

> **Portable pattern equality, 2026-12-20.** Runtime value patterns
> evaluate the candidate once, even for a null subject. A non-null subject
> dispatches through the supported virtual `Object.Equals(object)` slot.
> String constant patterns fail on a null subject before calling the
> core string equality operator. Both lookups require one matching method.
> Missing or ambiguous contracts cause a source-located planning failure.
> No Runtime Contract setting or metadata format changes are required.

> **Conditional access on unchanged carriers, 2026-12-20.** No new
> Runtime Contract setting. Targets with case patterns and compatible
> callable signatures can lower a chain returning the receiver's Result
> or Optional type via the binder-selected case API. This includes
> multiline Neo.Web endpoint metadata registration. A failed link skips
> the next argument expressions. No early return occurs until a standalone
> propagation operator.

> **System.Ptr<T> in native imports, 2026-12-20.** No new Runtime
> Contract setting or binder rule is required. With a matching System.Runtime
> dependency the neoCLR emitter recognizes the top-level imported System.Ptr
> value type of arity one and checks its substituted pointer accessor or
> constructor. Use closed by-value parameters and returns. Ordinary .NET
> emission, raw pointer declarations, callbacks and native integers retain
> their existing contracts. The wrapper transports an address and supplies
> no ownership or guarantee of a compatible C layout.

> **neoCLR development, 2026-12-20.** The array range helper and Runtime
> Contract settings are unchanged. The span literal capability covers empty
> and populated collections. Nonempty literals require supported arrays and
> an implicit user-defined array conversion on the selected view. The binder
> retains the span type. See [native lowering](neoclr-cli-bridge.md).

# Runtime Contracts

## Imported constructed types (.NET only)

When a PE module encounters a constructed generic type, resolve it through
the reflection loader. The loader applies type arguments at each level of
the declaring type chain. Only the generic definition belongs in the member
list. For example, discovering an extension on `ImmutableArray<int>.Builder`
must preserve the `int` argument without making `ImmutableArray<string>.Builder`
ambiguous. Native neoCLR metadata does not use this PE module path.

## Constructed generic member lookup (.NET only)

Reflection lookup on a constructed type uses the substituted parameter type
and its passing mode. Apply the CLR by-reference modifier once for a by-reference
parameter, including an imported readonly reference. Omitting it can miss a
constructor or select a by-value overload. Native neoCLR emission does not use
this reflection resolver.

## Static local functions (neoCLR native emission)

The portable statement lowerer records a local declaration only when the
target enables `StaticLocalFunction`. The function must be explicitly
static, synchronous, non-extern and capture-free. Its signature and body
must also satisfy the target's ordinary callable contract.

The native emitter plans each local as an internal assembly function and
resolves calls after collecting nested declarations. Declaring a function
does not construct a delegate. Capturing local declarations remain a
native implementation gap. The default .NET emitter is unchanged.

## Mixed-error Result member chains (neoCLR only)

The binder checks the carrier definition and arity before comparing error
types. For distinct errors it asks the target for a common error interface
before constructing the result. A unique shared interface lets the binder
use the member's output directly. Otherwise the member result stays nested.
Same-error composition and .NET behavior are unchanged.

The default `CliRuntimeContract.CommonResultError` returns no common
interface. The neoCLR override delegates to `NeoClrResultErrors.Find` only
with native metadata. It requires the canonical `System.Result` definition
and considers only `System.Error` and interfaces derived from it. The
selected interface must specialize every other shared candidate. With
incomparable candidates and no such specialization, neither operand order
nor interface enumeration order can pick a winner. See
[`RuntimeTargetContractTests`](../../test/Raven.CodeAnalysis.Tests/Symbols/RuntimeTargetContractTests.cs).

`LoweringContext.SupportsMixedResultAccess` enables the rewrite for native
metadata. `MixedResultAccessLowering` stores the receiver and evaluates the
member only on success. Each failure converts its original payload to the
shared interface through the ordinary propagation conversion service.
See the [native fixture](../../test/fixtures/neoclr/mixed-error-chain/README.md).

## Conditional calls (.NET)

Evaluate the receiver once and save it in a local. Only the non-null
branch can read this local through its conditional receiver. Nested
accesses use the nearest enclosing branch. This lets ordinary expression
emission handle lowered blocks, including temporary variables for
arguments, without keeping the receiver on the evaluation stack across
enumerator cleanup. A null receiver skips all argument evaluation.

When a conditional access chain is a statement, the .NET emitter discards
a returned value once on the path that invokes the final member. A void
call and a skipped call leave no result to discard. Each nullable receiver
still short-circuits independently.

## Nullable conversion endpoints (2026-12-15)

The binder, conversion classifier and .NET emitter share the recognition of
explicit nullable wrappers. The target's special type identity takes precedence.
The metadata fallback matches only the top-level, single-argument
`System.Nullable<T>`. Nested names do not opt into nullable conversions.

Classification also treats an annotation-only substitution of a value type
for unconstrained `T?` as the underlying value. The emitter retains the
projection information it needs for storage conversions. No target ABI changed.

## Conversion query identity (2026-12-15)

`Compilation.ClassifyConversion` reports whether a conversion involves an
alias. Semantic symbol equality deliberately treats an alias as its underlying
type, including when nested in a managed address. The per-compilation cache
therefore uses source and destination object identity and the user-defined
conversion flag. This preserves nullable ABI distinctions and avoids recursive
symbol hashing. Separately constructed equivalent symbols can use separate
entries. The cache keeps both positive and negative answers. Provisional
queries during declaration binding or extension discovery bypass reads and
writes. Checked classification continues to bypass this cache.

## Extension discovery signatures (.NET only)

The method emitter writes the extension marker once for each implementation,
including accessors. Accessor registration only registers the method and
connects it to the containing member. The grouping type uses the same parameter
and return metadata emitters as the implementation, omitting the instance
receiver and numbering the remaining parameters from one. The receiver is
described by the nested marker. The marker declares its own copies of
the group's generic parameters because a nested CLI type has its own generic
scope. Resolve the receiver against the marker's parameters, then restore
the enclosing scope before defining discovery methods. These methods are
metadata stubs.

The grouping type also owns the property metadata that connects each pair
of discovery accessors. Use `ExtensionMarkerAttribute` for discovery and
implementation members. PE import still accepts the previous Raven spelling
`ExtensionMarkerNameAttribute`. Native neoCLR discovery is separate from this
CLI encoding.

See [extension members](../lang/spec/dotnet-implementation.md#extension-members).

## Extension conversion discovery (2026-12-15)

The compiler collects operators and their receiver types from the source
and imported containers supplied by compilation lookup. Only completed
declarations can populate the per-compilation snapshot. Concurrent readers
can build independently and adopt the first published snapshot. Recursive
discovery on the same thread skips the active lookup, and the compilation
bypasses its conversion cache during that recursion. A failed enumeration
leaves the lookup available for retry.

Generic construction still depends on the actual receiver and its constraints.
Duplicate applicable methods are filtered by user-defined conversion selection.
The neoCLR native module indexes marked extension containers with static
`op_Implicit` or `op_Explicit` methods. Signature resolution waits until
the full module type table is available. The same compilation lookup
then handles source and imported operators.

## User-defined conversion selection (2026-12-15)

`Compilation.ClassifyConversion` reports no conversion when distinct exact
implicit operators tie. The shared classifier compares the declared and
extension candidates using standard conversions for parameter and result
ranking. Checked explicit operators replace only their matching ordinary
declarations. The compilation supplies extension construction and generic
union case matching. Target metadata and runtime encodings are unchanged.

## Nullable conversion classification (2026-12-15)

Lifting preserves explicitness, alias and operator information, and any
selected union constructor. A nullable object can unbox explicitly to a
nullable value. The .NET emitter unboxes to the complete `Nullable<T>` type
so a null reference produces an empty value. Native code generation still
requires target support for the destination type and unboxing. This change
introduces no mapping to neoCLR Optional and leaves the checked nullable
cast diagnostic in place.

For a lifted conversion on .NET, an empty source produces an empty result
without calling the conversion operator. A present source invokes the
underlying conversion once and constructs the destination nullable directly.
When the payload type is still being emitted, `ValueConversionEmission`
looks up the members on the generic definition and maps them to the
constructed type. Conditional access, patterns and coalescing share these
member lookups. The shared conversion classifier and native targets are
unchanged.

## Implicit reference conversions (2026-12-15)

The shared classifier checks delegate variance against standard conversions
in the declared direction. Delegate arguments and array elements that differ
must have known reference semantics. Class constraints can establish that
fact through other type parameters. The interface classifier already checks
reference semantics and handles inherited interface constraints. The
intersection membership check continues to exclude boxing and user-defined
conversions.

## Interface-to-array downcasts (2026-12-15)

Explicit reference classification checks the destination array’s interface
set through the existing symbol provider. This includes inherited and
target-supplied array interfaces. A runtime type test cannot establish
a fixed array length. The .NET runtime test covers array identity and a
failed list cast. The neoCLR semantic test uses host references and makes
no claim about the native array interface set.

## User-defined operator calls (2026-12-15)

Unary and binary binding share checked overload selection. An inapplicable
checked set permits ordinary fallback. An ambiguous set reports a diagnostic
without retrying. Static abstract interface calls keep their constrained
receiver. For lifted equality, the binder captures both operands before
testing for values and invokes the operator on the captured values. This
preserves side effects even when a missing value determines the result.
The change concerns nullable value types. It introduces no mapping from
neoCLR Optional to .NET Nullable.

## Static extension operators (2026-12-15)

For a static user-defined operator, receiver lookup uses the extension
declaration or metadata provider before considering the first parameter.
This keeps both operands available for overload resolution. Conversion
operators and ordinary extension methods retain their receiver rules.
The shared lookup uses the metadata provider's receiver contract.
The [neoCLR provider](neoclr-cli-bridge.md#native-extension-operator-receivers-2026-12-29)
reads the marked operand on imported operators. The .NET representation
is unchanged.

## Compound operator binding and initializer execution (2026-12-15)

The shared binder selects the binary operator using the original operand
for shifts, pointer arithmetic and nonnumeric class and struct operations.
The result is converted for storage. Predefined small integer operations
retain the checked context when converting the promoted result.

A compound initializer keeps its source operand for semantic operations.
The bound entry also retains the selected assignment and its receiver
placeholder. Lowering substitutes the constructed instance and any
rewritten operand, preserving conversions and the null guard for `??=`.
These are compiler-internal nodes. No runtime configuration or metadata
schema changed.

## Managed reference assignments (2026-12-15)

The shared binder selects the element type for writes through a reference
local. Compound operations dereference the local for the read. Reads of
`ref` and `out` parameters already use the element. For computed addresses,
including reference-returning indexers, a temporary preserves the address
across the read and write. This uses existing bound nodes and requires no
new Runtime Contract setting or metadata representation.

## Pointer element selection (2026-12-15)

The compiler applies the selected runtime contract to pointer type
syntax in both declarations and type expressions. The .NET default
preserves the element. The [neoCLR bridge](neoclr-cli-bridge.md#unit-pointer-type-expressions-2026-12-15)
maps unit to the void pointer element under its explicit Void contract.
Unsafe context checks still precede element binding. No configuration
or persistence format changed.

For `fixed &value`, the binder constructs a pointer to the actual storage
type. The implicit conversion from an address handle requires the same
element type. Applying the syntax mapping here could erase a unit storage
type before checking that conversion. `AddressBinding` shares storage
recognition between unary address-of and by-reference arguments. It checks
call-site mutability separately and allows dereferencing a managed
reference without enabling unsafe pointer operations.

## Predefined types and explicit type arguments (2026-12-15)

The binder, `Compilation.ResolvePredefinedType` and the overload resolver share the keyword mapping in `TypeSyntaxLookup`. The runtime contract still controls `char`. A malformed predefined node returns the compilation error symbol. Direct binding of built-in types skips collecting imports and type parameters but still applies target normalization and nullable checks.

When bound type arguments are unavailable, direct and member invocations preserve argument order and unresolved slots. The fallback handles predefined types, `()`, identifiers and qualified metadata names. Qualified names use token values so spaces and comments do not enter the metadata key. Nested generic constructions still require the full binder.

## Special types during metadata import (2026-12-15)

A metadata provider can query a special type before the core assembly has loaded. A miss at that point returns an error type with no containing symbol. The compiler does not cache import-time hits or misses. Once setup completes, ordinary queries prefer the configured core assembly and stable misses use the compilation error symbol.

The runtime supplies metadata names. `MetadataTypePolicy` controls neoCLR source primitive members, imported object identity and source async ownership. Source primitive members can come from a different declaration than the storage type. Explicit providers must supply the requested special type. The default .NET target and existing unit contract are unchanged.

## Compilation setup retries (2026-12-15)

If reference import or program initialization fails, the compilation clears the reference map, loader, source module, namespaces and macro state before releasing the setup lock. A retry calls the target provider again and imports references into the new session. The successful setup path still shares one published module across callers.

## Metadata-name lookup and provider policy (2026-12-15)

Both sources consult `MetadataTypePolicy` for source-core ownership and explicit primitive or object providers. The selected runtime supplies special-type names. Explicit provider failure returns no type. During reference import, lookup can inspect already loaded references without entering source declaration completion. Results from incomplete setup or a query that skipped source declaration binding are provisional.

## Reference type lookup during import (2026-12-15)

Ordinary and preferred-assembly reference lookup cache results only after setup completes. During reference import a provider can see a subset of assemblies. A hit can lose to a later assembly with a closer namespace match, and a miss can disappear. Both results are provisional. The provider order remains descending namespace affinity followed by ordinal assembly name. A preferred assembly is matched case-insensitively without falling back to other assemblies.

## Reflection core initialization (2026-12-15)

The target requests setup from its owner before reading the selected .NET metadata, runtime or emission core. Native metadata mode rejects a reflection `CoreAssembly` request before requesting any setup. Use semantic assembly symbols for native references. The change leaves the selected identities and the metadata image format unchanged.

The reflection adapter asks `CliRuntimeContract.UsesSelectedObjectRoot` whether to resolve `System.Object` through the selected provider. The default .NET target keeps its ordinary core identity. neoCLR can select either a source declaration or an explicit imported provider. Only source ownership requires binding and validating the source root.

Reflection classifies the async state machine marker only when both the metadata name and provider assembly match. A runtime array shape must resolve to the configured top-level generic class with one type parameter in the configured assembly.

## First source container query (2026-12-15)

The source module owns the assembly link and imported symbol list. Both compiler sources use `GetSourceModule` to complete setup before accessing this container. The .NET bootstrap compiler exposes the public property getters. Reentrant reference import cannot request an unfinished source module.

## Compilation setup and reference publication (2026-12-15)

Reference lookup and global namespace access share the compilation setup monitor. The initializing thread can reenter for semantic queries. Other readers wait for completion. Publication uses a volatile completion flag after source symbols, macros and programs are initialized. Failed setup releases the monitor and permits another attempt.

The target still provides the semantic loader. Source references initialize their own compilation and source types. Metadata references go through the selected loader. These rules apply to both target profiles without changing the default .NET selection.

## Emission dispatch and setup failures (2026-12-15)

The .NET bootstrap host supplies setup, source declaration completion, semantic model access, diagnostics and the default emitter through `CompilationEmissionServices`. The shared orchestration checks target options before setup and the resolved contract of the prepared compilation before dispatch. Explicit backend selection preserves the original options and caller-owned streams.

An expected target initialization failure reports RAVT004. A missing synthesized runtime member becomes a diagnostic even when the CLI generator wraps the failure with method context. Other exceptions propagate. These catches run in the .NET compiler host and do not require exception handling in emitted neoCLR code. A native neoCLR host will need an explicit failure channel for these operations.

## Preparing compilations for emission (2026-12-15)

After setup, `PrepareForEmission` merges any supplied diagnostics with diagnostics from the actual source compilation. Errors stop preparation. For a compiler plugin, both implementations keep consumer trees first, append lowered macro trees in source order and validate the resulting library before backend selection. The original compilation and target options remain intact.

## Local macro lookup (2026-12-15)

The bootstrap semantic model implements `MacroLoweringServices` directly. Both sources use that contract for local declaration lookup and lowering, obtaining one model per visited file. Name and arity checks precede import searches. A second matching declaration establishes ambiguity and ends the search.

## Local macro compilation (2026-12-15)

Both sources use `LocalMacroCompilationServices` for diagnostics, semantic model access and stream emission. A null tree requests compilation-wide diagnostics. A dependency probe requests diagnostics for each authored macro tree in the combined compilation. The C# adapter supplies the live compiler operations. The Raven port currently exercises this boundary with shared tests.

Unused macros still receive signature diagnostics. Activation can reuse an earlier success or failure, or lower and emit a fresh partition after rechecking any recovered declarations. Only the signature compilation needs to remain available for semantic queries. The temporary emission compilation is local to initialization.

## Macro dependency diagnostics (2026-12-15)

The dependency check runs only for an unresolved name on an authored
macro tree. Its combined compilation must resolve that site before the
compiler reports RAVM003. Emission diagnostics are matched to authored
diagnostics by the corresponding file in the lowering pass. Equal paths
do not establish file identity. This changes compiler diagnostics only.

## Recovery in mixed local macro partitions (2026-12-15)

Recovery recognizes top-level and namespace macro declarations and
locally constructible macro providers. It preserves source coordinates
when masking a broken declaration. An error outside these declarations
prevents partial compilation, as does a second failure after masking.
The original diagnostics remain visible. This is compiler recovery on
the .NET host and does not change the target runtime contract.

## Reused local macro diagnostics (2026-12-15)

A local macro partition can contain diagnostics from the authored
signature, a filtered implementation and the lowered program. Both
compilers record the file index at publication and use it to identify
the corresponding tree in a later snapshot. A diagnostic without a
matching source or with a span outside the destination is left unchanged.
This does not reconstruct source coordinates inside generated macro code.

## Simple field and property assignment (2026-12-15)

`MemberAssignmentBinding` handles both direct and conditional writes.
The input type from `NullableMetadataFacts` guides binding and checking
the right operand. The declared type remains the storage type. Field-only
properties and writable constructor backing fields keep their projected
symbols. An explicit field access retains its receiver. Setter visibility
and constructor context are supplied by the enclosing binder.

## Imported field attributes (.NET only, 2026-12-15)

The reflection field provider also resolves attribute types. Imported fields
project custom attributes through the same metadata factory as properties.
The field symbol caches the immutable result, including an empty result.
Reading attributes uses the metadata field without resolving or executing a
runtime field. Substituted fields forward the original field's attributes.
This changes reflection import only. Native neoCLR image readers must supply
equivalent attributes through their own symbol implementations.

## Generic property and indexer access (2026-12-15)

The binder includes indexers from a type parameter's class and interface
constraints and keeps the normal accessibility and hiding checks. When
equally applicable candidates come from unrelated interfaces, a constrained
receiver reports RAV0121 just like an interface receiver. A class constraint
is considered before the interface constraints and does not participate in
this interface tie check. An ambiguous access has the error type so that
an enclosing expression body does not try to convert the receiver to its
return type. The diagnostic identifies each indexer by its declaring type
and parameter types.

The CLI emitter passes the receiver required by the accessor. Interface dispatch on
a potentially value-typed parameter uses an address, preserving the original
storage when available. Receivers produced by a getter are evaluated once.
Class access uses an object reference. The same emitter serves the neoCLR
CLI bridge. Native neoCLR execution was not tested.

## Incremental reuse and binding options (2026-12-15)

The snapshot compatibility check includes `AllowArrayCovariance`,
`EnableIsNotNullNarrowing` and `RuntimeFailureContract`. The latter
identifies a terminal call for neoCLR flow analysis. Changing or removing
it can change reachability diagnostics. Equivalent contract values still
permit reuse. The check is conservative across targets and does not
enable neoCLR terminal-call semantics on .NET.

A recovery edit that requires full source binding can still reuse
unchanged reference metadata when the options are compatible. A target
change rejects the transfer before metadata adoption.

## Incremental diagnostic transfer across nested edits (2026-12-15)

For matched owners, descriptor transfer consults the current snapshot
before an inherited result. If the newest diagnostics cannot transfer,
the next snapshot must recompute them. This is shared compiler behavior.
No target metadata or runtime representation changed.

## Tree-local incremental state (2026-12-15)

Incremental descriptor reads on detached nodes return a miss. Writes
without a syntax tree are ignored. The test query for transferred
diagnostics now checks only state carried between snapshots. Ordinary
semantic queries continue to prefer current results. This policy is
shared across compiler targets and does not change runtime metadata.

## Constant conversions on assignment (2026-12-15)

The shared binder classifies the right-hand expression against the
destination type so a folded constant can use an existing implicit constant
conversion. A nonconstant integer does not gain a narrowing conversion.
Each target still determines the available types and conversions.

## .NET delegate constructors and lambda closures

An expression-bodied method returning a method group binds it to the declared
delegate, just like an explicit return or a typed local. When a static method
needs a .NET adapter for a value conversion, the adapter preserves the delegate's
by-reference parameter types and passes those arguments through unchanged.
For example, boxing another argument must still let the target update the
caller's `ref int`. A captured local function takes its closure before the
delegate arguments.

Lambda and method-group emission share a constructor resolver for one
code generation run. A CLI delegate has a single constructor taking the
target object and a native integer. The resolver uses runtime type identity
so generic owners and metadata contexts stay distinct even for identical
invocation signatures. Projected constructors and metadata proxies retain
their target identities.

A constructed delegate can still contain an enclosing method's type
parameters. Only an open definition needs closing from the lambda signature.
The fallback accepts up to 16 inputs for both Action and Func, with a
separate result argument for Func. A lambda reuses its activation when
available. Otherwise the emitter copies captured values directly into a
new closure, skipping the lambda's own parameters.

## Generic receivers in .NET delegates (2026-12-15)

A closed instance delegate requires an object target. The .NET emitter
boxes a type parameter before resolving the virtual method and constructing
the delegate. This preserves reference identity for class instantiations and
captures a boxed copy for value types. This change concerns CLI emission only.

## Promoted properties across incremental queries (2026-12-15)

A parameter declaration can also supply the syntax for a property or
capture field. A location-only descriptor for that declaration resolves
to the parameter. Both implementations now reserve that descriptor for
parameter symbols. Member queries can still resolve the property from the
available receiver type without binding the enclosing body. No metadata or
target policy changes are involved.

## Diagnostic reuse in runnable files and macros (2026-12-15)

A runnable file stores its source diagnostics relative to the compilation
unit. Other files use individual executable owners, including macro
declarations. Both compilers retain severity, suppression, properties and
message arguments when moving a diagnostic to the current source tree.
This is compiler state for incremental queries. It does not change the
runtime metadata format or require a target-specific encoding.

## Semantic mapping invalidation (2026-12-15)

Symbol and type mappings carry their own diagnostic visibility. Removing
a bound node invalidates the direct symbol and type associations and the
type fallback keyed by syntax tree, span and kind. The .NET 11 regression
rebinds one expression from `int` to `string` and observes the replacement
through the semantic model. The correction precedes target-specific
lowering and requires no runtime or metadata changes.

## Bound node caching (2026-12-15)

The semantic model stores each selected bound node and its non-reporting
flag in one entry. A failed speculative bind cannot replace an existing
successful result or change its visibility to diagnostic collection.
Ordinary, target-typed and lowered entries are separate. Target-typed
lookups compare syntax by reference and target types by symbol equality.
Removing a node no longer copies and scans the complete set of target
keys. These are compiler-host changes with no target metadata changes.

## Source mapping across lowering (2026-12-15)

The semantic model keeps source associations by bound node identity. Lowering
propagates locations without recursive calls and treats default immutable
child arrays as empty. This shared compiler behavior changes neither the
union representation nor the metadata format on either target. Validation
used .NET 11.

## Method groups in overload resolution (2026-12-15)

The shared argument evaluator checks method groups against delegate signatures
or uses their natural function type for ordinary conversions, including
non-named targets such as arrays. The runtime regression exercises .NET 11.
This changes candidate applicability before emission and requires no new
metadata or neoCLR bridge representation.

## Semantic access leases (2026-12-15)

The model acquires declaration access before document access. Nested calls in the same execution context reuse a lease with no release obligations. The owning scope still releases its gates once. Async acquisition leaves ambient ownership to the caller. This is compiler host behavior and does not change program semantics or target metadata.

## Operation query identity (2026-12-15)

Operation lookup first uses an existing bound node. For uncached patterns it
binds the nearest owner and retries the lookup. Arguments and interpolated
string contents retain their requested syntax even when binding uses another
node. Publishing the first successful result preserves identity across
nested queries. This is a shared compiler API change independent of emitted
target metadata.

## Primary-constructor capture storage (2026-12-15)

The shared binder decides whether a plain parameter needs an instance field
before either target sees the type. It inspects effective members across
partial declarations, using the existing primary constructor scope to bind
initializer reads. Explicit properties and positional records keep their
storage. Source member queries and emitted metadata now agree about omitted
fields. A value type with fewer fields can have different layout, hashing
and field-based equality.

This is a conservative declaration-time check. Shadowed names, possible
macro references, explicit self references in initializers and deeply nested
members may retain extra storage. Native neoCLR consumes the shared symbol
shape and needs no new metadata flag. Runtime verification here covers .NET.

## Typed operation visitors (2026-12-15)

The generated visitors use the operation kind and its interface before
calling an override. A missing interface or an unknown kind falls back to
DefaultVisit. The rewriter inherits generic dispatch. This affects compiler
API traversal only and leaves target runtime contracts unchanged.

## Generic parameter nullability (.NET only) (2026-12-15)

In a non-nullable CLI context, unconstrained and constructor-only parameters
carry NullableAttribute(2). Named bounds without a category or explicit
notnull constraint use flag 0 on the parameter so the bounds supply the
constraint. Explicit notnull retains flag 1. This changes neither CLR type
identity nor the nullability of a particular type argument.

Native neoCLR reads and writes explicit special constraint flags without
the .NET nullable context. Its current flag mapping lacks an explicit
notnull equivalent. Revisit that separately when the native metadata
contract can preserve it.

## Operation constant contracts (2026-12-15)

LiteralOperation.Value and ConstantPatternOperation.ConstantValue allow null. This corrects the compiler library annotations without changing the CLR property types or the target program representation.

## Operation kinds and classification (2026-12-15)

The factory handles grouping and transparent bound wrappers iteratively.
Concrete operations supply their own kind. The shared classification
helper maps member references and binary operators. Lifting and overflow
checking remain independent flags. See the [operations API](api/operations.md)
for the fallback when an array allocation lacks invocation syntax.
These are shared semantic model rules. No target metadata changes.

## Generic backing fields (2026-12-15)

A substituted backing field resolves `AssociatedSymbol` through its
constructed owner. The associated property or event therefore has the
same containing type and type arguments as the field. This uses the
existing member projection cache for stable declarations and respects
mutable source declaration state. An ordinary field has no association.

Semantic queries for a stored property can now recover the property
from generic storage. The existing initialization rules still require
assignment on every normal construction path and exclude writes to
another instance. This shared symbol fix changes no metadata encoding.

## Selected lambda return diagnostics (2026-12-15)

An explicit bound return statement retains its source expression through
rewrites, including temporary storage for scope cleanup. Synthesized
returns and bare returns have no expression syntax. The selected
delegate supplies the expected result type, unwrapped for an async
lambda. The analysis skips nested functions and compares the source
tree and span when suppressing a duplicate conversion error.

The binder supplies conversion checks and diagnostic formatting through
`LambdaReturnServices`. This change affects source diagnostics only.
It does not alter runtime signatures or exception handling.

## Iterator lambda inference (2026-12-15)

The lambda binder asks `IteratorAnalysis` for the inferred sequence
type only when the return annotation is absent and the lambda is not
already an iterator. Nested functions own their yields. A delegated
yield contributes its iteration element, and a direct yield contributes
its normalized expression type. With yields but no usable types the
element defaults to object. A body without yields continues through
ordinary lambda inference.

The .NET definitions remain `IEnumerable<T>` and `IAsyncEnumerable<T>`.
This extraction does not enable generator bodies for a runtime that
only supplies interfaces for consuming sequences.

## Async iterator cancellation diagnostics (2026-12-15)

The binders and lowering use the same parameter selection rules. For
an async enumerable, a single marked cancellation token supplies the
effective parameter. If no token is marked, the first token receives
RAV2707. A second marked token receives RAV2708 and prevents selection.
The method location is the fallback when the parameter lacks a location.
No metadata format changes are required.

## Await-for lowering services (2026-12-15)

Async methods, lambdas and iterator bodies pass their existing compiler
services to `AwaitForLowerer`. The visitor discovers awaiters and maps a
void GetResult to unit. Identity conversions preserve the original
expression. The host supplies special types, conversions and the optional
cancellation token type. The visitor resolves each type only on demand
and remembers a missing token type for the duration of one rewrite.

A disposable cursor still uses a try/finally region with awaited cleanup
and no catch clauses. This leaves target capability checks and metadata
encoding unchanged.

## Rebound state machine methods (2026-12-15)

Cache lookup and construction use the same identity check. The original
method instance always matches. A new symbol needs the same syntax tree
and declaration span, method kind, static status, generic arity and
parameter count. Symbols without syntax retain independent state unless
they are the same instance.

Parameter fields follow declaration order. The async member map uses
the requesting method’s parameter symbols. Iterator factories read those
parameters and identify the original cancellation token by its slot in
the defining method. This affects shared lowering without changing
runtime contracts or the metadata format.

## Iterator lambda captures (2026-12-15)

A capturing iterator lambda retains the closure instance supplied by the
delegate. The compiler chooses the shared frame during emission, after
iterator layout. The synthesized type therefore reserves an object field
for the closure separately from the receiver of an instance method.
On .NET the factory stores the incoming closure and the emitter resolves
its actual frame type when reading captures from the state machine.

Iterator storage leaves captured outer locals in that frame. A change
after factory invocation remains visible during enumeration. Lambdas
without captures need no closure field. Native neoCLR execution of
capturing iterator lambdas still requires separate validation.

## Iterator body coordination (2026-12-15)

The iterator coordinator expands delegation and await-for before rewriting
suspension. It preserves any pending cleanup from the visitor. A method
whose MoveNext contains an await uses the async rewriter and a synchronous
fallback returning Boolean false. For an async iterator without an await,
MoveNextAsync wraps the synchronous result. The existing lambda path skips
the method-specific await check. Review that distinction when porting async
lambda rewriting.

The compilation supplies async and match rewriting, conversion and disposal
services, and the optional Reset exception type. Helper construction fills
only missing bodies. Async disposal protects pending cleanup with finally
and does not require catch support. This change leaves native target
capability selection unchanged.

## Iterator storage during suspension (2026-12-15)

Iterator lowering redirects accesses and addresses of captured parameters
and locals to state machine fields. Rebuilding an address preserves the
out-discard and untyped-out flags. A retained local whose initializer
changes keeps its fixed-address initializer and pinned local. Cleanup
for a suspended try/finally region requires no catch clause. The shared
visitor only rewrites handlers already present in the input.

## Iterator catch filters (2026-12-15)

After suspension the filter executes in MoveNext. The visitor now
rewrites the complete catch clause, including its guard, so parameter
reads use the same captured fields as the handler body. This applies to
targets supporting catch filters and adds no catch requirement to
try/finally-only targets.

## Enumerator lifetime across suspension (2026-12-15)

Synchronous enumerator acquisition precedes the protected region. The
binder supplies a parameterless instance method or an extension taking
only the collection. A value-type enumerator receives calls by address.
A suspended iterator keeps its enumerator alive until execution exits the
loop or the consumer disposes the iterator. Cleanup uses try/finally
without adding catch clauses.

On .NET, when the static reference type is open and has no disposal
method, the generated cleanup checks for IDisposable at runtime. A null
or non-disposable receiver needs no cleanup. A configured disposal
contract does not probe for System.IDisposable. Async loops configured
for explicit scope cleanup keep their existing registration path.
This adds no native neoCLR exception-handling capability.

## Async completion after cleanup (2026-12-15)

An async return evaluates its result before exiting the source scope.
The generated state machine leaves protected regions and releases active
resources before calling the builder’s SetResult. A suspension still keeps
resources alive. This applies to explicit finally blocks and those generated
for enumerator disposal.

The compiler distinguishes declarations awaiting use lowering from
already expanded protected regions. Both defer completion. Only a use
declaration requires deferring general lowering until after await rewriting.
A nested callable owns its own cleanup.

## Range and array loops across suspension (2026-12-15)

Range loops evaluate the start, limit and step once in that order. On
resumption, continuing the loop reaches the same [signed advancement
guard](range-endpoints.md#signed-integer-iteration-domain-2026-10-15)
as normal fallthrough. Breaking out skips the guard and the update.

The common rewriter also captures an array input once and advances its
index at the continue target. Async methods declare locals for subsequent
capture analysis. Iterators read and write fields on their state machine.
Enumerator acquisition and cleanup stay with each visitor.

## Loop transfers in state machines (2026-12-15)

Both state-machine visitors use `StateMachineLoopRewriter` to resolve
loop labels and statement or expression forms of break and continue.
The active body supplies the innermost destinations. Explicit labels can
select an enclosing loop. Nested functions own their control flow.

Each visitor still decides which for-loops to expand, where to store
iteration state and how to dispose enumerators. A resumed iterator
leaving a try through a labeled transfer runs the active finally blocks
before the next iteration or the statement after the loop.

## Iterator local storage (2026-12-15)

The iterator symbol maps each hoisted local to a field. The initial walk
registers declarations, accesses, assignments and loop variables, skipping
nested functions. Loop temporaries use the same registration order.
Both ordinary lowering and closure emission consult this map, so writes
and reads across a yield refer to the same storage. A second walk reuses
registered fields.

The symbol keeps its field list private and exposes immutable snapshots
through `HoistedLocals`. Lowering uses the field count directly for naming
and never requests a snapshot to allocate the next slot.

## Iterator MoveNext results (2026-12-15)

Both compiler implementations give each MoveNext method one Boolean
result local and one return label outside the body scope. A yield saves
the converted current value and its resume state before returning true.
On resumption the machine returns to the running state (-1). Completion
returns false. A subsequent call with no matching resume state also
returns false.

The visitor converts explicit return values before handing them to the
body builder. Synthesized Boolean results already have the required type.
The exit label is shared with the async protected-region machinery.
Using that label does not add a catch handler.

## Iterator resumption through protected regions (2026-12-15)

An iterator enters each enclosing try in order before resuming at a
yield. The dispatch table starts with one label per state. As the visitor
leaves each protected region, its local dispatch takes the previous targets
and the enclosing dispatch receives the region entry. Suspension skips
cleanup. Exiting a region or disposing the iterator runs the active
finally blocks from innermost to outermost.

This routing adds no catch clauses. It is suitable for a target with
try/finally alone. Native neoCLR execution still requires backend support.

## Iterator construction (2026-12-15)

The source method and its synthesized iterator own the same ordered
parameter list. Both compilers initialize the receiver, parameter fields
and initial state in one immutable block. A marked cancellation parameter
initializes the original token field. The enumerator selects its effective
token later. Generic machines substitute the original constructor and
fields against the constructed owner, preserving their identities even
when other members have similar names.

## State machine parameter storage (2026-12-15)

Async and iterator state machines use a dedicated `<>param_` prefix for captured arguments. Internal fields for the resume state, current value, builder, receiver, original cancellation token and hoisted locals stay separate. This changes generated field names only. Consumers should use the parameter map instead of reconstructing field names. The rule applies wherever the compiler synthesizes these machines.

## Iterator cleanup and target capabilities (2026-12-15)

A suspension retains its innermost active cleanup frame. Parent links
describe the enclosing scopes. The compiler finishes visiting the body
before reading these frames because a yield can precede its finally
block. Disposal marks the machine finished before running the selected
cleanup. It nests each inner cleanup in a try with the enclosing cleanup
as its finally. This step creates no catch clauses.

The .NET async adapter releases a linked cancellation source in a
separate finally around pending cleanup. Async rewriting can require
additional target support for faults and suspension. The presence of
a finally region alone does not imply exception capture.

**neoCLR only, planned.** The target is adding try/finally without
catch. Keep cleanup region support independent of handler support.
The current CLI preset still selects explicit scope exits with
`UseExceptionHandling = false` and disables async exception capture.
Before moving scoped cleanup to finally, verify nested regions, early
exits and calls inside cleanup against the selected metadata writer,
reader and runtime. Qualify suspension and terminal fault behavior
separately. Do not infer either guarantee from normal exits.

## Async iterator cancellation (.NET only, 2026-12-14)

For a parameter marked with `EnumeratorCancellation`, the enumerator
uses the supplied token when the method token is default. It keeps the
method token when the supplied token is default or equal. Two distinct
non-default tokens require a linked source. The state machine retains
that source for disposal and reads its token into the effective field.

`IteratorCancellationLowering` selects the two-argument factory and
instance token getter. If storage or either member is unavailable, the
existing fallback retains the method token. In that case a distinct
enumerator token cannot cancel the operation. This is a limitation of
the .NET adapter, not a rule for native neoCLR generators.

## Iterator state machine helpers (.NET only, 2026-12-13)

`IteratorHelperLowering` builds the standard enumerator members from
the selected fields, methods and conversion services. Generic and
non-generic enumeration restart the same machine, preserving the
constructed enclosing type. Async enumeration runs any cancellation
setup after the restart and before returning the machine.

The .NET adapter resolves `System.NotSupportedException` for `Reset`.
If the runtime lacks a parameterless instance constructor, the existing
fallback returns without resetting. The async adapter wraps a synchronous
boolean result when the return type provides a matching constructor.
Native neoCLR generators retain their own calling convention.

## Iterator recognition (2026-12-13)

Binding, lambda target checking and .NET lowering use `IteratorAnalysis`
to recognize standard iterator return types. Synchronous interfaces use
the compiler's special type identities. The two generic async interfaces
must be top-level types in `System.Collections.Generic`. A constructed
interface supplies its element type directly. Only non-generic synchronous
interfaces need a lookup for `System.Object`.

Configured async generator bodies still require the runtime iteration
contract to enable them and identify the correct assembly and interface.
The binder checks this capability before standard classification. The
native neoCLR generator path retains its own runtime operations.

## Iterator delegation (2026-12-13)

`YieldFromLowerer` rewrites a delegation into a loop over the original
source. A fresh immutable local holds each element. The compiler applies
the selected conversion at the yield site. Expression-form delegation
ends with unit. Nested functions own their own delegations.

The loop carries the existing iteration information, including any
cancellation token and bound factory arguments. Both the .NET iterator
state machine and native neoCLR generator preparation run this pass
before async enumeration lowering. Each backend retains ownership of
suspension and disposal. No new runtime or metadata format is required.

## Ref-like result lifetimes (2026-12-15)

The shared escape analysis tracks stack storage, references to method locals,
and scoped origins together. For a `match`, combine the origins of the arm
results, including through required-result wrappers. Evaluating a scrutinee
or guard does not by itself return its storage. Ref-like invocation results
can retain a receiver and arguments passed to unscoped parameters. An
ordinary value copied through a scoped reference does not carry its lifetime.
This analysis is conservative and does not prove a branch unreachable.

## Completion without suspension (2026-12-15)

AwaitlessAsyncRewriter handles the existing direct completion path for Task,
`Task<T>` and non-generic ValueTask. An implicit conversion to the declared task
type takes precedence. Otherwise a generic task uses the constructed FromResult
factory, shared across return sites in that body. A non-generic task preserves
side effects before completion. Block lambdas rewrite individual returns once.

Nested functions retain their own return types. Wrapping a synchronous lambda's
return in the enclosing task changes the value the delegate returns. Both
compilers keep nested functions intact and preserve block scope, disposal locals
and return syntax when rewriting the outer body. Runtime async and heap state
machine selection remain caller-owned. This path does not add a native task API.

## Async lambda receivers (2026-12-15)

When creating an async lambda state machine, prefer the explicit receiver,
then the owner of a captured field, then the first other captured owner.
If capture metadata leaves the owner unknown, inspect the lowered body
for a reference to `self` when the lambda has captures. A field declared
on a generated `<>c__DisplayClass` frame can also identify the receiver
after lowering has removed source captures. Nested functions and lambdas
own their receivers. Reusing an existing state machine skips this lookup.

This is shared lowering logic. The compilation supplies runtime async
availability and heap policy independently of receiver discovery.

### Field receivers after suspension (.NET only)

The CLI emitter recognizes generated closure frames by the same
`<>c__DisplayClass` prefix used in lowering. A user type such as
`DisplayClassCounter` is an ordinary field owner. When a method reads
`other.Value`, the declaring type of `Value` can be a base of the
receiver type. That difference does not authorize replacing `other`
with the state machine’s captured instance. This applies to both
struct and heap state machines.

## Async enumeration (2026-12-13)

BoundAwaitAnalysis recognizes an asynchronous iteration before the
loop has been expanded. This covers `await for` and both statement and
expression forms of asynchronous `yield from`. A synchronous loop still
requires visiting its collection and body. Nested functions and lambdas
own their own suspension points. This shared query does not select a
runtime representation or enable async enumeration on a target.

AwaitCaptureWalker records locals in declaration order for both ref-safety
diagnostics and state machine fields. An implicit async advance suspends
before the loop item is bound, so a live stack-only local outside the loop
triggers RAV2709 even without an explicit await in the body. The same rule
applies to asynchronous delegation with `yield from`. A catch pattern owns
its bindings for the handler. Scope exit removes pending declarations while
captured locals retain their disposal requirements across later awaits.

Before state-machine analysis, AwaitLoopLowering acquires one cursor,
awaits each advance, reads Current for a bound item and awaits optional
disposal on exit. Source labels belong to the loop inside the protected
region. Value-type cursors need an addressable receiver for all three
member calls. The host resolves awaiters, conversions, cancellation
parameter identity and temporary symbols.

The argument vector follows the selected factory signature. For a bound
extension call the collection occupies the first parameter slot. This
does not extend source-level lookup to new factory patterns.

The declaration binder selects the protocol for loops and delegation.
Synchronous arrays and ranges use built-in iteration before consulting a
configured iterable. An async loop uses the configured async protocol
when present. A synchronous contract alone leaves .NET async lookup
available. An invalid selected protocol reports RAVT001 at the collection
expression. Async `yield from` first probes without reporting, since it
can also consume a synchronous sequence.

For .NET async iteration, pattern and interface lookup each check valid
parameterless factories before factories that require optional arguments.
Only the selected factory binds omitted arguments, once, using
ordinary optional-parameter conversions. ForIterationInfo retains them
for both async iteration and delegation. A forwarded cancellation token
only replaces matching parameters. The configured runtime iteration
contract still requires parameterless acquisition. Neither target needs
new metadata tables or a change to the reader or writer.

## Binary expressions across suspension (2026-12-13)

Evaluate eager operands from left to right, exactly once. When the right
operand awaits, preserve the left value across suspension. The .NET state
machine resumes with an empty evaluation stack, so capture analysis must
see the left value as a local before rewriting awaits. Logical AND and OR
keep their existing short-circuit branches. No metadata changes are needed.

## Synchronous loops in async methods (2026-12-13)

Before capture analysis, `AsyncLoopLowering` exposes the array and index,
range bounds and increment, or enumerator as locals that can survive
suspension. Loop transfers use the same destination tracking as ordinary
lowering. Nested functions have their own destinations. The separate
async enumeration pass owns `await for`.

An instance acquisition has no arguments. An extension acquisition takes
the collection as its only argument. Disposal follows the selected runtime
protocol. With unwinding, acquisition precedes the protected region.
Without it, the iterator is registered for explicit scope-exit cleanup.
Methods and lambdas must select the policy before expanding loops.
Running a preliminary pass with the default policy permanently inserts
protected regions, even if a subsequent pass selects explicit cleanup.
The host supplies temporary symbols, labels and conversions. This adds
no new target option or metadata requirement.

## Async state machine completion (2026-12-13)

The builder's `SetResult` signature determines whether completion carries
a value. A zero-argument builder can treat `Task.CompletedTask` as empty
completion. A one-argument builder must preserve the task as a result,
including through identity conversions. The state machine and builder
independently require receiver addresses when represented by value types.

For synthetic completion paths with no result, both compilers use the
parameter's typed default, including user structs and type parameters.
Unit keeps its own expression and void cannot supply a value. Cleanup
uses the same default construction for hoisted disposable fields. This
does not relax source return checking or add a runtime option.

## Checked arithmetic in expression trees (2026-12-13)

When the binder marks built-in integer addition, subtraction or
multiplication as checked, expression tree lowering selects the matching
`AddChecked`, `SubtractChecked` or `MultiplyChecked` factory. An inner
unchecked context still selects the ordinary factory. A missing checked
factory must never silently select an unchecked operation. No new
runtime setting or syntax is required.

## Expression tree conversion (2026-12-13)

For a conversion to `System.Linq.Expressions.Expression<TDelegate>`,
the bootstrap adapter resolves the factory and parameter types once per
lambda. Both implementations use the same factory selection rules. Each
lambda parameter gets one local. Captured values become typed constants,
with boxing supplied by the factory argument conversion. Only static
factories participate. The generic `Lambda` factory receives the delegate
type and a parameter array in declaration order.

A missing factory or unsupported operand leaves the conversion to the
existing fallback. The four-argument static `Call` factory retains the
exact array signature fallback for projected type symbols. Execution
coverage is on .NET. The compiler does not assume a native neoCLR
implementation of the expression tree API.

## Lock support (2026-12-13)

The active runtime contract selects the acquisition and release methods
for a reference gate. Both CLI profiles look for a public
`System.Threading.Monitor` with exactly one eligible `Enter` and `Exit`
each. Each operation must be public, static, concrete and non-generic,
accept one object by value and return void or its unit projection.
Other overloads do not participate. The compilation caches a successful
pair so binding and lowering use the same symbols.

For a valid reference gate, a missing or ambiguous pair produces RAVT008
at the lock keyword. Value gates retain the reference-type diagnostic.
Lowering captures the gate once, acquires before entering the protected
region, and releases the same gate in the finally block.

## Dictionary rewriting (2026-12-12)

Ordinary lowering and await rewriting share dictionary traversal. Both
visit an entry key before its value and visit the comprehension source,
optional filter, key selector and value selector in that order. The
iteration local and inferred key and value types stay attached to the
comprehension. Ordinary lowering visits the dictionary type and builder
symbol. Await rewriting preserves those symbols.

Rewriting leaves indexed inputs intact and copies the element sequence
only when an element changes. A single-pass input is materialized once
so subsequent compiler stages can read the same rewritten elements.

## Copy expression lowering (2026-12-12)

The binder selects the copy strategy. Both lowerers evaluate the receiver
once and use the existing construction services for temporary locals and
conversions. An `Update` or `With` call evaluates replacements in source
order, then fills parameters in signature order from stored values and
unchanged members. Member-specific calls chain the preceding result.

A mutable temporary holds the independent shallow copy of a value receiver.
For reference copies, writes target the object returned by the selected
clone method or copy constructor. Record clones retain the conversion to
the receiver type. An unresolved convention call carries its binding error
through lowering without invoking a method.

## Object creation and initializer order (2026-12-12)

Shared lowering evaluates the receiver and arguments before construction.
When an input requires a block, the compiler stores the inputs in evaluation
order and still applies the outer initializer. Entries use a single instance.
A matching single local can hold it directly. Grouped declarations, disposal
scopes and declarations with a different static type retain their ordinary
declaration path.

The host supplies temporary storage, conversions and unit through
`ObjectCreationLoweringServices`. Compound assignments and content entries use
the existing operator and conversion contracts. This change requires no new
metadata or target-specific representation.

## Invocation lowering (2026-12-12)

Both compiler sources use the same call normalization rules. An omitted call
produces unit without visiting the receiver or arguments. Extension calls
place the rewritten receiver in argument zero. An explicit type qualifier
can be dropped when the supplied arguments already cover the full extension
signature. The trace describes the normalized inputs before temporary storage.

When a block requires temporary storage, evaluation proceeds from the instance
receiver through the arguments in order. Null literals, including omitted
reference defaults, stay at the call site so that a temporary of type
`object` cannot erase the parameter type. When an async method passes an
implicit instance field by reference, the state machine takes its address
through the saved receiver. Explicit receivers and static fields retain their
own storage.

The compiler host supplies temporary
locals, unit and error symbols, the containing symbol and optional tracing
through `InvocationLoweringServices`. Target metadata and call emission remain
with the existing backends.

## Method references and synthesized delegates (2026-12-12)

Method references with ordinary parameters use the function factory. A missing
nominal definition or a signature with by-reference parameters goes through
compilation-owned synthesis. Both implementations compare the ordered parameter
types, reference modes and result using compiler symbol equality. A compilation
reuses one nominal type per matching signature and exposes it once to emission.
When the target selects structural functions, the signature retains the reference
modes directly and adds no nominal type to the emission list.

## Compilation type construction (2026-12-12)

The shared factories use `TypeConstructionServices` to obtain the target's
function and tuple policies, special types, storage definitions and synthesized
delegates. The C# host supplies these services during bootstrap.

* The default .NET path resolves the matching delegate arity in System before
  trying the metadata name. A parameterless action uses `System.Action` without
  a generic suffix. Missing definitions use the synthesized delegate path.
* The structural function path skips nominal delegate lookup. The contract for
  inhabited source results is independent of this choice. Imported no-result
  signatures retain their original Void result.
* An empty tuple requests the compilation's unit symbol, including on first use.
  Structural tuples carry element names and types directly. Nominal tuples use
  the target's storage definition and project logical elements across Rest fields.

## Indexer captures and tuple storage (2026-12-12)

`StorageAccessLowering` follows the storage path already selected by tuple
projection. For a nested field it visits the receiver once, follows each
`Rest` field in order and requests the receiver address when writing.
Structural tuples without a storage path keep ordinary member access.
The pass makes no target selection.

`IndexerCandidateLookup` visits class constraints before inherited interfaces.
It considers more-derived interfaces first and applies signature hiding
before checking accessor visibility. A write considers accessible setters
first, then readable instance members that can block an extension setter.
A compound assignment requires a getter as well. Each candidate search
enumerates an owner's members once. The host supplies symbol accessibility
and the extension properties in scope.

`IndexerOverloadResolution` considers instance members before extensions.
Normal form takes precedence over expanded `params` form, then fewer
nonidentity conversions win. An unresolved tie between unrelated inherited
indexers or between extensions returns an ambiguous result. Reads, writes
and compound assignments preserve that reason and report RAV0121 once.
Only a missing match permits another lookup.

For implicit indexing, `ImplicitIndexBinding` first asks for an ordinary
overload. Only a failed lookup with a single index can trigger the integer
fallback. The binder retains the authored argument and carries the selected
length getter and offset method into capture construction. If an extension
conversion changes the receiver type, it looks up the getter on that type.
The receiver, index and computed offset are captured in that order. Mutable
struct locations retain their address.

`ElementAssignmentBinding` handles array and indexer writes, including
targets already bound inside conditional access. It checks the getter
return metadata for read-only references independently of receiver
mutability. A compound write through a writable reference captures the
reference before reading the element or evaluating the right operand.
The existing null-coalescing guard operates on that captured location.
Extension indexers without implicit index captures evaluate their
receiver and arguments once in source order.

An indexer with captures evaluates them before the read or assignment.
The final access carries no captures, so visiting the new block cannot
repeat their side effects. An uncaptured indexer follows the ordinary
visitor path.

## Callable declaration plan port (2026-12-03)

SourceCallablePlan declaration admission, override classification and backend
builder contracts now have matching Raven implementations. Logical type ownership,
source bodies, visibility, metadata names and target capability checks retain their
C# behavior. The C# TryLowerBody adapter is extracted unchanged to a separate partial
file; it remains unported with Compilation/SemanticModel and LinearMethodBody.
The Raven declaration plan does not substitute a stub for that execution path.

The port uses explicit captures for nullable namespace/override/initializer values
and the already matched union anchor. Successful signature outputs retain explicit
assertions where Raven deliberately does not consume C# conditional null-flow
metadata. These are translation adaptations, not changes to target admission,
record-clone defaults, Runtime Contract configuration or native execution support.


## Record clone policy in source services (2026-12-03)

SourceContainerServices exposes the configured record-clone method name in both
compiler sources. The C# Compilation adapter delegates to the existing target
Runtime Contract; callable declaration admission obtains the name through those
services instead of casting a source assembly's services back to Compilation.
This preserves target ownership and permits the same admission path with a
non-Compilation service implementation during bootstrap.

The default clone name and .NET/neoCLR policies are unchanged. Callable body
lowering remains a separate unported dependency; this service addition does not
establish full callable-plan translation or native execution.


## Union declaration discovery port (2026-12-03)

SourceUnionDeclarationPlan and SourceUnionTypeDeclaration now have matching Raven
record implementations. Discovery enumerates the complete owned declaration graph
before target admission: uncalled methods and property accessors remain present,
accessors are deduplicated, foreign-owned members are excluded, and nested ordinary
types are visited. Generated cases follow their physical companion; parenthesized
alternatives do not invent a companion. Plans retain immutable member snapshots.

This discovery step is not reachability analysis or target capability admission.
It preserves shared union semantics while leaving runtime representation and
physical emission with the existing target adapters. There is no new runtime
configuration, metadata format or native execution claim.


## Portable admission port (2026-12-03)

EmissionCapabilities, callable signatures, source type/interface plans and their
logical declaration contracts now have matching Raven implementations. These
contracts describe admission to the bounded shared emission plan; they do not
claim that a target implements every language feature. Each backend still selects
its capabilities and owns physical metadata handles and executable operations.
.NET remains the default target.

The port preserves input collection snapshots, explicit capability rejection,
generic/variance constraints, interface member identity, managed-reference/out
parameter shape and function transport restrictions. TryFunction/TryCreate failure
outputs are explicitly nullable with NotNullWhen(true) in both sources. The C#
implementation caches a repeated declaring-owner lookup to match the Raven port.
No runtime configuration, CLI encoding or native neoCLR execution support changes.


## Explicit integer/pointer conversion admission (2026-12-03)

Shared conversion classification admits explicit pointer conversions to/from the
ten integral special types, including native integers. General .NET emission
reuses numeric conversion emission with an unsigned native-address intermediate.
Portable lowering uses numeric conversions and pointer casts, checks both type
capabilities, and retains final instruction admission. Managed-reference/address
conversions retain their existing paths. No Runtime Contract configuration changes.

Compilation.Conversions, Generator and LinearMethodBody remain unported C# owners;
the Raven Conversion value contract already preserves IsPointer. Future owner
translations must retain these rules. Checked pointer conversion lowering remains
unsupported. Runtime oracle coverage is on modern 64-bit .NET, not 32-bit or native
neoCLR execution.


## Pointer comparison admission (2026-12-03)

Shared operator binding recognizes all six pointer comparisons, preserves the
operand symbols and returns the selected target's Boolean type. Both C# and Raven
implementations carry this rule. General .NET emission compares unsigned native
addresses. The portable plan uses its existing equality and unsigned comparison
operations, with inversion for inequality and inclusive comparisons. Final
capability validation still rejects a body if the target lacks any required
operation; pointer support alone does not grant comparison support.

No new runtime configuration or physical metadata representation is introduced.
Tests cover .NET execution and binding/lowering with both target configurations;
they do not establish native neoCLR execution or older .NET target support.


## Collection default providers (2026-12-03)

The target runtime contract supplies exposed and construction metadata names for
untargeted item and keyed literals. .NET selects List/Dictionary; neoCLR selects
List/Map interfaces and ArrayList/HashMap implementations. Shared binding owns
element inference, conversion and diagnostics. Missing providers do not trigger
array, immutable-collection or cross-target fallbacks. Explicit target typing
retains its existing construction paths. The old collection bang token and syntax
mutability properties have been removed from both maintained syntax APIs.

For inferred literals, `CollectionDefaultBinding` resolves the exposed type
before the implementation. A single definition serves both roles on .NET
and is constructed once. The ordinary insertion path requires a concrete
provider, an accessible parameterless instance constructor and an accessible
instance `Add` with one parameter for items or two for key/value entries.
The binder retains the selected method on the bound expression. A missing
or unusable provider produces a conversion diagnostic at the literal.

When the exposed and implementation names differ, dictionary binding
asks the target about bulk construction using the inferred interface.
The insertion path reuses the lookup and constructed interface if the
target supplies no bulk binding. This keeps comparer selection in the
runtime contract.

For an inferred or explicit neoCLR `Map<string, V>` or an explicit `MutableMap<string, V>`,
`ResolveMapLiteral` looks up the checked bulk construction path in the
selected iteration assembly. It selects a public `KeyValuePair<string, V>`
constructor and a parameterless list constructor, then an instance
`Add` taking exactly that pair and returning unit or void. The map
constructor must accept `Iterable<KeyValuePair<string, V>>` and
`EqualityComparer<string>`. The comparer comes from the public static
`StringComparer.Ordinal` getter. An incompatible signature or ambiguous
method leaves this path unavailable. The default .NET contract does
not supply this binding.

`RuntimeMapBinding` consumes the resolved members without inspecting the
target platform. Ordinary entries and single-entry spreads evaluate each
key and value once in source order. Empty maps still call the checked
constructor. A whole-collection spread or comprehension in this path
reports a conversion error at the offending element. When no map binding
is supplied, ordinary collection and dictionary rules continue to apply.

Native interface mutability, comparer selection and construction/insertion gaps
remain documented in [the CLI bridge](neoclr-cli-bridge.md). Readonly interfaces
do not promise immutable storage. No new public runtime configuration or native
metadata encoding is introduced. Modern .NET execution does not establish support
on older .NET targets or native neoCLR.

## Enumerable source binding (2026-12-15)

Spread and comprehension binding inspect array elements, named types
and the interfaces supplied by type parameter constraints. A generic
enumerable contract supplies its element type even when a non-generic
contract occurs earlier. The non-generic fallback supplies object.
Both compilers use special types or the exact System.Collections
namespace structure for these contracts.

For dictionary spreads, `DictionaryElementInference.Spread` returns the
pair symbol along with the key and value types. Binding and .NET emission
share this lookup. An unrelated enumerable interface cannot hide a valid
pair contract. The current CLI path still reads non-generic
`IEnumerator.Current` and expects it to yield the selected pair type.

The .NET emitter applies the classified conversions to the key and
value separately before calling the destination's two-argument `Add`.
Direct entries, spreads and comprehensions pass a struct receiver by
address. A replacement collection becomes the next receiver. Other
non-void results are discarded so the next iteration starts with an
empty evaluation stack. This does not extend native neoCLR support.

On .NET, spreads and comprehensions that acquire an enumerator follow
the synchronous `for` disposal contract. The protected region starts
after successful acquisition. The default contract checks a non-generic
enumerator for `IDisposable` at runtime and disposes it on completion
or exception. A contract that disables exception handling does not
introduce a finally block. Range comprehensions and direct array copies
do not acquire an enumerator.

When a nested collection starts a protected region, the .NET emitter
saves previously evaluated assignment receivers and indices, or a
dictionary key, before entering the region. It restores them in order
after computing the value. This includes spreads inside constructor
arguments that lowering moves into a block. Assignment emission checks
the entire lowered value for operations requiring an empty evaluation
stack. Value-type destinations retain their address.
A hoisted address used as a by-reference argument already points to
the caller’s storage, so the emitter loads that address directly.

The .NET emitter boxes generic sources as needed for non-generic
enumeration and recovers generic elements from Current for both value
and reference instantiations. This changes neither the runtime contract
configuration nor the set of portable neoCLR operations.

## Array property patterns (2026-12-03)

The metadata-normalizer port exposed array receivers being excluded from property
pattern inference and member lookup. Shared binding now resolves array members
through ordinary lookup and strips nullable wrappers for inferred receivers.
Successful captures preserve the non-null array type. CLI emission uses array
length only for an array receiver; a `System.Array` receiver retains property
access. Recovery branches discard a loaded receiver before failing a pattern.

Ordinary .NET member access also uses the vector length operation only
when the receiver is statically a single-dimensional zero-based array.
For `System.Array`, the property getter supports rectangular arrays and
nonzero lower bounds. A user type named `Array` uses its own getter.

Portable lowering represents array `Length` with its existing `ArrayLength`
operation and requires that capability. This applies to both target policies;
there is no new native metadata encoding. The C# and Raven implementations
share these rules. No syntax or highlighting change is required.


## PE symbol host and documentation boundaries (2026-11-14)

PESymbol and the PE documentation adapter are now maintained in C# and Raven.
ReflectionAssemblySymbol exposes assembly location/identity services, while
ReflectionModuleSymbol resolves reflection types. These internal CLR-importer
contracts replace concrete PE assembly/module dependencies; ordinary consumers
continue to use AssemblySymbol, ModuleSymbol and the public semantic APIs.

Each concrete PE symbol now owns its documentation member ID. Projected union
cases also provide their lazy physical-carrier fallback callback. The provider
retains path precedence, exception recovery and logical-before-physical lookup;
PESymbol still caches the first documentation result, including absence. Raven
expresses the optional callback as a nullable function type. Completion state and
accessibility mapping are unchanged. This introduces no target policy, native
encoding, public cache API or default-target change.

## Source type-parameter visitor dispatch (2026-11-14)

SourceTypeParameterSymbol.Accept now calls VisitTypeParameter in both visitor
forms and both maintained languages, matching imported type parameters. Visitors
that override only DefaultVisit retain that behavior through the base
VisitTypeParameter implementation. Specialized visitors receive the original
symbol for both method-owned and type-owned parameters. This is a shared semantic
API correction, with no target-specific encoding or language-service cache API.

## Imported generic-parameter contracts (2026-11-14)

PETypeParameterSymbol now depends on ReflectionGenericParameterTypeProvider for
method-context-aware constraint resolution and inherited attribute-type lookup.
ReflectionMethodSymbol supplies the existing MethodBase identity when an imported
method owns the parameter. ReflectionTypeLoader and PEMethodSymbol implement these
internal CLR importer contracts; semantic consumers still see TypeParameterSymbol.
Both contracts and the imported parameter implementation are maintained in C# and
Raven. Remove unused concrete PE assembly/module accessors and annotate absent
containing assembly/module results as nullable in both sources.

Preserve variance, flags, metadata identity, lazy attribute/constraint caches,
interface collection, unresolved-constraint omission and reflected method context.
Keep the symbol identity-bearing. Raven visitor partials are emitted by the shared
generator rather than omitted from the translation. This adds no target policy,
public compiler API or native metadata encoding; .NET remains the default.

## PE assembly-state source port (2026-11-14)

The Raven PEMetadataAssemblyState implements the existing C# host contract:
weak assembly caches, thread-safe lazy indexes, reflection recovery, metadata-file
scans and deterministic disposal. PETypeIndex remains responsible for immutable
ordinary type/namespace lookup. Keep assembly state as an identity-bearing class.
Both sources share small helpers for nullable assembly-location recovery and
attribute-name matching. Nested conversion containers now resolve their complete
metadata name in both versions, correcting a file/reflection lookup discrepancy.
No public compiler API, syntax rule or default target changes.

## Nested lambda receiver initialization (2026-11-14)

When a lambda activation creates a child closure, initialize captures from its
incoming closure chain before considering ordinary method arguments. The incoming
CLR receiver is a closure carrier, not the original source instance. Preserve the
source receiver across nested callbacks and independent invocation parameters.
A declared parameter named `@self` remains an ordinary parameter; spelling alone
does not identify the source receiver. This correction belongs to the shared CLI
emitter, which is not yet ported, and applies without a target-specific policy.

## Nameof constant patterns (2026-11-14)

Both C# and Raven pattern parsers accept NameOfExpressionSyntax as a constant
pattern operand. Binding retains ordinary compile-time nameof lookup and string
comparison semantics. Pattern combinators still delimit the expression; this does
not admit arbitrary runtime invocation patterns. No target policy or CLI encoding
changes. Existing nameof semantic lookup and TextMate keyword highlighting apply;
no LSP-side semantic workaround or syntax model regeneration is required.

## Source base headers during override lookup (2026-11-14)

Source member-signature lookup resolves an intermediate source base's nominal
header before following its base type. Otherwise a not-yet-declared base can
appear to inherit only Object, making a valid override lose its virtual getter
and producing query-order-dependent RAV0307 diagnostics further down the chain.
Header resolution uses the existing recursion guard and suppresses namespace
member completion; it does not eagerly bind member bodies or expose new public
semantic APIs. This is shared declaration semantics, with no target-specific
encoding change. The C# SemanticModel owns this fix until that component is ported.

## Immutable PE type index (2026-11-14)

PEMetadataAssemblyState owns assembly loading, reflection failure handling, weak
assembly caches and lazy extension indexes. It now delegates ordinary type and
namespace lookup to PETypeIndex, implemented in both C# and Raven. The index takes
an immutable list of reflection types and builds immutable dictionaries/sets;
it does not acquire a Compilation, resolve symbols or own a new global cache.
Top-level namespace lookups exclude nested types; simple-name/arity lookups retain
them. Input ordering and distinct reflection identities are preserved. Namespace
keys use ordinal case-sensitive comparison. This remains a CLR host dependency;
shared language lookup and native neoCLR descriptor indexing are separate owners.

## Function-type parameter-name recovery (2026-11-14)

Both maintained name parsers enforce the existing rule that function parameter
positions contain types without names. Invalid name-colon syntax receives RAV3600
at the original source span and is retained as skipped trivia on the preceding
parameter delimiter. This preserves full text, comments, widths and subsequent
editor positions while retaining the function-type parameter API. Tuple-valued
parameters keep their own tuple element names. Tuple-only singleton diagnostics
are not applied to a list followed by a function arrow. This is shared syntax
recovery with no target-specific semantic or metadata changes; TextMate grammar
and language-service consumers require no separate implementation change.

## Extension-property reflection grouping (2026-11-14)

ExtensionPropertyReflection has matching maintained C# and Raven implementations.
The existing public helper remains in the global namespace; its C# file is now
named ExtensionPropertyReflection.cs rather than Helpers.cs. Both implementations
retain the ExtensionPropertyGroup reference-type record and its value equality.
Grouping includes explicit-interface prefix, property name, generic arity,
receiver/index parameter signatures and value type. Method generic parameters use
ordinal identity distinct from containing-type parameters. The helper reads each
candidate's parameter array once. It retains existing filtering and does not impose
new getter/setter return-shape restrictions. This is a CLR import representation,
not a native neoCLR property metadata contract. Shared tests run on modern .NET.

## Generic-name lookahead (2026-11-14)

The C# and Raven name parsers recognize generic argument lists until their closing
angle bracket or a lexical recovery boundary, rather than imposing a 20-token
cutoff. Long tuple/function arguments and deeply nested generic names retain their
syntax shape. EOF, missing tokens, statement/block boundaries and incompatible
expression operators still stop lookahead without consuming the caller's tokens.
This is shared syntax behavior; no target policy or metadata encoding changes.

## PE parameter-conversion fallback (2026-11-14)

PEMethodSymbol retains reflection signature access and delegates primitive/array
name mapping and shortcut classification to matching PEParameterConversions helpers
in C# and Raven. Proven identity, numeric widening and object conversions retain
existing scores. Unmatched pairs return unavailable, not a definitive rejection;
SemanticModel then uses parameter symbols and normal conversion analysis. This is
necessary for array covariance, interface conversions and policy-dependent character
conversions. No new conversion is granted by the shortcut. Native descriptor
providers retain their own contracts; modern .NET tests do not prove native execution.

## PE overload-priority reader (2026-11-14)

PEMethodSymbol delegates reflection-based overload-priority reading to matching
C# and Raven PEOverloadPriority helpers. Overrides read the virtual base definition;
new-slot and nonvirtual methods read their own attributes. Missing attributes and
unavailable reflection operations return false with a zero output. This preserves
the existing MetadataLoadContext limitation for override base-definition lookup.
Shared tests exercise both implementations on modern .NET (Target=DotNet), including
metadata-only reflection. Native neoCLR priority ownership is unchanged; these
checks do not establish native execution.

## PE accessibility mapping (2026-11-14)

PESymbol delegates CLR visibility mapping to matching C# and Raven PEAccessibility
helpers. Methods, fields, constructors and nested/top-level types retain their
classification. Properties and events combine accessor visibility rather than
selecting the first accessor. Accessor symbols remain independently restricted,
so public aggregate visibility does not expose a private getter or add method.
Tests use CLR reflection and compiler import on modern .NET (Target=DotNet).
Native neoCLR descriptor visibility remains a separate contract; native execution
is not claimed.

## Native integers in explicit interface names (.NET only, 2026-12-15)

PE method, property and event import normalize C# native integer aliases in
the interface portion of an explicit implementation name before matching
constructed interfaces. For example, `INumberBase<nuint>.Zero` implements
`INumberBase<System.UIntPtr>.Zero` and stays out of ordinary member lookup.
This leaves the public `UIntPtr.Zero` field accessible. The transformation
applies to generic type arguments, including array elements, and preserves
qualified identifiers. It does not change native neoCLR metadata.

## PE explicit-interface name formatting (2026-11-14)

PEExplicitInterfaceNames now has matching C# and Raven implementations. It retains
actual generic arguments per nested type segment, generic parameter names, array
rank notation and nested-type separators. PE method/property/event import continues
to use this formatter without changing lookup policy. Its System.Type input and
CLI name representation are .NET reflection dependencies; this is not a native
neoCLR metadata naming contract. Shared C# reflection fixtures run against both
implementations on modern .NET and carry Target=DotNet.

## Documentation entry cache factory (2026-11-14)

DocumentationEmissionEntryCache is now a shared C#/Raven class with a factory
boundary. C# uses Func<bool, IEnumerable<DocumentationEmissionEntry>>; Raven uses
(bool) -> IEnumerable<DocumentationEmissionEntry>. Both primary constructors create
independent Lazy immutable snapshots for the two Markdown modes, retaining
ExecutionAndPublication, exception caching and deferred enumeration. The cache
retains identity semantics because it owns initialization state. Compilation still
owns weak cache association and supplies source/macro discovery through its adapter.
Tests execute both implementations on modern .NET; native hosting needs equivalent
lazy/threading APIs, and no native execution is claimed.

## Initializer lambda identity (2026-11-14)

SourceLambdaSymbol's C# and Raven implementations assign distinct ordinals across
the owner's declarations, using tree identity to distinguish equal source offsets
in different partial files. Generated closure names consequently distinguish
separate initializer bodies. This corrects compiler-internal identity without
changing source syntax, delegate contracts or member accessibility. Shared symbol
contracts exercise both implementations; observable runtime checks use modern .NET.
No native neoCLR execution is claimed.

## Initializer lambda lexical ownership (2026-11-14)

Lambdas bound directly within a type initializer now retain that type as their
containing type, including contextual replay and generic-lambda parameter setup.
Closure frames consequently nest under the correct type and can access its private
captured primary parameters. The fix is in shared binding; closure emission and
private-field accessibility are unchanged. Regression coverage checks symbol
ownership and observable execution for ordinary, generic and nested classes on
modern .NET. No native neoCLR execution is claimed.

## Documentation symbol collection boundary (2026-11-14)

The shared collector accepts a source namespace and a lazy sequence of additional
symbols in C# and Raven. It preserves namespace/nested-type traversal, source-before-
macro precedence, ordinal ID deduplication, implicit-symbol/accessor filtering and
XML-looking Markdown inclusion. Failed entry creation is explicitly nullable;
Raven uses a typed capture after success rather than assuming NotNullWhen flow.
Compilation supplies roots and macro semantic symbols and owns the lazy cache.
The target's existing documentation identity policy is unchanged. Modern .NET
component tests exercise iterator behavior in both implementations; native neoCLR
execution is not claimed.

## External documentation output boundary (2026-11-14)

ExternalDocumentationEmitter now has C# and Raven output cores accepting an assembly
name, output path and documentation entries. The C# Compilation partial supplies the source root and semantic-model macro
symbols and retains per-compilation lazy caches; its Raven counterpart remains
outstanding. Symbol traversal, target identity and Markdown filtering are ported
alongside output generation. Writer tests use actual temporary
files and parse emitted JSON/XML, without invoking RavenDoc.

The named manifest model serializes the same camel-case JSON schema. Its locale
array is derived from the default locale, so record equality compares scalar
content and callers cannot mutate stored locale state. File APIs, JSON and XML
are modern .NET host dependencies for now, not neoCLR-only language policies.
Native hosting will require equivalent APIs; native execution is not claimed.

## Optional-before-params validation (2026-11-14)

Shared parameter validation admits a final variadic parameter after optional
parameters. Both Raven variadic spellings retain their existing binding and
metadata representation; default arguments, expanded calls and named collection
arguments use the existing invocation pipeline. Ordinary required parameters
remain invalid after optional ones. Runtime/metadata regression validation uses
modern .NET. The binder is not yet ported; no duplicated Raven binder or target
policy exists to update.

## Documentation validation input boundary (2026-11-14)

DocumentationCommentValidator now accepts explicit ParseOptions, a syntax root
and a diagnostic bag in both C# and Raven. Its existing SemanticModel overload
remains a C# adapter; it supplies the model tree's options with the same fallback.
No semantic binding is needed by the validation core. Attachment checks, XML
parsing, Markdown fence validation and diagnostic locations retain their behavior.
Shared contracts execute both cores on modern .NET; separate semantic tests cover
the adapter. Native hosting still needs the XML API; no neoCLR policy changes or
native execution are claimed.

## Compiler-symbol documentation identity port (2026-11-14)

The symbol partial of DocumentationCommentIdBuilder now has matching C# and Raven
implementations. Source extension identity, parameter encodings and malformed-symbol
recovery remain unchanged. UsesNativeMemberIdentity continues to select namespace
ownership for neoCLR while .NET retains synthesized carrier ownership. Shared C#
contracts validate both implementations, including separately classified target
ownership tests on the .NET host; native execution is not claimed.

## Reflection documentation identity boundary (2026-11-14)

DocumentationCommentIdBuilder.Reflection now isolates CLR reflection overloads
from compiler-symbol identity policy, with matching C# and Raven implementations.
It preserves CLI documentation encodings for reflected types and members and
returns no ID for a method without a declaring type. These reflection APIs are
compiler-host dependencies, not native neoCLR metadata abstractions. Source and
native namespace identity rules remain in the symbol partial. Target=DotNet tests
execute both implementations on modern .NET; native execution is not claimed.

## Format-neutral documentation values (2026-11-14)

RavenDocumentation and its loader now have C# and Raven implementations. The model
implements value equality and hashing over provenance and ordered section and
association contents, while retaining an internal constructor and get-only public
API. The record children keep their reference-type value semantics. Immutable
collections, LINQ and hashing are host dependencies for future native hosting; this
shared API cleanup does not change target language policy. Validation executes both
implementations on modern .NET, without native neoCLR execution.

## Documentation display formatting (2026-11-14)

DocumentationDisplayFormatter now has matching C# and Raven implementations for
Markdown sections, XML rendering/fallback and optional raven-doc links. Explicit
nullable captures and XName.Get preserve the established interop boundary; this
slice does not alter target runtime policy. XML, regex and URI escaping remain
compiler-host APIs for future native hosting. Shared C# tests execute the emitted
Raven implementation on modern .NET, not native neoCLR.

## Documentation structure extraction (2026-11-14)

C# and Raven share record-class documentation models and XML/Markdown extraction
contracts, including nullable section fields, immutable entry arrays, tag-over-
heading precedence and malformed-XML fallback. Explicit XName.Get and nullable
captures preserve the existing interop boundary; imported explicit XAttribute
conversion uses the corrected shared classifier. XML, regular expressions and
immutable collections remain compiler-host API dependencies for future native
hosting. Shared extraction contracts execute both implementations on modern .NET.

## Nullable-reference conversion discovery (2026-11-14)

Compilation discovers user-defined conversion operators on the underlying
declarations of nullable reference source/destination types. Applicability still
uses annotated types, so this does not permit implicit nullable narrowing. The
selected operator receives null when its nullable parameter admits it. This is
shared semantic classification; .NET and portable lowering consume the selected
method through their existing call paths. Validation executes on modern .NET,
including imported XAttribute and source-defined operators; no native execution
is claimed.

## External documentation cache boundary (2026-11-14)

ExternalDocumentationProvider now separates PE symbol identity and assembly-location
lookup from its shared C#/Raven file cache. The PE adapter supplies the logical
member ID and a lazy physical-carrier ID callback for projected union cases. The
callback runs only when a documentation set exists and logical lookup fails. Raven
expresses it as `(() -> string?)?`; C# retains `Func<string?>?`.

Cache fingerprints retain existence, length and UTC write-time ticks for the
assembly, Markdown manifest and XML sidecar. Stable fingerprints reuse the loaded
set; individual Markdown leaf edits alone do not invalidate it. This preserves the
existing policy rather than introducing file watching. File-system APIs and
ConcurrentDictionary remain compiler-host dependencies for future native hosting.
The PE adapter remains C# pending metadata-symbol porting. Shared contracts run
against both implementations on modern .NET; native neoCLR execution is not claimed.

## Markdown sidecar loading and fallback (2026-11-14)

The C# and Raven readers share manifest interpretation, culture-parent-default-
invariant locale priority, ordinal xref validation and per-reader comment caching.
Manifest streams and JsonDocument instances are disposed before returning a reader.
The documentation set prefers matching Markdown and otherwise reads XML. Failed
Markdown lookup explicitly returns a nullable comment with NotNullWhen(true),
without changing Raven's conditional-nullability rules. Filename hashes remain
lowercase SHA-256 over UTF-8 documentation IDs without their category prefix;
category directories distinguish otherwise identical IDs. Empty front matter now
round-trips through the compiler writer/parser. File I/O, culture, JSON and hashing
remain host API dependencies; validation is modern .NET, not native neoCLR.

## External XML documentation components (2026-11-14)

FrameworkXmlDocumentationFile and XmlDocumentationMarkdownFormatter now have
parallel C# and Raven implementations. Member lookup is ordinal, preserves parsed
XElement identity, and reports failure through an explicitly nullable out parameter
annotated NotNullWhen(true). Raven callers still need explicit captures; that
attribute does not imply nullable-flow refinement. XName.Get avoids the nullable
implicit-conversion boundary in both sources. Missing, malformed, empty and
ambiguous duplicate-ID sidecars remain unavailable instead of failing compilation.
These helpers use host file I/O and System.Xml.Linq; future neoCLR hosting must
supply compatible APIs or an explicit host adapter. This is a compiler-host
dependency, not a language feature exclusivity. Validation executes on modern .NET.

## Symbol adapters for submissions and structural functions (2026-11-14)

Submission locals and synthesized macro symbols retain identity semantics in C#
and Raven. Imported submission variables forward their original symbol and state
slot; result destinations remain compiler-owned locals without member registration.
Macro documentation prefers nonblank definition text, then implementation docs,
and allows both sources to be absent. RuntimeTypeOfBinding remains a value record
of the result type, current-context getter and resolver. Structural Function
properties expose a MethodKind.PropertyGet accessor associated with the property,
not an ordinary method. This corrects compiler API shape without changing target
selection or runtime encoding. Shared tests execute both implementations on .NET.

## Synthesized type services (2026-11-14)

Default value constructors, namespace-member containers and synthesized delegate
carriers consume IntrinsicTypeServices in C# and Raven. Default constructor Unit
lookup remains lazy; delegates retain their canonical MulticastDelegate/Object/
IntPtr/Void types. Namespace containers receive UsesNativeMemberIdentity explicitly
from Compilation. Documentation IDs use that immutable policy fact, retaining the
.NET carrier and neoCLR namespace-member spelling without storing Compilation on
the symbol. Shared contracts and target-classified documentation tests execute on
the .NET host; native runtime execution is not claimed.

## Constructor initialization order (2026-11-14)

FieldInitializationPlan owns the class-before-base initialization policy used by
the .NET constructor driver and portable lowering consumed by neoCLR. Ordinary
class fields and stored-property initializers evaluate before the base constructor.
.NET stores the results immediately. The native neoCLR adapter selects
`RequiresBaseBeforeFieldStores` and delays stores until the base call returns.
Lifecycle blocks remain after the base call. Same-type delegation skips repeated initializers,
and implicit struct zeroing remains before declared initializers. Only .NET guarantees that virtual
dispatch in the base constructor observes initialized derived fields. The emitter
and portable driver are still C# bootstrap components. The shared planner is now
maintained in C# and Raven (2026-12-03); its callers supply their compilation-owned
unit symbol explicitly. Planning preserves source field order, initializer identity,
static/instance filtering and constructor-parameter ownership without depending on
Compilation. Host runtime tests and portable-plan admission are
validation of these layers, not evidence of native neoCLR execution.

For .NET constructor delegation, a spread can start a protected region
before the base or sibling constructor is called. The emitter evaluates
arguments in order and saves them through the last argument that requires
an empty stack. It then loads the receiver, restores the saved arguments
and evaluates any remaining arguments. This also applies to a primary
constructor's base argument list. By-reference arguments retain their
storage addresses.

The portable planner resolves constructor calls in `LinearConstructorCall`
after binding has supplied optional arguments. Explicit `self(...)` and
`base(...)` calls require one bound argument per target parameter. Implicit
base calls require a unique parameterless instance constructor. A synthesized
derived record copy constructor instead forwards its source to the unique
matching parent copy constructor. Missing or ambiguous targets and mismatched
argument counts produce a source-located planning failure before lowering the
receiver or arguments. Delegation to the implicit value constructor still
zeroes instance storage without calling a runtime method.

When compiling a source core, a record can be visited before the declarations
of `System.Object.Equals` and `GetHashCode`. Copy construction depends on the
record and the unit return type. The binder registers its copy constructor
independently of equality synthesis, so a positional record struct keeps its
assembly-visible copy constructor in either declaration order.

## Entry-point services (2026-11-14)

Synthesized Program/Main symbols and EntryPointSignature consume internal
EntryPointServices in C# and Raven. Program initializes its canonical Object base
and static class flags explicitly, so IsStatic, IsAbstract and IsClosed agree. The
contract supplies special types, metadata-name lookup, array construction and
UsesTargetEntryPoint. Compilation derives the latter from the existing configured
core/heap-async policy; the signature layer no longer reads CompilationOptions.
The .NET default retains async/Result bridging, while target-owned startup skips
that bridge. Command-line parameters must be rank-one String arrays with
RefKind.None. Result payload lookup exposes nullable failure outputs with
NotNullWhen(true); Raven consumers explicitly handle null because the metadata
does not imply flow refinement. Tests cover both implementations on .NET and
target startup selection on the host, not native runtime execution.

## Union case lookup ownership (2026-11-14)

Union case lookup uses UnionSymbol.DeclaredCaseTypes on the carrier and canonical
definition before consulting variants. It no longer requires a PEUnionSymbol to
honor declared cases. Metadata loading remains owned by the supplying symbol;
shared C#/Raven lookup owns normalization, ordinal matching, argument projection
and carrier-constructor selection. TryFindUnionCaseType and
TryGetUnionCarrierConstructor expose nullable failure outputs with NotNullWhen(true).
This change benefits source and imported symbol implementations independently of
target encoding. Tests execute on .NET, including imported/generic union cases;
native runtime execution is not claimed.

## Macro declaration symbol services (2026-11-14)

SourceMacroSymbol now accepts SourceDeclarationServices, matching its synthesized
nominal definition owner. The C#/Raven symbols share canonical Expand ownership,
parameter-role/ordinal mapping and constructed binding rebasing. Runtime policy
remains outside these symbols. Generated source-macro visitor dispatch is included
in the Raven project and component validation. This port preserves the existing
macro ABI and default target; it does not port or enable a native macro execution
host. Shared C# contracts execute both source implementations on .NET.

## Alias metadata forwarding (2026-11-14)

Alias wrappers now preserve NamespaceSymbol.IsModule, field RefKind and
AssociatedSymbol, method AssociatedSymbol, and property OriginalDefinition,
Parameters, ExplicitInterfaceImplementations, IsMutable and IsExtensionProperty.
These semantic contracts previously fell back to interface defaults. C# and Raven
share regression coverage. Alias names remain local names while MetadataName and
UnderlyingSymbol retain target identity; factory ordering and visitor delegation
are unchanged. This is shared compiler behavior, including logical module markers
used by neoCLR, with no new native metadata encoding.

## Native Self adapter services (2026-11-14)

Interface method and property matching consults the target's
`HasNativeSelfContract` capability before looking up the owner for
`Self` substitution. With the capability disabled, the check skips
the interface ancestry walk and does not inspect signatures or type
arguments for a marker. Ordinary signature matching still runs. When
enabled, inherited conformance uses the declaring base type until a
derived type explicitly redeclares the conformance.

NativeSelfMethodSymbol and NativeSelfPropertySymbol now consume
RuntimeSelfTypeServices directly in both source implementations. They preserve
substitution capability gating, projected parameter metadata, accessor caches and
visitor dispatch. Nullable containing-type ownership is annotated explicitly.
Compilation still supplies target-selected services; the port does not enable
native Self on the default .NET target. Adapter contracts run against C# and
emitted Raven on .NET, with existing host-side Self integration tests.

## Intrinsic symbol services (2026-11-14)

NullTypeSymbol and UnitTypeSymbol consume the internal IntrinsicTypeServices
contract in both C# and Raven. It supplies Assembly, GetSpecialType, the selected
RuntimeUnitContract and ResolveRuntimeUnitType. Compilation remains responsible
for target policy and source/reference ownership checks; the adapter does not
cache failed unit resolution or change .NET defaults. An explicit representation
continues to take precedence over lazy lookup. Configured units do not register
a synthetic namespace member. Shared emitted-Raven contracts and host-side unit
selection tests cover these boundaries, including neoCLR source ownership; this
does not claim native execution or introduce another CLI bridge encoding.

## Error recovery symbols (2026-11-14)

Error symbols and error types no longer retain an unused Compilation reference.
Their internal constructors accept the containing symbol directly; the invalid
tuple metadata marker accepts its namespace. Matching C#/Raven primary constructors
preserve identity, owner and empty recovery surfaces. Error-type Construct still
returns the same recovery symbol for every argument list. No target mapping or
native runtime encoding changes. Shared contracts execute against both source
implementations on .NET; metadata-import regressions exercise the C# compiler.

## Nullable relational operators and extension-property construction (2026-11-14)

The shared C#/Raven BoundBinaryOperator lookup now admits mixed nullable-value and
non-nullable numeric relational comparisons. Both mixed and nullable-pair forms
return Boolean rather than nullable Boolean. Their bound operators retain Lifted,
original operand types and ordinary comparison kind. The .NET emitter saves both
operands once in source order, tests nullable presence, returns false for absence,
and applies the existing underlying comparison/conversion implementation otherwise.
Decimal, unsigned and floating inclusive comparison behavior therefore stays owned
by the existing primitive emit path. This does not implement lifted arithmetic or
change Optional/Result semantics.

SynthesizedExtensionPropertySymbol.Construct now creates a
ConstructedExtensionPropertySymbol around its definition and constructed accessors,
retaining OriginalDefinition, documentation delegation and accessor-less declared
types. Both symbol classes are directly ported, retaining their symbol identity
semantics rather than becoming records. The Raven documentation callback uses a
nullable function type instead of Func. The existing restricted-setter rule uses
val with internal set; explicit caches and SetAccessors invalidation remain intact.
Validation includes the required build, 3,524 C# parity tests, eight emitted-Raven
property contracts, four emitted-Raven operator contracts, 57 focused/adjacent tests
and 146 extension-suite tests. Runtime execution uses .NET 11; core/driver builds
also cover net10.0. No native nullable-value runtime execution is claimed.


## Standard catalog loading in both source languages (2026-11-14)

FrameworkProjectionCatalog now has equivalent C#/Raven lazy resource loading,
first-match lookup and service-based method resolution. The .NET Raven project
embeds the original standard.json with the same exact manifest name; the file is
linked rather than duplicated. Compilation/PEMethodSymbol adaptation remains in
FrameworkProjectionCatalog.Compilation.cs until those dependency layers are ported.
The emitted Raven component tests exercise the real embedded resource and return
all catalog lookup groups in source order, including repeated member names.
Concurrent readers share the existing ExecutionAndPublication lazy initialization.
Missing lookups set an explicitly nullable output to null with NotNullWhen(true).
The project-built Raven catalog passes 32 shared reader/lookup/resolver contracts;
3,512 C# parity tests and 47 focused projection tests pass on the .NET 11 host.
Both C# core target-framework builds pass. This does not establish native neoCLR
execution or completion of the compiler port.

Raven intentionally rejects nullable use declarations. Both implementations test
for a missing manifest stream before entering the disposable scope, preserving the
existing empty-catalog fallback and stream lifetime without changing that language
rule. No target mapping, projection IDs or adapter validation semantics change.


## Managed manifest resources (.NET only, 2026-11-14)

`new EmitOptions().WithManifestResources(resources)` embeds resources into the
emitted assembly. Each ResourceDescription supplies an exact manifest name, a
public/private flag and a lazy stream factory (`Func<Stream>` in C#, `() -> Stream`
in Raven). The compiler opens and disposes a fresh readable stream per emission;
callers retain ownership of PE/PDB output streams. Non-seekable resource inputs
are supported. Provider and I/O failures propagate. Resource names must be
nonempty and ordinally unique; options reject null descriptions/duplicate names
without invoking providers and copy the input sequence.

The .NET backend writes aligned CLI manifest-resource data and metadata before
final PE normalization. Payloads and visibility survive core-reference rewriting
and optional portable PDB emission. Target-core option resolution preserves resource
configuration. WithBackend and WithTargetCoreLibraryIdentity retain the resource
snapshot. Resource descriptions identify factories, not resource-content values,
so they deliberately remain ordinary reference types rather than records.

The native neoCLR backend rejects this option with NEOMETA002 before consuming
providers or changing output. Native resource metadata and loader/reflection
support are future capabilities. No Raven language syntax changed.

Raven project/CLI builds carry evaluated `EmbeddedResource` items through immutable
ProjectInfo/Project snapshots as ProjectResourceInfo records. File contents remain
lazy; `ToResourceDescription()` creates the provider at the emission boundary.
The equivalent Raven record uses the same value semantics and file-stream lifetime.
Neither a workspace compilation nor a resource descriptor eagerly reads the file.

For raw files, names use `LogicalName`, then `ManifestResourceName`, then
`RootNamespace` plus the dot-separated `Link` path (or project-relative file path).
Without an evaluated RootNamespace property, the assembly name is used; an explicit
empty RootNamespace supplies no prefix. `Access` defaults to Public and also accepts
Private (case-insensitively). Names remain ordinal/case-sensitive. Duplicate names,
invalid Access and `.resx` inputs are errors. Resource XML compilation, culture-based
satellite assemblies and DependentUpon-based naming are not implemented: embed a
precompiled `.resources` file when ResourceManager data is required. No default
resource glob is added.

```xml
<ItemGroup>
  <EmbeddedResource Include="FrameworkProjections/standard.json"
                    LogicalName="Raven.CodeAnalysis.FrameworkProjections.standard.json" />
</ItemGroup>
```

The driver supplies descriptors to EmitOptions and records resource files in its
input dependency file. File I/O failures produce a driver error and remove temporary
PE/PDB files while preserving previous successful outputs. MSBuild CoreCompile tracks resource content; the compiler
state file also tracks names, link paths, access and item removal, including changes
from imported project files. Explicit native neoCLR project builds pass these same
descriptors to their backend and receive NEOMETA002 rather than silently omitting
resources. This is a current native capability gap, not language exclusivity of
resource access. The Raven compiler project links the same standard catalog JSON as the C#
compiler; its lazy catalog loader reads that assembly-owned manifest resource.


## Framework projection resolution services (2026-11-14)

FrameworkProjectionResolver consumes catalog descriptors and semantic symbols.
FrameworkProjectionServices supplies metadata-name lookup and exact source/bridge
signature checks; the C# Compilation adapter owns PEMethodSymbol reflection.
The shared C#/Raven resolver filters receiver/member identity, checks projection
attribute IDs and Raven.Core ownership, validates generic arity, constructs the
container/method, verifies the resolved extension receiver and creates projected
method symbols. Every existing rejection preserves its projection ID and reason.

Shared tests cover all ten existing failure branches, successful projection,
generic argument order, member filtering before lookup, original receiver
identity and ordinal attribute IDs. Host catalog loading and TryGetStandard remain
in C# pending Compilation/metadata integration; the resolver does not access a
Compilation or silently select a different target. Component validation runs on
.NET, not native neoCLR.


## Framework projection signature identity (2026-11-14)

FrameworkProjectionSignatures isolates the .NET reflection format used for exact
catalog validation from PEMethodSymbol lookup. The C# and Raven versions consume
MethodBase/ParameterInfo/Type; by-reference parameter prefixes, constructor return
shape, owner spelling and ordinary generic signatures retain existing behavior.

Nested generic type names preserve each declaring level, using `+` between levels
and assigning type arguments to that level, for example `Outer<System.Int32>+Inner<System.String>`.
A non-generic nested leaf retains its name after a generic owner. Rank-one
non-vector arrays use `[*]`; vectors use `[]`, and higher ranks use commas. The
previous formatter discarded nested names and collapsed the two rank-one shapes,
so exact signature checks could conflate different types.

This is a .NET-only reflection representation for framework projection catalog
validation. It does not define Raven source type syntax or native neoCLR metadata.
Tests execute the same reflection cases against both implementations on .NET.


## Framework projection catalog reader (2026-11-14)

FrameworkProjectionCatalogReader consumes a caller-owned Stream and returns
immutable descriptors. Matching C#/Raven implementations preserve case-insensitive
JSON property matching, exclusion of blank IDs and all duplicate ordinal IDs,
input order for remaining entries, source member-name extraction and empty
exception arrays when absent. Malformed JSON retains System.Text.Json exceptions;
reading does not dispose the stream. The existing version/descriptor acceptance
policy is unchanged.

Resolution/failure models remain record structs; descriptors and exception
mappings remain reference records. JSON input objects retain init-only properties
and their existing default values. Shared tests execute deserialization into the
emitted Raven types, record equality/hash behavior and C# with-expressions over
a Raven record. Embedded resource ownership, reflection-based signature matching
and catalog resolution remain in the C# host and are subsequent port dependencies.
This is a .NET-hosted port, not native neoCLR JSON/runtime support.


## Extension-receiver lookup and projections (2026-11-14)

Matching C#/Raven lookup preserves provider ownership. Method receivers first
exclude projected methods, then use operator/extension receiver parameters,
original-definition or current-owner providers, source-container parameter mapping
and finally type-level receiver facts. Providers receive the actual member view;
the shared layer does not reinterpret provider results by generic ordinal.

During classification each method resolves its declared receiver once.
Explicit extension and operator receiver queries use the first semantic
parameter through `IMethodParameterInfo` when available. If the provider
cannot supply that type, a successful zero count establishes an empty
signature. A missing count or an unreadable first parameter in a nonempty
signature leaves the receiver kind undetermined. Discovery excludes such
candidates from static lookup. A method explicitly marked as an extension
still has instance kind without needing to read its signature.

Property lookup prefers getter, setter, explicit source-property receiver,
container receiver and finally a property-aware provider. An explicit source
property decision remains authoritative even when its receiver is absent.
Property classification reuses the preferred accessor classification. It
consults the setter for a receiver when the getter has none. An unreadable
accessor signature does not establish a static property. Symbol
lookup dispatches to the appropriate member/type overload without member scans
or attribute binding.

ProjectedMethodSymbol retains adapter identity and metadata while presenting the
receiver-owned surface. Instance projections remove the first receiver parameter;
static projections retain parameters. Projected members do not themselves expose
an extension receiver. Shared method classification serves the existing C#
extension properties and the C#/Raven projected wrappers. Catalog projections
remain non-generic; Construct rejects nonempty type arguments. This slice ports
lookup and its projection dependency, not all extension-property declarations or
the full framework projection catalog. Validation runs on .NET.


## Extension-receiver substitution (2026-11-14)

SymbolExtensions.SubstituteTypeParameters now has matching C# and Raven sources.
The helper preserves unchanged type identity, reconstructs changed named types
from their definition, and retains array rank/fixed length, ownership and
indirection shape. Nullable reconstruction uses ApplySubstitutedNullability so an
explicit ABI projection survives replacement; an already-nullable replacement is
not wrapped again.

Structural shapes dispatch before nominal named-type substitution: callable
shapes own signature reconstruction, union/intersection helpers normalize changed
constituents, and tuple substitution preserves logical names and runtime storage.
The previous extension helper silently left type parameters inside these shapes.
This is shared semantic substitution, not a new runtime representation. Nominal
.NET tuples and neoCLR structural tuples/functions/intersections are covered by
separately classified tests; all validation here runs on .NET. Native backend
capability restrictions are unchanged.


## Expression conversion services (2026-11-14)

BoundExpressionConversions separates expression-dependent constant narrowing from
Compilation/Binder through ExpressionConversionServices. The shared C#/Raven
algorithm preserves an existing implicit conversion, evaluates eligible integer
constants and accepts only implicit constant-conversion fallback. Enum candidates
include wider integer types; normalized nullable enum destinations retain the
original destination for classification. Ordinary literal semantic types are not
mutated. The port includes null-preserving literal-type unwrapping.

The C# Compilation adapter owns ordinary classification (including the requested
user-defined conversion flag), explicit Nullable<T> normalization, syntax-based
checked context and assembly-owned LiteralTypeSymbol construction. Its constant
classification always disables user-defined conversions. Those host services
remain to be ported with Compilation/Binder; the Raven helper does not claim a
complete compilation pipeline. Target conversion policy stays in classification;
this slice changes neither default .NET behavior nor native neoCLR encoding.


## Numeric constant evaluation (2026-11-14)

BoundNumericConstantEvaluator is maintained in C# and Raven. It consumes resolved
bound nodes and a checked-context callback; Raven expresses that callback as
`(BoundExpression) -> bool`. Binding owns syntax/context lookup. Evaluation does
not invoke user-defined operators or conversions. Integral arithmetic uses
BigInteger before storage-range checks; decimal overflow and floating behavior
remain distinct. Resolved System.Char conversions use unsigned 16-bit storage,
normalizing character operands before floating/decimal conversion.

These are shared language rules, independent of backend encoding. Native-width
constants retain the existing portable 32-bit restriction and native shifts
remain unsupported here. Grapheme character policy is still owned by conversion
classification. Validation executes on .NET, not native neoCLR.


## Overload resolution pipeline services (2026-11-14)

OverloadResolutionServices extends selection services with the optional logger,
explicit-syntax type-argument fallback, candidate inference and applicability.
The adapter preserves binder/compilation ownership; the pipeline owns candidate
order, arity rejection, constraint-failure tracking and log construction. Logging
remains optional and comparison collections are allocated only when enabled.
When explicit arguments are missing, the first distinct candidate resolves
them from the call syntax after checking cancellation. All candidates of
that call reuse the result, even if it is empty. A new resolution performs
its own lookup. Empty candidate sets, cancellation before inference and
nonempty caller-supplied type arguments skip the fallback.

Method-group invocation keeps argument preparation and successful calls
in separate binder-local caches. Both use the same syntax, receiver type
and ordered candidate identities. Completed calls also include the target
type and selected method. A speculative bind with diagnostics suppressed
bypasses both caches. Prepared argument hints exclude incompatible
extension receivers, but the full candidate list remains available to
overload resolution.

The resolver shares one inference service across the candidates and
specificity comparisons for a single call. Bounds, constraint failures
and comparison logs remain candidate-specific. Diagnostic cancellation
is checked through the binder’s semantic model when present. The global
binder has no semantic model and can still resolve overloads.

## Candidate selection services (2026-11-14)

OverloadCandidateSelection owns priority-group pruning and candidate comparison.
Its scoped service supplies declared priority, lookup/declaring-type identities,
specificity and cancellation. The resolver adapter retains the argument/receiver
context used by specificity. Selection compares each remaining candidate against
the set, preserving undominated ambiguities independently of enumeration order.
The worst case is quadratic in the priority-filtered candidate count; the cheap
score/extension/expanded-form comparisons precede specificity. These shared rules
apply to both target paths without changing .NET defaults or native encodings.

## Argument evaluation services (2026-11-14)

ArgumentEvaluationServices supplies expression conversions and the existing
function/callback inference services, plus method-group candidate construction,
logging and cancellation. IsUninhabitedVoid remains owned by the resolver's
Compilation-backed adapter: a selected unit runtime contract may inhabit CLI void.
The shared evaluation algorithm must not infer this policy from a target name or
assume every metadata void is uninhabited. The adapter retains binder context for
constant-sensitive conversion checks. Both C# and Raven implement evaluation;
.NET remains the default and no new native runtime encoding is introduced.

## Overload applicability services (2026-11-14)

OverloadApplicabilityServices separates candidate placement and collection
expansion from expression evaluation. The algorithm preserves receiver-first
checking, parameter-order evaluation of mapped arguments and collector source
order. The resolver adapter retains the binder callback, expression conversion
context and log destination for one applicability check; it introduces no shared
mutable compiler state. Argument evaluation is still implemented in the C#
resolver and is the next porting dependency. .NET remains the default; shared
placement rules do not introduce neoCLR runtime APIs or bridge encodings.

## Callable compatibility boundaries (2026-11-14)

MethodGroupCompatibility owns constructed-signature checks; its services retain
candidate construction, conversions and cancellation. Overload resolution and
Binder method-reference validation use the same by-ref invariance and return
rules. Existing value-conversion adapter behavior and unit/void bridging remain.
AsyncDelegateCompatibility reuses AsyncReturnTypeUtilities for Task/ValueTask
result extraction. A concrete contextual async return determines the lambda's
builder shape; unresolved generic results still infer from the body. Replay
uses the same extraction utility. Binder is not yet ported; both shared helpers
are implemented in C# and Raven. These changes add no native neoCLR async API
or encoding and leave .NET as the default.

## Overload specificity services (2026-11-14)

OverloadSpecificityServices supplies expression-sensitive standard conversions,
extension classification, cancellation and UsesInhabitedDelegateResults to the
ported comparison algorithm. The resolver adapter delegates policy to the
existing Compilation/target contracts; neither the port nor the service changes
the .NET default or native unit-result behavior. Framework delegate/span/collection
recognition uses namespace ancestry rather than shortened display text. Argument
occurrence matching consumes complete BoundArgument values once, independently
of bound-expression object reuse. Shared contracts cover both result policies;
modern .NET validation is not native neoCLR execution evidence.

## Expression-tree identity (2026-11-14)

ExpressionTreeTypes owns recognition of the framework expression-tree wrapper
and callable delegate extraction. Shared binding, conversion, semantic lookup,
overload and lowering paths no longer infer framework behavior from an arbitrary
`Expression<T>` name. The helper is ported to Raven with the same namespace,
arity and delegate checks. This adds no native neoCLR expression-tree support
and changes no target capability; .NET remains the default. Outer wrapper
nullability is inspected without silently making a nullable delegate argument
non-nullable. Open wrapper recognition does not invent a delegate signature.

## Method type inference service boundary (2026-11-14)

MethodTypeInferenceServices separates generic inference orchestration from scoped
binder responsibilities: constraint preparation, cancellation, callback binding
and extension receiver classification. The resolver retains those operations in
its adapter; the shared algorithm owns argument mapping, inference bounds and
final type-argument selection. Params conversion policy remains supplied through
the existing services. This adds no target capability or runtime encoding.

## Discarded conditional control flow (2026-11-14)

SemanticModel control-flow analysis walks source branches for discarded `if` and
`if let` expressions, including those in match-arm blocks. Synthetic unit tails
introduced by binding cannot reopen a path after an explicit return. Ordinary
expressions continue to use their bound abruptness facts, preserving runtime
fault contracts and target-independent endpoint semantics. No public cache API,
runtime capability or backend representation changes.

## Method-group inference service boundary (2026-11-14)

MethodGroupInferenceServices supplies the selected structural-function capability,
inference matching and binder-dependent generic candidate inference. The resolver's
scoped adapter retains Compilation/Binder ownership; the shared helper handles
candidate argument construction, speculative evidence and failure propagation.
The contract does not add a runtime capability or alter backend encoding.

## Params inference service boundary (2026-11-14)

ParamsInferenceServices extends the existing inference matching services with
expression-sensitive conversion classification. Compilation delegates that
operation to BoundExpressionConversions, retaining constant-value conversion
policy. Shared params inference owns speculative bounds and normal/expanded
form selection; ParameterCollectionTypes owns array/enumerable shape recognition.
The extraction introduces no target capability or runtime encoding.

## Async return service boundary (2026-11-14)

CallbackInferenceServices combines these async services with existing inference
conversion/special-type services for selected-callback inference. Callable target
selection remains in the resolver. The shared helper preserves exact parameter
bounds and async result normalization, including structural callable return shapes;
this adds no runtime capability or backend encoding.

AsyncReturnTypeServices supplies canonical special types, the error type, metadata
lookup and the selected RuntimeIterationContract to the shared async-return
utilities. Compilation retains ownership of those values. ReturnTypeCollector
continues to inspect bound returns and tail values; nested lambda bodies do not
contribute to the enclosing return type. The C# and Raven implementations share
these semantics and preserve Task/ValueTask shapes rather than wrapping them twice.

Runtime iterator recognition still requires the explicit AllowGeneratorBodies
capability, the configured assembly, an interface definition and one type argument.
No async backend or generator capability is enabled by porting the helpers. Shared
component tests and runtime-contract semantic tests execute on .NET; they are not
native neoCLR generator execution or a change to the CLI bridge.

## Disposal service boundary (2026-11-13)

`UseDisposalServices` supplies the selected `RuntimeDisposalContract`, metadata
type lookup and canonical special types to the shared disposal algorithm. Its
Compilation adapter retains local-assembly lookup for a contract owned by the
compilation and preferred-assembly lookup otherwise. With no contract, ordinary
.NET interface lookup remains unchanged. The service boundary does not select
an exception model or infer the compiler host from the output target.

On targets with exception unwinding, `UseDeclarationLowering` builds one
protected scope per acquired resource, including comma-separated declarators.
The synchronous lowerer and async normalization share this algorithm.
`UseLoweringServices` adds bound node types for null guards and pin cleanup.
Reference cleanup uses an `is not null` pattern, so a resource cannot
override the guard with its own comparison operators. Async normalization
marks lifetimes for the state machine.
Targets selecting `UseExceptionHandling = false` keep their explicit scope-exit
path and share only the individual cleanup operation.

For resources hoisted into state-machine fields, `AsyncCleanupLowering`
uses those services to resolve disposal and build the blocking call.
Normal completion, cancellation and captured faults traverse fields in
reverse acquisition order. Scope exits visit only the resources being
left. Reference fields retain their null guard and the field is cleared
after disposal. A captured fault marks the machine finished before
cleanup and passes the caught exception to the selected builder. The
cancellation path cleans up before marking the machine finished and
invoking the cancellation method selected by the target protocol.

Both maintained implementations preserve async preference and synchronous
fallback, configured protocol validation, void-to-unit await results and
receiver-address requirements for blocking cleanup. Shared C# contracts run
against both implementations on modern .NET; they do not prove native neoCLR
cleanup execution. This refactoring changes no CLI bridge encoding or runtime
contract configuration.

## Async rethrow support (2026-11-13)

Bare rethrow in a suspending catch, and exception propagation through a
suspending finally, require preserved exception state. The .NET
async protected-region lowerer uses
`System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(Exception)` and
its instance `Throw()` method. Ordinary synchronous handlers use CLR rethrow and
do not need this helper API. Native backends must provide equivalent exception
state when adding handler/suspension support; compiler-host `Optional`/`Result`
preferences do not change the source program's exception behavior.

State-machine attribute constructor lookup matches the one-`System.Type`
parameter signature within the attribute's own reflection context. Mixing a host
`System.Type` with a metadata-load-context attribute type previously failed while
emitting async methods against reference assemblies.

## Deeply nested source types (2026-11-13)

CLI type-builder discovery uses recursive type enumeration, including helper
classes nested more than one level deep. Their members are registered before
method bodies reference them. Previously, shallow member enumeration could
leave a deeper method without a builder and fail emission. This is an emission
correctness fix, with no new runtime contract or metadata encoding. It applies
to the common CLI generator; native neoCLR execution has not been validated.
The code generator has not yet been ported to Raven, so the fix currently lives
in the maintained C# bootstrap and enables the direct Raven optimizer port.

## Generic function signatures under investigation

The [generic function method investigation](generic-function-methods.md) describes
author-directed `func name: T` for open generics, a function-type metadata reference
and explicit argument representation. This is proposed target-aware binding and
lowering, not an enabled capability or configuration change. Ordinary .NET defaults
remain unchanged.

## Structural callback overload specificity (2026-10-28)

On Raven `codex/neoclr`, generic overload specificity now descends into native
structural function parameter and return types. A callback returning `Task<T>`
selects the async-unwrapping `Task.Run` overload without explicit type arguments,
just as nominal delegates do on .NET. This is a binder correction, with no
Task-name special case, Runtime Contract switch, or metadata/ABI change.
The semantic model reports the selected constructed method. Existing native
Function signature transport remains in use; legacy CLI delegate projection
and its restrictions are unchanged. The native backend consumes the selected
method through existing metadata; no new bridge encoding or replacement is
needed. This does not address unrelated capture/emission limitations.


Validation (2026-10-28, macOS ARM64): the reduced Box<T> callback repro passed
on .NET and failed on neoCLR before the fix in both declaration orders. After
the fix, 21 focused structural-function/overload/Task.Run tests pass. The broader
overload suite remains 419 passed and the same two pre-existing extension
lowering-trace assertion failures (nested query pipelines and nested extension
invocations). Native HTTP emission without explicit type arguments succeeds;
80 fanout requests pass across sync/concurrent GC and baseline/shared queues.
See neoCLR `docs/validation/task-overload-20261028` for integration evidence.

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


See [native structural type and pattern lowering](neoclr-structural-lowering.md) for the source-to-metadata and runtime operation map.

The planned general model is a **runtime/platform contract** governing semantic
rules, available types, representations, supported features, compatible symbol
sources, and one or more code generators. See the
[selection and compatibility design](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/architecture/runtime-platform-contract-design.md).
The CLI-oriented options documented below are existing implementation mechanisms;
they do not require every future symbol source to use metadata or CLI assemblies.

The neoCLR bridge is a temporary transport, not the native platform specification.
See the [bridge behavior and replacement inventory](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/neoclr-cli-bridge.md) for current
encodings, limitations, semantic distinctions and branch-qualified exploratory evidence.

## CompilationOptions presets and planned configuration

The public configuration type remains `CompilationOptions`. The agreed direction
is TargetPlatform (coherent loader/codegen selection), LangVersion (Raven source
version), Contract (platform mappings), and Features (requested optional features).
See the [API direction](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/architecture/runtime-platform-contract-design.md#agreed-compilationoptions-api-direction)
for ownership and validation stages, including language settings shared with
parsing. These four settings are not yet implemented as a unified public API.

`CompilationOptions.DotNet` is implemented as an explicit-reference preset. It
selects no framework version and resolves no packages. The supplied references
provide the core identity for both binding and emission. See
[metadata import](metadata-import.md#net-compilation-preset) for examples,
compatibility with existing constructors, and validation limitations.

`CompilationOptions.NeoCLR` and `RavenTargetPlatform=NeoCLR` select the experimental
CLI bridge profile described below. This still uses CLI metadata and emission;
a native loader/backend and a complete capability matrix are not implemented.

Known metadata-core initialization failures now report RAVT004 through compilation
diagnostic collection and Emit, without writing output or manufacturing a partial
semantic environment. This fatal error cannot be suppressed or downgraded.
Syntax-only diagnostics remain available without target references. Direct semantic
queries still require successful setup; later metadata import failures are outside
this initial diagnostic boundary.

## Configuration validation before loading

The .NET runtime contract checks configuration-only contradictions before
compilation diagnostic collection or emission opens a metadata session:

- An explicitly selected emission core must have compatible explicit import
  settings. In discovered-core mode, its actual identity is checked after loading.
- A unit contract must provide an assembly and type name and select that same
  assembly as the explicit target core.
- A typeof contract must provide assembly, type-info interface and context names.

These checks report RAVT003 before a missing-core RAVT004 can obscure the
configuration error. For the neoCLR profile, profile consistency is checked first. Remaining checks run
in core-selection, unit, then typeof order and
return the first error. They require no reference I/O or imported symbols.
Diagnostic collection stops on the contradiction, and emission writes neither
output stream, including when precomputed diagnostics are supplied. These
configuration failures remain errors even if suppression or severity overrides
are requested. Syntax-only diagnostics remain independent of target configuration.

Successful configuration validation does not establish target availability or
contract compatibility: core discovery, unit type shape, and typeof provider
members are still checked using loaded symbols. Named import/core matching retains
its existing policy. Direct semantic queries have not acquired a new configuration
validation API; this early boundary applies to diagnostic collection and emission.

## Emission and precomputed diagnostics

`Compilation.Emit` binds and validates its own compilation before entering a
backend, including when internal callers supply precomputed diagnostics.
Workspace diagnostics can originate from a separate analysis compilation and do
not establish that the emitting compilation's bodies have been bound. Supplied
analyzer diagnostics are preserved and duplicate compiler diagnostics are removed.
Source errors prevent backend invocation and leave output streams untouched.
This boundary is shared by .NET, neoCLR and explicitly supplied emission backends.

## Binding capabilities and special-type ownership

The recursive type binder receives lexical lookup from `TypeBindingHost`
and compilation services from `TypeBindingRuntime`. The latter exposes
the selected target's capabilities and type factories, including carrier
construction. The .NET compilation adapter resolves the arity-specific
`System.Union` definition. Structural union binding skips that lookup.

Target contracts expose internal availability decisions for function-type methods,
`ReturnType<T>` projection, intersection types and the `char` keyword. Availability
is distinct from structural runtime representation. .NET remains the default:
`ReturnType<T>` is ordinary name lookup, `char` retains `System.Char`, and `A & B`
remains valid as generic-constraint conjunction syntax. neoCLR opts into the
exclusive features and maps its character special type to `System.Character`.
Both binding and `Compilation.ResolvePredefinedType` consult the same char policy.

With grapheme characters enabled, the portable planner requires a unique
public static `FromString(string)` factory returning the selected character
type. Literal patterns and binary comparisons use the same unique typed
instance `Equals` method. Missing or ambiguous contracts decline the plan.
The compiler preserves the literal text without normalization. A binary
comparison can propagate an empty-stack boundary to the first operand.
The second operand evaluates while the receiver address is pending.
These checks leave the default .NET character profile unchanged.

After successful lookup, the contract can normalize semantic type identity and
its named definition. The neoCLR contract owns selected Object/unit owners and
source RuntimeTypeHandle canonicalization, selected source-primitive member
lookup, and the existing unit-pointer CLI bridge mapping. The .NET contract
retains optional CLR-void-to-unit projection. Contracts receive semantic symbols,
not syntax or binder result objects, and do not cache symbols across compilations.

Shared binding retains name lookup, type argument inference, constraint checking,
source declaration setup, failed-result handling and diagnostics. Function
projection construction and function-method validity checks remain shared
semantic algorithms, gated by explicit capabilities. No public API or Runtime
Contract option was added; grammar and language-service entry points are unchanged.
See [bootstrap boundary validation](architecture/bootstrap-target-boundaries.md#third-slice-feature-capabilities-and-special-types).

## Portable index and range construction

`LinearIndexValues` requires a unique matching member for each construction.
`FromStart` and `FromEnd` take an integer. `StartAt` and `EndAt` take an index.
These factories must be static and non-generic, take a by-value argument
and return the requested type. A complete range uses the two-index
constructor. An unbounded range uses the static `Range.All` getter.
Missing or ambiguous matches reject the original expression.

For inclusive upper bounds, construct the end index once after the start.
Read its instance `Value` and check for overflow before adding one, or for
zero before subtracting one from a distance measured from the end. Use the
configured runtime failure function when present.

## Array range-access contracts

Array range syntax, bound evaluation, conversion to `System.Range`, rank checks
and source diagnostics remain shared binder responsibilities.
`ElementAccessBinding` binds all indices in source order before returning
the first error. Reads and both simple and compound writes check the
array rank at the access site. A mismatch reports RAV0021 once.
For multidimensional arrays, the binder also reports RAV0021 for an
inline from-end index or a coordinate of type `System.Index`. Only the
one-dimensional array path resolves such indices against the length.
A rank-one range read uses the target slice contract, while assigning to
that slice reports RAV0131. The binder asks
`Compilation.ResolveArraySliceMethod` for a semantic method symbol; the selected
runtime contract owns runtime-helper resolution and result-shape requirements.
No backend switch or new public semantic API is exposed to language services.

`DotNetRuntimeContract` selects `RuntimeHelpers.GetSubArray<T>` and retains its
existing helper signature policy. `NeoClrCliRuntimeContract` selects `GetSlice<T>`
and requires a ref-like `System.Span<T>` result with the array's element type.
Missing or incompatible native helpers do not fall back to the .NET array-copy
helper. Resolution is lazy and uses the current compilation's symbols; target
contracts do not cache symbols across snapshots. No configuration, metadata
encoding, default target or language grammar changes accompany this extraction.

See the [bootstrap boundary review](architecture/bootstrap-target-boundaries.md#second-slice-array-range-access-policy)
for validation and the remaining copy/view semantic review.

## String range-access contracts

`Compilation.ResolveStringSliceMembers` delegates runtime API selection to the
selected target contract. The .NET contract resolves `String.Length`,
`Range.GetOffsetAndLength(int)`, its integer offset/length result fields, and
`String.Substring(int, int)` from the current compilation. Missing required API
shapes produce the existing indexing diagnostic; no host reflection fallback is
used. Binding captures the receiver and range once, in source order, then applies
the resolved members through ordinary bound calls. There is no new bound node,
public API, configuration option, or default-target change.

The neoCLR contract currently declines this operation. This is a native string
runtime gap, not a permanent language restriction or a new CLI bridge encoding.
Native support must define its own string slicing contract before claiming parity.

## Span range-access contracts

On .NET the compiler uses the span indexer for element access and
iteration. The indexer returns a managed reference and performs the
bounds check. Iteration loads the element through that reference. This
avoids arithmetic on managed references, which failed IL verification
in the Raven interpolation scanner. The span tests cover reference
and value elements, mutation and invalid indices.

`Compilation.ResolveSpanSliceMembers` delegates recognition of `Span<T>` and
`ReadOnlySpan<T>` and their runtime APIs to the .NET target contract. It resolves
`Length`, `Range.GetOffsetAndLength(int)` and `Slice(int, int)` from the selected
compilation. Both string and span slicing use the internal
`RuntimeRangeSliceMembers` description and shared receiver/range capture. Span
receivers are passed by address to their instance operations; slices preserve
underlying storage rather than allocating an array copy.

The default contract declines span slicing. No neoCLR native span implementation
or new bridge encoding is claimed. The .NET regression suite checks bounds,
inclusive/from-end syntax, aliasing and evaluation count; the Raven string-decoder
port exercises `ReadOnlySpan<char>` slicing as a compiler workload.

## Current target composition

`Targets.CompilationTarget` composes the selected runtime contract and semantic
metadata loader from immutable compilation options. .NET remains the default.
The neoCLR profile uses `NeoClrCliRuntimeContract`; explicit native metadata mode
selects `NativeSemanticDataLoader`, while CLI compatibility inputs retain the
composite loader. Native mode requires semantic references exclusively.

`DotNetCompilationServices` owns .NET metadata-session reuse, lazy reflection
projection, host-runtime handles and the default CLI emitter. A native semantic
import does not open that metadata session. `EmitOptions.Backend` remains the
explicit native artifact-production boundary. Configuration and resolved-contract
checks run before either backend writes output, including macro-plugin emission.

Compilation retains language binding, semantic lookup, per-snapshot symbol caches,
diagnostic reporting and the compiler-owned Unit symbol. Runtime contracts own
special-type mappings and runtime protocol policies, including configuration and
post-load validation. Moving composition does not change those policies or their
public options. The compiler host and selected target remain distinct: host
reflection services are compatibility APIs, not native semantic metadata.

This is an internal responsibility split, not a public provider registry or a
completed portable compiler host. Existing reflection-facing compilation APIs and
native policies inside CLI-named contracts still need review. See
[target boundaries before bootstrapping](architecture/bootstrap-target-boundaries.md)
for ownership, remaining work and independent target validation.

## Context-owned typeof (experimental, 2026-09-17)

`CompilationOptions.WithRuntimeTypeOfContract(new RuntimeTypeOfContract(
assemblyName, typeInfoTypeName, contextTypeName))` opts language typeof into a
runtime-owned descriptive interface. Projects use RavenTypeOfAssemblyName,
RavenTypeOfInfoType and RavenTypeOfContextType. All three are required together.
The neoCLR POC selects Probe, System.Introspection.TypeInfo and
System.Runtime.RuntimeContext; these names are configuration, not binder policy.

The contract names public nongeneric top-level types in one assembly: an interface
and a class with public static Current returning that class, and a public instance
GetTypeInfoFromHandle(System.RuntimeTypeHandle) returning exactly the interface.
Source providers and referenced providers are resolved through compiler symbols,
without loading a runtime implementation into the compiler. Invalid/partial
configuration reports RAVT003 rather than silently selecting the host System.Type.

Binding and semantic-model type information report the interface. Ordinary
expression emission acquires Current, loads the type token and invokes the
resolver. The receiver precedes the handle on the CLI stack. Existing generic
type-token handling is retained. Default .NET projects still use System.Type's
static factory. Compiler-synthesized System.Type expressions and sizeof retain
their existing behavior. Optional copies preserve the contract, and changes to it
prevent reuse of incompatible incremental semantic state.

The CLI code generator caches the validated provider symbols for one emission.
Each language query still reads the current context at runtime. For a generic
parameter T, `nameof(T)` returns the declared name, `sizeof(T)` uses the size of
the actual type argument and `typeof(T)` passes its handle to the configured
provider. The default .NET path shares the cached `Type.GetTypeFromHandle`
lookup with exact union payload checks. Those checks always use CLR type
identity, including when a custom provider is configured.

No syntax, grammar or TextMate change is required; editor semantic requests see the
same bound result type. This slice covers executable typeof expressions, not
custom-attribute or expression-tree representation with alternative descriptors.
The target owns provider identity, equivalence, lifetime and implementation hiding.

Compared with the ordinary CLI/.NET Type.GetTypeFromHandle contract, the context
path makes the execution universe explicit and separates descriptive API shape
from executable capabilities. It costs a new target contract and coordinated
runtime/reference migration; it is not a drop-in binary compatibility change.
The generic mechanism is a deferred candidate for independent main-based validation;
neoCLR policy and fixtures must not be merged wholesale from the experiment branch.

Validation uses RuntimeTypeOfContractTests for semantic type, emitted interface
return shape and observable execution, with TypeOfExpression tests protecting the
default behavior (23 tests passing on .NET 11, including a referenced provider).
The neoCLR integration adds an actual source typeof(Date)
execution test and handle-equivalence checks. These results do not claim .NET
Framework or NanoFramework execution or full cross-context Emit composition.

## Storage constraint validation (2026-09-30)

Storage binding validates ordinary generic argument constraints recursively
through constructed arguments, containing types, arrays, nullable types, and
by-reference types. Failures use the existing constraint diagnostic and an
error type; no new metadata encoding or Runtime Contract option is introduced.
This fix was extracted from the parked intersection experiment without its
syntax, semantic symbols, or target-specific policy. Focused tests use ordinary
CLI contracts on modern .NET; they do not establish execution compatibility
with .NET Framework, NanoFramework, or neoCLR.

In the current CLI implementation, a Runtime Contract option describes a
compiler-facing requirement supplied by a target's CLI metadata. A target profile
selects contracts and reference assemblies; it does
not require a separate binder or emitter for each framework. These options are
independent of source syntax and are opt-in. Unconfigured compilations retain
Raven's normal .NET behavior.

| Requirement | Compiler option | Default |
| --- | --- | --- |
| Metadata universe | `MetadataImportOptions` | Reference-pack selection with host-assisted dependency discovery |
| Emitted core identity | `TargetCoreAssemblyName` | Normal .NET emission |
| Iteration protocol | `RuntimeIterationContract` | .NET interface/pattern iteration |
| Propagation carrier protocol | `RuntimePropagationContract` | Existing Raven carrier conventions and .NET exception behavior |
| Unit value representation | `RuntimeUnitContract` | Raven's `System.Unit` value representation |

Read [metadata import and core selection](metadata-import.md),
[iteration contracts](runtime-iteration-contracts.md), and
[propagation contracts](runtime-propagation-contracts.md) for their validation rules.
Selecting a protocol does not select an exception model, disposal policy, array
variance rule, or generic array representation. Those require separate decisions.
Runtime-specific profiles and deviations should remain independently testable.

## Unit value contract

With no unit contract, the compiler exposes a single synthesized `System.Unit`
in the source namespace. Symbol construction registers both the namespace (if
needed) and the unit type. A configured representation does not add a synthetic
unit member alongside the selected type.

The target contract controls source ownership through `AllowsSourceUnit`.
.NET searches references only. neoCLR first checks the source assembly when
its name matches the configured owner. Otherwise lookup uses the first reference
with that exact name. During declaration, a source lookup can temporarily return
a type from another assembly. The compiler rejects that result and permits a
later lookup once the source declaration is available.

`RuntimeUnitContract(AssemblyName, TypeName, MapClrVoidToUnit = false)` selects a top-level, non-generic, empty value type in the
explicitly selected metadata/emission core. For example, a .NET reference set can
select `System.ValueTuple` from `System.Runtime`:

```csharp
options = options
    .WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))
    .WithTargetCoreAssemblyName("System.Runtime")
    .WithRuntimeUnitContract(new RuntimeUnitContract("System.Runtime", "System.ValueTuple"));
```

`CompilationOptions.WithTargetCoreAssemblyName(name, runtimeUnitContract)` also
accepts an explicit unit contract in the same copy operation. A non-null contract
replaces the previous selection; omitting it (or passing null) preserves the
previous unit contract. Use `WithRuntimeUnitContract(null)` to clear that selection.
This copy behavior is shared by .NET and neoCLR configuration; it does not bypass
target validation or infer unit ownership from the new core name.

The corresponding evaluated project properties are:

```xml
<RavenMetadataCoreAssemblyName>System.Runtime</RavenMetadataCoreAssemblyName>
<RavenTargetCoreAssemblyName>System.Runtime</RavenTargetCoreAssemblyName>
<RavenUnitAssemblyName>System.Runtime</RavenUnitAssemblyName>
<RavenUnitType>System.ValueTuple</RavenUnitType>
```

The compiler and project-backed language server consume the same options. Partial,
missing, reference-type, or stateful unit selections produce `RAVT003`; they do not
fall back to `System.Unit`. Optional copies retain the contract, and changes invalidate
incremental semantic-state transfer.

The language still has a unit expression `()`. When its value is needed, storage,
arguments and generic payloads use the selected value type. An ordinary no-result
call still returns CLI `void` and leaves no value on the evaluation stack. Using
such a call as a unit-valued expression materializes the selected empty value after
the call; discarding the call does not manufacture a value to pop.

The Reflection.Emit implementation currently uses an intermediate Unit structure.
Target emission replaces that structure's value references and literals, removing
its definition from the final assembly. This is compiler implementation machinery,
not an additional platform type. It does not change the default .NET representation.
Public members of the synthesized Unit implementation are not automatically members
of the selected type; unsupported use is rejected during target emission. Libraries
must be compiled with compatible contracts rather than assuming a consumer can
reinterpret another assembly's distinct Unit definition.

The general regression uses a normal .NET empty value type and executes the emitted
program on .NET. A target choosing a type with additional semantics must validate
those semantics and its runtime separately. In particular, this mechanism does not
make nominal Void values or Void generic arguments valid on the .NET CLR.

## Generic async unit results

`Task<unit>` and `ValueTask<unit>` bind explicit unit returns as generic payloads.
State-machine completion supplies the unit value to the generic builder;
awaitless Task methods use generic completion instead of `Task.CompletedTask`.
Expression-bodied async methods pass through the same lowering as block bodies.
These rules require no new Runtime Contract option and preserve the normal .NET
unit representation. Tests execute immediate, pending and awaitless methods on
.NET; they do not establish support for any other runtime's builder or unit ABI.

## Field receivers

Taking the address of an instance field uses the containing object's reference for
class owners and an address for value-type owners. Calling a struct member through
a class local, parameter or nested field therefore preserves the original field's
storage. No Runtime Contract option or semantic-model change is involved. Regression
coverage executes ordinary CLI types on modern .NET; .NET Framework and
NanoFramework execution require their own validation.

## Integration and documentation

Reference metadata, compiler binding, emitted signatures, and runtime execution are
separate validation layers. Contract tests should check diagnostics and semantic
symbols, final metadata, and observable execution where supported. Document the
selected API names and unsupported operations in the target integration as well as
here. General mechanisms belong in Raven; target-specific configuration and policy
must not be smuggled into ordinary .NET defaults.

This preview adds optional compiler-option constructor parameters. Source callers
can retain defaults, but compiler API consumers must rebuild.

Compiler-affecting changes must update the relevant Raven documentation, including
contract selection, diagnostics, semantic-model behavior, emission and limitations.
When an external runtime integration is affected, its repository must also document
the selected configuration and integration evidence. Keep implementation status
separate from proposed design and record changes in each repository’s changelog.

## Experimental neoCLR selection

The neoCLR profile selects `RavenUnitAssemblyName=NeoCLR.CoreProbe` and
`RavenUnitType=System.Void`, with that same explicitly selected core for metadata
and emission. The final assembly uses the core’s Void value representation and
contains no synthesized System.Unit definition. Ordinary calls still return CLI
void; values required by expressions, parameters or Result payloads use nominal
Void. This policy remains experimental and does not change the ordinary .NET target.

The metadata-only Void regression is separate from the general ValueTuple execution
test. Actual execution, including Result<Void, E> propagation, is checked by
neoCLR’s `docs/experiments/raven-target/verify_unit_contract.py`. Void storage and
generic arguments are neoCLR semantics; the .NET CLR is not expected to execute them.

The reusable mechanisms were independently integrated into Raven main through
`2d17199a1`. This branch retains its separate generic-array, nominal Void and
no-exception policies; those policies were not included in the main integration.

Generic method calls are projected through the method specification’s element
signature and its separate type-argument list. They do not have writable declaring
types of their own. The regression executes `Echo<int>` with both default Unit and
a selected ValueTuple contract. Generic storage of unit remains covered separately.
Generic unit-valued calls retain the value-bearing return signature of the original
method definition. Consuming a result uses that value directly; discarding it pops
it once. Raven does not synthesize another unit after a generic unit-returning call.
The regression covers generic methods, methods on generic types, assignment,
arguments, statement calls and no-result wrappers under default .NET emission,
explicit System.Runtime emission and the selected ValueTuple contract.

Constructed imported types can contain source method/type parameters in emitted
signatures. MetadataLoadContext cannot combine its types with Reflection.Emit
generic parameter builders; Raven uses a persisted signature representation for
that combination, as it already does for source TypeBuilder arguments. This applies
to ordinary CLI contracts and does not select target-specific collection semantics.
The regression compiles and executes a function using a separately compiled C#
`Box<T>` parameter/return with ordinary and explicit-core .NET emission.

Runtime signature matching uses `Type.IsGenericMethodParameter` to distinguish
method slots from type slots. Persisted generic parameter builders can report a
method slot before `DeclaringMethod` is available. Treating that state as a type
slot rejects valid imported generic methods and can lose the constructed owner
when falling back to a definition. Ordinary .NET emission must retain that owner,
including calls that swap caller generic positions. Runtime and metadata-shape
coverage checks these calls and a non-generic method on an open generic owner
under ordinary and explicit System.Runtime metadata emission. This does not
change target policy; preserve the rule when translating the codegen resolver.

Imported member proxies are rewritten per use in the emitting method context.
Source method/type parameters in constructed owners or method arguments retain
their CLI generic parameter positions, while imported definition signatures retain
their own parameters. This is general metadata emission behavior, independent of
target contract names. The independent `Box<T>.GetValue()` execution regression
covers ordinary .NET and explicit metadata-core compilation.

Namespace lookup combines source declarations with referenced sibling types before
falling back to global types. Constructor expressions and generic arguments therefore
resolve the same referenced types as annotations when a source namespace extends a
metadata namespace. The independent `Contracts.Box<T>` regression covers both import
and same-namespace use, executing under ordinary and explicit metadata-core emission.
This requires no target-specific binding rule.

Member-union case construction follows the admitted CLI carrier constructor contract.
A bare empty case in a return or explicitly typed local initializer constructs its
parameterless case value before constructing the carrier, even if the case itself
has no Raven union-case attribute. The independent C# `Choice.Empty` contract is
executed under ordinary and explicit-core emission; this is not a target naming rule.
Unannotated bare ordinary types still require explicit constructor invocation.


Explicit constructor type arguments remain bound when they are the containing
class's own parameters: `Box<T>(value)` inside `Box<T>` is a valid open construction,
not an omitted-argument inference request. Binding still validates constraints and
emission uses ordinary CLI generics. The execution regression covers qualified and
unqualified construction under default .NET and explicit metadata-core options.
No Runtime Contract configuration or target-specific policy changes.


Imported generic methods may be constructed with a source class or method parameter
under an explicit metadata core. Emission uses the existing temporary metadata-token
proxy and rewrites it to a CLI MethodSpec in the caller's generic context. It does
not call MetadataLoadContext.MakeGenericMethod with Reflection.Emit parameters from
a different context. This changes emission only: binding, type inference and Runtime
Contract settings are unchanged. The independent C# Helpers.One<T>(T) -> T[] fixture
executes Raven consumers on .NET 11 with default and explicit System.Runtime settings,
covering both type and method parameters. This validation does not claim execution
on .NET Framework or NanoFramework; no neoCLR-specific contract is involved.


Generic array elements preserve their actual CLI type parameter for loads and stores,
including literals and indexed iteration. An unconstrained parameter may instantiate
as a value or a reference, so reference-only array operations are insufficient.
This is independent of Runtime Contract settings and does not change array variance
or inference. The .NET 11 regression executes method and type parameters, literals,
indexed reads/writes and iteration with Int32, String and Decimal elements under
both default and explicit System.Runtime metadata configuration. The earlier emission
could crash the isolated .NET test process; the corrected tests preserve complete
values and execute normally. .NET Framework/NanoFramework execution is not claimed.

## Generic interface base scope — 2026-09-19

Interface base lists bind in the declared interface's type-parameter scope for
top-level interfaces and interfaces nested in classes or other interfaces.
The semantic model and emitted CLI base-interface signature retain that parameter
identity; an enclosing binder must not replace it or report it out of scope.
No Runtime Contract option or target-specific mapping is required. The regression
checks diagnostics, semantic symbols and reflected emitted metadata on .NET 11.
All 87 focused resolution, interface, accessibility and constrained-hierarchy tests
pass; the three reduced cases failed before the fix.
This does not establish execution on .NET Framework or NanoFramework.

## Experimental opaque library authoring (2026-09-19)

The neoCLR importer now admits Raven-authored String and message Error bodies
against its bootstrap reference assembly. This uses the existing explicit metadata
core, nominal Void and propagation configuration; no Runtime Contract option or
Raven semantic/emission change is introduced. A plain Raven `class String` is final
in CLI metadata; `sealed class` instead denotes an abstract closed hierarchy and
is not the required shape here.

The target checks a single private string storage marker, erases it to intrinsic
storage, and preserves String's existing mixed byref/value neoIL receivers. Error
has checked fieldless metadata; its placeholder reference-assembly layout does not
specify runtime storage. The importer projects its managed CLI receiver loads onto
the existing opaque value ABI. Native calls remain bootstrap-only; primitive string
equality avoids recursive calls to Equals. Direct opaque allocation/default Error
and String storage writes are rejected. These are target-owned admission rules, not
general CLR class layout or constructor semantics, and stay off Raven main.

Validation lives in neoCLR's `verify_opaque_library.py`, saved string/slicing/error
programs, and Rust string/error/interface tests. The source migration preserves
runtime behavior; String retains both its existing Raven named arguments and the different
descriptive names in runtime introspection metadata. Proposal API alignment and remaining union/descriptor/array
source migration remain separate work. No .NET Framework or NanoFramework execution
claim follows from these neoCLR checks.

## Unit contract assembly identity (2026-09-19)

RuntimeUnitContract validation resolves the named type from its explicitly
configured assembly. A source type with the same metadata name does not replace
that contract or cause an unrelated shape diagnostic. Ordinary source-name lookup
continues to prefer source declarations; only this configuration lookup is scoped.

The regression uses .NET's System.Runtime/System.ValueTuple contract alongside a
nonempty source System.ValueTuple. It checks diagnostics, the emitted unit local's
System.Runtime identity, preservation of the source declaration, and execution
returning 42. This is an assembly-identity fix with no new contract configuration or
target policy. All 19 focused unit/target-core checks pass; the new regression
failed before the fix. .NET Framework and NanoFramework were not executed in this check.

## Experimental typed error library authoring (2026-09-19)

neoCLR now authors seven existing typed error carriers in Raven. Its bootstrap
metadata exposes checked erased storage and empty nested cases. Bootstrap-only
pack/test/unpack calls lower to the existing target value instructions. The importer
checks the complete constructor CIL shape before replacing its single assignment
with neoCLR's by-value construction convention. Arbitrary payloads, constructor
side effects and fabricated defaults are rejected. This is a target importer rule,
not a change to Raven's CLI value semantics or Runtime Contract configuration.

The current explicit-core/unit/propagation settings remain unchanged. Fourteen
admission checks, 25 focused Rust tests and all 64 saved-program cases pass in
neoCLR. Generic unions, descriptor inheritance and runtime adapters still require
source migration. Unqualified nested case names rejected in a source signature
remain a candidate for independent scope-rule investigation; qualification works,
and no general compiler fix is claimed from that observation.

The follow-up Propagatable declaration is also Raven-authored. The target importer
checks exact generic positions and ordinary CLI out metadata before emitting its
existing readonly `out(true)` ABI. Failed extraction does not establish destination
initialization. This continues the existing target contract; it does not change
Raven's ordinary .NET out assignment rules. Five declaration admission checks pass.

## Experimental generic union authoring (2026-09-19)

neoCLR now authors Optional/Result carrier and case bodies in Raven. The importer
checks complete generic families, matches storage and method signatures, preserves
public runtime case Value fields, and lowers checked constructors to the existing
value ABI. Compiler-only consumer recognition members remain metadata protocol
adapters, not additional runtime exports. Native pack/test/unpack primitives remain
bootstrap-only. The target's existing metadata core/unit/propagation configuration
is unchanged.

A bootstrap-only LeaveUnassigned(out T) marks failure paths in source; it never
executes its CLI stub. Import admits only the current conditional output address
followed immediately by false return, emitting no write. Literal Boolean returns
preserve runtime verification of true-only assignment; readonly receiver adapters
copy without requesting writable references. Invalid carrier/generic-case defaults
remain unreadable. This does not change ordinary .NET out semantics or introduce
a Runtime Contract setting. These representation policies stay off Raven main.

All 12 admission cases, 41 focused Rust tests and 64 saved-project cases pass in
neoCLR. General out-forwarding assignment was separately reproduced with source
and .NET metadata and fixed on main (`5f6e17347`); the feature cherry-pick is
`2d2a1d586`, with 41 parameter checks passing on each branch. The independently reduced same-name constructor arity fix is now on main
(`d7292b935`) and the target branch (`d833ef2f3`): 78 focused main checks and 18
feature checks pass; the ordinary .NET regression returns 42 instead of 0. No .NET Framework/NanoFramework execution is implied.


## Experimental descriptor authoring (2026-09-19)

The neoCLR importer now admits the exact MemberInfo/FieldInfo/MethodInfo/PropertyInfo
snapshot hierarchy from Raven sources. Ordered private field layouts and existing
runtime field names remain fixed. Source protected base construction is admitted
only in the checked derived constructor chain and emitted with internal visibility.
This is a bounded importer rule, not general application protected-member support.

The bootstrap-only ParameterSnapshot metadata view maps to the runtime's immutable
parameter vector. Its checked Length/Get operations are intrinsic; Raven owns array
allocation/copying and property-accessor visibility filtering. Consumer metadata is
unchanged and does not expose the view. No new Runtime Contract configuration,
compiler semantics or metadata emission rules are introduced. These representation
policies remain on the neoCLR branch; the normal .NET compiler is unchanged.


neoCLR's NativeMemory overloads are now Raven-authored as well. Bootstrap-only
NativeAllocation signatures map to checked native multiplication, allocation and
release instructions. Consumer pointer signatures and existing unit/void projection
are unchanged. No Runtime Contract setting or general compiler rule is added.
Five admission checks, 28 native/pointer runtime tests and a saved Raven allocation
program pass; these importer policies remain on the target feature branch.


System.Fault source authoring uses a bootstrap-only RuntimeFailure.Terminate binding.
Its existing no-result signature, dynamic diagnostic and terminal guest-failure
semantics are preserved. No compiler non-return analysis or Runtime Contract option
is added. Three admission cases, seven fault/query tests and a verified Raven Unicode
failure program pass in neoCLR. The host continues after a guest failure.


neoCLR now admits all five invariant Func declarations authored in Raven, validating
CLI runtime constructor/Invoke metadata and generic positions against its existing
consumer contract. Runtime invocation and capture lifetime remain unchanged. No
Runtime Contract setting, ordinary .NET delegate rule or target compiler mapping is
added. Six admission cases, 28 delegate tests and the Raven delegate sample pass.

## Enum backing-field metadata (2026-09-19)

The final PE metadata pass preserves `SpecialName | RTSpecialName` on the instance
`value__` field of CLI enums, as required by ECMA-335 II.14.3. Raven already requests
both bits when defining the field, but the host PersistedAssemblyBuilder masks
reserved field attributes. The correction applies to normal and explicitly retargeted
emission, including nested enum definitions, without changing source semantics,
Runtime Contract configuration or underlying integral storage.

An independent ordinary .NET regression inspects the emitted PE field attributes,
then loads the enum and checks its underlying type and literal value. It failed
before the correction; all 13 focused enum/target-core checks pass on .NET 11.
.NET Framework and NanoFramework execution are not established by these checks.
The final metadata normalization is necessary while the host emission layer drops
the bit; it does not admit malformed enums or add target-specific enum policies.

Sources: [CLI standard](https://ecma-international.org/publications-and-standards/standards/ecma-335/),
[Persisted field builder](https://github.com/dotnet/runtime/blob/main/src/libraries/System.Reflection.Emit/src/System/Reflection/Emit/FieldBuilderImpl.cs).


## Runtime unit projection source port and pinned metadata (2026-11-14)

RuntimeUnitProjection now has matching C# and Raven implementations. The selected
contract owns the value representation; CLI no-result returns remain void.
Preserve generic arguments, vector/multidimensional array shape and bounds,
modifiers, managed references, pointer element policy and local pinning while
mapping the intermediate carrier. A type wrapper must not be replaced merely
because its full name matches the element: Cecil pinned types share that name.
Both implementations retain the wrapper and map its element, including provisional
references that already use the target's name. Unsupported intermediate carrier
state or implementation-member access remains rejected. Event signatures are
projected alongside their accessors so removing the intermediate carrier leaves no
stale event-type reference; indexer parameters retain accessor-driven projection.

Shared C# tests inspect metadata and PE round trips, and execute both paths of a
branch spanning expanded unit materialization. These tests validate the component
on modern .NET, not a complete Raven-hosted compiler or native neoCLR execution.

## Optional parameter constants (.NET only)

Method and delegate emission use `ParameterDefaultMetadata` for both
the parameter flags and the optional value. An explicit null or primitive
default sets `Optional` and `HasDefault` and writes a constant. The reflection
sentinel `Type.Missing` denotes an optional parameter without a constant.
Raven's `Optional<T>.None` also omits the constant and uses the
`RavenOptionNoneDefaultValueAttribute` marker for round trips.

These flags belong to the CLI representation. Native neoCLR emission uses
its own parameter metadata writer.

## External enum defaults during final PE writing (2026-11-06)

The final PE pass resolves external enum definitions from the compilation's
explicit portable-executable references. It uses assembly identities read from
those references rather than assuming that a reference file is named after its
assembly. This preserves optional enum constants for renamed files and the
temporary files used by image-backed references, in ordinary and retargeted
emission. The resolver caches loaded definitions and disposes them after writing.

`CodeGenerator.WriteFinalPe` owns the resolver lifetime and passes it to
`AssemblyReferenceNormalizer`. No Runtime Contract option or enum language rule
changes. This does not add support for non-PE compilation references. Tests emit
an external enum to a differently named file, inspect the consumer's optional
parameter type and default, and invoke it with the parameter omitted on .NET 11.
These checks do not establish .NET Framework, NanoFramework or native execution.

The resolver is now also implemented in Raven with the same full-identity,
case-insensitive lookup and per-resolver ownership. Duplicate supplied identities
retain the first reference; different versions remain distinct. Unmapped identities
use Cecil's inherited search policy, and failed reads do not publish cache entries.
Both implementations read the requested full identity once per resolution call.
Shared C# component tests cover file/image references, duplicate/version behavior,
cache ownership, fallback and retry; the existing end-to-end enum-default tests
remain C# compiler validation until the full emission pipeline is ported.

## Experimental enum declaration authoring (2026-09-19)

neoCLR's BindingFlags source is now a normal Raven Flags enum. The target importer
checks the exact Int32 enum declaration and supplies intrinsic enum lowering to
its existing nominal value ABI. Enum operations are not authored struct methods.
The six literals, unknown-bit behavior and reflection filtering remain unchanged;
no Runtime Contract setting or source-level enum rule changes. Seven declaration
admission cases and the compiled Raven flags/filtering sample pass. The general
backing-field metadata correction above is on main independently; this target
projection remains on the neoCLR feature branch.


neoCLR's subsequent Object/UnionAttribute slice checks empty source declarations
and exact base-calling constructors. Object remains the fieldless runtime root;
its compiler-facing reference members are not executable library bodies. The
ordinary CLI Attribute source declaration projects to the existing empty target
marker ABI. This is bounded target declaration lowering, not a general class/value
conversion or a new attribute execution model. Runtime Contract configuration is
unchanged. Nine declaration admission cases and the saved generic-union program pass.


The managed-array follow-up authors Array members, callback iteration and a private
iterator in Raven. Its importer checks one intrinsic T[] field, omits only a private
empty constructor and rejects backing-field writes or ordinary allocation. Bootstrap
Length lowers to vector length. The source instance GetIterator body projects to the
existing internal static ArrayEnumerable dispatcher ABI with argument zero unchanged;
public array exports and reflected capabilities are preserved. Static property metadata
retains its receiver kind. Eight admission checks, 25 array/collection tests and four
saved array programs pass. No Runtime Contract option or Raven compiler code changes.


The final handwritten TypeOf<T>.Of helper was removed at the author's direction;
existing typeof syntax supplies declared-type inspection. Rebuild callers against
updated neoCLR reference metadata. Its source-body ownership gate now finds only
generated declarations/bodies and explicit runtime services across 73 source slices.
Thirteen type/reflection checks and the saved reflection program pass; removed-helper
calls are rejected. Object.GetType remains a preview API alignment candidate, not a
member added by this port. The author permits deliberate development compatibility
breaks while using .NET as the ergonomic comparison baseline. No compiler syntax,
Runtime Contract configuration or .NET target behavior changes in this removal.

## Explicit editor references (2026-09-19)

When MetadataImportOptions selects an explicit CLI reference universe, the language
server uses those supplied references without adding host Raven.Core or macro
support assemblies. This matches compiler metadata import configuration and avoids
resolving editor symbols against assemblies outside the selected runtime. Normal
host-framework projects retain their existing support-reference behavior. No new
Runtime Contract option or emission policy is introduced.

A standalone .NET project with only System.Private.CoreLib reproduced unwanted
editor-added assemblies before the fix. The regression checks the exact reference
set and configured core identity. All 65 workspace integration tests pass on
.NET 10; this does not establish .NET Framework or NanoFramework execution.

## Value receiver deconstruction (2026-09-19)

A nominal deconstruction pattern whose input and receiver are the same known value
type stores a local copy and invokes Deconstruct on that copy. It does not box the
value to perform a redundant null/type test. The previous path generated an invalid
program for .NET ref structs, which cannot be boxed; the reduced execution case
failed with InvalidProgramException before this correction. An ordinary struct
retains its original field after a mutating Deconstruct, while a reference receiver
continues to observe mutation. Null and unrelated narrowed reference inputs fail
the pattern normally. Type parameters and genuinely narrowed inputs retain the
existing general path; no broader generic ref-struct support is claimed.

This is a general CLI emission correction, with no Runtime Contract configuration
or neoCLR policy. All 31 focused deconstruction/ref-field checks pass on .NET 11.
.NET Framework and NanoFramework were not executed. See Microsoft's
[ref struct restrictions](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/ref-struct)
and Raven's [deconstruction rules](../lang/spec/deconstruction-and-union-patterns.md).

## Completed neoCLR source-port branch audit (2026-09-19)

The long-lived integration branch is now `neoclr`. General interface scope, delegate
void bridges, unit assembly identity, out forwarding, constructor arity, enum field
metadata, explicit editor references and exact-value deconstruction fixes are on
main with independent .NET validation. Temporary fix branches were removed after
confirming their commits belong to main; the target branch was not merged wholesale.

Remaining production differences implement target array shape/covariance, nominal
Void value positions, target propagation and context-owned typeof, with their
configuration and tests. No new Runtime Contract setting is added by this audit.
Explicit project reference isolation already belongs to the shared project service;
the extra feature evaluator guard was redundant and is removed. Unit-contract
project coverage is retained alongside the target array cases. All 47 main and 52
neoclr project-system tests pass on .NET 11. .NET Framework and NanoFramework were
not executed in this validation. Parser and nested-case lookup observations remain
unclassified follow-ups, not implemented changes awaiting extraction.

The neoCLR library now has 73 source slices; native services and compiler-generated
adapters remain intrinsic. Local VS Code tooling uses matching copied binaries and
target metadata. Its saved-program task runs neoCLR; the ordinary Raven Run/Debug
commands retain their .NET workflow. Subsequent preview API alignment may break
compatibility deliberately, retaining useful .NET ergonomics without locking the
runtime to the complete .NET API. Object.GetType remains a candidate for that stage.

### Experimental Unicode scalar Char contract

The neoCLR branch adds `CompilationOptions.WithUnicodeScalarChar(true)` and the
project property `RavenUnicodeScalarChar`. The default is false. The explicit
contract retains `System.Char` metadata identity while selecting 32-bit scalar
array, indirect and numeric operations for runtimes with scalar Char storage.
It requires a matching target runtime/reference pack; it must not be enabled for
the ordinary .NET System.Char implementation.

The lexer represents supplementary character literals as `System.Text.Rune`
constant values. The semantic model still reports System.Char. Both literal
Unicode and eight-digit `\U` escapes are accepted with this contract; surrogate
literals are diagnosed. Ordinary targets reject supplementary Char literals.
Four-digit `\u` escapes also work. Numeric conversions pass through typed Char
storage so the target runtime can validate the scalar. Scalar patterns and
array round trips are exercised by the neoCLR integration sample.

This policy is experimental and is not a change to Raven's .NET Char contract.
Potential general lexer improvements must be reviewed and tested independently
before extraction to main; none of this target bundle is approved wholesale.

Validation on the development host: 76 lexer/literal/semantic tests and the neoCLR
ScalarChar/Primitives saved-project checks, including supplementary literal patterns
and arrays. Runtime invalid Int32 conversions fault through typed storage. Numeric
casts still narrow to UInt32 before validation; this does not promise checked
conversion from arbitrary wide numeric inputs. Unicode escape highlighting already
exists in the TextMate grammar. No .NET Framework or NanoFramework execution claim.

## Experimental grapheme Char target — 2026-09-19

The neoCLR branch exposes `CompilationOptions.WithGraphemeChar(true)` and project
property `RavenGraphemeChar=true`. This replaces the scalar policy selected by the
current neoCLR props; it is not enabled for ordinary .NET, .NET Framework or
NanoFramework targets. The earlier `WithUnicodeScalarChar` experiment is retained
for its older target, and must not be selected by the current neoCLR toolchain.

Character literals containing one extended grapheme cluster have semantic type
System.Char, including combining and emoji sequences. Emission calls the matching
core's static `Char.FromString(string)` factory, with typed Char array and indirect
operations instead of integer storage. Literal patterns compare typed characters.
Numeric conversions and arithmetic are rejected. The core reference metadata still
uses the CLI Char identity as an intermediate carrier; this experimental artifact
requires the neoCLR importer/runtime and is not executable as ordinary CLR IL.

String's ordinary iteration contract is `Iterable<char>` and Length counts clusters;
scalar traversal is an explicit Sequence<uint>. The runtime owns UTF-8 text for Char,
validates one cluster at every construction/storage boundary and implements ordinal
comparison without normalization. This borrows Swift's character abstraction while
retaining .NET-like names; it differs deliberately from .NET Char/Rune/StringInfo.
The cost is variable-size values, segmentation and current snapshot copying.

Literal diagnostics use host StringInfo segmentation; neoCLR uses pinned Unicode 16
rules and revalidates constructions. Host/target Unicode differences can therefore
produce a runtime rejection after successful compilation. Aligning diagnostic tables,
constant metadata, normalization/collation and cursor indexing remain development
work. The tested minimal surface uses ordinary let bindings, literal patterns,
arrays, iteration and FromString construction, not CLI literal fields.

Validation: focused Char diagnostics/type tests and ordinary target regression
checks; the paired neoCLR sample executes 4 graphemes / 12 scalars / 37 bytes,
combining/emoji patterns, arrays, direct and interface iteration. No claim of testing
this experimental contract on the CLR, .NET Framework or NanoFramework is made.

## Provisional async exception-capture policy (neoCLR branch, 2026-09-19)

`CompilationOptions.WithAsyncExceptionCapture(false)` opts compiler-generated
async method state machines out of their implicit exception-capture wrapper.
`CaptureAsyncExceptions` defaults to true, preserving ordinary .NET behavior.
This provisional compiler API is available on the neoclr branch; there is no
project property or CLI flag in this slice and no new stable builder ABI.

With capture disabled, AsyncLowerer does not create AsyncDispatchGuard or its
System.Exception catch; builder-member discovery does not request SetException.
Dispatch, await rewriting and ordinary completion are unchanged. T is opaque:
Task<Result<V,E>> receives no special lowering. Propagation already exposes early
returns before await rewriting; the same completion path handles those returns.
Optional copies retain the policy and changes prevent incompatible incremental-state
transfer. No syntax, TextMate or editor presentation changes are needed.

This switch alone is not an exception-free target profile. It does not remove
source try/catch/finally, throw expressions or compiler-generated disposal regions.
Targets must diagnose or reject unsupported forms; neoCLR's importer must keep
rejecting handlers. Default .NET builders and awaiters remain selected, so complete
neoCLR Task execution still requires target builder selection, library contracts
and safe heap-owned state. Do not enable this policy for ordinary .NET application
code merely to avoid faulted tasks: an escaping exception may terminate its host.
The neoCLR target uses terminal Faults instead.

AsyncExceptionCapturePolicyTests compare the default and opt-out policies through
actual .NET execution: immediate/pending awaits, propagation before/after await,
skipped post-propagation side effects, unrelated union payloads, default task fault
capture and opt-out escape. Metadata checks require no handlers on the simple
opt-out machines, without fixing their instruction layout. Existing lowering,
propagation and resource-lifetime tests remain regression coverage. This is not
evidence of end-to-end neoCLR async execution or exception-free disposal.

A separate generic-unit gap surfaced while extending coverage: an explicit
`return ()` in `async ... -> Task<unit>` reports RAV2705 with either policy. Resolve
that independently; this change does not alter return binding or silently route
Task<unit> to a nongeneric Task. The generic opt-out mechanism is experimental
target policy, not a change merged into Raven main.

Validation on 2026-09-19 with .NET SDK 11.0.100-rc.1.26425.128: the pre-change
functions/async baseline passed 70 checks and the focused runtime/lowering baseline
passed 42. After the change, 61 focused checks (including 19 new policy cases) and
all 119 checks selected by the functions/async feature filter passed. These sets
overlap; they are not an aggregate unique-test count. The touched C# files were
formatted with dotnet format whitespace.

## Provisional heap async state machines (integration branch)

`CompilationOptions.WithHeapAsyncStateMachines(true)` makes synthesized async
state machines reference types with an object constructor. The default remains a
value type. Optional copies preserve this setting and incremental reuse rejects
changes. Binding and Task payload semantics are unchanged; generated state metadata
and field receiver emission follow the selected storage kind.

For existing by-reference .NET builder methods, the class reference is passed
through an addressable local; the object itself retains state and awaiters. Tests
execute completed and pending two-await methods with forced GC on modern .NET,
plus default-policy and option-copy regressions. This is a provisional mechanism
on the neoCLR branch, not a promise of general runtime-owned suspension. There is
no project property or CLI switch yet, and neoCLR builder/importer integration
remains outstanding. Exception capture is an independent option.

Release-gate validation (2026-10-07) found a pending heap-state regression in
field-assignment emission: an emitter-local copy of `self` was bypassed by resume
dispatch. Stable self/base receivers are now reloaded after the value expression;
side-effecting receivers keep their original evaluation order. Seventeen focused
modern .NET tests pass, covering Debug/Release heap and value states, delayed task
completion, forced GC and reference-field early returns. Runtime Contract settings
and CLI bridge encoding are unchanged. This does not establish native neoCLR,
.NET Framework or NanoFramework execution support.

## neoCLR Task builder integration (2026-09-21)

On the neoclr branch, a target-core compilation with heap async states resolves
Task<T> to System.Tasks.Task<T>. PE symbols recognize that contract; emission uses
target Task and builder metadata rather than host BCL builder representation.
Builder calls honor metadata parameter passing: neoCLR reference state and awaiter
arguments are by value, while default .NET by-reference protocols are preserved.
Heap-state constructors receive captured receiver/parameters before publication;
this supports runtime constructors that reject uninitialized erased payloads.
Awaitless methods use the same heap builder path and do not require FromResult.

The neoCLR bridge enables WithHeapAsyncStateMachines(true) and
WithAsyncExceptionCapture(false). There is no stable CLI or project contract yet.
Result payloads remain ordinary values. No language syntax or TextMate changes
are introduced. Ten neoCLR source scenarios exercise queue scopes, pending awaits,
GC, composition, unit and Result propagation before/after await; 38 focused .NET
checks cover heap/default policy, unit, capture and field receivers. This is not
.NET Framework or NanoFramework validation. Generic async methods, async lambdas
and broad async disposal remain outside this PoC. Hoisted non-default aggregates
need additional validation. Nested ordinary-lambda capture failures are deferred
candidates for independent main-based investigation. Target policy stays on neoclr;
no wholesale integration into main is intended.

### Development project selection

The neoclr branch now reads `RavenHeapAsyncStateMachines` (default false) and
`RavenCaptureAsyncExceptions` (default true) from .rvnproj. The neoCLR development
props select true/false respectively, making project builds and the editor use the
same policy as the bridge. These remain experimental target contracts, not a
portable .NET recommendation. Two focused project tests cover explicit selection
and unchanged defaults, in addition to the existing async execution coverage.


### Cancellation protocol helper parity (2026-12-03)

The shared compiler contains this explicitly selected protocol; .NET still defaults
to disabled propagation. The helper is now implemented in both C# and Raven. It
requires a unique eligible instance `IsCancelled` property with no index parameters,
Boolean type and a public instance getter. `SetCancelled` must be a unique public,
instance, nongeneric, parameterless method returning void or unit. Ineligible
members do not create ambiguity; two eligible members do. Names or payload types
alone never opt an awaiter into this policy.

Both implementations stop after two eligible members using a disposed enumerator,
without allocating the former temporary array. Shared C# contracts cover member
shapes, missing/ambiguous matches and canonical symbol identity. These contracts
execute on modern .NET; they do not establish native cancellation execution.

The historical branch restriction and unconditional `for`-loop rejection described
below no longer describe the integrated compiler. Current regression coverage checks
that awaiting in a `for` loop reaches the ordinary cancellation-protocol diagnostics
without RAV2712. That test does not by itself establish every native suspension or
cleanup capability. No language syntax, grammar or highlighting changes are needed.

### Historical provisional cancellation propagation (neoclr, 2026-09-23)

WithAsyncCancellationPropagation(true), or RavenPropagateAsyncCancellation=true in
an rvnproj, selects the target-only await protocol. Defaults remain false for .NET.
The project option is shared by CLI and workspace/editor evaluation and invalidates
incremental semantic reuse. Awaiters must expose a public instance bool IsCancelled
getter, and the generic builder a public parameterless SetCancelled with no result.
Missing members are diagnosed while binding await. neoCLR also selects heap state
machines and disables exception capture; Result is unrelated to this policy.

The shared immediate/resume path tests cancellation before GetResult, clears the
saved awaiter and exits to a separate cancellation completion label. That exit
uses source-scope disposal/leave machinery before publishing completion. Successful
completion and Result propagation retain their normal paths; no default payload is
used for cancellation. There is no new source syntax or highlighting change.

This provisional subset supports named Task<T> functions. Await within for loops
is rejected with RAV2712 after an integration probe exposed unsaved iterator state
and skipped disposal. Protected cleanup/async disposal and runtime-async lowering
are not validated target capabilities. neoCLR rejects async use declarations with RAVT006. Synchronous use is supported
by the scope-exit disposal contract described below.

Validation: normal .NET heap/value state and exception-policy regressions; option
copy, missing protocol and project-evaluation tests; neoCLR immediate/resumed int,
unit and Result cancellation scenarios with nested calls and side-effect checks.
This target policy stays on neoclr, not main. Existing research/comparisons are in
neoCLR docs/task-model-alignment.md and docs/async-api-design.md. Loop lowering is a
potential general Raven improvement requiring an independent main-based repro.


### Propagation temporary lifetime

When a propagation operand has no exception-conversion boundary, lowering binds
its temporary at initialization. In `(await operation)?`, this prevents an empty
carrier from being hoisted before the await has produced it. Ordinary CLI targets
and runtime propagation contracts use the same rule; exception-catching operands
retain their protected assignment. There is no new option or precedence change:
`await operation?` still applies postfix propagation before await. Validate both
completed and suspended Result operands when changing this lowering.

## Attributed custom union metadata

Typed-case carriers marked with `System.Runtime.CompilerServices.UnionAttribute`
are recognized without target-specific configuration. The [CLI union contract](../lang/spec/dotnet-implementation.md)
defines the required constructors and typed accessors. This affects imported
symbols and documentation; it adds no Runtime Contract option, storage rewrite or
new extraction lowering. Independent .NET class/struct fixtures cover recognition,
negative shapes and RavenDoc case grouping.

### Configured unit identity in imported interfaces (2026-09-23)

With RuntimeUnitContract explicitly selected, the language unit symbol retains its
source semantics but compares and hashes as the exact imported value type selected
by assembly and metadata name. This also applies inside generic signatures, so a
source List<unit> return can implement an imported List<System.ValueTuple> return
when System.ValueTuple is the configured unit representation. Previously equivalent
emitted signatures could fail semantic interface matching.

This does not equate an unconfigured unit with arbitrary empty structs, change
ordinary no-result method emission, or select a shadowing source type. No option
is added and default .NET behavior is unchanged. The regression checks opt-in
success, unconfigured rejection, symbol/hash equality and actual interface dispatch
on .NET 11. Existing unit storage, no-result and target-shadowing tests remain the
compatibility checks. No .NET Framework or NanoFramework execution is claimed.

### Interface implementation slots (.NET only)

For each type, emission projects its interfaces through the configured
`Self` contract and selects implementations once. Explicit implementations
take precedence. Implicit matches require public members on both sides
and exclude final interface members. Property and event accessors participate
as methods. The same selection controls implicit virtual slots and method
overrides. An ordinary class method matching a private or sealed interface
helper keeps its declared flags. Inherited source slots, imported forwarders
and the union value getter still use their respective emission paths.

For imported declarations, resolve the selected method by its full runtime
signature, including generic arity. Project that same definition onto the
constructed interface before emitting the override. A parameterless method
and a parameterless generic method with the same name occupy different
slots. When emitting against target metadata, keep the metadata proxy used
for call references. The CLI emitter also owns the direct-call bridges for
imported nonvirtual implementations and base calls from state machines.

### Imported array interface identity (2026-09-23)

Array symbol identity is structural: element type, rank and fixed length. The
namespace/container attached while constructing a source or imported array symbol
is not part of the array's CLI identity. Equality and hashing use the same rule.
Previously a source byte[] parameter could compare unequal to an imported byte[]
interface parameter, preventing implicit interface implementation flags and dispatch.

This general correction requires no Runtime Contract option, name mapping or
backend-specific policy. A regression imports an ordinary C# interface, compares
its array parameter with the Raven implementation, checks hash-set lookup, emits
the consumer, then invokes it through the interface on .NET 11. Existing tests keep
array element/rank/fixed-length distinctions. .NET Framework and NanoFramework
execution have not been tested; this is not a claim of new target support.

## neoCLR terminal Fault calls (2026-09-25)

On the experimental neoCLR branch, the resolved namespace function
`System.Fault(string)` from `NeoCLR.CoreProbe` terminates control flow like a throw
statement. Statements following the call receive the ordinary unreachable-code
diagnostic, and a path ending in Fault does not require a return value or assigned
out parameters. Qualified and imported calls have identical behavior.

Recognition uses the runtime assembly, System namespace, namespace-member
container contract and static nongeneric string-to-unit/void signature. Container
spelling is not significant. Unrelated Fault methods retain ordinary call behavior.
The invocation remains an invocation in the semantic operations API and emitted
metadata; it is not rewritten to CLR exception throwing. Lowering and emission
recognize the terminal statement without synthesizing a missing-return throw.
No new Runtime Contract setting is required. This policy remains neoCLR-specific.

Validation: all 40 focused control-flow/return-path tests pass on .NET 11,
including metadata-backed qualified/imported calls, cold `AnalyzeControlFlow`,
unreachable statements, out parameters, branch endpoints, emission and negative
identity/container cases. A real neoCLR consumer with a Fault-only non-unit
function compiles and imports successfully, reporting RAV0162 after Fault.
The end-to-end `verify_fault.py` gate stopped before execution because the runtime
library snapshot was stale for an unrelated `HttpClient.rvn` edit. No guest runtime
execution, .NET Framework or NanoFramework validation is claimed for this change.

## neoCLR directional interface identities (2026-09-25)

The neoCLR library/bridge now exposes System.EquatableTo<T> and
System.ComparableTo<T> in place of Equatable/Comparable, and adds invariant
System.ConvertibleInto<T>.Convert() -> T. These are ordinary CLI interfaces;
explicit implementations, semantic interface conversions and call emission need
no compiler policy change. Equality/ordering methods retain their behavior.
Conversion is explicit and does not enable return-type overload selection.

neoCLR's shared props now select ``System.EquatableTo`1`` for
RavenRecordEquatableType, retaining RavenRecordAssemblyName=NeoCLR.CoreProbe and
the existing HashCode setting. This records the target's requested configuration,
not proof that this compiler implements a record Runtime Contract: the currently
built compiler rejects generated-record assignment to both the old and new target
interface. That baseline limitation remains open; explicit implementations compile.
Default .NET IEquatable<T> behavior is unchanged. Rebuild neoCLR references, managed
library and applications together because the renamed CLI identities are incompatible.

Validation in neoCLR: 47 focused runtime tests, bridge signature admission/rejection,
API reference snapshot and full library artifact regeneration. A consumer covering
all three interfaces compiles and imports. Generated IL changes only the intended
old identities, plus the new conversion declaration. Full tests and website builds
were skipped by author instruction. This is target integration documentation only;
no neoCLR-specific compiler change is proposed for main.


### Member overload generic arity (2026-09-26)

Duplicate member checking, signature-skeleton reuse/cleanup and stale-candidate
filtering and member lookup preserve method
generic arity. Ordinary and generic methods with the same value parameters remain
distinct, regardless of declaration order. This follows the
[C# signature rule](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/basic-concepts#75-signatures-and-overloading)
(checked 2026-09-25). The semantic model retains the selected arity and emission
uses ordinary CLI generic methods; no Runtime Contract switch or target policy is
added. Explicit type arguments exclude nongeneric candidates, including when a
higher-arity candidate uses Raven's partial type-argument inference. Return-type-only
overloads are not enabled. Regression coverage uses
standard .NET references; execution is checked on .NET 11, not .NET Framework or
NanoFramework.


### Generic method groups in generic callers — 2026-09-26

Method-level construction can remain open over the caller's type parameters.
For example, inside `Run<T>`, `Convert<T>` can initialize `Func<object, T>` or
be passed to a generic higher-order method. Overload inference must preserve the
constructed method rather than try to infer its already-supplied arguments again.
Delegate compatibility checks use the constructed signature; they must not reject
all type-parameter arguments as unresolved. A method whose arguments cannot be
inferred from the delegate parameters still reports a diagnostic.

This follows [C# method-group conversion](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/conversions#108-method-group-conversions)
(retrieved 2026-09-26): explicit generic arguments and inference both participate
in delegate binding. The fix uses ordinary CLI generic method/delegate metadata,
without a Runtime Contract switch or a runtime-specific convention. Public semantic
queries use the same binder selection; no language-server or syntax changes are
needed. Regression tests execute typed and inline method groups with reference and
value instantiations on .NET 11, and reject an uninferred method. This does not
claim execution validation on .NET Framework or NanoFramework.

Validation: all 399 focused overload-resolution checks pass before and after the
fix; five new focused runtime/diagnostic regressions pass (four failed before).
A standalone C# .NET 11 comparison also preserves identity and the integer result.

### Terminal-flow diagnostic ownership correction (2026-09-27)

The neoCLR integration now reads a trailing expression from its bound statement,
including expressions bound with a contextual return type. The flow walker no longer
calls GetSymbolInfo recursively when its noncontextual expression cache is empty.
That recursive query could replace an executable binder and lose its diagnostics:
`func Main() { missing() }` incorrectly compiled successfully. Ordinary missing-name
and noninvocable-value errors now remain compiler errors and prevent emission.
Cold and warm AnalyzeControlFlow still recognize only the configured neoCLR Fault
identity. This is a correction to the experimental branch's terminal-call policy;
Raven main correctly rejected the same minimal program before this change.

No Runtime Contract setting, target metadata shape, guest Fault behavior or .NET
exception behavior changes. Validation: 55 focused invocation, terminal-flow,
return-path and control-flow tests passed on .NET 11, including cold flow queries,
failed emission and ordinary nonterminal Fault methods. Packaged MSBuild stale-output
validation is performed by neoCLR's release gate. No new .NET Framework or
NanoFramework execution claim is made.

### Nongeneric cases of generic unions

A generic union's companion may contain both generic payload cases and nongeneric
empty cases. Target-metadata emission preserves the actual CLI arity of each case: a
constructed symbol for an empty case does not make its metadata type generic. This
applies to ordinary separately compiled unions and does not require a target-specific
Runtime Contract setting. Focused imported-union tests cover both emission paths.

## Shared encoding reference surface — 2026-09-27

The neoCLR development reference adds System.Text.Encoding, Decoder, Encodings and
EncodingError plus selected StreamReader/StreamWriter constructors. EncodingError
uses standard Raven union metadata; InvalidEncoding cases are appended to stream
error unions without renumbering existing cases. The bridge admits exact interface
and constructor signatures and exports the matching authored Raven library bodies.
Application codecs implement the same interfaces as built-ins. No Runtime Contract
configuration, compiler semantic rule, opcode, metadata convention or native VM
service changes. Match reference and System library artifacts; Preview 10 does not
contain this surface. Stateful Encoder and UTF-16 buffer-style conversion are not
part of this contract.

Validation: focused production consumers pass for UTF-8 defaults, strict ASCII,
owned split-input carry, decoder lifecycle, decoded line boundaries, independent
custom providers, limits, partial-write failures, flushing and leaveOpen. Existing
reader checks pass, including 65536 input bytes. Only necessary snapshot/contract
checks run; no full compiler/runtime suite, website build or platform matrix. See
neoCLR's docs/experiments/text-boundaries/encoding-validation.json for evidence.

## Encoder reference and writer completion — 2026-09-27

The development neoCLR reference adds Encoding.CreateEncoder, Encoder.Accept/Drain,
EncoderProgress read-only properties, a standard EncoderState union and
StreamWriter.Finish. EncodingError appends Busy without changing existing case order.
Custom Encoding implementations must add the factory. Exact interface, constructor
and getter signatures are admitted by the bridge; progress uses private mutable
storage with an immutable public surface to fit the existing library profile.
Internal provider helpers remain instance methods under that profile. No new
Runtime Contract setting, compiler semantic rule, native opcode or general importer
admission is introduced. Rebuild references and System together; this is not Preview
10 compatibility. TextWriter itself does not gain Finish.

Validation in neoCLR: four focused public Encoder/writer runs and three existing
encoding/line runs pass, including independent state, scalar/output boundaries,
custom final bytes, failure handling and a 65536-byte write. Larger fixtures use the
established measure_async host budget; runtime defaults stay unchanged. API/library
snapshot checks accompany the implementation. No full suite or website build. See
neoCLR docs/experiments/text-boundaries/public-encoder-validation.json.

## neoCLR casing and Int64 reporting — 2026-09-27

The target's development reference adds String.ToUpperInvariant/ToLowerInvariant,
Int64.Parse/ToString, static MinValue/MaxValue getters and standard Raven
Int64ParseError. Exact target catalogs admit these public signatures and the
internal casing/parse services. No Runtime Contract configuration, language
semantics, compiler emission or general importer admission changes. Primitive
ToString retains the existing byref receiver; static bounds are properties rather
than literal fields. Parsing returns an ordinary Result<long,Int64ParseError>.

Unicode 17 full default casing intentionally differs from .NET invariant casing;
strict Int64 parsing follows neoCLR's existing ASCII Int32 grammar. Rebuild matching
native runtime, System library and reference artifacts. The archived Neo bootstrap
omits this new Parse/union surface, avoiding a new legacy manual carrier. The current
Raven profile exposes the complete API. Focused neoCLR source/native checks, a .NET
10 comparison and 16 exact signature checks are recorded in
neoCLR docs/experiments/casing-integer; no broad compiler suite or website build.

## neoCLR reflection member integration — 2026-09-27

The target bridge adds ConstructorInfo/GetConstructors and Result-based extensions
for argument-taking typed/untyped activation, method invocation and instance-field
access. Exact target signatures and source access metadata are required. The importer
retains public nongeneric static IL methods with declaring-type ownership and source
names, and public read-only fields with existing source-store checks. Field execution
requires original field access/read-only flags; older origins are conservatively denied.

No Raven Runtime Contract option or compiler semantic/emission change is required.
The target's TypeInfo source slice uses a private TypeHandle<T> bridge intrinsic emitting
existing ldtoken, because typeof(T) in that self-defining slice falls back to the host
System.Type factory. ParamArrayAttribute is an internal target reference marker.
Typed construction checks result assignability before user code. Exact scalar/reference
matching, public nongeneric class execution and terminal user Faults remain deliberate
limits. neoCLR docs/reflection-members.md and its reflection-members executable consumer
own the contracts and focused validation. This note belongs to the neoclr feature branch.


### Target-owned Main completion (2026-09-27 development)

With an explicit TargetCoreAssemblyName and UseHeapAsyncStateMachines enabled,
entry selection uses the same System.Tasks.Task<T> identity as async lowering.
Unit/int and Result<unit|int,E> payloads are admitted. The compiler retains the
selected static Main and its return type in the intermediate PE instead of emitting
a synchronous CLR bridge with host Task/Console dependencies. The neoCLR importer
adapts arguments, drives pending default-queue/host work and maps success/error to
process status and stderr. Target unit tasks are Task<unit>; there is no separate
nongeneric target Task. Other CLR targets retain their existing bridges.

Runtime Contract settings are unchanged: named unit, heap state machines,
cancellation propagation and disabled exception capture. Target images are import
inputs, not CLR executables. This is neoCLR target policy, not a general main-branch
metadata fix. See neoCLR docs/experiments/entry-results/README.md for limits and
executable validation, and TargetEntryPointTests plus the existing entry-point
suites for compiler selection/regression coverage.


### Array arguments in target-metadata generic signatures — 2026-09-27

Target-metadata emission resolves an array recursively from its target element type
before constructing an imported generic signature. For example, a reference-only
`Box<int[]>` must use the same metadata context for Box, Int32 and the array type;
using the compiler host's Int32 array caused MakeGenericType to throw. Jagged
arrays and nullable reference element annotations follow the same rule. Source
array syntax, binding and semantic-model types are unchanged. No Runtime Contract
setting is added or changed, and emitted CLI array/generic signatures remain
ordinary metadata rather than runtime-specific contracts.

The focused TargetMetadataEmissionTests compare emitted parameter/return metadata
using independent reference-only contracts and .NET 11 reference assemblies.
Integer, string and jagged array regressions failed before the fix; nullable-element
coverage preserves existing behavior. This does not claim execution validation on
.NET Framework or NanoFramework.


### Union case attributes (2026-09-27)

Authored case-declaration attributes now participate in the ordinary source-symbol
attribute lookup and semantic diagnostic walk. The existing type emitter writes
those attributes on generated nested case types, including generic companions;
constructors do not acquire duplicate attributes. Case symbols expose the same
metadata through GetAttributes. AttributeUsage is checked against the case type,
so a class-only attribute on a value case reports an error.

No Runtime Contract option, union storage layout, metadata target selection or
backend policy changes. Focused ordinary CLI metadata tests cover empty/payload
cases, nongeneric/generic unions and invalid targets on .NET 11; this is not an
execution claim for .NET Framework or NanoFramework. Downstream tools can inspect
attributes without constructing attribute instances.

### Constructed source types in target signatures (2026-09-27)

Target-metadata emission accepts imported generic signatures whose arguments are
constructed source types, such as `TaskCompletionSource<Holder<string>>`. A source
`Holder<>` definition belongs to Reflection.Emit, even when its argument is a
metadata-loaded `string`. The emitter recognizes that definition when deciding to
use a persisted generic signature instead of asking MetadataLoadContext to load a
foreign type. This is a general CLI emission correction: no syntax, semantic model,
Runtime Contract option or platform-specific mapping changes.

Validation: `TargetCoreGenericSignatureTests`, `AsyncGenericCaptureTests` and
`GenericArrayElementTests` pass all 16 checks on ordinary .NET. The new regression
executes a completed task holding the correct constructed source class in both
normal and target-metadata modes. This is not .NET Framework/NanoFramework runtime
certification. It does not resolve generic-containing-type async arity.

A separate reduced observation remains open: in target-metadata mode using
`System.Runtime`, an actual async method can fail while looking up the
`AsyncMethodBuilderAttribute(System.Type)` constructor with reflection types from
different contexts. The ordinary mode control succeeds. This attribute lookup
failure is distinct from constructed-source signature resolution; it was observed
while reducing the integration case, and is not claimed fixed here.

### Generic async owners and instance field writes (2026-09-27)

Nested state-machine signatures now carry all enclosing generic arguments before
method-derived state arguments. A nongeneric async method inside a generic class
also constructs its state type. Both ordinary local signatures and projected generic
method arguments use the same runtime-arity selection, fixing invalid
`AwaitUnsafeOnCompleted<TAwaiter,TState>` state arguments. Union-case companion
ownership remains separate and is covered by existing regression checks.

Async lowering redirects implicit instance field assignments through the retained
original receiver, matching explicit `self.field` access. Previously a write could
address the state machine while the subsequent read observed the unchanged source
object. The regression checks both generic and nongeneric source classes.

Validation: 35 focused ordinary .NET signature, generic-array, capture, generic-owner
and sealed-hierarchy/union checks pass. The generic-owner cases include nongeneric
and generic static async methods, captured locals, instance methods and two enclosing
generic types. `docs/compiler/development/async-generic-containing-type.rvn` is now
a positive 42-result example. Runtime Contract configuration, public compiler APIs,
syntax and semantic intent are unchanged; these repairs implement the normal CLI
contract. No .NET Framework/NanoFramework execution is claimed. Target import
admission still belongs to the target, independently of this compiler correction.

Separately observed during validation: explicit `self.value` assignment to a
private `var` member in a generic class can incorrectly report RAV0200. The reduced
`docs/compiler/development/generic-private-var-assignment.rvn` records this remaining
binding candidate. The field-write regression intentionally uses a declared field
to test physical receiver semantics independently of private-variable projection.

### Generic extension closure ownership (2026-09-27)

The generic async owner correction must distinguish semantic and emitted owners.
Raven generic extension containers emit as nongeneric static CLI types, with their
parameters moved onto methods. Nested closures use their own method aliases and
must not inherit the semantic extension's parameters a second time. The SDK's
Raven.Core WithContext bootstrap exposed this boundary. The existing ordinary CLR
ResultWithMessage success/error consumers reproduce the failure before the fix;
focused extension, async owner/capture and nested union tests validate the repair.
No Runtime Contract configuration or neoCLR-specific policy is involved.

### Workspace build-output discovery — 2026-09-27

Language-server automatic solution/project discovery and watched-file reloads now
exclude conventional `target` and `artifacts` output directories, like the existing
`bin`/`obj` exclusions. A generated solution must not replace the source workspace's
project group. Nested project.assets.json files under those output trees do not
trigger reload; the normal source project's obj/project.assets.json still does.
Explicit project/solution references retain their normal loading path.

Two focused generated-solution cases reproduce the old discovery error before
the fix. This reduces irrelevant editor scanning in mixed-language repositories;
there is no Runtime Contract configuration, semantic or emission change and no
neoCLR-specific policy. Old process stacks also showed JSON-RPC input processing;
the current SDK did not reproduce that CPU spin on closed stdin, so this fix does
not claim to resolve every older language-server CPU or memory report.


### Required interpolation member diagnostics (2026-09-27)

String interpolation resolves String.Concat against the selected reference library.
If no applicable overload exists, binding now reports the ordinary no-overload
error and emission fails; an error node may not silently erase the expression.
This is a general compiler correction, including reduced CLI reference profiles;
no neoCLR policy or Runtime Contract option is added. Successful member selection,
semantic expression type and emitted call contracts are unchanged. A runtime using
object interpolation must provide a compatible overload and its implementation.

Two modified System.Runtime-reference cases (leading text and interpolation-only)
failed before the fix and pass afterward. Eight focused interpolation/error-recovery
checks pass on .NET 11, including existing observable formatting and Unicode cases.
This is not execution evidence for .NET Framework or NanoFramework.


### Tuple metadata emission (2026-09-28)

Tuple syntax continues to use System.ValueTuple on ordinary .NET targets. Target
metadata emission retains the tuple projection's underlying constructed type for
nested generic arguments and field owners; labels remain source/attribute metadata.
Construction emits an ordinary instance constructor reference rather than applying
MakeGenericMethod to a temporary metadata proxy. Tuple types remain in the selected
metadata context when used in signatures. No new Runtime Contract option is needed.
The focused .NET 11 regression inspects nested ValueTuple metadata and executes the
result (42); this does not claim .NET Framework or NanoFramework execution.


### neoCLR tuple identity (experimental, 2026-09-28)

On the isolated neoCLR branch, TargetCoreAssemblyName = NeoCLR.CoreProbe selects
System.Tuple instead of System.ValueTuple in tuple binding and runtime type lookup.
The existing project property RavenTargetCoreAssemblyName supplies this selection;
there is no new general RuntimeTupleContract option. Only the value-type Tuple
family in NeoCLR.CoreProbe receives tuple special-type recognition. .NET's reference
System.Tuple remains an ordinary reference class. The semantic tuple projection
retains its element names, while emitted fields and constructors use the underlying
constructed target type. TupleElementNamesAttribute is supplied by the target reference.

The matching neoCLR reference/runtime currently supplies arities one through seven.
Empty parentheses retain the existing RuntimeUnitContract (System.Void); one-element
construction is nominal, since Raven rejects one-element tuple type syntax. Wider
flat tuples/Rest and the full .NET ValueTuple library API are not claimed. The native
consumer and metadata/layout checks live in neoCLR docs/experiments/tuples. Main's
90b996b1b fixes metadata tuple projection independently using .NET; it was integrated
here as ee3a23d15. The separate existing native void-pointer correction from
adaaa3db2 is retained with this branch's nominal-Void generic signature handling.

Validation: 41 focused target-branch compiler tests pass, as do nine neoCLR native
consumer cases and 70 importer layout/signature checks. The matching API snapshot
and focused tuple reference rendering pass; no full website build or SDK packaging
is part of this slice.

## Parameter pattern presentation metadata

Patterned parameters emit
`Raven.Runtime.CompilerServices.PatternParameterAttribute(int version, string pattern)`.
The attribute targets parameters and has read-only `Version` and `Pattern`
properties. The compiler embeds its definition when the target references do not
supply the constructor. This requires no new Runtime Contract option or runtime
pattern-matching service.

Version 1 stores the trivia-free Raven binding-pattern spelling, such as `(x, y)`
or `[head, ..tail]`, without the input type or a complete method signature. The
consumer reconstructs detached pattern syntax and combines it with the actual
CLI parameter type. Generic substitutions therefore update the displayed input
type while preserving binding names. The attribute supplies presentation data;
it does not change parameter count, overload identity, named-argument labels,
or invocation behavior. Extraction still belongs to the callee.

Unknown versions, malformed patterns, and duplicate pattern attributes are
ignored for presentation. The normal parameter/type display remains available.
Metadata parsing is bounded. Source comments and whitespace are not preserved.
The present coverage proves tuple, sequence/rest, discard, nested bindings, and
generic input types; nominal deconstruction also round-trips through this
representation. Explicit property patterns also round-trip and display on one
line. Semantic substitution inside typed pattern nodes remains part of the
broader redesign.

Validation: emitted metadata and separate-compilation import/display tests run
on .NET 11; editor signature-help tests run on .NET 10. This does not establish
execution on .NET Framework, NanoFramework, or neoCLR.

## Resolved contract ownership

`CliRuntimeContract.ResolveTypeOf` validates provider visibility, type kinds,
arity, assembly ownership, Current getter shape, and resolver signature. Binding
and emission consume the resulting semantic symbols through the existing internal
compilation entry point. The provider may be source-defined or imported; no host
reflection is needed to validate it. Resolved symbols are not cached in a shared
target singleton or reused across compilation snapshots.

Post-load unit validation uses the compilation's assembly-qualified metadata
lookup, retaining its existing precedence and cache. That helper remains internal;
no lookup/cache API is added to public consumers. Discovered-core identity is
passed to the runtime contract as a name. Emission-option identity comparison and
EmitOptions construction reside in `DotNetCompilationEmitter`. Target and backend
validation use `TargetDiagnostics` for the unchanged RAVT003 diagnostic identity.

This extraction preserves validation rules, emitted core identity, and failure
behavior. Reflection core handles and other .NET dependencies still exist in
shared compilation services, so it does not establish a replaceable target yet.

## Host assembly services

`DotNetCompilationTarget.HostRuntime` owns host assembly registration/loading,
trusted-platform discovery, assembly/path caches, runtime type lookup and host
emit-core discovery. Shared compilation delegates through internal entry points
that preserve setup ordering. This host execution service is distinct from the
semantic-data loader and runtime contract: a host implementation is not evidence
that a type is available in the selected target's reference universe. See
[metadata import ownership](metadata-import.md#host-assembly-service-ownership)
for cache lifetime and remaining reflection dependencies.

## Per-compilation semantic projection

The .NET target owns a single lazy ReflectionTypeLoader and injects it into its
semantic-data loader. Imported members and Compilation's reflection APIs use the
same compilation-bound projector. Allocation is independent of setup, and shared
metadata sessions never own projection caches. This keeps symbol identity local
to each snapshot without adding reflection methods to ISemanticDataLoader.
Reflection APIs and core handles still exist on Compilation; full target replacement
requires further separation.

## Loader dependency composition

The .NET target passes references and metadata import options explicitly to session
setup, then constructs its loader with the session, reflection projector and host
service. Host registration and discovery stay inside the .NET implementation;
Compilation no longer serves as a host-service registry for the loader. The shared
semantic loader interface remains reflection-free. Its .NET implementation still
uses CLI assembly symbols and a compilation-bound projector, so this is preparation
for target replacement, not a new selectable target or cross-compilation mode.

## Loader-owned metadata session reuse

The .NET semantic-data loader validates any previous metadata session offered by
its target. `Compilation` no longer fingerprints PE files or supplies a reuse
boolean. The session retains only a compilation-independent input snapshot and
metadata context; every compilation still creates its own loader and symbols.
This applies to both ordinary .NET and the experimental neoCLR CLI bridge.
A future native loader must own the revision and identity rules of its own inputs.

Reuse requires the same import options, resolved core selection, and ordered
supplied-file stamps (absolute path, existence, length, last-write time). Input
order matters because core discovery and duplicate-identity admission select the
first input. Reordering colliding references now opens a new context, preserving
the old compilation's symbols while exposing the new reference surface. Changes
between host-assisted and explicit-reference imports cannot reuse a session.

This retains the existing size/time revision policy, not content hashing or an
atomic snapshot during concurrent file writes. Host-assisted fallback paths keep
their existing process-wide registration lifetime and are not independently
revision-tracked. Prefer `CompilationOptions.DotNet` with a complete explicit
reference closure for isolated inputs. No emission ABI or neoCLR bridge encoding
changes in this extraction.

## Constructed type emission boundary

`ConstructedNamedTypeSymbol` supplies semantic definitions and type substitutions.
The .NET backend's `ConstructedTypeCodeGenResolver` constructs reflection types from
those facts, obtains source type builders, and maps generic method/async parameters
through the current CodeGenerator. It stores no reflection handles on the semantic
type and adds no reflection methods to the semantic interfaces.
Both the C# and Raven implementations resolve arguments in emitted order
into a single array. They consult the method body mapping before falling back
to a signature or an async state machine mapping. Two emissions of the same
constructed symbol may therefore produce different runtime types. The shared
`RuntimeResolverContractTests` exercise this with reversed tuple parameters
and independent mappings in two generators.

`SubstitutedMemberCodeGenResolver` resolves constructors, methods and fields from
substituted semantic members. Reflection lookup, TypeBuilder mapping, fallback
order and caching remain backend operations. Substituted symbols expose semantic
original definitions and containing types; they no longer accept a CodeGenerator
or return reflection members. All reflection/codegen dependencies have been removed
from the constructed-type symbol file.

Both implementations request the full substitution list for source builder
cache lookups. Imported members resolve against the constructed reflection
type. Methods can fall back to metadata tokens when the owner has the same
generic definition. If reflection cannot enumerate fields because a source
type is still under construction, the resolver maps the definition's field
with `TypeBuilder.GetField`. Ordinary and substituted imported fields use
the same runtime type comparison. Shared .NET tests invoke the capacity
constructor and public `Add(string)` on a closed `List<string>` and read a
field from a closed tuple.

`MethodSymbolCodeGenResolver` dispatches .NET methods and constructors
to the source, imported, substituted and constructed member resolvers.
A method type parameter can have different runtime bindings during the
same emission, including when a closure or state machine owns the slot.
A constructor on `List<T[]>` must therefore follow the current binding
of `T` each time. The resolver skips symbol-only caching for owners that
depend on method slots. The constructed member builder cache likewise
excludes substitutions containing those slots. Closed substitutions
remain cacheable. `MemberBuilderCache` keeps definitions separate from
constructed members. Default and empty argument lists select the same
definition. A nonempty list must match in order using symbol equality,
and a miss never falls back to the definition.

The resolver and the async method builder check use
the same cycle-safe traversal of type arguments and element types.

`AttributeDataFactory` preserves enum and array constant types when
the destination is `object`, including named field and property arguments.
On .NET, `CustomAttributeEmission` uses that information to reconstruct
the enum value or select the array element type even for an empty array.
The declared constructor signature still selects the overload. Conditional
attributes omitted by the compilation are skipped before constructor lookup.

On .NET, `EmbeddedAttributes` defines fallback attributes when selected by
`CodeGenerator`. It retains constructor builders so emission does not need
to inspect parameters on a newly completed type. Read-only property getters
use the property name, including `get_Length` for fixed-length arrays on
parameters and return values.

The .NET array length optimization checks for a receiver before inspecting
its type. An unqualified static property read can omit the receiver, including
when reading the previous value for a compound assignment.

On .NET, `Scope` allocates its local map on first use and checks its parent
for missing symbols. Resources are disposed in reverse declaration order,
starting at the innermost scope. When lowering leaves explicit cleanup
locals, `DisposalEmission` walks through intervening expression and statement
generators to the next owning scope. A branch stops before its destination
scope. A return or throw preserves its operand before cleanup. Each exit
resolves the target's `IDisposable.Dispose` once for all its cleanup scopes.

All labels attached to a loop share its
break and continue destinations. An unlabeled branch uses the nearest
loop, while a named branch searches outward for its label. Each protected
scope records its exit label. Branches compare the enclosing regions by
scope identity because separate regions can share a method exit label.

On .NET, each `MethodBodyGenerator` owns one root generator, scope and
IL builder. Lambda lowering finishes before this state is created. Label
and scope maps use symbol identity and are allocated on first use. Returns
through exception regions within one body share an exit label and, when
needed, a value local. A nested lambda has its own exit state. Runtime
async payload resolution is cached only for the current method.

On .NET, `MethodBodyEmission` dispatches entry-point bridges and state
machines before consulting synthesized bodies and source declarations.
It initializes a constructor's receiver before local declaration can
capture it. Expression-bodied accessors use statement emission for writes
and expression emission for reads. The method host owns label completion.

`TopLevelEmission` prefers the lowered compilation unit. Async fallback
reuses the original block or builds one from executable statements and
its resources before applying async lowering. The synchronous fallback
allocates ordinary locals before resources and defines local functions
after both. Top-level emission and debugger mapping use the same source
order, including statements inside a file-scoped namespace and excluding
local function declarations.

On .NET, `SequencePointSource` maps bound statements to executable syntax.
It searches for original mappings in the declaring model and then other
source models before trying propagated mappings from lowering. This keeps
match guards and arm bodies associated with their authored spans. When a
statement has no direct mapping, a bound-tree walk can recover a source
location from its children. Highlighting may expand to an enclosing
statement or call only within the current lambda's source span.

On .NET, `SequencePointEmission` owns portable PDB document reuse, hidden
debug entries and visible source ranges. A hidden entry needs only the
declaring tree, including the original method's tree for synthesized
state-machine bodies. Visible points use authored macro origins and keep
distinct IL offsets even in Release. The emitter indexes accepted ranges
by document path and source position without changing emission order.
Adjacent ranges are allowed. A later overlapping point is suppressed.

On .NET, `EntryPointEmission` adapts the selected implementation to the
synchronous process entry point. For `Task` and `Task<int>` it checks the
compilation's cached runtime async decision before looking up the exact
host overload of `HandleAsyncEntryPoint`. Other supported tasks and the
fallback path use the awaiter. For direct or awaited `Result` values the
bridge selects case extractors by case identity, even when both cases
carry the same payload type. It boxes value-type failures for standard
error and returns exit code 1.

On .NET, `FunctionBodyEmission` selects a lowered block before requesting
an expression fallback. Async arrow methods with parameter patterns keep
their parameter binding statements during lowering. Constructor callers
retain control of initialization and the final return. Lambda emission
initializes captured parameters before executing the rewritten body and
clears the active closure on exit. Both lambda and enclosing-method
captures use the same static or instance argument positions.

On .NET, `MethodBlockEmission` declares locals introduced by lowering and
registers labels before emitting forward jumps across cleanup scopes.
A final expression eligible for an implicit return uses ordinary return
emission. Fallthrough disposes the block's resources before a shared exit
reloads any saved return value. The block and conditional statement emitters
use the same check for terminating branches, including terminal runtime
faults. Nested initializer blocks leave the final return to their caller.

On .NET, `FieldMetadataEmission` defines ordinary fields, backing fields
and enum constants. The type generator owns the field builder cache.
`UnionLayout` chooses the layout once when defining a struct union.
Generic unions and payloads containing managed references need sequential
storage. The scan distinguishes constructed types such as `Box<int>` and
`Box<string>`, even when they share a generic definition. Only an explicit
layout permits the emitter to place alternative payload fields at the
same offset. These CLR offsets do not specify native neoCLR storage.

On .NET, `DelegateMetadataEmission` defines the runtime-managed delegate
constructor and `Invoke`. It shares `ParameterMetadataEmission` with
ordinary methods and constructors. Position zero describes the return
value. Callers supply the positions of explicit parameters so a hidden
closure argument retains its own slot. Nullability, tuple element names
and fixed array lengths apply to both inputs and results. Default values,
parameter direction and lifetime annotations apply to inputs.

On .NET, `AccessorMetadataEmission` registers property and event methods
with their containing type and the member builder cache. It reuses each
accessor independently. An existing getter therefore cannot prevent
registration of a setter.

`PropertyMetadataEmission` emits index parameters in declaration order
and preserves fixed-length array metadata. Field-only storage skips
property emission. Extension containers expose the accessor methods
without a CLR property. `EventMetadataEmission` links the add and remove
methods to the event for both field-like and custom events. Both property
and event builders preserve nullability, tuple names and custom attributes.

On .NET, `EventAccessorEmission` emits field-like event subscriptions and
removals using the two-delegate overloads of `Delegate.Combine` and
`Delegate.Remove`. The emitter caches those methods across compilations.
It resolves the backing field and delegate type in the current compilation
so generic and static events use the correct storage. Custom accessor
bodies, including partial event implementations, use ordinary body emission.

On .NET, `ConstructorEmission` uses `FieldInitializationPlan` to emit
instance field initializers before the base call for reference types and
after receiver initialization for value types. Explicit `self` delegation
preserves the delegated constructor's writes. Lifecycle blocks run before
primary initializer blocks. Synthesized record copies call an accessible
base record copy constructor when available. Union carriers initialize
value storage or call the object constructor according to representation.

On .NET, `StateMachineEmission` selects the lowered body for each async
or iterator member. During `MoveNext` emission it maps lowered nodes back
to source syntax and prepares persistent captures before declaring locals.
It restores the previous lambda closure when emission exits. Generic
methods bind source type parameters to state-machine slots for the duration
of emission. Methods without type parameters skip that scope.

Async symbol substitution and .NET method-body emission share
`StateMachineTypeSubstitution`. Symbol maps distinguish parameters by
owner and ordinal in both directions. During emission, a constructed
machine supplies its concrete arguments before the emitter falls back
to open slots. Replacing an array element preserves the original rank,
vector status and fixed length, including inside generic arguments.
Unchanged generic types retain their identity.

On .NET, `StateMachineMetadata` emits attributes for async methods,
iterators and async iterators. An open generated state machine is named
by its generic type definition. A source parameter such as `T` cannot
be resolved as an assembly type when reflection reads the attribute.
Closed builder type arguments retain their assembly-qualified names.

`AttributeBlob` uses the .NET metadata writer for serialized strings,
including UTF-8 byte lengths in union case and companion attributes.
The .NET framework closed-class contract uses the named `DerivedTypes`
property. The fallback closed hierarchy contract takes its type array
as a constructor argument. The target still selects the contract.

`SignatureMetadata` computes .NET nullability flags and tuple names
separately. Nullable annotations follow the physical generic signature,
including a value-type slot for each nested `ValueTuple.Rest`. A nullable
eighth element therefore follows the first Rest slot. Tuple names follow
logical element order before nested names and the unnamed Rest slots.
Both traversals include enclosing generic arguments in CLI order.

On .NET, `GenericParameterEmission` writes variance, special constraint
flags, custom attributes, nullability and named bounds for both type and
method parameters. A `struct` constraint carries the non-nullable value
type and default constructor flags. As in C#, reflection also exposes
`System.ValueType` through `GetGenericParameterConstraints()`. The emitter
resolves that bound through the selected runtime contract when no explicit
base bound is present. Native neoCLR constraint kinds are unchanged.

`RuntimeGenericBindings` tracks .NET generic parameter bindings during
emission. A closure or state machine pushes one binding per alias, even
when it repeats the enclosing type. Exiting that scope restores the
previous binding. Disposing a scope twice has no further effect.
Metadata proxies retain an immutable snapshot of remapped slots, so
later changes to the active bindings cannot alter earlier signatures.
The emitter registers all builders before resolving any constraints, so a
bound can refer to a later slot. The second pass marks each builder before
resolving its bounds. Registering another alias for that builder preserves
its original constraints. This needs no per-call buffer of registration
flags.

`RuntimeTypeParameterResolver` uses the active binding for a .NET
signature. Method bodies skip signature-only placeholders and can use
an enclosing concrete alias. If a method parameter must be matched by
ordinal against the currently emitting method, that result is valid only
for the current lookup. It must not replace the requested symbol's own
binding. Metadata lookup guards against recursive owner resolution and
preserves scoped bindings when a placeholder is active.

`RuntimeMemberLookup` resolves .NET methods and constructors from symbols.
For a constructed owner, it matches the original declaration before
substitution can give two overloads the same parameter types. It then
projects the selected member onto the requested owner. Wrappers exposing
only a substituted signature can also match directly on the owner.

On .NET, object creation and ordinary calls share argument emission.
When a later argument contains a spread, a previous `ref` or `out`
argument can already be a local holding a managed address. Loading that
local preserves the original destination. Taking the address of the
local itself would direct the write to the temporary.

A constructed constructor gets its generic arguments from the declaring
type even when the method has no type arguments. For example, resolving
the parameterless constructor for `List<string>` yields a constructor
that can create a `List<string>`. Constructor parameter lookup applies
by-reference passing after resolving the active element type. The
emission cache stores the final constructor after owner correction.

`RuntimeMemberMapping` projects a selected .NET method or constructor
onto another construction of its declaring type. Within a reflection
context it uses `GetMemberWithSameMetadataDefinitionAs`, so changing an
owner argument preserves overload identity even when a parameter type
changes. Constructed methods retain their method arguments. Unfinished
constructed types use `TypeBuilder` with the member on the open definition.

Across reference and runtime contexts, the mapper compares the declaring
definitions and open signatures before projection. A by-reference
parameter includes its element type. Missing or unsupported mappings
return no match so the caller can retain its original member or resolve
a constructor from the symbol signature.

When projecting .NET methods and constructors, `RuntimeGenericScope`
checks for method slots anywhere in the declaring type, including nested
generic arguments and array elements. A parameterless member can still
need remapping. Generic methods may use method slots in their own
signatures. Non-generic members also check parameter and return types.
The check uses `IsGenericMethodParameter` because signature placeholders
can throw when asked for their declaring method.
An already projected constructor stays on its target type. When a
different projection is required before a generated type is complete,
the resolver uses its registered source constructor instead of calling
`GetConstructors` on an unfinished `TypeBuilder`. If no builder is
available, it retains the resolved constructor.

`ImportedMemberResolver` resolves .NET methods and constructors against
the declaring type for the current emission. A PE symbol can own a member
on an open generic definition even when the reflected declaration is closed.
If both refer to the same definition, the resolver projects the closed
metadata type into the emission context before lookup. For example,
`Dictionary<string, int[]>.ContainsKey` retains the value type even though
only the key type appears in the method signature.

If the owner remains open, method lookup can infer owner slots from the
signature. It reuses the candidate list, checks array shape and ignores
method-owned slots. An inferred member must match the original module,
metadata token and signature. A constraint failure for one candidate
allows lookup to continue.

`ConstructedMethodCodeGenResolver` handles generic method reflection lookup
and signature matching. The .NET backend uses `ConstructedMethodProjection`
to map symbols to runtime arguments and resolve async state machine slots.
Bound arguments use the caller's scope. A parameter in the callee signature
uses the substitution recorded on `ConstructedMethodSymbol` once, then
projects the replacement in caller scope. The current emission owns runtime
mappings. No reflection handles are stored on semantic symbols.

For imported .NET methods the selected metadata definition determines
the overload. The resolver compares the open signature before calling
`MakeGenericMethod`, so constraints from an unrelated overload cannot
reject the selected type arguments. A name and arity match alone cannot
replace that definition. For a constructed owner such as
`Box<First>.Select<Second>`, Reflection.Emit may require lookup on the open
type. The resolver matches the original imported declaration there, projects
it onto `Box<First>`, then applies `Second` to the method. The projected
owner already uses the caller's slots. Applying method substitutions to it
again can replace `First` with `Second` when their slot numbers overlap.

The source builder path still maps the declaration
onto its constructed owner and prefers the active closure or async slot.
Both cached and reflected candidates use the same parameter and return
checks when reflection exposes a complete signature.

Projection shares a reference-identity recursion guard across sibling arguments
and removes each symbol on exit. This permits repeated slots in a tuple or
generic argument list. State machine normalization reuses the newly allocated
argument array and copies nested reflection arguments only on substitution.

The .NET backend uses `RuntimeMemberSignature` for method and constructor
lookup. Imported methods retain their metadata signatures even when a
constructed owner has substituted the symbol parameters. Generic slots
compare by owner kind and ordinal. When an open runtime definition is
compared with a construction, the definitions must match before examining
arguments. Comparing candidates never needs to instantiate an unrelated
definition. Tuple comparison walks the nested `ValueTuple` rest types in
order without constructing a flattened element array.

Ordinary and constructed method lookup share `RuntimeMethodSignature` in the
.NET backend. It compares CLI signatures across reference and runtime
reflection contexts. Nested names include the declaring type. Generic slots
match by position and method or type ownership, independent of parameter
names. Matching descends through constructed arguments, pointers, by-reference
parameters and arrays. Array rank alone cannot distinguish a vector (`T[]`)
from a rank-one multidimensional array (`T[*]`). Both rank and vector status
must agree. This comparison does not change native neoCLR metadata identity.

For .NET union patterns and propagation, `RuntimeCarrierProjection.CloseMethod`
uses `RuntimeMemberMapping` to project the selected extractor onto the
constructed carrier. This covers both runtime types and unfinished builders.
For example, the open method on `Carrier<T>` must accept the closed output
slot when called on `Carrier<int>`. If projection is unavailable, the original
method remains the operand.

`UnionPatternEmission` uses the resolved method's declaring type and output
parameter when available. With target metadata enabled, it derives storage
from the selected symbols because proxy methods only represent calls. Member
matching loads a matching struct by address. After a runtime type test it
keeps a reference receiver on the stack or unboxes a struct into a typed
copy, preserving the original input local. Extraction and the nested pattern
must both succeed.

`RuntimeCarrierProjection` resolves the local type for a single by-reference
parameter in .NET carrier extraction. Pattern matching, propagation,
conditional access and entry-point bridges share this lookup. Only closed
declaring types supply owner arguments. Method placeholders remain open,
including inside arrays and by-reference types. A persisted reflection
builder can report `ContainsGenericParameters` as false for an unfinished
case containing open slots. Substitution walks its arguments before
deciding whether the case can be reused. When closing a nested case,
lookup prefers the exact metadata name. The fallback compares the entire
name before the arity suffix and requires a compatible argument count.
If the carrier cannot close the case, lookup preserves the original type.

`TypeSymbolExtensionsForCodeGen` resolves type symbols in the reflection
context selected for each use. Generic arguments prefer an explicit list
of the required arity, then direct arguments, then the complete list
including outer arguments. When an explicit method slot is unavailable,
resolution can retry the normalized direct arguments. The resolver keeps
the unit-to-void policy at the top level and uses a void pointer for
`*()` regardless of the unit storage type.

For the .NET tuple representation, the resolver constructs the final
group of one to seven elements first. It then wraps each preceding group
of seven around the current `Rest` type. This keeps element order and
avoids recursively copying every remaining suffix of a wide tuple.
The selected runtime contract supplies the tuple family name.

`RuntimeTypeSubstitution` preserves array shape when substituting a generic
element or projecting a PE array symbol. Method placeholders expose their
slot kind even when `DeclaringMethod` throws. Owner arguments are applied
simultaneously so reversing two open slots does not recursively reapply
the same mapping. Method slots inside replacement arguments still resolve.
Async state machine slots can be absent, in which case the corresponding
parameter remains open. Unchanged constructions retain their reflection
objects. Both module import and general reflection import
preserve the difference between vectors and other rank-one arrays.
Other symbol implementations and shared compiler adapters remain .NET-specific;
this does not make all symbols platform-neutral.
Repeated-emission coverage exercises imported generic containers and tuple fields
with source generic arguments, source field reads/writes, and both source and
imported generic method calls. It checks resulting values, generic arguments and
emitted assembly ownership.

## Backend member entry points

The per-emission RuntimeSymbolResolver exposes constructor, method and field
resolution. Field emitters, including async/closure storage paths, use that backend
entry point. The former field extension in the Symbols namespace is removed; tuple
field unwrapping stays inside FieldSymbolCodeGenResolver, which retains target
metadata proxy checks and source/imported/substituted field dispatch.

The resolver is a .NET backend service returning reflection objects, not a
platform-neutral target interface. PE metadata accessors remain available for
metadata normalization and documentation. Type resolution uses a shared policy-aware implementation, with signature
convenience helpers retained for internal backend callers. Repeated-emission coverage
includes named generic tuple field access alongside imported and source fields.

## Type-resolution usage and Unit policy

RuntimeSymbolResolver passes both RuntimeTypeUsage and treatUnitAsVoid to the same
recursive type resolver. Signature and method-body requests retain their distinct
generic-parameter mapping rules. CustomAttribute requests use host reflection types
needed by custom-attribute construction instead of the target-only metadata fast
path. Attribute emission and specialized method-body callers use this entry point;
the separate attribute/method-body helper methods have been removed.

When a constructed type supplies explicit arguments, the .NET resolver
looks up its open definition in signature mode before resolving the
arguments in the active method context. Closing the definition with its
own slots too early can leave a source union constructor referring to
unbound type parameters. The generic array `try` regression exercises
both success and exception constructors of `Result<T[], Exception>`.
Custom attribute resolution keeps its host reflection policy.

Usage does not implicitly choose Unit erasure. With treatUnitAsVoid enabled, only
top-level Unit resolves to void; Unit nested inside arrays or generic types remains
a value type. With it disabled, method-body Unit resolution preserves the emitted
or runtime Unit type. Previously the backend facade ignored CustomAttribute usage
and forced void for every method-body Unit request. Focused tests cover both fixes
and nested Unit preservation. This remains an internal .NET backend policy, not a
new source-language feature or a cross-platform type conversion API.

## Semantic attribute usage validation

Attribute target and multiplicity diagnostics read AttributeUsageAttribute from
semantic AttributeData and walk the attribute type's semantic base chain. The
nearest declared usage supplies the complete contract: an omitted AllowMultiple
on that declaration defaults to false, even if a base declaration allows repeats.
Without a declared usage, the existing defaults remain all targets and no repeats.
A visited-type guard bounds traversal for erroneous inheritance cycles.

Imported named types now project their metadata attributes through the existing
PEAttributeDataFactory and cache the resulting semantic AttributeData per symbol,
including constructor and named arguments. Previously these types inherited the
empty default GetAttributes implementation, leaving the host fallback to supply
missing usage information. Attribute decoding retains the existing PE-member
best-effort policy: an unreadable attribute set returns empty.

Validation no longer resolves or loads host CLR types to obtain AttributeUsage.
Source-defined attributes and imported reference-only attributes therefore use the
same semantic path, including inherited usage. Regression coverage uses a CLI
reference assembly that the host rejects for execution and validates its derived
attribute's target restriction and multiplicity through explicit references.
System.AttributeUsageAttribute and AttributeTargets remain .NET contract names;
a future platform may require different mappings. This change removes host
execution from this validation decision, not all attribute-related .NET concepts.

Imported attribute projection also requires marker classification to avoid symbol
display: union detection compares attribute metadata names directly. Formatting a
type to classify it can reenter union detection through attributes on that type
and overflow the stack. A focused regression displays AttributeUsageAttribute
itself and verifies it is not classified as a union.

PE named-type union classification uses the loader's validated PEUnionSymbol shape,
not attribute projection. A marker alone does not establish a supported union;
classification must also avoid eagerly decoding attributes or initializing source
declarations. Incremental demand-driven binding tests cover this distinction.

## Removal of the shared CLR conversion adapter

The public `TypeSymbolExtensions.GetClrType(TypeSymbol, Compilation)` extension
has been removed. It had no production callers after attribute usage validation
moved to semantic data. Its separate conversion algorithm mixed host lookup with
core metadata lookup, assumed core-only named types, and imposed an implicit
Unit-to-void policy. Keeping it would create a second type-resolution policy
outside the selected backend.

This is an intentional API break. Semantic consumers should use TypeSymbol and
the semantic model directly. Internal .NET emission uses RuntimeSymbolResolver
with explicit RuntimeTypeUsage and Unit policy; it is not a public replacement
API. Its coverage includes constructed generic types and arrays, verifying that
signature types and their generic arguments remain in the target metadata
context while custom-attribute requests use host reflection types. Existing
Compilation reflection adapters remain and need further boundary work.

## Semantic common-type inference

TypeSymbolNormalization owns the common nominal type selection used by its
GetBestCommonType path. It no longer calls the .NET codegen type helper. The
algorithm reads base types, interfaces, aliases and literal underlying types from
semantic symbols without reflection handles or a code generator. A shared
non-object base is preferred; otherwise a shared interface is considered before
object fallback. Existing interface enumeration order is preserved, including
the existing first-match policy when several interfaces are shared.

This is an ownership change, not a new conversion or target policy. Nullable and
union normalization and binder-specific inference paths are unchanged. The
selected loader still supplies the semantic type hierarchy; a future loader
can supply that hierarchy without implementing .NET reflection conversion.

## Target-owned emission service

Each .NET compilation target composes an internal ICompilationEmitter. Its Emit
operation accepts caller-owned output/debug streams and emission options and
returns EmitResult containing only backend diagnostics. Compilation performs
setup, semantic checks, macro preparation and resolved-contract validation, then
combines its diagnostics with the backend result without assuming success. Macro-plugin compilations use their
own target's emitter and validate against their own resolved metadata context.

The shared Compilation emission path validates the emitting compilation's resolved
target contract even when semantic diagnostics were supplied by a caller. Normal
and macro-plugin emission use that same path. DotNetCompilationEmitter owns .NET
artifact-option validation and selects the output core identity from the metadata
core before constructing a fresh CodeGenerator or writing either stream. It no
longer depends on DotNetCompilationTarget. TargetDiagnostics preserves RAVT003 and
RAVT005 identity across target/backend validation. Setup, semantic and resolved
contract errors still prevent emission. A failure preserves earlier semantic warnings. The
service does not dispose caller streams or cache mutable code generators between
emissions. Unexpected implementation or I/O exceptions retain existing behavior;
this change does not catch all exceptions or promise transactional output.

This is an internal boundary, not an independently selectable codegen plugin.
EmitOptions still carries the existing .NET core-identity option, and Compilation
still composes DotNetCompilationTarget directly. A future target requires its own
loader, runtime/platform contract and emitter together; no cross-target emission
or public backend selection is enabled here.

## Explicit .NET host-service access

The internal Compilation.ResolveRuntimeType overloads have been removed. .NET
codegen and reflection projection now call the target-owned DotNetHostRuntime
service directly. Compilation retains a single internal DotNetHostRuntime
accessor that completes setup before exposing that service, preserving metadata
registration and same-thread setup reentrancy behavior. This is a transitional
.NET implementation entry point, not a platform-neutral semantic API.

A compilation returns the same service on repeated access; derived snapshots
receive their own service. Existing process-wide assembly/path caches remain
unchanged. Host type resolution does not make the host type available to semantic
binding or replace the target metadata core. Focused tests exercise initial
access before metadata lookup and both metadata-type and semantic-symbol mapping.

### Generated record Object equality annotations (2026-09-24)

Generated record Equals copies the parameter type from the selected Object.Equals
contract, including nullable reference metadata, instead of replacing it with an
unannotated Object. Body selection unwraps that annotation to identify the Object
overload. CLI method identity and equality behavior are unchanged: null and unrelated
objects compare false, and matching record components compare equal.

This is a general compiler correction requiring no Runtime Contract configuration.
Regression coverage checks emitted metadata, imported symbols and execution on
.NET 11. It does not widen the separately generated typed Equals parameter, add
nullable value types to other targets or imply .NET Framework/NanoFramework testing.


### Nullable value declaration policy (2026-09-24)

AllowNullableValueTypes defaults to true for .NET compatibility. Targets can opt out
through CompilationOptions.WithAllowNullableValueTypes(false), the project property
RavenAllowNullableValueTypes=false, or --no-nullable-value-types. An explicit
--nullable-value-types re-enables the policy for a compiler invocation. Project
loading/saving preserves the option, and the language-server project fingerprint
includes it so edits invalidate stale semantic state.

Binding reports RAV0407, "Value types can't be declared as nullable", for source
nullable value declarations, including primitive, enum, declared struct and
struct-constrained generic types, nested annotations and explicit Nullable<T>
declarations. Nullable references remain supported. Error bindings prevent emission;
valid metadata and default .NET behavior are unchanged. This is a source declaration
policy, not a ban on imported/inferred nullable values or a metadata rewrite.
Unconstrained generic parameters are not classified as known value types.

This general option does not select any runtime-specific defaults. A target that
lacks Nullable<T> can enable the restriction for an earlier actionable diagnostic;
it must still validate its runtime/importer surface independently. No .NET Framework
or NanoFramework execution is claimed.


### Typed record-class equality annotations (2026-09-24)

Generated typed record-class Equals now takes the nullable record reference. Nullable
record arguments and literal null select typed equality rather than falling back to
Object.Equals. The existing body returns false for null and compares matching record
components. Generated record-struct parameters stay non-nullable values. User-written
Equals methods retain their annotations and suppress duplicate synthesis.

The emitter also ignores top-level nullable reference annotations when matching
interface parameter/return slots, consistent with binding and CLI reference type
identity. It preserves nullable value wrappers. The mismatch previously caused a
TypeLoadException after changing the synthesized Equals signature: IEquatable's
implementation was no longer emitted with the required dispatch flags.

No Runtime Contract configuration changes. Tests cover overload selection, reflection
and reimported metadata, typed/interface invocation, explicit declarations and generic
record-class construction on .NET 11. Nested generic signature matching is not redesigned
here. The .NET comparison follows Microsoft's
[record reference](https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/record)
and is separately checked on .NET 10 by the integration baseline. No .NET Framework
or NanoFramework execution is claimed.


### Record comparison operator annotations (2026-09-24)

Generated record-class `==` and `!=` accept nullable references on both sides,
matching their existing null and value-equality behavior and the .NET record
contract. Record-struct operands remain values. Explicit operators retain their
authored annotations and suppress synthesis, including mixed annotated operands.
Internal equality null guards use Object.ReferenceEquals; invoking overloaded
equality here can recurse or let custom operators change the null test.

No Runtime Contract option changes. Tests cover emitted and reimported metadata,
null/equal/different operands, explicit declarations and custom-operator isolation
on .NET 11. The integration baseline compares .NET 10. No .NET Framework or
NanoFramework execution is claimed. Nullable value support is unchanged.

## Native implementing-type Self (neoCLR experiment)

`CompilationOptions.RuntimeSelfTypeContract` selects a fieldless public marker by
assembly and metadata name. MSBuild projects set `RavenSelfAssemblyName` and
`RavenSelfType`, with `RavenTargetPlatform=NeoCLR`; neoCLR uses `NeoCLR.CoreProbe` and
`System.Runtime.CompilerServices.Self`. Both settings are required. This option is
exclusive to the neoCLR experiment and is disabled for ordinary CLR compilation.

Capital `Self` is resolved in interface member signatures to this transport marker;
in a concrete type it denotes that declaring type. Lowercase `self` retains its
instance-value meaning. Interfaces gain no hidden generic parameter. Constrained
member lookup substitutes Self with the constrained type parameter, including
static properties and operators; implementation checking substitutes the concrete
implementer. Arrays and constructed generic signatures substitute recursively.
Array substitution retains rank and any compile-time fixed-length annotation;
substituting the element type must not erase that shape information.
Semantic member results expose the substituted signature. Emission retains the
original interface member and marker so the neoCLR importer can preserve native
Self dispatch. Inherited interfaces such as `ComparableTo<Self>` are concretized
on implementations. This metadata is transport, not directly executable CLR IL.

Calls to Self-dependent members through erased interface receivers are rejected.
Self-bearing interface methods with independent method type parameters are not
yet supported by this projection. The neoCLR application importer currently admits bounded numeric static generic
consumers and a bounded direct application Clone contract for class/struct
implementations. `Copy<T>(value: T) -> T where T: Cloneable => value.Clone()` binds
and emits a constrained call; the neoCLR importer preserves borrowed native Self
dispatch. General instance Self consumers and arbitrary constrained application
generics are not established by this compiler support. Native runtime validation
is authoritative for storage, conformance and dispatch restrictions.

`NativeSelfContractTests` covers nongeneric interface metadata, concrete Self,
constrained properties/operators and generic instance cloning, invalid implementations, erased calls and the
ordinary CLR opt-out. The neoCLR repository exercises the actual Number library
and records runtime/importer validation separately. No keyword token or TextMate
rule is added: Self remains a type identifier. Language services use normal binder
and semantic APIs; special completion suggestions for Self are not yet provided.


The subsequent neoCLR library migration replaces System.Clonable<T> with
nongeneric System.Clonable and Clone() -> Self, using these same settings and
emission rules. The target's class/struct cloning consumer now imports the actual
library contract. Update conformances and generic bounds to Clonable and rebuild
matching references. This is a neoCLR library/API change, with no additional
compiler option or ordinary CLR behavior change. Copy depth remains an explicit
implementation contract; Self guarantees only the result type relationship.

Known migration diagnostic boundary: an obsolete `Clonable<T>` generic bound can
reach the checked neoCLR importer, which rejects it as an unsupported bound.
Earlier generic-arity diagnostics are a deferred general compiler candidate;
validate independently before integrating outside this experiment. Missing
cloning bounds, wrong Self results and erased calls are compiler diagnostics.

Self inheritance remains an isolated neoCLR experiment, separate from the compiler
boundary/multi-target refactor. Self is anchored to the class declaring conformance:
Derived inheriting Base : Clonable retains Base-returning Clone, but does not
satisfy a native Self bound as Derived. Redeclaring Clonable requires a matching
Derived result. An explicit `func Clonable.Clone() -> Self` implementation can
coexist with the inherited Base method; virtual overrides keep the Base signature.
When matching an explicit implementation, the binder substitutes the implementing
type for native `Self` in method results and parameters, property types and indexer
parameters. Only the comparison uses the projected signature. The explicit mapping
still points to the original interface member.
Explicit and inferred generic calls validate this rule under the configured Self
Runtime Contract, with no additional target option. Metadata retains the declared
return types and explicit interface mapping. These are bounded feature changes;
broader neoCLR target integration follows the separate multi-target refactor.

Validation for the inheritance follow-up: 12 NativeSelfContractTests and 17 nearby
constraint/declaration regressions pass. The neoCLR repository separately records
native runtime tests and a System.Clonable consumer covering inherited base results,
virtual overrides, explicit derived mappings and invalid derived bounds/results.
No new keyword, TextMate rule or language-service-specific state is introduced;
existing semantic diagnostics carry the rule. LSP execution was not rerun.

### Transitional neoCLR CLI compatibility (2026-09-30)

`Targets.NeoClrCliCompatibility` owns the existing experimental assembly-name
rules. `DotNetRuntimeContract` preserves legacy core-name selection for inhabited
function results and the tuple family; `NeoClrCliRuntimeContract` selects those
representations directly. The PE loader uses the compatibility helper to recognize value-type `System.Tuple`
imports; shared bound-node facts use it to classify terminal `System.Fault` calls.
This extraction preserves behavior and adds no public options.

Under the legacy .NET contract, the configured core name must exactly equal
`NeoCLR.CoreProbe` for unit-returning functions to use `Func<..., Unit>` and tuple
construction to use `System.Tuple`. Other core names retain `Action` and
`System.ValueTuple`. Explicit neoCLR selection chooses the inhabited result and
tuple representations and separately validates the profile configuration. Imported tuple aliases
require that exact assembly name and a value type. Terminal Fault recognition
still depends on the method's own assembly, namespace-member marker and signature,
independently of the configured core. Neither importing the assembly nor these
compatibility rules constitute explicit target selection or capability validation.

The explicit profile below adds target identity and preset defaults while retaining
these compatibility triggers. No native neoCLR backend or cross-compilation is introduced.


### Explicit platform option: .NET foundation (2026-09-30)

`CompilationOptions.TargetPlatform` and `WithTargetPlatform(...)` identify the
coherent loader/runtime-contract/emitter selection. `TargetPlatform.DotNet` was the initial supported value and remains the default
for constructors and the
`CompilationOptions.DotNet` preset. The latter still uses only supplied references;
selecting a platform does not locate a reference framework, set a core assembly,
or overwrite separately configured runtime contracts.

All immutable option copies preserve this value. Unsupported enum values produce
unsuppressible `RAVT005` before reference initialization; emission returns that
error without changing PE/PDB streams, including when callers supply diagnostics.
Incremental metadata/declaration reuse and semantic-state transfer reject platform
changes. Workspace option changes can recover after an invalid platform selection.

This is the .NET API foundation, not a completed multiple-platform implementation.
At that initial checkpoint there was no NeoCLR preset or project selector; the
subsequent slices below add them. The existing neoCLR CLI compatibility rules still apply within the
current pipeline; this option does not enforce a strict .NET capability matrix.
A supported neoCLR CLI profile, project configuration and caller migration must be
defined together before replacing those rules with explicit target enforcement.


### Project platform selection (2026-09-30)

Projects may select the supported pipeline with
`<RavenTargetPlatform>DotNet</RavenTargetPlatform>`. An absent or blank value keeps
the existing .NET default. Names are case-insensitive and surrounding whitespace
is ignored. The property is evaluated by MSBuild, including imports and property
expansion. Saving a project writes the canonical platform name and loading it
again preserves the selection. `TargetFramework`, metadata-core selection and
explicit references remain independent; this property does not install or discover
reference assemblies or replace existing core/contract settings.

Both `DotNet` and `NeoCLR` are accepted names. Numeric enum values, combined names
and unknown names are rejected during project evaluation with an
`InvalidDataException` naming `RavenTargetPlatform` and its value. The compiler
driver reports this as a project-loading error and exits unsuccessfully before
emission. This project-format validation is distinct from RAVT005 for unsupported
platform values supplied through the compiler API.

The external neoCLR props file currently also selects the separate Self experiment.
It must not be copied wholesale into a preset on main. The profile below defines the supported configuration independently of that
feature. Migration of existing runtime consumers remains separate work. Existing integration props
without RavenTargetPlatform retain their prior behavior.


### Experimental neoCLR CLI preset (2026-09-30)

Use `CompilationOptions.NeoCLR` or `<RavenTargetPlatform>NeoCLR</RavenTargetPlatform>`
to select `TargetPlatform.NeoCLR`. This names the existing CLI bridge, using the
same CLI loader/emitter implementation as the .NET pipeline. Supply matching
`NeoCLR.CoreProbe` reference artifacts explicitly; the preset downloads nothing
and does not select the compiler host's framework references. Projects also
suppress default .NET prelude imports. No reference artifact is bundled here.

| Contract or policy | Preset default |
| --- | --- |
| Metadata and emission core | `NeoCLR.CoreProbe`, explicit-only |
| Unit | `NeoCLR.CoreProbe:System.Void` |
| Iteration | `System.Collections.Iterable<T>` / `Iterator<T>`, `GetIterator`, `MoveNext`, `Current`; array shape `System.Array<T>` |
| Propagation | `System.Propagatable<T, E, R>` (three-parameter interface) |
| typeof | `System.Introspection.TypeInfo`, `System.Runtime.RuntimeContext` |
| Characters | Grapheme representation enabled; Unicode-scalar option disabled |
| Async | Heap state machines and cancellation propagation enabled; exception capture disabled |
| Source nullable values and array covariance | Disabled |
| Framework projections | None |

These are existing compiler settings, not new runtime guarantees. Explicit project
properties override individual defaults; partially specified contract properties
inherit the remaining preset fields. API `With...` methods replace the requested
option as usual. Core and unit changes that contradict the fixed CLI profile
produce RAVT003 before loading references or writing output. Simply changing a
.NET options object's TargetPlatform to NeoCLR does not apply preset defaults;
start from `CompilationOptions.NeoCLR`. Missing references still produce RAVT004.

The preset does not include Self or record-equatability/hash mappings. Their
runtime props exist outside this main-line configuration, and consumers depending
on them must retain the appropriate feature compiler/configuration. Full feature
availability checks, native metadata/codegen, matching runtime execution tests and
consumer migration are pending. Non-core feature/contract overrides are not yet
validated against a complete neoCLR capability matrix. Existing per-contract
symbol validation remains in effect.

Explicit NeoCLR selection now chooses the inhabited function-result and tuple
representations. Legacy core-name triggers and imported Fault/tuple recognition
remain for compatibility until controlled callers migrate; ordinary .NET defaults
are unchanged. Selecting DotNet does not yet prohibit all legacy neoCLR settings.


An exploratory preset run used the neoCLR `feature/function-types` development
bundle; it is not a supported-feature acceptance gate. Native Function types remain
deliberately deferred until the metadata layer and complete compiler support exist. Native Function support is not on
neoCLR main at e4f6fe41. Raven main's bridge support and that runtime feature branch
must not be conflated. See the [bridge inventory](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/neoclr-cli-bridge.md) for the
branch-qualified result and eventual native metadata replacement direction.


### Function/structural-type branch isolation (2026-09-30)

The author clarified that native Function/structural-type work stays on feature
branches in both repositories. Raven's `codex/neoclr-structural-types` retains the
experimental inhabited unit-function transport, paired with neoCLR's existing
`feature/function-types`. Main keeps ordinary function syntax and nominal .NET
Func/Action behavior, including Action for unit-returning source functions.
Neither a NeoCLR preset nor the legacy core name enables structural Function
transport on main. This supersedes earlier recommendations to retain that
native-specific behavior on main. General target plumbing and other contracts
remain shared; native metadata/full compiler support are prerequisites for promotion.

Validation: 40 focused function, tuple and NeoCLR profile tests passed on the .NET
11 host; after simplifying the nominal-transport assertions, all five transport
cases passed again. This is compiler/CLI validation, not native runtime execution.

### Self target gate and nominal callback correction (2026-09-30)

Native Self requires both `TargetPlatform.NeoCLR` and an explicit
`RuntimeSelfTypeContract`. The .NET target reports RAVT003 before reference loading
or output writes when supplied that contract. Direct semantic queries also keep
ordinary user-defined `Self` types intact on .NET. The NeoCLR preset leaves the
marker opt-in; it does not promise complete native metadata/backend support.

Rebuilding neoCLR **main-based** runtime sources disproved the earlier assumption
that inhabited unit-function transport was structural-only: its nominal Func ABI
requires the same representation. Removing it makes callback types inaccessible
because that core exposes Func with an inhabited result, not Action. Retain this
bounded delegate transport policy on the shared line; structural Function identity,
assignability and introspection remain feature-branch work in both repositories.
This corrects the preceding branch-isolation note. No structural runtime code is
needed by Self integration.

Validation of the gate: 40 focused Self, target configuration, preset, delegate
transport and option-copy tests pass on the .NET 11 host. The Self tests use an
isolated synthetic CLI core; external runtime acceptance is recorded in neoCLR.

Projects can disable a preset typeof mapping by explicitly setting all three
`RavenTypeOfAssemblyName`, `RavenTypeOfInfoType`, and `RavenTypeOfContextType`
properties to empty values. Omitted properties retain preset defaults; partial
nonempty overrides still inherit the other fields. Runtime declaration builds use
this distinction when they define the contract types themselves.

The final focused gate passes 107 tests, including all 67 project-system cases
(the pre-change project baseline passed 66). The main-based native integration
rebuild exposed and motivated the explicit-empty typeof regression test.

Integration gate: `scripts/test-ci.sh` passes 315 compiler tests (.NET 11), 73
core and 256 language-server tests (.NET 10), with three existing LSP skips.

### Selected CLI runtime contracts (2026-09-30)

Each compilation selects an immutable .NET or neoCLR CLI runtime contract from its
platform option. The .NET implementation preserves ordinary representations and
the legacy probe-core transport triggers, and rejects native Self configuration.
The neoCLR implementation owns its profile check, inhabited delegate results,
tuple family, and Self availability (still requiring an explicit marker mapping).
Compilation's Self query delegates to that selected contract rather than checking
the platform enum itself. Selection does not load references or resolve symbols.

`CliRuntimeContract` shares the current special-type names, typeof handle protocol,
and CLI core/unit/marker validation. It is deliberately a transport implementation,
not the abstract contract for a future native loader/backend. Both concrete
contracts still use the same .NET metadata loader and emitter. The selection does
not introduce independent backend choices, new public options, or a capability
registry. No syntax, bridge encoding, configuration diagnostic or emission ABI
changes are intended. Native Self is not implicitly enabled by the neoCLR preset.

### Contract validation before backend dispatch (2026-09-30)

Resolved contract validity belongs to the shared emission pipeline; each backend
owns its artifact-specific option checks. Supplying cached semantic diagnostics
cannot establish or bypass the resolved runtime contract. Missing typeof providers
and invalid unit shapes reject before either caller-owned stream changes, retaining
supplied warnings and stream positions. Existing emission-option conflicts remain
backend errors. These internal ownership changes preserve public options, error
precedence and output ABI for .NET and the neoCLR CLI bridge. The guarantee covers
validation failures, not rollback after arbitrary I/O or code-generation failures.

### Provider-owned namespace-member discovery (2026-09-30)

Shared namespace-member lookup uses the internal `INamespaceMemberContainer`
capability instead of recognizing `PENamedTypeSymbol`. It identifies candidate
containers; the compiler still controls static-member promotion, duplicate removal,
merged namespaces, lookup precedence and namespace-member import options.
Providers can report this fact without supplying CLI attributes or binding
`GetAttributes`. No new public symbol API or loader registry is introduced.

The PE implementation preserves the existing exact/suffix name recognition for
`TopLevel` and `TopLevelAttribute`. Raw custom-attribute inspection stays within
that provider. Synthesized Raven namespace containers and source attribute-syntax
recognition keep their existing paths, avoiding recursive source-attribute binding.
An unused semantic attribute classifier was removed during extraction.

This capability does not grant terminal-call semantics. neoCLR Fault recognition
still requires its exact runtime marker, owner, assembly and signature checks in
the CLI compatibility policy. A custom namespace's TopLevel marker can permit
ordinary namespace lookup without making Fault terminate control flow. A future
native provider/backend must represent namespace ownership and terminal behavior
explicitly; the current container-based projection is not a universal native API.

### Provider-owned nested-type discovery (2026-09-30)

Recursive type traversal uses the optional internal `INestedTypeDiscovery`
capability rather than recognizing PE symbol classes. Providers return only nested
type candidates, avoiding ordinary member/signature materialization. Types without
that capability retain the existing `GetMembers` fallback. The PE implementation
keeps its lazy nested-type cache and reflection operations private.

Constructed symbols delegate discovery to the original definition's capability
when available. For PE types this preserves the existing nested declaration
identities; it does not substitute a closed owner's arguments into those discovery
candidates. Without a provider capability, constructed symbols retain their normal
member-substitution fallback. Discovery is not a replacement for semantic member
lookup on a closed generic type, and the public `GetTypeMembers` API is unchanged.

The same traversal now accepts in-memory/non-PE providers. No CLI bridge encoding,
source syntax, target feature rule or emitter behavior changes. Both current
targets continue using the PE implementation; native metadata can later implement
this capability without exposing reflection handles or eagerly loading methods.

### Type-level extension discovery ownership (2026-09-30)

Shared type queries consume the internal `IExtensionTypeInfo` capability for a
provider's receiver type and member-level extension presence. The PE provider
continues interpreting CLI extension attributes and markers; constructed symbols
substitute the receiver and forward member-level presence. Source declarations
retain their compiler-owned receiver facts. A receiver is a discovery hint, not
proof that every member is applicable to that receiver; binding still checks
individual members and generic constraints.

This is a type-level boundary only. Member-level extension decoding still has
PE-specific paths. It neither enables native neoCLR extension metadata nor makes
CLI marker encodings a requirement for future providers. Public semantic APIs,
CLI encodings and target feature availability are unchanged.

### Member extension receiver ownership (2026-09-30)

The core compiler must not depend on the PE symbol model. PE symbols are the
.NET target's implementation, currently reused by neoCLR's temporary CLI bridge.
Shared method/property receiver queries now ask `IExtensionReceiverResolver` for
provider-owned semantic facts. Method lookup finds the resolver on the original
declaration's containing type (or the current containing type) and passes the
actual member, including constructed views. The provider owns any mapping needed
to interpret that context; core lookup does not remap the returned receiver.

PE marker lookup, constructed-owner marker substitution and CLI ordinal-based
receiver parameter remapping live in `PENamedTypeSymbol.ExtensionReceivers`.
The general type-substitution algorithm remains shared. Explicit receiver
parameters, operator receivers, source extension rules and property accessor
precedence remain compiler-owned. This removes PE dependencies from these receiver
queries, not from all shared symbol queries; identity and fast signature lookup
still require further boundary work. No public API or extension encoding changes.

### Shallow method lookup identity ownership (2026-09-30)

`IMethodLookupIdentity` lets a symbol provider supply an opaque, provider-qualified
method declaration key without resolving parameter types. Shared lookup unwraps
declarations and adds method arity/type arguments; it does not know CLI module
version IDs, tokens or reflection's parameter-count fallback. The PE implementation
owns those details. Symbols without the capability retain signature-based lookup.

These internal keys serve shallow candidate deduplication, not symbol equality,
persistent metadata identity or a public cache API. Their string format is not a
contract. The PE fallback still uses containing type, name and parameter count
when reflection cannot supply a token, with the same pre-existing risk of merging
same-count overload candidates in that fallback case. This slice preserves that
behavior rather than imposing it on future providers. Fast signature queries and
other PE-dependent identity consumers remain separate work.

### Lazy parameter fact ownership (2026-09-30)

`IMethodParameterInfo` supplies parameter count, individual semantic parameter
types and optional/variadic usage facts. `MethodParameterQueries` uses this
internal capability for semantic-model count, required-count and type queries,
with the existing full-symbol path for symbols without the capability. A failed
provider query remains unavailable; it does not trigger full `Parameters` access.
Instance extension applicability queries parameter zero through this contract
for both methods and property accessors. For symbols without the capability,
a default parameter array means the signature is unavailable. An initialized
empty array represents a known zero-parameter signature. Required-count queries
read the signature once and skip default-value lookup for variadic parameters.
Source and constructed symbols retain their existing signature/substitution path.

The PE adapter retains reflection-backed lazy loading, by-reference element-type
normalization and optional/default/ParamArray decoding. It also preserves the
existing unreadable-count fallback; the interface itself allows providers to
report count failure. These details are not requirements on native metadata.
PE-specific fast conversion scoring remains in the semantic model for a later
slice; this is a parameter-fact boundary, not complete signature independence.
No public cache API, syntax or emitted metadata changes.

### Available-state conversion shortcut ownership (2026-09-30)

`IParameterConversionClassifier` separates encoded-parameter conversion shortcuts
from shared candidate ranking. A provider returns a conversion category or
reports the shortcut unavailable. Shared `ParameterConversionQueries` retains
identity/numeric/object ranking and distinguishes a classified rejection from an
unavailable answer, which permits normal symbol-based conversion fallback.
`Compilation.ClassifyConversion` remains the general conversion authority.

PE owns the existing CLI special-type-name mapping, rank-one array name matching
and implicit numeric shortcut table. Semantic-model invocation scoring now uses
`IMethodParameterInfo` for lazy providers and the classifier when available;
extension receiver scoring uses the same classifier. It no longer selects these
paths by testing for `PEMethodSymbol`. Source/full-signature behavior and scoring
weights are unchanged. This is an internal available-state optimization contract,
not a new language conversion rule or a requirement that native providers use
CLI names. Other runtime-specific semantic paths remain future work.

### Provider overload-priority fallback (2026-09-30)

`IMethodOverloadPriority` supplies optional priority facts when ordinary semantic
attributes do not provide them. Shared overload resolution retains source syntax
handling, semantic attribute precedence, declaring-type/extension grouping and
priority comparison. It asks the method or its original definition for the
fallback without depending on PE symbols or reflection.

PE owns raw OverloadResolutionPriorityAttribute decoding and GetBaseDefinition
lookup, preserving existing precedence. Native providers can
supply their own priority facts without synthesizing a CLI attribute. This slice
does not redesign attribute-based priority policy or change override semantics;
other target-specific policies remain future boundary work.

The extraction exposed a metadata-only reflection bug: GetBaseDefinition was
called even for nonvirtual methods, so MetadataLoadContext threw before attribute
reading. PE now reads nonvirtual/new-slot declarations directly. Slot-reusing
overrides still report no fallback fact if base-definition reflection is
unsupported; determining that inherited fact needs a metadata-aware override
relationship and is not guessed here.

### Parameter default-kind ownership (2026-09-30)

`IParameterDefaultValueInfo` distinguishes a provider-synthesized type default
from an ordinary constant. Optional-argument binding and parameter display consume
the fact without inspecting PE symbols. `HasExplicitDefaultValue` still controls
whether the parameter has a default; the capability cannot make a required
parameter optional. Source default syntax and Optional.None behavior are unchanged.

When a metadata provider supplies a boxed .NET enum as an optional
argument default, the binder extracts its exact underlying integral value.
The bound literal keeps the declared enum type. In particular, unsigned
64-bit values retain the high bit, and byte values keep byte storage.
Providers that already supply an integral constant use it directly.
This rule concerns the compiler host's representation of a default and
does not require another target to store a boxed .NET enum.

PE retains CLI optional/default attribute decoding and lazy default-value
construction. The capability does not prescribe CLI attributes or boxed default
representations for native providers. Existing constructed-parameter behavior is
unchanged; forwarding all provider facts through symbol wrappers is separate
work. No public symbol API or emitted encoding changes.

### Array semantic shape ownership (2026-09-30)

Shared `ArrayTypeSymbol` derives from `Symbol`, not `PESymbol`. Its base type can
provide `IArrayTypeProvider` to supply additional interfaces and member lookup for
the actual array rank/element type. Shared code retains interface deduplication,
inherited-interface closure and array-specific interface caching. Members retain
their provider-declared owners for dispatch. Assembly/module ownership remains
namespace-based; array documentation remains absent as before.

The public `ArrayTypeSymbol.IsSZArray` property identifies a zero-based,
one-dimensional vector. It defaults to true for rank one so existing symbol
providers retain their behavior. The .NET reflection loader and PE symbols
use the runtime shape. `Compilation.CreateArrayTypeSymbol(element, 1)` still
creates a vector. Imported non-vector rank-one arrays display as `T[*]`.
This is metadata display syntax and does not add a Raven source form.

Vector status participates in equality, hashing, metadata identity and
array conversions. Only vectors carry a fixed length or receive vector
collection interfaces. Binding and portable lowering use `IsSZArray` for
index and range shortcuts, span conversions, parameter arrays and collection
literal targets. An invalid index produces RAV0021. Conversion checks skip
bound errors so the receiver type does not cause a second diagnostic.
Element substitution, including nullable element
projection, preserves the original array shape. Native neoCLR vector metadata
continues to describe vectors.

On .NET 11, `PersistedAssemblyBuilder` can encode a rank-one non-vector
as a vector. When loading an imported `T[*]` field on a closed owner, the CLI
emitter uses a temporary field reference and restores the imported signature
during PE normalization. Ordinary indexing uses the array runtime methods
`Get`, `Set` and `Address`. Only outputs containing rank-one non-vector
accessors require the additional pass to restore their declaring array type.
The execution test uses a lower bound of 5. This covers direct field access,
leaving inferred local signatures and arbitrary imported method signatures
for separate validation.

PE owns CLI vector collection interfaces and RuntimeIterationContract iterable/
array-shape projection, including validation and rejection of invalid explicit
shapes without host-interface fallback. Ordinary CLI array member lookup still
avoids loading vector interfaces unnecessarily. A base without the capability
provides only its declared members/interfaces; shared code no longer synthesizes
.NET collection interfaces merely because an assembly can resolve their names.
Native targets can define different rank-dependent shapes through the capability.
This does not provide native storage or emission support.

### Constructed parameter default-kind forwarding (2026-09-30)

Constructed method parameters and substituted containing-type parameters now
forward `IParameterDefaultValueInfo` from their underlying parameter, including
through nested wrappers. They continue substituting the parameter type normally;
the provider's default-kind fact is preserved rather than re-decoded or inferred
from the boxed value. Wrapping an ordinary literal default does not turn it into
a type default, and providers without the capability retain the previous behavior.

Previously, these wrappers copied HasExplicitDefaultValue/ExplicitDefaultValue
but dropped the type-default distinction. Binding a wrapped nonliteral struct
default could therefore report an invalid optional literal, and display could
lose `default`. The correction is shared across providers and does not change CLI
encoding or native target availability. Other provider capabilities and synthesized
parameter adapters require their own forwarding audit.

### Public operation facts for alternate emitters (2026-09-30)

Binary operations now publish resolved operator kind, lifting, checked semantics and
operator method; invocation Instance now publishes the bound receiver, with null for
static calls. These are shared compiler facts, with no new Runtime Contract option or
neoCLR-only semantic policy. Existing .NET and CLI-bridge emission remain unchanged.
Alternate emitters must reject unsupported flags/operators rather than infer behavior
from syntax. The independent neoCLR metadata library remains outside compiler symbols
and bound nodes; a consumer adapter owns the conversion into its builder objects.

### Independent metadata consumer probe (2026-09-30)

`tools/NeoClrMetadataProbe` is an explicit development executable referencing the
independent neoCLR metadata project. The frontend currently uses the normal .NET
runtime contract and existing .NET loader to bind an API-produced PE dependency. A
bounded operation adapter emits the application directly into native format 5 through
the metadata library, and the native runtime executes it. This is bootstrap evidence
for Int32 functions/calls; it is not a new TargetPlatform value or installed backend.

The supported source, command, diagnostics and exclusions are documented in the
[probe](../../../tools/NeoClrMetadataProbe/README.md). This staged integration keeps
compiler projections and lowering in Raven, format/model code in the library, and
modern .NET as the default. A native semantic loader and target composition remain next.

### Metadata probe reference imports (2026-09-30)

The opt-in `NeoClrMetadataProbe` imports read-only callable definitions through the
separate library's `ImportReference(definition, dependencyCoreLibrary)`. Its explicit
core assertion is the fixture's .NET core identity, not inferred native platform
compatibility. The emitter no longer receives the producer graph. Static Int32 calls
retain native format-5 identity/naming; ordinary .NET binding/emission is unchanged.
No native Runtime Contract/provider is registered. See the probe README and validation
report for result 42 and rejection checks; generic/structural imports remain excluded.

### Compiler-owned native adapter checkpoint — 2026-09-30

The working operations consumer is now the optional `Raven.CodeAnalysis.NeoClr`
project, with `NeoClrCompilationEmitter.Emit`, immutable output/core/dependency options
and a success/diagnostic result. The probe is a C# caller of this reusable adapter.
The metadata API remains a separate project with no Raven dependency. The new project
is opt-in through NeoClrMetadataProject; ordinary .NET behavior/default builds and
`Compilation.Emit` composition are unchanged.

Calls use explicit compiler-reference-to-snapshot bindings and resolved assembly-symbol
identity instead of a simple-name selection. Host snapshot consistency and the primitive
core assertion remain explicit responsibilities until a native provider owns them.
NEOMETA001 carries source locations; NEOMETA002 rejects incompatible configuration;
NEOMETA003 reports writer limits/invalid graphs. Original binding diagnostics survive.
All validation precedes output writes; host I/O failures propagate and can partially
write. Supported source/format-5 encoding remains the existing static Int32 subset.

C# consumer checks cover expression spans, unchanged rejected output, original error
identities, invalid/duplicate/unregistered/core bindings, writer limits, multi-tree
rejection, repeated output and stream ownership/failure. The emitted application still
verifies/runs in neoCLR with result 42. Hash evidence includes the new adapter binary.
Native symbol loading and production target registration remain pending. Structural
support remains later; this does not change the runtime bridge's platform capabilities.

### Multi-file native adapter checkpoint — 2026-09-30

The optional compiler-owned emitter now accepts multiple source trees. It collects
all supported top-level declarations before emitting bodies and retains each body's
own semantic model. Like the ordinary .NET compiler, valid cross-file calls bind
independently of file order; native metadata token/declaration order still follows
input order. No shared binding or .NET emitter change was required. Macro trees and
unsupported constructs remain excluded under the existing explicit bootstrap contract.

The new two-file regression first failed with the adapter's NEOMETA002 single-tree
restriction. After the refactor, Helper.rvn/Main.rvn and the reversed input order
both verify/run to 42 in neoCLR. A division expression in the later helper file
produces NEOMETA001 with that file's source location and leaves output unchanged.
The original one-file and adapter contract checks still pass. Validation evidence
includes hashes for all three applications. Native symbol loading and production
registration remain separate next steps; the metadata library stays independent.

### Native dependency input through a reference projection — 2026-09-30

The independent metadata project now reads its bounded native format-5 declaration
contract with `NativeAssemblyDefinition.ReadAssembly`. It checks manifest/name/origin
consistency, duplicate and unsupported declaration fields, owner/signature contracts
and resource bounds. Bodies remain opaque: successful metadata reading does not imply
successful native verification or execution. General native schemas, arbitrary types,
structural metadata and executable rewriting remain unsupported.

The snapshot can create a reference-only PE using an explicit core identity. The
projection preserves supported callable/type declarations and marks the assembly with
ReferenceAssemblyAttribute; placeholder bodies throw. It omits the native entry point
and implementation dependency references. These signatures need only primitive types.
This is the temporary native-input bridge, following the .NET separation of compilation
contracts and executable implementations, not a new executable CLI representation of
native code. The cost is an extra PE and the existing .NET symbol provider. Native
ISemanticDataLoader/symbol construction should ultimately consume native declarations
directly; the projection must then be retired, not made a permanent platform rule.
Primary comparison: [Microsoft reference assemblies](https://learn.microsoft.com/en-us/dotnet/standard/assembly/reference-assemblies).

The Raven probe now emits only the original native dependency from its producer,
reads that native artifact, and creates MetadataProbeLibrary.reference.dll from the
reader. It binds that reference with the existing .NET primitive Runtime Contract,
imports the read-only callable contract, and emits native applications. The original
native dependency (never the reference PE) is supplied to neoCLR. The one-file and
both two-file orders verify/run to 42; diagnostic/stream checks still pass. The report
records the reference projection hash alongside the native dependency/application hashes.

Ownership: the metadata project owns reading/projection; Raven owns compiler binding
and emission; the host supplies matching explicit core identities and native runtime
dependencies. Ordinary .NET defaults and existing CLI targets are unchanged. The
metadata project stays separate, and all work remains on the existing feature branches.
C# contracts pass (23 groups), including malformed inputs, projection ownership,
reference marking and rejection of execution loading by .NET. No production native
semantic loader or target registration is claimed.

### Raven library-to-application native case — 2026-09-30

Both sides of the integration case now originate in Raven source. The optional adapter
accepts library output without an entry point and public nongeneric static classes in
the global namespace containing public static Int32 methods. Ordinary Raven default
public method accessibility is accepted. Nonpublic members/types/library globals and
additional type contracts are rejected; the public-only metadata writer must not
silently widen a library's visibility. Console top-level functions remain native
functions outside types. Broader visibility/namespace/type support is still pending.

The producer declares MathLibrary.Twice overloads and a Multiply helper. Raven emits
the library as native format 5; the independent metadata API reads it and projects
reference-only declarations. A separate Raven application binds the one-argument
overload, emits a native external call, and neoCLR executes the original library's
local helper call. The one-file and both multi-file input orders return 42. No producer
builder graph or hand-authored native dependency body is used in the case.

The new case first failed with NEOMETA002 because the adapter accepted only console
output. Focused C# checks now confirm entry-less library output, overload/local-call
execution, source-located visibility/type rejection with unchanged output, and native
missing-dependency/wrong-revision errors. Existing diagnostic/stream and multi-file
checks pass. The .NET primitive Runtime Contract and reference-only input bridge remain
explicit; no default .NET behavior, general binder, metadata library API or runtime
format change was needed. The next replacement remains a native semantic provider and
production target composition, with further supported constructs driven by real cases.

### Transitive native runtime acceptance — 2026-09-30

The end-to-end chain now consists entirely of Raven-compiled native assemblies:
application -> MetadataProbeLibrary -> ArithmeticDependency. The outer library imports
the inner library's native declarations through the temporary reference projection.
The application references only the outer projection; Arithmetic is absent from its
symbol lookup and the outer reference PE's AssemblyRef rows, since all public
signatures use primitives. Like .NET reference assemblies, implementation dependencies
remain outside that compile-time signature surface. They are still required at runtime.

`NativeAssemblyDefinition.References` now exposes the exact direct native identities
in manifest order as an owned read-only list. It does not resolve dependencies or build
a transitive closure. The host explicitly supplies both native dependencies to neoCLR.
The existing runtime reference validator (`src/references.rs` in neoCLR), loader,
verifier and VM accept the emitted chain: all three application variants return 42,
and reversed runtime module order also returns 42. Missing direct/transitive modules
and wrong direct/transitive revisions fail verification with the expected diagnostics.
No runtime implementation change was necessary for this supported format-5 graph.

This is actual loading and execution of the emitted native format, not a claim based
on PE readability or reader roundtrips. Reference-only PEs are compiler input only.
The author reiterated runtime loading as a required acceptance gate. Direct PE/#Neo
loading and structural NEOX semantics are still unimplemented, and the .NET primitive
binding bootstrap remains temporary. Neither limitation is hidden by this test.

Validation: 24 C# metadata contract groups pass, including direct identity/list
ownership and rejection checks; Raven adapter/library/multi-file contracts pass; the
runtime checks above pass. Reports include both native dependencies and both reference
projection hashes. Compiler integration remains on codex/metadata-consumer and the
independent metadata/runtime checkout on codex/extended-cli-metadata.

## Initial direct runtime container — 2026-09-30

The optional `NeoClrCompilationEmitter.EmitMetadataAssembly` now uses the independent
metadata API to produce PE/#Neo files. The existing .NET primitive Runtime Contract
and semantic provider remain the bootstrap: bind against reference-only CLI declarations
in those files and pair them with `RuntimeAssemblyContainer.ReadCliProjection` snapshots.
The metadata project owns encoding/projection; Raven owns semantic mapping and backend
diagnostics; neoCLR owns native admission, dependency linking, verification and execution.
Default .NET and existing production target composition are unchanged.

The same PE library files are now runtime inputs. Required section 256/schema 1 carries
authoritative native format-5 metadata and bodies; CLI stubs do not execute. This
supersedes the earlier JSON-only runtime checkpoint above. Native bodies and dependency
identities retain their semantics, including top-level functions and transitive references.
The report records application/library/runtime/API hashes; single/multi-file cases
and reversed module order execute to 42 and dependency rejection checks pass. C#
adapter checks cover equivalent native payloads and unchanged failed output.

This bridge still stores JSON inside the PE and makes no performance improvement claim.
The author highlighted parsing cost; binary native encoding and separate loading, linking,
verification and execution measurements are the next evaluation. Required structural
schemas, native compiler symbol loading and production emitter registration remain
pending. There is no guest Introspection assembly loader API yet. Work stays on
`codex/metadata-consumer` with neoCLR's `codex/extended-cli-metadata`; ordinary .NET
behavior and shared main are unaffected. See the [adapter API](api/neoclr-emission.md#peneo-output)
and the probe's tracked validation report for the tested artifacts.

### Hello World acceptance — 2026-09-30

The author selects Hello World, then an entry-point call to another function, as
the first acceptance targets. Both now pass through PE/#Neo runtime loading: the
first prints in Main, the second calls Greet; both print exactly one line and exit 0.
The host explicitly supplies `NeoClrEmitOptions.ConsoleReference`, an exact registered
reference authorizing only System.Console.WriteLine with a non-null string literal.
This adds no global Runtime Contract/default .NET mapping. The metadata API emits
native ldstr/call/pop; pop discards the bundled System library's current Void value.
Native string signatures, arbitrary Console overloads and no-result source entry
points remain outside this slice. The production replacement belongs in the native
platform-call/type contracts; Raven owns semantic matching, the independent API owns
encoding, and neoCLR owns System output. C# checks reject missing/wrong/unregistered
bindings and unsupported overloads without touching output.

### Binary payload boundary — 2026-09-30

The opt-in PE emitter now uses the independent `RuntimeAssemblyContainer.WriteBinary`
API. Required section 256/schema 2 carries bounded CBOR of the same native format-5
model. neoCLR's CLI/module path preserves binary input and deserializes directly into
runtime metadata, without JSON text conversion. The compiler-host intermediate and
reference-only CLI projection remain unchanged. Explicit core/Console bindings and
ordinary .NET target defaults are unchanged. Schema-1 containers remain readable;
schema-1-only runtimes reject new output. Match the experimental runtime branch.

Hello World, entry-point function calls, both source-file orders and the transitive
library case pass with binary containers. Required schema/bounds/UTF-8/duplicate-key
rejections are covered by the metadata/runtime tests. Native symbol-provider work,
indexed tables, wider signatures and production registration remain open. The runtime
repository records load/link/verify/execute timings separately; no execution-speed
claim follows from avoiding JSON parsing.

### Class-library bootstrap direction

The author identifies compiling neoCLR's runtime class library and loading its symbols
into Raven as the next important consumer. Existing JSON may first be translated into
neoCLR assemblies, preserving native metadata and bodies, before direct emission
covers the complete library. The current bounded writer/reader is not yet a general
class-library translator. A real library slice should drive missing signature/member
coverage, with unsupported information rejected rather than omitted.

The existing .NET semantic provider can initially consume an explicit CLI reference
projection because the declaration models are still similar. Native metadata remains
authoritative as semantics diverge; keep projection mappings behind the compiler's
loader contract so a native ISemanticDataLoader can replace them. The independent
metadata project stays separate from Raven. This is a bootstrap plan, not a claim
that System.Runtime already compiles through this experimental emitter.

### Artifact backend selection

`EmitOptions.WithBackend(ICompilationEmissionBackend?)` selects an artifact producer
for `Compilation.Emit`. It does not change `CompilationOptions.TargetPlatform`, the
metadata importer, core identity or Runtime Contracts. The compiler validates these
contracts before calling the backend, including when semantic diagnostics were supplied
internally. `WithTargetCoreLibraryIdentity` preserves the backend; `WithBackend(null)`
restores ordinary target emission. The backend receives prepared source and returns
`EmitResult` with backend diagnostics only. Its public constructor normalizes a default
diagnostic array to empty. Implementations own capability checks and per-call builder
state, must leave caller streams open and must not recursively invoke Compilation.Emit.

The optional native implementation and its restrictions are documented in the
[neoCLR bridge](neoclr-cli-bridge.md#shared-emission-pipeline--2026-09-30).

### Shared method bodies

The internal linear-body model now serves eligible release .NET static Int32 methods
and the native adapter. Backend selection and Runtime Contracts remain distinct.
Backend adapters own method-handle and Console mapping; unsupported .NET bodies retain
the existing general generator, while unsupported native source produces diagnostics.
Debug/PDB emission stays on the established .NET path. See the
[scope and validation](neoclr-cli-bridge.md#shared-linear-body-lowering-and-backend-method-builders--2026-09-30).

The native codegen migration now shares compiler-lowered linear bodies rather than
source-operation rewriting. Runtime Contract and binding selection are unchanged;
see [the staged migration](architecture/native-target-codegen-migration.md).

The bounded callable reference table is scoped to one emission and delegates .NET
resolution to the existing target-aware resolver. It changes neither Runtime Contract
selection nor semantic reference binding; native imports retain explicit dependencies.

Shared source callable plans distinguish logical assembly ownership from CLI carrier
ownership. The existing .NET builder still chooses emitted names, attributes and core
types; native capability policy remains in its adapter. Target selection is unchanged.

Shared static type plans retain symbol ownership and metadata naming. .NET construction
still receives the existing flags and target-aware base resolution; native capability
validation remains adapter-owned. No Runtime Contract or semantic import change is implied.

Shared Int32 locals use MethodGenerator's target-aware type resolution on .NET; native
slots use the metadata writer's Int32 representation. Existing Runtime Contract and
loader selection are unchanged. General locals and address-taking remain outside the
bounded native backend.

Shared control-flow planning uses compiler label identities and backend label handles.
Native Boolean comparison results map to CLR stack conditions in the .NET adapter;
this adds no Boolean method signature or runtime-helper mapping. Debug/PDB fallback
and semantic Runtime Contract selection remain unchanged.


## Primitive callable signatures — 2026-10-01

The shared callable contract now carries ordered Int32/Boolean parameter types and
Int32/Boolean/no-result return types. .NET resolves each through its selected core;
neoCLR maps them to the independent metadata API's immutable primitive signatures.
Overload resolution/import matching uses parameter types, not just parameter count.
Runtime Contract selection and ordinary .NET defaults are unchanged.

Compared with CLR Boolean signatures, native metadata preserves the same source type
identity while validating Boolean evaluation-stack values distinctly from Int32.
No implicit Boolean/integer conversion is introduced. Native entrypoints remain
parameterless Int32/Unit. Locals and selected System inventory imports remain Int32-only.
The CLI declaration projection remains a temporary semantic-loader bridge: it carries
primitive declarations but no executable native body. Native semantic import, broader
types/conversions, fields/instances and complete target composition remain pending.

Validation: 31 focused C# compiler tests, 35 independent C# metadata contract groups,
and the native probe cover same-source execution on both runtimes plus separately
compiled Boolean library imports and same-name/same-arity Boolean/Int32 overloads.
The binary assemblies are verified and run by neoCLR. General changes remain shared-line
candidates on the consumer branch until independently integrated.


## Typed primitive locals — 2026-10-01

The shared lowered-body plan now carries each local's primitive type. .NET resolves
its selected core Int32/Boolean type; neoCLR declares the matching typed metadata
slot. Boolean predicate results can be stored, reassigned, loaded and compared for
equality/inequality. Both backends share source lowering and instruction planning.

The existing Runtime Contract and CLI symbol projection remain unchanged. Compared
with CLI's integer evaluation-stack representation, the native writer enforces a
separate Boolean stack type; stores must match their declared local type. The cost is
explicit type validation. No implicit conversion, uninitialized local, disposal,
nonprimitive local or new System inventory contract is introduced. The .NET general
fallback remains in place. Native metadata/backend replacement of the temporary
symbol projection is still pending.

Validation adds a predicate-local program on both runtimes, C# Release/Debug coverage,
and metadata contracts for reflected CLI local types, native projection and invalid
cross-type stores. All 35 metadata groups and 33 focused compiler tests pass.


## Short-circuit Boolean expressions — 2026-10-01

The shared body planner emits built-in Boolean &&/|| with symbolic branches and a
Boolean stack value at the join. Operands are evaluated left to right; the right side
is skipped when the left determines the result. Nested expressions, local assignment
and value returns reuse this plan on both backends. Overloaded operators, nullable
logic and general conversions remain outside this subset.

Runtime Contract configuration and primitive CLI projection are unchanged. This
matches ordinary CLR Boolean short-circuit behavior; neoCLR uses its existing branch
instructions and distinct Boolean stack type. No native schema or runtime change is
required. The temporary projection is still owned by the metadata library and used
by the compiler's .NET semantic provider; native semantic import remains deferred.

Validation: 35 focused compiler tests, including Release/Debug skipped-operand cases,
and the dual-runtime native probe. Console side effects prove that precisely two of
five possible helper calls execute, while the program returns 42. Existing 35 metadata
contract groups cover the unchanged branch/Boolean encoding and validation.


## Statement-call result handling — 2026-10-01

The shared body planner now permits Int32/Boolean-returning calls in statement
position. It emits the call followed by a stack discard, preserving argument/call
side effects. No-result Unit calls emit no discard. The .NET adapter still handles
an imported inhabited Unit representation according to the actual CLI signature;
the native Console literal mapping retains its existing explicit Void-value discard.

Compared with CLR pop, the native metadata API's Pop has the same stack effect but
participates in native typed-flow validation. Empty-stack discards reject before
writing. The compiler shares result-use planning; each backend owns instruction
encoding. No native schema, runtime implementation, Runtime Contract configuration
or temporary reference-projection change is required. This removes a bounded emitter
restriction, not a language rule. Nonprimitive results remain outside the shared
subset; native semantic import and broader target composition remain pending.

Validation: 37 focused compiler tests, 35 C# metadata contract groups, and the binary
native probe cover local Int32/Boolean statement calls, no-result calls, imported
Int32 calls, preserved side-effect order and rejected pop underflow. Both .NET and
neoCLR execute the same source and return 42.


## Int64 primitives and signed conversions — 2026-10-01

The shared signature/body contract now includes Int64 parameters, results, constants
and locals. Int32→Int64 widening sign-extends; Int64→Int32 narrowing retains the low
32 bits. Existing compiler-bound numeric conversions select these operations; unsigned,
floating-point, checked and user-defined conversion support is not implied. Matching
Int64 arithmetic/comparisons reuse the shared operators. Mixed source arithmetic relies
on the binder's explicit operand conversions, not native stack reinterpretation.

.NET uses its selected core types and ordinary CLI integer opcodes. neoCLR uses the
independent metadata library's typed signatures, locals and existing native integer
operations. The metadata validator now tracks explicit primitive stack types rather
than Boolean tags; this costs a wider internal tag but preserves width at calls, local
stores and control-flow joins. No runtime or native schema change was required.

Runtime Contract configuration and the temporary CLI declaration projection are
unchanged. The metadata API owns the projection and preserves Int64 declarations;
Raven still binds them through the .NET semantic provider. Native semantic import is
pending. Entrypoints remain Int32/Unit and the selected System inventory stays Int32-only.
Older experimental host readers may reject Int64 declarations.

Validation: 41 focused C# compiler tests including integral-cast regressions, 36 C#
metadata contract groups, and the dual-runtime probe. Cases cover signed widening,
low-bit narrowing, long locals/arithmetic, extrema, an imported Int64 helper from a
separately compiled native library, and rejection of Boolean conversions/mixed widths.


## Signed unary integer operations — 2026-10-01

The shared body planner now handles built-in unary +, - and ~ for Int32/Int64.
Unary + evaluates its operand unchanged; negation and bitwise complement preserve
width. Logical Boolean ! remains separate. .NET uses its existing neg/not semantics;
neoCLR emits the corresponding native operations through the independent metadata API.
Negating the minimum signed value wraps to itself on both targets, matching the
existing general .NET emitter and native numeric implementation.

This slice changes no Runtime Contract configuration, symbol projection or metadata
schema. The writer checks integer operand type/stack presence before encoding. Checked,
unsigned and floating-point unary support is not implied. Native semantic metadata
import, broader types and full target composition remain pending. The CLI reference
projection stays temporary and metadata-library-owned.

Validation: 43 focused C# compiler tests and 37 independent metadata contract groups,
plus the native binary-assembly probe. Release/Debug cases cover both widths, extrema,
identity and complement. The same source executes on .NET and neoCLR, checks wrapping
at both signed minima and returns 42. Writer tests reject Boolean operands and underflow.


## Shared primitive type contract — 2026-10-01

Callable signatures and local declarations now carry EmissionPrimitiveType rather
than passing semantic SpecialType values to backend builders. Shared classification
admits Int32, Int64 and Boolean values and explicitly distinguishes NoResult. Unit/void
are normalized only in return position; Unit parameters/locals, nullable and other
unsupported types are not silently converted into no-result or primitive values.

Both declaration and body builders use IEmissionTypeMapper<TType>. The .NET mapper
resolves every type through the caller's selected-core resolver; it never substitutes
host typeof handles. The native mapper lives independently of the callable builder
and maps to the separate metadata library's PrimitiveType contract. Native local
emission no longer depends on the callable declaration builder for type mapping.

This is a bounded type boundary, not general nominal/array/generic type support.
Compared with passing SpecialType through each builder, the benefit is one shared
value/no-result admission rule and explicit target-owned representation mapping. The
cost is a small internal type vocabulary and mapper implementation per backend. CLR
Reflection.Emit handles remain in its adapters; native metadata handles remain in
its adapters. Ordinary .NET behavior and Runtime Contract configuration are unchanged.
The temporary CLI declaration projection and deferred semantic import are unchanged.

Validation: 44 focused C# compiler tests include rejection of unsupported signature
shapes and selected-core inspection of Int32/Int64/Boolean locals and callable
signatures. The existing native probe exercises both mappers by executing all supported
primitive cases on .NET and binary assemblies loaded by neoCLR. The metadata format
and API did not change; the prior 37 metadata contract groups remain applicable.

## Partial static declarations — 2026-10-01

The experimental native backend accepts public nongeneric partial static classes.
Raven's existing binder supplies one type symbol; native declaration collection now
coalesces that identity before creating a metadata type and collects methods from
every part. Empty parts do not add definitions. All parts retain capability checks;
an unsupported property/field/member rejects emission at its source location before
writing output. Partial methods and general instance/generic types remain unsupported.

No Runtime Contract configuration or semantic binding changes: ordinary .NET emission
remains the default, while native emission uses the explicit backend override/rvnc
neoclr command and the existing primitive bootstrap. Both targets erase source-only
partial boundaries into one type. Native format 5 and its temporary CLI reference
projection need no new encoding; native symbol-provider replacement remains deferred.
The independent metadata library and runtime loader are unchanged.

C# PartialTypeChecks exercises cross-part overload calls, an empty part, both file
orders, one projected type with three methods, and rejection in either file order.
The same source compilation executes to 42 on .NET and from binary PE/#Neo in neoCLR.

## String values and computed console output — 2026-10-01

The bounded shared emitter now carries String literals, parameters/results, initialized
locals, assignments, calls, discarded results and control-flow joins. It preserves
binder/lowerer ownership of language semantics. Both backend type mappers recognize
String; .NET resolves the configured core type instead of substituting host typeof.
Native metadata uses String signatures and existing ldstr instructions. Separately
compiled native libraries project those signatures for Raven's existing importer.

Console policy remains explicit: the registered Console reference's one-string
WriteLine overload can consume a supported expression, rather than only a literal.
The shared plan emits the argument first; .NET calls its resolved method, while the
native adapter uses the metadata API's stack-consuming WriteConsoleLine and discards
bundled System's inhabited Void result. Other overloads are not implicitly mapped.

Runtime Contract configuration is unchanged. Ordinary .NET remains the default;
native output still requires the experimental backend/rvnc neoclr and hosted primitive
binding. The independent metadata library owns encoding and validation, and the
existing runtime loads/executes the binary payload without schema changes. CLI reference
bodies still throw; they are not executable translations of native method bodies.

This is built-in text support, not general reference/nominal type support. Native
null literals/nullable strings, string equality, concatenation and instance members
remain unsupported; ordinary .NET falls back to its established generator. Native
writer literals must be valid Unicode within 64 KiB UTF-8, rejecting unpaired UTF-16
surrogates rather than replacing them. No cross-target interning guarantee is made.

Validation covers C# metadata contracts, Debug/Release .NET text helpers, selected-core
String signatures/locals, Unicode console output and an imported String overload
from a separately compiled binary library. See tools/NeoClrMetadataProbe/validation.json.

### Target-neutral metadata emission direction — 2026-10-01

The compiler-owned abstraction should support both .NET and neoCLR through typed
references/declarations and target adapters, with optional instruction/metadata
capabilities exposed explicitly. Neither Reflection.Emit handles nor native metadata
builders should become the general shared contract. Current native artifact selection
is still a backend override with hosted binding, not completed target composition.
The author's renewed CLI compatibility and later codegen-performance requirements
are recorded in the native-target migration plan; no configuration changes are made.

## Backend capability admission — 2026-10-01

The bounded planner now accepts an immutable, compiler-owned EmissionCapabilities
contract. Backend adapters explicitly list their logical instructions and built-in
types; newly added operations are not automatically enabled. Profiles are copied
once and reused. Signature, call, local and expression types are checked, and a
completed instruction plan is admitted before it is returned to a backend. Standalone
planner tests can omit a profile to inspect target-independent lowering; production
SourceCallablePlan body lowering requires an explicit profile.

Signed Int32/Int64 division is the first asymmetric case: shared lowering models it,
the .NET adapter selects standard div, and the native adapter reports NEOMETA001
with the division expression's source location because its metadata writer does not
yet expose that instruction. This restriction belongs to the current producer, not
neoCLR's language/runtime semantics. General .NET fallback remains available for
operations outside the planner; Debug/PDB keeps the existing generator. Native
emission preflights every body before allocating assembly/type/method builders.
Dependency binding and full writer validation still occur afterward, before output.

This adds no Runtime Contract setting or public target API. Ordinary .NET remains
the default and native emission still uses an explicit backend override with hosted
primitive/projection binding. Source binding and metadata formats are unchanged.
Console reference matching remains separate target-specific policy. General nominal
types, fields, metadata category capabilities and coherent target composition remain
open; this bounded contract is not a complete runtime feature inventory.

The static profiles avoid rebuilding capability collections per method. Preflight
retains all admitted native body plans until emission and adds instruction admission
checks; its memory/time cost is not benchmarked. The recorded phase/allocation
measurement remains necessary before claiming a performance improvement.

Validation: 48 focused C# tests pass, including signed division results/faults,
restricted profiles, selected-core types and ordinary fallback. The binary native
probe and rvnc command pass; native division reports its capability rejection at the
source expression and preserves output. Evidence: tools/NeoClrMetadataProbe/validation.json.

### Declaration-category admission — 2026-10-01

The internal backend profiles now govern logical assembly functions, static methods
and static types before shared builder use. Profiles are reused for body admission;
physical CLI carriers remain .NET policy and native assembly ownership is preserved.
No Runtime Contract option changes. See the matching declaration-category section
in neoclr-cli-bridge.md for implemented scope and remaining categories.


### Internal static helper emission — 2026-10-01

Both backend profiles admit Public/Internal top-level static types through the shared
source type plan. The native adapter maps logical accessibility to the independent
metadata builder's TypeVisibility; ordinary .NET retains its existing TypeDef flags.
No new Runtime Contract setting is required. Native writer output uses the runtime's
existing internal visibility and matching origin flag. The temporary CLI reference
projection preserves NotPublic so external source callers cannot access the helper.
The reference projection still has throwing bodies; native execution uses #Neo.
Public static methods, primitive signatures and existing body limits remain in force;
nonpublic methods, instance types and general metadata loading are subsequent work.
Validation covers internal helper execution on both targets, a separately compiled
native public facade using an internal helper, and rejected external helper access.


### Native signed division — 2026-10-01

The native backend now admits the existing shared Divide operation for matching
Int32/Int64 operands. The independent metadata API validates the typed stack and
writes CLI div or native div. Results truncate toward zero; zero divisors and the
minimum signed value divided by -1 fault during execution. No new Runtime Contract
option, signature encoding or runtime instruction is introduced. This supersedes
prior native-division rejection; restricted-profile tests still prove selective
admission. The adapter rejection probe now uses unsupported shifts. Unsigned and
floating operations remain outside the bounded writer. CLI reference bodies remain
placeholders and native bodies remain in #Neo; metadata importer redesign is deferred.


### Shared signed remainder — 2026-10-01

Int32/Int64 '%' now passes through the shared lowered-body planner, both capability
profiles and both instruction adapters. The independent writer supports Rem and the
Remainder helper using existing CLI/native rem encodings. No Runtime Contract option,
binder rule or metadata category is added. Ordinary results keep the dividend's sign;
zero divisors fault. Native minimum/-1 faults match the tested CLR; that CLR edge is
platform-sensitive and universal host equivalence is not asserted. The .NET Debug
fallback remains tested. Unsigned/floating arithmetic, exceptions and broader metadata
loading remain future work. CLI reference projection/#Neo limitations are unchanged.


### Integer bitwise emission — 2026-10-01

The shared lowered-body planner and both backend profiles now admit matching Int32/
Int64 AND, OR and XOR. Each adapter selects its existing instruction encoding; no
Runtime Contract configuration, binder rule or signature format changes. The separate
metadata library adds And/Or/Xor opcodes and BitwiseAnd/BitwiseOr/BitwiseXor helpers,
with typed stack validation. Negative values retain their fixed-width bit patterns.
At that integer-only checkpoint, Boolean/enum bitwise operations remained outside the producer; .NET's
general path retains its existing support. The CLI projection/#Neo bridge is unchanged.


### Shared signed shifts — 2026-10-01

The bounded planner now handles Int32/Int64 << and signed >> with an Int32 right
operand. Both profiles explicitly admit the logical operations; adapters select
shl/shr. The independent writer validates the distinct value/count types and exposes
Shl/Shr plus ShiftLeft/ShiftRight helpers. No Runtime Contract setting or binder
rule changes. Ordinary .NET retains raw CLI shift behavior, including unspecified
out-of-range counts; neoCLR retains its existing width-masked count rule. This does
not promise a new portable language rule for negative/oversized counts. In-range
counts, discarded bits and sign extension are tested on both targets, including
Release shared emission and Debug fallback. Unsigned right shifts and native-sized
integers remain outside the producer. The reference projection/#Neo bridge remains.
Unsupported floating conversion now supplies adapter/fallback rejection tests because
integer shifts are supported.


### Static method visibility — 2026-10-01

Shared callable plans now carry declared access and require explicit method-visibility
admission from each backend. The native backend supports public/internal/private static
methods, mapping them through the independent metadata API to CLI Public/Assembly/Private
and existing native public/internal/private access. The .NET adapter retains its existing
source and physical carrier attributes; ordinary .NET behavior remains the default.
No Runtime Contract setting is added. Assembly functions retain their existing bridge
policy; protected/native instance methods and a native semantic importer remain deferred.

The temporary CLI reference projection preserves method access so the existing Raven
binder rejects inaccessible dependencies. Native verification independently checks the
actual target definition, including callers constructed directly with the metadata API.
This reuses CLR-style access semantics rather than introducing a new access model; native
ownership and encoding remain backend responsibilities. The shared contract adds no
per-call reference lookup or performance claim. The compiler adapter owns source admission;
the metadata library owns serialization and the runtime owns verification. Native symbol
loading will eventually replace the CLI projection without changing declared access.

Validation: 83 focused compiler tests pass. The complete binary native/rvnc probe
passes with the independent metadata library at `5ccc41e8` on
`codex/extended-cli-metadata`. Paired .NET/native execution returns 42; both source
orders of a separate library preserve private/internal access, with compiler and
runtime rejection of external callers. See
[recorded probe evidence](../../tools/NeoClrMetadataProbe/validation.json).


### Shared expression-bodied callable plans — 2026-10-01

Callable plans now retain either a source block or arrow clause. For arrow clauses,
the bounded body planner uses the same original bound block and compiler Lowerer as
the established .NET generator. Return conversions, Unit expression statements and
source mapping remain binder/lowerer responsibilities, not backend rewrites. Release
.NET emission can use this shared path; Debug and unsupported signatures/bodies retain
the general generator. No Runtime Contract setting, public compiler API, opcode or
metadata format changes. Native source admission follows in a separate slice.

Validation: 48 focused C# declaration/shared-body/expression-body tests pass. New
Release/Debug cases inspect shared planning and execute Int32/Int64/Boolean/String
results, implicit widening and Unit calls; existing expression-body regressions pass.


### Native expression-body emission — 2026-10-01

Native source admission now accepts block or expression bodies for existing top-level
functions and static methods. Both forms use the shared callable plan and existing
compiler lowering. No metadata API/opcode/schema or Runtime Contract configuration
changes are needed. CLI reference projections keep declarations and throwing bodies;
native #Neo bodies retain existing instructions. Native semantic loading remains the
future replacement for the projection. Generic, async, instance and unsupported body
operations remain outside this producer; unsupported arrow expressions retain their
source span and leave output untouched.

Validation: 48 focused compiler tests pass. The complete binary runtime/rvnc probe
passes with metadata `5ccc41e8` on `codex/extended-cli-metadata`, including paired
.NET/native arrow entry/helper calls, primitive results and widening, Unit console
output, separate-library methods in both source orders, and precise unsupported
conversion rejection. [Probe evidence](../../tools/NeoClrMetadataProbe/validation.json).


### Eager Boolean operators — 2026-10-01

The shared planner now admits built-in Boolean &, | and ^ with matching Boolean
operands. Existing backend instruction capabilities and adapters select and/or/xor;
left and right expressions are evaluated in source order. This preserves existing
Raven/.NET eager semantics; && and || retain their separate short-circuit lowering.
No Runtime Contract option, binder change, new instruction or metadata category is
introduced. Enum/nullable Boolean and user-defined operator support remain outside
the bounded producer. The metadata API preserves exact Boolean stack types, and
native verification/runtime require Boolean bit-operation support (`fa25609d` on
`codex/extended-cli-metadata`); older runtimes reject these operands. CLI reference
projection and native importer replacement remain unchanged. There is no performance
claim; no synthetic conversions or branch expansion are required.

Validation: 52 focused C# shared-body/capability/declaration tests and all 45 independent
metadata test groups pass. The full binary runtime/rvnc probe passes against metadata
`83200ad6` and runtime `fa25609d`, including all Boolean truth tables and left/right
console markers for each eager operator. Existing short-circuit cases still pass.
[Recorded probe evidence](../../tools/NeoClrMetadataProbe/validation.json).


### Primitive conditional values — 2026-10-01

Shared body planning now accepts value-producing if/else with Boolean conditions,
matching Int32/Int64/Boolean/String branches and single-expression branch blocks.
It emits existing branch instructions with one value at the join; only the selected
branch executes. The binder owns expression context and type conversions. This is
ordinary conditional control flow on both .NET and neoCLR, with no new Runtime
Contract setting, metadata extension or runtime instruction. Unit/missing-else values,
nonprimitive joins and multi-statement value blocks remain outside this slice; .NET
retains its general fallback. CLI reference projections and the native importer
replacement remain unchanged. No performance improvement is claimed.

Validation: 32 existing shared-body/block-expression tests and both new Release/Debug
conditional tests pass. The complete binary runtime/rvnc probe passes against neoCLR
`83200ad6` (runtime code `fa25609d`), including all primitive joins, nested values and
skipped faulting/side-effecting branches. [Evidence](../../tools/NeoClrMetadataProbe/validation.json).


### Local computation inside value blocks — 2026-10-01

Primitive value blocks now permit initialized locals, local assignments and supported
calls before the final expression. The shared statement path owns those operations,
including discarding call results; each branch keeps distinct symbol-based local slots.
Only the chosen branch executes and writes its outer locals. Disposal and nonlocal
control flow inside value blocks remain explicitly rejected; this is a bounded native
producer limitation, not a Raven language restriction. Existing .NET fallback remains.
No Runtime Contract, metadata API/schema, runtime instruction or semantic importer
change is introduced. Both adapters use existing local/branch stack validation, with
ordinary CLI behavior and native execution payload/reference projection unchanged.

Validation: all 52 focused shared-body/block-expression/capability C# tests pass. The
full binary runtime/rvnc probe passes, including both local-computation branches,
outer assignments, discarded calls and unsupported prefix-loop rejection with no
output writes. [Recorded evidence](../../tools/NeoClrMetadataProbe/validation.json).


### Internal control flow in value blocks — 2026-10-01

Value-block prefixes now reuse shared statement emission for lowered if/else and
loops, including breaks/continues targeting labels inside the block. A preflight
walk checks statement blocks and discarded block expressions before emission: returns
and jumps outside the value block are rejected. This prevents an exit from bypassing
completion of an enclosing expression with operands already on the stack. Pure Unit
expression statements are no-ops. Disposal remains unsupported. General .NET fallback
is unchanged; source semantics and loop lowering remain compiler-owned.

The ordinary CLI and native adapters use existing local/branch instructions and
stack joins. No Runtime Contract setting, native metadata API/schema or runtime change
is needed. The temporary CLI reference projection/native importer boundary remains.
The control-flow scan adds planning work; no throughput or allocation improvement is
claimed. Extending exits requires an explicit enclosing-expression stack contract.

Validation: 55 focused C# shared-body/block-expression/capability tests and the full
binary runtime/rvnc probe pass. The new case retains an earlier operand through
loops, internal break/continue and conditional assignments. A conditional return
inside a value block rejects the shared plan and leaves native output untouched.
[Recorded evidence](../../tools/NeoClrMetadataProbe/validation.json).


### Assembly-function access — 2026-10-01

Shared capabilities now admit function visibility independently from type/method access.
Native declaration emission preserves public/internal source access through the separate
metadata API; default internal functions are no longer widened to public. Explicit
public/internal modifiers are accepted, including library helpers. Private ownerless
functions remain unsupported because native private access requires a declaring type.
Ordinary .NET retains its established carrier/visibility policy. No Runtime Contract
setting or binder rule changes; console entry selection can name an internal function.

This corrects an earlier bridge information loss: callers relying on accidentally
public default functions may now fail native verification. The native owner remains
absent, while CLI projection uses global methods with Public/Assembly access flags.
The updated reader/writer must be paired; older bounded readers reject internal globals.
The compiler owns access admission, the metadata library owns encoding, and the existing
runtime checks resolved module identity. Public static facades support library consumers;
direct Raven source import of projected globals remains deferred to metadata-loader work.
No synthetic native owner or runtime instruction is added, and no performance gain is claimed.

Validation: 51 focused Raven C# tests, 46 independent metadata groups and the full
binary runtime/rvnc probe pass with metadata `03472bef`. Libraries in both source
orders retain public/internal/default-internal function access. A separate consumer
calls a public static facade to 42; native verification rejects raw references to
the internal helper. Existing console entries still run with preserved internal access.
[Recorded evidence](../../tools/NeoClrMetadataProbe/validation.json).

## Namespaced functions and real Math source — 2026-10-01

Raven now admits block/file namespace functions through a distinct shared target
capability, preserving the full semantic namespace and simple name. Both bounded
backend profiles opt in; ordinary .NET remains the default. Native functions retain
no type owner. No Runtime Contract setting changes. The native adapter requires the
independent metadata/runtime namespace slice `e8611966`; its CLI reference projection
uses reversible encoded global names. Direct source import of these projected globals
is still deferred, as is the general native metadata importer.

`NeoClrMetadataProbe --class-library-runtime <runtime/raven/src> <fresh-output> <neoclr>`
selects the original integer Min/Max/Sign declarations and their System.Math namespace.
It excludes unrelated declarations/imports without rewriting function signatures or
bodies. The selected library now emits successfully. A separate Main source exercises
11 boundary cases (Int32 endpoints, equality and all Sign branches), in both file
orders, through ordinary CLI execution and binary native verification/execution to 42.
The probe also asserts exact native System.Math namespace and null owners; it writes
source hashes, selected source and runtime hash. This uses host core primitives and
is not a full System build. Whole Math/UnicodeScalar/GC files still stop in binding
on absent native library dependencies. The order-collections consumer is the next
acceptance expansion; its constructors/properties, generics and delegates exceed the
current static primitive producer.

## Order consumer frontier and shared property identity — 2026-10-01

The broad acceptance seed is neoCLR's
`docs/experiments/raven-target/samples/application-order-collections.rvn`.
`NeoClrMetadataProbe --consumer-emission <sample.rvn> <fresh-output>` now inventories
the unchanged full source and its exact global Order declaration. It records original
and selected hashes, selected source, diagnostic phase/count (first 32 messages),
and actual semantic members. It uses host-core references only; it does not replace
native collection/LINQ/union dependencies with stubs. Full-source binding errors are
not assertions about emission coverage. No Runtime Contract setting or target default
changes, and this inventory does not claim native object execution.

The isolated Order declaration binds with zero errors and reaches the native
nonstatic-class gate. It contains two instance properties, two backing fields, four
accessors and a constructor. Repeated binding exposed a general accessor/backing-field
identity bug, now fixed in the shared member binder and independently validated by
ordinary .NET execution. The producer must consume those canonical symbols, not
filter duplicate names as a backend workaround.

Next implementation sequence: shared nominal type/receiver references and nonstatic
type definitions; primitive instance fields and constructor/accessor method contracts;
property-to-accessor associations; then allocation, constructor calls and instance
field access. Use the selected real Order declaration plus creation/mutation/aliasing
checks on both targets. Preserve ordinary CLI Field/Property/MethodSemantics concepts
where applicable; add explicit native mappings behind target capabilities. Do not
strip source properties into an ad hoc field-only contract. Generic collection and
union/delegate coverage follows that first object case; broad native symbol importing
remains deferred.


The 2026-10-01 shared root/instance declaration slice adds internal backend capability
categories, not a new Runtime Contract option. Ordinary .NET emission shares primitive
nonvirtual instance plans; native source admission stays gated until complete class
bodies exist. See [the bridge record](neoclr-cli-bridge.md#shared-root-and-instance-declaration-contracts--2026-10-01).

The subsequent Order slice admits explicit root constructors and mutable primitive
auto-properties in the native backend. This is backend capability growth with no new
Runtime Contract option. See [Order execution](neoclr-cli-bridge.md#unchanged-order-source-executes--2026-10-01).

Root-class local admission is also backend-owned and explicitly enabled by the two
shared adapters. No Runtime Contract option is added. Nominal parameters/results and
generic locals remain future emission work.


Development checkpoint (2026-10-01): owned root-class signature admission is an internal
codegen capability enabled by the .NET and experimental neoCLR adapters, not a new Runtime
Contract configuration option. Default constructors and primitive field/property
initializers share the canonical compiler initialization plan. See
[the current integration scope](neoclr-cli-bridge.md#owned-nominal-callable-signatures--2026-10-01)
for signature ownership, reference-projection and initialization limits.


Owned nominal instance-field emission (2026-10-01) reuses the existing root-class
signature capability and source identities. It requires no Runtime Contract option.
The bounded neoCLR adapter supports mutable explicit fields and private storage with
owned class types; nominal property metadata, nullable and imported class contracts
remain separate work. See [the bridge contract](neoclr-cli-bridge.md#owned-nominal-field-storage--2026-10-01).


Owned nominal property emission (2026-10-01) also uses the existing root-class signature
capability with no new configuration. Auto/computed/explicit accessors preserve the
same owned identities as fields and methods. Refreshing a provisional auto-property
initializer is a shared binder correction and applies independently of target selection.
See [the property bridge contract](neoclr-cli-bridge.md#owned-nominal-property-emission--2026-10-01).


Explicit parameterless System.Object base initialization (2026-10-01) uses the same
bounded root-constructor contract as an implicit base call; no configuration changes.
Admission checks the bound constructor identity and empty source/bound arguments.
User-defined base initialization still requires a future native constructor contract.


Readonly instance storage (2026-10-01) requires the updated neoCLR runtime and metadata
library but no new Runtime Contract option. Private val storage and stored val properties
map IsReadOnly to CLI InitOnly and native field flags. Ordinary constructor writes use
the existing initialization plan. Managed field addresses outside the declaring
constructor are readonly; objects referenced by those fields can remain mutable.
See [the runtime compatibility boundary](neoclr-cli-bridge.md#readonly-instance-storage--2026-10-01).

Shared emission capabilities now explicitly admit vector types independently of root-class
signatures. Vector signatures, locals, storage and typed operations use backend maps;
no Runtime Contract configuration is needed. See [the bridge contract](neoclr-cli-bridge.md#shared-vector-emission--2026-10-01) for current limits.

Array for loops with an exact element local now use ordinary shared lowering before
emission. No target-specific iteration rewrite or Runtime Contract switch is introduced;
retained enumerator loops remain owned by general .NET codegen.

Indexed property accessors have an explicit shared emission capability. Signature and
body planning use ordinary callable contracts; receiver/index/value order is shared
across backends. No Runtime Contract option changes. See [indexer emission](neoclr-cli-bridge.md#shared-indexed-property-emission--2026-10-01).

### Owned generic call emission (2026-10-01 development)

The shared callable/type plan now admits unconstrained static method/function type
parameters, locals, vector signatures and instantiated calls through explicit generic
capabilities. Native mappings use the separate metadata API's GenericMethodInstance;
.NET uses its existing generic declaration registration and runtime-symbol resolution
with the shared Release body plan. Debug and general .NET emission remain available.
No Runtime Contract setting is added: target adapter capability admission selects this
bounded subset. Native imports, constraints, generic types and generic instance methods
are deferred. Ordinary .NET generic metadata uses GenericParam, MVAR and MethodSpec;
native execution uses equivalent method parameters and call arguments in the temporary
PE/#Neo payload, with a CLI reference projection. General native symbol importing and
replacement of that execution bridge remain separate work.

`NeoClrMetadataProbe --generic-runtime <application-order-collections.rvn> <fresh-output>
<runtime>` tests generic forwarding, locals, static array access and Order aliasing on
both targets in both source orders (42). Use the matching metadata API/runtime branch
`codex/extended-cli-metadata`, including generic static class-method admission; Raven
support here is on `codex/metadata-consumer`. C# shared-plan tests exercise Release/Debug
execution and capability denial; reference emission regressions remain covered.

The expanded generic probe also checks inference, recursive calls, two generic parameters,
overloads, typed vector construction and iteration, conditional values and retained
object aliases. Shared value blocks and conditional joins admit exact supported value
types; explicit generic arguments require their own target type capabilities even when
absent from parameters/results. Binding-valid generic types, instance generics,
constraints, unsupported argument types and nested vectors reject with NEOMETA001
source diagnostics and no output. [Generic execution evidence](../../tools/NeoClrMetadataProbe/generic-runtime-validation.json)
records runtime/source hashes and both source orders; the full original collection
consumer is not yet supported. Validation: 46 focused shared-generic, shared-linear and
reference-emission C# cases; metadata/native validation is recorded in neoCLR.

### Generic instance receivers (2026-10-01 development)

The shared callable contract now records instance ownership and separately admits
instance generics through `AllowsGenericInstanceMethods`. Both adapters opt into
ordinary unconstrained generic methods on owned root classes; existing receiver-first
body/call emission handles slot zero independently from method parameter ordinals.
Generic locals and forwarding preserve receiver mutation and object identity on .NET
and neoCLR. No Runtime Contract option is added. Native virtual generic dispatch,
generic owners, constraints and external generic references remain unsupported.
The PE/#Neo bridge carries ordinary instance calls with explicit generic arguments;
CLI uses standard MethodSpec. Use matching neoCLR producer/runtime commit `6a7a0dd2`
on `codex/extended-cli-metadata`. Raven integration remains on `codex/metadata-consumer`.
Focused C# Release/Debug shared-plan tests and the binary generic Order consumer pass
on both runtimes in both source orders. General native symbol importing remains deferred.

The expanded receiver probe also verifies generic no-result methods (copy/reverse),
recursive instance calls, receiver/argument order (123) and independent receiver state.
Both source orders return 42 on .NET/native. See the refreshed
[generic evidence](../../tools/NeoClrMetadataProbe/generic-runtime-validation.json).
Unsupported generic owners, constraints and virtual dispatch remain explicit limits.

### Typed default emission (2026-10-01 development)

Shared body planning now admits BoundDefaultValueExpression for supported non-Void
primitive, owned class, vector and method-parameter types through the explicit
DefaultValue instruction capability. The .NET adapter initializes and loads a scratch
local; the native adapter uses the metadata API's LoadDefault. Both use ordinary
ldloca/initobj/ldloc semantics: numeric zero, Boolean false and typed null reference
values. No Runtime Contract switch or native schema change is added. General byref
signatures, nullable-source signatures, generic owners and constrained dispatch remain
outside this slice. Scratch locals are backend-owned and do not shift shared local
indices. Release/Debug C# tests cover shared admission, capability denial, generic
primitive/reference defaults and array clearing. The binary Order consumer also clears
primitive vectors and loads generic reference defaults on both targets/source orders.

The final default-value probe additionally clears Order references, verifies the binary
and checks a null-reference fault on both runtimes when reading a cleared element.
[Recorded evidence](../../tools/NeoClrMetadataProbe/generic-runtime-validation.json)
includes runtime/source hashes. Matching producer API: neoCLR `8e7fada6` or later;
receiver runtime: `6a7a0dd2` or later on the metadata feature branch. Validation includes
13 focused C# generic/default tests and both source orders. No full-library support
is claimed.


### Terminal API naming correction (2026-10-02)

The neoCLR namespace action is `System.Fail(message)`; Fault names the runtime outcome.
The transitional `NeoClrCliCompatibility` contract now recognizes Fail with the same
exact NeoCLR.CoreProbe assembly, TopLevel namespace-container marker, static/nongeneric
shape, String parameter and void/Unit result. It remains non-returning for control flow,
output assignment and emission. The old Fault method name does not qualify, and ordinary
.NET methods named Fail do not qualify. Runtime Contract configuration is unchanged.

Migrate source and use a matching reference/compiler/runtime bundle; the public old-name
alias is not retained. The native host Fault result and UserFault code are unchanged.
The CLI void signature cannot independently express terminal behavior; this temporary
identity check remains owned by target compatibility until general target-owned
non-returning semantics/native metadata are available. Compiler-generated propagation
failure guards remain a separate native-emission gap; this rename does not admit throws.

Validation: all eight focused `NeoClrFaultControlFlowTests` pass on .NET 11. They cover
qualified/imported Fail calls, unreachable code, ref/out termination, wrong assembly,
wrong container/marker and the old Fault spelling without terminal treatment. The neoCLR
bridge also passes four source-export admission cases, including old-name rejection.

### Established .NET method emission restored (2026-10-03)

.NET MethodGenerator now always uses its established MethodBodyGenerator. Remove the
release-only ReflectionEmitLinearMethodBuilder and automatic portable-path selection.
The native LinearMethodBody planner, symbol operands, NeoCLR builder adapter and metadata
library remain in use; remaining ReflectionEmit capability/declaration helpers support
bounded comparison tests and are not automatic .NET body-emitter selection.

This reduces competing .NET paths rather than replacing its backend. Shared lowering is
unchanged in this slice, so this is not a complete return to the main implementation.
No Runtime Contract option changes. Native and .NET library identities remain distinct.

Validation: the same 94 tests pass before and after, with collection parallelism disabled:
SharedEmissionParityTests, SharedGenericBodyTests, SharedArrayBodyTests,
SharedInterfaceDispatchTests, PdbSequencePointTests (including matching macro PDB tests),
AsyncGenericCaptureTests, TryExpressionCodeGenTests and FunctionExpressionCodeGenTests.
These cover Debug/Release cases, calls, arrays, generic methods, callbacks, async capture,
exceptions and debug information. The rebuilt net10.0 native-enabled compiler also compiles
and runs unchanged application-order-collections with its separately built native library,
exact output and exit 0. No performance improvement is claimed.

The class-method loop-capture reproducer still distinguishes the two existing lines:
main `46491585e` prints 0, integration before this removal prints 333, expected 123. A
List<Func<int>> stores callbacks capturing each item in [1,2,3]; invoking them after the
loop exposes the lifetime problem. Top-level-function form prints/returns 0 on both.
This is independent of portable .NET emission (Debug also fails). It remains a general
closure/loop-storage defect plus a shared-lowering behavioral difference; do not restore
0 and call that a fix. Source/seed adapters do not address it.


Array-loop boundary update (2026-10-03): vector-for expansion is requested only by the
portable planner; ordinary .NET lowering retains its established for-loop path. No public
Runtime Contract, native metadata or nominal Array<T> change. The 86 focused .NET checks,
native broad application and native labeled-loop execution pass. The known lexical
closure-lifetime bug remains unresolved; see
[the parity audit](architecture/neoclr-refactor-parity.md#array-expansion-scoped-to-portable-planning-2026-10-03).

### Loop transfers and iteration plans (2026-12-12)

The shared `LoopLowering` pass resolves statement and expression forms of
`break` and `continue` against the same targets. Labels on one loop share
its destinations. Entering a retained `for` hides the enclosing unlabelled
targets while preserving named transfers to outer loops. Each visit restores
the enclosing targets even if traversal fails.

`LoopLoweringServices` supplies labels and decides whether to retain a
`for` or expand it using the selected array, range or enumerator plan.
Ordinary .NET still retains its iteration and closure handling. Explicit
scope-exit cleanup sees the resulting control transfers after loop lowering.
This separation does not change the lifetime of captured iteration variables.

### Portable loop expansion (2026-12-12)

`PortableLoopLowering` checks the bound iteration shape and expands
rank-one arrays, signed 32-bit and 64-bit ranges, and reference enumerators.
The adapter supplies target operators, receiver conversions, temporaries,
labels and body traversal. It selects array and range expansion only when
the portable planner requests them. Ordinary .NET iteration keeps its
existing backend and capture behavior.

Enumerator acquisition can be an instance method or a static extension
with one receiver parameter. Advancing and reading the current value
require parameterless instance members. Unsupported shapes stay out of
this expansion path. Only the early scope-exit pass can mark the iterator
for disposal. Late portable planning cannot add a new cleanup scope.

Range operands are evaluated once. A zero step exits without entering
the body. The advance after `continue` uses the same signed overflow check
as normal fallthrough. An exclusive upper bound with a literal positive
unit step makes that check unnecessary.

### Source-owned array declaration caches (2026-10-04)

A configured `RuntimeIterationContract.ArrayShapeTypeName` may belong to the
current source assembly. Reentrant metadata-name lookup during declarations must
not permanently cache its absence. Array interface projection stays provisional
until source declarations complete, using an internal provider readiness contract;
finished compilations retain normal caching. The default .NET array interfaces and
Reflection/Emit backend are unchanged. No metadata encoding or runtime change is
required.

The focused regression reads an imported vector's `Length` in an inferred static
initializer, then converts an imported vector to a source-owned interface in a
method. Provider tests also cover provisional empty interface sets. Direct
conversion inside an early static initializer remains a separate binding issue
(`RAV1504`); this fix does not promise declaration-order-independent initializer
conversions.

Native evidence: 57 unchanged System sources compile into one library; source-free
UTF-8/file consumers execute with exit 42 and expected file mutation, and unchanged
`application-order-collections` matches its expected output. Bootstrap ownership
and core/seed contracts remain explicit.

Validation: 65 focused array/provider/unit/external-signature tests and all seven
native semantic consumers pass on the integration branch.

The isolated fix was reproduced on main and validated with 22 iteration-contract
tests, then integrated as `340fdb759`. No experimental backend is required.


### Primitive lookup with overlapping reference declarations (2026-10-04)

Special-type lookup prefers `MetadataImportOptions.CoreAssemblyName` when supplied;
without an explicit selection, the existing System.Runtime preference remains. A
referenced library's same-named System.Boolean/Int32/etc. declaration must not replace
this canonical primitive identity merely because of metadata lookup ordering. This
selection affects semantic symbols for both .NET and NeoCLR; it adds no runtime mapping
or emitted instruction. A synthetic alternate CLI core alongside System.Runtime provides
an independent .NET regression. Unsupported/missing core configuration is still subject
to the existing target validation.


### Predefined floating unary operators (2026-10-04)

Single/Double unary `+` and `-` are predefined operations in binding, retaining the
operand's primitive result type. They do not require static operator declarations
in a selected reference core, and need no Runtime Contract switch. Floating `~`
remains invalid. Existing .NET emission is retained. This general correction is
independent of native metadata support; focused primitive lookup, numeric comparison
and integral conversion tests validate it separately from NeoCLR integration.


### Static abstract property conformance (2026-10-04)

Imported static abstract interface properties require an implementation during ordinary
binding, just like instance properties. Matching includes static/instance identity and
existing property/accessor signature checks. Missing, instance-only and wrong-return-type
implementations report RAV0330. This needs no target policy or Runtime Contract setting.
The defect reproduced independently on main with a .NET-emitted interface and a separate
consumer: three invalid variants previously produced no errors, while the valid static
property passed. The fix applies to .NET and native metadata symbols through the shared
semantic model; metadata writer validation remains a separate defensive boundary.


### Conversion queries during declaration binding (2026-10-04)

Source declaration binding can query conversions before base/interface relationships
are complete. Those provisional answers are no longer retained in the compilation's
conversion cache; completed declarations retain normal caching. Subsequent semantic
queries and initializer/assignment checks therefore use the completed relationships,
including inherited constructed generic interfaces. This is shared compiler behavior,
with no Runtime Contract option, new syntax, metadata representation or backend change.
Focused C# regression coverage warms a conversion during declaration binding and then
checks its completed answer; source-order and existing conversion/generic controls cover
ordinary .NET behavior. General declaration-order problems outside this conversion
cache are not claimed solved.

The independently validated main-based fix also carries the source and constructed
interface-list cache guards required by this regression; the integration branch already
had those guards. The new test fails before the fixes and all 139 focused conversion/
generic tests pass afterward on this main-based branch. No experimental backend or
member/union cache changes are required by this backport.
### Explicit CLR source-void alias (development, 2026-10-03)

`MapClrVoidToUnit: true` opts a .NET bootstrap compilation into binding source CLR
`System.Void` type syntax as Raven's unit value. This applies to declarations and type
expressions, including generic arguments. Imported CLR no-result method returns retain
void. Unconfigured source binding and native unit profiles remain unchanged.

In this mode, AssemblyName/TypeName may identify a public, nongeneric, fieldless value
type in an ordinary referenced service assembly; no replacement core library is required.
CLR System.Void, reference/stateful types, missing selections and incompatible target/core
combinations reject with RAVT003. A configured target core, if present, must agree with the
unit assembly. Binary consumers must rebuild for the extended record constructor.

The .NET backend uses its intermediate unit carrier and projects it into the explicitly
resolved target assembly scope. Locals, stored/generic signatures, interface relationships
and MethodImpl references use the selected value type. Ordinary no-result returns stay
CLI void. This extends the existing unit projection rather than making CLR void an
inhabited CLR type. No runtime reflection layer or native metadata-format extension is added.

Focused C# tests execute an interface with out-unit storage, generic collections and
no-result calls and inspect the emitted scopes. Existing unit/core-retargeting and imported
interface tests cover unchanged profiles. Full custom CLR-array interface adaptation is
separate from this contract.

### Explicit native text providers (2026-10-04)

The NeoCLR host ownership manifest can assign System.String and System.Char to the
source-built library. Its nativePrimitives map feeds explicit MetadataImportOptions
provider selection; Char is a grapheme storage category, not a numeric primitive enum.
The retained seed excludes both declarations and keeps only required runtime services.
The existing iteration contract names the same source library for Sequence/Iterator and
array shape. Binding, emitted signatures and native linking therefore share text/collection
identities. Ordinary .NET defaults are unchanged. See the
[native text API configuration and validation](api/neoclr-emission.md#source-owned-char-and-string-2026-10-04).


Native bodyless service declarations are a bounded adapter contract, documented in
[the NeoCLR integration](neoclr-cli-bridge.md#source-owned-runtime-service-declarations-2026-10-05).
They consume the selected core's explicit MethodImpl marker and do not change ordinary
.NET extern/PInvoke semantics or the Runtime Contract defaults.

### Portable calls and function values

`LinearCalls` evaluates the receiver before arguments and preserves argument
order. A delegate invocation checks the argument count before evaluating
the receiver. It reuses indexed inputs and materializes other sequences
once. A mismatch rejects the plan at the call site. A function reference
uses the selected method when no separate original definition is available.

At a statement boundary the first argument of a static method starts with
an empty stack. A value block there alone needs no temporary. If a later
argument contains a value block, the compiler can save the receiver and
arguments in local slots before reloading them for the call. Only by-value
arguments and reference receivers qualify. An ordinary call passes managed
references by address. A constrained call preserves its receiver address.

Closures capture immutable values. When async lowering has moved a local
into a state machine field, the closure takes a snapshot of that field.
Target capabilities control which capture types and dispatch forms are
available.

### Portable value-block returns (2026-10-05)

The shared linear adapter carries statement-boundary context through nested
blocks, branches, conversions, transparent wrappers, ordinary unary operands
and the first evaluated operand of comparisons. Checked negation can also
preserve this boundary on targets supporting checked multiplication by
negative one. The subtraction fallback has a pending zero operand. Returns from a match arm
at an empty evaluation stack are admitted; returns across pending outer operands
remain unsupported by the shared plan. For ordinary eager binary operators
the general .NET emitter saves the converted left operand when the right
operand can transfer control. It restores both values in source order only
if evaluation continues. This keeps the stack empty for a right-side return
without replaying side effects or changing short-circuit evaluation.
No Runtime Contract option, binding rule or instruction/metadata extension changes.
The unchanged native storage sources and artifact-only storage sample compile and
execute. Module-function references returning external value types additionally
require the matching metadata library's authored function-signature update.

Validation: 55 focused SharedLinearBodyTests pass, including Debug/Release returns,
ordinary .NET match execution and pending-operand rejection. A separate test correction removes the stale numeric-conversion rejection
expectation; the complete focused group now passes 56 tests. Raven main e1df355a2 has no portable adapter, so this change
has no independent main backport; existing general .NET emission already handles
these source constructs. Native storage evidence lives in neoCLR's
`docs/experiments/extended-cli-metadata/source-storage-2026-10-05.md`.

### Source networking callbacks (2026-10-05)

The portable adapter materializes converted value receivers once into existing
managed temporary storage, allowing IPAddress's numeric formatting calls. It also
admits immutable by-value parameters wherever immutable local captures already work.
Native closure fields use symbol-provided types and captured parameter reads use the
existing LoadCapture path, including nested functions. Mutable bindings and ref/out/in
parameters remain rejected by this bounded native capture policy. No binding rules,
Runtime Contract switches or native function representation changed.

The unchanged `network-cancellation/Main.rvn` executes DNS, cancellation, loopback
accept/connect/send/receive and buffer assertions against separately emitted native
libraries. Native DnsAddresses uses the runtime's managed string-snapshot adapter.
59 focused shared-body .NET tests pass, including converted receiver capability
checks and captured parameter reads. Main's ordinary .NET emitter already supports
these behaviors; the portable adapter is absent from main, so no standalone main
backport applies. This does not complete HTTP compilation: its next diagnostic is an
unlowered BoundPropagateExpression. See neoCLR's source-network-2026-10-05 integration
note and executable evidence for exact dependencies and limits.

### Source Object semantic ownership (development, 2026-10-05)

`MetadataImportOptions` adds a four-argument constructor and a read-only
`UseSourceObjectRoot` property:

```csharp
new MetadataImportOptions(
    "NeoCLR.CoreProbe", primitiveAssemblies: null, sourcePrimitiveTypes: null,
    useSourceObjectRoot: true);
```

Use this only for a NeoCLR compilation defining its own System.Object. All existing
constructors default to false. The bootstrap still supplies other platform types;
Object ownership is separate from numeric/Char/String/handle member providers.
.NET rejects the option with RAVT003 and retains its ordinary special-type selection.

The compiler selects the source root after declaration shells exist across all trees
and before binding member signatures. `GetSpecialType(System_Object)`, named
`GetTypeByMetadataName("System.Object")`, keyword signatures, array elements, implicit
source bases and override contracts then use that same symbol. The root has no implicit
bootstrap base. During declaration construction the bootstrap remains provisional;
external semantic requests wait for the declaration phase, including concurrent cold
queries. Selection is established once per compilation, not copied from another snapshot.

The source root must be a public abstract nongeneric top-level class with no base or
instance fields. Missing or incompatible declarations produce RAVT003; missing roots
never fall back through the public selected-root lookup. Existing declaration diagnostics
still reject duplicate declarations and invalid inheritance. No language syntax or LSP
protocol changes are needed: this is a compiler semantic configuration. Editor project
configuration and native consumer root import remain later work.

The native backend now admits the baseless root and its three concrete virtual slots
through explicit ObjectRoot/ObjectRootSlot declaration capabilities. Signatures, local
base constructor calls and overrides use output-owned definitions. Bootstrap reference
validation compares its exact registered assembly identity, independently of source Object.
The Reflection.Emit adapter still rejects this option before publication; ordinary .NET
behavior remains unchanged. Generic reference owners under a source root currently reject
explicitly because the metadata builder's constructed local-base support is incomplete.
The ordinary driver/ownership manifest does not expose this option yet. Production System
and artifact-only native consumer root selection are still pending.

`NeoClrMetadataProbe --source-object-root <core.dll> [output.pe]` now emits native PE,
checks the root and rejects unsupported virtual/generic declarations and unregistered
bootstrap references without touching the caller's output stream. The checked-in runtime
fixture executes a Raven source-derived override under explicit host root selection.
This is compiler-API/native-runtime evidence, not the ordinary driver/VS Code release gate.

Validation: 15 source-root cases, 75 focused compiler cases in total (including existing
metadata/typeof, .NET inheritance, virtual members and constructor codegen), plus the
native probe against the NeoCLR bootstrap. Tests cover both file orders, early queries,
concurrent queries, incremental reuse boundaries, invalid roots, unselected .NET and
NeoCLR declarations, and unchanged stream bytes/position after rejected emission.
The native adapter builds against the separate metadata library. This target-specific
feature is not an independently useful .NET fix for backporting to main.

Source-root emission validation (2026-10-05): 47 focused compiler tests pass, including
the capability opt-in test and .NET inheritance/virtual/constructor controls. A stale
shared-plan assertion was corrected separately in `a16955e8c`; the override classifier
itself was unchanged. Matching metadata/runtime support is neoCLR `9d880af0`.

### Source Object root driver bootstrap (2026-10-05)

`rvnc neoclr --library --source-object-root --core-reference <core.dll>` selects the
existing source-root semantic/emission contract. It requires explicit library/core
selection and cannot combine with the legacy System-symbol projection. Primitive
providers configured by an ownership manifest are retained. Root bootstrapping has no
implicit typeof service: an explicit manifest TypeOf contract is used when supplied;
otherwise that service contract is disabled. `--bootstrap-intrinsics` remains a separate
opt-in; selecting a root does not implicitly authorize bootstrap storage operations.

The metadata library authors the root, signatures and slots directly into PE/#Neo;
there is no new bridge representation or metadata format change. The native driver
continues buffering emission and refuses existing destinations. The .NET driver and
backend are unchanged. This is a bounded library-producer configuration, not imported
Object-root selection, complete System compilation, project/LSP configuration or support
for generic local reference bases.

`NeoClrMetadataProbe --source-object-root-driver <core> <rvnc.dll> <neoclr> <source.rvn>
<fresh-evidence-directory>` exercises ordinary compiler and runtime processes, exact
runtime result, metadata inspection, existing-file preservation and six failure-before-
publication controls. The runtime uses `--object-root <library>` with explicit module
and seed inputs. The caller is neoIL; this does not claim a Raven-to-Raven consumer gate.
The evidence records input/artifact hashes and command results. Sixteen existing
source-root compiler checks and 30 runtime/CLI checks pass. No independently useful
.NET behavior fix needs backporting from this target-specific driver slice.

### Explicit native async declaration provider (2026-10-05)

`MetadataImportOptions.WithAsyncAssemblyName(string? assemblyName)` returns an immutable
copy selecting the registered native library owning `System.Concurrency.Tasks.Task<T>` and
`System.Runtime.CompilerServices.AsyncTaskMethodBuilder<T>`. The `AsyncAssemblyName`
property reports that selection; null clears it and empty names throw ArgumentException.
Use this only with the NeoCLR heap-state-machine target. The native dependency catalog
continues validating full artifact identities and conflicts; this selector does not
load files implicitly or accept an unregistered CLI projection as an async provider.

The native importer assigns the Task/builder special classifications only inside that
selected assembly. Special-type resolution uses that owner without falling back to the
primitive bootstrap. Resolved configuration requires public generic reference-class
Task and builder declarations from a native artifact. The default .NET and unselected
native paths are unchanged. This establishes declaration identity, not validation of
every possible builder protocol; normal await binding checks the used awaiter pattern.

`rvnc neoclr --async-library <assembly-name>` exposes the selection alongside explicit
`--core-reference` and `--reference` inputs. It preserves ownership-manifest primitive
configuration. No new CLI bridge encoding, metadata schema or Task library implementation
is introduced. Signatures remain nominal native generic identities. The emitter consumes
symbols and artifact contracts, never importer objects.

The five native async/HTTP POC samples now pass binding, including HTTP client propagation.
They still reject at the explicit native async state-machine emission boundary and
publish no output. Next connect synthesized state-machine owners/fields/methods to the
portable declaration and body path, using existing heap lowering, and prove completed
and pending awaits before claiming working async compilation. Runtime suspension and
green threads remain out of scope. Full System and Object-root replacement do not gate
these retained-seed POC samples.

Validation: 32-test pre-change async baseline; 33 final focused .NET/option tests pass.
The C# `--native-async-symbols <core.dll> <native-library.dll>` probe checks selected and
unselected identity, generic GetResult substitution, async/await binding, malformed
interface/value-type providers, missing/bootstrap providers, .NET denial and unchanged
output streams at the emission boundary. No .NET behavior fix requires backporting.


## Source-type classification — 2026-12-12

For neoCLR source declarations, source-core classification and an explicitly
selected Object root take precedence. The separate async-provider lookup
requires an explicit `AsyncAssemblyName` matching the top-level declaration's
assembly. Missing ownership never selects a provider. The recognized names are
`System.Concurrency.Tasks.Task<T>`, `System.Runtime.CompilerServices.AsyncStateMachine`
and `System.Runtime.CompilerServices.AsyncTaskMethodBuilder<T>`.

After setup, ordinary metadata-name lookup honors this selection for all
three runtime names. If a selected type is missing, the compiler returns
no metadata match even when an unrelated assembly defines that name.
The special-type API retains its error symbol. Source-core precedence
and explicit reference-only searches retain their existing rules.

The neoCLR source Array provider projects a rank-one array onto the configured
iteration shape only when the shape resolves to a one-parameter class in the
selected assembly. Ordinary .NET source types bypass both projections. This
changes neither metadata persistence nor CLI bridge encoding.

## Source-core declarations — 2026-12-12

With neoCLR source-core ownership enabled, the compilation indexes the selected
runtime's special type metadata names on first use. Only top-level declarations
in the source assembly qualify. Duplicate names keep the first special type
in enumeration order. The index excludes Unit and None.

After declaration registration, source-root selection uses one snapshot to
replace provisional Object bases and repair missing or erroneous bases. It
preserves explicit bases and reuses resolved ValueType and Enum symbols within
the pass. Ordinary .NET compilation keeps its imported root. The metadata image
format and CLI bridge encoding are unchanged.

## Source-root metadata resolution — 2026-10-06

With explicit `UseSourceObjectRoot` / `--source-object-root`, the special Object
symbol belongs to a source assembly. ReflectionTypeLoader must therefore resolve
preferred assemblies and fallback metadata names through AssemblySymbol; only the
PE adapter's final type-interning path may require PEAssemblySymbol. It previously
cast the source core to PEAssemblySymbol and crashed while completing imported base
types during the full NeoCLR System compilation.

Imported Object bases/signatures are also canonicalized to the explicitly selected
source root, so removing the cast does not leave two competing Object identities.

This changes semantic metadata resolution only. It introduces no new target option,
metadata category, primitive owner or emission behavior. Ordinary .NET PE-root
resolution is retained. The CLI primitive bootstrap is still required; this fix
removes the reflection-loader crash. The full-source audit then exposes a separate
union ToString synthesis failure while source Object members are incomplete. Declaration
ordering and wider source/core identity unification remain subsequent work.

Validation: 16 existing source-root baseline tests pass; the new regression fails
with the source root and passes with the PE root before the fix. All 41 focused
source-root, metadata-import and reflection-projection tests pass after the fix,
including an ordinary .NET control. The released Numbers/HTTP source compilation
controls still pass. This is an isolated integration-line fix: main does not yet
contain the source-root contract needed by its regression. Reassess the general
assembly-symbol resolution portion when integrating that contract; do not merge
the native backend solely to backport this fix.


### Invalid source Object bases (neoCLR only)

When the runtime contract selects a source-defined `System.Object`, that
symbol must remain the root even during error recovery. For example, an
imported `System.Exception` already inherits from the selected Object.
Publishing Exception as Object's base would make interface lookup recurse
through both symbols indefinitely.

Nominal header binding resolves the declared base and records the violation
on the compilation. The selected root keeps a null `BaseType`. Runtime
contract validation reports `RAVT003` and emission fails before writing
output. Ordinary .NET uses its metadata root as before.

### Source-root union member completion

Union ToString synthesis now uses the existing lazy source method-signature path
before selecting Object.ToString. The override refers to the actual source method,
including when the union precedes Object or shares its file; it does not borrow a
PE Object member or disable synthesis. No new public API, Runtime Contract option,
metadata encoding or emitter mapping is introduced. Ordinary .NET continues to
resolve its metadata-owned Object normally.

Validation: all 206 existing source-root/union semantic/generic tests pass with the
fix. Four new declaration-order cases reproduced the crash before the fix; the final
23-test source-root run passes and checks the synthesized override identities.
The full native System audit now returns diagnostics (exit 1) for both source-handle
and retained-bootstrap-handle layouts, with no output published. Source RuntimeTypeHandle
ownership still conflicts with the configured typeof contract; retained handle ownership
removes that configuration error and seven conversion errors. Missing runtime-service
signatures and other binding diagnostics remain. This is not full System compilation
or execution evidence. The regression depends on the integration-line source-root
contract; keep this slice isolated until that contract can be validated on main.

## Synchronous scope-exit disposal (2026-10-06)

`CompilationOptions.WithRuntimeDisposalContract(new RuntimeDisposalContract(
assemblyName, interfaceTypeName, UseExceptionHandling: false))` selects a synchronous
resource protocol and explicit cleanup on ordinary control-flow exits. The interface
must expose a public, nongeneric, parameterless instance `Dispose` returning
unit/void. The contract is preserved by option copies; changes invalidate incremental
semantic reuse. Binding and language services resolve the same protocol through
compiler APIs. A null contract retains ordinary .NET `IDisposable`/`IAsyncDisposable`
behavior and exception-safe finally regions. The alternative lowering is shared
compiler machinery, independent of neoCLR. `CompilationOptions.NeoCLR` selects
`NeoCLR.CoreProbe`'s `System.Disposable` with exception handling disabled. A bootstrap
ownership manifest may supply `Disposal` with `AssemblyName`, `InterfaceTypeName`, and
`UseExceptionHandling`; its interface must belong to a declared source-library owner.
Omitting that field preserves the selected profile's disposal contract.

The shared pass runs after propagation and structural control-flow lowering and before
optimization. Resources become active after successful initialization. Normal block
completion, explicit/implicit returns, Result error and Optional None propagation, and
loop break/continue dispose the resources whose lifetimes end, in reverse acquisition
order. Return and value-block results are evaluated and saved before cleanup. A failed
later initializer disposes earlier resources only. Nested function bodies own separate
cleanup state. The output consists of ordinary bound locals, calls and branches, with
no generated exception regions or remaining use-disposal metadata.

`ScopeExitCleanupRewriter` indexes label destinations before rewriting exits.
Both passes track the original resource declarators in acquisition order.
A jump retains the common prefix of the source and destination lifetimes.
The rewriter visits the remaining resources in reverse order. The
`ScopeExitServices` adapter supplies temporary locals, skip labels and
lowered cleanup statements. The runtime contract still selects the protocol
and whether this traversal runs.

This first slice diagnoses async and iterator use with RAVT006. It does not promise
cleanup on terminal faults, exception unwinding, process termination, or failed
disposal; suspension/cancellation cleanup and asynchronous disposal remain separate
work. Outward and backward goto exits also clean up; jumps that skip a use initializer
are rejected with RAVT007. Ordinary .NET goto restrictions are unchanged. No syntax,
operations API or TextMate grammar change is required. Automatic iterator disposal is
not added by this change.

Validation evidence is recorded with the focused tests and native consumer in [the
bridge notes](neoclr-cli-bridge.md#synchronous-use-cleanup-2026-10-06).


Integration on `codex/source-object-metadata-resolution` combines disposal commit
`13b52ca56` with source-root fixes `6b31997a9` and `d29179810`. This preserves the
explicit source-root selection while admitting synchronous cleanup. Async cleanup
under the no-exception policy remains deferred. The nullable metadata import gap
is independent and remains open.

The author selected `codex/source-object-metadata-resolution` as the continuing Raven
working branch on 2026-10-06; `codex/metadata-consumer` is superseded for new work.
Its existing clean worktree is preserved. Integration validation: 54 pre-merge focused
checks passed; 92 post-merge checks pass (use declarations, scope-exit execution,
source Object roots, target profiles and default .NET async resource lifetime).
The six native cleanup consumers verify and execute with exit 42 against neoCLR
`db5b74f4` plus metadata slice `1f956b37`; no native runtime code changed in the merge.
See `tools/NeoClrMetadataProbe/scope-exit-cleanup-integration-validation.json` for
runtime/core hashes. This does not qualify async cleanup on neoCLR.


## Nullable callable storage (2026-10-06)

Portable callable signature mapping now erases `AnnotatedUnderlyingType` wrappers
according to the existing semantic nullable ABI classification. This includes
unconstrained `T?`, whose physical signature is the original generic parameter, as
well as nullable references. Nullable value storage is not erased. The correction
is target-neutral and does not introduce nullable runtime checks. A generic .NET
identity method accepts null and preserves a non-null argument; all 17 focused
nullable emission/storage tests pass.

Main integration candidate: the portable `CallableSignature` implementation is not
present on Raven main at this revision. Keep this small fix isolated until its owning
shared layer is integrated; do not copy the experimental target refactoring onto main
solely to backport this correction.

### Native calendar constructor unions (2026-10-06)

Native import now accepts the constructor-union shape already used by the CLI importer:
UnionAttribute, public single-value constructors and a public instance Object Value
getter. Named-case metadata keeps its existing path; a marker alone is insufficient.
The metadata facade supplies declaration/signature facts. Raven projects alternatives,
nullability and generic substitutions into UnionSymbol; emission uses those symbols.
Provider-interface-only unions remain outside this bounded native path.

The calendar gate compiles unchanged TimeZone, ZonedDateTime, LocalTimeMapping,
TimeZoneError and DateTime with explicit internal runtime adapters, then compiles a
consumer using only that artifact and the existing Numbers/core/seed catalog. It
executes DST gaps/overlaps, offsets, invalid-zone/range cases, and DateTime conversions
and type patterns. Prefer specific temporal types in user APIs; DateTime is optional
when accepting either local or zoned values. No new Runtime Contract option or .NET
behavior change is introduced, and no importer objects are reused during emission.

C# probe: `--constructor-union-symbols <Core.dll> <System.neox> <Numbers.dll>` checks
plain and open/constructed generic alternatives. The accompanying neoCLR integration
record is `docs/experiments/extended-cli-metadata/source-calendar-2026-10-06.md`.
This is a target-adapter fix; there is no shared .NET fix to backport to main.

### Native-width integer source providers (2026-10-06)

NeoCLR's metadata adapter now maps IntPtr/UIntPtr signatures into Raven nint/nuint
symbols and emits them as native-width primitives. The shared primitive identity
contract includes both categories; concrete metadata and Reflection.Emit handles stay
inside their adapters. Ordinary .NET numeric cast rules are unchanged.

`MetadataImportOptions` and bootstrap manifest `nativePrimitives` accept System.IntPtr
and System.UIntPtr as explicitly owned source/imported types, with the existing exact
owner validation and no fallback for a missing configured native provider. Their source
m_value fields map to runtime scalar storage, as for other primitive implementations.
No implicit provider selection or metadata projection is introduced.

The neoCLR source-native-integers gate builds both unchanged declarations into
NativeIntegers.dll and compiles an independent consumer. A metadata-API input library
supplies negative and maximum unsigned values because this gate does not introduce
new Raven native-integer casts. CompareTo exercises the real primitive receiver and
existing source widening calls; default-value receiver storage is fixed separately
in 24c2c4d40. The consumer verifies and exits 42. See neoCLR's matching
`docs/experiments/extended-cli-metadata/source-native-integers-2026-10-06.md`.
Console service integration remains a later gate. The shared primitive mapping is
part of the portable target contract, which is absent on main; no wholesale backend
backport is required by this change.


## Native terminal-function ownership (2026-10-07)

`RuntimeFailureContract(AssemblyName, NamespaceName = "System", FunctionName = "Panic")`
is an explicit host assertion that the selected namespace function never returns.
Configure it with `CompilationOptions.WithRuntimeFailureContract(contract)`; null leaves
existing behavior unchanged. The native bootstrap manifest accepts an optional `failure`
object with these fields. Its assembly must appear in the source-library catalog.

Configuration validation and inclusive range lowering share
`RuntimeFailureLookup.Resolve`. Each namespace segment must resolve uniquely.
Multiple appearances of the same function count once. Missing or distinct
matching functions fail resolution without throwing.

This contract is NeoCLR-only. The resolved function must be a public static non-generic
namespace function with one by-value string parameter and a `Never` result.
Earlier cores may return unit or void. The compiler recognizes `Never` calls
by their return type. Only the legacy signatures need the configured name
and owner to establish that control cannot continue. Source
namespace containers and native module functions qualify; arbitrary type members and
CLI projection declarations do not. Configuration errors, a missing owner, or an
incompatible signature reject before publication. Artifact identity/digest validation
continues through the normal host dependency catalog. A method name alone never opts
an ordinary .NET method into terminal behavior.

Source/native symbols expose an internal terminal-call fact derived from this contract
and their semantic signatures. Existing bound-flow and lowering consumers use that fact;
emission neither reopens metadata nor consumes introspection objects. This removes the
legacy core-assembly restriction for explicitly selected source/native owners while
retaining the old CLI check for existing users. The emitted signature remains CLI void;
no new metadata category is introduced. The existing impossible-return guard remains.

The native source-Fail gate exercises both local and imported let-else calls, successful
and terminal paths, and wrong-owner failure without output. Full-System binding errors
drop from 12 to four, all NativeAllocation. This is not full System emission or execution.
The matching runtime supplies its exact no-result Fail service; see neoCLR's
`docs/experiments/extended-cli-metadata/source-failure-flow-2026-10-07.md`.

### Imported Object semantic ownership (development, 2026-10-07)

`MetadataImportOptions.ObjectAssemblyName` and
`WithObjectAssemblyName(string? assemblyName)` select the native reference supplying
System.Object independently of the CLI primitive bootstrap. The method returns an
immutable copy; null clears the selection. Empty names and selecting an imported owner
while UseSourceObjectRoot is true throw ArgumentException. This contract is NeoCLR-only;
.NET configuration rejects it. Missing/incompatible providers never fall back to core.

The supplied native assembly must declare a public, abstract, nongeneric, top-level,
fieldless System.Object class with no base. The native symbol adapter validates those
facts and classifies only the selected declaration as System_Object. The selected root
is shared by `object`, `GetSpecialType(System_Object)`, System.Object metadata lookup,
source class bases, imported generic bases and bootstrap Object base/signature facts.
No runtime reflection is added. Existing native reference catalog checks establish exact
assembly/artifact identity; the option names a registered assembly, not a discovery path.

Use `rvnc neoclr --object-library Numbers --reference Numbers.dll --core-reference
Core.dll ...` for a consumer of the diagnostic source-owned aggregate. The flag rejects
unregistered names, combination with --source-object-root or --system-symbols, and
absence of a primitive core. Emission remains independently capability-checked and uses
semantic facts plus host artifact identities. Runtime loading separately selects that
same artifact with --object-root; compiler selection is not runtime authorization.

The existing --source-object-root mode remains for compiling the root library itself.
Bootstrap Core still owns remaining primitive transport declarations; output configuration
does not change the .NET compiler host. Project/LSP root-catalog propagation and production
assembly packaging are separate work; this slice establishes the ordinary compiler driver.

Validation: imported-root C# semantic probe; missing/CLI/non-root/unselected/.NET/conflicting
controls; 47 focused framework/source-root/ownership tests; unchanged orders source
compiled without library sources, then native verification and exact stdout/exit 0.
See neoCLR `docs/experiments/extended-cli-metadata/source-owned-orders-2026-10-07.md`.

### Flags markers with an imported Object owner — 2026-10-07

Native flags-enum facts still project to the primitive bootstrap's FlagsAttribute.
Selecting an imported Object owner does not transfer that marker contract to the
Object assembly. NativeNamedTypeSymbol uses the explicit MetadataImportOptions
core identity; absent markers or public parameterless constructors still reject.
The flags-symbols C# probe covers ordinary and imported roots (including a root
without FlagsAttribute). No ordinary .NET loader or emission behavior changes.
Separately compiled Data now advances to its internal array-reflection service
dependency; optional-library packaging is not yet complete.

### Imported Object authoring identity — 2026-10-07

When `MetadataImportOptions.ObjectAssemblyName` selects a native root, emission now
creates its output-owned reference from semantic symbol facts and the host's exact
artifact identity before authoring callable signatures. `SetNativeObjectRoot` on the
metadata builder preserves the selected identity for Equals overrides and imported
bootstrap Object signatures. The importer is not reopened. This requires the matching
metadata API change on neoCLR's native bootstrap branch. An ordinary source Item.Equals
consumer compiled against System.Runtime verifies/runs with exit 42; API authoring and
manual-definition tests also pass. Networking advances to a separate System.Value
encoding failure, so optional-library execution is not complete. No .NET target change.

### Imported erased Value ownership — 2026-10-07

The native emitter registers System.Value from the selected Object-owner assembly
using the existing erased-carrier contract, before importing primitive-bootstrap helper
signatures. It remains a nominal semantic symbol with no CLR SpecialType. The metadata
adapter maps bootstrap Value references to that explicit external owner and preserves
the canonical Value storage tag with scoped aliases. No semantic-loader objects are
reopened. Source-free ParseInt32/IsValue/UnpackValue execution against Runtime and the
retained seed returns 42 for success/error checks. Networking advances to unsupported
imported virtual Object.ToString calls. This native-only fix does not alter .NET emission.

### Imported native Object slot calls — 2026-10-07

The native emitter admits public concrete virtual ToString/GetHashCode/Equals methods
on the selected imported System.Object root and authors an explicit Object slot
reference from symbol signatures. It does not label these new-slot declarations as
overrides or reopen metadata readers. The metadata API validates exact signatures and
requires Callvirt. The ordinary Raven consumer uses an object receiver and executes
all three derived overrides (42) against the independently built Runtime. Other imported
virtual class methods remain outside this bounded contract. Networking advances to
the retained/source CheckedStorage mapping; this is not full Networking acceptance.

## Hoisted generic sealed-case member owners

`SealedHierarchyBinding` merges nested and sibling direct subtypes during
same-file discovery. An explicit `permits` list remains authoritative.

On .NET, `TypeMetadataEmission` uses the full enclosing type path for
hoisted case definitions and references in closed hierarchy attributes.
This keeps cases such as `Left.Choice.Item` and `Right.Choice.Item`
distinct. `TypeParameterEmission` follows the emitted owner chain when
registering inherited parameters. A hoisted case starts a new runtime
scope even if its lexical parent is generic.

When a generic sealed hierarchy's nested case is emitted as a top-level CLI
type, its member references use the case definition's actual generic arity.
They must not append the lexical container's type arguments. Constructed member
resolution uses the same argument projection as type and constructor resolution,
including calls from synthesized record formatting. Ordinary CLI nested types
continue to include their enclosing generic arguments.

This shared backend correction does not change Runtime Contract configuration,
source symbols, public compiler APIs or the existing hoisted-case representation.
Debug/Release runtime regressions cover direct member calls and record formatting;
`sealed-interface-generic-case.rav` adds representative IL-verifier coverage without
the verifier's known static-abstract generic-math limitation. Validation on modern
.NET does not establish execution on native neoCLR or NanoFramework.

## Async unit payload returns

Return binding in async methods uses the selected task's result payload rather
than the task wrapper. `Task<unit>` and `ValueTask<unit>` accept both `return` and
`return ()`; a bare return supplies a bound unit value so awaitless value-task
construction and suspended state machines agree. Expression bodies returning
unit use that same payload context. Bare returns remain invalid for non-unit
payloads such as `Task<int>`. Non-generic Task/ValueTask rules are unchanged.

This is shared binding behavior and introduces no Runtime Contract option,
public API or CLI bridge representation. Focused modern .NET tests cover
awaitless and suspended Task/ValueTask results, arrow bodies and negative
non-unit returns; native runtime execution is separately qualified.

For .NET 11 runtime async, direct awaits of `Task<T>`, `ValueTask<T>` and
their configured forms use the full CLR payload type when constructing
the generic await helper. In particular, awaiting `Task<int?>` must select
the helper for `Nullable<int>`. Stripping the wrapper can corrupt the result
or fail when the runtime examines the awaitable.

The compilation's target capability check gates helper selection. The CLI
emitter indexes host helper definitions once and constructs generic methods
for the current emission. Only definitions are cached so generated types
are not retained. The entry-point emitter shares the host helper type.
Native neoCLR has a separate suspension protocol.

For .NET 11 runtime-async emission, a generic task's unit result is a stored
payload, not CLI void. Explicit and implicit returns leave the unit value on the
stack; exception-region exits preserve it in a return local. Ordinary unit
methods and non-generic task returns retain their void-like behavior. Runtime
await helpers that produce a value discard it when the await is used as a
statement, including a unit payload. Runtime tests cover Task/ValueTask, empty
and arrow bodies, suspension, configured awaits, and finally exits. The
`runtime-async-net11` framework-matrix sample exercises both unit task families.
This changes no Runtime Contract configuration or native neoCLR encoding.

### neoCLR interface names (2026-10-08)

Use descriptive interface names without the .NET `I` prefix. In particular the
neoCLR async compiler protocol is `AsyncStateMachine` and `TaskAwaiter`; Raven's
.NET target continues to use .NET's own identities. This is a naming consistency
choice, not a new dispatch or performance capability. Migrating old neoCLR
artifacts requires recompilation with a matching compiler/runtime bundle.

### Source identity after declaration lookup (2026-10-08)

Metadata-only fallback while source declarations are incomplete is provisional.
It must not populate canonical or namespace-scoped type lookup caches: later
queries and namespace imports must select a matching source declaration. This is
a general compiler correction with no Runtime Contract option or target-specific
policy. It fixes the neoCLR library bootstrap's same-assembly internal property
lookup without relaxing member accessibility or changing metadata-only queries.

### Unprefixed union bridge interface (2026-10-08)

The neoCLR Runtime Contract names the boxed-active-case CLI bridge interface
`System.Runtime.CompilerServices.UnionValue`. The existing explicit legacy
`NeoCLR.CoreProbe` target-core compatibility contract selects the same identity.
Lookup, generated interface definitions and imported interface reuse use this one
contract. Ordinary .NET retains `IUnion`; `UnionSymbol` and related compiler API
interfaces are unchanged. Rebuild matched neoCLR references, runtime and consumers.
The native backend's native union metadata is unchanged; this naming correction
does not add native general boxing or reflection. Sixteen focused profile, .NET union-protocol and output-initialization checks pass.


## Native-only semantic core (development, 2026-10-08)

`MetadataImportOptions.WithNativeMetadata(bool enabled = true)` returns an immutable
copy whose `UseNativeMetadata` selects an experimental NeoCLR-only semantic loader.
The default remains false, including `CompilationOptions.NeoCLR`. Select matching
explicit metadata/emission core names, an owned System.Void unit contract and an
explicit native Object provider. Supply native semantic references only; portable
CLI references reject instead of entering a .NET MetadataLoadContext. This selection
changes the target's semantic inputs, not the .NET compiler host.

The selected core must have exactly one native artifact identity. Native emission
checks complete core identity, including version, against primitive/unit owners and
requires the explicit NeoClrEmissionBackend. Default CLI emission rejects without
publishing output. Compilation.CoreAssembly has no reflection Assembly in this mode
and throws InvalidOperationException; use GetAssemblyOrModuleSymbol(reference) for
semantic ownership. Missing native declarations never fall back to host references.

A small authored native core now compiles an integer Raven consumer, executed by
neoCLR's interpreter and ARM64 AOT with result 42. The fixture supplies minimal Object
slots, numeric/unit declarations and String; it is not a production Object library.
The normal .NET/CLI profile and mixed native-library/CLI-core catalog remain controls.
The CLI driver, MSBuild/editor and full source-library bootstrap still use
the previous core path; this is an explicit compiler API prerequisite, not release
qualification or a guarantee that all binders and lowering paths are native-only.

NeoCLR keeps the reproducer and execution evidence in
`docs/experiments/native-core-bootstrap`. Raven's focused NeoClrProfileTests cover
immutability and wrong-target/portable-reference rejection; the producer probe covers
native symbols, output, missing core, exact identity rejection and CLI emission refusal.


### Native core reference catalog

`NeoClrReferenceCatalog.ReadNative(corePath, nativeReferencePaths)` snapshots the
native core first, then explicit native libraries, without a CLI semantic reference.
Use `catalog.References` for compilation, `catalog.Dependencies` for native emission
and `catalog.CoreIdentity` for the explicit target/unit contracts above. All bindings
reuse the same reference instances. `UsesNativeMetadata` identifies this mode;
`NativeCore` exposes the core snapshot and `CoreReference` works with either mode.
`Bootstrap` remains available for `Read` catalogs and throws InvalidOperationException
for `ReadNative`. Existing `Read` callers retain the CLI bootstrap contract.

Each input must be a supported native PE/#Neo artifact no larger than 16 MiB. Duplicate
paths/identities and CLI-only/malformed inputs reject. The catalog snapshots optional
adjacent XML documentation, never searches for dependency assemblies, and leaves
missing dependencies as compiler diagnostics. Core completeness is not inferred;
semantic/emission contracts still require the declarations used by the program.
Runtime seeds remain separate execution inputs; native catalogs attach no translated
seed, so `ValidateSourceOwnership` has no retained seed to inspect in this mode.

The focused `NeoClrMetadataProbe --native-core-catalog <native-core> <cli-core> <output>`
checks snapshot reuse after file replacement, changed library symbols, documentation,
emission, missing dependencies and invalid inputs. The old `--reference-catalog` probe
remains a control. neoCLR's executable consumer now calls a separate native library;
both modes return 42. This closes catalog API composition only; CLI/MSBuild/editor
selection and complete core production remain separate gates.


### Native core driver selection (development, 2026-10-08)

`rvnc neoclr --native-core-reference Core.dll --reference Library.dll -o App.dll App.rvn`
selects the native catalog and semantic loader explicitly. It configures the core’s
System.Void and Object ownership and disables the implicit typeof service contract.
`--object-library` and `--async-library` can select explicit native providers.
No host framework references or CLI Console binding enter this path. Existing
`--core-reference` retains CLI bootstrap behavior; the two selections are exclusive.
Runtime seeds remain execution inputs. This bounded consumer path rejects retained
seed/static projection, bootstrap intrinsics, source-root and ownership-manifest flags;
complete source-core bootstrapping and project/editor configuration remain pending.

The companion neoCLR verifier compiles a separate-library consumer through the driver,
checks conflicting options and preservation of existing outputs, then runs interpreted
and ARM64 native with result 42. The native image links only libSystem. Raven owns this
selection; native metadata/codegen and runtime contracts are unchanged. This removes a
CLI semantic input requirement for explicit driver consumers, not the .NET compiler host.


### RavenDoc native loader (development, 2026-10-08)

RavenDoc now accepts `--native-core-reference` for compiled native inputs, or
`nativeCoreReference` in site configuration and individual API groups. It reuses
`NeoClrReferenceCatalog.ReadNative` with explicit dependency references, owned core
Object/System.Void contracts and no implicit typeof service. No framework references,
adjacent assembly discovery or CLI semantic projection enter this path. The native
metadata adapter remains an optional build dependency selected by NeoClrMetadataProject;
ordinary .NET loading remains the default. Raven owns symbol loading and rendering;
neoCLR owns the produced metadata and documentation sidecars.

Grouped native libraries retain one namespace/type tree, original declaring identities,
documentation and cross-library links. Missing/invalid/conflicting inputs reject before
rendering. Native source/project inputs and the full neoCLR documentation bundle migration
remain separate work. See `docs/ravendoc.md` for configuration and limitations. This
reuses native compiler loading rather than adding a second metadata decoder or pretending
that current CLI CoreProbe declarations belong to production libraries.


### Assembly-level documentation ownership (2026-10-09)

RavenDoc and DocumentationCommentIdBuilder now support assembly-level function IDs
`M:Namespace.Function(parameter-types)` and constant IDs `F:Namespace.Constant`, with
no namespace prefix for global members. Type-owned .NET IDs remain unchanged. Native
constant symbols forward sidecar documentation through the existing reader. Type
selection filters no longer dereference a missing declaring type on these members.
This restores documentation semantics; no emitted IL or runtime contract changes.

The native-only fixture exercises namespaced/global functions, constants and their
comments. Existing .NET documentation tests remain controls. A separate production
bundle audit reuses its project metadata configuration, including the explicitly
retained CLI primitive bootstrap: four actual native library inputs now render 1,632
API pages with their real owners and no CoreProbe labels. This audit is not native-only
bootstrap qualification and does not silently expand the strict native loader's policy.
Full website coverage, comment association and route migration remain required.

The renderer assumption also exists on Raven main. The shared renderer/documentation-ID
fix is a general candidate; its reduced native regression depends on the integration
adapter. Carry the independent documentation tests with the shared-line reconciliation,
rather than treating this renderer fix as permanently target-specific.


### Native documentation identity follow-up (2026-10-09)

For a NeoCLR target, source members owned by the synthesized NamespaceMembers
container now receive native assembly-level documentation IDs: for example
`M:System.Math.Exp(System.Double)` and `F:System.Math.Pi`. XML and Markdown
sidecars share this identity builder. Ordinary .NET compilation retains the carrier
IDs because those match its emitted CLI declarations; user-authored types named
NamespaceMembers are not rewritten. Native metadata readers already use the
canonical IDs. No new Runtime Contract setting is required beyond the explicit
NeoCLR target; this does not change IL or native metadata encoding.

Historical bundle sidecars must be regenerated or explicitly mapped during migration.
The neoCLR website audit matches reviewed XML to actual native declarations before
recovering comments; that compatibility input is not a permanent loader fallback.
RavenDoc now includes assembly functions/constants in namespace navigation and
collects declarations from documented libraries rather than letting bootstrap
primitive equivalence hide Object. Full native-core bootstrap remains separate.

### Native nested unit ownership (2026-10-09)

When RuntimeUnitContract selects a source/native library's System.Void, native
nominal emission maps the explicit primitive bootstrap's Void value to that selected
owner. Imported callable substitutions can retain a bootstrap symbol inside nested
generic constructions; accepting it unchanged produced two incompatible
Promise<Result<Void, HttpError>> signatures in HttpContext's constructor. The
metadata verifier remains strict. This mapping is confined to the selected core's
Void and an explicit unit contract; same-named foreign types are not aliases.
No-result returns and ordinary .NET compilation are unchanged.

The remaining CLI primitive bootstrap is temporary. A fully native core must carry
the same explicit inhabited-unit ownership; this fix does not qualify bridge-free
bootstrap. `tools/NeoClrMetadataProbe/check-unit-owner.py --compiler <rvnc.dll>
--bundle <native-bundle> --output <fresh-directory>` checks nested field initializer
constructors with both System.Void and unit spellings. The nominal case reproduces
NEOMETA003 without the fix; both compile after it. The full neoCLR Web library also
builds, with the existing seven unit-contract tests retained as controls.

## Logical module declarations (development, 2026-10-09)

`module Example.Tools` and `module Example.Tools { ... }` reuse namespace syntax
nodes and binder scopes. The original keyword token is retained in `NamespaceKeyword`;
`NamespaceSymbol.IsModule` identifies logical module scopes: explicit source declarations and all neoCLR
target scopes, including projected older metadata. Metadata-level projection
status remains available through neoCLR's DeclarationModuleDefinition.IsProjection.
Merged lookup scopes report the presence of a module but do not merge assembly
identities. Qualified names, wildcard imports, aliases, overload resolution and
accessibility use their existing rules. Nested module declarations qualify their
parent path. Physical `ModuleSymbol` remains the compilation image.

There is no new Runtime Contract switch: source spelling works for .NET as a
namespace projection; ordinary .NET `namespace` remains unchanged. For the neoCLR
target, either spelling presents a logical module. The neoCLR native
backend emits a version-1 `declaration_modules` table through the external metadata
library, including explicit empty modules. Native imports reconstruct module scopes
and retain original assembly owners. Older inputs without that table are projections.
The target metadata library must include the matching module APIs. Module-private
access, re-exports, declaration forwarding and guest runtime discovery remain future
work; this syntax does not supply those policies.

RavenDoc accepts `moduleTerminology: true` in site configuration (or
`DocumentationSiteOptions.ModuleTerminology`). It changes container labels and
module signatures while retaining Assembly labels and existing routes/UIDs. Default
.NET documentation continues to say Namespace. This presentation choice does not
change the metadata owner or claim a projected input has explicit module metadata.

Validation for this slice: the focused modern .NET suite passes 20 parser/symbol,
namespace-control and documentation-label cases; 15 language-server cases pass
for target-aware presentation and document-symbol behavior. The generator/build script passes.
The checked neoCLR module sample returns 42 in the interpreter and ARM64 native
execution, both within one assembly and across a separately compiled module library.
Native reader checks preserve the explicitly empty module. Framework/NanoFramework
execution and guest module reflection were not tested. Editor semantic lookup reuses the existing binder. TextMate recognizes the new
keyword; hover, completion descriptions and document/workspace symbols use module
terminology for neoCLR, including legacy namespace spelling and imported CLI scopes.
Ordinary .NET namespace labels remain unchanged. Outline extraction remains syntax-only
and includes the target in its cache key. No new bound operation kind is introduced.

## Native-only project inputs (development, 2026-10-09)

`RavenNeoClrNativeCoreReference` selects native-only metadata for a NeoCLR-format
project, with the same explicit Object/unit ownership as the direct native-core
command. It excludes the CLI bootstrap selection and bridge-specific ownership
settings; ordinary .NET project defaults are unchanged. Runtime seeds remain
execution inputs. See the [project contract](neoclr-cli-bridge.md#native-only-project-core-selection-2026-10-09)
for properties, failures, adapter ownership and validation limits.

## Synthesized method body services

The compilation provides the record clone name from the selected runtime
contract and resolves the comparer, hash and display members from the
compilation's references. Union formatting selects `Concat` overloads from
the configured string member provider, using both bound operands. This
preserves the distinction between primitive storage and member providers.

The body factory builds the original tree. The compilation caches that
tree by method identity and supplies the published original to the lowerer.
A separate cache holds lowered bodies. A request for an original body
does not force lowering.

## Missing synthesized string support (2026-10-09)

Generated union/record formatting requires a usable String.Concat overload.
If overload resolution fails during synthesized body construction, emission now
reports RAV1501 instead of choosing an arbitrary two-argument member or crashing.
The shared emission boundary recognizes only this explicit missing-member failure,
including the CLI emitter's method-context wrappers; unrelated failures still surface.
This applies to ordinary .NET and native targets and introduces no Runtime Contract
switch or bridge encoding. The target core must supply real string operations;
diagnosing a missing member does not provide an implementation.

## Native core value-type base identity (2026-10-09)

Native storage markers identify scalar types; System.ValueType is instead a nominal
base class. In native-only metadata mode, the selected core's top-level nongeneric
class System.ValueType now has SpecialType.System_ValueType, matching the existing
CLI core classification. Same-named types in other assemblies retain SpecialType.None.
No type-name fallback to a host core or new Runtime Contract setting is introduced.
Native structs and union carriers can therefore pass portable type planning. This
does not supply missing native core primitives or String methods.


### Native attribute metadata import (2026-10-10)

The existing native metadata selection now preserves custom attributes and enum/named
arguments on supported declaration kinds. Imported AttributeUsage data feeds the
ordinary binder's target and multiplicity checks; no extra runtime-contract switch
or .NET policy change is introduced. Malformed metadata is reported as RAVT003.
See [native attribute import](neoclr-cli-bridge.md#native-attribute-import-and-usage-policies-2026-10-10)
for the exact scope, bootstrap dependency, validation and remaining emission gaps.


### Native source attributes (2026-10-10)

Bound source annotations now emit through the native metadata adapter's explicit
custom-attribute capability. No Runtime Contract option changes. Ordinary .NET
binding remains the default, including the correction separating property attributes
from backing-field targets. See [source annotation emission](neoclr-cli-bridge.md#native-source-annotation-emission-2026-10-10)
for payload/target bounds, ownership, bootstrap/bundle provenance and validation.


### Attribute policy binding cycles (2026-10-10)

Source attribute binding now produces immutable bound entries before usage validation.
Usage lookup consumes that internal data, avoiding recursive GetAttributes calls for
self-describing AttributeUsageAttribute and mutually attributed classes. Public
GetAttributes still filters invalid applications and reports target/multiplicity
errors. Bound and validated caches are invalidated together with declarations. This
is a shared .NET compiler correction; no Runtime Contract option, target syntax or
emission encoding changes. Imported policies retain their existing metadata path.


### neoCLR source usage bootstrap (2026-10-10)

The neoCLR development source library now owns System.AttributeTargets and
System.AttributeUsageAttribute. Its bootstrap preparation removes the duplicate
CLI scaffolds and their type-level usage annotations; its ownership manifest checks
single ownership. No Runtime Contract option or ordinary .NET lookup changes.
This is a temporary metadata-only preparation step owned by neoCLR, replaced when
the primitive CLI core is removed. Full API reference declarations remain intact.
Raven 0f09c350a provides bound-data-before-policy validation, including self-described
AttributeUsage, with 24 focused .NET tests. The neoCLR usage consumer checks flags,
defaults and imported RAV0502 rejection with macOS native/interpreter execution;
Windows qualification is pending. External Attribute bases, inherited guest queries
and discovery remain open. See neoCLR docs/experiments/attribute-usage/README.md.


## Friend-assembly access (development)

[InternalsVisibleTo](friend-assemblies.md) is a shared source/CLI accessibility
rule, with no Runtime Contract setting. It retains .NET attribute emission and
private/protected/public-signature restrictions. Native metadata retention and
neoCLR import/runtime enforcement remain separate integration work; selecting a
native target does not implicitly grant access to internals.

### Extension indexers (2026-10-11)

Instance extension indexers are a shared language feature, not a target mapping.
They require no Runtime Contract setting. Binding exposes logical property/indexer
symbols; .NET emission uses static accessors with a leading receiver, and CLI
import reconstructs overloads from their full signatures. See
[extension indexers](../lang/spec/extensions.md#extension-indexers) for semantics,
metadata shape and the qualified target scope. Native targets must separately
support the static accessor calls and reconstruct equivalent symbols on import.

Validation: the focused extension/indexer regression selection passed 159 tests
on modern .NET, including source and metadata execution, operand evaluation order,
instance precedence, invalid writes, and semantic/operation symbol shape.

### Let-else bindings across suspension (2026-10-11)

The shared state-machine lowerer retains locals declared by a `let ... else` guard
across subsequent awaits. Such locals belong to the surrounding source scope;
the synthetic guard block must not truncate their lifetime. Current analysis
conservatively hoists these bindings, potentially adding private fields even when
liveness analysis could avoid them. Binding, semantic-model symbols, public metadata
and Runtime Contract configuration are unchanged. This corrects ordinary .NET
execution as well as native metadata emission. The focused .NET regression checks
both a suspended successful binding and the early-return failure path; existing
`if let` suspension behavior remains covered.


### Native runtime-async POC (2026-10-11)

The experimental native backend has an explicit emission-only contract selected by
`NeoClrEmitOptions.RuntimeAsyncHelperTypeName` (driver: `--runtime-async-poc`). It
requires the native async provider and a matching source-included Start/Wait/
Complete/Cancel helper. It does not enable CLR AsyncHelpers or change normal .NET
behavior. See [configuration, lowering and limits](neoclr-cli-bridge.md#raven-runtime-async-language-poc-2026-10-11).
Null retains the existing generated state-machine path; no project/default switch
is part of this experiment.

The native POC additionally accepts exact Wait mappings for reference awaiters,
including types independent of Task<T>. This does not generalize async method return
types or introduce a stable metadata interface. See the
[independent-operation boundary](neoclr-cli-bridge.md#independent-operation-await-mapping-2026-10-11).


### Retained async scope cleanup (2026-10-11)

RuntimeDisposalContract adds optional AllowAsyncScopeExitCleanup (default false).
This is an explicit backend capability: synchronous Dispose calls can use ordinary
scope-exit cleanup when the backend retains scopes across async suspension and routes
all normal/cancelled completion exits through that cleanup. It does not enable iterator
cleanup, DisposeAsync, exception capture or terminal-Fault unwinding. The native
`--runtime-async-poc` driver selects it; normal .NET/neoCLR compilation stays unchanged.
Native lowering rewrites cancellation to a return before the synchronous retained-body
LowerBlock pass expands use cleanup. See the native bridge qualification below.


Native project builds can select the same experiment through
RavenNeoClrRuntimeAsyncHelper, with RavenNeoClrAsyncLibrary required. The selection is
carried through project binding and emission; omission preserves default lowering.
See [project configuration](neoclr-cli-bridge.md#runtime-async-native-project-selection-2026-10-11).
### Alternative asynchronous iteration (2026-10-11)

`RuntimeIterationContract.Async` optionally selects a `RuntimeAsyncIterationContract`.
The iterable and iterator must be accessible single-parameter interfaces in the
parent contract's assembly. Acquisition is parameterless and returns the selected
iterator; advancement awaits to Boolean; `Current` returns the element type;
required asynchronous disposal awaits to void or unit. Member names are configurable.
Both synchronous and asynchronous lookup require exactly one selected
iterable instantiation with one element type. The element property and its
getter must both be accessible. Multiple paths to the same inherited async
disposal method count once. Distinct matching methods are ambiguous.
Malformed contracts report RAVT001 without falling back to a different protocol.
A null Async selection preserves .NET's IAsyncEnumerable/pattern rules.

This is an await-for consumption contract. It does not select generator synthesis,
change yield metadata, or imply native runtime suspension. It uses existing bound
async iteration and protected asynchronous cleanup. Semantic-model loop element
inference and sequence pattern lookup use the selected iterable definitions
through `SequenceTypeServices`. An unrelated type with a matching simple name
does not qualify for that shortcut. Syntax, operations and editor
grammar are unchanged. Parameterized acquisition/cancellation-token injection is
not yet part of this alternative contract; sources may carry their cancellation
policy. The ordinary .NET token protocol remains unchanged.

Regression tests execute a hand-authored alternative iterator with pending advancement
and disposal, including completion, break, return and cancellation, and validate
malformed declarations. These tests run on .NET 11, not the native neoCLR backend.

Labelled await-for loops preserve their source label on the generated advancement
loop, inside the disposal scope. Labelled break therefore reaches awaited cleanup;
labelled continue advances without disposing. This general lowering fix also applies
to .NET, independent of RuntimeIterationContract selection.

The native retained-body POC now consumes selected async iterables using runtime
waits and explicit lexical cleanup; see the native bridge's retained-body asynchronous
iteration section. General labelled-loop preservation is carried from Raven main
`4972d9def`. No default lowering or generator synthesis contract changes.


### Generic readonly constructor initialization (2026-10-12)

Explicit `self.Member = value` in a generic constructor now resolves a substituted
property to its source definition when selecting writable initialization storage.
This applies to readonly stored members and getter-only auto-properties; computed
getters, writes outside constructors and writes through another instance remain
rejected. Receiver binding still exposes the constructed member. Emission uses the
existing source backing field in the constructor's generic scope; no new metadata,
Runtime Contract option, syntax or editor behavior is introduced.

This general fix was found by neoCLR's generic async consumer and implemented on
Raven main first. Focused binding and .NET execution tests cover integer/reference
values and rejected writes. Carrying it to the native compiler line requires its
own native consumer validation; main is not merged with that line.

### Expression-position async returns (2026-10-12)

Async lowering routes return expressions (for example, an early return in a match
arm assigned to a local) through the same completion and scope-exit path as return
statements. Task results are published by the selected builder and MoveNext returns
without a value. This makes the shared lowered representation usable by portable
backends while preserving the .NET emitter's existing behavior. Runtime Contract
configuration, public semantic types and metadata signatures are unchanged.
Validation: AsyncReturnExpressionTests covers selected/fallthrough arms with settled
and pending tasks; that group plus AsyncPatternReceiverCodeGenTests passes five
.NET execution cases. Native backend qualification belongs to the neoCLR branch.

## Int64 literal-pattern emission correction (2026-10-12)

Ordinary .NET emission now widens an Int32 numeric literal when matching an Int64
subject (`value is 42`). Previously the emitter boxed each side at its original
width and Object.Equals incorrectly returned false for 42L. Comparison uses the
full Int64 width, so 4294967338L does not alias 42. This is a general emitter fix
developed on main, with no new Runtime Contract switch or semantic-model shape.
Modern .NET execution tests cover the match, negative mismatch and equal-low-bits
mismatch; .NET Framework/NanoFramework execution is not independently qualified.
The native branch carries this fix deliberately alongside its separate portable
lowering correction; there is no new temporary CLI encoding.

## Async signature declaration and forward references

Namespace function signature skeletons can temporarily fail to resolve a generic
return argument declared in another source file. An unresolved skeleton is not an
invalid async contract: final signature binding owns resolution and diagnostics.
Resolved non-task return types still report RAV2704; unknown types still report
normal binding diagnostics. No Runtime Contract setting or emitted metadata changes.

This matters for targets without a non-generic Task fallback (including the native
neoCLR bridge), where `Task<Result<unit, MappingError>>` previously left a spurious
RAV2704 after `MappingError` became available. Ordinary .NET Task semantics remain
unchanged. Focused coverage checks forward union results in both source orders and
unresolved return-type diagnostics; native integration separately compiles the
reduced example and the JSON roundtrip sample.


## .NET generator dispatch

The expression and statement generators share a `Generator` base. A scope
delegates local and exception-region lookups to its parent. The root
supplies the method body and its IL builder. Conversion dispatch normalizes
imported nullable types before identity checks and handles enum numeric
conversions before resolving runtime types. The latter keeps target-only
enums usable without loading their assemblies into the compiler process.

The .NET emitter caches only framework members for the unexpected return
from a `never` method and decimal range addition. Signed 32-bit and 64-bit
ranges check for overflow before incrementing, including a step equal to
the minimum signed value. Portable neoCLR lowering retains its own range
implementation.

## .NET for-loop emission

`ForLoopEmission` shares iteration-variable conversion and capture storage
across indexed arrays, spans, ranges and enumerators. Arrays load values
or references directly. Span indexers return an address and require a
load of the element type. Enumerator acquisition precedes the protected
region, so a failed acquisition never tries to dispose an uninitialized
enumerator. Disposal continues to follow the selected runtime contract.

Range statements evaluate start, end and step once in source order.
Collection and dictionary comprehensions use the same endpoint evaluation
and comparison logic with a known positive unit step. A filter that
rejects the inclusive maximum still reaches the endpoint check before
incrementing. The .NET emitter caches decimal comparison and zero members.
Portable range lowering remains independent of these .NET member lookups.

## .NET variable and indirect access

`VariableAccessEmission` uses the parameter builder position for both reads
and address requests. Instance methods reserve argument zero for the receiver.
For a by-reference parameter, an address request forwards the managed pointer
and a value read loads through it. Captured variables use the closure field
and its owner for both operations. Constructors use their original receiver
when initializing readonly storage.

`IndirectAccessEmission` selects loads and stores using the element type and
the configured character representation. Generic parameters retain their
runtime type when reading and writing through a managed pointer.

## .NET statement dispatch and local initialization

`StatementGenerator` emits the sequence point before dispatching each bound
statement. Protected regions share the method return label. A catch filter
checks the incoming object against `System.Exception` before evaluating the
guard. Only a pattern needs a temporary for reloading the exception. The
filter and handler share storage for the bound catch variable.

For a local represented by `Nullable<T>`, a null initializer clears the
destination, an existing nullable value copies directly and a present
underlying value constructs the wrapper on the evaluation stack. This
also applies when `T` is a struct-constrained generic parameter. Submission
storage is updated after initialization. These are CLI emission choices
and do not require native neoCLR catch support.

## .NET statement values and exits

`StatementValueEmission` handles explicit returns, throws and discarded
expressions. It also handles the value already evaluated by a throw
expression. Direct locals can be reloaded across cleanup. Captured or
previously spilled values require a separate temporary. Protected exits
store the result before transferring to the method's return label.

The default .NET disposal contract uses exception-safe cleanup. A throw
preserves the original exception object and evaluates its operand once
before disposing resources in reverse acquisition order. A bare rethrow
preserves the active exception. A profile that disables exception handling
only promises cleanup on ordinary scope exits.

For a synthesized async `MoveNext`, the runtime symbol resolver supplies
the state and builder fields, including fields on constructed generic
owners. The builder receives the saved value after cleanup. This is a
.NET emission detail and does not change portable async lowering.

## .NET statement branches

`StatementBranchEmission` registers forward labels before emitting nested
blocks. Each label on a loop identifies the same pair of destinations for
`break` and `continue`. A transfer disposes the scopes it exits and uses
`leave` when crossing a protected region, so the runtime executes the
intervening `finally` handlers. Async protected-region exits also require
`leave`. A conditional jump skips both cleanup and transfer on fallthrough.

This is the .NET implementation of control flow. Portable lowering uses
`LinearStatementLowering` for labels and branches and does not depend on
Reflection.Emit or the .NET protected-region representation.

## .NET union conversion emission

Shared binding selects the factory or constructor. For conversions that
reach the .NET emitter, `UnionConversionEmission` uses that selection
before falling back to runtime lookup. An `in` factory parameter receives
the address of a temporary. Widening and explicit extraction use the
same public Boolean `TryGetValue(out T)` contract as the classifier.
Widening preserves an inactive default. Failed explicit extraction throws
`InvalidCastException`.

When an object can represent a boxed carrier or one of its payloads, the
.NET emitter checks the runtime type once and compares it with each
eligible type by exact identity. For example, a boxed `short` does not
match an `int` payload. This dispatch belongs to the .NET representation.
Native neoCLR structural union storage and portable lowering are unchanged.

## Ad-hoc error union propagation (2026-10-13)

An error alternative can propagate from `Result<T, E>` into
`Result<U, E | F>` through the existing union conversion. No new Runtime Contract
setting is required. The semantic model retains the declared union carrier and
classifies the error conversion as an implicit union injection; unrelated errors
remain diagnostics. Shared lowering now visits conversions it synthesizes for
propagation residuals (including the existing exception-capture path), so portable
backends receive the ordinary carrier constructor rather than an unlowered union
conversion. Ordinary .NET behavior remains unchanged.

The .NET 11 regression exercises success, both independent reference-type error
alternatives and early return; a negative check rejects an unrelated error.
neoCLR additionally qualifies separately imported value-type errors with native
metadata and its own runtime. Modern .NET evidence does not qualify .NET Framework
or NanoFramework. See the [language guidance](../lang/spec/async-and-error-propagation.md#combining-error-types-with-an-ad-hoc-union).


### Inline union type arguments (2026-10-13)

Expression-side type binding now delegates UnionTypeSyntax to ordinary type binding,
just as declaration-side binding already did. Generic constructor calls and explicit
generic method calls can use ad-hoc unions directly, including nested Result types.
No Runtime Contract flag or metadata encoding changes. Regression execution constructs
direct and nested generic values and invokes a generic method with both error
alternatives. The fix belongs on main and is carried separately to the neoCLR line.

## Experimental semantic intersections (2026-10-14)

The isolated `codex/neoclr-union-intersection` branch adds compiler-created
intersection symbols, reference conversion queries and source generic-constraint
conjunctions. An explicit `ReadExperimentalIntersectionAssembly` host API now
admits native intersection signatures for semantic inspection. There is no Runtime
Contract setting or value-storage emission enablement. References containing
compound callables cause NEOMETA001 by default, even after nominal-supertype
normalization. The host-only `NeoClrEmitOptions.AllowExperimentalIntersectionCalls`
option admits native JSON call forwarding while preserving original descriptors;
PE/#Neo and general authored storage stay gated. This is an explicit native backend
capability, not a Runtime Contract flag or a project/CLI default. Ordinary .NET union carriers
remain unchanged. See [the API contract and limitations](intersection-types.md)
and [the neoCLR handoff](neoclr-cli-bridge.md).

### Native tuple binding without nominal carriers — 2026-10-14

The explicit neoCLR Runtime Contract now offers
`MetadataImportOptions.UseStructuralTuples` (default false) and immutable
`WithStructuralTuples(bool enabled = true)`. With this option, tuple syntax and
native tuple imports produce structural symbols directly; they never look up or
construct System.Tuple. Native tuple emission now requires both this binding option
and `NeoClrEmitOptions.AllowExperimentalTuples`. Existing experimental hosts must
add `WithStructuralTuples()` to their metadata import options. Non-neoCLR targets
reject this option; CLI emission rejects the structural profile before output.
There is no project/catalog switch yet. Ordinary .NET and the legacy CLI bridge
keep their existing nominal tuple representation.

The native symbol has TypeKind.Tuple, no UnderlyingTupleType, assembly ownership,
metadata declaration name, constructors, inherited nominal members or interfaces.
Ordered TupleElements carry native names; ItemN aliases remain available for source
access. TypeArguments is empty: elements are not generic carrier arguments. Tuple
identity/hash uses ordered recursive element types, ignores names, and remains
distinct from nominal tuples. Substitution preserves the native shape and names.
Semantic lookup/display uses these fields directly; no syntax or TextMate change
is needed. This is the semantic counterpart of the existing native signature API,
not a new CLI transport.

Compared with .NET ValueTuple, the benefit is no arity-specific declaration or
attribute-name dependency. The cost is a dedicated structural symbol and explicit
identity/substitution handling. Native mutation requires a mutable local root;
immutable let roots and nonlocal roots reject before output. A general review of
value-type field writes through immutable bindings belongs on Raven main; this
slice enforces the native writeback boundary without changing .NET policy.

Validation covers carrier-free factory construction with no references, positional
identity/hash (including nested/repeated types), type-parameter substitution, member
names/display, target rejection, CLI rejection, source/import symbols, and separate
interpreter consumers. A nine-element tuple executes and mutates without any
System.Tuple`9 declaration; it returns 42. Nested mutation/copy and imported tuple
consumers also return 42 using `tuple-names-libraries-v2`. Focused ordinary .NET
tuple tests retain the existing carrier behavior.

This removes Raven's nominal backing dependency for the native structural profile.
It does not delete the old tuple declarations from the runtime library or CLI
bootstrap: those remain for existing bridge consumers pending bundle migration.
Open-element emission, nonlocal mutation, managed element addresses and broader
backend support remain separate work.

## Unified native readers (2026-10-15)

Native metadata references and catalogs now read nominal, union, intersection and
tuple signatures together. Use `NeoClrMetadataReference.ReadAssembly(image,
bootstrap, resolver)` and `NeoClrReferenceCatalog.Read` / `ReadNative` without
composition/tuple flags. The separate experimental readers have been removed.
External intersection bounds still require exact selected dependency snapshots and
explicit nominal conformance; missing/ineligible dependencies reject. This changes
host API configuration, not structural identity or native signature encoding. CLI
projection remains unsupported for structural compositions and tuples.

Source tuple/import/mutation, source union/intersection, wrapper call and external
structural constraint probes pass with these defaults against carrier-free libraries.

## Checked expression lowering (development, 2026-10-16)

Checked expressions require no Runtime Contract switch. The contextual keywords
`checked` and `unchecked` introduce a parenthesized expression node whose keyword
preserves the chosen context. Semantic operations expose the wrapper through
`ParenthesizedOperation` and built-in arithmetic through `BinaryOperation.IsChecked`.
Binding derives context lexically and stops at nested function boundaries.

On .NET, checked integer binary addition/subtraction/multiplication emit the
standard signed or unsigned overflow-checking instructions. User-defined checked
binary arithmetic selects standard `op_Checked*` methods, falling back to ordinary
methods only when no checked candidate is applicable, not on ambiguity. Calls use
normal metadata signatures. There is no alternate carrier representation.

RAV0373 rejects currently unimplemented checked nullable/pointer conversions,
nullable/pointer mutations and lifted/pointer arithmetic. Broader constant-expression
coverage remains follow-up work. For checked binary expression trees see the
December update above. `CheckedExpressionTests` exercises overflow,
nested contexts, overload selection and rejection behavior; native qualification
belongs to the separately validated neoCLR compiler line. Main validation passes
73 focused checked-declaration/expression, ordinary operator, parser and operation
contract tests plus a standalone .NET 11 consumer returning 42. The syntax-generator
build also passes.


Checked unary negation uses an explicit internal operator identity so that lowering
cannot silently discard checking. .NET evaluates the operand once before
multiplying by negative one with checked signed arithmetic at the result width.
This leaves the stack empty for early returns inside the operand and still
throws on the minimum signed value. The
public `UnaryOperation.IsChecked` reports built-in integer checking and defaults
to false for other unary operation implementations. Source/imported unary overload
lookup uses standard `op_CheckedUnaryNegation` with ordinary fallback only when no
checked candidate applies. No Runtime Contract flag or metadata signature change
is needed. Expression-tree lowering unwraps parenthesized expressions and maps checked unary
negation to the standard .NET `Expression.NegateChecked` factory. A compiled tree
preserves both normal results and overflow; checked binary tree lowering remains
a separate gap.

Unary follow-up validation: 73 checked/ordinary operator and expression-tree tests
pass on .NET 11, including imported selection, minimum-value overflow, negative
zero, small-integer promotion and compiled expression-tree behavior. No syntax or
editor token changes are needed.


### Checked conversions

Checked cast binding retains context on BoundConversionExpression through lowering
and exposes ConversionOperation.IsChecked. .NET numeric emission uses conv.ovf
instructions with source signedness. The .NET emitter resolves enum conversions
through their underlying primitive types. Decimal conversions use the host's
`System.Decimal` operators, indexed once by both parameter and return type.
Only those host methods are cached. Emitted assemblies and compilation symbols
are never keys in this table.

Checked explicit user-defined operators replace their matching ordinary declarations
in the candidate set; ordinary unpaired and implicit conversions remain eligible.
This context-specific classification does not reuse the unchecked conversion cache.
No Runtime Contract switch is added. Built-in conversion expression trees use
ConvertChecked; checked user-defined conversion trees and nullable/pointer checked
casts remain diagnosed. Native neoCLR emission requires separate validation.

Validation: 106 focused checked conversion/operator tests and the 421-test
overload-resolution suite pass on .NET 11. A standalone shared consumer returns 42.

### Checked mutation

Compound assignment and increment/decrement retain lexical checked context on the
existing binary/conversion nodes and select standard checked operator metadata
names. No Runtime Contract setting or metadata format change is required. Location
temporaries preserve receiver/index evaluation and value-storage addresses; the
store follows arithmetic/conversion so built-in overflow prevents write-back.
Parenthesized/checked wrappers preserve discarded-expression emission context.
Nullable/pointer checked mutation and mutation expression trees remain gaps.
`CheckedMutationTests` covers overflow, storage, overload selection and evaluation
order; native execution is qualified on the neoCLR compiler line separately.

Validation: 159 focused mutation/conversion/operator tests, the 421-test overload-resolution
suite and the shared .NET 11 consumer (exit 42) pass.

### Checked statement blocks

CheckedStatementSyntax retains the keyword and ordinary BlockStatementSyntax.
Binding reuses block scope and emits an ordinary bound block; checked context is
resolved lexically on its contained arithmetic/conversions. Control-flow analysis
visits the body, including terminal returns. No new bound operation, metadata,
Runtime Contract switch or backend instruction is required. Existing keyword
highlighting applies. Nested functions do not inherit the outer context.

Validation: generator build and 71 focused block/expression/mutation tests pass on
.NET 11. Native execution is qualified separately on codex/neoclr.

### Constant numeric evaluation

BoundNumericConstantEvaluator interprets resolved built-in numeric nodes for
fixed-width addition/subtraction/multiplication, negation and conversions. It uses
arbitrary-precision intermediate integer values, then applies result-width bounds
or explicit unchecked wrapping. Lexical context is read from the semantic model's
bound-to-syntax mapping; the default constant context is checked. RAV0374 diagnoses
overflow before emission without replacing the bound operation or executing user
code. Const locals/fields consume the same typed evaluator. Existing syntax-only
constant forms remain a fallback; completed .NET parameter defaults use the typed evaluator.

No Runtime Contract, runtime metadata or opcode change is required. This corrects
previously accepted overflowing constant expressions: wrap them explicitly in
unchecked only when truncation is intended. This does not enable the parked
structural work or expand native primitive admission.

Validation: generator build, 175 focused constant/checked-context tests, the
421-test overload-resolution suite and the shared .NET consumer (exit 42) pass.

The typed evaluator also supports division/remainder and integral bitwise/complement
and shifts. Shift counts use .NET's 5/6-bit mask and discard shifted-out bits even in
checked contexts. RAV0375 rejects integer/decimal constant zero divisors; floating
division follows IEEE behavior. No Runtime Contract or emitted metadata changes.
Validation: 80 focused constant-binding/conversion tests pass.

Shared constant evaluation uses the underlying integer type for built-in
conversions to enums. The parameter retains its enum type. On .NET the
metadata constant uses the underlying integer width, including for unnamed
values. Cached arithmetic errors retain their cause so rebinding a default
does not add RAV0318 to RAV0374 or RAV0375. Public symbol lookup continues
to report no candidate failure for arithmetic errors. This requires no new
runtime contract or neoCLR bridge encoding.

Parameter-default completion now uses a scoped BlockBinder and the same typed
evaluator; syntax-only skeleton declarations remain provisional until completion.
Existing Optional.None/enum/default special forms retain their handling. Unsupported
nonconstant defaults retain the existing parameter diagnostic; arithmetic faults
retain RAV0374/RAV0375. No Runtime Contract change; CLI parameter constants retain
their standard encoding. Focused default and constant tests validate invocation and
reflected defaults.
Validation: 77 focused constant/default tests and 421 overload-resolution tests pass.

Lowering materializes evaluated built-in numeric binary constants after binding.
This preserves semantic operation queries while making unchecked constant minimum/-1
division wrap and minimum%-1 evaluate to zero without a runtime division fault.
User-defined operators and nonconstant operations retain their execution paths.
Validation: 150 focused constant, checked-arithmetic/conversion/mutation and operation
tests pass. No Runtime Contract or metadata change.

Qualified static mutations do not evaluate a type-name receiver. This shared binding rule applies to checked compound assignments without a Runtime Contract switch.

## Native-only project contracts and completion (2026-10-17)

Native-only projects now preserve an explicitly selected `RavenTypeOfAssemblyName`,
`RavenTypeOfInfoType` and `RavenTypeOfContextType` mapping. Previously the native
project provider unconditionally removed it. Clearing all three properties still
disables the mapping; omitting them keeps the reduced core mode without reflection.
Missing configured declarations produce normal contract diagnostics, without a CLI
reflection fallback. This is target-specific; normal .NET behavior is unchanged.

The native-core project probe validates native references only, compilation and
emission, namespace completion without host Action/Func types, explicit mapping
retention/clearing and rejection of missing contract declarations. The language-server
completion probe in neoCLR confirms the same namespace results. This does not make
the production System.Runtime bundle native-core independent: that artifact still
references NeoCLR.CoreProbe. Replace production core construction and its runtime
service contracts before switching the installed SDK; do not hide transport symbols
in completion as a substitute. Structural work remains parked.

Native core identity follow-through: selecting `RavenNeoClrNativeCoreReference`
now derives metadata/emission core identity from that artifact when
`RavenMetadataCoreAssemblyName` is omitted. An explicitly different metadata or
target core identity still rejects. The retained CLI path keeps its preset identity
validation. Native project tests cover inferred identity through diagnostics and
emission as well as the existing explicit mismatch checks.


## Native explicit instance methods — 2026-10-20

Native Raven emission now admits explicit interface methods on nongeneric classes,
including borrowed Slice parameters and same-named public async/private sync methods.
The compiler preserves private qualified implementation names and emits explicit
interface mappings; they are not public class virtual slots. Ordinary .NET behavior
and Runtime Contract configuration are unchanged. This is a native emitter change,
not a new CLI encoding. The temporary CLI bridge retains its previously documented
subset and is not used by the new stream fixture.

Generic owner classes, generic explicit methods and value-type explicit method bodies
remain outside this admission slice. Existing explicit property paths are unchanged.
The native emitter owns admission and mapping, while neoCLR owns interface dispatch
and borrowed lifetime validation. A focused compiler probe checks metadata mappings,
private visibility and rejected ordinary lookup; the neoCLR synchronous stream
consumer covers execution with the matching compiler/library bundle.

## Native record equality identity — 2026-10-20

The selected target runtime contract now provides record self-equality identity:
System.IEquatable<T> for .NET and the existing System.EquatableTo<T> for neoCLR.
Normal binding synthesizes that interface for native records; native
emission uses the generated typed Equals body and ordinary interface metadata.
The historical RavenRecordEquatableType project properties above are not new
configuration inputs; this change uses the established target selection instead.
Generic equality now uses the existing native typeof contract and TypeInfo.AssignableTo
to select the declared component equality policy, with Object hashing and null handling.
The temporary generic-interface capability exclusion is removed. This path currently
allocates boxes and type descriptors; generic formatting and several component adapters
remain gaps. Ordinary .NET generic records keep IEquatable<T>. Unsupported native component bodies
reject instead of silently exporting storage-only records. See the corresponding
section of [the neoCLR bridge](neoclr-cli-bridge.md) and neoCLR's
`docs/experiments/record-auto-interfaces` for qualification and API compatibility.


The subsequent descriptor-free policy optimization prefers the selected core's
`System.Runtime.CompilerServices.RuntimeHelpers.IsAssignable<TSource,TTarget>()`.
The compiler verifies core ownership and signature; older cores retain the typeof
fallback. The source core owns the exact internal TypeHandle<T> token helper through
its existing RuntimeTypeHandle primitive mapping. No configuration input or .NET
behavior changes. Value boxing remains; see the descriptor-free checkpoint in the
neoCLR bridge for ownership, validation and replacement work.


### Unmanaged pointer default values (2026-10-22)

Explicit `default(*T)` and target-typed pointer `default` retain the pointer type in
binding and semantic queries. Pointers are neither ordinary value types nor managed
reference types: a null native address does not require Raven nullable decoration.
Emission produces a native-sized zero, not a managed null reference. Ordinary
reference defaults retain their existing nullable behavior. No Runtime Contract
option, pointer signature, ownership rule or metadata encoding changes.

Focused regression coverage passes a default pointer through a void-pointer argument
and verifies the returned address is zero under .NET, for explicit int/void pointers
and target-typed defaults. Native target validation is recorded separately when the
shared repair is carried; this does not add native allocation or pinning support.

## Conditional diagnostics

[ConditionalAttribute support](conditional-methods.md) is shared compiler behavior,
not a target capability or Runtime Contract mapping. Caller parse symbols decide
omission; each target supplies its System.Diagnostics.ConditionalAttribute type.

Result case naming is shared across targets: see [Ok and Failure](result-case-names.md).
It does not change the propagation protocol or add a Runtime Contract switch.

See [Optional naming](optional-naming.md) for the shared platform type rename;
this does not add a Runtime Contract switch.

### Carrier unwrap-or-fail expressions

Postfix `!` on a propagation carrier binds to a single-evaluation block with an
output temporary, the carrier's success-extraction call, a failure guard, and the
output value. `GetTypeInfo` reports the output type, including in chained member
access; completion queries that semantic result. Existing postfix syntax and
TextMate operator highlighting cover the spelling without a new syntax kind.
The operation tree exposes the bound block and its extraction call.

The default .NET failure guard throws `InvalidOperationException`. No enclosing
carrier return type or residual conversion is needed. Nullable suppression retains
its existing behavior. Focused `CarrierUnwrapTests` cover success, failure,
evaluation count, member chaining, custom contracts, conventional unions and
completion; these are modern .NET checks, not .NET Framework qualification.

On the neoCLR line, the same synthesized guard carries the compiler-failure
marker. Native emission maps it to the existing terminal `Fail` instruction with
message `Carrier unwrap failed`; it does not allocate or throw a CLR exception.
Carrier recognition honors `RuntimePropagationContract` exactly, including the
selected assembly and interface, without adding an unwrap-specific contract.
See [the bridge record](neoclr-cli-bridge.md#carrier-unwrap-or-fail--2026-10-29).

Development 2026-10-29: the default terminal namespace function is now Panic,
matching neoCLR System.Panic. Migrate explicit failure function names from Fail
and rebuild matched bundles. This changes naming and recognition only; runtime
unwinding and thread/task semantics are unchanged.

### Explicit extension method container metadata (.NET only)

The CLI emitter marks containers of explicitly attributed extension methods with
`System.Runtime.CompilerServices.ExtensionAttribute`, as it does extension
declarations. The decision examines the complete type's members, including
partial declarations, and does not duplicate a source container attribute.
Ordinary methods do not receive extension attributes. This enables C# extension
lookup for the ported `SyntaxFacts.GetSyntaxTokenText` method while retaining its
static API. Metadata tests validate both automatic and explicit container markers;
shared C# compiler-port tests exercise static and extension invocation.

### Implicit Index access and captured locations

The shared binder resolves ordinary indexer overloads first. Its fallback uses
an accessible integer indexer, an instance integer `Length`/`Count` getter and
`System.Index.GetOffset(int)`. The runtime's existing Index constructor/factories (`FromStart`, `FromEnd`)
and GetOffset implementation retain responsibility for Index value semantics.
No new syntax, CLI flag, target default or runtime-contract option is introduced.

Bound indexer accesses retain their property symbol and authored semantic
operation while carrying compiler-owned location captures. Shared lowering
places those captures before reads or writes; mutation stabilization reuses
them across getter/RHS/setter evaluation. Address captures preserve struct
storage rather than copying it. Portable body lowering admits these internal
managed-reference locals only when `AllowsManagedReferences` permits them;
this does not broaden callable-signature admission or allow reference escape.

Editor highlighting needs no grammar change: the existing index and element
access syntax is reused. Semantic-model regression coverage checks the original
indexer symbol, element type and argument operation.

### Required-member CLI metadata

When the configured runtime supplies `RequiredMemberAttribute`, source types
that declare required fields or properties carry that marker along with their
members. This paired metadata contract lets C# consume required-member lists
without CS9037; it does not waive object-initializer obligations. Constructor
import recognizes the exact
`System.Diagnostics.CodeAnalysis.SetsRequiredMembersAttribute` identity.
Unrelated attributes do not satisfy required-member initialization.

Constructor binding checks the field and property symbol contracts across
the base chain. This includes substituted generic members and imported
CLI members. Only assignments in the current bound initializer count.
A child object's initializer is checked independently. Skip this scan
when the selected constructor promises to set all required members.

This is CLI metadata interoperability, not a new language feature. The shared
source-symbol implementation does not invent an attribute when a runtime omits
it. Native neoCLR imports currently report no SetsRequiredMembers contract;
round-tripping native required-member obligations is a separate existing gap,
not a permanent difference in the intended initialization semantics.


## Private runtime implementation scopes in .NET emission

Reflection-based emission can initially reference a host implementation assembly
such as `System.Private.Xml` or `System.Private.Xml.Linq`. Final metadata scope
normalization resolves these types through the compilation's selected framework
declarations, just as it already does for core-library facade types. Public
`XmlWriter`, `XmlReader` and `XDocument` signatures must be consumable with .NET
reference assemblies without adding private runtime assemblies to the consumer.
Scope changes must be persisted even when the image has no
`System.Private.CoreLib` reference and no separate assembly-identity mapping.
Normalization tracks actual scope replacements before choosing the unchanged-image
copy path; a resolver that makes no replacement preserves the input bytes.
Focused Cecil metadata fixtures validate both paths without loading the target
runtime. Types with no selected declaration retain their existing scope. This correction
belongs to .NET CLI emission; it does not add XML APIs or change native neoCLR
metadata semantics.


## Captured local-function parameters in CLI output

A static local function with captures has a leading hidden closure parameter in
its emitted CLI signature. `MethodGenerator` defines that metadata slot before
user-authored parameters, so parameter names, optional/default values, ref/out
attributes and argument loads/stores agree on their positions. Capture analysis
and the language-level function signature are unchanged. Observable .NET tests
cover multiple values, an omitted optional parameter, and ref/out updates.
Native portable code generation owns its own environment and parameter layout;
this correction does not change that contract.


## Synchronous iterator entry points

Both enumerable interfaces reset the iterator state and return the current
machine through the declared enumerator interface. The non-generic entry point
previously called through an open state-machine definition when a non-generic
iterator method belonged to a generic class. On .NET this could throw before
the first element. The two entry points now share a body builder in
`IteratorLowerer`. The fix preserves sequential re-enumeration and makes no
new guarantee about concurrent enumeration. Native neoCLR execution remains
unverified.

## Iterator callback storage in CLI output

Iterator lowering retains its original body and source-local-to-field mapping.
Nested lambda/local-function bodies are lowered independently, rather than having
their returns and locals rewritten as part of the enclosing iterator. During CLI
MoveNext emission, capture planning reuses the persistent closure mechanism used
by async methods. Captured iterator-local accesses and callbacks use the same
closure fields across resumptions, preserving callback mutations and reads after
`yield`. Source parameters are initialized from iterator parameter storage.

Focused .NET runtime tests cover immediate loop-variable captures, reads across
yield, parameter captures and callback mutations. This does not establish native
neoCLR closure execution or parity for all iterator/callback lifetime combinations.

The C# and Raven implementations of `StateMachineClosure` emit the persistent
closure and redirect hoisted local accesses. When there are no hoisted locals
to redirect, they keep the existing body and skip allocating a field map and
rewriter. The method body generator selects the async or iterator storage
mapping.

`MethodLocalEmission` uses the original method body to discover captures.
For ordinary methods it initializes a new closure at entry and reads existing
captures from the enclosing closure before falling back to arguments or
`self`. For state machines the source method owns the closure, while
`MoveNext` uses the persistent storage above. Nested scopes reuse existing
local slots. Only locals declared in source with non-generated names receive
debug names.

`ClosureStorage` resolves a captured field and its owning closure together.
Reads, writes and address loads reuse that owner. A missing owner on a
resolved field means the state machine itself holds the value. The shared
method closure takes precedence over an enclosing lambda frame or a hoisted
machine field. When initializing a machine closure, a mapped parameter
takes precedence over the receiver fallback for the name `self`.

On .NET, `HoistedLocalsCollector` follows nested lambdas but reads local
function captures from their method symbols. Compiler-generated iteration
temporaries stay outside the shared closure so each callback can retain its
own value. `LocalCollector` records locals in first-use order, including both
sides of logical patterns. A later pinned declaration updates the existing
entry without changing its position. Name hashes narrow the lookup, and
symbol equality distinguishes different declarations with the same name.


## Generator interop inference

Conditional inference accepts an abstract common base class when both branches
convert to it. Generic callback binding repeats ordinary-argument pre-inference
when callback shape filtering leaves one candidate; it does not merge unrelated
overload substitutions. Both corrections belong to shared binding.

Collection-builder binding retains its existing expanded factory candidates,
then considers a single `ReadOnlySpan<T>` parameter without requiring `params`.
Every element must convert to the target collection element type before packing
the span. Emission uses the existing bound collection/span path. No Runtime
Contract defaults, target selection, public semantic API or metadata encoding
changes. The compiler source is still C# in these areas; preserve the fixes when
porting it. Focused runtime validation covers modern .NET, not native neoCLR.

### Keyword macro lookahead during compiler porting

Keyword macro aliases require their bang to be adjacent. Shared parsing keeps
`if !condition` (including intervening comments) as a conditional, while
`if!(condition)` remains a macro invocation. This correction precedes target
selection and introduces no runtime mapping or CLI bridge. The parser has not
yet been translated to Raven; its future translation must retain this rule.
Language services consume this shared syntax tree. TextMate's lexical macro
heuristic is not authoritative for target validity or semantic classification.

### Captured field metadata (.NET only)

Display-class fields carry the captured type's nullable annotations,
tuple element names and fixed array lengths through the same metadata
emitter as ordinary fields. Initial and later captures use the same path.
A frame resolves lifted generic parameters against its own type arguments,
after the enclosing type arguments. This mapping belongs to the frame and
is active only while defining fields or emitting methods for that frame.
The native neoCLR capture representation is independent of these CLI attributes.

### Captured loop-variable initialization

CLI StatementGenerator initializes the shared capture field from each current
iteration value before entering the body. Array, span, range and enumerator paths
use the same store helper, so direct body reads and immediate callbacks observe
the current value rather than default/null. This does not change Runtime Contract
configuration or establish independent lifetime for callbacks retained across
iterations. Modern .NET runtime tests cover all four loop paths, non-generic
enumeration, and reference-type elements. StatementGenerator is not yet ported;
retain this correction when translating it to Raven.

### Nullable conditional targets

BindIfExpressionCore retains the complete contextual target type, including
nullable wrappers, when binding and converting branches. Both branches therefore
have a compatible result representation before emission. Previously a nullable
value target could be discarded, causing lost values or invalid CLI stack merges
in object initializers. This is shared binding, not a new Runtime Contract or
CLI-only conversion policy. The binder is not yet ported to Raven and its future
translation must carry the correction. Validation includes modern .NET execution
of nullable returns, locals, property initializers and TryParse/out-variable
branches; it does not establish native nullable-value support.


### Syntax-output stabilization: overrides, constraints and initializer arguments

Shared override lookup substitutes base-method type parameters into the overriding
method's context before comparing signatures. Explicit member lookup suppresses
overridden source definitions even when type-parameter names differ. Shared nominal
constraint checks erase reference-nullability annotations only, leaving nullable
value storage and explicit notnull checks intact. Constructor initializers now use
the ordinary candidate-aware argument binder, including collection target types,
while retaining the instance-access prohibition. These binder components are not
yet ported; their Raven translations must carry the fixes.

Covariant reference returns use the target-owned SupportsCovariantMethodReturns
contract. CLI capability discovery checks target reference metadata for
RuntimeFeature.CovariantReturnsOfClasses and a parameterless
PreserveBaseOverridesAttribute constructor. Shared conversion rules require an
implicit reference conversion and preserve return nullability guarantees. CLI
emission uses a new virtual slot with an explicit MethodImpl mapping and
PreserveBaseOverridesAttribute so later overrides dispatch through all inherited
slots. .NET Framework/NanoFramework/native execution is not established by the
modern .NET tests. Targets lacking the capability retain the override diagnostic.

GreenNode.GetSlot now explicitly returns GreenNode?, its generic constraint permits
nullable nodes, and raw slot/With arrays explicitly permit null children in both
source-output implementations and the C# runtime. These annotations describe
existing absent-child behavior; they do not change runtime array layout or equality.


### Reused expression-property accessors

Expression-bodied property rebinding retains the canonical getter symbol and
refreshes its static, virtual, override, sealed and abstract flags from the resolved
declaration, matching block-bodied accessor binding. Previously an early lookup
could create a nonvirtual getter that later acquired an overridden-method link but
kept stale flags. CLI emission then produced a nonvirtual accessor and loading a
concrete derived type failed because its abstract property remained unimplemented.

The fix belongs to shared property binding. It changes no public semantic API,
target default or runtime encoding; native lowering also consumes the corrected
source flags. The binder has not yet been ported to Raven. Shared C# tests exercise
both generator implementations, preserving getter identity across early semantic
queries, checking symbol shape and executing the generated hierarchy on .NET.


### Delegate accessibility after member discovery

Delegate member reuse no longer skips signature accessibility validation. Both
namespace-level and nested declaration completion validate the existing Invoke
return/parameter types into the current binder's diagnostic bag. The constructor
and Invoke symbols remain canonical; repeated semantic queries do not synthesize
replacement members or duplicate public diagnostics. Effective containing-type
accessibility still applies, so an internal container can expose an internal type
through its locally public delegate.

This restores required RAV0501 diagnostics without changing a public semantic API,
runtime metadata layout or target policy. The shared binder/semantic-model code is
not ported yet and must retain this correction in its Raven translation.


### Override lookup across partial source declarations

Method override validation ensures the matching base member signature is declared
before testing its return/parameter types and virtual flags. Partial bases may put
the method in a later syntax tree; treating an undiscovered method as absent could
clear its override flags and make a subsequent derived override fail depending on
query order. Completion uses the existing compiler-owned signature path and retains
canonical symbols. It does not eagerly bind method bodies or expose a new public API.

This is shared binding for both targets, with unchanged .NET defaults and unchanged
CLI/native override representation contracts. The generated Raven hierarchy executes
on modern .NET, and query-order/override tests cover partial generic bases. The
unported binder must retain this correction when translated.


### Nullable reference bounds in nominal relationship queries

SemanticFacts base/interface queries for type parameters unwrap nullable reference
annotations on their declared constraints. A bound such as `T : Node?` still
establishes the Node relationship needed for an explicit Node-to-T cast; a nullable
interface bound still establishes interface membership. Nullable value-type bounds
retain their distinct identity, and unrelated casts remain invalid. This extends
the nominal constraint-membership correction to relationship queries rather than
weakening assignment nullability or notnull constraints.

The correction is shared by .NET and neoCLR semantic analysis, with no new target
policy, runtime encoding or public API. The unported SemanticFacts implementation
must retain it when translated. Generated Raven red-node code exposed the gap in
its constrained generic child-cache helper; native runtime execution is not claimed.


### Generic arguments at CLI reference boundaries (.NET)

A class constraint restricts valid type arguments. Passing a value of type
`T` to an interface parameter still requires the CLI reference representation.
The .NET emitter boxes the parameter for reference conversions to concrete
reference types, preserving the original object for reference instantiations.
This applies to both ordinary arguments and extension receivers. Portable
lowering already handles type parameters explicitly for interface conversions
when the target supports boxing and reference conversion. No metadata image
format or constraint rules change.

### .NET emission without a PDB

When the caller omits the PDB stream, the method body generator skips entry,
statement and expression sequence points. It avoids cross-document syntax
searches and checksum generation used only for debugger mappings. With a
PDB stream, both Debug and Release retain the existing mapping rules.

### Invocation and block boundaries

Both parsers apply the same newline check to an initializer after an explicit
argument list as to one after a bare name. In statement position a new line
after a call ends the invocation. A following block retains its own scope
and effects. Header contexts still reserve the brace for the body.
This follows the existing grammar and requires no token or highlighting change.

### Indexed interface headers in document diagnostics

A document can refer to an interface declared in another syntax tree before
that tree's member signatures are complete. Indexed lookup resolves its base
list under the existing header reentrancy guard. Exact member lookup requests
the named property, event or method signatures from the inherited interfaces.
Conversions see the same interface hierarchy. This work stays within the
compiler and leaves unrelated documents unbound.

### Union payload field lookup

When resolving a union case, prefer its exact generated field name, including
underscores in the case name. If that field is absent, use the first ordinal
match ignoring legacy separators (`<`, `>`, `_`), then the first payload
field. This preserves the shared-storage fallback. No layout or metadata
format changes. Lookup scans the members once without allocating a normalized
string or a name-sized stack buffer for each field.

### User-defined conversions between annotated references

The shared conversion classifier preserves the selected operator and its
implicit or explicit direction between nullable references. It reports
`IsLifted == false`. The .NET emitter calls that operator for both null and
non-null inputs. The portable backend already selects a direct user call
when storage types and the target signature contract permit it. This does
not extend nullable support on native targets.

### Direct receivers in mutation binding

A field or property accessed directly through `self` already has a stable
receiver. The shared binder keeps that receiver intact when preparing
deconstruction stores. In a .NET constructor this lets the verifier recognize
writes to readonly fields. Other reference receivers and indices still need
their original evaluation order and single evaluation.

### Struct receivers in .NET closures

Both shared method closures and individual delegate closures store a struct
receiver by value. The incoming managed pointer is valid only for the call.
When an escaping lambda accesses a field through `self`, take the address
of the captured struct inside the closure. The lambda's own receiver is the
closure object. Reference receivers continue to preserve object identity.

### Generic null results in .NET emission

When a built-in conversion takes a null expression to a reference-constrained
type parameter, emit the default of that parameter. This preserves the stack
type at returns and conditional joins, including after null suppression.
Evaluate nonliteral expressions once before replacing the null result so
block effects survive. User-defined conversions retain their own behavior.

### Generic null patterns in CLI emission

Null tests on a generic type parameter use the CLI boxed representation before
comparison with null. References preserve their identity, ordinary values are
non-null, and an empty Nullable<T> boxes to null. This avoids assuming that every
non-reference-classified type parameter is a constructed Nullable<T>. Concrete
nullable-value and union null tests retain their existing paths. Focused runtime
coverage checks is-null and is-not-null with references, values, nullable values
and nullable reference constraints; generated red-node caching exposed the gap.


### Qualified source types during declaration binding

Qualified-expression lookup uses indexed source declarations when canonical
metadata-name lookup cannot answer during reentrant declaration binding. The
fallback stays within the named namespace and checks generic arity. It retains
canonical metadata/target-provider selection and completes only the requested
source declaration rather than forcing compilation-wide binding.

This fixes missing constructor delegation in generated multi-file syntax trees:
an initializer argument constructing a qualified source type could previously
be cached as an error while signatures were being declared. No constructor
syntax, runtime encoding or target default changes. This is shared binding and
therefore also applies to neoCLR; validation executes on modern .NET. The binder
is not yet translated and its Raven port must preserve this behavior.

Explicit constructor initializers bind once per semantic model after declaration
binders are available, rather than during reentrant member-signature registration.
Document diagnostics trigger this step before collecting body diagnostics;
constructor-initializer symbol queries first complete source declaration binding.
This preserves the existing lazy body-binding boundary while avoiding provisional
initializer errors against incomplete base hierarchies.

Initializer and delegation-cycle diagnostics belong to the semantic model's
declaration diagnostic bag, rather than a replaceable class binder. Invalid
initializers remain errors on repeated diagnostic and emit requests. Ownership is
isolated in SemanticModel.ConstructorInitializers.cs; no public cache-specific API
is added.


### Cold source extension discovery

SemanticModel.LookupApplicableExtensionMembers and binder extension lookup discover
source candidates through a per-namespace index of contributing syntax trees.
The index includes named/anonymous extension declarations and conservatively
includes attributed types/methods that may declare CLI-style extensions. Lookup
ensures member signatures for those candidate files before enumerating members;
it does not require callers to run GetDiagnostics or force compilation-wide
declaration completion. Ordinary unrelated type files are not candidates.

This restores methods, properties and indexers after adding an import tree to a
compilation, before diagnostics have populated the cloned source declarations.
Exact and prefix filters retain their existing semantics. The index is internal
to each compilation, and the public semantic API is unchanged. Source declarations
and lookup are shared across targets, with .NET remaining the default. The Raven port
covers container discovery and lookup result assembly. The C# binder still
owns receiver applicability and requests source signatures.
Modern .NET tests validate semantic results, indexer execution and incremental
binding limits; they do not establish native execution.

### Nullable wrapper member lookup (.NET)

`CliRuntimeContract.GetNullableValueMemberLookupType` supplies an optional runtime
lookup type for a member of a nullable value wrapper. The default returns no
mapping. `DotNetRuntimeContract` constructs `System.Nullable<T>` only for semantic
`NullableValueType` receivers and declared instance wrapper members. The shared
binder keeps the original receiver and ordinary contained-member diagnostics.
The nullable special type uses metadata name ``System.Nullable`1``, distinguishing
it from the non-generic helper. CLI call emission recognizes the semantic wrapper
and constructed runtime type as equivalent value receiver layouts.

Cold `GetSymbolInfo` queries use normal compiler binding; no language-service
cache API or syntax/highlighting change is needed. Runtime tests exercise present
and absent values, fallbacks and the `Value` exception on modern .NET. Target
contract tests do not demonstrate native neoCLR execution.


### Pattern storage across suspension (.NET)

The CLI emitter resolves both the field and its owner for a captured local.
Iterator and async state machine fields use the current state machine instance.
Closure fields use the enclosing closure selected for the symbol. Reads,
deconstruction, conditional initializers and other assignments all use that
same decision. This keeps pattern values available after suspension even when
the method contains no lambda. The syntax and extension discovery ports exposed
these cases during recursive enumeration.

## Field initializer lowering

CLI constructors lower the shared field-initialization plan before emitting it,
including backing fields for storage properties. Object-initializer assignments
must execute after object construction and before the object is stored. Emitting
the original bound creation alone loses these assignments. The portable constructor
path already lowers this plan. Constructor delegation and base-call placement
remain the responsibility of each constructor driver.

[Symbol display configuration](symbol-display.md) documents the value contract
shared by the C# and Raven implementations.


[Documentation comment values](documentation-comments.md) now use explicit
structural equality for their ordered tags in both compiler implementations.
This is a compiler API contract; it does not change target metadata or the
language's documentation-trivia grammar.


## Annotated generic value conversions (2026-11-03)

Conversion classification now respects AnnotatedUnderlyingType after generic
substitution. When unconstrained T? is instantiated with a value type, its
annotation does not introduce nullable value storage or a lifted conversion.
Both directions classify as implicit identity conversions. NullableValueType
substitutions retain nullable wrapping/unwrapping behavior.

The correction belongs to shared Compilation conversion classification, so it
also benefits union payloads, record equality comparers and other generic value
arguments. The CLI emitter no longer receives a spurious lifted conversion for
EqualityComparer<Optional<Profile>>. The portable signature contract already
erases these annotated wrappers; native execution of this new regression remains
unvalidated. No external runtime or target-owned encoding was changed.

The conversion cache distinguishes the nullable ABI projection of each endpoint
through [conversion query identity](#conversion-query-identity-2026-12-15). Semantic nullable-symbol equality alone cannot distinguish annotation-only
from Nullable<T> storage after substitution. The regression queries both shapes
in one compilation, proving that an earlier identity result does not contaminate
a later nullable wrapping/unwrapping query. Fourteen focused semantic and runtime
tests pass on modern .NET.


## Readonly value and generated-member metadata (2026-11-03)

Relevant C#-emitted metadata is part of the .NET compatibility contract even when
execution does not require the marker. Readonly record structs and union value
carriers/immutable cases now expose IsReadOnly on source symbols and emit
System.Runtime.CompilerServices.IsReadOnlyAttribute on their types. Union tag and
payload fields are InitOnly and are written during construction.

Mutable record structs mark generated non-mutating members individually. Auto
property getters, equality, hashing and positional deconstruction are readonly;
generated PrintMembers/ToString are readonly only when the getters they call are
readonly. Mutating computed getters therefore retain the same behavior and marker
shape as C#. Constructors, static methods and init accessors are not readonly
instance methods. Generated record/union methods carry CompilerGeneratedAttribute;
a generated method need not have an authored syntax reference to receive it.

PE method import recognizes the method's IsReadOnlyAttribute or a readonly
containing value type. A ref-readonly return modifier describes the returned
reference and does not make the instance receiver readonly. Attribute lookup uses
metadata names so metadata-only reflection contexts work correctly.

The shared source symbol properties and InitOnly field state also reach portable
target planning. These rules describe shallow value immutability. Attribute
encoding is CLI metadata; native targets may use native flags for the same semantic
contract. Native runtime execution has not been established by the .NET parity
checks. Source record syntax already parses readonly; no syntax model or token
changes are required, and existing grammar/highlighting recognizes the keyword.

Validation: 301 adjacent record/union/struct tests and ten focused .NET metadata
and runtime cases pass. The differential suite compares readonly/generated member
markers with Roslyn output, including side effects of a mutable computed getter.
Native execution, .NET Framework and NanoFramework are not covered by this run.

## Nullable metadata proxy signatures (port stabilization)

When emitting CLI references to imported methods, `System.Nullable<T>` belongs
to the target core library, independently of the assembly declaring `T`.
Assembly normalization visits complete replacement signatures, including return
and parameter types, generic arguments, fields and custom modifiers. These
references may not appear in Cecil's original metadata table. Their assembly
scopes must be retargeted and retained before unused references are removed.

`AssemblyReferenceNormalizer` owns this correction. It preserves ordinary C#/.NET
nullable call semantics and does not introduce syntax or change target defaults.
The existing imported `SyntaxToken` equality/inequality execution regressions
failed before this correction; all 76 operator and adjacent metadata/runtime
cases pass with it. Validation covers modern .NET only, not native neoCLR,
.NET Framework or NanoFramework.

When a generic source method belongs to a constructed generic type, the .NET
emitter resolves the original method builder first. It maps the builder to the
specific declaring type before applying the method arguments. For example,
`Picker<string>.Pick<string>` and `Picker<int>.Pick<string>` share a source
declaration and method arguments but require distinct owners. Reusing the
first constructed member could cause reflection over an unfinished type.
This is a CLI emission detail. Native neoCLR method resolution and the
metadata image format are unchanged.

Imported generic method references preserve the CLI signature of the method
definition. The .NET emitter writes primitive elements inside arrays and generic
arguments using their CLI element types. For example, an imported method returning
`int[]` records an array of `ELEMENT_TYPE_I4` in the member reference. The runtime
uses this distinction when resolving the method.

Assembly scope normalization follows named types inside return types, parameters,
modifiers and function pointers. Generic parameters inherit their scope from their
declaring method or type. The same rules apply when the CLI bridge emits references
for a retargeted compilation.

### Lambda invocation capture frames (2026-11-12)

The .NET emitter now allocates a distinct activation frame when nested functions
capture a lambda's own parameters or locals. It initializes captured parameters
from the invocation arguments and links the frame to the incoming lexical
environment. Explicitly registered lexical frames take precedence over fallback
capture-owner selection. Generic activation fields carry enclosing method type
parameters in the frame's type slots. This prevents default-valued parameter reads
in nested queries and keeps closures returned from different invocations independent.

Ownership is `MethodBodyGenerator`/`TypeGenerator`; no language syntax, Runtime
Contract setting, or public compiler API changes. This emitter has not yet been
ported to Raven; the C# bootstrap fix is required to compile the translated
common-type inference helper correctly. The separate neoCLR emitter uses its own
capture fields and `LoadCapture`/function binding path, not these CLI display-class
helpers; no native runtime execution or removal of its capture restrictions is
claimed here. Shared capture semantics remain the intended contract.

Validation: 30 adjacent tests passed before changes; four reduced runtime cases
failed before the fix. Afterward, 90 closure/local-function cases and a separate
12-case lambda/iterator run passed on modern .NET, including five new parameter,
generic-parameter, enclosing-capture and mutable-local execution regressions.

### Attribute bitwise constant storage

Attribute constant extraction folds AND, OR and XOR while preserving the declared
Boolean or integral storage type. Enum constants retain their enum symbol and
use its underlying storage width; UInt64 high-bit values must not pass through a
checked Int64 conversion. This representation is shared before target metadata
encoding, including the neoCLR CLI bridge. Both maintained implementations use
the same rule; validation does not imply native neoCLR execution.

### Value collections in list patterns

CLI emission adapts value-type collections to their selected count/indexer access
contract: interface dispatch receives a boxed value; members declared directly on
a struct receive an address to that value. A whole-pattern capture retains the
original collection type and value. These representation choices do not change
list-pattern matching semantics. Runtime tests cover modern .NET; native neoCLR
execution is not implied.


### Readonly receivers and ref indexer returns

Assignment through an imported ref indexer uses the getter's return-value
`System.Runtime.CompilerServices.IsReadOnlyAttribute` to determine whether the
reference is readonly. `MethodSymbol.IsReadOnly` describes the receiver and must
not prohibit writes through an independently writable returned reference. This
also removes the previous hard-coded `System.ReadOnlySpan` recognition. Existing
`GetReturnTypeAttributes` metadata is used; no public API or syntax changes.

This shared binder correction was found while porting attribute-usage formatting
that writes through `Span<char>`. The binder is not yet translated to Raven; the
ported source is compiled with the corrected bootstrap compiler. Tests exercise
actual writes through array-backed and stackallocated spans and a custom readonly
struct, plus rejection of readonly returns on both `ReadOnlySpan` and a custom
class. Modern .NET execution does not establish native neoCLR execution.


### Source member attributes and visitor dispatch

Source fields and properties invalidate their augmented attribute caches when
source declarations, required-member state or field associations change. Deferred
source-core attributes must not populate those caches before declarations complete.
The base source symbol owns the invalidation hook; consumers continue using ordinary
GetAttributes queries. DebuggerBrowsableState constructor arguments are enum typed
constants, preserving their type through metadata encoding. Source events dispatch
to VisitEvent in both visitor forms. These contracts are shared by the maintained
C# and Raven implementations; no new target policy or public API is introduced.


### Type-parameter function-contract member lookup

Source type parameters query compilation-owned declaration services for synthetic
function-contract members. Compilation retains the target runtime-contract lookup
and identity-keyed member cache. Detached parameters return an empty member set.
The C# and Raven source classes share this boundary, preserving .NET defaults and
neoCLR structural-function policy without embedding target checks in symbols.
This is an internal porting boundary, with no public semantic API or syntax change.


### Source-first namespace type selection

The internal SourceNamedTypeIdentity marker identifies named source declarations
for lookup preference. Exactly one source candidate wins among otherwise ambiguous
candidates of the selected arity. This replaces a concrete class dependency and
keeps lookup behavior shared during porting; it does not infer source origin from
locations or change target policy. Module namespace projection still requires
identity with the requested containing module after qualified traversal.


### Source container service boundary

Source assemblies, modules and namespaces use `SourceContainerServices` for
declaration completion, namespace lookup suppression, optimization settings,
operator types and referenced metadata lookup. Both source containers and
reflection imports read `CliRuntimeContract.UsesModuleDeclarations`. The
default .NET policy treats ordinary namespaces as namespaces. The neoCLR
contract treats them as modules. Explicit module syntax retains its own
declaration identity.

The C# and Raven compilation adapters also provide source attribute binding
and declaration lookup. The C# `SourceAssemblySymbol.Compilation` partial
preserves the original constructor and compilation property for bootstrap
consumers. Raven container logic uses the service contract.

For structural functions, each compilation reuses a successfully resolved
inspection member for the same owner symbol. Runtime metadata resolution
happens outside the cache lock because it can reenter declaration binding.
A missing contract is retried on later queries.

The referenced lookup adapter preserves the current PE-assembly-only search and
its existing metadata-name argument. This is a temporary integration limitation,
not a claim that native assemblies cannot provide equivalent lookup. .NET remains
the default; module declaration syntax is also recognized directly from syntax.


### Arrow-body assignment results

Compiler-generated block expressions in arrow bodies undergo the same return-type
conversion check as ordinary expressions. Only a source block body is flattened
into method statements. Assignments, including ??=, retain Raven's unit result and
cannot satisfy a value-returning getter or method. The correction is in shared
method binding before target lowering; runtime validation here executes modern
.NET, not native neoCLR.


### Substituted parameter constraint facts

A substituted named-type parameter derives known reference-type classification
from its substituted constraints through TypeParameterFacts. Interface closure
caches accept arbitrary result counts; builders use ToImmutable when capacity
is not fixed to the final count. These are shared semantic-symbol contracts in
both C# and Raven, independent of runtime encoding.


### Constructed types and source declaration facts

Constructed types consume SourceNamedTypeIdentity for extension receiver/owner
facts and mutable member shape. Ordinary source named declarations have a stable
member shape after completion; source unions and union cases explicitly retain
mutable member shape. Declaration completion is read through the owning assembly's
SourceDeclarationServiceProvider rather than its concrete Compilation property.
These internal contracts preserve cache eligibility and extension-owner generic
argument handling while removing concrete source-class dependencies from generic
substitution. They apply equally to the shared .NET and neoCLR semantic model.

### Source-type projection ownership during the compiler port

Source-type special classification and configured source-owned vector shape
resolution now enter through SourceTypeDeclarationServices. Their implementation
in Compilation.SourceTypes retains the existing source-core, selected object-root
and neoCLR async-owner checks and rank-one array-shape validation. The symbol
layer consumes results and declaration readiness; it does not inspect target
options. This is an ownership refactor, not new runtime capability or a change
to the default .NET target.

### State-machine policy access during the compiler port

Synthesized async and iterator types obtain configured heap allocation and async
exception capture through StateMachineServices. Compilation forwards its existing
options and canonical type factories; target defaults and runtime encodings are
unchanged. This shared ownership refactor does not add native neoCLR capability
or alter the default .NET target. Validation covers modern .NET synthesis and
runtime behavior; it does not establish native neoCLR execution.

### Source-method runtime policy and capture publication

SourceMethodDeclarationServices exposes terminal-call classification to source
methods. Compilation continues to evaluate RuntimeFailureContract against its
existing selected target/options; this does not enable terminal runtime calls
on the default .NET target or change neoCLR configuration. Attribute lookup uses
the existing source declaration contract.

The C# and Raven method implementations publish immutable local-function capture
snapshots through Volatile.Read/Write. This preserves the former C# volatile
field's acquire/release behavior without requiring a Raven volatile keyword.
The field remains private; its CLI volatile modifier is replaced by explicit
operations. Future native hosting must provide equivalent publication semantics.
The current tests execute modern .NET, not a native neoCLR runtime.

## Emission option port contracts

EmitOptions, ICompilationEmissionBackend and the internal ICompilationEmitter
contract have matching Raven definitions. Backend selection remains separate from
semantic target configuration; null selects the compilation target's default, with
.NET still the primary default target. The backend API retains its Compilation,
caller-owned output/debug streams and artifact-option parameters.

Options snapshot the supplied mutable AssemblyName as its identity string and
return a fresh AssemblyName on each read. Copies that change backend/resources
retain reconstruction and its existing validation of incomplete identities.
Resource collections are copied once, validated
with ordinal name comparison, and retained without opening provider streams.
Option/descriptor classes retain their existing reference identity semantics;
backend identity and resource provider behavior are not record value equality.

Shared C# tests exercise these contracts against C# and emitted Raven. The ported
backend interface refers to the existing Raven Compilation declaration; this does
not establish a completed compiler backend or full self-hosting. Native backends
retain responsibility for rejecting unsupported resource/debug/artifact options.

## .NET emitter service boundary

DotNetCompilationEmitter validates backend compatibility and resolves artifact
options through DotNetEmissionServices. DotNetCompilationEmissionServices adapts
Compilation, using the selected metadata core identity only when target-core
selection requires it. Runtime host assembly identities are not substituted.
The adapter constructs a fresh CodeGenerator for each artifact invocation.

The C# and Raven emitters preserve rejection order: structural tuples, source
Object roots, non-CLI semantic references, then conflicting explicit core identity.
Rejected inputs never enter the generator or write output. Without a selected core,
requested options pass through unchanged; with one, fresh options retain resources
and backend configuration. Generator exceptions propagate and streams remain
caller-owned. This is .NET/CLI emitter behavior, including the experimental neoCLR
CLI bridge; it does not add native emission support or relax native requirements.

TargetPlatform and TargetDiagnostics are also ported with stable values and
RAVT003/RAVT005/RAVT006/RAVT007 identities. Shared diagnostic contracts do not imply
execution on both runtimes. Both compiler sources provide the
compilation adapter. The bootstrap host still supplies the concrete C# generator.


## Runtime async selection and lowering

When `UseRuntimeAsync` is enabled, the compilation asks the selected CLI
contract whether its references support runtime async. The contract requires
a resolved `System.Object` and a static `System.Runtime.CompilerServices.AsyncHelpers`
class in the same assembly. The helper must declare a static, nongeneric
`HandleAsyncEntryPoint` with one parameter. The first published result is
shared by lowering and emission within that compilation. A disabled option
skips the lookup.

The .NET method emitter sets `MethodImplAttributes.Async` on a method builder
only when the compilation enables runtime async and the method is a non-iterator
async method with a recognized async result. It preserves any existing
implementation flags. The flag is available in both compiler host reference
packs (.NET 10 and 11). Its availability on the host does not enable runtime
async for the output target.

Both compiler sources expose async preparation, iterator rewriting, disposal,
cancellation and state-machine construction through the lowering services.
The CLI helper check is independent of the experimental neoCLR native
runtime-async option. See [the native option](neoclr-cli-bridge.md#raven-runtime-async-language-poc-2026-10-11).

## Binder access to compilation and runtime services

The C# and Raven compilation adapters implement `BinderRuntime`. Lookup uses
the compilation's source index. A type request declares the matching type
shell without completing unrelated method signatures. Extension lookup needs
signatures and limits declaration work to trees with candidates in the
requested namespace.

The selected runtime contract supplies collection defaults, lock methods,
type capabilities, nullable member lookup, pointer element mapping and range
slice members. Each compilation caches successful lock resolution only. A
failed lookup can be retried after more declarations become available.

## Runtime-contract semantic services during compiler porting

Both compilation constructors initialize `CompilationTarget` after storing
references and options. Through `CompilationTargetServices`, the target can
request setup, access the owning compilation for semantic loading, obtain
reflection and runtime services, and create the emission adapter. Construction
does not force source declaration completion or resolve the selected core.

For native `Self` (neoCLR only), the compilation consults the configured
provider. It looks up the marker in the source assembly when the assembly name
matches and otherwise uses provider-specific metadata lookup. A same-named
type from another assembly cannot satisfy the contract.

`RuntimeContractServices` is an internal semantic input boundary for
`CliRuntimeContract`, `DotNetRuntimeContract` and `NeoClrCliRuntimeContract`.
It extends the existing intrinsic-type services with selected assembly/namespace
facts, metadata-name lookup, source Object validation, native Self selection and
explicit source-declaration completion. Compilation implements the boundary and
continues to own those operations. The contracts retain configuration validation,
special-type names, capabilities, normalization and slice/introspection member
selection; they do not retain symbols across compilation snapshots.

The C# and Raven target implementations use the same boundary. This does not
change public compiler APIs or select a different host/backend. .NET remains the
default. The legacy CLI profile and explicit neoCLR policy remain identifiable in
separate classes, including the distinction between runtime representation and
language availability. RuntimeRangeSliceMembers remains an immutable value record
of selected methods/fields; moving it to its own file does not change its meaning.

## neoCLR persistence selection (2026-11-14)

`NeoClrEmitOptions.OutputFormat` / direct `rvnc neoclr --extended-cli` selects the
bounded extended metadata writer. This is independent of Runtime Contract binding:
existing core identities, symbols, source semantics and default .NET/native output
remain unchanged. See [the API, format boundary and validation](neoclr-extended-cli.md).
There is no new project property in this slice; no porting-branch integration.

Jagged callable imports (2026-11-14): neoCLR's symbol-only emitter check now applies
its existing vector/element checks recursively. This requires no new Runtime Contract
setting and does not change .NET defaults. Rank/fixed-length exclusions remain;
see [qualification](neoclr-extended-cli.md#jagged-callable-imports-2026-11-14-follow-up).

### neoCLR persistence migration setting (2026-11-21)

`RavenNeoClrOutputFormat` is a temporary project-level persistence selector:
`Native` (the current default) or `ExtendedCli`. It does not change Runtime Contract
configuration or language semantics. `NeoClrProjectConfiguration.OutputFormat`
records the selection; `CreateEmissionBackend` forwards it to `NeoClrEmitOptions`.
Unknown values fail before project publication. Extended CLI retains its bounded
writer diagnostics and does not silently fall back. See the
[bridge qualification](neoclr-cli-bridge.md#project-persistence-migration--2026-11-21).

The intended end state is extended CLI by default for the neoCLR target, with
redundant format options removed after full class-library/consumer qualification.
This setting is not a permanent additional target axis.


## Metadata proxy identity helpers

`RuntimeTypeParameterKey`, `GenericSlot` and `MetadataMethodProxy` are internal
CodeGen types shared by the emitter and CLI metadata normalizer, with maintained
C# and Raven implementations. Their ownership does not depend on nesting inside
`CodeGenerator`. A key normalizes a parameter and its owner before capturing its
owner kind, ordinal and optional owner identity. It retains private construction,
ordinal string comparison, its existing hash algorithm and matching value
operators. Unknown owner kinds retain their ordinal without inventing identities.
Method owner identities retain the containing metadata name, method metadata name,
generic arity and parameter count; this extraction does not establish a globally
collision-free identity scheme.

`GenericSlot` remains a readonly record struct. `MetadataMethodProxy` remains a
sealed record class retaining the original method symbol and an immutable alias
snapshot. Copying a proxy can replace the snapshot without mutating the original.
Raven record classes are sealed by default; spelling an explicit closed-hierarchy
modifier would change that contract. Shared C# contracts cover equality, normalized
owners, dictionary use, readonly metadata and copying across both implementations.
These are CLI encoding helpers, not a native neoCLR metadata policy.

## Invocation target selection (.NET only)

Binding selects the overload. When a static qualifier closes a generic
owner or an async builder receiver supplies a more specific type, the CLI
emitter looks up the same method definition on that receiver. It checks
extension status and parameter count and preserves the bound method type
arguments. If no corresponding member exists it keeps the bound method.

The emitter reads indexed arguments directly and materializes other
sequences once. Receiver handling precedes ordinary arguments. The CLI
call still returns a value when a generic return parameter is instantiated
with unit, including an imported runtime representation of unit. Discarding
that value and synthesizing unit after a void call are separate operations.

### Indirect assignment and early returns (.NET only)

For `*Slot() = expression`, the CLI emitter evaluates `Slot()` once.
If the expression can transfer control, save the address in a local
before evaluating the value. This leaves an empty stack for an early
return. On normal completion, restore the address and value for the
store. An early return preserves the effects of obtaining the address
and skips the write.

### Portable indirect assignment

When an assignment begins at a statement boundary, the right-hand
side can return from the enclosing method without leaving a pending
address on the stack. For a direct `ref` or `out` parameter, the slot
identity is stable, so the emitter can load the address after computing
the value. For a computed destination, select it once before evaluating
the value and retain it in a local of the appropriate address type.
This requires local load and store support and a permitted storage type.
Nested expressions with earlier operands retain their exit restrictions.

The neoCLR interpreter and JIT both executed the `ref int` parameter
case. The tested JIT rejected a managed-reference temporary during
development. Computed destinations needing such a local remain a
runtime qualification gap.

### Field assignment order (.NET only)

For `Receiver().Item.Value = expression`, where `Item` is a struct
field, evaluate `Receiver()` once and select the storage for `Item`
before evaluating `expression`. Replacing the receiver variable during
evaluation does not redirect the write. Returning from the expression
skips the write but preserves receiver side effects.

When a branch in the value requires an empty evaluation stack, the CLI
emitter saves the object reference or the managed address of the struct
in a local. Stable receivers such as generated state-machine `self` can
be reloaded after the value so resume paths do not depend on earlier
local initialization.

### Constrained receiver storage (.NET only)

When an interface constraint permits both classes and structs, a call on
a generic local, by-value parameter or array element uses its storage.
Two successive mutating calls on a struct must see the same value. A
by-value parameter still owns its copy. A class receiver keeps its object
identity. Writable `ref` and `out` aliases and defensive copies for `in`
parameters retain their existing handling.

A writable instance or static field of type `T` also supplies its storage
to a constrained call. Evaluate the instance owner once per access. A
class owner supplies an object reference, while a struct owner requires
an address. Outside initialization of the declaring type, a readonly
field supplies a defensive copy for a mutating struct call. Copying a
class reference still allows the call to mutate the same object.

For a vector element used as a constrained receiver, the CLI emitter
uses a controlled-mutability address. This allows a call through an
interface array backed by a more specific class array without authorizing
replacement of the element. Property and indexer getters and setters
use the same rule as methods. For example, `items[0].Value = 42` updates
the original struct element or the referenced object. The receiver is
evaluated before index arguments and the assigned value. Ordinary
writable element references retain the runtime array type check.

### Portable constrained calls

The call emitter asks the receiver planner for storage before evaluating
arguments. Both ordinary value calls and constrained calls use the same
address selection. A writable source instance field needs field-address
support, an array element needs element-address support and a readonly
field needs an addressable temporary. All three require managed references.
A mutable static field cannot use the instance field-address operation.
The .NET general emitter handles static field addresses independently.

**neoCLR only, experimental.** The interpreter preserved mutations to
named struct array elements. The tested JIT rejected that array address.
See [native validation](neoclr-cli-bridge.md#constrained-receiver-storage-2026-12-28).

### Ordinary and extension arguments (.NET only)

An extension receiver supplies the first parameter of the static method.
It can arrive separately or as the first lowered argument. Conditional
access supplies it from the saved receiver. A static type qualifier
contributes no runtime value. Explicit static calls supply the receiver
as an ordinary argument. If conditional access short-circuits, the
remaining arguments must not run.

Both call forms use the same emission rules for addresses, null literals
passed to nullable value parameters, conversions and boxing. A by-reference
interpolation handler needs addressable temporary storage. A single spread
in an ordinary params call can pass its source directly when an implicit
conversion to the parameter type exists.

## Semantic queries during macro editing

A statement expansion occupies a statement position even when invoked
through expression syntax. GetTypeInfo returns empty natural and converted
types for the invocation, both before and after diagnostics. Callers can
still retrieve the expanded statement through GetMacroExpansion.

When an earlier editor query has cached a for loop under a different
lexical scope, binding the containing body builds a fresh loop binder
with the supplied parent. Repeating the query under the same parent or
from the loop binder itself retains the current scope.

## Macro fragment locals and sequence inference

The semantic model reports the authored declaration span of a macro local
once per invocation, even when several fragment regions share the local.
Parameters declared in the macro header remain available for binding and
completion. Their identifier spans support navigation and do not request
inferred type hints. A synthetic local without a declaration span also
produces no hint.

SequenceTypeServices selects the synchronous and asynchronous sequence
definitions for the target. For a query without an explicit protocol,
SequenceTypeUtilities checks the type and its interfaces. Multiple matches
must agree on the element type. A conflicting element type leaves the
query unresolved, independent of interface order. Arrays and strings keep
their direct element lookup. This rule affects tooling and fragment type
inference and does not change how a loop binds its iteration protocol.

## Try expression emission (.NET only)

TryExpressionEmission evaluates the operand in a protected region and
constructs the bound success or failure case. A requested catch type
must derive from System.Exception. The emitter falls back to System.Exception
for error symbols and unrelated types. If the failure constructor cannot
accept the caught exception, the handler rethrows it.

Block operands use BlockValueEmission. It registers forward labels before
emitting statements and preserves the trailing value across cleanup.
An early return leaves the protected region through the method return label.
This exception capture is distinct from a cleanup-only try/finally region.

## Conditional and block values (.NET only)

ConditionalValueEmission shares the false branch operation across
conditional expressions, statements and exception pattern filters.
The successful arm can see pattern bindings from the condition. A typed
local preserves an interface result when the CLI stack merge could
otherwise lose the selected interface. Coalescing tests the left operand
once and evaluates the fallback only when the left operand is absent.

BlockValueEmission preserves the trailing value across disposal. It can
reload an ordinary local after cleanup. Captured values come from closure
storage, and the emitter saves a value from a disposable local before
cleanup. A null literal is reloaded as null to retain its verifier type.
Portable lowering continues to use LinearConditionalValues.

## Native integer constant patterns

Binding validates integral constants against the non-nullable subject
before emission. Fixed-width integers use the existing constant conversion
limits. For native integers the binder checks the signed or unsigned
64-bit range regardless of the compiler process's pointer size. The
runtime determines native width. Validation on 64-bit hosts does not
establish behavior for literals beyond the range of a 32-bit target.

On .NET, PatternOperandEmission loads the constant and converts it to the
subject's native representation before equality. A nullable subject still
requires a value. A boxed subject still uses object equality. For neoCLR,
LinearConstantPattern plans the existing native conversion for an accepted
Int32 literal. This does not widen arbitrary runtime operands.

## Decimal constants and defaults (.NET only)

The CLI constant table cannot store a decimal. FieldMetadataEmission emits
a static init-only field and ParameterDefaultMetadata emits an optional
parameter without the HasDefault flag. Both carry DecimalConstantAttribute
with scale, sign and the high, middle and low words in that order. The
initializer for a folded decimal constant provides the same value to runtime
field readers. LiteralEmission passes the words to the decimal constructor
in the reverse order, followed by sign and scale.

PEFieldSymbol recognizes the attribute on static readonly decimal fields
using metadata alone. It accepts both signed and unsigned word signatures.
An ordinary static readonly field without the attribute stays a runtime
value. These CLI conventions place no requirements on native neoCLR images.

## Guarded and logical patterns

Both backends test the inner pattern before evaluating its guard. A
pattern guard tests the same subject again. An expression guard evaluates
a Boolean expression with the successful bindings in scope. Failure in
either step proceeds to the enclosing failure path.

On .NET, PatternEmission dispatches both Boolean and branching tests.
Negation consumes the value already on the stack. Logical patterns reuse
a saved subject and short-circuit the second operand. A type test on the
left of `and` can narrow a collection on the right, which must then use
the narrowed receiver. Portable lowering stores the subject for a pattern
guard and emits an expression guard directly after the inner match.

## Union case patterns

A case pattern calls the extractor selected by binding before it inspects
the payload. Both targets resolve a required case parameter to one property
by its projected name. Bare discards need no accessor. A typed discard
still tests the element. A whole-case binding receives the extracted case
only after all required elements match.

The .NET emitter shares receiver preparation and extraction with union
member tests. A typed struct uses its address. A boxed struct gets its own
typed local after the runtime check, preserving the original object for
later alternatives. Target metadata supplies storage types independently
of method proxies. The portable emitter uses the same property lookup and
its own target capability checks for the getter.

## Typed tuple patterns

Both backends evaluate a typed tuple once and test elements in order with
their declared types. Discards need no field read. A whole-tuple capture
uses the original value after all element tests succeed.

On .NET, matching and assignment share the field path through nested
`ValueTuple.Rest` storage. Matching a statically known value tuple avoids
boxing it or its elements through `ITuple`. Dynamic inputs retain the
runtime interface and length checks. The `ITuple` path reads the length
once, skips bare discards, and stops at the first mismatch. Each nested
test receives its own element as an object. A whole-pattern capture still
refers to the original input.

When an object carries a statically narrowed sequence, the sequence
emitter resolves the collection contract once and prepares the receiver
with the same type and null checks as other member patterns.

On neoCLR, portable lowering requires structural tuple storage and the
target's `LoadTupleElement` capability. It uses the tuple's logical indices
and the existing payload matcher. This covers fixed-arity matching.
It does not add dynamic tuple discovery or rest patterns.

## Constant pattern equality

`ConstantPatternEmission` uses the bound subject type for numeric literals.
For example, the literal 42 can match a present `long?` or a decimal 42.00
without comparing differently typed boxes. An object subject keeps its
runtime identity for boxed numeric types. A boxed single-precision NaN
does not match the double-precision NaN constant.

The .NET emitter tests nullable presence before reading the value, uses
decimal equality for decimal subjects and binds a designation only on
success. It shares the union getter lookup with type patterns. For a class
union, null matches a null carrier or null payload. Struct unions consult
`HasValue`. Runtime value patterns still evaluate their expression once.

## Numeric comparison patterns

The .NET pattern emitter and portable lowering use the same numeric
operator selection as portable arithmetic. Signed and unsigned operands
retain their ordering. Inclusive floating-point tests account for unordered
operands before negating the result. Comparing through a sorting comparer
would incorrectly allow NaN to match an upper bound.

On .NET, an ordered test fails for an absent nullable operand. A boxed
tuple element must pass the bound type test before the emitter unboxes it.
Projected characters retain their character comparer. The ordinary
non-nullable numeric path consumes the input directly without a comparer
lookup or temporary locals.

## Deconstruction pattern receivers

In `Counter(42) original`, the designation binds the value that passed
the type test, even when `Deconstruct` changes the struct it receives.
The binding occurs after every output pattern succeeds. A discard still
requires an output argument, but matching does not read that output.

On .NET, property and deconstruction patterns share narrowing, null
checks and preservation of the original value. The receiver can be
more specific than the owner of an inherited method. Matching and
assignment share the call and output storage. An extension receiver
occupies the first parameter and is excluded from output indexing.

Portable lowering retains the original receiver separately for a whole
capture. It still requires a supported instance method with `out`
parameters. See the [neoCLR fixture](../../test/fixtures/neoclr/deconstruct-pattern).

## Property pattern captures

The whole-pattern designation becomes visible only after every member
matches. For example, after a closure captures `text` in
`string { Length: > 3 } text`, a later short string must leave that capture
intact. Both .NET emitters preserve the original struct value before a
getter can mutate its working copy. The portable emitter already binds
the whole designation after testing the members.

Matching and deconstruction share field, getter and array length reads.
Deconstruction still evaluates a discarded getter once for its side effects.

## Dictionary pattern receivers

On .NET, matching checks each key with `TryGetValue` in source order.
A missing key or failed subpattern stops the match before later lookups
and before the whole-pattern capture. Deconstruction uses the indexer so
missing keys retain the dictionary's exception behavior.

`DictionaryPatternEmission` keeps the original typed value for a whole
capture. Non-nullable structs use constrained interface calls on a working
copy, avoiding boxing and keeping lookup mutations out of the capture.
The portable neoCLR emitter already retains the input separately from the
result of `Map.Find`.

## Sequence pattern reads

`SequencePatternEmission` shares .NET matching and deconstruction across
arrays, strings and indexable collections. It reads the length once and
keeps the original receiver for whole-pattern captures. A directly
indexable struct is addressed in place. Access through a reference
interface boxes a struct once. A failed length or element test skips
all remaining reads.

The emitter sums fixed widths once and advances a fixed offset even for
discarded positions. After an open rest, the start is the runtime length
minus the remaining fixed width. Array segments use `Array.Copy`, string
segments use `Substring` and indexable segments read just the selected
positions into an array before any required collection conversion. A
plain element or discarded segment needs no temporary collection.
The portable `LinearPatterns` emitter also skips discarded single items.

## .NET declaration patterns and captures

`DeclarationPatternEmission` checks the tested value before assigning a
capture. A failed reference type test must leave the capture untouched.
For example, if a loop saves a closure over a matched string and the next
iteration receives an integer, the closure still reads the string.
Even an exact reference type can receive null across a CLI boundary.
A generic capture uses storage of the declared type after a successful test.

`PatternCaptureEmission` stores a successful value in a scoped local or a
closure field. It reuses an existing source local when loading the closure
owner. A discarded stack value is consumed without creating a local.

Declaration and member patterns share the union extraction path. Accessor
selection checks the output type with `UnionPatternTargets.SameMember` so
two closed types sharing a generic definition stay distinct. Class union
fallbacks for declarations and constants read the carrier's `Value` without
allocating an emitter callback. A null carrier skips the getter.

## .NET patterns on imported unions with member providers

When an imported union supplies an `IUnionMembers` contract, pattern
matching uses the provider interface even if the carrier exposes public
members with the same names. An inferred binding keeps the carrier.
A null reference matches against null without calling the provider.

For a null pattern, `UnionProviderPatternEmission` uses the provider's
public instance `HasValue` getter when available. For typed declarations,
patterns and conversions share `DiscriminatedUnionConversion.FindExtractor`.
The public instance `TryGetValue` must return a Boolean and its single
`out` parameter must match the requested type, including type arguments.
A failed extraction fails the pattern. When no specialized accessor applies,
the ordinary pattern emitter matches the provider's `Value`. Struct
carriers use constrained interface calls.

## .NET emission coordinator

`CodeGenerator` creates a persisted assembly and one dynamic module. It
binds runtime attributes and the unit representation before type discovery.
Entry-point resolution can synthesize a bridge, so it runs before member
definition. Assembly attributes precede body emission. Module attributes
follow type creation. The emitter completes deferred types and then closes
the metadata proxies so late attribute and member references are included.

Each builder is completed by its owner. The emitter no longer examines
private fields of the runtime module or attempts to finish arbitrary
builders after entry-point resolution. The PE writer obtains portable PDB
metadata from the persisted assembly, independently of module creation.

## .NET type builder ordering

Before registering type builders, `BodyLoweringPreparation` asks the
semantic model for the bound bodies that can introduce synthesized types.
For each file it prepares file-scope code first, including async entry point
rewriting, followed by methods, function statements, accessors and lambdas.
Block-bodied methods and functions request the original body before the
lowered one. Accessors and arrow expressions request the lowered view.

The preparation pass also records extension declarations with their
semantic models. `TypeBuilderEmission` resolves those symbols only after
preparing all files and gathering the declared types. This keeps symbol
lookup order independent of where an extension appeared during traversal.

`TypeBuilderEmission` coordinates one emission’s type generators. After
lowering, it registers declarations, extensions, union cases, companions,
and synthesized state machines and delegates before defining builders.
Companions can be requested by other generators without becoming independent
roots. Constructed types share the generator of the generic definition.
The dependency walk marks definitions on entry so a type can occur in
its own base or interface arguments. It still visits the arguments of
each construction, including types reached through arrays and tuples.

The emitter prepares inherited interface slots before defining any members.
It takes a fresh snapshot for interface completion because member definition
can register new types. Runtime creation is stable within each nesting depth,
with enclosing types first. Late async types and unfinished declaring types
are completed before entry point resolution. This ordering concerns the
.NET Reflection.Emit backend.

## .NET runtime type lookup

`TypeBuilderEmission` owns the generator registry for a single emission.
Runtime lookup first checks the definition by symbol identity and prefers
its builder while emitting signatures. Direct `GetTypeBuilder` requests
prefer the completed type when available. Generic constructions resolve
the definition before translating arguments in declaration order.

A synthesized type can be recreated between phases. If the exact owner
has no available type, lookup uses the ordinal, fully qualified metadata
name. The first fallback builds an index of generators. Later registrations
join the index and matching owners are checked in registration order.
Keeping the generator lets a newly defined builder become visible after
a miss. Only the exact registered definition can be forced into existence.
This fallback is local to Reflection.Emit and does not change symbol
equality, metadata import or native neoCLR type identity.

## .NET metadata proxy emission

`MetadataProxyEmission` owns the temporary field, constructor and method
builders for one emission. Constructors and methods share a name sequence
and capture the current generic aliases. Their provisional parameter lists
preserve by-reference arguments. The temporary return body only exists
to let Reflection.Emit allocate a token.

The default emitter still uses proxies for imported init-only setters,
eligible unresolved non-generic methods and imported rank-one non-vector
array fields. Explicit target metadata also uses them for imported methods,
constructors and eligible fields on closed owners. The emitter finishes
the temporary types before writing the PE. `AssemblyReferenceNormalizer`
replaces their uses with the target signatures and removes the temporary
definitions. Native neoCLR emission does not need these Reflection.Emit
tokens.

## .NET final PE emission

`PeImageEmission` resolves the selected entry point after member creation.
Entry point synthesis still precedes member definition so async bridges are
available. Libraries without an entry point use a nil method handle.
The image writer generates metadata, resets method attribution before
resource serialization, and passes the same entry point handle to the
portable PDB and PE builders. A file-backed PDB supplies its basename for
CodeView. Other outputs use the assembly name with a `.pdb` suffix.

The writer sizes its temporary stream from the serialized PE blob. It
keeps caller-owned streams open and disposes any provisional and aligned
PDB buffers after the final write.

`FinalPeEmission` uses one `CompilationReferenceAssemblyResolver` per write.
Each explicit PE reference supplies two lookups from one identity read.
Cecil resolves definitions by full assembly identity, so multiple versions
can coexist. Metadata normalization selects the first identity by simple
name, ignoring case. Implementation assemblies from the matching shared
framework supplement missing names after all explicit references have
been indexed. They do not enter the explicit definition lookup.

An explicit target core identity selects retargeting. The default path
resolves forwarded type scopes through the compilation. Both paths pass
the configured unit representation, metadata proxies, array accessor
policy and optional PDB streams to `AssemblyReferenceNormalizer`. These
choices apply to .NET PE output and do not define native neoCLR metadata.

## .NET managed resource emission

The emitter opens each resource once per emission and disposes the stream
before opening the next one. It reserves a length prefix in the resource
blob, reads until end of stream and fills the prefix with the actual byte
count. Resources start at eight-byte boundaries. This supports short reads
and non-seekable streams without staging entire payloads in memory before
copying them into the final blob.

An emission with resources rents one scratch buffer and returns it cleared
even when the provider fails. Resource failures propagate independently of
method body emission. Output and symbol streams remain caller-owned.

## .NET portable PDB emission

When a caller supplies a named PDB FileStream, CodeView uses its basename
even when the final assembly needs rewriting. Cecil buffers stream-backed
PDBs in memory and otherwise substitutes the assembly name. The .NET
writer preserves Cecil’s final CodeView signature, GUID and age, replacing
only the UTF-8 filename and its data length. The timestamp and PDB checksum
still come from the rewritten symbols. The compiler does not reopen the
caller’s file or embed the output directory.

The .NET emitter serializes the portable PDB to obtain the CodeView content
ID. It only buffers a provisional PDB stream when the caller requests symbols.
When the method and debug row counts agree, the emitter rewinds that stream
and passes it directly to the final PE writer.

Some Reflection.Emit outputs have one debug row per method body. In that case
PortablePdbEmission assigns each body its original debug row and inserts empty
rows for methods without bodies. This also covers a module with methods but
no bodies. A different number of rows is an error. Alignment preserves the
content ID, local scope ownership and state-machine links. It does not reorder
methods, so the emitter can copy the scopes in metadata order. An explicit
method permutation instead maps the scopes, kickoff methods and method-owned
custom debug information to their new owners.

## Loaded assembly discovery on the .NET host

When searching assemblies already loaded in the host, DotNetHostRuntime
skips a candidate if reading its identity throws BadImageFormatException.
The first readable name matching the requested name, ignoring case, still
wins that search. This applies to emission core discovery, runtime assembly
registration and trusted platform assembly discovery. The metadata assembly
explicitly passed for registration must still have a readable identity.
This host behavior also applies to the CLI-backed neoCLR path.

## .NET embedded core types

The .NET emitter resolves the configured union interface on first use and
keeps it for the emission. A referenced interface takes precedence over
embedding. When embedding is enabled and no reference supplies the interface,
the output defines it with a read-only object-valued `Value` property.

The embedded `System.Unit` is an empty value type with a static readonly
`Value` field. All instances compare equal and format as `()`. The emitter
can use a runtime-provided unit when embedding is disabled. A configured
unit contract still controls the final storage representation. These
Reflection.Emit choices do not change native neoCLR type definitions.

## .NET runtime attribute lifetime

Each CodeGenerator owns one RuntimeAttributeEmission instance. It reuses
parameterless marker builders within a single emission. Extension marker
names and fixed array lengths vary by use, so only their constructors are
cached. The emitter scans syntax for extension declarations only if the
runtime lacks the marker type, embedding a fallback on the first match.

Array parameters marked as variadic use ParamArrayAttribute. Other variadic
collections use ParamCollectionAttribute. An explicit matching attribute
suppresses synthesis. These Reflection.Emit choices are local to the .NET
backend and do not define native neoCLR metadata.

Signature attributes use the same emission lifetime. The single-byte and
byte-array constructors for nullable flags come from one embedded type.
Tuple names, union cases, companion names and parameter patterns carry
use-specific payloads. Constructor lookup can be shared, but each signature
gets its own arguments.

For a closed class, the .NET emitter uses IsClosedTypeAttribute when
a referenced assembly exposes a public marker with a public parameterless
constructor. An internal compatibility marker in a compiler dependency
must not create a reference to that assembly in the emitted program.
Interfaces and targets without a usable marker use the embedded
ClosedHierarchyAttribute. The constructors are cached separately
because the framework marker takes permitted types as a named argument and
the fallback takes them as a constructor argument. Each root supplies its
own list, even when both encodings occur in one module.

## .NET method generator lifetime

`MethodGenerator` owns the method or constructor builder for one emitted
symbol. Signature definition registers generic parameters before resolving
types. The generator retains those builders for body emission. Static
constructors use the parameterless type initializer directly.

Ordinary and lambda bodies share one registration scope. Each emission
registers method parameters first and closure aliases second, then removes
them in reverse order even when rewriting or emission fails. A successful
emission marks the body complete. Abstract, external and declaration-only
interface methods need no body. A lambda uses its own closure and rewrites
iterator bodies before considering classic async state machines. Runtime
async lambdas bypass the classic state machine rewrite.

## Reflection IL builder ownership (2026-12-03)

IILBuilder, IILocal, ILLabel and ILabelTrackingILBuilder are maintained in C# and
Raven, together with ReflectionEmitILBuilder. Both implementations of
`ReflectionEmitILBuilderFactory` select the IL generator from the method or
constructor builder supplied by `MethodGenerator`. The reflection builder
retains local/label identity rather than assigning value equality to wrappers.
Each wrapper records its owning builder; using one through another builder fails
before changing the target IL stream. MarkAllLabels records labels it finalizes,
so repeated finalization leaves previously marked branch destinations intact.

Shared C# contracts execute generated methods through both implementations and
cover branches/locals, constant and member operands, catch/filter/finally execution,
ownership rejection and repeated finalization. They assert behavior rather than
emitted instruction sequences. Validation is on modern .NET only.

### Runtime symbol resolution for CLI emission

`RuntimeSymbolResolver` maps symbols to reflection objects. A target metadata
field proxy takes precedence over ordinary field resolution. Tuple fields
delegate to their underlying field, source fields use member builders, and
substituted fields resolve against their constructed owner. Imported fields
match by ordinal metadata name, static or instance membership and compatible
field type on the declaring type.

`RuntimeTypeMap` passes the intended use of a type parameter to the code
generator. Both type parameter and field proxy lookups guarantee a non-null
result on success. A miss can return null. These contracts apply to CLI
emission and leave native neoCLR metadata resolution unchanged.

### Boxing and open function results

A value can box to object, ValueType, an implemented interface, or Enum for
an enum value. The reverse conversion requires explicit unboxing.
The compiler consults `SupportsFunctionReturnTypeProjection` before ordinary
reference conversion so an open neoCLR result retains boxing semantics until
specialization. The separate `ErasedValueCarrierMetadataName` contract defaults
to null on .NET. neoCLR selects `System.Runtime.Value` and the compiler also
checks that the carrier belongs to the selected core assembly. An unresolved
owner cannot establish that identity, even when the object type also lacks an
owner. Both conversion classification and portable lowering use
`ErasedValueConversion.CarrierOwner` and compare the result with the assembly
that defines the selected `System.Object`. Advertising `ValueUnpack` alone
does not select a carrier. Ordinary reference unboxing remains separate.

`LinearConversions` selects a conversion before evaluating the operand.
`LinearOperandLowering` preserves the enclosing return boundary during
evaluation and emits the selected conversion only after the operand succeeds.
A typed null produces the target default directly. Missing source or destination
types reject the portable plan at the conversion site. These are internal
target policies with no new project settings.

The neoCLR contract looks up the interpolation writer only when an Object
provider is configured. A writer must belong to that assembly. An unrelated
type with the same name or a symbol without an assembly leaves the ordinary
string conversion path in place. The .NET contract always uses the ordinary
library path.

For target-typed capture, the neoCLR binding contract requires both an
explicitly selected Object provider and a matching containing assembly for
`System.Text.FormattableText`. An unowned symbol never selects capture,
even when the provider is unset. The .NET contract always declines capture.

The neoCLR target can render structured interpolation holes with the runtime-owned UTF-8 writer. See [interpolated UTF-8 output](neoclr-cli-bridge.md#interpolated-utf-8-output-2026-12-26) for provider selection and lowering.
